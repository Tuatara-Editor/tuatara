;;;; lisp/org/office-read.lisp --- Excel workbooks and PowerPoint presentations read as Org text, safely.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; An Excel workbook (.xlsx, .xlsm, .xltx, .xltm) and a PowerPoint
;;;; presentation (.pptx, .pptm, .potx, .potm, .ppsx, .ppsm) are zip archives
;;;; of XML parts, as a Word document is, and are read by what all Office
;;;; files share (office-package.lisp), whose limits hold: the archive's
;;;; (sizes, growth, checks), each part's and the XML's (no entity of a DTD,
;;;; nothing fetched, nesting and elements held). Nothing in them is run: no
;;;; formula is worked out, no macro run, no link followed, no data connection
;;;; made.
;;;;
;;;; A workbook is written as an Org note: what the file says of itself, then
;;;; a section for each sheet in its order, named as the workbook names it and
;;;; marked when hidden, very hidden, a chart or a sheet of macros; its cells
;;;; an Org table, the row numbers down its first column and the column
;;;; letters across its first row, empty rows and columns left out, hidden
;;;; ones marked; each cell's value as last saved with the file, and under the
;;;; table the formulas, as written. A presentation: a section for each slide
;;;; in its order, its title as the heading, its text as a list in the order
;;;; of its shapes, tables as Org tables, pictures by their description, the
;;;; speaker notes under it; hidden slides marked. Parts the file holds but no
;;;; list of sheets or slides names are read at the end, and said.

(in-package #:tuatara.defaults)

(defparameter *sheet-most-cells* 200000
  "The most cells of an Excel workbook read as text, all its sheets together:
the cells past them are left out, and the note says where it stopped.")

(defparameter *sheet-cover-work* 2000000
  "The most rows and cells gone through for the merged cells of a sheet of an Excel
workbook, whose file may name any number of them, one over another.")

(defparameter *sheet-most-columns* 16384
  "The most columns a sheet has, as Excel and LibreOffice count them (A to XFD):
a column past them is none.")

(defparameter *sheet-most-rows* 1048576
  "The most rows a sheet has, as Excel and LibreOffice count them: a row past
them is none.")

(defun office-unlisted-parts (directory listed)
  "The parts of the document being read directly in DIRECTORY (xl/worksheets/,
ppt/slides/), XML ones, that are not among LISTED, the names of those its own
list names: parts its program never shows, sorted."
  (let ((named (make-hash-table :test 'equalp)))
    (dolist (name listed) (setf (gethash name named) t))
    (sort (loop for entry in (office-reading-entries *office-reading*)
                for name = (getf entry :name)
                when (and (uiop:string-prefix-p directory name) (uiop:string-suffix-p name ".xml")
                          (not (find #\/ name :start (length directory)))
                          (not (gethash name named)))
                collect name)
          #'string<)))

;;; Excel workbooks

(defun sheet-string-text (item)
  "The text of ITEM, a shared string or a cell's own string of an Excel
workbook: its text and its runs' joined, the reading aids set over East Asian
text left out."
  (with-output-to-string (s)
    (dolist (child (xml-children item))
      (let ((local (xml-local-name child)))
        (cond ((equal local "t") (write-string (xml-all-text child) s))
              ((equal local "r")
               (dolist (run-text (xml-local-children child "t")) (write-string (xml-all-text run-text) s))))))))

(defun sheet-shared-strings (relations)
  "The shared strings of the workbook being read, a vector, from the part its
RELATIONS name (xl/sharedStrings.xml as standard)."
  (let* ((related (office-related relations "/sharedStrings"))
         (tree (ooxml-read-part (if related (getf related :target) "xl/sharedStrings.xml") "sst")))
    (coerce (mapcar #'sheet-string-text (and tree (xml-find-all tree "si" :local t))) 'vector)))

(defun sheet-format-kind (code)
  "What the number format CODE of a workbook shows a number as: :DATE, a day
\(with its time when it has one), when it shows a day, month or year; :TIME,
a time of day alone, when it shows hours or seconds alone; NIL, the number,
otherwise, and for an elapsed time ([h]:mm). Quoted text and colours are
passed over."
  (let ((plain (cl-ppcre:regex-replace-all "\"[^\"]*\"|\\\\.|_.|\\*." code "")))
    (unless (cl-ppcre:scan "(?i)\\[(h+|m+|s+)\\]" plain)
      (let ((plain (cl-ppcre:regex-replace-all "\\[[^\\[\\]]*\\]" plain "")))
        (cond ((cl-ppcre:scan "(?i)[dy]" plain) :date)
              ;; an m beside hours or seconds is minutes, alone a month
              ((cl-ppcre:scan "(?i)[hs]" plain) :time)
              ((cl-ppcre:scan "(?i)m" plain) :date))))))

(defun sheet-built-in-format-kind (id)
  "What the number format ID built into Excel shows a number as: :DATE, :TIME
or NIL, as SHEET-FORMAT-KIND says."
  (cond ((or (<= 14 id 17) (= id 22) (<= 27 id 36) (<= 50 id 58)) :date)
        ((or (<= 18 id 21) (= id 45) (= id 47)) :time)))

(defun sheet-date-styles (relations)
  "For each cell style of the workbook being read, by its number, what its
number format shows a number as (SHEET-FORMAT-KIND), a vector; from the part
its RELATIONS name (xl/styles.xml as standard)."
  (let* ((related (office-related relations "/styles"))
         (tree (ooxml-read-part (if related (getf related :target) "xl/styles.xml") "styleSheet"))
         (codes (make-hash-table)))
    (dolist (format (and tree (xml-find-all tree "numFmt" :local t)))
      (let ((id (foreign-whole-number (xml-attribute format "numFmtId"))))
        (when id (setf (gethash id codes) (or (xml-attribute format "formatCode") "")))))
    (let ((cell-styles (and tree (first (xml-find-all tree "cellXfs" :local t)))))
      (coerce (mapcar (lambda (style)
                        (let ((id (foreign-whole-number (or (xml-attribute style "numFmtId") "0"))))
                          (and id (multiple-value-bind (code found) (gethash id codes)
                                    (if found (sheet-format-kind code) (sheet-built-in-format-kind id))))))
                      (and cell-styles (xml-local-children cell-styles "xf")))
              'vector))))

(defun sheet-date-text (value kind date1904)
  "VALUE, a cell's number as the workbook writes it, as the day or time it
stands for when KIND is :DATE (2024-03-01, and 13:45:00 after it when it has
a time) or :TIME (13:45:00); days counted as the workbook counts them, from
1900 (its 29 February 1900 kept, its day 0 1900-01-00, as Excel shows them)
or, with DATE1904, from 1904. A small number may be written with a power of ten,
5.2E-2. One below 0, past the year 9999 or written in any other way is given as
written."
  (multiple-value-bind (match parts)
      (cl-ppcre:scan-to-strings "^(\\d{1,7})(?:\\.(\\d{1,20}))?(?:[Ee]-(\\d{1,3}))?$" value)
    (if (not match)
        value
        (let* ((digits (parse-integer (concatenate 'string (aref parts 0) (or (aref parts 1) ""))))
               (scale (expt 10 (+ (length (aref parts 1)) (if (aref parts 2) (parse-integer (aref parts 2)) 0))))
               (whole (floor digits scale))
               (seconds (round (* 86400 (mod digits scale)) scale)))
          (when (= seconds 86400) (incf whole) (setf seconds 0))
          (multiple-value-bind (hours rest) (floor seconds 3600)
            (let ((time (format nil "~2,'0d:~2,'0d:~2,'0d" hours (floor rest 60) (mod rest 60))))
              (cond ((eq kind :time) time)
                    ((> whole (if date1904 (- (day-number 9999 12 31) (day-number 1904 1 1)) 2958465)) value)
                    (t (format nil "~a~:[~; ~a~]"
                               (cond ((and (not date1904) (= whole 60)) "1900-02-29")
                                     ;; Excel's day 0, which it shows as the 0th of January
                                     ((and (not date1904) (zerop whole)) "1900-01-00")
                                     (t (multiple-value-bind (year month day)
                                            (day-date (cond (date1904 (+ whole (day-number 1904 1 1)))
                                                            ((< whole 60) (1- whole))
                                                            (t (- whole 2))))
                                          (format nil "~4,'0d-~2,'0d-~2,'0d" year month day))))
                               (plusp seconds) time)))))))))

(defun sheet-cell-value (cell strings styles date1904)
  "The value of CELL, a cell of a workbook's sheet, as text: as last saved with
the file (a formula's last result, never worked out here). A string from STRINGS
\(the shared strings) or its own; TRUE or FALSE. An error as written \(#DIV/0!).
A number as written, or the day or time it stands for when its style among
STYLES (SHEET-DATE-STYLES) shows a date or a time \(SHEET-DATE-TEXT, DATE1904 as
there)."
  (let ((type (or (xml-attribute cell "t") "n"))
        (value (let ((v (first (xml-local-children cell "v")))) (and v (xml-all-text v)))))
    (cond ((equal type "inlineStr")
           (let ((own (first (xml-local-children cell "is")))) (if own (sheet-string-text own) "")))
          ((null value) "")
          ((equal type "s")
           (let ((i (foreign-whole-number value)))
             (if (and i (< -1 i (length strings)))
                 (aref strings i)
                 (format nil "[string ~a, which the workbook does not hold]" value))))
          ((equal type "b")
           (if (member (string-trim *blank-characters* value) '("1" "true") :test #'string=) "TRUE" "FALSE"))
          ((member type '("str" "e" "d") :test #'equal) value)
          (t (let* ((style (foreign-whole-number (or (xml-attribute cell "s") "")))
                    (kind (and style (< -1 style (length styles)) (aref styles style))))
               (if kind (sheet-date-text (string-trim " " value) kind date1904) value))))))

(defun sheet-column-letters (number)
  "The letters naming the column NUMBER of a sheet: A for 1, Z for 26, AA for 27."
  (let ((letters '()))
    (loop while (plusp number)
          do (multiple-value-bind (rest digit) (floor (1- number) 26)
               (push (code-char (+ (char-code #\A) digit)) letters)
               (setf number rest)))
    (coerce letters 'string)))

(defun sheet-cell-place (reference)
  "The column and row numbers a cell's REFERENCE (B12) names, as two values;
NIL for one that names none, or a place past the largest sheet."
  (multiple-value-bind (match parts) (cl-ppcre:scan-to-strings "^\\$?([A-Za-z]{1,3})\\$?(\\d{1,7})$" (or reference ""))
    (when match
      (let ((column (reduce (lambda (n c) (+ (* n 26) (- (char-code (char-upcase c)) 64))) (aref parts 0)
                            :initial-value 0))
            (row (parse-integer (aref parts 1))))
        (and (<= 1 column *sheet-most-columns*) (<= 1 row *sheet-most-rows*) (values column row))))))

(defun sheet-place (column row)
  "The name of the cell in COLUMN and ROW of a sheet, both counted from 1: B12."
  (format nil "~a~d" (sheet-column-letters column) row))

(define-record (sheet-cells (:constructor make-sheet-cells (left)) (:copier nil))
  "The cells of a sheet being read, gathered to be written (SHEET-CELLS-WRITE),
whatever kind of file holds them, up to a limit set when it is made."
  (left nil :documentation "How many more cells SHEET-CELLS may hold.")
  (hidden-columns (make-array (1+ *sheet-most-columns*) :element-type 'bit :initial-element 0)
                  :documentation "A bit for each column of SHEET-CELLS, 1 for a hidden one.")
  (rows '()
        :documentation "The rows of SHEET-CELLS, each (NUMBER HIDDEN CELLS) with CELLS each (COLUMN . VALUE), the
latest row and cell first.")
  (formulas '() :documentation "The formulas of SHEET-CELLS, each (PLACE . TEXT), the latest first.")
  (comments '() :documentation "The comments of SHEET-CELLS, each (PLACE . TEXT), the latest first.")
  (count 0 :documentation "How many cells SHEET-CELLS holds.")
  (cut nil :documentation "The place of the first cell SHEET-CELLS left out once it was full, or NIL."))

(defun sheet-hide-columns (cells from to)
  "Mark the columns FROM to TO of the sheet CELLS gathers hidden, both counted
from 1 and both marked; those past *SHEET-MOST-COLUMNS* are none."
  (let ((start (max 1 from)) (end (min (1+ to) (1+ *sheet-most-columns*))))
    (when (< start end)
      (fill (sheet-cells-hidden-columns cells) 1 :start start :end end))))

(defun sheet-covered-value (value)
  "VALUE, that of a cell as the note has it, when a merged cell covers it, so that no
page shows it: [hidden: VALUE]."
  (office-marked-text value '(:hidden)))

(defun sheet-add-cell (cells row column value &key hidden covered formula comment)
  "Add to CELLS the cell in COLUMN of ROW, HIDDEN when the row is hidden, COVERED
when a merged cell lies over it (SHEET-COVERED-VALUE): its VALUE, its FORMULA
and the COMMENT on it, text no longer than *OFFICE-VALUE-LENGTH-LIMIT*
characters or NIL, the VALUE kept from markup here (ORG-SAFE-LINE), the FORMULA
and the COMMENT already so; their length as the note shows it taken from the
room left for it (OFFICE-SPEND). True when it was added; NIL when CELLS holds as
many as it may, the first cell's place so refused kept as where they stop."
  (when (>= (sheet-cells-count cells) (sheet-cells-left cells))
    (unless (sheet-cells-cut cells)
      (setf (sheet-cells-cut cells) (sheet-place column row)))
    (return-from sheet-add-cell nil))
  (let ((value (if covered (sheet-covered-value (org-safe-line value)) (org-safe-line value))))
    (office-spend (+ (length value) (length formula) (length comment)))
    (incf (sheet-cells-count cells))
    (let ((last (first (sheet-cells-rows cells))))
      (if (and last (= (first last) row))
          (push (cons column value) (third last))
          (push (list row hidden (list (cons column value))) (sheet-cells-rows cells)))))
  (when formula
    (push (cons (sheet-place column row) formula) (sheet-cells-formulas cells)))
  (when comment
    (push (cons (sheet-place column row) comment) (sheet-cells-comments cells)))
  t)

(defun sheet-merged-ranges (tree)
  "The merged cells of TREE, a workbook's sheet, each (COLUMN ROW LAST-COLUMN LAST-ROW),
those that name no range of a sheet left out."
  (loop for merged in (xml-find-all tree "mergeCell" :local t)
        for range = (or (xml-attribute merged "ref") "")
        for colon = (position #\: range)
        for from = (and colon (multiple-value-list (sheet-cell-place (subseq range 0 colon))))
        for to = (and colon (multiple-value-list (sheet-cell-place (subseq range (1+ colon)))))
        when (and (first from) (first to) (every #'<= from to))
          collect (append from to)))

(defun sheet-cover-cells (cells ranges)
  "Mark the values of the cells of CELLS that RANGES, merged cells
\(SHEET-MERGED-RANGES), cover, all but the first of each, as SHEET-COVERED-VALUE has them.
Returns how many of RANGES were not looked at, past *SHEET-COVER-WORK*. Complexity:
O(cells log cells), and O(log cells) for each range beside the rows and cells in it."
  (let ((rows (sort (map 'vector (lambda (row) (cons (first row) (sort (coerce (third row) 'vector) #'< :key #'car)))
                         (sheet-cells-rows cells))
                    #'< :key #'car))
        (marked (make-hash-table :test 'eq)) (work *sheet-cover-work*))
    (loop for ((left top right bottom) . more) on (and (plusp (length rows)) ranges)
          do (loop for i from (tuatara.runtime:bisect (i 0 (length rows)) (< (car (svref rows i)) top))
                     below (length rows)
                   for (number . row) = (svref rows i)
                   while (<= number bottom)
                   do (decf work)
                      (loop for k from (tuatara.runtime:bisect (k 0 (length row)) (< (car (svref row k)) left))
                              below (length row)
                            for cell = (svref row k)
                            while (<= (car cell) right)
                            do (decf work)
                               (unless (or (and (= number top) (= (car cell) left)) (gethash cell marked)
                                           (string= (cdr cell) ""))
                                 (setf (gethash cell marked) t
                                       (cdr cell) (sheet-covered-value (cdr cell)))
                                 (office-spend (length "[hidden: ]")))))
             (decf work)
             (when (minusp work) (return (length more)))
          finally (return 0))))

(defun sheet-add-comment (cells place text)
  "Add to CELLS the comment TEXT on the cell at PLACE (B12), both already as
the note shows them (OFFICE-LINE, which took their length from the room left)."
  (push (cons place text) (sheet-cells-comments cells)))

(defun sheet-cells-write (cells out)
  "Write to OUT the cells CELLS gathered as SHEET-WRITE-ROWS does, then the
comments on them. Returns how many cells there were."
  (sheet-write-rows (reverse (mapcar (lambda (row) (list (first row) (second row) (reverse (third row))))
                                     (sheet-cells-rows cells)))
                    (lambda (c) (= 1 (bit (sheet-cells-hidden-columns cells) (min c *sheet-most-columns*))))
                    (reverse (sheet-cells-formulas cells))
                    (sheet-cells-cut cells)
                    out)
  (when (sheet-cells-comments cells)
    (format out "Comments on its cells:~%")
    (loop for (place . text) in (reverse (sheet-cells-comments cells))
          do (format out "- ~a :: ~a~%" (org-safe-term place :escaped t) text))
    (terpri out))
  (sheet-cells-count cells))

(defun sheet-comments (part persons)
  "The comments on the cells of the sheet PART of the workbook being read, each
\(PLACE . TEXT) as the note shows them, in order: those of the parts its
relations name for comments and for threaded comments, with who wrote each
\(PERSONS, a table of the names of the people of threaded comments by id)."
  (loop for relation in (office-related-all (office-part-relations part) "/threadedComment" "/comments")
        for threaded = (uiop:string-suffix-p (getf relation :type) "/threadedComment")
        append (let* ((tree (ooxml-read-part (getf relation :target) (if threaded "ThreadedComments" "comments")))
                      (authors (and tree (map 'vector #'xml-all-text (xml-find-all tree "author" :local t))))
                      (comments (and tree (xml-find-all tree (if threaded "threadedComment" "comment") :local t))))
                 (loop for comment in comments
                       for text = (first (xml-local-children comment "text"))
                       for author = (if threaded
                                        (gethash (or (xml-attribute comment "personId") "") persons)
                                        (let ((n (foreign-whole-number (or (xml-attribute comment "authorId") ""))))
                                          (and n (< -1 n (length authors)) (aref authors n))))
                       for words = (string-trim " " (cond ((null text) "")
                                                             ;; a threaded one's words stand in it with no runs
                                                             (threaded (xml-all-text text))
                                                             (t (sheet-string-text text))))
                       collect (cons (office-line (or (xml-attribute comment "ref") "?"))
                                     (format nil "~@[by ~a: ~]~a"
                                             (and (plusp (length author)) (office-line author))
                                             (office-line words)))))))

(defun sheet-write (tree out strings styles date1904 left &optional comments)
  "Write to OUT the cells of TREE, a workbook's sheet, as SHEET-WRITE-ROWS
does: values as SHEET-CELL-VALUE gives them from STRINGS, STYLES and
DATE1904, formulas as written, at most LEFT cells, each no longer than
*OFFICE-VALUE-LENGTH-LIMIT* characters; then COMMENTS, the comments on its
cells (SHEET-COMMENTS). What merged cells cover is marked (SHEET-COVER-CELLS).
Returns how many cells were written."
  (let ((cells (make-sheet-cells left))
        (masters (make-hash-table :test 'equal))
        (row-at 0))
    (dolist (column (xml-find-all tree "col" :local t))
      (when (xml-flag-p column "hidden")
        (let ((from (foreign-whole-number (xml-attribute column "min")))
              (to (foreign-whole-number (xml-attribute column "max"))))
          (when (and from to (<= 1 from to))
            (sheet-hide-columns cells from to)))))
    (block rows
      (dolist (row (xml-find-all tree "row" :local t))
        (let ((number (or (foreign-whole-number (xml-attribute row "r")) (1+ row-at)))
              (hidden (xml-flag-p row "hidden"))
              (column-at 0))
          (setf row-at number)
          (dolist (cell (xml-local-children row "c"))
            (let* ((column (setf column-at (or (sheet-cell-place (xml-attribute cell "r")) (1+ column-at))))
                   (value (tuatara.display:shorten-string (sheet-cell-value cell strings styles date1904)
                                                          *office-value-length-limit*))
                   (formula (first (xml-local-children cell "f")))
                   (text (and formula (sheet-formula-text formula masters (sheet-place column number)))))
              (when (and (or (plusp (length value)) formula)
                         (not (sheet-add-cell cells number column value :hidden hidden :formula text)))
                (return-from rows)))))))
    (loop for (place . text) in comments do (sheet-add-comment cells place text))
    (let ((unread (sheet-cover-cells cells (sheet-merged-ranges tree))))
      (prog1 (sheet-cells-write cells out)
        (when (plusp unread)
          (format out "~:d more merged cell~:p not looked at: what they cover is not marked hidden above.~%~%"
                  unread))))))

(defun sheet-formula-text (formula masters place)
  "The text of FORMULA, the f element of the cell at PLACE, as the note lists
it: =A1+B1 as written, no longer than *OFFICE-VALUE-LENGTH-LIMIT* characters;
a formula shared from another cell named by that cell's place, which MASTERS,
a table of the shared formulas met by their number, keeps."
  (let ((text (tuatara.display:shorten-string (xml-all-text formula *office-value-length-limit*)
                                              *office-value-length-limit*))
        (shared (xml-attribute formula "si")))
    (when (and shared (plusp (length text)))
      (setf (gethash shared masters) place))
    (cond ((plusp (length text)) (format nil "=~a" (org-safe-line text)))
          (shared (format nil "as ~a's, shared" (or (gethash shared masters) "another cell")))
          (t "a formula of no text"))))

(defun sheet-write-rows (rows hidden-column-p formulas cut out)
  "Write to OUT the cells of a sheet as an Org table: ROWS, each (NUMBER
HIDDEN CELLS), CELLS each (COLUMN . VALUE) in order; the row numbers down
its first column, the column letters across its first row, the rows and
columns holding nothing left out, those hidden (HIDDEN true, a column by
HIDDEN-COLUMN-P) marked (hidden), the values already kept from markup
\(ORG-SAFE-LINE); then FORMULAS, each (PLACE . TEXT), the formulas as written,
none worked out. Cells spread so thinly that the table would hold more than
five times *SHEET-MOST-CELLS* places are written as a list instead, each with
its place. CUT, the place where the cells read stopped (*SHEET-MOST-CELLS*), is
said, or NIL."
  (let ((columns (sort (remove-duplicates (loop for (nil nil cells) in rows append (mapcar #'car cells))) #'<)))
    (flet ((row-words (number hidden) (format nil "~d~:[~; (hidden)~]" number hidden))
           (column-words (c) (format nil "~a~:[~; (hidden)~]" (sheet-column-letters c) (funcall hidden-column-p c))))
      (cond ((null rows) (format out "It holds no values.~%~%"))
            ((> (* (length rows) (length columns)) (* 5 *sheet-most-cells*))
             ;; a table mostly of empty places: the cells as a list
             (format out "Its cells, too far apart for a table:~%")
             (loop for (number hidden cells) in rows
                   do (loop for (c . value) in cells
                            do (format out
                                       "- ~a, row ~a :: ~a~%"
                                       (column-words c)
                                       (row-words number hidden)
                                       value)))
             (terpri out))
            (t (org-write-table-rows
                (cons (cons "" (mapcar #'column-words columns))
                      (loop for (number hidden cells) in rows
                            collect (cons (row-words number hidden)
                                          ;; the row's cells in the order of the columns, those at one place together
                                          (let ((sorted (stable-sort (copy-list cells) #'< :key #'car)))
                                            (loop for c in columns
                                                  collect (format nil "~{~a~^ / ~}"
                                                                  (remove-duplicates
                                                                   (loop while (and sorted (= (caar sorted) c))
                                                                         collect (cdr (pop sorted)))
                                                                   :test #'equal :from-end t)))))))
                out))))
    (when formulas
      (format out "Formulas, as written; the values above are their results as last saved, none worked out here:~%")
      (loop for (place . text) in formulas do (format out "- ~a :: ~a~%" place text))
      (terpri out))
    (when cut
      (format out "Only the first ~:d cells are read: from ~a on, this sheet and those after it are left out ~
(*sheet-most-cells*).~%~%"
              *sheet-most-cells* cut))))

(defun sheet-drawn-write (write-shapes out)
  "Write to OUT what is drawn over a sheet, when WRITE-SHAPES, a function of a
stream, writes anything, under the line that says so."
  (let ((shapes (with-output-to-string (s) (funcall write-shapes s))))
    (when (plusp (length shapes))
      (format out "Drawn over it:~%~a~%" shapes))))

(defun sheet-drawings-write (part out)
  "Write to OUT what the drawings over the sheet PART of the workbook being
read show, as a slide's shapes are written (SLIDE-WRITE-SHAPES): the words of
its text boxes and shapes, its charts' and diagrams' words, its pictures."
  (dolist (relation (office-related-all (office-part-relations part) "/drawing"))
    (let* ((drawing (getf relation :target))
           (tree (ooxml-read-part drawing "wsDr")))
      (when tree
        (sheet-drawn-write (lambda (s) (slide-write-shapes tree s :relations (office-part-relations drawing))) out)))))

(defparameter *sheet-header-elements*
  '(("oddHeader" . "Header") ("evenHeader" . "Header, even pages") ("firstHeader" . "Header, first page")
    ("oddFooter" . "Footer") ("evenFooter" . "Footer, even pages") ("firstFooter" . "Footer, first page"))
  "The elements of a workbook's sheet that hold the headers and footers of its
pages, each with what the note calls it.")

(defparameter *sheet-header-fields*
  '((#\P . "[page]") (#\N . "[pages]") (#\D . "[date]") (#\T . "[time]") (#\F . "[file]") (#\Z . "[directory]")
    (#\A . "[sheet]") (#\G . "[picture]"))
  "The letters that after an & in a workbook's page header stand for something
filled in as it is printed, each with how the note writes it.")

(defparameter *sheet-header-look*
  (cl-ppcre:create-scanner "^&(?:\"[^\"]*\"?|\\d{1,3}|[Kk](?:\\d\\d[-+]\\d{3}|[0-9A-Fa-f]{6})?|.|\\n)")
  "What sets the look of a workbook's page header from there on: a font, a
size, a colour, bold and the like.")

(defun sheet-header-words (code)
  "CODE, a page header or footer as an Excel workbook writes it, as words: its
left, centre and right parts, each named when it holds any, what is filled in
at printing in brackets (*SHEET-HEADER-FIELDS*), and what sets its look (&B,
&12, &\"Arial,Bold\", &KFF0000) left out."
  (let ((parts (list (list #\L "left") (list #\C "centre") (list #\R "right")))
        (part nil) (p 0) (n (length code)))
    (flet ((add (words) (push words (cddr (or part (second parts))))))
      (loop while (< p n)
            do (let* ((c (char code p))
                      (next (and (char= c #\&) (< (1+ p) n) (char-upcase (char code (1+ p)))))
                      (field (cdr (assoc next *sheet-header-fields*))))
                 (cond ((null next) (add (string c)) (incf p))
                       ((char= next #\&) (add "&") (incf p 2))
                       ((find next "LCR") (setf part (assoc next parts)) (incf p 2))
                       (field (add field) (incf p 2))
                       ;; a font in quotes, a size, a colour: RRGGBB or a theme's, 01+000
                       (t (setf p (nth-value 1 (cl-ppcre:scan *sheet-header-look* code :start p))))))))
    (format nil "~{~a~^; ~}"
            (loop for (nil name . words) in parts
                  for text = (string-trim *blank-characters* (format nil "~{~a~}" (reverse words)))
                  when (plusp (length text)) collect (format nil "~a: ~a" name text)))))

(defun sheet-headers-write (tree out)
  "Write to OUT the headers and footers the pages of TREE, a workbook's sheet,
are printed with (SHEET-HEADER-WORDS), when it has any; not those of somebody's
view of it."
  (let ((lines (loop for element in (xml-children (first (xml-local-children (xml-root tree) "headerFooter")))
                     for kind = (cdr (assoc (xml-local-name element) *sheet-header-elements* :test #'equal))
                     for words = (if kind (sheet-header-words (xml-all-text element *office-value-length-limit*)) "")
                     when (plusp (length words)) collect (format nil "- ~a :: ~a~%" kind (office-line words)))))
    (when lines (format out "Printed on its pages:~%~{~a~}~%" lines))))

(defun xlsx-sheet-kind-words (type)
  "The sentence a sheet of the relation TYPE is announced by when it is a sheet
of macros or a dialogue sheet, else the empty string."
  (cond ((search "acrosheet" type)
         (format nil "A sheet of macros (Excel 4.0): its formulas are a program, never run.~%~%"))
        ((uiop:string-suffix-p type "/dialogsheet") (format nil "A dialogue sheet.~%~%"))
        (t "")))

(defun xlsx-sheet-tree (part)
  "PART of the workbook being read, or NIL, read as a sheet of any kind (OOXML-READ-PART), as an XML tree or NIL."
  (ooxml-read-part part "worksheet" "chartsheet" "dialogsheet" "macrosheet"))

(defun xlsx-rows-p (part)
  "True when PART of the workbook being read, or NIL, has a row of cells: one said to
be a chart that has any is read as the sheet it is."
  (let ((tree (and part (office-reading-part part)))) (and tree (xml-find-all tree "row" :local t) t)))

(defun xlsx-defined-names (workbook)
  "The names WORKBOOK, an Excel workbook's main part, defines, as two lists:
each as the note lists it (NAME = WHAT IT STANDS FOR, marked hidden when it
is), and those that start macros when the workbook opens, closes or is
switched to or from (Auto_Open and its kin). Each is held to a length where
the first section lists it (OFFICE-LISTED)."
  (let ((names '()) (events '()))
    (dolist (defined (xml-find-all workbook "definedName" :local t))
      (let ((name (or (xml-attribute defined "name") "")))
        ;; each cut by itself, so that the mark of a hidden one is never cut away
        (flet ((shortened (text most) (tuatara.display:shorten-string text (max 1 most))))
          (let* ((mark (if (xml-flag-p defined "hidden") " (hidden)" ""))
                 (room (- *office-value-length-limit* (length mark) 3))
                 (shown (shortened name (floor room 2))))
            (push (format nil "~a = ~a~a" shown
                          (shortened (xml-all-text defined *office-value-length-limit*) (- room (length shown))) mark)
                  names)))
        (when (cl-ppcre:scan "(?i)^(?:_xlnm\\.)?auto_(?:open|close|activate|deactivate)" name)
          (push name events))))
    (values (nreverse names) (nreverse events))))

(defun xlsx-connections (relations)
  "The data connections of the workbook being read, by the parts its main
part's RELATIONS name: each connection's name (xl/connections.xml), each
DDE link's program and topic and each OLE link's program
\(xl/externalLinks/); none is made."
  (flet ((related (kind root) (mapcar (lambda (r) (ooxml-read-part (getf r :target) root))
                                      (office-related-all relations kind))))
    (append (loop for tree in (or (related "/connections" "connections")
                                  (list (ooxml-read-part "xl/connections.xml" "connections")))
                  append (mapcar (lambda (c) (or (xml-attribute c "name") "unnamed"))
                                 (and tree (xml-find-all tree "connection" :local t))))
            (loop for tree in (related "/externalLink" "externalLink")
                  append (append (mapcar (lambda (link)
                                           (format nil "DDE ~a ~a" (or (xml-attribute link "ddeService") "")
                                                   (or (xml-attribute link "ddeTopic") "")))
                                         (and tree (xml-find-all tree "ddeLink" :local t)))
                                 (mapcar (lambda (link) (format nil "OLE ~a" (or (xml-attribute link "progId") "")))
                                         (and tree (xml-find-all tree "oleLink" :local t))))))))

(defun office-names-by-id (relations kinds roots elements name)
  "A table of names by id from the parts of the file being read that
RELATIONS name by a type ending in one of KINDS, the first element of each one of
ROOTS (OOXML-READ-PART): of each element whose local
name is one of ELEMENTS, in turn, its id attribute to its NAME attribute."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (relation (apply #'office-related-all relations kinds) table)
      (let ((tree (apply #'ooxml-read-part (getf relation :target) roots)))
        (dolist (element elements)
          (dolist (named (and tree (xml-find-all tree element :local t)))
            (setf (gethash (or (xml-attribute named "id") "") table) (or (xml-attribute named name) ""))))))))

(defun xlsx-about-lines (sheets hidden very-hidden names connections)
  "The lines of a workbook's first section that only a workbook has: how many
SHEETS it has, HIDDEN and VERY-HIDDEN of them; the NAMES it defines and its
data CONNECTIONS, each list as OFFICE-LISTED gives it; and that its values are
those last saved."
  (with-output-to-string (s)
    (format s "- Sheets :: ~d~@[, ~d hidden~]~@[, ~d very hidden~]~%"
            sheets (and (plusp hidden) hidden) (and (plusp very-hidden) very-hidden))
    (when names
      (format s "- Defined names :: ~{~a~^, ~}~%" (mapcar #'metadata-line (office-listed names))))
    (write-string (office-connections-line connections) s)
    (format s "- Values :: as last saved with the file; no formula is worked out here~%")))

(defun xlsx-unused-strings (strings parts)
  "The words of STRINGS, a workbook's shared strings, that no cell of PARTS, the
names of its sheets' parts, uses and none shows in another string, each once, in
order: what a cell held may be left there. As a second value true when a sheet is
missing, damaged or cannot be read, so that one of its cells may use them.
Complexity: O(the sheets and STRINGS)."
  (let ((used (make-array (length strings) :element-type 'bit :initial-element 0))
        (told (make-hash-table :test 'equal)) (doubtful nil) (walked 0))
    (dolist (part parts)
      (let ((tree (and part (handler-case (office-reading-part part) (error () nil)))))
        (when (or (null tree) (assoc part (office-reading-faults *office-reading*) :test #'equal))
          (setf doubtful t))
        ;; the cells SHEET-WRITE takes, those past the most it reads too
        (dolist (row (and tree (xml-find-all tree "row" :local t)))
          (dolist (cell (xml-local-children row "c"))
            (when (zerop (mod (incf walked) 4096)) (office-check-stop))
            (when (equal (xml-attribute cell "t") "s")
              (let* ((value (first (xml-local-children cell "v")))
                     (i (and value (foreign-whole-number (xml-all-text value)))))
                (when (and i (< -1 i (length strings))) (setf (sbit used i) 1))))))))
    (loop for string across strings
          for bit across used
          when (= bit 1) do (setf (gethash string told) t))
    (values (loop for string across strings
                  unless (or (blank-text-p string) (gethash string told))
                    collect (setf (gethash string told) string))
            doubtful)))

(defun xlsx-unused-strings-section (strings doubtful)
  "The section of a workbook's note listing STRINGS, those no cell uses
\(XLSX-UNUSED-STRINGS), at most *OFFICE-MOST-LISTED*, and with DOUBTFUL that a
sheet not read may use them; the empty string for none."
  (if strings
      (office-written-text
       (lambda (s)
         (format s "* Strings no cell uses~%Kept among the workbook's shared strings; a cell may have held them ~
                    once.~:[~; A sheet of it is not whole, and may use them.~]~%~%"
                 doubtful)
         (office-write-lines s strings
                             (lambda (string)
                               (format nil "- ~a~%" (metadata-line (tuatara.display:shorten-string
                                                                    string *office-value-length-limit*)))))
         (terpri s)))
      ""))

(defun xlsx-note (path about body strings parts)
  "The note of the Excel workbook being read from PATH, once its sheets are: ABOUT,
its first section, with what is known only then (OFFICE-ABOUT-CHANGES), BODY, that
of its sheets, and those of its shared STRINGS no cell uses; PARTS, the names of the
parts its list of sheets names."
  (let ((sheets (append parts (office-unlisted-parts "xl/worksheets/" parts)
                        (office-unlisted-parts "xl/macrosheets/" parts))))
    (multiple-value-bind (unused doubtful) (xlsx-unused-strings strings sheets)
      (multiple-value-bind (hidden unread) (ooxml-parts-not-shown (office-main-part "xl/workbook.xml"))
        (office-note path
                     (office-about-changes
                      about 0 :hidden hidden :unread unread
                              :more (and unused (format nil "- Strings no cell uses :: ~:d (listed at the end)~%"
                                                        (length unused))))
                     body
                     (xlsx-unused-strings-section unused doubtful))))))

(defun xlsx-read-note (path &key octets cancel)
  "The Excel workbook at PATH as an Org note, from its OCTETS when they are
given: what the file says of itself, then each sheet in its order, a section
named as the sheet, marked when hidden or very hidden (hidden so that only a
program can show it again), a chart or a sheet of macros (never run). Its cells
as an Org table and its formulas as written, as SHEET-WRITE writes them. Values
are those last saved with the file, no formula worked out; a number is shown as
written, or as the day or time it stands for when its cell's format shows a date
or a time; at most *SHEET-MOST-CELLS* cells, the note no larger than
*OFFICE-NOTE-SIZE-LIMIT* characters. Sheets the file holds that its list of
sheets does not name are read at the end, and the shared strings no cell uses
listed after them (XLSX-UNUSED-STRINGS). CANCEL, a cons, stops the reading when
its car turns true. Signals ZIP-ERROR or an error when it cannot be read."
  (let* ((*office-reading* (office-reading-of path :octets octets :cancel cancel))
         (workbook (office-main-tree path "xl/workbook.xml" "workbook" "Excel workbook"))
         (relations (office-part-relations (office-main-part "xl/workbook.xml")))
         (strings (sheet-shared-strings relations))
         (styles (sheet-date-styles relations))
         (date1904 (let ((settings (first (xml-find-all workbook "workbookPr" :local t))))
                     (and settings (xml-flag-p settings "date1904"))))
         (sheets (xml-find-all workbook "sheet" :local t))
         ;; the people who wrote threaded comments (xl/persons/person.xml)
         (persons (office-names-by-id relations '("/person") '("personList") '("person") "displayName"))
         (about (multiple-value-bind (names events) (xlsx-defined-names workbook)
                  (flet ((states (state) (count state sheets :key (lambda (sheet) (xml-attribute sheet "state"))
                                                             :test #'equal)))
                    (office-package-about path :what "workbook" :program "Excel" :usual "xl/workbook.xml" :events events
                                          :more (xlsx-about-lines (length sheets) (states "hidden")
                                                                  (states "veryHidden") names
                                                                  (xlsx-connections relations))))))
         (left *sheet-most-cells*)
         (listed '())
         (written (make-hash-table :test 'equal)))
    (flet ((read-sheet (part out)
             (let ((tree (xlsx-sheet-tree part)))
               (cond ((null tree)
                      (format out "Its part~@[ ~a~] is not in the file.~%~%" (and part (office-line part))))
                     ((<= left 0)
                      (format out "Not read: the workbook's first ~:d cells were (*sheet-most-cells*).~%~%"
                              *sheet-most-cells*))
                     (t (decf left (sheet-write tree out strings styles date1904 left
                                                (sheet-comments part persons)))
                        (sheet-drawings-write part out)
                        (sheet-headers-write tree out))))))
      (let ((body (office-written-text
                   (lambda (s)
                     (loop for sheet in sheets
                           for n from 1
                           do (let* ((related (office-relation-with-id relations (xml-attribute sheet "r:id")))
                                     (part (office-relation-target relations (xml-attribute sheet "r:id")))
                                     (type (if related (getf related :type) ""))
                                     (state (xml-attribute sheet "state")))
                                (office-spend 80)
                                (when part (push part listed))
                                (format s "* ~a~%"
                                        (org-heading-words
                                         (format nil "Sheet ~d: ~a~@[ ~a~]" n
                                                 (org-safe-line (or (xml-attribute sheet "name") ""))
                                                 (cond ((equal state "hidden") "(hidden)")
                                                       ((equal state "veryHidden")
                                                        "(very hidden: only a program can show it again)")))))
                                (cond ((and part (gethash part written))
                                       (format s "Sheet ~d again (~a)~%~%" (gethash part written)
                                               (office-line part)))
                                      ((and (uiop:string-suffix-p type "/chartsheet") (not (xlsx-rows-p part)))
                                       (when part (setf (gethash part written) n))
                                       (format s "A chart, no cells.~%~%")
                                       (let ((tree (xlsx-sheet-tree part)))
                                         (when tree
                                           (sheet-drawings-write part s)
                                           (sheet-headers-write tree s))))
                                      (t (when part (setf (gethash part written) n))
                                         (write-string (xlsx-sheet-kind-words type) s)
                                         (read-sheet part s)))))
                     (dolist (part (append (office-unlisted-parts "xl/worksheets/" listed)
                                           (office-unlisted-parts "xl/macrosheets/" listed)))
                       (format s "* Sheet part ~a (in the file, named by no list of sheets)~%" (office-line part))
                       (read-sheet part s))))))
        (xlsx-note path about body strings
                   (mapcar (lambda (sheet) (office-relation-target relations (xml-attribute sheet "r:id"))) sheets))))))

;;; PowerPoint presentations

(defun slide-paragraph-text (paragraph)
  "The text of PARAGRAPH, a paragraph of a slide, on one line: its runs' and
fields' text joined, a line break a space; of what is given more than one way the
one shown (OFFICE-ALTERNATE-SHOWN)."
  (with-output-to-string (s)
    (labels ((walk (node)
               (let ((local (xml-local-name node)))
                 (cond ((null local))
                       ((equal local "t") (write-string (xml-all-text node) s))
                       ((equal local "br") (write-char #\Space s))
                       ((equal local "AlternateContent") (walk (office-alternate-shown node)))
                       (t (mapc #'walk (xml-children node)))))))
      (mapc #'walk (xml-children paragraph)))))

(defun slide-shown (node name)
  "The elements called NAME, whatever their prefix, that NODE of a slide holds in what
the note has of it (OFFICE-ELEMENTS-READ, OFFICE-ALTERNATE-SHOWN), none of one within
another."
  (office-elements-read node name #'office-alternate-shown :outermost t))

(defparameter *slide-shapes* '("sp" "grpSp" "graphicFrame" "pic" "cxnSp" "contentPart")
  "The elements of a slide that are drawn, their names without a prefix.")

(defun slide-shape-own (shape name)
  "The first element called NAME, whatever its prefix, that SHAPE of a slide
\(*SLIDE-SHAPES*) holds in what the note has of it (OFFICE-ALTERNATE-SHOWN), those of
a shape within it left out; NIL for none."
  (labels ((walk (node)
             (let ((local (xml-local-name node)))
               (cond ((null local) nil)
                     ((string= local name) node)
                     ((member local *slide-shapes* :test #'string=) nil)
                     ((string= local "AlternateContent") (walk (office-alternate-shown node)))
                     (t (some #'walk (xml-children node)))))))
    (some #'walk (xml-children shape))))

(defun slide-cell-text (cell)
  "The text of CELL, a cell of a table on a slide, on one line as an Org table
holds it, its length taken from the room left for the note (OFFICE-VALUE); as
hidden when a merged cell covers it."
  (office-marked-text (office-line (format nil "~{~a~^ ~}"
                                           (mapcar (lambda (p) (string-trim " " (slide-paragraph-text p)))
                                                   (slide-shown cell "p"))))
                      (and (or (xml-flag-p cell "hMerge") (xml-flag-p cell "vMerge")) '(:hidden))))

(defun slide-placeholder (shape)
  "The kind of placeholder SHAPE of a slide is (title, ctrTitle, body), or NIL
for a shape of its own; a placeholder of no kind given is body."
  (let ((placeholder (first (xml-find-all (slide-shape-own shape "nvSpPr") "ph" :local t))))
    (and placeholder (or (xml-attribute placeholder "type") "body"))))

(defun slide-title-p (shape)
  "True when SHAPE is a slide's title."
  (member (slide-placeholder shape) '("title" "ctrTitle") :test #'equal))

(defun slide-item (out text level)
  "Write to OUT TEXT, a paragraph of a slide, as an item of a list indented by
its LEVEL (at most 8), its length taken from the room left for the note
\(OFFICE-SPEND) as written, after it is kept from markup; nothing for an empty
one."
  (let ((line (org-safe-line text)))
    (office-spend (length line))
    (when (plusp (length line))
      (format out "~a- ~a~%" (spaces (* 2 (min 8 level))) line))))

(defun slide-write-as-note (out heading hidden title write-text write-notes &optional comments)
  "Write to OUT a slide of a presentation being read: a heading, HEADING
\(Slide 3), marked (hidden) when HIDDEN is true, with its TITLE when it has
one; then what WRITE-TEXT, a function of a stream, writes to it; then what
WRITE-NOTES, one too or NIL, writes, under a heading Speaker notes of its own
when it writes anything; then COMMENTS, the reviewers' comments on it, each
\(AUTHOR DATE TEXT), under a heading Comments."
  (format out "* ~a~%" (org-heading-words (format nil "~a~:[~; (hidden)~]~@[: ~a~]" heading hidden
                                                  (and (plusp (length title)) (office-line title)))))
  (funcall write-text out)
  (let ((notes (and write-notes (with-output-to-string (s) (funcall write-notes s)))))
    (when (plusp (length notes))
      (format out "** Speaker notes~%~a" notes)))
  (when comments
    (format out "** Comments~%")
    (office-write-lines out comments
                        (lambda (comment)
                          (destructuring-bind (author date text) comment
                            (format nil "- By ~a~@[, ~a~] :: ~a~%"
                                    (office-term (if (plusp (length author)) author "someone"))
                                    (and date (plusp (length date)) (office-term date))
                                    (office-line text))))))
  (terpri out))

(defun slide-described (names)
  "The title and the words that describe a shape or a picture of a slide, of NAMES,
its cNvPr or NIL; NIL for none."
  (and names (office-described (list (xml-attribute names "title") (xml-attribute names "descr")))))

(defun slide-write-shapes (tree out &key notes relations)
  "Write to OUT the text of the shapes of TREE, a slide or its notes, in
their order, as Org text, each paragraph an item of a list, indented by its
level; a table an Org table; a picture [picture: its description]; a chart or
a diagram an item [chart] or [diagram] with the words of the part one of
RELATIONS names for it under it (OFFICE-GRAPHIC-WORDS); what describes a shape an
item [a drawing: WORDS]; the title left out (it is the heading). With NOTES, TREE
is a notes page, whose number is left out and which has no title."
  (labels ((paragraphs (shape)
             (dolist (paragraph (slide-shown shape "p"))
               (let ((look (first (xml-local-children paragraph "pPr"))))
                 (slide-item out (string-trim " " (slide-paragraph-text paragraph))
                             (or (foreign-whole-number (xml-attribute look "lvl")) 0)))))
           (described (names)
             (let ((words (slide-described names)))
               (when words (format out "- ~a~%" (office-drawing-words words)))))
           (described-within (shape own)
             ;; of the shapes within one that is not gone through for them
             (dolist (names (slide-shown shape "cNvPr")) (unless (eq names own) (described names))))
           (walk (node)
             (let ((local (xml-local-name node)))
               (cond ((null local))
                     ((equal local "sp")
                      (unless (if notes (equal (slide-placeholder node) "sldNum") (slide-title-p node))
                        (paragraphs node))
                      (described-within node nil))
                     ((equal local "tbl")
                      (fresh-line out)
                      (org-write-table-rows (loop for row in (xml-local-children node "tr")
                                                  collect (mapcar #'slide-cell-text (xml-local-children row "tc")))
                                            out))
                     ((equal local "graphicFrame")
                      (described (slide-shape-own node "cNvPr"))
                      (multiple-value-bind (graphic words more) (office-graphic-words node relations)
                        (if graphic
                            (progn (slide-item out (format nil "[~(~a~)]" graphic) 0)
                                   (dolist (word words) (slide-item out word 1))
                                   (when (plusp more)
                                     (slide-item out (format nil "And ~:d more (*office-most-listed*)" more) 1))
                                   (described-within node (slide-shape-own node "cNvPr")))
                            (mapc #'walk (xml-children node)))))
                     ((equal local "pic")
                      (let ((names (slide-shape-own node "cNvPr")))
                        (format out "- ~a~%"
                                (office-picture-words nil (or (slide-described names)
                                                              (and names (xml-attribute names "name")))))
                        (described-within node names)))
                     ;; the same content more than one way: the first, what a program that reads it shows
                     ((equal local "AlternateContent")
                      (let ((choice (office-alternate-shown node)))
                        (when choice (mapc #'walk (xml-children choice)))))
                     (t (when (member local '("grpSp" "cxnSp") :test #'equal)
                          (described (slide-shape-own node "cNvPr")))
                        (mapc #'walk (xml-children node)))))))
    (walk tree)))

(defun slide-comments (part authors)
  "The reviewers' comments on the slide PART of the presentation being read,
each (AUTHOR DATE TEXT), in order, from the parts its relations name for them,
older comments and newer ones alike; AUTHORS, a table of the authors' names
by id."
  (loop for relation in (office-related-all (office-part-relations part) "/comments")
        append (let ((tree (ooxml-read-part (getf relation :target) "cmLst")))
                 (loop for comment in (and tree (xml-find-all tree "cm" :local t))
                       for text = (first (xml-local-children comment "text"))
                       collect (list (gethash (or (xml-attribute comment "authorId") "") authors "")
                                     (or (xml-attribute comment "dt") (xml-attribute comment "created"))
                                     (string-trim " " (if text
                                                          (xml-all-text text)
                                                          (format nil "~{~a~^ ~}"
                                                                  (mapcar #'slide-paragraph-text
                                                                          (slide-shown comment "p"))))))))))

(defun slide-write (part number hidden out authors)
  "Write to OUT the slide PART of the presentation being read, its NUMBER in
order, HIDDEN when it is hidden: a heading with its title, its text
\(SLIDE-WRITE-SHAPES), its speaker notes and its reviewers' comments
\(SLIDE-COMMENTS, AUTHORS as there) under headings of their own."
  (let* ((tree (ooxml-read-part part "sld"))
         (title (and tree (format nil "~{~a~^ ~}"
                                  (loop for shape in (slide-shown tree "sp")
                                        when (slide-title-p shape)
                                        append (loop for p in (slide-shown shape "p")
                                                     for text = (string-trim " " (slide-paragraph-text p))
                                                     when (plusp (length text)) collect text)))))
         (hidden (or hidden (and tree (member (xml-attribute (xml-root tree) "show") '("0" "false") :test #'equal))))
         (notes (and tree (office-related (office-part-relations part) "/notesSlide")))
         (notes-tree (and notes (ooxml-read-part (getf notes :target) "notes"))))
    (slide-write-as-note out
                         (if number
                             (format nil "Slide ~d" number)
                             (format nil "Slide part ~a (in the file, named by no list of slides)"
                                     (office-line part)))
                         hidden title
                         (if tree
                             (lambda (s) (slide-write-shapes tree s :relations (office-part-relations part)))
                             (lambda (s) (format s "Its part is not in the file.~%")))
                         (and notes-tree (lambda (s) (slide-write-shapes notes-tree s :notes t)))
                         (and tree (slide-comments part authors)))))

(defun pptx-read-note (path &key octets cancel)
  "The PowerPoint presentation at PATH as an Org note, from its OCTETS when they
are given: what the file says of itself, then each slide in its order, a heading
with its number and title, marked (hidden) when it is not shown in the show. Its
text in the order of its shapes, as SLIDE-WRITE-SHAPES writes it. Its speaker
notes under a heading of their own. A slide its list names again is said to be
the one named before, not written again. Slides the file holds that its list of
slides does not name are read at the end. The note is no larger than
*OFFICE-NOTE-SIZE-LIMIT* characters; CANCEL, a cons, stops the reading when its
car turns true. Signals ZIP-ERROR or an error when it cannot be read."
  (let* ((*office-reading* (office-reading-of path :octets octets :cancel cancel))
         (presentation (office-main-tree path "ppt/presentation.xml" "presentation" "PowerPoint presentation"))
         (main (office-main-part "ppt/presentation.xml"))
         (relations (office-part-relations main))
         ;; the authors of comments, older and newer (ppt/commentAuthors.xml, ppt/authors.xml)
         (authors (office-names-by-id relations '("/commentAuthors" "/authors") '("cmAuthorLst" "authorLst")
                                      '("cmAuthor" "author") "name"))
         (about (office-package-about path :what "presentation" :program "PowerPoint" :usual "ppt/presentation.xml"))
         (listed (make-hash-table :test 'equal))
         (body (office-written-text
                (lambda (s)
                  (loop for id in (xml-find-all presentation "sldId" :local t)
                        for n from 1
                        do (let* ((part (office-relation-target relations (xml-attribute id "r:id")))
                                  (before (and part (gethash part listed))))
                             (office-spend 80)
                             (cond (before (format s "* Slide ~d: slide ~d again (~a)~%~%" n before
                                                   (office-line part)))
                                   (t (when part (setf (gethash part listed) n))
                                      (slide-write (or part "") n nil s authors)))))
                  (dolist (part (office-unlisted-parts "ppt/slides/"
                                                       (loop for part being the hash-keys of listed collect part)))
                    (slide-write part nil nil s authors))))))
    (office-note path (multiple-value-bind (hidden unread) (ooxml-parts-not-shown main)
                        (office-about-changes about 0 :hidden hidden :unread unread))
                 body)))
