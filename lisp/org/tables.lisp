;;;; lisp/org/tables.lisp --- Org's tables: aligned as Org aligns them, TAB and RET between their fields.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; In an Org table (lines beginning with |), TAB aligns it and goes to the
;;;; next field, a new row made after the last; S-TAB goes back a field; RET
;;;; goes to the row below, a new one made at the end or before a rule; C-c
;;;; C-c aligns it. A column of numbers is aligned right, as Org aligns it,
;;;; and <l>, <c> or <r> alone in a field aligns its column so. |- becomes a
;;;; rule as wide as the table. M-j and M-k move the row, M-h and M-l the
;;;; column, M-H deletes the column and M-L inserts one, M-S-up deletes the
;;;; row and M-S-down inserts one, C-c - puts a rule below: each one step to
;;;; undo.

(in-package #:tuatara.defaults)

(define-record (org-table-model (:conc-name org-table-))
  "An Org table as its fields: INDENT, the white space before its rows. ROWS,
each :RULE or a list of its fields' text. ROW, FIELD and OFFSET, where point is
\(the row, the field, the character of the field's text, or :START before the
spaces that align it). BEGIN and END, the characters of its rows in the text.
NEWLINE, true when they end with one. FORMULAS, the formulas of its first
#+TBLFM: line, MORE-FORMULAS those of each further one, a list for each,
FORMULAS-END where the last of these lines ends (NIL when it has none),
FORMULAS-CHANGED true when they are to be written."
  (indent nil :documentation "The white space before the rows of an Org table.")
  (rows nil :documentation "The rows of an Org table, each :RULE or a list of the text of its fields.")
  (row nil :documentation "The row of an Org table where point is.")
  (field nil :documentation "The field of an Org table where point is.")
  (offset nil
          :documentation "Where point is in its field: a character of the field's text, or :START before the spaces
that align it.")
  (begin nil :documentation "The character of the text where the rows of an Org table begin.")
  (end nil :documentation "The character of the text where the rows of an Org table end.")
  (newline nil :documentation "True when the rows of an Org table end with a line end.")
  (formulas nil :documentation "The formulas of the first #+TBLFM: line of an Org table.")
  (more-formulas nil :documentation "The formulas of each further #+TBLFM: line of an Org table, a list for each.")
  (formulas-end nil :documentation "Where the last #+TBLFM: line of an Org table ends, or NIL when it has none.")
  (formulas-changed nil :documentation "True when the formulas of an Org table are to be written."))

(defun org-table-at (tree text position)
  "The Org table (not a table.el one) of TREE, a parse of TEXT, whose rows hold
the line of the character POSITION, or NIL."
  (let ((line-start (string-line-start text position)))
    (org-node-at tree line-start
                 (lambda (node)
                   (and (eq (org-node-type node) 'table) (eq (org-property node :type) 'org)
                        (org-node-contents-begin node) (org-node-contents-end node)
                        (<= (org-node-contents-begin node) line-start) (< line-start (org-node-contents-end node)))))))

(defun org-table-rule-line-p (line)
  "True when LINE is a table's rule: | then -, and nothing after them but what
rules are drawn with. A row begun |-12.50 | rent | holds fields."
  (cl-ppcre:scan "^[ \\t]*\\|-[-+|: \\t]*$" line))

(defun org-table-line-fields (line)
  "The raw fields of the table row LINE, each (START . END) of LINE: what is between its bars."
  (let* ((first-bar (position #\| line))
         (trimmed-end (length (string-right-trim *org-blanks* line)))
         (fields '()))
    (when first-bar
      (loop with start = (1+ first-bar)
            for bar = (position #\| line :start start)
            do (if bar
                   (progn (push (cons start bar) fields) (setf start (1+ bar)))
                   (progn (when (< start trimmed-end) (push (cons start (length line)) fields))
                          (loop-finish)))))
    (nreverse fields)))

(defun org-table-read (text table position)
  "TABLE, a table node of TEXT, as an ORG-TABLE-MODEL, point at the character POSITION."
  (let* ((begin (org-node-contents-begin table))
         (end (org-node-contents-end table))
         (newline (and (< begin end) (char= (char text (1- end)) #\Newline)))
         (lines (uiop:split-string (subseq text begin (if newline (1- end) end)) :separator '(#\Newline)))
         (indent (let ((first (first lines))) (subseq first 0 (or (position #\| first) 0))))
         (row 0) (field 0) (offset 0)
         (tblfm (org-property table :tblfm)))
    (loop for line in lines
          for line-start = begin then (+ line-start (length previous) 1)
          for previous = line
          for index from 0
          when (and (<= line-start position) (<= position (+ line-start (length line))))
            do (let ((at (- position line-start)))
                 (setf row index
                       field (max 0 (1- (count #\| line :end at))))
                 (let ((raw (nth field (org-table-line-fields line))))
                   (setf offset (if raw
                                    (let ((content-start (or (position-if-not #'space-or-tab-char-p line
                                                                              :start (car raw) :end (cdr raw))
                                                             (cdr raw))))
                                      (max 0 (- at content-start)))
                                    0)))))
    (make-org-table-model
     :indent indent :row row :field field :offset offset :begin begin :end end :newline newline
     :formulas (org-table-formula-texts (or (first tblfm) ""))
     :more-formulas (mapcar #'org-table-formula-texts (rest tblfm))
     :formulas-end (and tblfm
                        (loop with at = end
                              repeat (length tblfm)
                              do (setf at (min (length text) (1+ (string-line-end text at))))
                              finally (return at)))
     :rows (loop for line in lines
                 collect (if (org-table-rule-line-p line)
                             :rule
                             (loop for (s . e) in (org-table-line-fields line)
                                   collect (string-trim *org-blanks* (subseq line s e))))))))

(defun org-table-columns (model)
  "How many columns MODEL's table has: the fields of its longest row."
  (or (loop for row in (org-table-rows model) unless (eq row :rule) maximize (length row)) 0))

(defun org-string-columns (string &optional (descriptive *org-link-descriptive*))
  "How many columns STRING, a table's field, takes on screen: a link as its
label ([[target][label]] as label, [[target]] as target), and a macro call
with arguments as them ({{{R(John Otago)}}} as John Otago), while links are shown so
\(DESCRIPTIVE, true by default when *ORG-LINK-DESCRIPTIVE* is)."
  (let ((shown string))
    (when descriptive
      (setf shown (org-links-as-labels shown))
      (when (search "{{{" shown)
        (setf shown (cl-ppcre:regex-replace-all *org-macro-call-re* shown "\\2"))))
    (tuatara.display:string-columns shown)))

(defun org-table-number-p (field)
  "True when FIELD reads as a number. Complexity: O(the length of FIELD)."
  ;; the signs before the first digit hold no digit, so that no run of digits is tried split each way
  (cl-ppcre:scan #.(concatenate 'string "(?i)^(?:[<>]?[-+^.]*[0-9][-+^.0-9eEdDx()%:]*|[<>]?[-+]?0x[0-9a-f]+"
                                "|[<>]?[-+]?[0-9]+#[0-9a-z]+|nan|[-+u]?inf)$")
                 field))

(defun org-table-cookie-p (field)
  "True when FIELD is an alignment or width cookie: <l>, <c>, <r>, <10>, <l10>."
  (cl-ppcre:scan "^<[lrc]?[0-9]*>$" field))

(defun org-column-alignment (fields)
  "How a table column holding FIELDS is aligned, :LEFT, :RIGHT or :CENTRE: as
its <l>, <r> or <c> says, else right when half or more of its fields that are
not empty are numbers."
  (let ((cookie (find-if (lambda (f) (and (org-table-cookie-p f) (> (length f) 2) (alpha-char-p (char f 1))))
                         fields)))
    (if cookie
        (ecase (char-downcase (char cookie 1)) (#\l :left) (#\r :right) (#\c :centre))
        (let* ((filled (remove-if (lambda (f) (or (string= f "") (org-table-cookie-p f))) fields))
               (numbers (count-if #'org-table-number-p filled)))
          (if (and filled (>= numbers (* 1/2 (length filled)))) :right :left)))))

(defun org-row-field (row column)
  "The field of ROW, a vector of a table's fields, in COLUMN; \"\" past its last."
  (if (< column (length row)) (svref row column) ""))

(defun org-table-alignments (rows columns)
  "How each of COLUMNS columns of ROWS, each a vector of fields or :RULE, is
aligned, :LEFT, :RIGHT or :CENTRE, as ORG-COLUMN-ALIGNMENT decides."
  (loop for column below columns
        collect (org-column-alignment (loop for row in rows
                                            unless (eq row :rule)
                                              collect (org-row-field row column)))))

(defun org-table-render (model &optional (descriptive *org-link-descriptive*))
  "MODEL's table aligned, as text, and where point goes in it, as a character
after its BEGIN. Each field is measured once, links in it as labels when
DESCRIPTIVE (a buffer's own choice, ORG-LINKS-DESCRIPTIVE-P)."
  (let* ((rows (loop for row in (org-table-rows model)
                     collect (if (eq row :rule) row (coerce row 'simple-vector))))
         (shown (loop for row in rows
                      collect (if (eq row :rule)
                                  row
                                  (map 'simple-vector (lambda (field) (org-string-columns field descriptive)) row))))
         (columns (org-table-columns model))
         (widths (loop for column below columns
                       collect (max 1 (loop for row in shown
                                            unless (eq row :rule)
                                              maximize (if (< column (length row)) (svref row column) 0)))))
         (alignments (org-table-alignments rows columns))
         (indent (org-table-indent model))
         (point 0))
    (values
     (with-output-to-string (out)
       (loop for row in rows
             for row-columns in shown
             for index from 0
             do (when (plusp index) (write-char #\Newline out))
                (write-string indent out)
                (write-char #\| out)
                (when (and (= index (org-table-row model)) (or (eq row :rule) (zerop columns)))
                  (setf point (file-position out)))
                (if (eq row :rule)
                    (progn (loop for width in widths
                                 for first = t then nil
                                 do (unless first (write-char #\+ out))
                                    (write-string (make-string (+ width 2) :initial-element #\-) out))
                           (write-char #\| out))
                    (progn
                      (loop for column below columns
                            for width in widths
                            for alignment in alignments
                            for field = (org-row-field row column)
                            for room = (- width (if (< column (length row-columns)) (svref row-columns column) 0))
                            for left = (case alignment (:right room) (:centre (floor room 2)) (t 0))
                            do (write-char #\Space out)
                               (when (and (= index (org-table-row model))
                                          (= column (min (org-table-field model) (1- columns))))
                                 ;; gone to (:START), the field's start, before what aligns it, as Org goes there
                                 (setf point (if (eq (org-table-offset model) :start)
                                                 (file-position out)
                                                 (+ (file-position out) left
                                                    (min (org-table-offset model) (length field))))))
                               (write-string (spaces left) out)
                               (write-string field out)
                               (write-string (spaces (- room left)) out)
                               (write-string " |" out))
                      (when (zerop columns) (write-char #\| out))
                      (when (and (= index (org-table-row model)) (>= (org-table-field model) columns))
                        (setf point (file-position out))))))
       (when (org-table-newline model) (write-char #\Newline out)))
     point)))

(defun org-table-write (parse model)
  "Put MODEL's table, aligned, in place of its rows of PARSE (an ORG-PARSE) in
its buffer (its #+TBLFM: lines too when its formulas changed), one step to
undo, point where MODEL has it. Refused when the buffer changed since PARSE
\(ORG-TABLE-ASK carries a table across a question), the table left as it is."
  (unless (eql (org-parse-version parse) (tuatara.buffer:buffer-version (org-parse-buffer parse)))
    (refuse "The table changed while you answered: it is left as it is"))
  (multiple-value-bind (new point)
      (org-table-render model (org-links-descriptive-p (org-parse-buffer parse)))
    (let ((begin (org-table-begin model)) (end (org-table-end model)))
      (when (org-table-formulas-changed model)
        (let ((formulas (remove nil (cons (org-table-formulas model) (org-table-more-formulas model)))))
          (setf new (concatenate 'string new (if (org-table-newline model) "" (string #\Newline))
                                 (format nil "~:{~a#+TBLFM: ~{~a~^::~}~%~}"
                                         (loop for line in formulas collect (list (org-table-indent model) line))))
                end (or (org-table-formulas-end model) end))
          (when (and (not (org-table-newline model)) (null formulas))
            (setf new (string-right-trim '(#\Newline) new)))))
      (if (string= new (subseq (org-parse-text parse) begin end))
          (setf (tuatara.buffer:buffer-point (org-parse-buffer parse)) (org-parse-octet parse (+ begin point)))
          (org-replace-chars parse begin end new :point (+ begin point))))))

(defun org-table-ask (parse model ask)
  "Ask by calling ASK, a function of no arguments that waits for an answer,
while MODEL's table, read from PARSE, may have text around it changed
\(ORG-ASK-KEEPING-PLACES): two values, the answer and the parse to write MODEL
into, MODEL's places moved to it. Refused when the table itself changed
meanwhile, the table left as it is."
  (multiple-value-bind (answer after places)
      (org-ask-keeping-places
       parse (list (cons (org-table-begin model) (or (org-table-formulas-end model) (org-table-end model)))) ask)
    (let ((begin (first places)))
      (unless begin
        (refuse "The table changed while you answered: it is left as it is"))
      (let ((shift (- begin (org-table-begin model))))
        (incf (org-table-begin model) shift)
        (incf (org-table-end model) shift)
        (when (org-table-formulas-end model)
          (incf (org-table-formulas-end model) shift)))
      (values answer after))))

(defmacro with-org-table ((parse model) &body body)
  "Run BODY with MODEL the Org table point is in as an ORG-TABLE-MODEL and PARSE
the ORG-PARSE of the current buffer it was read from, then write the table
back aligned into PARSE; true when point was in a table. In a large note
PARSE is of the part holding the table alone (ORG-PARSE-AT-NOW), so that a key
in a table waits for no parse of the whole file. BODY that asks
something sets PARSE to the parse ORG-TABLE-ASK gives. BODY returning
:NOT-DONE leaves the table as it was. A line that does not begin with | is no
table's, and the file is not parsed for it."
  (let ((buffer (gensym)) (text (gensym)) (position (gensym)) (table (gensym)) (result (gensym)))
    `(let* ((,buffer (current-buffer))
            (,parse (and (uiop:string-prefix-p "|" (string-left-trim *org-blanks* (buffer-line-head ,buffer (point))))
                         (org-parse-at-now ,buffer (point)))))
       (when ,parse
         (let* ((,text (org-parse-text ,parse))
                (,position (org-parse-point ,parse))
                (,table (org-table-at (org-parse-tree ,parse) ,text ,position)))
           (when ,table
             (let* ((,model (org-table-read ,text ,table ,position))
                    (,result (progn ,@body)))
               (unless (eq ,result :not-done) (org-table-write ,parse ,model))
               t)))))))

(defun org-table-data-row-p (model index)
  "True when MODEL's row INDEX is a row of fields, not a rule."
  (let ((row (nth index (org-table-rows model))))
    (and row (not (eq row :rule)))))

(defun org-table-insert-empty-row (model index)
  "Put an empty row in MODEL's table before its row INDEX, the formulas'
references to the rows after it moved on one (ORG-TABLE-FIX-FORMULAS)."
  (let ((empty (make-list (max 1 (org-table-columns model)) :initial-element ""))
        (number (org-table-data-row-number model index)))
    (setf (org-table-rows model)
          (append (subseq (org-table-rows model) 0 index) (list empty) (nthcdr index (org-table-rows model))))
    (org-table-fix-formulas model "@" '() :limit (1- number) :delta 1)))

(defun org-formula-fixed (formula key replace limit delta)
  "FORMULA, the text of one of a table's formulas, with its references of KEY,
\"$\" for columns or \"@\" for rows, renumbered as Org renumbers them when the
table's columns or rows change: a number written after KEY that REPLACE, an
alist of (OLD . NEW) strings, holds made NEW; else one above LIMIT moved by
DELTA. A relative reference ($-1, @+2), one by its end ($>) or by a rule (@I)
is left alone, as is any within remote() and one of more than nine digits."
  (cl-ppcre:regex-replace-all (if (string= key "$") "remote\\([^)]*\\)|\\$([0-9]+)" "remote\\([^)]*\\)|@([0-9]+)")
                              formula
                              (lambda (match number)
                                (cond ((null number) match)
                                      ((assoc number replace :test #'string=)
                                       (concatenate 'string key (cdr (assoc number replace :test #'string=))))
                                      ;; a number of more digits than any table has rows or columns is left as written
                                      ((and limit (<= (length number) 9) (> (parse-integer number) limit))
                                       (format nil "~a~d" key (+ (parse-integer number) delta)))
                                      (t match)))
                              :simple-calls t))

(defun org-table-fix-formulas (model key replace &key limit delta remove)
  "Renumber the references of KEY, \"$\" or \"@\", in the formulas of all the
#+TBLFM: lines of MODEL's table after its columns or rows changed, as Org does (ORG-FORMULA-FIXED): with
REMOVE, the number of a column or row deleted, the formulas filling a field of
it are taken out first, and the references to it read $INVALID or @INVALID,
which no formula reads. The #+TBLFM: lines are written again when they changed."
  (let* ((lines (cons (org-table-formulas model) (org-table-more-formulas model)))
         (gone (and remove
                    (cl-ppcre:create-scanner (if (string= key "$")
                                                 (format nil "^\\s*(?:@[0-9]+)?\\$~d\\s*=" remove)
                                                 (format nil "^\\s*@~d\\$[0-9]+\\s*=" remove)))))
         (fixed (loop for formulas in lines
                      collect (loop for formula in formulas
                                    unless (and gone (cl-ppcre:scan gone formula))
                                      collect (org-formula-fixed formula key replace limit delta)))))
    (unless (equal fixed lines)
      (setf (org-table-formulas model) (first fixed)
            (org-table-more-formulas model) (rest fixed)
            (org-table-formulas-changed model) t))))

(defun org-table-go (model row field)
  "Put MODEL's point at the start of field FIELD of row ROW, before the spaces that align its text."
  (setf (org-table-row model) row (org-table-field model) field (org-table-offset model) :start))

(defun org-table-map-rows (model function)
  "Put in place of each row of fields of MODEL's table what FUNCTION, given
the row's fields as a list, returns, its rules left as they are."
  (setf (org-table-rows model)
        (loop for row in (org-table-rows model)
              collect (if (eq row :rule) row (funcall function row)))))

(defun org-table-pad-rows (model)
  "Give every row of MODEL's table as many fields as its longest has."
  (let ((columns (org-table-columns model)))
    (org-table-map-rows model (lambda (row) (append row (make-list (- columns (length row)) :initial-element ""))))))

(defun org-table-field-text (text)
  "TEXT, Org text, as a field of an Org table holds it: on one line (an Org
line break and each line end a space), each | written \\vert{}, which shows
as |."
  (cl-ppcre:regex-replace-all "\\|" (substitute #\Space #\Newline (cl-ppcre:regex-replace-all "\\\\\\\\\\n" text " "))
                              "\\\\vert{}"))

(defun org-write-table-rows (rows out &key (indent "") (rule t))
  "Write ROWS to OUT as an Org table, each a list of its fields' Org text
\(ORG-TABLE-FIELD-TEXT), each line beginning with INDENT, with RULE a rule
under the first row when there are more, and an empty line after."
  (loop for row in rows
        for first = t then nil
        do (format out "~a|~{ ~a |~}~%" indent (mapcar #'org-table-field-text row))
           (when (and rule first (rest rows)) (format out "~a|-~%" indent)))
  (terpri out))

;;; Commands, and what TAB, S-TAB, RET and C-c C-c do in a table

(defun org-table-next-field ()
  "In an Org table: align it and go to the next field, a new row made after the last; true when in one."
  (with-org-table (parse model)
    (org-table-maybe-eval-formula model)
    (let ((row (org-table-row model)) (columns (org-table-columns model)))
      (cond ((and (org-table-data-row-p model row) (< (1+ (org-table-field model)) columns))
             (org-table-go model row (1+ (org-table-field model))))
            (t (let ((next (loop for index from (1+ row) below (length (org-table-rows model))
                                 when (org-table-data-row-p model index) return index)))
                 (unless next
                   (setf next (1+ row))
                   (org-table-insert-empty-row model next))
                 (org-table-go model next 0)))))))

(defun org-table-previous-field ()
  "In an Org table: align it and go back to the previous field; true when in one."
  (with-org-table (parse model)
    (let* ((row (org-table-row model))
           (field (min (org-table-field model) (org-table-columns model))))
      (if (and (org-table-data-row-p model row) (plusp field))
          (org-table-go model row (1- field))
          (let ((previous (loop for index from (1- row) downto 0
                                when (org-table-data-row-p model index) return index)))
            (if previous
                (org-table-go model previous (1- (max 1 (length (nth previous (org-table-rows model))))))
                (message "Cannot move to the previous table field")))))))

(defun org-table-next-row ()
  "In an Org table: align it and go to the same field of the row below, a new
row made at the end or before a rule; true when in one."
  (with-org-table (parse model)
    (org-table-maybe-eval-formula model)
    (let ((row (org-table-row model))
          (field (min (org-table-field model) (max 0 (1- (org-table-columns model))))))
      (unless (org-table-data-row-p model (1+ row))
        (org-table-insert-empty-row model (1+ row)))
      (org-table-go model (1+ row) field))))

(define-command org-table-align ()
  "Align the Org table point is in: each column as
wide as its widest field, numbers to the right, rules as wide as the table.
A field holding =FORMULA or :=FORMULA makes it a formula of the table, worked out."
  (unless (with-org-table (parse model) (org-table-maybe-eval-formula model) model)
    (message "Not in a table")))

(define-command org-table-insert-hline ()
  "Put a rule below the row point is in, in an Org table (\\`C-c -')."
  (unless (with-org-table (parse model)
            (let ((row (org-table-row model)))
              (setf (org-table-rows model)
                    (append (subseq (org-table-rows model) 0 (1+ row)) (list :rule) (nthcdr (1+ row)
                                                                                            (org-table-rows model))))))
    (message "Not in a table")))

(defun org-table-move-row (by)
  "Move the row point is in BY rows (-1 up, 1 down) in the Org table, the
formulas' references to the two rows swapped; true when in one."
  (with-org-table (parse model)
    (let* ((rows (org-table-rows model)) (row (org-table-row model)) (other (+ row by)))
      (if (or (minusp other) (>= other (length rows)))
          (progn (message "Cannot move row further") :not-done)
          (progn (when (and (org-table-data-row-p model row) (org-table-data-row-p model other))
                   (let ((from (princ-to-string (org-table-data-row-number model row)))
                         (to (princ-to-string (org-table-data-row-number model other))))
                     (org-table-fix-formulas model "@" (list (cons from to) (cons to from)))))
                 (rotatef (nth row rows) (nth other rows))
                 (setf (org-table-row model) other))))))

(defun org-table-move-column (by)
  "Move the column point is in BY columns (-1 left, 1 right) in the Org table,
the formulas' references to the two columns swapped; true when in one."
  (with-org-table (parse model)
    (org-table-pad-rows model)
    (let* ((field (org-table-field model)) (other (+ field by)) (columns (org-table-columns model)))
      (if (or (>= field columns) (minusp other) (>= other columns))
          (progn (message "Cannot move column further") :not-done)
          (progn (dolist (row (org-table-rows model))
                   (unless (eq row :rule) (rotatef (nth field row) (nth other row))))
                 (let ((from (princ-to-string (1+ field))) (to (princ-to-string (1+ other))))
                   (org-table-fix-formulas model "$" (list (cons from to) (cons to from))))
                 (org-table-go model (org-table-row model) other))))))

(defun org-table-delete-column ()
  "Delete the column point is in, in the Org table, with the formulas filling
it; the references to it read $INVALID, those to the columns after it are
moved back one. True when in one."
  (with-org-table (parse model)
    (org-table-pad-rows model)
    (let ((field (min (org-table-field model) (1- (org-table-columns model)))))
      (when (>= field 0)
        (org-table-map-rows model (lambda (row) (append (subseq row 0 field) (nthcdr (1+ field) row))))
        (org-table-fix-formulas model "$" (list (cons (princ-to-string (1+ field)) "INVALID"))
                                :limit (1+ field) :delta -1 :remove (1+ field))
        (org-table-go model (org-table-row model) (max 0 (min field (1- (org-table-columns model)))))))))

(defun org-table-insert-column ()
  "Put an empty column before the one point is in, in the Org table, the
formulas' references to it and those after it moved on one; true when in one."
  (with-org-table (parse model)
    (org-table-pad-rows model)
    (let ((field (min (org-table-field model) (org-table-columns model))))
      (org-table-map-rows model (lambda (row) (append (subseq row 0 field) (list "") (nthcdr field row))))
      (org-table-fix-formulas model "$" '() :limit field :delta 1)
      (org-table-go model (org-table-row model) field))))

(defun org-table-kill-row ()
  "Delete the row point is in, in the Org table, point to the same field of the
row after, with the formulas filling a field of it; the references to it read
@INVALID, those to the rows after it are moved back one. True when in one."
  (with-org-table (parse model)
    (let ((row (org-table-row model)) (rows (org-table-rows model)))
      (if (= 1 (length rows))
          (progn (message "Cannot delete the only row of a table: delete the line instead") :not-done)
          (progn (when (org-table-data-row-p model row)
                   (let ((number (org-table-data-row-number model row)))
                     (org-table-fix-formulas model "@" (list (cons (princ-to-string number) "INVALID"))
                                             :limit number :delta -1 :remove number)))
                 (setf (org-table-rows model) (append (subseq rows 0 row) (nthcdr (1+ row) rows)))
                 (setf (org-table-row model) (min row (1- (length (org-table-rows model))))))))))

(defun org-table-insert-row ()
  "Put an empty row above the one point is in, in the Org table, point in it; true when in one."
  (with-org-table (parse model)
    (org-table-insert-empty-row model (org-table-row model))
    (org-table-go model (org-table-row model) (min (org-table-field model) (max 0 (1- (org-table-columns model)))))))

(define-command org-move-up ()
  "In an Org table, move the row up; on a list item, move it with its
sub-items above the item before it; else move the subtree up (\\`M-k')."
  (unless (or (org-table-move-row -1) (org-move-item :up)) (org-move-subtree :up)))

(define-command org-move-down ()
  "In an Org table, move the row down; on a list item, move it with its
sub-items below the item after it; else move the subtree down (\\`M-j')."
  (unless (or (org-table-move-row 1) (org-move-item :down)) (org-move-subtree :down)))

(define-command org-promote ()
  "In an Org table, move the column left; on a list item, set it out a level,
or every item the selection's lines begin; else promote the headline
\(\\`M-h')."
  (unless (or (org-table-move-column -1) (org-shift-items -1 nil)) (org-change-headline-level nil -1)))

(define-command org-demote ()
  "In an Org table, move the column right; on a list item, set it in a level
under the item before it, or every item the selection's lines begin; else
demote the headline (\\`M-l')."
  (unless (or (org-table-move-column 1) (org-shift-items 1 nil)) (org-change-headline-level nil 1)))

(define-command org-promote-subtree ()
  "In an Org table, delete the column; on a list item, set it out a level
with the items under it; else promote the subtree (\\`M-H')."
  (unless (or (org-table-delete-column) (org-shift-items -1 t)) (org-change-headline-level t -1)))

(define-command org-demote-subtree ()
  "In an Org table, put an empty column before this one; on a list item, set
it in a level with the items under it; else demote the subtree (\\`M-L')."
  (unless (or (org-table-insert-column) (org-shift-items 1 t)) (org-change-headline-level t 1)))

(define-command org-delete-row ()
  "In an Org table, delete the row point is in (\\`M-S-<up>')."
  (unless (org-table-kill-row) (message "Not in a table")))

(define-command org-insert-row ()
  "In an Org table, put an empty row above this one (\\`M-S-<down>')."
  (unless (org-table-insert-row) (message "Not in a table")))

(defun install-org-tables ()
  "Bind Org's table keys: \\`M-h' \\`M-j' \\`M-k' \\`M-l' (and the arrows) move a
table's columns and rows, else set list items out and in, else move
headlines; \\`M-H' and \\`M-L' delete and insert columns, else set items out
and in with the items under them, else promote and demote subtrees;
\\`C-c -' puts a rule below a table row, and gives a list its next kind of
bullet."
  (let ((keymap (mode-keymap 'org-mode)))
    (define-keys keymap '(("M-j" org-move-down) ("M-k" org-move-up) ("M-<down>" org-move-down) ("M-<up>" org-move-up)
                          ("M-h" org-promote) ("M-l" org-demote) ("M-<left>" org-promote)
                          ("M-<right>" org-demote)
                          ("M-H" org-promote-subtree) ("M-L" org-demote-subtree)
                          ("M-S-<left>" org-promote-subtree) ("M-S-<right>" org-demote-subtree)
                          ("M-S-<up>" org-delete-row) ("M-S-<down>" org-insert-row)
                          ("C-c -" org-rule-or-bullet)))))
