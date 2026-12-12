;;;; lisp/modes/list-tables.lisp --- Lists laid out in columns under titles.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

;;; List items

(defparameter *item-mark*
  (format nil "(?:[~a]|[0-9]+[.)]|[A-Za-z]\\))" "-+•‣◦⁃·–*")
  "A regular expression for the mark of a list item: one of the signs -, +, •,
‣, ◦, ⁃, ·, – and *, a number with . or ), or a letter with ).")

(defparameter *item-checkbox* "\\[[ xX-]\\]"
  "A regular expression for the check box that may follow a list item's mark:
a space, x, X or - between square brackets.")

(defparameter *item-head-scanner*
  (cl-ppcre:create-scanner (concatenate 'string "^[ \\t]*(?:" *item-mark* "[ \\t]+(?:" *item-checkbox* "[ \\t]+)?)?"))
  "Matches the start of a line up to the text of a list item: its indentation,
its mark (*ITEM-MARK*) and its check box (*ITEM-CHECKBOX*), each there or not.")

;;; Columns

(defun hanging-columns (head &key cells)
  "The columns in where the text of the line beginning HEAD starts, once its
indentation, its list mark (*ITEM-MARK*) and its checkbox are passed: where
the rows the line wraps into (\\[soft-wrap-mode]) line up. With CELLS, an
indented line with no bullet that has a second cell, set apart from the first
by two spaces or more, hangs under that cell, as a table's rows do. At most
30, so that a narrow window keeps room for its text."
  (let* ((end (nth-value 1 (cl-ppcre:scan *item-head-scanner* head)))
         (indent (indentation-end head))
         (second-cell (and cells (plusp indent) (= end indent)
                           (let ((gap (search "  " head :start2 indent)))
                             (and gap (position #\Space head :start gap :test #'char/=))))))
    (min 30 (tuatara.display:string-columns head :end (or second-cell end)))))

(defun hanging-prefix (buffer line-start continuation)
  "What a buffer shows before the rows a long line wraps into
\(\\[soft-wrap-mode]), its :line-prefix-function: as many spaces as its HANGING
setting says, a number, more by as far as a row of a section held in others is
set in (ROW-INDENT), or for :CELLS where the text of the line beginning at
LINE-START starts (HANGING-COLUMNS); nothing before a line's first row
\(CONTINUATION false). The rows then continue under their own text."
  (when continuation
    (let* ((hang (tuatara.buffer:buffer-local buffer 'hanging))
           (columns (cond ((integerp hang) (min 30 (+ hang (row-indent buffer line-start))))
                          (hang (hanging-columns (buffer-line-head buffer line-start 128) :cells t))
                          (t 0))))
      (and (plusp columns) (spaces columns)))))

(defun set-hanging (buffer hang)
  "Make the rows a long line of BUFFER wraps into continue under their own
text: HANG, a number, is how many columns in they start, :CELLS has each line's
own indentation, bullet or second cell say (HANGING-PREFIX); NIL stops it."
  (setf (tuatara.buffer:buffer-local buffer 'hanging) hang
        (tuatara.buffer:buffer-local buffer :line-prefix-function) (and hang 'hanging-prefix)))

(defun column-text (text width &key right (elide t))
  "TEXT in a column WIDTH columns wide: padded with spaces after it, or before
it when RIGHT; when it is wider, cut, with ... for its last three, or left
whole unless ELIDE."
  (let ((columns (text-columns text)))
    (cond ((and (> columns width) (not elide)) text)
          ((> columns width)
           (let ((cut (values (tuatara.display:fit-columns text '() width :ellipsis "..."))))
             (concatenate 'string cut (spaces (- width (text-columns cut))))))
          (right (concatenate 'string (spaces (- width columns)) text))
          (t (concatenate 'string text (spaces (- width columns)))))))

(defun table-list-cell-text (cell)
  "The text of CELL, a string or (TEXT . FACE) as TABLE-ROW-PIECES takes it."
  (if (consp cell) (car cell) cell))

(defun kept-row-pieces (columns row-cells key texts)
  "The pieces of a row of ROW-CELLS under COLUMNS (TABLE-ROW-PIECES), the
texts of its cells kept in TEXTS under KEY, the entry the row is about, unless
KEY is NIL; the texts as a second value. Touches no list: a job's thread may
make rows."
  (let ((cell-texts (map 'simple-vector #'table-list-cell-text row-cells)))
    (when key (setf (gethash key texts) cell-texts))
    (values (table-row-pieces columns row-cells) cell-texts)))

(defun table-list-rows (columns items cells &key (key #'identity))
  "The rows a table list shows of ITEMS under COLUMNS, made apart from any
list, so on a job's thread too, for RENDER-MADE-TABLE-LIST: CELLS, a function
of an item, gives its cells, KEY the entry its line is about, NIL for a line
about none. Three values: the pieces of the rows, a table from each entry to
the texts of its cells, and the first row's texts."
  (let ((texts (make-hash-table :test 'eq)) (first nil))
    (values (loop for item in items
                  append (multiple-value-bind (pieces cell-texts)
                             (kept-row-pieces columns (funcall cells item) (funcall key item) texts)
                           (unless first (setf first cell-texts))
                           pieces))
            texts first)))

(defun table-list-pieces (columns rows &key before after (margin 0))
  "The pieces of a whole table list (RENDER-MADE-TABLE-LIST): BEFORE, the
titles of COLUMNS, ROWS and AFTER, the titles and AFTER set in MARGIN columns."
  (append before (set-in-pieces (table-heading-pieces columns) margin) rows (set-in-pieces after margin)))

(defun table-list-first-line (before first-line)
  "The line of a table list its rows' entries start on: FIRST-LINE when
given, else the one after the titles under BEFORE, pieces."
  (or first-line (+ 2 (count #\Newline (pieces-text before)))))

(defun keep-table-list (list columns texts first margin)
  "Keep in LIST what a filter tries a pattern on (KEEP-LIST-TABLE), from
COLUMNS, TEXTS and FIRST as TABLE-LIST-ROWS gives them, and where its rows
hang when they wrap, the rows set in MARGIN columns: the work of
RENDER-MADE-TABLE-LIST before its text is put in place."
  (keep-list-table list (map 'simple-vector (lambda (column) (string-trim " " (first column))) columns) texts first)
  (setf (tuatara.buffer:buffer-local list 'table-rows) nil)
  (set-hanging list (and (rest columns) (not (getf (rest (car (last columns))) :width))
                         (+ 1 margin (table-columns-width (butlast columns) 0)))))

(defun render-made-table-list
    (list columns rows texts first &rest options &key before after first-line (margin 0) &allow-other-keys)
  "Fill LIST with a table whose ROWS are made (TABLE-LIST-ROWS, TEXTS and
FIRST as it gives them): the titles of COLUMNS over them, BEFORE and AFTER,
pieces, above the titles and below the rows; the columns kept for a filter to
try a pattern on one (KEEP-LIST-TABLE). The other OPTIONS go to
RENDER-PIECES, FIRST-LINE counted from the titles when not given. A last column
with no width continues, where a long row wraps (\\[soft-wrap-mode]), under
its own start (SET-HANGING). With MARGIN, the titles and the lines of AFTER
are set in that many columns, as ROWS are by their maker (SET-IN-PIECES)."
  (keep-table-list list columns texts first margin)
  (apply #'render-pieces list (table-list-pieces columns rows :before before :after after :margin margin)
         :first-line (table-list-first-line before first-line)
         (loop for (name value) on options by #'cddr
               unless (member name '(:before :after :first-line :margin))
                 append (list name value))))

;;; Large tables, made a piece at a time

(defparameter *table-list-rows-at-once* 1000
  "The most rows RENDER-TABLE-LIST makes at once on the editor's thread. A
longer table is made a piece at a time (TABLE-FILL), so that opening a large
list costs what its window shows.")

(defparameter *table-fill-turn* 4/1000
  "Seconds of each turn the editor's thread takes making the rows of a large
table (TABLE-FILL-TICK), keys typed and frames drawn between turns.")

(defparameter *table-list-head* 200
  "How many rows of a large table a list with no table yet shows at once, while
the rest is made (TABLE-FILL).")

(define-record (table-fill (:constructor %make-table-fill) (:copier nil))
  "A large table being made for its list (RENDER-TABLE-LIST): what its
callers' functions give, asked a turn at a time on the editor's thread, then
its text made from them in the background and put in place whole."
  (list nil :documentation "The buffer the table is for.")
  (draw nil :documentation "A function of the cells of each row, a function of an item and its section, that
makes the whole table's text in the background and returns a function putting it in place.")
  (steps #() :type simple-vector :documentation "What is asked, in order: (ITEM . SECTION) for a row,
\(:SECTION . SECTION) for a heading.")
  (done 0 :type fixnum :documentation "How many of the steps were asked.")
  (cells nil :documentation "A function of an item and its section giving its row's cells, asked on the
editor's thread.")
  (heading nil :documentation "A function of a section giving what its heading shows, asked on the editor's
thread.")
  (rows (make-hash-table :test 'equal) :documentation "The cells given for each row, by section, a list in
order.")
  (headings (make-hash-table :test 'equal) :documentation "What each section's heading shows, by section.")
  (head-p nil :documentation "True when the list shows the table's first rows meanwhile, having had no table.")
  (asked nil :documentation "The cells given for the first rows shown meanwhile, by item, each a list of
\(SECTION . CELLS): given again in place of asking anew; NIL once the rows are all asked.")
  (job nil :documentation "The job making the table's text, once its rows are asked."))

(defvar *table-fills* '()
  "The large tables being made (TABLE-FILL), the oldest first. Touched on the
editor's thread alone.")

(defun table-fill-plan (items sections folded filtered)
  "The rows and headings of a table of ITEMS a table list asks for (TABLE-FILL),
as a simple vector: (ITEM . NIL) for each item, or with SECTIONS, as
SECTIONED-PIECES walks them, folded ones as FOLDED and FILTERED leave them,
\(:SECTION . SECTION) for each heading and (MEMBER . SECTION) for each row."
  (let ((steps '()))
    (labels ((walk (sections)
               (loop for (section . members) in sections
                     for inner = (inner-sections members)
                     do (push (cons :section section) steps)
                        (when (or filtered (not (member section folded :test #'equal)))
                          (if inner
                              (walk inner)
                              (dolist (member members) (push (cons member section) steps)))))))
      (if sections
          (walk items)
          (dolist (item items) (push (cons item nil) steps))))
    (coerce (nreverse steps) 'simple-vector)))

(defun table-list-size (items sections most)
  "How many rows a table of ITEMS has, with SECTIONS their members (SECTION-LEAVES);
counted no further than past MOST."
  (if sections
      (let ((count 0))
        (loop for (nil . members) in items
              do (incf count (if (inner-sections members)
                                 (table-list-size (inner-sections members) t (- most count))
                                 (length members)))
              until (> count most))
        count)
      (length items)))

(defun table-list-head (items sections most)
  "The first ITEMS of a table, those of about MOST rows: with SECTIONS, whole
sections at the top while they fit, the first cut to MOST members when it
alone does not."
  (if sections
      (let ((count 0))
        (or (loop for section in items
                  for size = (table-list-size (list section) t most)
                  while (<= (+ count size) most)
                  collect section
                  do (incf count size))
            (let ((first (first items)))
              (and first (not (inner-sections (rest first)))
                   (list (cons (car first) (subseq (rest first) 0 (min most (length (rest first))))))))))
      (subseq items 0 (min most (length items)))))

(defun table-filling-p (list)
  "True while a large table is being made for LIST (TABLE-FILL)."
  (and (tuatara.buffer:buffer-local list 'table-fill) t))

(defun drop-table-fill (list)
  "Stop making the table being made for LIST, if any (TABLE-FILL): its job is
asked to stop, and what it made is never put in place."
  (let ((fill (tuatara.buffer:buffer-local list 'table-fill)))
    (when fill
      (let ((job (table-fill-job fill)))
        (when (and job (tuatara.runtime:job-running-p job))
          (tuatara.runtime:job-stop job)))
      (setf *table-fills* (remove fill *table-fills*)
            (tuatara.buffer:buffer-local list 'table-fill) nil))))

(defun table-fill-turn (fill deadline)
  "Ask FILL's functions for its next steps until they are all asked or
DEADLINE, an internal real time, has passed; then start making its text in
the background. True when steps are left. A function that fails on a step
ends the making of the table there, said once, its list showing what it
showed."
  (let* ((steps (table-fill-steps fill)) (count (length steps)) (cells (table-fill-cells fill))
         (heading (table-fill-heading fill)) (rows (table-fill-rows fill)) (headings (table-fill-headings fill))
         (asked (table-fill-asked fill)))
    (handler-case
        (loop for i from (table-fill-done fill) below count
              for (item . section) = (svref steps i)
              do (if (eq item :section)
                     (setf (gethash section headings) (funcall heading section))
                     (push (let ((given (and asked (assoc section (gethash item asked) :test #'equal))))
                             (if given (cdr given) (funcall cells item section)))
                           (gethash section rows)))
                 (setf (table-fill-done fill) (1+ i))
              until (and (zerop (mod i 16)) (> (get-internal-real-time) deadline)))
      (error (condition)
        (let ((list (table-fill-list fill)))
          (drop-table-fill list)
          (setf *table-fills* (remove fill *table-fills*))
          (message "~a was not made whole: ~a" (tuatara.buffer:buffer-name list)
                   (tuatara.runtime:failure-words condition))
          (return-from table-fill-turn nil))))
    (if (< (table-fill-done fill) count)
        t
        (progn (start-table-fill-text fill) nil))))

(defun start-table-fill-text (fill)
  "Make the text of FILL's table in the background from what its functions
gave, then put it in place on the editor's thread, unless another drawing of
the list came first."
  (maphash (lambda (section cells) (setf (gethash section (table-fill-rows fill)) (nreverse cells)))
           (table-fill-rows fill))
  (setf *table-fills* (remove fill *table-fills*)
        (table-fill-asked fill) nil)
  (let ((list (table-fill-list fill)) (rows (table-fill-rows fill)) (draw (table-fill-draw fill)))
    (setf (table-fill-job fill)
          (work-later list "making the list"
                      (lambda ()
                        (funcall draw (lambda (item section)
                                        (declare (ignore item))
                                        ;; a fill dropped meanwhile stops here, between two rows
                                        (tuatara.runtime:job-check-stop)
                                        (pop (gethash section rows)))))
                      (lambda (put)
                        (when (eq fill (tuatara.buffer:buffer-local list 'table-fill))
                          (setf (tuatara.buffer:buffer-local list 'table-fill) nil)
                          (funcall put)))
                      :failed (lambda (words)
                                ;; a fill dropped for a newer one says nothing
                                (when (eq fill (tuatara.buffer:buffer-local list 'table-fill))
                                  (setf (tuatara.buffer:buffer-local list 'table-fill) nil)
                                  (message "~a" words)))))))

(defun table-fill-tick (editor)
  "Make the rows of the large tables being made (TABLE-FILL), for a turn of
*TABLE-FILL-TURN* seconds: a tick function, which wants another call at once
while rows are left."
  (declare (ignore editor))
  (let ((deadline (+ (get-internal-real-time) (round (* *table-fill-turn* internal-time-units-per-second)))))
    (setf *table-fills* (remove-if-not (lambda (fill) (live-buffer-p (table-fill-list fill)))
                                       *table-fills*))
    (loop for fill = (first *table-fills*)
          while (and fill (<= (get-internal-real-time) deadline))
          do (table-fill-turn fill deadline))
    (and *table-fills* 0)))

(defun table-fill-wanted-p (items sections options)
  "True when a table of ITEMS, in SECTIONS or not, drawn with OPTIONS, is made
a piece at a time (TABLE-FILL): more than *TABLE-LIST-ROWS-AT-ONCE* rows,
drawn on the editor's thread while it takes turns at such work, and no keys
to show (:KEYS), which are looked up on that thread."
  (and *editor* (on-editor-thread-p) (member 'table-fill-tick *tick-functions*)
       (not (getf options :keys))
       (> (table-list-size items sections *table-list-rows-at-once*) *table-list-rows-at-once*)))

(defun table-list-parts (list columns items cells sections
                         &key section-title section-face section-note section-detail folded filtered keep)
  "The parts of a table list of ITEMS under COLUMNS (RENDER-TABLE-LIST), CELLS a
function of an item and its section giving its row's cells, the headings'
functions as SECTIONED-PIECES takes them: as values, its entries, the pieces
of its rows, the texts of their cells by item and the first row's texts, and
what SECTIONED-PIECES keeps (with SECTIONS and KEEP NIL). With KEEP NIL
nothing is kept in LIST, nor read from it, FOLDED and FILTERED given: the
parts may be made on another thread from cells asked before."
  (let ((texts (make-hash-table :test 'eq)) (first nil))
    (flet ((row (item section)
             (multiple-value-bind (pieces cell-texts) (kept-row-pieces columns (funcall cells item section) item texts)
               (unless first (setf first cell-texts))
               pieces)))
      (if sections
          (multiple-value-bind (entries rows kept)
              (sectioned-pieces list items section-title #'row :section-face section-face :section-note section-note
                                :section-detail section-detail :margin 2 :folded folded :filtered filtered
                                :keep keep)
            (values entries rows texts first kept))
          (values items (loop for item in items append (row item nil)) texts first nil)))))

(defun start-table-fill (list columns items row-cells sections options parts finish)
  "Begin making a large table of ITEMS under COLUMNS for LIST a piece at a
time (TABLE-FILL), as RENDER-TABLE-LIST does: ROW-CELLS, a function of an
item and its section, gives a row's cells; PARTS, the headings' functions as
TABLE-LIST-PARTS takes them; OPTIONS, those of RENDER-TABLE-LIST. FINISH, a
function of no arguments, is called once the table is in place. LIST counts at
once as made from what it is made from now (KEEP-SHOWN-CURRENT), so that it is
not made again meanwhile. Returns the TABLE-FILL."
  (destructuring-bind (&key section-title section-face section-note section-detail) parts
    (let* ((folded (list-folded list)) (filtered (list-filters-on-p list))
           (fill (%make-table-fill :list list :steps (table-fill-plan items sections folded filtered)
                                   :cells row-cells))
           (headings (table-fill-headings fill)) (margin (if sections 2 0))
           (before (getf options :before)))
      (setf (table-fill-heading fill)
            (lambda (section)
              (list (if section-title (funcall section-title section) "")
                    (and section-face (funcall section-face section))
                    (and section-note (funcall section-note section))
                    (and section-detail (or filtered (not (member section folded :test #'equal)))
                         (funcall section-detail section))))
            (table-fill-draw fill)
            (lambda (asked)
              (multiple-value-bind (entries rows texts first kept)
                  (table-list-parts list columns items asked sections :keep nil :folded folded :filtered filtered
                                    :section-title (lambda (section) (first (gethash section headings)))
                                    :section-face (lambda (section) (second (gethash section headings)))
                                    :section-note (lambda (section) (third (gethash section headings)))
                                    :section-detail (lambda (section) (fourth (gethash section headings))))
                (multiple-value-bind (text spans buttons)
                    (pieces-text (table-list-pieces columns rows :before before :after (getf options :after)
                                                                 :margin margin))
                (let ((rope (tuatara.text:string->rope text)) (spans (coerce spans 'simple-vector)))
                  (lambda ()
                    (keep-table-list list columns texts first margin)
                    (when kept (keep-list-sections list kept))
                    (apply #'show-list-text list (text-made-aside list text rope) spans buttons
                           :point (if (table-fill-head-p fill) :keep (getf options :point :keep))
                           :first-line (table-list-first-line before (getf options :first-line))
                           :entries entries :mark-key (getf options :mark-key)
                           :refill (getf options :refill) :redraw (getf options :redraw)
                           (loop for (name value) on options by #'cddr
                                 when (eq name :key) return (list :key value)))
                    (funcall finish)))))))
      (setf (tuatara.buffer:buffer-local list 'table-fill) fill
            *table-fills* (append *table-fills* (list fill))
            ;; made from what it holds now: a list kept current is not made again meanwhile
            (tuatara.buffer:buffer-local list 'list-key)
            (or (loop for (name value) on options by #'cddr when (eq name :key) return value)
                (let ((kind (shown-list-kind list))) (and kind (funcall (second kind) list)))))
      fill)))

(defun cells-kept-in (asked row-cells)
  "ROW-CELLS, a function of an item and its section giving its row's cells,
that keeps what it gives in ASKED, a table by item of (SECTION . CELLS), for
a table being made to take again (TABLE-FILL-ASKED)."
  (lambda (item section)
    (let ((cells (funcall row-cells item section)))
      (push (cons section cells) (gethash item asked))
      cells)))

(defun render-table-list (list columns items cells
                          &rest options
                          &key (marked-by (lambda (item section) (declare (ignore section)) item))
                               sections section-title section-face section-note section-detail (keep-marks t)
                               drawn
                          &allow-other-keys)
  "Fill LIST with a table (TABLE-HEADING-PIECES): the titles of COLUMNS over a
row for each of ITEMS, its cells what CELLS, a function of the item, its mark
\(ENTRY-MARK) and its section, gives (TABLE-ROW-PIECES); CELLS must give the
same row for the same item and mark whenever it is called, for a row is made
again alone when its mark changes. With SECTIONS, ITEMS
are sections, each (SECTION . MEMBERS), under headings that fold
\(SECTIONED-PIECES, a section holding sections in place of members as it says;
SECTION-TITLE naming each, SECTION-FACE giving the face of its heading,
SECTION-NOTE words after it in the colour of warnings, SECTION-DETAIL words on
lines under it), the titles and the rows
set in two columns, so that a row starts under the text of its heading.
MARKED-BY, a function of an item and its section, gives what its mark is kept
by; with KEEP-MARKS, the marks of items no longer listed are dropped. The other
OPTIONS go to RENDER-MADE-TABLE-LIST: BEFORE and AFTER, pieces above the titles
and below the rows, and those of RENDER-PIECES. Each row's cells are kept as
text, so that \\[search-filter-show-records] can try a pattern on one column.

A table of more than *TABLE-LIST-ROWS-AT-ONCE* rows drawn while the editor
runs is made a piece at a time, so that drawing it costs what its window
shows: CELLS and the headings' functions are called on the editor's thread a
few milliseconds at a time between keys, then the text is made in the
background and put in place whole, point kept on its entry. Meanwhile LIST
shows what it showed before, whole, or with no table before, its first rows
\(*TABLE-LIST-HEAD*); drawing it again starts afresh. DRAWN, a function of
LIST, is called once the whole table is in place, at once for a smaller one."
  (when keep-marks
    (let ((table (list-mark-table list)))
      (when (and table (plusp (hash-table-count table)))
        (keep-list-marks list (if sections
                                  (let ((keys '()))
                                    (map-section-members (lambda (member section)
                                                           (push (funcall marked-by member section) keys))
                                                         items)
                                    keys)
                                  (mapcar (lambda (item) (funcall marked-by item nil)) items))))))
  (drop-table-fill list)
  (let* ((mark-key (if sections
                       (lambda (entry)
                         (let ((member (entry-member entry)))
                           (and member (funcall marked-by member (third entry)))))
                       (lambda (entry) (funcall marked-by entry nil))))
         (rest (list* :mark-key mark-key
                      (loop for (name value) on options by #'cddr
                            unless (member name '(:marked-by :sections :section-title :section-face :section-note
                                                  :section-detail :keep-marks :drawn))
                              append (list name value))))
         (row-cells (lambda (item section)
                      (funcall cells item (entry-mark list (funcall marked-by item section)) section)))
         (parts (list :section-title section-title :section-face section-face :section-note section-note
                      :section-detail section-detail)))
    (flet ((draw-now (items &optional (row-cells row-cells))
             (multiple-value-bind (entries rows texts first)
                 (apply #'table-list-parts list columns items row-cells sections :keep t
                        :folded (list-folded list) :filtered (list-filters-on-p list) parts)
               (apply #'render-made-table-list list columns rows texts first
                      :entries entries :margin (if sections 2 0) rest)))
           (finish ()
             ;; how a row is made again by REDRAW-TABLE-ROWS
             (setf (tuatara.buffer:buffer-local list 'table-rows) (list columns cells marked-by sections))
             (when drawn (funcall drawn list))))
      (if (not (table-fill-wanted-p items sections options))
          (progn (draw-now items) (finish))
          (let ((fill (start-table-fill list columns items row-cells sections rest parts #'finish)))
            (unless (tuatara.buffer:buffer-local list 'list-table)
              ;; a list with no table yet shows its first rows meanwhile, their cells kept for the table
              (let ((asked (make-hash-table :test 'eq)))
                (draw-now (table-list-head items sections *table-list-head*) (cells-kept-in asked row-cells))
                (setf (tuatara.buffer:buffer-local list 'table-rows) (list columns cells marked-by sections)
                      (table-fill-head-p fill) t
                      (table-fill-asked fill) asked)))))))
  list)

(defun redraw-table-rows (list items)
  "Draw the rows of ITEMS again in LIST, a table made by RENDER-TABLE-LIST,
each from what its CELLS give now, in place of its line: after a change to a
few items (a mark, a label) the rest of the list is left as it is. An item
in a folded section, or not listed, is passed over. The whole list is drawn
again (REDRAW-LIST) while search filters narrow it, since they may now leave
other entries, or when it was not made by RENDER-TABLE-LIST, or while a
large table is being made for it (TABLE-FILL). O(entries + face
spans) to find the rows and move what follows them, without making the other
rows again."
  (let ((rows (tuatara.buffer:buffer-local list 'table-rows))
        (table (tuatara.buffer:buffer-local list 'list-table))
        (entries (tuatara.buffer:buffer-local list 'list-entries)))
    (if (or (null rows) (null table) (not (simple-vector-p entries)) (list-filters-on-p list)
            (table-filling-p list))
        (redraw-list list)
        (destructuring-bind (columns cells marked-by sections) rows
          (let ((wanted (make-hash-table :test 'eq)) (first-line (tuatara.buffer:buffer-local list 'list-first-line 0)))
            (dolist (item items) (setf (gethash item wanted) t))
            (call-keeping-places
             list
             (lambda ()
               (loop for entry across entries
                     for line from first-line
                     for item = (if sections (entry-member entry) entry)
                     when (and item (gethash item wanted)
                               (not (redraw-table-row list line item (and sections (third entry))
                                                      columns cells marked-by table)))
                       ;; a line not as its row was drawn: the whole list made again
                       do (return (redraw-list list))))))))))

(defun redraw-table-row (list line item section columns cells marked-by table)
  "Put the row of ITEM, in SECTION, made again from CELLS under COLUMNS, in
place of LINE of LIST, its indentation kept, its cells' texts kept in TABLE
\(KEEP-LIST-TABLE), and move the face spans and buttons after it by as far as
its length changed: the work of REDRAW-TABLE-ROWS for one row. NIL, with
nothing changed, when the line does not hold the row as it was drawn."
  (let* ((texts (second table)) (old (gethash item texts)))
    (when old
      (let* ((old-text (pieces-text (table-row-pieces columns (coerce old 'list))))
             (start (tuatara.buffer:buffer-goto-line list line))
             (end (tuatara.buffer:buffer-line-end list start))
             ;; the spaces a row in a section is set in, one octet each, ahead of its cells
             (from (- end (1- (tuatara.text:string-octet-length old-text)))))
        (when (and (<= start from end)
                   (string= (tuatara.buffer:buffer-string list :start from :end end) old-text
                            :end2 (1- (length old-text)))
                   (notany (lambda (button) (and (< (first button) end) (> (second button) from)))
                           (or (tuatara.buffer:buffer-local list :buttons) #())))
          (multiple-value-bind (text spans)
              (pieces-text (kept-row-pieces columns
                                            (funcall cells item (entry-mark list (funcall marked-by item section))
                                                     section)
                                            item texts))
            (let* ((new (subseq text 0 (1- (length text))))
                   (change (- (tuatara.text:string-octet-length new) (- end from))))
              (when (eq old (third table))
                (setf (third table) (gethash item texts)))
              (tuatara.buffer:with-read-only-lifted (list)
                (tuatara.buffer:buffer-replace list from end new))
              (tuatara.buffer:forget-history list)
              (tuatara.buffer:buffer-mark-saved list)
              (unless (zerop change)
                (let ((buttons (tuatara.buffer:buffer-local list :buttons)))
                  (when buttons
                    (setf (tuatara.buffer:buffer-local list :buttons)
                          (map 'simple-vector
                               (lambda (button)
                                 (if (>= (first button) end)
                                     (list* (+ (first button) change) (+ (second button) change) (cddr button))
                                     button))
                               buttons)))))
              (move-made-spans list from end change
                               (loop for (span-start span-end face) in spans
                                     collect (list (+ from span-start) (+ from span-end) face)))
              t)))))))

(defun keep-list-table (list titles texts first)
  "Keep the columns of LIST, as it was drawn, for a filter to try a pattern on
one (LIST-TABLE-COLUMNS, LIST-TABLE-CELL): TITLES, a vector of their titles;
TEXTS, a table from each entry to a vector of the texts of its cells; FIRST,
the first row's, shown as an example. TITLES NIL: the list has no columns."
  (setf (tuatara.buffer:buffer-local list 'list-table) (and titles (list titles texts first))))

(defun list-table-cell (list entry column)
  "The text of COLUMN (from 0) of ENTRY's row in LIST, a table made by
RENDER-TABLE-LIST, as it was last drawn; NIL when it has none."
  (let* ((table (tuatara.buffer:buffer-local list 'list-table))
         (cells (and table (gethash (entry-member-or-self entry) (second table)))))
    (and cells (< column (length cells)) (svref cells column))))

(defun list-table-columns (list)
  "The columns of LIST, a table made by RENDER-TABLE-LIST, a pattern may be
tried on, as (TITLE COLUMN SAMPLE): those with a title, SAMPLE the first
row's text; NIL for a list that is no such table."
  (let ((table (tuatara.buffer:buffer-local list 'list-table)))
    (when table
      (let ((first (third table)))
        (loop for title across (first table)
              for column from 0
              when (plusp (length title))
                collect (list title column (and first (< column (length first)) (svref first column))))))))

(defun list-table-column-text (column text)
  "TEXT in COLUMN (see TABLE-HEADING-PIECES), its control characters escaped
\(ESCAPE-CONTROLS): cut or padded to its width, as COLUMN-TEXT does, or as it
is in a column with no width."
  (destructuring-bind (title &key width right (elide t) shade) column
    (declare (ignore title shade))
    (let ((text (escape-controls text)))
      (if width (column-text text width :right right :elide elide) text))))

(defun table-cell (column text)
  "Obsolete since 0.90.53, and to be taken out of what tuatara exports at 1.0:
use LIST-TABLE-COLUMN-TEXT, which does the same."
  (list-table-column-text column text))

(defun table-columns-width (columns last)
  "The columns a row of COLUMNS (TABLE-HEADING-PIECES) takes: the width of each,
LAST for a last column with no width, and a space between each two."
  (+ (loop for column in columns sum (or (getf (rest column) :width) last))
     (max 0 (1- (length columns)))))

(defun table-heading-pieces (columns)
  "The two lines over the rows of a table, as pieces for RENDER-PIECES: the
titles of COLUMNS and dashes under them, both in :header-line. Each column is
\(TITLE &key WIDTH RIGHT ELIDE SHADE): TITLE heads it; its cells are WIDTH
columns wide (the last may have no width, taking the rest of the line), RIGHT
set to the right, cut with ... unless ELIDE is NIL; with SHADE a cell's face
covers the spaces either side of it too (TABLE-ROW-PIECES). One space between
columns."
  (let ((title (format nil "~{~a~^ ~}"
                       (mapcar (lambda (column) (list-table-column-text column (first column))) columns))))
    (list (cons title :header-line) (string #\Newline)
          (cons (substitute-if #\- (lambda (c) (char/= c #\Space)) title) :header-line) (string #\Newline))))

(defun table-row-pieces (columns cells)
  "A row of a table, as pieces for RENDER-PIECES: CELLS, each a string or
\(TEXT . FACE), in COLUMNS (TABLE-HEADING-PIECES), one space between them, and
the line's end."
  (let ((pieces '()) (spaced t))
    (loop for column in columns
          for cell in cells
          do (multiple-value-bind (text face) (if (consp cell) (values (car cell) (cdr cell)) (values cell nil))
               (let ((text (list-table-column-text column text)))
                 (if (getf (cdr column) :shade)
                     (progn (push (cons (format nil "~:[ ~;~]~a " spaced text) face) pieces)
                            (setf spaced t))
                     (progn (unless spaced (push " " pieces))
                            (push (cons text face) pieces)
                            (setf spaced nil))))))
    (nreverse (cons (string #\Newline) pieces))))
