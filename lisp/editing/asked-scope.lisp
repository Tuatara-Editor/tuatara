;;;; lisp/editing/asked-scope.lisp --- The rows a question acts on, shown while the selection is hidden.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; While a command asks about what is selected (a replacement on the line or
;;;; in the selection, a split, a sort of the selection's records, a text for a
;;;; rectangle) the selection's own highlight is hidden. One record of what the
;;;; question acts on, set by the command, is read by two views that always
;;;; agree: the text outside it faded (:search-outside-scope), and a bar
;;;; (:asked-scope-bar) in the column between the gutter and the text beside
;;;; each row it touches. Only the rows shown are read.

(in-package #:tuatara.defaults)

(define-record (block-scope (:constructor make-block-scope (top high left right wide crlf tab-width)) (:copier nil))
  "A rectangle's rows as a split searches them, read as they come rather than
gathered first: the lines starting from TOP below HIGH, between the columns
LEFT and RIGHT on the screen (a tab TAB-WIDTH columns at most), or with WIDE
their whole lines; carriage return and line feed (CRLF) when lines end with a
carriage return and a newline."
  (top 0 :documentation "The start of the first line of BLOCK-SCOPE.")
  (high 0 :documentation "Where BLOCK-SCOPE ends: the lines read start below it.")
  (left 0 :documentation "The column on the screen where BLOCK-SCOPE starts.")
  (right 0 :documentation "The column on the screen where BLOCK-SCOPE ends.")
  (wide nil :documentation "True when BLOCK-SCOPE takes whole lines.")
  (crlf nil :documentation "True when a carriage return before a newline ends the lines of BLOCK-SCOPE.")
  (tab-width 8 :documentation "The most columns a tab takes on the screen in BLOCK-SCOPE."))

(define-record (asked-scope (:constructor make-asked-scope (buffer pieces block source)) (:copier nil))
  "What a question acts on in BUFFER: the stretches PIECES, a vector of
\(START . END) in order, or a large rectangle BLOCK (BLOCK-SCOPE), its rows
read only where they are shown. SOURCE is what it was made from
\(SHOW-ASKED-SCOPE), so that it is made again only when that changes."
  (buffer nil :documentation "The buffer an ASKED-SCOPE is in.")
  (pieces #() :type simple-vector
              :documentation "The stretches of an ASKED-SCOPE, a vector of (START . END) in order, empty for a block.")
  (block nil :documentation "The large rectangle an ASKED-SCOPE is, a BLOCK-SCOPE, or NIL.")
  (source nil :documentation "What an ASKED-SCOPE was made from: a list of stretches or a BLOCK-SCOPE."))

(defvar *asked-scope* nil
  "What the question being asked acts on, an ASKED-SCOPE, or NIL for none: its
text stands out, the rest faded, and a bar marks its rows beside the text.
Bound by WITH-ASKED-SCOPE around a question and set by SHOW-ASKED-SCOPE.")

(pushnew '*asked-scope* *question-variables*)

(defun show-asked-scope (buffer scope)
  "Have SCOPE of BUFFER shown as what the question being asked acts on
\(*ASKED-SCOPE*): SCOPE a list of (START . END) stretches in order, a
BLOCK-SCOPE, or NIL for nothing shown. Complexity: O(stretches) when SCOPE
has changed, O(1) when it is the one shown."
  (let ((now *asked-scope*))
    (unless (and now (eq (asked-scope-buffer now) buffer)
                 (let ((was (asked-scope-source now)))
                   (or (eq was scope)
                       ;; one stretch, made afresh each time it is asked for
                       (and (consp scope) (null (rest scope)) (consp was) (null (rest was))
                            (equal (first scope) (first was))))))
      (setf *asked-scope*
            (cond ((null scope) nil)
                  ((block-scope-p scope) (make-asked-scope buffer #() scope scope))
                  (t (make-asked-scope buffer (coerce scope 'simple-vector) nil scope)))))))

(defmacro with-asked-scope ((buffer scope) &body body)
  "Run BODY, a command's question, with SCOPE of BUFFER shown as what it acts
on (SHOW-ASKED-SCOPE): a list of (START . END) stretches in order, a
BLOCK-SCOPE, or NIL."
  `(let ((*asked-scope* nil))
     (show-asked-scope ,buffer ,scope)
     ,@body))


(defun scope-pieces-vector (stretches)
  "STRETCHES, a list of (START . END) in order, as a vector: the one the
question being asked keeps (*ASKED-SCOPE*) when it was made from them, else
a new one. Complexity: O(1) for the scope shown, else O(stretches)."
  (let ((scope *asked-scope*))
    (if (and scope (eq (asked-scope-source scope) stretches))
        (asked-scope-pieces scope)
        (coerce stretches 'simple-vector))))

(defun asked-scope-for (window)
  "What the question being asked acts on (*ASKED-SCOPE*) when WINDOW shows
its buffer, else NIL."
  (let ((scope *asked-scope*))
    (and scope (eq (asked-scope-buffer scope) (tuatara.display:window-buffer window)) scope)))

(defun first-piece-after (pieces position)
  "The index of the first stretch of PIECES, a vector of (START . END) in
order, that ends after POSITION, or its length. Complexity: O(log pieces)."
  (tuatara.runtime:bisect (mid 0 (length pieces)) (<= (cdr (svref pieces mid)) position)))

(defun block-inside (scope from to)
  "The columns of SCOPE's block, an ASKED-SCOPE's, on each of its rows from
FROM below TO, as (START END) lists in order; none for a block with no rows,
as one standing on the empty last line. Its ends are taken no further than
the text's end, which an edit while the question is asked may have moved.
Complexity: the lines from FROM to TO."
  (let* ((block (asked-scope-block scope))
         (buffer (asked-scope-buffer scope))
         (size (tuatara.buffer:buffer-size buffer))
         (top (min (block-scope-top block) size))
         (high (min (block-scope-high block) size)))
    (and (< top high) (< top to) (< from high)
         (funcall (block-shade buffer (block-scope-left block) (block-scope-right block)
                               :wide (block-scope-wide block) :tab-width (block-scope-tab-width block))
                  ;; a block reaches past its last row's end; its rows are the lines starting before that
                  (list top (1- high))
                  from to))))

(defun asked-scope-highlights (editor window rows)
  "Highlight function: the text of ROWS of WINDOW outside what the question
being asked acts on (*ASKED-SCOPE*), in :search-outside-scope, faded so that
the scope stands out; exact to the character, a rectangle's columns too. A
stretch is taken no further than the text's end, which an edit while the
question is asked may have moved. Complexity: O(log stretches + stretches
shown), for a block the lines shown."
  (declare (ignore editor))
  (let ((scope (asked-scope-for window)))
    (when (and scope (plusp (length rows)))
      (let* ((from (tuatara.display:row-start (aref rows 0)))
             (to (tuatara.display:row-end (aref rows (1- (length rows)))))
             (size (tuatara.buffer:buffer-size (asked-scope-buffer scope)))
             (at from)
             (ranges '()))
        (flet ((inside (start end)
                 (when (< at start) (push (list at start :search-outside-scope) ranges))
                 (setf at (max at end))))
          (if (asked-scope-block scope)
              (loop for (start end) in (block-inside scope from to) do (inside start end))
              (let ((pieces (asked-scope-pieces scope)))
                (loop for i from (first-piece-after pieces from) below (length pieces)
                      for (start . end) = (svref pieces i)
                      while (< (min start size) to)
                      ;; an empty stretch holds no text to stand out
                      when (< start end)
                        do (inside (max from (min start size)) (min end size to))))))
        (when (< at to) (push (list at to :search-outside-scope) ranges))
        (nreverse ranges)))))

(defparameter *asked-scope-bar* (string (code-char #x258D))
  "The bar drawn beside each row the question being asked acts on: a line
three-eighths of its column wide at the column's left (U+258D).")

(defun asked-scope-bar-shown-p (editor window)
  "True while a question asks about the text WINDOW shows (*ASKED-SCOPE*),
its bar drawn between the gutter and the text."
  (declare (ignore editor))
  (and (asked-scope-for window) t))

(defun asked-scope-bar-prepare (editor window rows)
  "What the bars beside ROWS of WINDOW are worked out from, once a frame: a
vector of the bar, the text's end, and for a block :BLOCK, its first row's
start and where its rows end, else the index of the first of the scope's
stretches the rows reach and the vector of them, the index moved on as the
rows pass them (ASKED-SCOPE-BAR-CELL). Complexity: O(log stretches)."
  (declare (ignore editor))
  (let ((scope (asked-scope-for window)))
    (when (and scope (plusp (length rows)))
      (let ((block (asked-scope-block scope))
            (size (tuatara.buffer:buffer-size (asked-scope-buffer scope))))
        (if block
            (vector *asked-scope-bar* size :block (block-scope-top block) (block-scope-high block))
            (let ((pieces (asked-scope-pieces scope)))
              ;; from just before the first row, so that an empty stretch at its start is not passed
              (vector *asked-scope-bar* size :pieces
                      (first-piece-after pieces (1- (tuatara.display:row-start (aref rows 0)))) pieces)))))))

(defun asked-scope-bar-cell (editor window row ready)
  "The bar beside ROW when the scope of the question being asked touches it,
in :asked-scope-bar, else NIL. READY, from ASKED-SCOPE-BAR-PREPARE, is moved
on past the stretches that end before ROW, the rows coming in order. An empty
stretch touches the row it stands in, the last row too when it stands at the
text's end; a stretch is taken no further than that end, and one that lies
past it, as an edit while the question is asked may leave it, touches none,
as it is faded. Complexity: O(1) a row, amortised over the stretches shown."
  (declare (ignore editor window))
  (when ready
    (let ((start (tuatara.display:row-start row))
          (end (tuatara.display:row-end row))
          (last (tuatara.display:row-last-p row))
          (size (svref ready 1)))
      (flet ((touches-p (piece-start piece-end)
               (let ((s (min piece-start size)) (e (min piece-end size)))
                 (and (or (< piece-start size) (= piece-start piece-end size))
                      (or (< s end) (and last (= s end)))
                      (if (< s e) (< start e) (<= start s)))))
             (before-row-p (piece-start piece-end)
               (let ((s (min piece-start size)) (e (min piece-end size)))
                 (if (< s e) (<= e start) (< s start)))))
        (when (if (eq (svref ready 2) :block)
                  (touches-p (svref ready 3) (svref ready 4))
                  (let ((pieces (svref ready 4)) (index (svref ready 3)))
                    ;; past the stretches that end before this row
                    (loop while (and (< index (length pieces))
                                     (destructuring-bind (s . e) (svref pieces index) (before-row-p s e)))
                          do (incf index))
                    (setf (svref ready 3) index)
                    (and (< index (length pieces))
                         (destructuring-bind (s . e) (svref pieces index) (touches-p s e)))))
          (values (svref ready 0) :asked-scope-bar))))))

(defun install-asked-scope ()
  "Show what a question acts on while it is asked: the text outside it
faded, and a bar beside its rows where the window has a gutter."
  (add-highlight-function 'asked-scope-highlights :region)
  (setf *gutter-separator* (list :shown 'asked-scope-bar-shown-p :prepare 'asked-scope-bar-prepare
                                 :cell 'asked-scope-bar-cell)))
