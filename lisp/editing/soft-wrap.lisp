;;;; lisp/editing/soft-wrap.lisp --- Long lines wrapped at the fill column: soft-wrap-mode.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; As Emacs's visual-line-mode, wrapping at the fill column as the
;;;; visual-fill-column package does, and as Helix's soft wrap with its
;;;; wrap-at-text-width: a line longer than the window is shown on as many rows
;;;; as it needs, broken at a word's edge, at the fill column (or the window's
;;;; edge when that is nearer); the text itself is not changed. The rows that go
;;;; on from the one above are marked in the gutter, where line numbers stand.
;;;; On where the buffer says so, else where its major mode says
;;;; (*SOFT-WRAP-MODES*), else help (the documentation commands' buffers, the
;;;; self-check report, the credits), which wraps unless the list says otherwise,
;;;; else as *GLOBAL-SOFT-WRAP-MODE* says. Views laid out in fixed columns or by
;;;; the row (the agenda, the calendar, a terminal) never wrap. While it is on,
;;;; the keys that move up and down go by rows, and the row point is on is
;;;; painted in :soft-wrap-row over the line's :current-line, each of which the init
;;;; file may colour.

(in-package #:tuatara.defaults)

(defun soft-wrap-never-p (buffer)
  "True when BUFFER's lines cannot wrap: it is the hex view, or its major mode
is laid out in fixed columns or by the row (MODE-WRAPS-P)."
  (or (tuatara.display:hex-view-p buffer)
      (not (mode-wraps-p (buffer-major-mode buffer)))))

(define-display-toggle soft-wrap "Soft wrap"
  "Wrap the long lines of the current buffer at a word's edge, or stop: a line
longer than the window is shown on as many rows as it needs, at the fill column
(\\[set-fill-column]), or the window's edge when that is nearer; the text is
not changed. The rows that go on from the one above are marked in the gutter
(*SOFT-WRAP-INDICATOR*), and the mode line says Wrap. While it is on,
\\<normal>\\[next-line] and \\[previous-line] go by rows."
  :command soft-wrap-mode :lookup soft-wrap-p
  :global *global-soft-wrap-mode*
  :what "wrap long lines at a word's edge, at the fill column"
  :example "'((org-mode . t) (text-mode . t) (csv-mode . nil))"
  :mode-line "Wrap"
  :unless (soft-wrap-never-p "in the hex view, or a view laid out in columns or by the row, as the agenda is")
  :default-modes '((help-mode . t) (about-mode . t)))

(define-setting *soft-wrap-at-fill-column* t
  "Whether soft wrap wraps long lines at the buffer's fill column
(\\[set-fill-column], *FILL-COLUMN*), or at the window's edge when that is
nearer.
- t: wrap at the fill column (the standard).
- nil: wrap at the window's edge always."
  :values boolean)

(define-setting *soft-wrap-indicator* "↪"
  "What the gutter shows beside a row that goes on from the one above when
lines wrap, in the :wrap-indicator face, where the line number would be.
- text: the mark shown; \"↪\" as standard.
- nil: nothing."
  :values (or (member nil) string))

(defun buffer-soft-wrap (buffer)
  "How BUFFER's long lines wrap, for the display: NIL for not at all, else at
a word's edge, at the fill column (*SOFT-WRAP-AT-FILL-COLUMN*) or T for the
window's edge."
  (and (soft-wrap-p buffer)
       (if *soft-wrap-at-fill-column* (buffer-fill-column buffer) t)))

(defmethod tuatara.display:host-soft-wrap ((host defaults-host) buffer)
  "How BUFFER's long lines wrap (BUFFER-SOFT-WRAP)."
  (buffer-soft-wrap buffer))

(defun wrap-indicator-width (editor window)
  "Gutter columns for the wrap indicator alone: those of *SOFT-WRAP-INDICATOR*
while WINDOW's buffer wraps its lines and shows no line numbers (with them, the
indicator stands where a number would); 0 otherwise."
  (declare (ignore editor))
  (let ((buffer (tuatara.display:window-buffer window)))
    (if (and *soft-wrap-indicator* (soft-wrap-p buffer) (null (line-numbers-mode buffer)))
        (text-columns *soft-wrap-indicator*)
        0)))

(defun wrap-indicator-cell (editor window row line)
  "The wrap indicator beside ROW when it goes on from the one above (LINE is NIL)."
  (declare (ignore editor window row))
  (if line (values "" nil) (values *soft-wrap-indicator* :wrap-indicator)))

(defun soft-wrap-row-range (editor window rows)
  "The row of WINDOW that point is on, as a list of one (START END
:soft-wrap-row) range over ROWS, when its buffer wraps its lines and
highlights the line point is on (CURRENT-LINE-P): painted over the line's
:current-line, so that the two may be coloured apart. NIL otherwise, and in
windows not selected."
  (let ((buffer (tuatara.display:window-buffer window))
        (point (tuatara.display:window-point window)))
    (when (and (eq window (editor-window editor)) (soft-wrap-p buffer) (current-line-p buffer))
      (loop for row across rows
            when (or (tuatara.display:row-column-of row point)
                     (and (<= (tuatara.display:row-start row) point) (< point (tuatara.display:row-end row))))
              ;; the row's line end too, or past the end of the text, so that the face goes on to the edge
              return (list (list (tuatara.display:row-start row)
                                 (+ (tuatara.display:row-end row) (if (tuatara.display:row-last-p row) 1 0))
                                 :soft-wrap-row))))))

;;; Where the rows a line wraps into begin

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

(defun install-soft-wrap ()
  "Mark the rows that go on in the gutter of the buffers whose lines wrap, and
paint the row point is on."
  (add-gutter-provider :wrap-indicator #'wrap-indicator-width #'wrap-indicator-cell :first t)
  ;; after the line's highlight in the list, so painted over it
  (setf *line-highlight-functions*
        (append (remove 'soft-wrap-row-range *line-highlight-functions*) (list 'soft-wrap-row-range))))
