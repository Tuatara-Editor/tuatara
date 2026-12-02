;;;; lisp/gutter/line-numbers.lisp --- Line numbers in the gutter, absolute or relative.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(define-display-toggle line-numbers "Line numbers"
  "Show absolute line numbers in the gutter of the current buffer, or none:
each line its own number, from *LINE-NUMBER-START*. In a buffer showing relative ones, absolute
ones in their place."
  :command display-line-numbers-mode :lookup line-numbers-mode
  :global *line-numbers-default*
  :global-doc "Whether the gutter shows line numbers in buffers that have not
chosen, and whose major mode *LINE-NUMBERS-MODES* says nothing of. Set it in
the init file, (setf *line-numbers-default* :relative) for example;
\\[toggle-line-numbers] and the other commands still choose for one buffer,
and \\[global-display-line-numbers-mode] switches it while the editor runs."
  :what "show line numbers in the gutter"
  :example "'((prog-mode . :relative) (org-mode . nil))"
  :values ((:absolute "absolute") (:relative "relative"))
  :values-doc "- nil: no line numbers.
- :absolute: each line shows its own number, from *LINE-NUMBER-START*.
- :relative: the current line shows its own number, the others their
  distance from it.")

(defun past-text-line-p (buffer line)
  "True when LINE of BUFFER is the empty one after its last newline, or the
only line of an empty buffer: no part of the text, only a place for point."
  (and (= line (1- (tuatara.buffer:buffer-line-count buffer)))
       (= (tuatara.buffer:buffer-goto-line buffer line) (tuatara.buffer:buffer-size buffer))))

(defparameter *number-strings-kept* 100000
  "How many of the smallest numbers the gutter keeps the strings of (NUMBER-STRING).")

(sb-ext:defglobal **number-strings** (make-array 0)
  "The strings NUMBER-STRING has made, by number, NIL for those not asked for yet.")

(defconstant +large-number-strings+ 512
  "How many strings of numbers past *NUMBER-STRINGS-KEPT* the gutter keeps,
more than a window has rows (NUMBER-STRING).")

(sb-ext:defglobal **large-number-strings** (make-array +large-number-strings+ :initial-element nil)
  "The strings of numbers past *NUMBER-STRINGS-KEPT* NUMBER-STRING made last,
each (NUMBER . STRING) at NUMBER's place modulo +LARGE-NUMBER-STRINGS+.")

(defun number-string (number)
  "NUMBER, a non-negative integer, as a string of decimal digits: the same
string each time for a number below *NUMBER-STRINGS-KEPT*, so that drawing the
numbers of a screen makes none; for a larger one, the same string while the
numbers drawn stay near it, as the rows of a window do from frame to frame."
  (if (>= number *number-strings-kept*)
      (let* ((place (mod number +large-number-strings+))
             (kept (svref **large-number-strings** place)))
        (if (and kept (= (car kept) number))
            (cdr kept)
            (cdr (setf (svref **large-number-strings** place) (cons number (princ-to-string number))))))
      (let ((kept **number-strings**))
        (when (>= number (length kept))
          (let ((bigger (make-array (min *number-strings-kept* (max (1+ number) 256 (* 2 (length kept))))
                                   :initial-element nil)))
            (replace bigger kept)
            (setf kept bigger
                  **number-strings** bigger)))
        (or (svref kept number)
            (setf (svref kept number) (princ-to-string number))))))

(defun digit-count (number)
  "How many decimal digits NUMBER, a non-negative integer, is written with."
  (loop for digits from 1
        for below = 10 then (* below 10)
        when (< number below) return digits))

(defun line-numbers-width (editor window)
  "Gutter columns for line numbers in WINDOW: digits of the last line number
\(*LINE-NUMBER-START*), or 0 when off.
The line after the text's last newline has no number, so it does not count.
While a large file's lines are counted, the digits the count so far foresees,
a tenth more to spare; 0 until it has counted any."
  (declare (ignore editor))
  (let ((buffer (tuatara.display:window-buffer window)))
    (cond ((null (line-numbers-mode buffer)) 0)
          ((tuatara.buffer:buffer-indexed-p buffer)
           (let ((count (tuatara.buffer:buffer-line-count buffer)))
             (digit-count (user-count-number (max 0 (if (past-text-line-p buffer (1- count)) (- count 2) (1- count)))
                                             :line))))
          (t (multiple-value-bind (lines reached) (tuatara.io:counted-lines buffer)
               (if (and lines (plusp reached))
                   (digit-count (max 1 (ceiling (* 11/10 (1+ lines) (tuatara.buffer:buffer-size buffer)) reached)))
                   0))))))

(defun line-numbers-prepare (editor window rows)
  "What the numbers beside WINDOW's ROWS are worked out from, once a frame: a
list of the window's current line (NIL while the lines are counted and the
count has not passed point), whether they show relative to the current one,
whether a wrapped row shows the wrap indicator, and the line after the text
\(PAST-TEXT-LINE-P), or NIL while the lines are counted or when there is none."
  (declare (ignore editor rows))
  (let* ((buffer (tuatara.display:window-buffer window))
         (last (and (tuatara.buffer:buffer-indexed-p buffer) (1- (tuatara.buffer:buffer-line-count buffer)))))
    (list (tuatara.io:buffer-known-line-number buffer (tuatara.display:window-point window))
          (eq (line-numbers-mode buffer) :relative)
          (and *soft-wrap-indicator* (soft-wrap-p buffer) t)
          (and last (past-text-line-p buffer last) last))))

(defun line-numbers-cell (editor window row line &optional (frame (line-numbers-prepare editor window nil)))
  "The number shown beside ROW: for a row that goes on from the one above, none,
or where long lines wrap at a word's edge the wrap indicator
(*SOFT-WRAP-INDICATOR*); in relative mode the distance from the window's
current line, which shows its own number. The line after the text's last
newline, where point can rest though it holds no text, shows ~ instead.
FRAME is what LINE-NUMBERS-PREPARE worked out for the frame."
  (declare (ignore row) (ignorable window))
  (destructuring-bind (current relative wrap past) frame
    (cond ((null line)
           (if wrap (values *soft-wrap-indicator* :wrap-indicator) (values "" :line-number)))
          ((eql line past) (values "~" :line-number))
          ((eql line current) (values (number-string (user-count-number line :line)) :current-line-number))
          ((and current relative) (values (number-string (abs (- line current))) :line-number))
          (t (values (number-string (user-count-number line :line)) :line-number)))))

(define-command display-relative-line-numbers-mode (:cursors :once)
  "Show relative line numbers in the gutter of the current buffer, or none:
the current line shows its number, the others how many lines away they are,
which is what counted motion like \\[universal-argument] 7 \\<normal>\\[next-line]
expects; with a count, on when it is positive, off when it is zero or less."
  (switch-display 'line-numbers :value :relative))

(define-command toggle-line-numbers (:cursors :once)
  "Cycle the gutter of the current buffer through no line numbers, absolute, relative."
  (set-display 'line-numbers (case (line-numbers-mode) ((nil) :absolute) (:absolute :relative) (t nil))))

(defun install-line-numbers ()
  "Register the line-number gutter provider."
  (add-gutter-provider :line-numbers #'line-numbers-width #'line-numbers-cell :prepare #'line-numbers-prepare))
