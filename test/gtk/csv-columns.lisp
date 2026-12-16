;;;; test/gtk/csv-columns.lisp --- A CSV set in columns in a window, for the test gtk csv-columns-shown.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Run by that test with sbcl --script on a display of its own (broadway):
;;;; FILE OUT. Starts Tuatara from these sources with --gui on FILE, a CSV
;;;; whose third line has a long third field, turns csv-column-mode on, then
;;;; shows the third column whole (C-c C-w), and writes to OUT the rows the
;;;; window shows after each, as :COLUMNS and :WIDENED.

(load (merge-pathnames "steps.lisp" *load-truename*))

(defun steps ()
  "Go through the steps, noting what is seen."
  (let ((first (first-window-shown 30)))
    (see :window (and first t))
    (when first
      (type-keys first "M-x c s v - c o l u m n - m o d e RET")
      (wait-until (lambda () (search "id  name" (shown-text first))) 30)
      (see :columns (shown-text first))
      (type-keys first "j j l l l l l l l C-c C-w")
      (wait-until (lambda () (search "of the view" (shown-text first))) 30)
      (see :widened (shown-text first)))))

(run-steps #'steps (second (uiop:command-line-arguments)))

(tuatara.program:main (list "--gui" (first (uiop:command-line-arguments))))
