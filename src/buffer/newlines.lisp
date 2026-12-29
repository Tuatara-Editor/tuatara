;;;; src/buffer/newlines.lisp --- Text put into a buffer with its lines ended as the buffer's are.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.buffer)

(alexandria:define-constant +crlf+ (coerce '(#\Return #\Newline) 'simple-string) :test #'string=
  :documentation "A carriage return and a line feed (CR LF), the end of a line as some systems write it. The
string is shared: it must not be changed.")

(defun buffer-newline (buffer)
  "The text that ends a line in BUFFER: a newline, in a :CRLF buffer a
carriage return and a newline (+CRLF+), in a :CR buffer a carriage return.
The string is shared: it must not be changed."
  (case (buffer-line-ending buffer)
    (:crlf +crlf+)
    (:cr (load-time-value (string #\Return) t))
    (t (load-time-value (string #\Newline) t))))

(defun text-with-line-ends (text ending)
  "TEXT with each newline, and the carriage returns just before it, made what
ends a line as ENDING says (BUFFER-LINE-ENDING). With :CRLF, a newline that has
no carriage return before it is given one; with :CR, a carriage return stands
for it, one there already kept. With :LF, each carriage return before a newline
gives a newline in its place, so that the text ends as many lines as before and
no carriage return is left before a newline. TEXT itself when there is nothing
to change. O(length of TEXT)."
  (if (or (not (find #\Newline text)) (and (eq ending :lf) (not (find #\Return text))))
      text
      (with-output-to-string (out)
        (loop with start = 0
              for newline = (position #\Newline text :start start)
              while newline
              do (let* ((before (position #\Return text :start start :end newline :from-end t :test #'char/=))
                        (run (if before (1+ before) start)))
                   (write-string text out :start start :end run)
                   (loop repeat (max 1 (- newline run))
                         do (write-char (if (eq ending :lf) #\Newline #\Return) out))
                   (when (eq ending :crlf) (write-char #\Newline out))
                   (setf start (1+ newline)))
              finally (write-string text out :start start)))))

(defun lf-newlines (text)
  "TEXT with its lines ended by newlines alone (TEXT-WITH-LINE-ENDS)."
  (text-with-line-ends text :lf))

(defun crlf-newlines (text)
  "TEXT with a carriage return put before each newline that has none
\(TEXT-WITH-LINE-ENDS)."
  (text-with-line-ends text :crlf))

(defun text-for-buffer (kill buffer &optional at)
  "KILL, text to put into BUFFER (from the kill ring, a template, a file),
with BUFFER's line ends: where BUFFER's lines end with a carriage return and
a newline, a newline alone given a carriage return before it; where they end
with a carriage return alone, each newline made one; elsewhere, the carriage
return before a newline taken away. Given AT, where it goes, no line end of
its edges joins one there (UNJOINED-LINE-ENDS). A kill kept as
a rope, too large for the system clipboard, goes in as it is."
  (if (stringp kill)
      (let ((text (text-with-line-ends kill (buffer-line-ending buffer))))
        (if at (unjoined-line-ends buffer at text) text))
      kill))
