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

(defun lf-newlines (text)
  "TEXT with each carriage return that comes before a newline taken away. A
run of carriage returns before a newline gives one newline for each, so that
the text ends as many lines as before and no carriage return is left before
a newline."
  (if (not (find #\Return text))
      text
      (with-output-to-string (out)
        (let ((i 0) (n (length text)))
          (loop while (< i n)
                do (let ((c (char text i)))
                     (if (char/= c #\Return)
                         (progn (write-char c out) (incf i))
                         (let ((end (or (position #\Return text :start i :test #'char/=) n)))
                           (if (and (< end n) (char= (char text end) #\Newline))
                               (progn (loop repeat (- end i) do (write-char #\Newline out))
                                      (setf i (1+ end)))
                               (progn (write-string text out :start i :end end)
                                      (setf i end)))))))))))

(defun crlf-newlines (text)
  "TEXT with a carriage return put before each newline that has none."
  (if (not (find #\Newline text))
      text
      (with-output-to-string (out)
        (loop for i from 0 below (length text)
              for c = (char text i)
              do (when (and (char= c #\Newline) (not (and (plusp i) (char= (char text (1- i)) #\Return))))
                   (write-char #\Return out))
                 (write-char c out)))))

(defun cr-newlines (text)
  "TEXT with each newline made a carriage return, one that comes after a
carriage return taken away."
  (if (not (find #\Newline text))
      text
      (with-output-to-string (out)
        (loop for i from 0 below (length text)
              for c = (char text i)
              do (cond ((char/= c #\Newline) (write-char c out))
                       ((not (and (plusp i) (char= (char text (1- i)) #\Return))) (write-char #\Return out)))))))

(defun text-for-buffer (kill buffer &optional at)
  "KILL, text to put into BUFFER (from the kill ring, a template, a file),
with BUFFER's line ends: where BUFFER's lines end with a carriage return and
a newline, a newline alone given a carriage return before it; where they end
with a carriage return alone, each newline made one; elsewhere, the carriage
return before a newline taken away. Given AT, where it goes, no line end of
its edges joins one there (UNJOINED-LINE-ENDS). A kill kept as
a rope, too large for the system clipboard, goes in as it is."
  (if (stringp kill)
      (let ((text (case (buffer-line-ending buffer)
                    (:crlf (crlf-newlines kill))
                    (:cr (cr-newlines kill))
                    (t (lf-newlines kill)))))
        (if at (unjoined-line-ends buffer at text) text))
      kill))
