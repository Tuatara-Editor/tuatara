;;;; src/runtime/text.lisp --- Control characters and lines of text, for what the runtime writes.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

(declaim (inline control-code-p))
(defun control-code-p (code)
  "True when CODE is a control character's: 0 to 31, 127 to 159."
  (or (< code 32) (<= 127 code 159)))

(defparameter *direction-controls*
  '((#x061C . #x061C) (#x200E . #x200F) (#x202A . #x202E) (#x2066 . #x2069))
  "Code point ranges of the invisible characters that change the direction text
is drawn in. They are shown as a stand-in of one column of their own, so that
none can make a file name, buffer name or message read in another order.")

(defun in-ranges-p (code ranges)
  "True when CODE falls in one of RANGES, a list of (LOW . HIGH) conses."
  (loop for (low . high) in ranges thereis (<= low code high)))

(defun line-separator-code-p (code)
  "True when CODE is the line separator U+2028 or the paragraph separator
U+2029, which end a line where they are drawn: they are shown as their code
everywhere, <2028>, as a control character is."
  (<= #x2028 code #x2029))

(defun line-control-code-p (code)
  "True when the character of CODE breaks or turns round a line of text read
outside Tuatara: a control character's (CONTROL-CODE-P), the line or paragraph
separator (LINE-SEPARATOR-CODE-P), or one that changes the direction text is
drawn in (*DIRECTION-CONTROLS*)."
  (or (control-code-p code)
      (and (>= code #x61C) (or (line-separator-code-p code) (in-ranges-p code *direction-controls*)))))

(defun invisible-code-display (code)
  "The text the character of CODE, one that draws nothing or changes the
direction text is drawn in, is shown as where it would otherwise hide: its
code in hexadecimal between angle brackets, four digits at least, as <FEFF>,
<202E> or <E0020>."
  (format nil "<~4,'0X>" code))

(defun one-line (text)
  "TEXT on one line: each run of line ends, tabs and other control characters
in it one space, each line separator and direction control written as its code
(<2028>, <202E>), and the spaces at its ends left out, so that it can be shown
or written where a line is expected (a name, a value, a reason given by a
program), reads there in the order it was written and still says what it
holds. NIL for NIL."
  (and text
       (let ((out (make-string-output-stream)) (blank nil))
         (loop for c across text
               for code = (char-code c)
               do (if (control-code-p code)
                      (setf blank t)
                      (progn (when blank (write-char #\Space out) (setf blank nil))
                             (if (line-control-code-p code)
                                 (write-string (invisible-code-display code) out)
                                 (write-char c out)))))
         (string-trim " " (get-output-stream-string out)))))

(sb-ext:define-load-time-global **control-displays**
    (let ((texts (make-array 160 :initial-element nil)))
      (dotimes (code 160 texts)
        (setf (svref texts code)
              (cond ((< code 32) (coerce (list #\^ (code-char (+ code 64))) 'string))
                    ((= code 127) "^?")
                    ((>= code 128) (format nil "\\x~:@(~2,'0x~)" code))))))
  "The text each control character is shown as, by its code below 160, made once.")

(defun control-char-display (char)
  "The text a control character is shown as: ^A for code 1, ^? for 127, \\x85 for C1 controls.
The text is shared: it must not be changed."
  (svref **control-displays** (char-code char)))

(defun log-text (text)
  "TEXT as it may be written in a log read in a terminal: each control
character in it shown as CONTROL-CHAR-DISPLAY shows it but the tab and the
line end, each line separator and direction control as its code (<2028>), and
each line after the first begun with a tab, which no line of the log of its
own begins with. So no text from elsewhere (a file's name, what a program
said) moves the terminal's cursor, stands as a line of its own or reads in
another order. TEXT itself when it needs none of it."
  (flet ((shown-p (c) (and (line-control-code-p (char-code c)) (char/= c #\Tab))))
    (if (find-if #'shown-p text)
        (with-output-to-string (out)
          (loop for c across text
                do (cond ((char= c #\Newline) (write-char c out) (write-char #\Tab out))
                         ((not (shown-p c)) (write-char c out))
                         ((control-code-p (char-code c)) (write-string (control-char-display c) out))
                         (t (write-string (invisible-code-display (char-code c)) out)))))
        text)))
