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

(sb-ext:define-load-time-global **octet-escapes**
    (let ((texts (make-array 256)))
      (dotimes (octet 256 texts)
        (setf (svref texts octet) (format nil "\\x~:@(~2,'0x~)" octet))))
  "The text \\xNN of each octet, by its value, made once.")

(defun raw-byte-display (code)
  "The text the character of CODE, a raw byte's (an octet that is not UTF-8,
U+DC80..U+DCFF), is shown as: \\x80 for the octet #x80. The text is shared:
it must not be changed."
  (svref **octet-escapes** (logand code #xFF)))

(defparameter *invisible-characters*
  '((#x00AD . #x00AD) (#x061C . #x061C) (#x115F . #x1160) (#x17B4 . #x17B5) (#x180E . #x180E)
    (#x200B . #x200F) (#x202A . #x202E) (#x2060 . #x2064) (#x2066 . #x206F) (#x2800 . #x2800) (#x3164 . #x3164)
    (#xFEFF . #xFEFF) (#xFFA0 . #xFFA0) (#xFFF9 . #xFFFB) (#x1D173 . #x1D17A) (#xE0001 . #xE0001)
    (#xE0020 . #xE007F))
  "Code point ranges of the characters that draw nothing of their own and
join no letter: the soft hyphen, the byte-order mark, the zero-width spaces
and joiners, the word joiner, the marks and controls that set the direction
text is drawn in, the fillers (the Hangul ones and the empty braille
pattern), the annotation and musical format controls and the tags. While a
buffer is set to show them, each is shown in its text as its code, <FEFF>
for the byte-order mark, so that none can hide, or make two names that
differ look alike.")

(defun mark-code-p (code)
  "True when the character of CODE is a mark that combines with the character
before it (an accent, a vowel sign)."
  (and (>= code #x300) (member (sb-unicode:general-category (code-char code)) '(:mn :me)) t))

(defun hiding-code-p (code)
  "True when the character of CODE is one that could hide, reorder or move to
another row what a name from elsewhere says: one that draws nothing
\(*INVISIBLE-CHARACTERS*) but the joiners U+200C and U+200D, which join
letters, or a line or paragraph separator. A name shows it as its code
\(ESCAPE-CONTROLS, through HIDING-AT-P, which keeps the tags of a flag)."
  (and (>= code #xAD)
       (or (line-separator-code-p code)
           (and (in-ranges-p code *invisible-characters*) (not (<= #x200C code #x200D))))))

(defun flag-tags-end (text start)
  "Where the tags of a flag that begin at START in TEXT end: after one to six
tag digits or small letters (U+E0030-E0039, U+E0061-E007A) and the cancel
tag U+E007F, as the flags of England, Scotland and Wales are written after
U+1F3F4; NIL when no such tags begin there."
  (loop for i from start below (min (length text) (+ start 7))
        for code = (char-code (char text i))
        do (cond ((or (<= #xE0030 code #xE0039) (<= #xE0061 code #xE007A)))
                 ((and (= code #xE007F) (> i start)) (return (1+ i)))
                 (t (return nil)))))

(defparameter *attached-characters*
  (let ((joining '((#x0600 . #x1CFF) (#xA800 . #xABFF) (#xFB1D . #xFDFF) (#xFE70 . #xFEFC) (#x10A00 . #x11FFF)
                   (#x1E900 . #x1E95F)))
        (pictures '((#x23 . #x23) (#x2A . #x2A) (#x30 . #x39) (#xA9 . #xA9) (#xAE . #xAE) (#x203C . #x203C)
                    (#x2049 . #x2049) (#x2100 . #x2BFF) (#x3000 . #x303F) (#x3200 . #x32FF) (#x1F000 . #x1FAFF)))
        (ideographs '((#x3400 . #x9FFF) (#xF900 . #xFAFF) (#x20000 . #x3FFFF))))
    `((#x200C #x200C ,@joining)
      (#x200D #x200D ,@joining ,@pictures (#xFE0F . #xFE0F) (#xE007F . #xE007F))
      (#x034F #x034F (#x0300 . #x034E) (#x0350 . #x036F) (#x0591 . #x05F4))
      (#x180B #x180D (#x1820 . #x18AF))
      (#x180F #x180F (#x1820 . #x18AF))
      (#xFE00 #xFE0F ,@joining ,@pictures ,@ideographs (#xFF00 . #xFFEF))
      (#xE0100 #xE01EF ,@ideographs)))
  "The characters that draw nothing and belong to the one before them, each
\(LOW HIGH (LOW . HIGH)...): the code points of the joiners, the grapheme joiner
and the variation selectors, and those of the characters each can follow: a
letter of a script written joined, as Persian and those of India are, a picture,
an ideograph.")

(defun attached-code-p (code)
  "True when the character of CODE draws nothing and belongs to the one before it
\(*ATTACHED-CHARACTERS*)."
  (and (>= code #x34F) (loop for (low high) in *attached-characters* thereis (<= low code high))))

(defun hiding-at-p (text index)
  "True when the character at INDEX of TEXT could hide, reorder or move what a
name from elsewhere says (HIDING-CODE-P); a tag only when it is no part of a
flag (FLAG-TAGS-END), and a joiner or a selector only when what is before it is
none it can belong to (*ATTACHED-CHARACTERS*), as between two Latin letters."
  (let ((code (char-code (char text index))))
    (cond ((attached-code-p code)
           (let ((before (if (zerop index) 0 (char-code (char text (1- index))))))
             (not (loop for (low high . after) in *attached-characters*
                        thereis (and (<= low code high) (in-ranges-p before after))))))
          ((<= #xE0020 code #xE007F)
           (let ((base (loop for i from (1- index) downto (max 0 (- index 7))
                             for before = (char-code (char text i))
                             when (= before #x1F3F4) return i
                             unless (<= #xE0020 before #xE007E) return nil)))
             (not (and base (let ((end (flag-tags-end text (1+ base)))) (and end (< index end)))))))
          (t (hiding-code-p code)))))

;;; Words from elsewhere, written out with no character hidden

(sb-ext:define-load-time-global **line-in-log** (coerce '(#\Newline #\Tab) 'string)
  "What a line end within one text of a log is written as.")

(defun escape-controls (text &optional spans (which :controls))
  "TEXT with each control character in it written as the editor shows one in
text (^J for a newline, ^I for a tab, \\x85 for code 133). Each invisible
character that changes the direction text is drawn in, draws nothing at all
or starts another line (HIDING-AT-P) is written as its code (<202E>, <200B>,
<2028>). So the text takes one line, reads in the order it is written and
hides no character. This is how words from elsewhere (a file's name, what a file
or a program says) are shown in a list, a heading, a message, the panel under
the prompt or the window's title.
With WHICH :LINES, the text keeps its tabs and its lines, each after the first
begun with a tab, which no line of a log's own begins with: so a text in a log
read in a terminal neither moves its cursor nor stands as a line of the log.
With WHICH :RAW-BYTES, only each raw byte's character (U+DC80..U+DCFF, an
octet that is not UTF-8) is written, as \\xNN, in the four columns its width
counts: a row of the screen, laid out already, as it is painted.
Returns TEXT itself when it has none. The second value is SPANS, lists (START
END FACE) over TEXT's characters, moved to match. TUATARA.FRONTEND:SHOWN-WORDS
leaves those characters out instead."
  (flet ((shown (i)
           ;; the text the character at I is written as, or NIL to leave it as it is
           (let* ((c (char text i)) (code (char-code c)))
             (cond ((eq which :raw-bytes) (and (<= #xDC80 code #xDCFF) (raw-byte-display code)))
                   ((and (eq which :lines) (char= c #\Tab)) nil)
                   ((and (eq which :lines) (char= c #\Newline)) **line-in-log**)
                   ((control-code-p code) (control-char-display c))
                   ((hiding-at-p text i) (invisible-code-display code))))))
    (if (loop for i below (length text) thereis (shown i))
        (let ((moved (make-array (1+ (length text)))) (at 0))
          (values (with-output-to-string (out)
                    (loop for c across text
                          for i from 0
                          do (setf (aref moved i) at)
                             (let ((shown (shown i)))
                               (if shown
                                   (progn (write-string shown out) (incf at (length shown)))
                                   (progn (write-char c out) (incf at)))))
                    (setf (aref moved (length text)) at))
                  (loop for (start end face) in spans
                        collect (list (aref moved (min start (length text)))
                                      (aref moved (min end (length text)))
                                      face))))
        (values text spans))))
