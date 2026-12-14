;;;; lisp/selecting/characters.lisp --- Characters by their Unicode names: C-x 8 RET.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(defun unicode-name (char)
  "CHAR's Unicode name, as the standard writes it (LATIN SMALL LETTER E WITH
ACUTE), or an empty string for one that has none: a control character, or a
code with no character given it yet."
  (let ((name (char-name char)))
    (if (and name (> (length name) 1)
             (not (eq (sb-unicode:general-category char) :cc))
             (not (cl-ppcre:scan "^U[0-9A-F]+$" name)))
        (substitute #\Space #\_ (string-upcase name))
        "")))

(defun code-point-label (char)
  "CHAR, a character or its code, as Unicode names its code point: U+00E9, at
least four hexadecimal digits."
  (format nil "U+~4,'0X" (if (characterp char) (char-code char) char)))

(defvar *character-name-table* nil
  "Every character that has a Unicode name, as a vector of (CODE . NAME) in
order of code, once listed (LIST-CHARACTER-NAMES); NIL before. Kept for the
session: finding the names is the slow part of listing them.")

(defvar *character-names* nil
  "A weak pointer to the characters' names as completion candidates
\(CHARACTER-NAMES), made from *CHARACTER-NAME-TABLE*, or NIL before they are
first made: \\[insert-char] used again soon after finds them at once, and
the next collection of garbage lets them go.")

(defvar *character-names-thread* nil
  "The thread listing the characters' names, running or ended, or NIL.")

(defun character-shown (char)
  "CHAR as a list of characters shows it: a mark that combines with the
character before it on a dotted circle, as Unicode's charts show one."
  (if (member (sb-unicode:general-category char) '(:mn :me))
      (format nil "~c~c" (code-char #x25CC) char)
      (string char)))

(defun list-character-names ()
  "Every character that has a Unicode name, as a vector of (CODE . NAME) in
order of code. Control characters are left out."
  (coerce (loop for code below char-code-limit
                for char = (code-char code)
                for spaced = (if char (unicode-name char) "")
                when (plusp (length spaced))
                  collect (cons code spaced))
          'simple-vector))

(defun character-candidates (table)
  "TABLE, as LIST-CHARACTER-NAMES gives it, as completion candidates: each
matched by its name, shown as the character, its name and its code (U+00E9),
its value the code."
  (map 'list (lambda (entry)
               (destructuring-bind (code . spaced) entry
                 (make-candidate spaced :value code
                                        :columns (list (list (character-shown (code-char code)) nil 3)
                                                       spaced
                                                       (list (code-point-label code) :completion-annotation)))))
       table))

(defun kept-character-names ()
  "The characters' names as completion candidates while they are still held
\(*CHARACTER-NAMES*), else NIL."
  (and *character-names* (sb-ext:weak-pointer-value *character-names*)))

(defun character-names ()
  "The characters' names as completion candidates, those still held
\(*CHARACTER-NAMES*), else made on a thread of their own, the editor reading
keys meanwhile; the names are found the first time and kept
\(*CHARACTER-NAME-TABLE*), the candidates held only until garbage is
collected: \\`C-g' gives up the command, the listing going on, for next
time. A listing that failed is started again; NIL while there are still no
names."
  (or (kept-character-names)
      (let ((thread *character-names-thread*))
        (or (run-and-wait-interruptibly (if (and thread (sb-thread:thread-alive-p thread))
                                            thread
                                            (setf *character-names-thread*
                                                  (tuatara.runtime:make-guarded-thread
                                                   (lambda ()
                                                     (let ((names (character-candidates
                                                                   (or *character-name-table*
                                                                       (setf *character-name-table*
                                                                             (list-character-names))))))
                                                       ;; the thread, ended, holds them no longer once let go
                                                       (setf *character-names* (sb-ext:make-weak-pointer names)
                                                             *character-names-thread* nil)
                                                       names))
                                                   :name "tuatara character names")))
                                        :message "Listing the characters' names...")
            (kept-character-names)))))

(defun character-code-from (input)
  "The character code INPUT gives: a Unicode name in any case, its words apart
by spaces or _; hex digits (e9, 1F600), U+ and hex digits, #x and hex, #o
and octal, #10r and decimal. NIL when it gives none, a code past Unicode's,
or one of the surrogate codes D800 to DFFF, which name no character."
  (let* ((text (string-trim " " input))
         (code (or (let ((char (name-char (substitute #\_ #\Space text))))
                     (and char (> (length text) 1) (char-code char)))
                   (multiple-value-bind (match groups)
                       (cl-ppcre:scan-to-strings
                        "^(?i)(?:(?:U\\+|#x)([0-9a-f]+)|([0-9a-f]+)|#o([0-7]+)|#10r([0-9]+))$" text)
                     (when match
                       (cond ((aref groups 0) (parse-integer (aref groups 0) :radix 16))
                             ((aref groups 1) (parse-integer (aref groups 1) :radix 16))
                             ((aref groups 2) (parse-integer (aref groups 2) :radix 8))
                             (t (parse-integer (aref groups 3)))))))))
    (and code (< code char-code-limit) (not (<= #xd800 code #xdfff)) (code-char code) code)))

(define-command insert-char ()
  "Insert a character by its Unicode name or its code. Every named character
is listed as you type, shown with its code; e9, U+00E9 or #xe9 for its code in
hex, #o351 in octal. With a count, that many: a count past what may be
inserted at once is refused once the character is given."
  (let ((b (current-buffer)))
    (check-writable b)
    (let* ((names (or (character-names) (refuse "No character names could be listed")))
           (chosen (completing-read "Insert character (Unicode name or hex): " names
                                    :reselect t
                                    :select (lambda (shown input)
                                              (or (position (string-trim " " input) shown
                                                            :key #'candidate-string :test #'string-equal)
                                                  0))))
           (code (if (integerp chosen) chosen (character-code-from chosen)))
           (count (insert-count)))
      (if code
          (when (plusp count)
            (goto (tuatara.buffer:buffer-insert b (point) (make-string count :initial-element (code-char code)))))
          (message "No character is called ~a" chosen)))))

(defun install-characters (editor)
  "Bind \\[insert-char]."
  (define-key (editor-global-keymap editor) "C-x 8 RET" 'insert-char))
