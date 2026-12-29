;;;; src/runtime/secrets.lisp --- Variables whose value is never shown: a password or a key kept in one.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

(defvar *secret-variables* '()
  "The variables marked as holding a secret (MARK-SECRET), symbols.")

(defun mark-secret (variable)
  "Say that VARIABLE, a symbol, holds a secret: a password, a token, a key.
Help, completion and what is said of a setting then tell only whether it is
set, and a text of eight characters or more that it holds is left out of the
debug log, of what an error says and of every message, in the echo area and in
*Messages*. For a setting, write
:SECRET T in its definition instead. For any other variable, call this just
after its DEFVAR: (mark-secret '*my-token*). An init file may mark any
variable so. The mark stays until Tuatara ends. Returns VARIABLE."
  (check-type variable symbol)
  (pushnew variable *secret-variables*)
  variable)

(defun variable-value-words (variable printer &optional (value (and (boundp variable) (symbol-value variable))))
  "What a person is shown of VALUE, held by VARIABLE, a symbol, unless another
is given: what PRINTER, a function of the value, makes of it, or for a
variable marked secret (MARK-SECRET) only whether it is set, NIL counting as
not set. Everything that shows a variable's value asks here."
  (cond ((not (member variable *secret-variables*)) (funcall printer value))
        (value "(secret, set)")
        (t "(secret, not set)")))

(defparameter *secret-text-least* 8
  "The fewest characters of a secret looked for in a text about to be logged or
said (SECRETS-HIDDEN). A shorter one is found in ordinary words too, and the
places it was taken out of would tell it.")

(defun public-key-line-p (line)
  "True for a LINE that every key of its kind has, such as
-----BEGIN PRIVATE KEY-----, and so tells nothing of a secret it is a line of."
  (cl-ppcre:scan "^-{4,5} ?(BEGIN|END) [A-Z0-9 ]+-{4,5}$" line))

(defun secret-text-forms (value)
  "The texts to look for of VALUE, a text a variable marked secret holds: as it
is, without the blanks and line ends around it, and, when it has several lines,
each of them without the blanks around it, but for those that are public in
every key (PUBLIC-KEY-LINE-P); and all of these as Lisp prints them and with
their control characters written out (ESCAPE-CONTROLS). Those shorter than
*SECRET-TEXT-LEAST* are left out."
  (let ((texts '()) (blanks '(#\Space #\Tab #\Newline #\Return #\Page)))
    (labels ((note (text)
               (when (>= (length text) *secret-text-least*) (push (coerce text '(simple-array character (*))) texts)))
             (note-forms (text)
               (let* ((printed (let ((*print-readably* nil)) (prin1-to-string text)))
                      (inside (subseq printed 1 (1- (length printed)))))
                 (note text)
                 (note inside)
                 (note (values (escape-controls text)))
                 (note (values (escape-controls inside))))))
      (let ((trimmed (string-trim blanks value)))
        (note-forms value)
        (note-forms trimmed)
        (when (find #\Newline trimmed)
          (dolist (line (uiop:split-string trimmed :separator '(#\Newline)))
            (let ((line (string-trim blanks line)))
              (unless (public-key-line-p line) (note-forms line)))))))
    texts))

(defvar *secret-texts-made* (constantly nil)
  "A function of the hashes of values that gives what SECRET-TEXTS made of them,
when it made it last, and T; a function, as help and completion would show a
list.")

(defun secret-texts ()
  "The texts to look for of what the variables marked secret hold, each a string
or one in a list (SECRET-TEXT-FORMS), the longest first; not to be changed.
Complexity: O(size of the values), a hash of each; the texts are made only when
a value is another than the last time."
  (let ((values '()) (left 1000))       ; a list may be circular
    (labels ((walk (value)
               (loop while (and (consp value) (plusp (decf left)))
                     do (walk (pop value)))
               (when (stringp value) (push value values))))
      (dolist (variable *secret-variables*)
        (when (boundp variable) (walk (symbol-value variable)))))
    (let ((hashes (mapcar #'sxhash values)))
      (multiple-value-bind (texts made) (funcall *secret-texts-made* hashes)
        (unless made
          (setf texts (sort (remove-duplicates (mapcan #'secret-text-forms values) :test #'equal)
                            #'> :key #'length)
                *secret-texts-made* (lambda (asked) (and (equal asked hashes) (values texts t)))))
        texts))))

(defun text-within-p (part text)
  "True when the string PART is in the string TEXT. Complexity: O(length of TEXT)
for a PART whose first characters are seldom in it."
  (declare (type (simple-array character (*)) part text) (optimize speed))
  (let ((size (length part)) (first (char part 0)))
    (loop for start of-type fixnum from 0 to (- (length text) size)
            thereis (and (char= first (char text start))
                         (loop for index of-type fixnum from 1 below size
                               always (char= (char part index) (char text (+ start index))))))))

(defun secrets-hidden (text)
  "TEXT, a string about to be logged or said, with (secret) in place of each text a
variable marked secret holds (MARK-SECRET), and of each of its lines. TEXT itself
when it has none. Half a line is not found: hide before TEXT is cut, or have
TUATARA.DISPLAY:SHORTEN-TOLD do both.
Complexity: O(length of TEXT) for each secret and each line of one."
  (let ((secrets (and *secret-variables* (secret-texts))))
    (if (null secrets)
        text
        (let* ((given (coerce text '(simple-array character (*)))) (hidden given))
          (dolist (secret secrets (if (eq hidden given) text hidden))
            (when (text-within-p secret hidden)
              (setf hidden (coerce (cl-ppcre:regex-replace-all `(:sequence ,secret) hidden "(secret)")
                                   '(simple-array character (*))))))))))

(defun told-start (most writer)
  "The first MOST characters of a text about to be said, or a few less, without
what a variable marked secret holds (SECRETS-HIDDEN), one cut there too.
WRITER, a function of a number, gives that many of the first characters of the
text, or all when it has fewer: it is asked for as many more as the longest
secret has, so that none is met only in part."
  (let* ((longest (reduce #'max (and *secret-variables* (secret-texts)) :key #'length :initial-value 0))
         (text (funcall writer (+ most longest)))
         (hidden (secrets-hidden text))
         ;; a text there may be more of can end in part of a secret, never longer than the longest
         (sure (if (< (length text) (+ most longest)) (length hidden) (- (length hidden) longest))))
    (subseq hidden 0 (max 0 (min most sure)))))
