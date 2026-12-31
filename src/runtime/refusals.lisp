;;;; src/runtime/refusals.lisp --- Refusals and failures told in words.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

(define-condition refusal (simple-error) ()
  (:documentation "The editor saying no to what was asked, in words of its own (REFUSE): told in
full even while a secret is at hand, so its words never hold text of a buffer."))

(defgeneric host-write-keys (host control)
  (:documentation "CONTROL, a control string for FORMAT, with the keys of the commands it names as
\\=\\[COMMAND] and the rest written in, as they are bound now; without a command loop,
which has no keys, as it is.")
  (:method ((host host) control)
    control))

(defun refuse (control &rest arguments)
  "Say no to what was asked, in the words FORMAT makes of CONTROL and
ARGUMENTS, as an error (a REFUSAL): the command stops and the words are told
as they are, a secret at hand or not. The keys CONTROL names as
\\=\\[COMMAND] and the rest (SUBSTITUTE-COMMAND-KEYS) are those bound now, as in
a message; what ARGUMENTS hold is never read as keys. ARGUMENTS may name a
buffer, a file or a key, never hold a buffer's text."
  (error 'refusal :format-control (host-write-keys *host* control) :format-arguments arguments))

(defun failure-words (condition &key said)
  "CONDITION, an error caught, in words, for the debug log or, with SAID true,
for a message saying what failed. It is what the condition itself says (\"No
such file\"). While a secret is at hand (*SECRET-AT-HAND* true, as the editor
makes it around work on a buffer kept secret), it is only its kind, \"a
file-error\", since what it says could hold the secret. With SAID, a REFUSAL
keeps its words even then: they are the editor's own. Say a failure through
it rather than writing the condition into a message yourself, and nothing
secret is ever shown."
  (if (and *secret-at-hand* (not (and said (typep condition 'refusal))))
      (format nil "a ~(~a~)" (type-of condition))
      (condition-words condition)))

;;; Reading nested data from a file

(defvar *reading-depth* 0
  "How many levels deep the readers of nested data from a file are now, on
this thread (WITH-DEPTH-LIMIT).")

(defmacro with-depth-limit ((limit &optional (what "The data")) &body body)
  "Run BODY one level of nesting deeper, as a reader of nested data from a
file does on going into a list, an element or an object, and return what it
returns. When that makes more than LIMIT levels, BODY is not run: it is
refused (REFUSE), WHAT, a phrase, saying what is nested too deep. Levels are
counted on each thread, by every reader under way on it."
  `(let ((*reading-depth* (1+ *reading-depth*)))
     (when (> *reading-depth* ,limit)
       (refuse "~a is nested more than ~d deep" ,what ,limit))
     ,@body))
