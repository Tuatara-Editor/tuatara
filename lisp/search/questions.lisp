;;;; lisp/search/questions.lisp --- Asking for a pattern, with its history.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The question many commands ask for a pattern in the minibuffer, a regular
;;;; expression or literal text switched by a key, why one cannot be used said
;;;; in its prompt, and the history of the patterns typed. It is loaded before
;;;; the other files of searching, with the questions of the editing commands,
;;;; as those and the lists of files ask it too.

(in-package #:tuatara.defaults)

(define-record (pattern-entry (:constructor make-pattern-entry (pattern regex &key replacement flags))
                              (:copier nil))
  "A pattern typed in a question, kept as what it means rather than as it was
typed, so that another question can be given it in its own syntax
\(PATTERN-AS-ASKED): the PATTERN, a regular expression when REGEX is true,
else the plain text itself; and for a replacement, REPLACEMENT as it was
typed, which reads & and \\1 when REGEX is true, and its FLAGS."
  (pattern "" :type string :documentation "The pattern of PATTERN-ENTRY.")
  (regex t :documentation "True when the pattern of PATTERN-ENTRY is a regular expression, NIL for plain text.")
  (replacement nil :documentation "The replacement of PATTERN-ENTRY as it was typed, or NIL for none.")
  (flags "" :type string :documentation "The flags typed after the replacement of PATTERN-ENTRY."))

(defvar *pattern-history* '()
  "The patterns typed in the questions that take one, most recent first, each
a PATTERN-ENTRY, one list for them all: a search (\\[regex-search-forward]) and
its replacements, a search filter, keep-lines and flush-lines, a split,
sort-regexp-fields. M-p and M-n bring them back as the next is typed, each
written as the question asking reads it (PATTERNS-AS-ASKED). Kept while the
editor runs, never written to a file.")

(defun keep-typed-pattern (entry)
  "Put ENTRY, a PATTERN-ENTRY for what was typed in a question that takes a
pattern, first in *PATTERN-HISTORY*, once; nothing for an empty pattern."
  (when (plusp (length (pattern-entry-pattern entry)))
    (flet ((parts (entry)
             (list (pattern-entry-pattern entry) (pattern-entry-regex entry) (pattern-entry-replacement entry)
                   (pattern-entry-flags entry))))
      (let ((new (parts entry)))
        (setf *pattern-history*
              (pushed-and-kept entry (remove-if (lambda (old) (equal (parts old) new)) *pattern-history*)))))))

(defun escape-separators (text regex)
  "TEXT, a pattern or a replacement, with each slash that would end it in a
search line escaped (SPLIT-SEARCH-LINE): none after a backslash, nor, when
REGEX is true, inside a set or quoted text of a pattern."
  (with-output-to-string (out)
    (let ((i 0) (n (length text)))
      (loop while (< i n)
            do (let ((run (and regex (pattern-run-end text i))))
                 (cond (run (write-string text out :start i :end run) (setf i run))
                       ((char= (char text i) #\\)
                        (write-string text out :start i :end (min n (+ i 2)))
                        (incf i 2))
                       (t (when (char= (char text i) #\/) (write-char #\\ out))
                          (write-char (char text i) out)
                          (incf i))))))))

(defun escape-plain (text special &optional spelled)
  "TEXT, plain text, written for a question in which a backslash escapes: a
backslash before each character of SPECIAL, a string; with SPELLED, for a
question that reads them so, \\n and \\t for a newline and a tab."
  (with-output-to-string (out)
    (loop for c across text
          do (cond ((and spelled (char= c #\Newline)) (write-string "\\n" out))
                   ((and spelled (char= c #\Tab)) (write-string "\\t" out))
                   (t (when (find c special) (write-char #\\ out))
                      (write-char c out))))))

(defun pattern-as-asked (entry &key regex escapes parsed flags)
  "ENTRY, a PATTERN-ENTRY, written for a question to read with the meaning it
was typed with, or NIL when the question cannot be given it. REGEX is true
when the question reads a regular expression, else plain text: a pattern
typed as plain text is quoted for a regular expression, and one typed as a
regular expression is not offered as plain text. With ESCAPES the question
reads plain text as a search line's pattern (TYPED-PATTERN), with \\/ and
\\\\ for a slash and a backslash. With PARSED the question reads
pattern/replacement: slashes are escaped, and a replacement is written after
the pattern, one typed as plain text with its & and backslashes escaped where
they would be read; with FLAGS its flags too. A question that takes no
replacement is given the pattern alone. Plain text is written one way for
every question that reads a search line, one with ESCAPES or PARSED
\(PARSE-SEARCH-LINE): its slashes and backslashes escaped, a line break or a
tab in it as it is."
  (let ((typed-as-regex (pattern-entry-regex entry))
        (pattern (pattern-entry-pattern entry))
        (replacement (pattern-entry-replacement entry)))
    (when (or regex (not typed-as-regex))
      (let ((pattern (cond ((and regex (not typed-as-regex)) (search-quote pattern t :parsed parsed))
                           ((and parsed regex) (escape-separators pattern t))
                           ((and (not regex) (or parsed escapes)) (escape-plain pattern "\\/"))
                           (t pattern)))
            (replacement (and parsed replacement
                              (cond ((eq (and regex t) (and typed-as-regex t)) replacement)
                                    (t (escape-plain (literal-replacement replacement) "\\&/" t))))))
        (format nil "~a~@[/~a~]~:[~;/~a~]" pattern replacement
                (and replacement flags (plusp (length (pattern-entry-flags entry))))
                (pattern-entry-flags entry))))))

(defun patterns-as-asked (&rest keys &key regex escapes parsed flags)
  "The patterns typed before (*PATTERN-HISTORY*), newest first, each written
for a question to read (PATTERN-AS-ASKED, which takes KEYS: REGEX, ESCAPES,
PARSED and FLAGS), those it cannot be given left out."
  (declare (ignore regex escapes parsed flags))
  (remove-duplicates (loop for entry in *pattern-history*
                           for text = (apply #'pattern-as-asked entry keys)
                           when text collect text)
                     :test #'string= :from-end t))

(defvar *last-typed* 0
  "The internal real time at which the text of a question taking a pattern
last changed.")

(defvar *toggle-pattern-kind* nil
  "While a question other than a search's asks for a pattern
(CALL-WITH-PATTERN-QUESTION, \\[search-in-files]): a function of no arguments that switches it between a
regular expression and literal text, for \\[search-toggle-regex].")
(pushnew '*toggle-pattern-kind* *question-variables*)

(defvar *pattern-finish* nil
  "While CALL-WITH-PATTERN-QUESTION asks: a function of no arguments that ends its
question when what is typed can be used, and otherwise says why in the prompt.")
(pushnew '*pattern-finish* *question-variables*)

(defvar *pattern-keymap* (make-keymap :name "pattern")
  "The keys of every question that takes a pattern, before the minibuffer's:
\\<pattern>\\[search-toggle-regex] switches between a regular expression and literal text.")

(define-keys *pattern-keymap* '(("M-r" search-toggle-regex)))

(defvar *pattern-answer-keymap* (make-keymap :name "pattern-answer" :parent *pattern-keymap*)
  "The keys of a question that takes a pattern as its answer (READ-PATTERN):
those of *PATTERN-KEYMAP*, and \\<pattern-answer>\\[pattern-finish], which waits for a
pattern that can be used.")

(define-command pattern-finish ()
  "In a question that takes a pattern: take what is typed, or when it cannot
be used, say why in the prompt and wait for it to be mended
\(\\<minibuffer>\\[minibuffer-cancel] gives up)."
  (if *pattern-finish* (funcall *pattern-finish*) (finish-minibuffer)))

(define-keys *pattern-answer-keymap* '(("RET" pattern-finish) ("C-j" pattern-finish)))

(defun pattern-kind-words (regex)
  "How a question that takes a pattern names it, first in its prompt: literal
for literal text, else regex, or thorough regex with *REGEX-THOROUGH*; REGEX
tells which."
  (cond ((not regex) "literal")
        (tuatara.syntax:*regex-thorough* "thorough regex")
        (t "regex")))

(defun pattern-prompt (regex words &optional note)
  "The prompt of a question that takes a pattern, its kind first, as REGEX
says (PATTERN-KIND-WORDS), then WORDS saying what is done with it, and NOTE
in brackets when given. The note says why the pattern cannot be used, as in
Regex keep lines [incomplete]: , or what else there is to know of the answer."
  (format nil "~a ~a~@[ [~a]~]: " (string-capitalize (pattern-kind-words regex) :end 1) words note))

(defun pattern-problem (text regex)
  "Why TEXT cannot be used as a pattern, a regular expression when REGEX is
true, else literal text; NIL when it can, or is empty."
  (and (plusp (length text)) regex
       (nth-value 1 (make-pattern-matcher text :regex t))))

(defun pattern-regex (text regex)
  "TEXT, a pattern READ-PATTERN read, as a regular expression: as it is when
REGEX is true, else literal text with every special character escaped
\(SEARCH-QUOTE)."
  (if regex text (search-quote text t :parsed nil)))

(defun pattern-problem-memo (problem)
  "A function of a text and whether it is a regular expression giving what
PROBLEM, a function of the same, says of them, worked out once while both stay
as they were: a question's prompt asks at every redraw."
  (let ((checked (list nil)))
    (lambda (text regex)
      (let ((key (cons text regex)))
        (if (equal (car checked) key)
            (cdr checked)
            (cdr (setf checked (cons key (funcall problem text regex)))))))))

(defun call-with-pattern-question (words ask &optional (problem #'pattern-problem))
  "Ask a question whose answer is a pattern, for what WORDS says is done with
it: call ASK, which reads it with *PATTERN-ANSWER-KEYMAP*, while
\\<pattern>\\[search-toggle-regex] switches between a regular expression and
literal text and \\<pattern-answer>\\[pattern-finish] takes what is typed only
when it can be used. ASK is given two functions: one of what is typed giving
the question's prompt (PATTERN-PROMPT, with why it cannot be used), and one of
no arguments, true while a regular expression is asked for. PROBLEM, a
function of the text and that, says why it cannot be used, or NIL. Returns
what ASK returns, and as a second value whether a regular expression was asked
for at the end."
  (let* ((regex t)
         (problem (pattern-problem-memo problem))
         (*toggle-pattern-kind* (lambda () (setf regex (not regex))))
         (*pattern-finish* (lambda ()
                             (unless (funcall problem (editor-minibuffer-text *editor*) regex)
                               (finish-minibuffer)))))
    (values (funcall ask
                     (lambda (text) (pattern-prompt regex words (funcall problem text regex)))
                     (lambda () regex))
            regex)))

(defun read-pattern (words &key (initial "") count escapes)
  "Ask for a pattern for what WORDS says is done with it (\"keep lines\"), the
prompt naming its kind first as a search's does (Regex keep lines: ).
\\<pattern>\\[search-toggle-regex] switches between a regular expression and
literal text. \\<minibuffer>\\[minibuffer-previous-history] and
\\[minibuffer-next-history] bring back the patterns typed before
\(*PATTERN-HISTORY*), each as this question reads it, of the kind it then
asks for (PATTERNS-AS-ASKED). With ESCAPES the question reads what is typed
as a search line's pattern (TYPED-PATTERN): in literal text \\/ and \\\\ for a
slash and a backslash. A regular expression that cannot be used says why in the
prompt, \\<pattern-answer>\\[pattern-finish] waiting for it to be mended.
INITIAL is offered to begin with. COUNT, a function of what is typed and
whether it is a regular expression, keeps a count up to date as it is typed
and returns two values, as PATTERN-COUNT-UPDATE does: true while it counts,
and what to show before the prompt. Returns what was typed, kept among the
patterns typed before, and as a second value whether it is a regular
expression."
  (multiple-value-bind (text regex)
      (call-with-pattern-question
       words
       (lambda (prompt kind)
         (flet ((typed () (editor-minibuffer-text *editor*)))
           (read-string (funcall prompt initial)
                        :initial initial :keymap *pattern-answer-keymap*
                        :history (lambda () (patterns-as-asked :regex (funcall kind) :escapes escapes))
                        :changed (lambda (text)
                                   (declare (ignore text))
                                   (setf *last-typed* (get-internal-real-time)))
                        :update (lambda ()
                                  (multiple-value-bind (going shown)
                                      (if count (funcall count (typed) (funcall kind)) (values nil nil))
                                    (values going (funcall prompt (typed)) shown))))))
       (lambda (text regex)
         (pattern-problem (if escapes (typed-pattern text regex) text) regex)))
    ;; kept as it was meant, as the question's caller reads it
    (keep-typed-pattern (make-pattern-entry (if escapes (typed-pattern text regex) text) regex))
    (values text regex)))
