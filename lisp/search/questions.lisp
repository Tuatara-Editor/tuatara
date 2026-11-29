;;;; lisp/search/questions.lisp --- Asking for a pattern, with its history.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The question many commands ask for a pattern in the minibuffer, a regular
;;;; expression or literal text switched by a key, why one cannot be used said
;;;; in its prompt, and the history of the patterns typed. It is loaded before
;;;; the other files of searching, with the questions of the editing commands,
;;;; as those and the lists of files ask it too.

(in-package #:tuatara.defaults)

(define-record (pattern-entry (:constructor make-pattern-entry (pattern regex &key reach replacement flags))
                              (:copier nil))
  "A pattern typed in a question, kept as what it means rather than as it was
typed, so that another question can be given it in its own syntax
\(PATTERN-AS-ASKED): the PATTERN without its prefix, a regular expression when
REGEX is true, else the plain text itself; REACH, what its prefix asked for
\(PATTERN-PREFIX); and for a replacement, REPLACEMENT as it was typed, which
reads & and \\1 when REGEX is true, and its FLAGS."
  (pattern "" :type string :documentation "The pattern of PATTERN-ENTRY, without a prefix.")
  (regex t :documentation "True when the pattern of PATTERN-ENTRY is a regular expression, NIL for plain text.")
  (reach nil :documentation "What the prefix of PATTERN-ENTRY asked for: NIL, :LINE or :BUFFER (PATTERN-PREFIX).")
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
             (list (pattern-entry-pattern entry) (pattern-entry-regex entry) (pattern-entry-reach entry)
                   (pattern-entry-replacement entry) (pattern-entry-flags entry))))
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

(defun pattern-as-asked (entry &key regex prefix parsed flags)
  "ENTRY, a PATTERN-ENTRY, written for a question to read with the meaning it
was typed with, or NIL when the question cannot be given it. REGEX is true
when the question reads a regular expression, else plain text: a pattern
typed as plain text is quoted for a regular expression, and one typed as a
regular expression is not offered as plain text. With PREFIX the question
reads a prefix (PATTERN-PREFIX): the entry's is written, and a pattern that
begins with - or % has a backslash before it; without, the prefix is left
out. With PARSED the question reads pattern/replacement: slashes are escaped,
and a replacement is written after the pattern, one typed as plain text with
its & and backslashes escaped where they would be read; with FLAGS its flags
too. A question that takes no replacement is given the pattern alone. Plain
text is written one way for every question that reads a search line, one
with PREFIX or PARSED (PARSE-SEARCH-LINE): its slashes and backslashes
escaped, a line break or a tab in it as it is."
  (let ((typed-as-regex (pattern-entry-regex entry))
        (pattern (pattern-entry-pattern entry))
        (replacement (pattern-entry-replacement entry)))
    (when (or regex (not typed-as-regex))
      (let* ((pattern (cond ((and regex (not typed-as-regex)) (cl-ppcre:quote-meta-chars pattern))
                            ((and parsed regex) (escape-separators pattern t))
                            ((and (not regex) (or parsed prefix)) (escape-plain pattern "\\/"))
                            (t pattern)))
             (replacement (and parsed replacement
                               (cond ((eq (and regex t) (and typed-as-regex t)) replacement)
                                     (t (escape-plain (literal-replacement replacement) "\\&/" t)))))
             (start (cond ((not prefix) "")
                          ((eq (pattern-entry-reach entry) :line) "-")
                          ((eq (pattern-entry-reach entry) :buffer) "%")
                          ((and (plusp (length pattern)) (find (char pattern 0) "-%")) "\\")
                          (t ""))))
        (format nil "~a~a~@[/~a~]~:[~;/~a~]" start pattern replacement
                (and replacement flags (plusp (length (pattern-entry-flags entry))))
                (pattern-entry-flags entry))))))

(defun patterns-as-asked (&rest keys &key regex prefix parsed flags)
  "The patterns typed before (*PATTERN-HISTORY*), newest first, each written
for a question to read (PATTERN-AS-ASKED, which takes KEYS: REGEX, PREFIX,
PARSED and FLAGS), those it cannot be given left out."
  (declare (ignore regex prefix parsed flags))
  (remove-duplicates (loop for entry in *pattern-history*
                           for text = (apply #'pattern-as-asked entry keys)
                           when text collect text)
                     :test #'string= :from-end t))

(defvar *last-typed* 0
  "The internal real time at which the text of a question taking a pattern
last changed.")

(defvar *toggle-pattern-kind* nil
  "While a question other than a search's asks for a pattern (READ-PATTERN,
\\[search-in-files]): a function of no arguments that switches it between a
regular expression and literal text, for \\[search-toggle-regex].")
(pushnew '*toggle-pattern-kind* *question-variables*)

(defvar *pattern-finish* nil
  "While READ-PATTERN asks: a function of no arguments that ends its question
when what is typed can be used, and otherwise says why in the prompt.")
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

(defun refused-pattern-words (problem abort-keys)
  "What a prompt says when a pattern was refused for PROBLEM (PATTERN-PROBLEM):
the problem, to finish the pattern when it is incomplete or else to mend it,
or ABORT-KEYS, a key description, to give up."
  (format nil "~a; ~:[mend~;finish~] it, or ~a gives up" problem (string= problem "incomplete") abort-keys))

(defun refusable-pattern-prompt (regex words problem refused)
  "The prompt of a question that takes a pattern (PATTERN-PROMPT) for what
WORDS says is done with it, PROBLEM why what is typed cannot be used
\(PATTERN-PROBLEM) or NIL: once REFUSED, with what to do about it
\(REFUSED-PATTERN-WORDS)."
  (pattern-prompt regex words
                  (and problem
                       (if refused
                           (refused-pattern-words problem
                                                  (substitute-command-keys "\\<minibuffer>\\[minibuffer-cancel]"))
                           problem))))

(defun pattern-regex (text regex)
  "TEXT, a pattern READ-PATTERN read, as a regular expression: as it is when
REGEX is true, else literal text with every special character escaped."
  (if regex text (cl-ppcre:quote-meta-chars text)))

(defun pattern-prefix (text)
  "The prefix TEXT, typed at \\<normal>\\[split-selection] or a replacement's
prompt, begins with, as two values: its reach, and TEXT with the prefix taken
off. The reach is NIL without a prefix (the first match on each line), :LINE
after - (every match on each line, or in what is selected) and :BUFFER after %
(every match in the whole buffer). \\- and \\% at the start are a plain dash
and percent sign, with no prefix, in literal text and a regular expression
alike: f --hello takes every -hello, f \\-hello the first."
  (let ((first (and (plusp (length text)) (char text 0))))
    (case first
      (#\- (values :line (subseq text 1)))
      (#\% (values :buffer (subseq text 1)))
      (#\\ (if (and (> (length text) 1) (find (char text 1) "-%"))
               (values nil (subseq text 1))
               (values nil text)))
      (t (values nil text)))))

(defun read-pattern (words &key (initial "") count prefix)
  "Ask for a pattern for what WORDS says is done with it (\"keep lines\"), the
prompt naming its kind first as a search's does (Regex keep lines: ).
\\<pattern>\\[search-toggle-regex] switches between a regular expression and
literal text. \\<minibuffer>\\[minibuffer-previous-history] and
\\[minibuffer-next-history] bring back the patterns typed before
\(*PATTERN-HISTORY*), each as this question reads it, of the kind it then
asks for (PATTERNS-AS-ASKED). With PREFIX the question reads what is typed as
a search line's pattern (TYPED-PATTERN): a prefix before it
\(PATTERN-PREFIX), kept with the pattern, and in literal text \\/ and \\\\ for a
slash and a backslash. A regular expression that cannot be used says why in the
prompt, \\<pattern-answer>\\[pattern-finish] waiting for it to be mended.
INITIAL is offered to begin with. COUNT, a function of what is typed and
whether it is a regular expression, keeps a count up to date as it is typed
and returns two values, as PATTERN-COUNT-UPDATE does: true while it counts,
and what to show before the prompt. Returns what was typed, kept among the
patterns typed before, and as a second value whether it is a regular
expression."
  (let* ((editor *editor*) (regex t) (refused nil)
         ;; the last text and kind looked at, and why it cannot be used: worked out once
         (checked (list nil)))
    (labels ((typed () (editor-minibuffer-text editor))
             (problem (text)
               (let ((key (cons text regex)))
                 (if (equal (car checked) key)
                     (cdr checked)
                     (cdr (setf checked (cons key (pattern-problem text regex)))))))
             (prompt (text) (refusable-pattern-prompt regex words (problem text) refused)))
      (let ((text (let ((*toggle-pattern-kind* (lambda () (setf regex (not regex) refused nil)))
                        (*pattern-finish* (lambda ()
                                          (if (problem (typed))
                                              (setf refused t)
                                              (finish-minibuffer)))))
                    (read-string (prompt initial)
                                 :initial initial :keymap *pattern-answer-keymap*
                                 :history (lambda () (patterns-as-asked :regex regex :prefix prefix))
                                 :changed (lambda (text)
                                            (declare (ignore text))
                                            (setf *last-typed* (get-internal-real-time) refused nil))
                                 :update (lambda ()
                                           (multiple-value-bind (going shown)
                                               (if count (funcall count (typed) regex) (values nil nil))
                                             (values going (prompt (typed)) shown)))))))
        ;; kept as it was meant, as the question's caller reads it
        (multiple-value-bind (reach pattern) (if prefix (typed-pattern text regex) (values nil text))
          (keep-typed-pattern (make-pattern-entry pattern regex :reach reach)))
        (values text regex)))))
