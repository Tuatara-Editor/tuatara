;;;; lisp/search/matcher.lisp --- How a pattern is found: the matcher of searches, filters and replacements.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; One matcher finds a pattern, a regular expression or literal text, for
;;;; the search prompt, its replacements, the search filters and the search
;;;; of files; the words saying why a pattern cannot be searched for; the
;;;; symbol at a place and a text quoted to be found as it stands.

(in-package #:tuatara.defaults)

(defparameter *regex-problems*
  '(("Variable length look-behind" . "invalid: a lookbehind must have a fixed length")
    ("Quantifier '~A' not allowed" . "invalid: nothing for ~a to repeat")
    ("Expected end of string" . "invalid: a ) with no ( before it")
    ("Backreference to register ~A which has not been defined" . "invalid: no group ~a to refer back to")
    ("Illegal back-reference" . "invalid: no such group to refer back to")
    ("Register 0 doesn't exist" . "invalid: there is no group 0 to refer back to")
    ("Invalid range from ~S to ~S" . "invalid: the range ~a-~a runs backwards")
    ("Invalid character in named register group" . "invalid: a group's name holds letters and digits only")
    ("may not follow '(?<'" . "invalid: (?< goes on with =, ! or a group's name")
    ("may not follow '(?'" . "invalid: (?~a is no kind of group")
    ("Sequence '~A' not recognized" . "invalid: ~a is no kind of group")
    ("No character for hex-code" . "invalid: no character has that code")
    ("Branch test must be" . "invalid: a condition is a lookaround or a group's number")
    ("choices in branch" . "invalid: a condition takes one or two choices")
    ("Empty character class" . "invalid: an empty set")
    ("Opening paren has no matching closing paren" . "incomplete")
    ("Missing right bracket" . "incomplete")
    ("Unexpected end of string" . "incomplete")
    ("End of string following" . "incomplete")
    ("String ends with backslash" . "incomplete")
    ("Comment group not closed" . "incomplete")
    ("Unexpected EOF after" . "incomplete")
    ("Expected left brace after" . "incomplete")
    ("Character missing after" . "incomplete")
    ("in named group has no closing" . "incomplete"))
  "Words for the prompt on why a pattern does not compile: each (TEXT . WORDS),
TEXT a part of how cl-ppcre words the problem, WORDS a format string given
the things it names.")

(defun regex-problem (condition)
  "Words for the prompt on why a pattern does not compile, from CONDITION:
\"incomplete\" when it lacks a closing parenthesis or bracket or ends early;
for a pattern refused (TUATARA.SYNTAX:PATTERN-REFUSED), \"not supported\" and
what; else \"invalid\" and the reason in plain words (*REGEX-PROBLEMS*). A
problem not known is said by where it is, never by what the program holds."
  (cond ((typep condition 'tuatara.syntax:pattern-refused) (tuatara.syntax:pattern-refused-words condition))
        ((typep condition 'cl-ppcre:ppcre-syntax-error)
         (let* ((control (simple-condition-format-control condition))
                (known (and (stringp control)
                            (find-if (lambda (text) (search text control)) *regex-problems* :key #'car))))
           (if known
               (apply #'format nil (cdr known)
                      (mapcar (lambda (thing) (if (or (stringp thing) (characterp thing) (realp thing)) thing "?"))
                              (simple-condition-format-arguments condition)))
               (let ((position (cl-ppcre:ppcre-syntax-error-pos condition)))
                 (format nil "invalid~@[ at character ~d~]" (and position (1+ position)))))))
        (t "invalid pattern")))

(define-record (matcher (:constructor %make-matcher (kind pattern scanner fold)) (:copier nil))
  "How a pattern is found in a text: KIND :LITERAL, its text PATTERN found as
octets, case ignored in ASCII when FOLD is true; or KIND :REGEX, SCANNER a
compiled regular expression (TUATARA.SYNTAX:COMPILE-REGEX), FOLD saying
whether it ignores case."
  (kind nil :documentation "How MATCHER finds its pattern: :LITERAL as octets, or :REGEX compiled.")
  (pattern nil :documentation "The pattern MATCHER finds, as it was given.")
  (scanner nil :documentation "MATCHER's compiled regular expression, for one of KIND :REGEX.")
  (fold nil :documentation "True when MATCHER ignores case."))

(defun quoted-literal-text (pattern)
  "The plain text PATTERN, a regular expression, finds when it is no more than
that text with its special characters escaped (SEARCH-QUOTE), as foo\\.bar
finds foo.bar; NIL when anything in it is special, or a backslash comes
before a letter or digit (\\d, \\x41), or it holds a raw byte."
  (with-output-to-string (out)
    (let ((i 0) (n (length pattern)))
      (loop while (< i n)
            do (let ((c (char pattern i)))
                 (cond ((char= c #\\)
                        (let ((next (and (< (1+ i) n) (char pattern (1+ i)))))
                          (unless (and next (< (char-code next) 128) (not (alphanumericp next))
                                       (graphic-char-p next) (char/= next #\Space))
                            (return-from quoted-literal-text nil))
                          (write-char next out)
                          (incf i 2)))
                       ((or (tuatara.syntax:regex-special-char-p c) (tuatara.text:raw-byte-code-p (char-code c)))
                        (return-from quoted-literal-text nil))
                       (t (write-char c out) (incf i))))))))

(defun make-pattern-matcher (pattern &key regex (fold (if regex
                                                           (tuatara.syntax:regex-case-fold-p pattern)
                                                           (tuatara.syntax:case-fold-p pattern)))
                                       compiled)
  "How to find PATTERN, a regular expression when REGEX is true, else literal
text: a MATCHER, or NIL and the reason the pattern does not compile. FOLD
ignores case, by default when the pattern has no capital letter and names no
case ([[:upper:]], \\p{Lu}). A regular expression with no special character,
or none but those escaped (QUOTED-LITERAL-TEXT), is found as the literal text
it stands for, which is several times faster and finds the same matches. Not
so when COMPILED asks for it compiled whatever it is (a rectangle's rows are
matched as text). Literal text is compiled when case is ignored and it has
letters beyond ASCII, whose other case only the regular expression knows,
when it holds a raw byte, which then matches only a byte standing on its own,
never one inside a character, and when it holds a newline, which matches a
line end of either kind (TUATARA.SYNTAX:BY-PATTERN-P). ^ and $ match at every
kind of line end (TUATARA.SYNTAX:COMPILE-REGEX)."
  (let* ((plain (and regex (not compiled) (plusp (length pattern))
                     (if (tuatara.syntax:literal-pattern-p pattern) pattern (quoted-literal-text pattern))))
         (by-pattern (tuatara.syntax:by-pattern-p (or plain pattern) fold)))
    (cond ((and (not regex) by-pattern)
           (%make-matcher :regex pattern (tuatara.syntax:compile-pattern pattern :regex nil :case-fold fold) fold))
          ((not regex) (%make-matcher :literal pattern nil fold))
          ((and plain (plusp (length plain)) (not by-pattern)) (%make-matcher :literal plain nil fold))
          (t (handling-errors-reported ("compiling a search pattern")
                 (multiple-value-bind (scanner why) (tuatara.syntax:compile-pattern-or-why pattern :case-fold fold)
                   (if scanner (%make-matcher :regex pattern scanner fold) (values nil (regex-problem why))))
               (error (e) (values nil (regex-problem e))))))))

(defun matcher-within-line-p (matcher)
  "True when every match of MATCHER lies within one line, and looks at nothing
after it: literal text found as octets, which holds no line end, or a regular
expression that surely crosses none (TUATARA.SYNTAX:REGEX-WITHIN-LINE-P)."
  (or (eq (matcher-kind matcher) :literal)
      (tuatara.syntax:regex-within-line-p (matcher-scanner matcher))))

(defun matcher-line-alone-p (matcher)
  "True when no match of MATCHER depends on anything outside the line it lies
on: literal text found as octets, or a regular expression kept within a line
that looks neither back nor for the text's ends
\(TUATARA.SYNTAX:REGEX-LINE-ALONE-P). Files put one after another are then
searched as one text and each is found in as it would be alone."
  (or (eq (matcher-kind matcher) :literal)
      (tuatara.syntax:regex-line-alone-p (matcher-scanner matcher))))

(defun longest-match-words (short)
  "Words saying what a search may have missed, SHORT what its scan noted
\(TUATARA.SYNTAX:*SCAN-CUT-SHORT*): that a match may be longer than the 1.0 MiB
looked through, or that part of the text was given up; NIL when SHORT is."
  (case short
    ((nil) nil)
    (:given-up "part of the text not searched: the pattern looks too far ahead")
    (t (format nil "a match may be longer than the ~a looked through"
               (tuatara.text:octets-words tuatara.syntax:*regex-longest-match* :binary t)))))

(defun cut-short-words (cell)
  "What the words saying how many matches were found, or replaced, end with when
the scan that noted so in CELL (TUATARA.SYNTAX:*SCAN-CUT-SHORT*) may have missed
a longer one (LONGEST-MATCH-WORDS); else the empty string."
  (format nil "~@[; ~a~]" (longest-match-words (car cell))))

(defun say-long-look ()
  "Say that a pattern may take long, as it reads the rest of the text at each
place it may start (TUATARA.SYNTAX:*LONG-LOOK-HOOK*), and what stops it."
  (message "~a: \\`C-g' or \\[stop-job] stops it" (string-capitalize (long-look-words) :end 1)))

(defun long-look-words ()
  "Why a search with a lookahead over many lines takes long."
  "the pattern reads the rest of the text at each place, which may take long")

(setf tuatara.syntax:*long-look-hook* 'say-long-look)

(defun looked-for-waiting (look doing)
  "What LOOK gives, a function of a HALT that answers true once it is to give
way, looking through a text for a command that needs the answer before it goes
on. It runs on this thread while it is quick
\(TUATARA.RUNTIME:*SLOW-CALL-SECONDS*), else begins anew on a thread of its
own, however long it takes, the editor reading keys and showing DOING, a few
words, meanwhile: \\`C-g' ends it at once, inside a slow pattern too, and the
values are NIL and :STOPPED, which also stops recorded keys. LOOK changes
nothing that beginning anew would do twice. An error it signals is signalled
here."
  (multiple-value-bind (answer slow)
      (tuatara.runtime:stoppable-work ((list nil) :slow tuatara.runtime:*slow-call-seconds*)
        (let* ((until (tuatara.runtime:deadline-in tuatara.runtime:*slow-call-seconds*))
               (over nil)
               (answer (multiple-value-list
                        (funcall look (lambda ()
                                        (or over (setf over (tuatara.runtime:deadline-passed-p until))))))))
          (if over (values nil :slow) (values answer nil))))
    (if (not slow)
        (values-list answer)
        (looked-for-away look doing))))

(defun looked-for-away (look doing)
  "LOOKED-FOR-WAITING's part on a thread of its own."
  (let* ((cancel (list nil))
         ;; what a scan reading on for long says is said here instead
         (short (let ((cell (or tuatara.syntax:*scan-cut-short* (list nil))))
                  (unless (cdr cell) (setf (cdr cell) :quiet))
                  cell))
         (thread (tuatara.runtime:make-guarded-thread
                  (lambda ()
                    (let ((tuatara.syntax:*scan-cut-short* short))
                      (handler-case
                          (cons :done (multiple-value-list
                                       (tuatara.runtime:stoppable-work (cancel)
                                         (funcall look (lambda () (car cancel))))))
                        (error (why) (cons :failed why)))))
                  :name "tuatara looking through a text")))
    (if (and (wait-interruptibly thread :message (lambda ()
                                                   ;; said once it reads on for long
                                                   (format nil "~a~:[~;; ~a~]"
                                                           doing (eq t (cdr short)) (long-look-words)))
                                        :stop (lambda (thread)
                                                (declare (ignore thread))
                                                (tuatara.runtime:stop-work cancel)))
             (not (car cancel)))
        (destructuring-bind (&optional how . answer) (tuatara.runtime:thread-result thread 0)
          (case how
            (:done (values-list answer))
            (:failed (error answer))
            (t (refuse "~a: it went wrong" doing))))
        (progn (tuatara.runtime:stop-work cancel)
               (note-command-failed)
               (values nil :stopped)))))

(defun matcher-looks-far-p (matcher)
  "True when a lookahead of MATCHER may look over any number of lines
\(TUATARA.SYNTAX:REGEX-LOOKS-FAR-P)."
  (and (eq (matcher-kind matcher) :regex) (tuatara.syntax:regex-looks-far-p (matcher-scanner matcher))))

(defmacro looking-for-a-frame (() &body body)
  "Run BODY, work done for what is shown at each key or frame, with a pattern's
lookaheads reading for a fortieth of a second at most before it is taken for
slow (TUATARA.SYNTAX:*LOOK-AT-ONCE*), not a fifth."
  `(let ((tuatara.syntax:*look-at-once* (floor tuatara.syntax:*look-at-once* 8)))
     ,@body))

(defun map-matcher-matches (function rope matcher from to &key (bound to) texts halt empty (floor 0))
  "Call FUNCTION with (MATCH-START MATCH-END MATCHED GROUPS) for each match of
MATCHER in ROPE starting in [FROM, TO) and ending by BOUND, in order, as one
scan from FROM finds them; MATCHED and GROUPS only with TEXTS, empty matches
only with EMPTY (literal text has none). A regular expression takes FLOOR
for where the text starts (TUATARA.SYNTAX:MAP-REGEX-MATCHES). True, stopped,
when FUNCTION returns true; NIL when HALT answers true, or all are done."
  (if (eq (matcher-kind matcher) :literal)
      (tuatara.syntax:map-literal-matches function rope (matcher-pattern matcher) from to
                                          :bound bound :case-fold (matcher-fold matcher) :texts texts :halt halt)
      (tuatara.syntax:map-regex-matches function rope (matcher-scanner matcher) from to
                                        :bound bound :texts texts :halt halt :empty empty :floor floor)))

(defun rope-empty-match-at-p (rope scanner position &optional (floor 0))
  "True when SCANNER, a compiled regular expression, matches nothing just at
POSITION of ROPE, the end of a stretch searched, with the 4 KB before it for
context, from the start of a character, never before FLOOR, where the text
begins. The context is decoded as a scan decodes it, an octet that is no
part of UTF-8 as its raw byte's character, so that the pattern sees the same
text at POSITION as everywhere else."
  (let* ((start (tuatara.text:rope-char-start rope (max floor (- position 4096))))
         (text (tuatara.text:octets-string (tuatara.text:rope-octets rope :start start :end position))))
    (multiple-value-bind (start end)
        (tuatara.runtime:stoppable (cl-ppcre:scan scanner text :start (length text) :real-start-pos 0))
      (and start (= start end (length text))))))

(defun stretch-matches (function rope matcher start end ends texts halt &optional (bound end) (floor 0))
  "Call FUNCTION with (MATCH-START MATCH-END MATCHED GROUPS) for each match of
MATCHER in ROPE from START below END, the pattern seeing no text past BOUND
\(END unless given) nor before FLOOR (where the text begins, 0 unless given),
empty ones too, one just after a match as well; with ENDS, the empty match
just at END as well, which a scan does not reach (EMPTY-MATCH-AT-END-P).
MATCHED and GROUPS only with TEXTS. True, stopped, when FUNCTION returns true;
NIL when HALT, when given, answers true, or the stretch is done."
  (if (eq (matcher-kind matcher) :literal)
      ;; plain text, found as octets: never an empty match
      (map-matcher-matches function rope matcher start end :bound bound :texts texts :halt halt)
      (or (map-matcher-matches function rope matcher start end :empty t :bound bound :texts texts :halt halt
                                                               :floor floor)
          (and ends (not (and halt (funcall halt))) (<= start end)
               (empty-match-at-end-p rope matcher end floor)
               (funcall function end end (and texts "") nil)))))

(defun matcher-chain-start (rope matcher position floor bound most)
  "Where a scan should begin so that the matches of MATCHER it finds from
POSITION of ROPE on, ending by BOUND, are those one scan from FLOOR finds: at
most some MOST octets before POSITION are read to tell. A second value is NIL
when they do not (TUATARA.SYNTAX:MATCH-CHAIN-START)."
  (if (eq (matcher-kind matcher) :literal)
      (tuatara.syntax:match-chain-start
       (lambda (function from to)
         (map-matcher-matches (lambda (s e m g) (declare (ignore m g)) (funcall function s e))
                              rope matcher from to :bound bound))
       rope position floor (* 4 (length (matcher-pattern matcher))) most)
      (tuatara.syntax:regex-resync-start rope (matcher-scanner matcher) position floor :bound bound :empty t
                                                                                       :most most)))

(defun empty-match-at-end-p (rope matcher end &optional (floor 0))
  "True when MATCHER, a regular expression, matches nothing just at END of
ROPE, the end of a stretch searched, where a scan of the stretch does not
reach; never just after a newline: there begins the line after the stretch,
or after a text's last newline the empty line that is no line. The pattern
sees nothing before FLOOR, where the text begins."
  (and (eq (matcher-kind matcher) :regex)
       (not (and (plusp end) (= end (tuatara.text:rope-line-start rope end))))
       (rope-empty-match-at-p rope (matcher-scanner matcher) end floor)))

(defun map-match-units (function unit-of start end marked limit)
  "Call FUNCTION with (UNIT-START TEXT-END AFTER) for each line or record a
match from START to END lies on, in order. That is from the one holding its
first octet through the one holding its last, a line's end belonging to the
line it ends. An empty match lies on the one holding it when it is no further
on than that one's text end. Those before MARKED, given already, are left out,
and so are those starting at LIMIT or after. UNIT-OF, a function of a position
and MARKED, gives the three values for the one holding the position. Returns
where the one after the last looked at starts, MARKED for the next match."
  (declare (type fixnum start end marked limit))
  (let ((last (if (> end start) (1- end) start))
        (at (max start marked)))
    (declare (type fixnum last at))
    (loop while (and (<= at last) (or (< at limit) (= start end)))
          do (multiple-value-bind (unit-start text-end after) (funcall unit-of at marked)
               (declare (type fixnum unit-start text-end after))
               (when (>= unit-start limit) (return))
               (when (or (> end start) (<= at text-end))
                 (funcall function unit-start text-end after))
               (setf marked after)
               (when (<= after at) (return))
               (setf at after)))
    marked))

(defun matcher-search (rope matcher from limit &key (forward t) bound stop)
  "The first match of MATCHER in ROPE from FROM towards LIMIT (later when
FORWARD, else earlier), its start and end as two values (and for a regular
expression the matched text and groups), or NIL; no match runs past BOUND,
by default LIMIT going forward and FROM going back, and a regular expression
sees no text past it. Going forward a match starts at or after FROM, going
back before it. Empty matches are found too, as every count and replacement
finds them (STRETCH-MATCHES): going forward, the one just at LIMIT as well,
and going back from past BOUND, the one just at BOUND. STOP, when given, is
asked now and then whether to give way, and :STOPPED is the end then."
  (let ((fold (matcher-fold matcher))
        (bound (or bound (if forward limit from))))
    (if (eq (matcher-kind matcher) :literal)
        (if forward
            (tuatara.syntax:search-forward rope
                                           (matcher-pattern matcher)
                                           :start from
                                           :end limit
                                           :case-fold fold
                                           :stop stop)
            (tuatara.syntax:search-backward rope
                                            (matcher-pattern matcher)
                                            ;; ending by BOUND, as going forward a match ends by LIMIT
                                            :start (max limit
                                                        (min from (1+ (- bound (tuatara.text:string-octet-length
                                                                                (matcher-pattern matcher))))))
                                            :end limit
                                            :case-fold fold
                                            :stop stop))
        (if forward
            (multiple-value-call
                (lambda (&optional start end &rest more)
                  (cond (start (apply #'values start end more))
                        ((and (null end) (<= from limit) (= limit bound) (empty-match-at-end-p rope matcher limit))
                         (values limit limit "" nil))
                        (t (values start end))))
              (tuatara.syntax:regex-search-forward rope (matcher-scanner matcher) :start from :end limit :bound bound
                                                                                  :stop stop :empty t))
            ;; from past BOUND, the empty match just at BOUND comes first, as it does going forward
            (if (and (> from bound) (>= bound limit) (empty-match-at-end-p rope matcher bound))
                (values bound bound "" nil)
                (tuatara.syntax:regex-search-backward rope (matcher-scanner matcher) :start (min from bound)
                                                                                     :end limit :bound bound
                                                                                     :stop stop :empty t))))))

(defun symbol-char-p (char &optional (buffer (current-buffer)))
  "True for the characters of a symbol in BUFFER: letters, digits, the marks
joined to them, _ and -, and in Lisp every character a Lisp name may hold
\(LISP-NAME-PART-P: *foo*, 1+, pkg:name)."
  (and char
       (or (word-goes-on-p char t)
           (find char "_-")
           (and (typep (buffer-major-mode buffer) 'lisp-mode) (lisp-name-part-p char)))))

(defun symbol-chars-pattern (&optional (buffer (current-buffer)))
  "A set, written as a pattern, of the characters SYMBOL-CHAR-P takes for a
symbol's in BUFFER: in Lisp every character but those LISP-NAME-PART-P
refuses, each written by its code."
  (if (typep (buffer-major-mode buffer) 'lisp-mode)
      (load-time-value
       (format nil "[^~{\\x~2,'0x~}]"
               (loop for code below 256 unless (lisp-name-part-p (code-char code)) collect code))
       t)
      "[\\p{L}\\p{Nd}_-]"))

(defun search-quote (text regex &key whole (parsed t))
  "TEXT written so that the prompt asking finds it as it is: in a regular
expression (REGEX true) its special characters escaped, and with WHOLE true
kept from matching inside a longer symbol of the current buffer, no symbol
character (SYMBOL-CHAR-P) just before or after it. PARSED true, the default,
when the prompt reads a pattern and a replacement: then / is escaped, and in
literal text \\ too; else literal text is itself. The one way literal text
is quoted for a regular expression."
  (let ((quoted (if (and (not regex) (not parsed))
                    text
                    (with-output-to-string (out)
                      (loop for c across text
                            do (when (cond ((not regex) (find c "\\/"))
                                           (t (or (tuatara.syntax:regex-special-char-p c) (and parsed (char= c #\/)))))
                                 (write-char #\\ out))
                               (write-char c out))))))
    (if (and regex whole (plusp (length text)))
        (let ((chars (symbol-chars-pattern)))
          (format nil "(?<!~a)~a(?!~a)" chars quoted chars))
        quoted)))
