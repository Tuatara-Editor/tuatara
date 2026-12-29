;;;; src/syntax/regex-syntax.lisp --- The pattern language: what a search pattern may hold and how it is read.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A pattern is rewritten into what cl-ppcre reads (ENGINE-PATTERN): the POSIX
;;;; classes, \Q...\E, character properties, named groups and possessive
;;;; quantifiers PCRE has and cl-ppcre lacks, and a refusal of what it cannot
;;;; match as PCRE does. Nothing here looks at text.

(in-package #:tuatara.syntax)

;;; What a filter reads of the matcher running
;;;
;;; cl-ppcre keeps the text, its end and the registers of the match under way
;;; in variables it does not export; the filters read them here alone, and
;;; the build stops when a release of cl-ppcre no longer has one. So it does
;;; without the functions that take a pattern apart, which ENGINE-TREE calls.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (name '("*STRING*" "*END-POS*" "*REG-STARTS*" "*REG-ENDS*" "*EXTENDED-MODE-P*"
                  "*SYNTAX-ERROR-STRING*"))
    (let ((symbol (find-symbol name :cl-ppcre)))
      (unless (and symbol (boundp symbol))
        (error "cl-ppcre has no variable ~a any more: the search's filters read it (regex-syntax.lisp)" name))))
  (dolist (name '("MAKE-LEXER" "GET-TOKEN" "GET-QUANTIFIER" "NEXT-CHAR" "TRY-NUMBER" "PARSE-REGISTER-NAME-AUX"
                  "LEXER-POS" "LEXER-LAST-POS"))
    (let ((symbol (find-symbol name :cl-ppcre)))
      (unless (and symbol (fboundp symbol))
        (error "cl-ppcre has no function ~a any more: the depth of a pattern is counted with it (regex-syntax.lisp)"
               name)))))

(declaim (inline scan-text scan-end scan-register))
(defun scan-text ()
  "The text the matcher running now matches in, for a filter it calls."
  cl-ppcre::*string*)

(defun scan-end ()
  "Where the text the matcher running now matches in ends, for a filter it calls."
  (the fixnum cl-ppcre::*end-pos*))

(defun scan-register (register)
  "Where the group REGISTER (from 1) of the match under way begins and ends,
as two values, for a filter the matcher calls; NIL when it took no part."
  (values (svref cl-ppcre::*reg-starts* (1- register)) (svref cl-ppcre::*reg-ends* (1- register))))

;;; The pattern language
;;;
;;; Patterns are read as PCRE reads them, by cl-ppcre, with what it lacks put
;;; in first (ENGINE-PATTERN): POSIX classes inside a set ([[:alpha:]], ASCII
;;; as PCRE has them), \Q...\E, \h, \v and \R, character properties (\p{L},
;;; \p{Greek}), named groups ((?<year>...), \k<year>) and possessive
;;; quantifiers (a++ as (?>a+)). An escape PCRE gives a meaning cl-ppcre does
;;; not know (\K, \G) is refused, never read as a plain letter.

(define-condition pattern-refused (error)
  ((words :initarg :words :reader pattern-refused-words))
  (:report (lambda (condition stream) (write-string (pattern-refused-words condition) stream)))
  (:documentation "Signalled for a pattern holding what the regular expressions here do
not support, or a name they do not know; WORDS say what, as the prompt shows
it (\"not supported: \\K\")."))

(setf (documentation 'pattern-refused-words 'function) "What a refused pattern holds that is not supported, in words.")

(defun refuse-pattern (control &rest arguments)
  "Signal PATTERN-REFUSED, its words CONTROL formatted with ARGUMENTS."
  (error 'pattern-refused :words (apply #'format nil control arguments)))

(defparameter *posix-classes*
  `(("alpha" . "A-Za-z") ("digit" . "0-9") ("alnum" . "0-9A-Za-z") ("upper" . "A-Z") ("lower" . "a-z")
    ("space" . ,(coerce (list #\Tab #\Newline (code-char 11) #\Page #\Return #\Space) 'string))
    ("blank" . ,(coerce (list #\Space #\Tab) 'string)) ("punct" . "!-/:-@\\[-`{-~") ("xdigit" . "0-9A-Fa-f")
    ("word" . "\\w") ("cntrl" . ,(format nil "~c-~c~c" (code-char 0) (code-char 31) (code-char 127)))
    ("print" . " -~") ("graph" . "!-~") ("ascii" . ,(format nil "~c-~c" (code-char 0) (code-char 127))))
  "The POSIX classes a set may hold, [:alpha:] in [[:alpha:]x], each (NAME .
MEMBERS), MEMBERS as written inside a set: ASCII, as PCRE has them, but
for word, which holds what \\w does, letters and digits of every language.")

(defparameter *posix-negations* '(("word" . "\\W"))
  "The POSIX classes whose negation, [:^word:], is an escape of its own, each
(NAME . MEMBERS); the others, of ASCII alone, are turned round by
POSIX-COMPLEMENT.")

(sb-ext:defglobal **posix-complements** (make-hash-table :test 'equal :synchronized t)
  "The members of each negated POSIX class worked out so far (POSIX-COMPLEMENT), by name.")

(defun posix-complement (name)
  "The members, as written inside a set, of every character not in the POSIX
class NAME, for [:^NAME:]: the ASCII characters outside it and every
character past ASCII, as ranges; NIL for a name that is no class."
  (let ((members (cdr (assoc name *posix-classes* :test #'string=))))
    (when members
      (or (gethash name **posix-complements**)
          (setf (gethash name **posix-complements**)
                (let ((scanner (cl-ppcre:create-scanner (format nil "[~a]" members)))
                      (from nil))
                  (with-output-to-string (out)
                    (flet ((range (a b)
                             ;; each end as itself, the characters special in a set escaped
                             (dolist (code (if (= a b) (list a) (list a :to b)))
                               (if (eq code :to)
                                   (write-char #\- out)
                                   (let ((c (code-char code)))
                                     (when (find c "]\\^-[") (write-char #\\ out))
                                     (write-char c out))))))
                      (loop for code from 0 below 128
                            for in = (cl-ppcre:scan scanner (string (code-char code)))
                            do (cond ((and (not in) (null from)) (setf from code))
                                     ((and in from) (range from (1- code)) (setf from nil))))
                      (range (or from 128) (1- char-code-limit))))))))))

(defun posix-class-at (string i)
  "When a POSIX class, [:name:] or [:^name:], or a named pattern ([:ipv4:])
opens at index I of STRING, two values: the index after it and its name, ^
included; else NIL. A name is small letters, then digits too."
  (let ((n (length string)))
    (when (and (< (1+ i) n) (char= (char string i) #\[) (char= (char string (1+ i)) #\:))
      (let* ((from (if (and (< (+ i 2) n) (char= (char string (+ i 2)) #\^)) (+ i 3) (+ i 2)))
             (to (or (position-if-not (lambda (c) (or (char<= #\a c #\z) (char<= #\0 c #\9))) string :start from) n)))
        (when (and (> to from)
                   (char<= #\a (char string from) #\z)
                   (< (1+ to) n)
                   (char= (char string to) #\:)
                   (char= (char string (1+ to)) #\]))
          (values (+ to 2) (subseq string (+ i 2) to)))))))

(defun quoted-end (string i)
  "The index after the quoted text, \\Q...\\E, opening at index I of STRING (a
regular expression): the length of STRING when no \\E ends it."
  (let ((close (search "\\E" string :start2 (+ i 2))))
    (if close (+ close 2) (length string))))

(defun bracket-end (string i)
  "The index after the set opening at index I of STRING (a regular
expression), or the length of STRING when it is not closed. A ] right after
[ or [^ is a member, as are escaped characters, quoted text (\\Q...\\E) and
POSIX classes such as [:alpha:]. Two more values: true when the set is closed
by its ], and the index of its first member, after the [ and any ^ and
leading ]."
  (let* ((n (length string))
         (j (1+ i))
         (members (progn (when (and (< j n) (char= (char string j) #\^)) (incf j))
                         (when (and (< j n) (char= (char string j) #\])) (incf j))
                         j)))
    (loop while (and (< j n) (char/= (char string j) #\]))
          do (cond ((and (char= (char string j) #\\) (< (1+ j) n) (char= (char string (1+ j)) #\Q))
                    (setf j (quoted-end string j)))
                   ((char= (char string j) #\\) (incf j 2))
                   ((posix-class-at string j) (setf j (posix-class-at string j)))
                   (t (incf j))))
    (values (min n (1+ j)) (< j n) members)))

(defparameter *horizontal-space*
  (coerce (append (list #\Tab #\Space) (mapcar #'code-char '(#xA0 #x1680 #x180E #x202F #x205F #x3000))
                  (list (code-char #x2000) #\- (code-char #x200A)))
          'string)
  "What \\h matches, as written inside a set: a tab, a space and the other
horizontal spaces of Unicode.")

(defparameter *vertical-space*
  (coerce (append (list #\Newline (code-char 11) #\Page #\Return) (mapcar #'code-char '(#x85 #x2028 #x2029))) 'string)
  "What \\v matches, as written inside a set: a line feed, a vertical tab, a
form feed, a carriage return and the line and paragraph separators.")

(defun hex-escape (regex i out)
  "Write to OUT the \\x escape at index I of REGEX as ENGINE-PATTERN gives it,
and return the index after it. Signals PATTERN-REFUSED for \\x{...} that names
no character: not closed, holding no hexadecimal digits or others, past
U+10FFFF, or a surrogate."
  (let* ((n (length regex))
         (brace (and (< (+ i 2) n) (char= (char regex (+ i 2)) #\{)))
         (close (and brace (position #\} regex :start (+ i 3))))
         (code (if brace
                   (and close (> close (+ i 3))
                        (every (lambda (h) (digit-char-p h 16)) (subseq regex (+ i 3) close))
                        (parse-integer regex :start (+ i 3) :end close :radix 16))
                   (and (<= (+ i 4) n)
                        (every (lambda (h) (digit-char-p h 16)) (subseq regex (+ i 2) (+ i 4)))
                        (parse-integer regex :start (+ i 2) :end (+ i 4) :radix 16)))))
    (cond ((and brace code (< code char-code-limit) (not (<= #xD800 code #xDFFF)))
           ;; a character by its code, escaped where the pattern would read it otherwise
           (let ((char (code-char code)))
             (unless (or (alphanumericp char) (>= code 128)) (write-char #\\ out))
             (write-char char out)
             (1+ close)))
          (brace (refuse-pattern "invalid: \\x{~a~:[~;}~] names no character"
                                 (subseq regex (+ i 3) (or close n)) close))
          ((and code (>= code #x80))
           (write-char (tuatara.text:raw-byte-char code) out)
           (+ i 4))
          ;; \x and the hexadecimal digits cl-ppcre reads with it, none to two, as one, so that a
          ;; quantifier after it repeats all of it
          (t (let* ((last (min n (+ i 4)))
                    (end (or (position-if-not (lambda (h) (digit-char-p h 16)) regex :start (+ i 2) :end last) last)))
               (write-string regex out :start i :end end)
               end)))))

(defun escape-for-engine (regex i out in-set)
  "Write to OUT the escape at index I of REGEX, inside a set when IN-SET, as
ENGINE-PATTERN gives it, and return the index after it."
  (let ((n (length regex)) (d (char regex (1+ i))))
    (case d
      (#\x (hex-escape regex i out))
      (#\Q
       ;; the text as it is, up to \E or the end
       (let ((to (or (search "\\E" regex :start2 (+ i 2)) n)))
         (loop for k from (+ i 2) below to
               for c = (char regex k)
               do (unless (alphanumericp c) (write-char #\\ out))
                  (write-char c out))
         (min n (+ to 2))))
      (#\E (+ i 2))
      ((#\h #\v #\H #\V)
       (let ((members (if (char-equal d #\h) *horizontal-space* *vertical-space*)))
         (cond ((lower-case-p d) (format out (if in-set "~a" "[~a]") members))
               (in-set (refuse-pattern "not supported: \\~c in a set" d))
               (t (format out "[^~a]" members))))
       (+ i 2))
      (#\R
       (when in-set (refuse-pattern "not supported: \\R in a set"))
       ;; atomic, as PCRE's: a carriage return and line feed taken together are never parted again
       (format out "(?>\\r\\n|[~a])" *vertical-space*)
       (+ i 2))
      ((#\p #\P)
       (let ((close (and (< (+ i 2) n) (char= (char regex (+ i 2)) #\{) (position #\} regex :start (+ i 3)))))
         (cond ((and (< (+ i 2) n) (char/= (char regex (+ i 2)) #\{))
                (format out "\\~c{~c}" d (char regex (+ i 2)))
                (+ i 3))
               ;; written whole, so that a quantifier after it repeats all of it
               (close (write-string regex out :start i :end (1+ close)) (1+ close))
               (t (write-char #\\ out) (write-char d out) (+ i 2)))))
      (#\k
       (unless (and (not in-set) (< (+ i 2) n) (char= (char regex (+ i 2)) #\<))
         (refuse-pattern "not supported: \\k without <name>"))
       (let ((close (position #\> regex :start (+ i 3))))
         (if close
             (progn (write-string regex out :start i :end (1+ close)) (1+ close))
             (progn (write-string "\\k" out) (+ i 2)))))
      (#\c
       ;; a control character: \c and the character after it, whatever it is
       (write-string regex out :start i :end (min n (+ i 3)))
       (min n (+ i 3)))
      (t
       (when (and (alpha-char-p d) (< (char-code d) 128)
                  (not (find d (if in-set "abdDefnrsStwW" "abBdDefnrsStwWAzZ"))))
         (refuse-pattern "not supported~:[~; in a set~]: \\~c" in-set d))
       ;; a back reference or an octal code with every digit after it: cl-ppcre reads them as one, or
       ;; as a character and digits standing for themselves, which a quantifier after them repeats the same
       (let ((end (if (char<= #\0 d #\9)
                      (or (position-if-not #'digit-char-p regex :start (+ i 2)) n)
                      (+ i 2))))
         (write-string regex out :start i :end end)
         end)))))

(defun quantifier-end (regex i)
  "The index after the quantifier opening at index I of REGEX (*, +, ?,
{n}, {n,} or {n,m}), or NIL when none opens there."
  (let ((n (length regex)))
    (case (char regex i)
      ((#\* #\+ #\?) (1+ i))
      (#\{ (let* ((first-end (or (position-if-not #'digit-char-p regex :start (1+ i)) n))
                  (comma (and (> first-end (1+ i)) (< first-end n) (char= (char regex first-end) #\,)))
                  (close (if comma (or (position-if-not #'digit-char-p regex :start (1+ first-end)) n) first-end)))
             (and (> first-end (1+ i)) (< close n) (char= (char regex close) #\}) (1+ close))))
      (t nil))))

(defun quoted-last-length (regex i)
  "How many characters ENGINE-PATTERN writes for the last character quoted by
the \\Q opening at index I of REGEX: 2 when it is escaped, 1 when not, NIL
when \\Q...\\E quotes nothing."
  (let ((to (or (search "\\E" regex :start2 (+ i 2)) (length regex))))
    (when (> to (+ i 2))
      (if (alphanumericp (char regex (1- to))) 1 2))))

(defun set-class-members (name closed)
  "The members, as written inside a set, of the POSIX class NAME standing in
a set, [:alpha:] or turned round, [:^alpha:]. A named pattern there is
refused, but in a set not CLOSED yet, still being typed, which is left for
cl-ppcre to say so. Signals PATTERN-REFUSED for a name no class has."
  (if (char= (char name 0) #\^)
      (let ((name (subseq name 1)))
        (or (cdr (assoc name *posix-negations* :test #'string=))
            (posix-complement name)
            (and (named-pattern-p name)
                 (refuse-pattern "invalid: a named pattern is not turned round: [[:^~a:]]" name))
            (refuse-pattern "invalid: no POSIX class [:~a:]" name)))
      (or (cdr (assoc name *posix-classes* :test #'string=))
          (and (named-pattern-p name)
               (if closed
                   (refuse-pattern "invalid: [:~a:] stands alone in its brackets: [[:~a:]]" name name)
                   "x"))
          (refuse-pattern "invalid: no POSIX class [:~a:]" name))))

(defparameter *extended-mode-blanks* '(#\Space #\Tab #\Newline #\Return #\Page)
  "The characters that stand for nothing in extended mode, (?x), outside a set.")

(defun group-flags-end (regex i)
  "For the ( at index I of REGEX, when flags alone follow it, (?i) or (?-x),
or flags and a group's text, (?i:...): the index of the ) or : after them, as a
second value true when they turn extended mode on or off, and as a third
whether it is on after them. NIL when no flags follow."
  (let* ((n (length regex))
         (end (and (< (+ i 2) n) (char= (char regex (1+ i)) #\?)
                   (position-if-not (lambda (c) (find c "-imsx")) regex :start (+ i 2)))))
    (when (and end (> end (+ i 2)) (find (char regex end) "):"))
      (let ((x (position #\x regex :start (+ i 2) :end end :from-end t)))
        (values end (and x t) (and x (not (find #\- regex :start (+ i 2) :end x))))))))

(defun named-piece-at (regex i)
  "For the [ at index I of REGEX, when it opens a date, with its bounds or not
\([[:date<2026-07-01:]], DATE-PATTERN-AT), or a named pattern alone in its
brackets ([[:ipv4:]], *NAMED-PATTERNS*): the index after it and the regular
expression it stands for, as two values. NIL when it opens a set."
  (destructuring-bind (&optional after pattern) (multiple-value-list (date-pattern-at regex i))
    (if after
        (values after pattern)
        (multiple-value-bind (after name) (posix-class-at regex (1+ i))
          (and after name (< after (length regex)) (char= (char regex after) #\]) (named-pattern-p name)
               (values (1+ after) (named-pattern name)))))))

(defun nothing-end (regex i extended)
  "The index after what stands for nothing at index I of REGEX, outside a set:
a comment, (?#...), and with EXTENDED mode on a blank or a note from # to the
end of its line. NIL when what is there stands for something."
  (let ((n (length regex)) (c (char regex i)))
    (flet ((after (end) (min n (1+ (or (position end regex :start i) n)))))
      (cond ((and (char= c #\() (< (+ i 2) n) (string= "?#" regex :start2 (1+ i) :end2 (+ i 3))) (after #\)))
            ((not extended) nil)
            ((member c *extended-mode-blanks*) (1+ i))
            ((char= c #\#) (after #\Newline))))))

(defun past-nothing (regex i extended)
  "The index of the first thing at or after index I of REGEX, outside a set,
that stands for something, comments, and with EXTENDED mode on blanks and
notes, passed over (NOTHING-END); REGEX's length when nothing does."
  (loop while (< i (length regex))
        do (let ((end (nothing-end regex i extended)))
             (if end (setf i end) (return))))
  i)

(defparameter *pattern-growth-most* 1000000
  "The most characters ENGINE-PATTERN makes a pattern longer by. Reading what it
gives takes some two hundred octets for each, before its parts can be counted
\(CHECK-PATTERN-WEIGHT).")

(defun engine-pattern (regex)
  "REGEX as cl-ppcre is given it. A named pattern alone in its brackets
\([[:ipv4:]], *NAMED-PATTERNS*) becomes the group it stands for, and a date
with its bounds ([[:date<2026-07-01:]], DATE-PATTERN-AT) likewise; extended
mode does not reach into it. POSIX
classes in a set ([[:alpha:]]) become the ASCII characters PCRE gives them.
\\Q...\\E becomes that text quoted. \\h and \\H, \\v and \\V become sets of
horizontal and vertical space. \\R becomes a line break of any kind. \\pL
becomes \\p{L}. A stray \\E becomes nothing. Each \\xNN whose NN is 80 to FF
becomes the octet NN standing on its own, not inside a character (the raw byte
the display shows as \\xNN). Each \\x{H...} becomes the character of that code.
A possessive quantifier (a++, a*+, a?+, a{2,5}+) becomes the atomic group it
stands for ((?>a+)), its + and the ? of a lazy one also when blanks or a
comment stand before them. A group with the flag x, (?x:a b), becomes one with that
flag inside, (?:(?x)a b), as cl-ppcre would take the first to turn extended
mode on after the group too. The rest is as it is.
Signals PATTERN-REFUSED for an escape PCRE gives a meaning cl-ppcre does not
know (\\K, \\G, \\X), for one that cannot go in a set (\\R there), for \\x{...}
naming no character, for a POSIX class it has no name for, for [:alpha:]
outside a set, and for a named pattern in a set with other members or turned
round; and when the result is far longer (*PATTERN-GROWTH-MOST*)."
  (let ((n (length regex)) (i 0) (set-end -1) (set-closed nil)
        (out-text (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
        ;; where the output of what a quantifier would repeat begins; whether extended mode is on; and of each
        ;; group open, (START . EXTENDED), where its output begins and whether that mode was on before it
        (repeat-from nil) (extended nil) (groups '()))
    (with-output-to-string (out out-text)
      (loop while (< i n)
            do (when (> (- (fill-pointer out-text) i) *pattern-growth-most*)
                 (refuse-pattern "too large: written out, it is more than ~:d characters longer"
                                 *pattern-growth-most*))
               (let ((c (char regex i)) (in-set (< i set-end)) (start (fill-pointer out-text)))
                 (cond
                   ((and (char= c #\\) (< (1+ i) n))
                    (let ((d (char regex (1+ i)))
                          (quoted (and (char= (char regex (1+ i)) #\Q) (quoted-last-length regex i))))
                      (setf i (escape-for-engine regex i out in-set))
                      (unless (or in-set (char= d #\E))
                        (setf repeat-from (if (char= d #\Q)
                                       (and quoted (- (fill-pointer out-text) quoted))
                                       start)))))
                   (in-set
                    (multiple-value-bind (after name) (posix-class-at regex i)
                      (if (null after)
                          (progn (write-char c out) (incf i))
                          (progn (write-string (set-class-members name set-closed) out)
                                 (setf i after)))))
                   ((and (char= c #\[) (named-piece-at regex i))
                    ;; what it stands for, as a group, its blanks its own in extended mode too
                    (multiple-value-bind (after pattern) (named-piece-at regex i)
                      (format out "(?:~:[~;(?-x)~]~a)" extended pattern)
                      (setf repeat-from start
                            i after)))
                   ((char= c #\[)
                    (let ((after (posix-class-at regex i)))
                      (when after
                        (refuse-pattern "invalid: ~a goes inside a set: [~:*~a]" (subseq regex i after))))
                    ;; the set's opening, ^ and a leading ] as they are; its members by the rules of a set
                    (multiple-value-bind (end closed members) (bracket-end regex i)
                      (setf set-end (1- end)
                            set-closed closed
                            repeat-from start)
                      (write-string regex out :start i :end members)
                      (setf i members)))
                   ((= i set-end) (write-char c out) (incf i))
                   ((and repeat-from (quantifier-end regex i))
                    (let ((end (quantifier-end regex i)))
                      (write-string regex out :start i :end end)
                      ;; the + or ? after it may stand apart from it
                      (setf end (past-nothing regex end extended))
                      (cond ((and (< end n) (char= (char regex end) #\+))
                             ;; possessive: what it repeats, as often as it can, never given back
                             (let ((repeated (subseq out-text repeat-from)))
                               (setf (fill-pointer out-text) repeat-from)
                               (format out "(?>~a)" repeated))
                             (setf i (1+ end)))
                            ((and (< end n) (char= (char regex end) #\?))
                             (write-char #\? out)
                             (setf i (1+ end)))
                            (t (setf i end)))
                      (setf repeat-from nil)))
                   ((nothing-end regex i extended)
                    ;; as it is, also between what is repeated and its quantifier
                    (let ((end (nothing-end regex i extended)))
                      (write-string regex out :start i :end end)
                      (setf i end)))
                   ((char= c #\()
                    (multiple-value-bind (end extends on) (group-flags-end regex i)
                      (cond ((and end (char= (char regex end) #\)))
                             (write-string regex out :start i :end (1+ end))
                             (setf repeat-from start
                                   i (1+ end)))
                            (t
                             (push (cons start extended) groups)
                             (setf repeat-from nil)
                             (cond (extends
                                    (format out "(?:(~a)" (subseq regex (1+ i) end))
                                    (setf i (1+ end)))
                                   (t (write-char c out)
                                      (incf i)))))
                      (when extends (setf extended on))))
                   ((char= c #\))
                    (let ((group (pop groups)))
                      (setf repeat-from (car group))
                      (when group (setf extended (cdr group))))
                    (write-char c out)
                    (incf i))
                   (t (setf repeat-from (if (char= c #\|) nil start))
                      (write-char c out)
                      (incf i))))))
    (coerce out-text 'simple-string)))

(sb-ext:defglobal **scripts** nil
  "The Unicode scripts, as keywords, by their names in small letters without
spaces, - or _, once looked for.")

(defun unicode-script (key)
  "The Unicode script KEY names, in small letters without spaces, - or _
\(PROPERTY-KEY), as a keyword (:OLD-ITALIC for olditalic); NIL when none
does. Every character's script is found once, the first time."
  (gethash key (or **scripts**
                   (setf **scripts**
                         (let ((scripts (make-hash-table :test 'eq)) (names (make-hash-table :test 'equal)))
                           (dotimes (code char-code-limit)
                             (let ((char (code-char code)))
                               (when char (setf (gethash (sb-unicode:script char) scripts) t))))
                           (loop for script being the hash-keys of scripts
                                 do (setf (gethash (property-key (symbol-name script)) names) script))
                           names)))))

(defparameter *property-names*
  '(("letter" . "l") ("mark" . "m") ("number" . "n") ("punctuation" . "p") ("symbol" . "s") ("separator" . "z")
    ("other" . "c") ("uppercaseletter" . "lu") ("lowercaseletter" . "ll") ("titlecaseletter" . "lt")
    ("decimalnumber" . "nd") ("spaceseparator" . "zs") ("casedletter" . "lc") ("l&" . "lc"))
  "Long names of character properties and the short ones they stand for.")

(defparameter *general-categories*
  '("lu" "ll" "lt" "lm" "lo" "mn" "mc" "me" "nd" "nl" "no" "pc" "pd" "ps" "pe" "pi" "pf"
    "po" "sm" "sc" "sk" "so" "zs" "zl" "zp" "cc" "cf" "cs" "co" "cn")
  "The general categories of Unicode, by their two letters.")

(defun property-key (name)
  "NAME, a character property as \\p{NAME} gives it, as CHARACTER-PROPERTY
looks it up: in small letters, without spaces, - and _ or an Is before it, a
long name of a general category as its short one (lu for Uppercase_Letter)."
  (let* ((key (string-downcase (remove-if (lambda (c) (find c " _-")) name)))
         (key (if (and (> (length key) 2) (string= "is" key :end2 2)) (subseq key 2) key)))
    (or (cdr (assoc key *property-names* :test #'string=)) key)))

(defun case-property-p (name)
  "True when the character property NAME names a case: upper-case, lower-case
or title-case letters (Lu, Ll, Lt)."
  (and (member (property-key name) '("lu" "ll" "lt") :test #'string=) t))

(defun character-property (name)
  "A function true of the characters having the property NAME, as \\p{NAME}
reads it. NAME is a general category of Unicode by its letter or two (L, Lu,
Nd, P, Zs, LC for any cased letter) or long name (Letter, Uppercase_Letter), a
script (Greek, Latin, Han), Alphabetic, White_Space, Any or ASCII. Case,
spaces, - and _ do not matter, and Is before a name is allowed. Signals
PATTERN-REFUSED for a name it does not know."
  (let ((key (property-key name)))
    (cond ((string= key "any") (constantly t))
          ((string= key "ascii") (lambda (c) (< (char-code c) 128)))
          ((string= key "alphabetic") #'sb-unicode:alphabetic-p)
          ((string= key "whitespace") #'sb-unicode:whitespace-p)
          ((string= key "lc") (lambda (c) (member (sb-unicode:general-category c) '(:lu :ll :lt))))
          ((and (= (length key) 1) (find (char key 0) "lmnpszc"))
           (let ((letter (char-upcase (char key 0))))
             (lambda (c) (char= letter (char (symbol-name (sb-unicode:general-category c)) 0)))))
          ((member key *general-categories* :test #'string=)
           (let ((category (intern (string-upcase key) :keyword)))
             (lambda (c) (eq category (sb-unicode:general-category c)))))
          (t (let ((script (unicode-script key)))
               (unless script (refuse-pattern "invalid: no character property \\p{~a}" name))
               (lambda (c) (eq script (sb-unicode:script c))))))))

(defmacro with-pattern-syntax (&body body)
  "Run BODY with cl-ppcre reading patterns as ENGINE-PATTERN leaves them:
named groups allowed, \\p{...} read by CHARACTER-PROPERTY; and with the
extended mode that (?x) turns on bound here, so that one pattern's (?x),
read by CL-PPCRE:PARSE-STRING, is not taken up by every pattern read after
it (which would then pass over their spaces and take # for a note)."
  `(let ((cl-ppcre:*allow-named-registers* t)
         (cl-ppcre:*property-resolver* #'character-property)
         (cl-ppcre::*extended-mode-p* nil))
     ,@body))

(defparameter *pattern-levels-most* 250
  "The most groups of a pattern that may be open at once, one inside another, an
empty choice (a||b) counted as one, as cl-ppcre reads what follows it as a group.
Reading a pattern and making its scanner take up to 1.7 kB of stack for each, of
the 2 MB a thread has, and where the stack runs out as memory is asked for, the
program ends.")

(defparameter *pattern-choices-most* 10000
  "The most choices (a|b) that may stand one after another in the groups open at a
place in a pattern: reading it takes 50 octets of stack for each, as
*PATTERN-LEVELS-MOST* says of groups. As many inside as many groups as may be
take 543 kB, a little over a quarter of a thread's stack.")

(defun check-pattern-depth (text)
  "Signal PATTERN-REFUSED when TEXT, a pattern as cl-ppcre reads it, has more
groups inside one another than *PATTERN-LEVELS-MOST*, or more choices than
*PATTERN-CHOICES-MOST*. It is taken apart as cl-ppcre's parser does, by the same
lexer but in a loop, so that a bracket in a set, a comment or after a backslash
counts for none; what the lexer cannot read signals cl-ppcre's syntax error.
Complexity: O(length)."
  (when (> (+ (count #\( text) (count #\| text)) *pattern-levels-most*)
    (let ((lexer (cl-ppcre::make-lexer text))
          ;; how many levels and choices are open, and whether the choice begun is empty yet
          (levels 0) (choices 0) (empty t)
          ;; those two counts as they were where each group open began, and whether (?x) was on
          (outside '())
          (cl-ppcre::*extended-mode-p* cl-ppcre::*extended-mode-p*))
      (declare (type fixnum levels choices))
      (flet ((deeper ()
               (when (> (incf levels) *pattern-levels-most*)
                 (refuse-pattern "not supported: more than ~:d groups or empty choices inside one another"
                                 *pattern-levels-most*))))
        (loop for token = (cl-ppcre::get-token lexer)
              while token
              do (case token
                   (:vertical-bar
                    (when empty (deeper))
                    (when (> (incf choices) *pattern-choices-most*)
                      (refuse-pattern "not supported: more than ~:d choices, a|b" *pattern-choices-most*))
                    (setf empty t))
                   ((:open-paren :open-paren-colon :open-paren-greater :open-paren-equal :open-paren-exclamation
                     :open-paren-less-equal :open-paren-less-exclamation :open-paren-less-letter :open-paren-paren)
                    (push (list levels choices cl-ppcre::*extended-mode-p*) outside)
                    (deeper)
                    (setf empty t)
                    (case token
                      (:open-paren-less-letter (cl-ppcre::parse-register-name-aux lexer))
                      ;; the condition of (?(1)a|b), or of (?(?=a)b|c), a group read from its own bracket on
                      (:open-paren-paren (if (cl-ppcre::try-number lexer :no-whitespace-p t)
                                             (cl-ppcre::get-token lexer)
                                             (decf (cl-ppcre::lexer-pos lexer))))))
                   (t (when (and (eq token :close-paren) outside)
                        (setf (values levels choices cl-ppcre::*extended-mode-p*) (values-list (pop outside))))
                      (setf empty nil)
                      ;; the repeat after it, and the ? of a lazy one
                      (when (cl-ppcre::get-quantifier lexer)
                        (let ((after (cl-ppcre::lexer-pos lexer)))
                          (unless (eql (cl-ppcre::next-char lexer) #\?)
                            (setf (cl-ppcre::lexer-pos lexer) after))))))
                 ;; the places it keeps to go back to, some for each token
                 (setf (cl-ppcre::lexer-last-pos lexer) '()))))))

(defparameter *tree-marks*
  '(:void :case-insensitive-p :case-sensitive-p :multi-line-mode-p :not-multi-line-mode-p :single-line-mode-p
    :not-single-line-mode-p
    ;; a ? with nothing before it, which cl-ppcre refuses in its own words
    :question-mark)
  "The names in a cl-ppcre parse tree of what matches nothing itself: the empty
pattern and the modes.")

(defparameter *tree-places*
  '(:word-boundary :non-word-boundary :start-anchor :end-anchor :modeless-start-anchor :modeless-end-anchor
    :modeless-end-anchor-no-newline)
  "The names in a cl-ppcre parse tree of what takes no character.")

(defparameter *tree-classes*
  '(:everything :digit-class :non-digit-class :whitespace-char-class :non-whitespace-char-class :word-char-class
    :non-word-char-class)
  "The names in a cl-ppcre parse tree of what takes one character of many.")

(defparameter *pattern-weight-most* 200000
  "The most a pattern may weigh (TREE-WEIGHT). Each scanner made of it weighs no
more either, or it is refused.")

(defparameter *file-pattern-weight-most* 10000
  "What *PATTERN-WEIGHT-MOST* is for a pattern from a file (WITH-FILE-PATTERN):
a file may hold a great many of them.")

(defparameter *file-pattern-length-most* 2000
  "The most characters a pattern from a link, a block or another part of a file
may have (WITH-FILE-PATTERN). People write a few dozen there.")

(defparameter *rule-pattern-length-most* 10000
  "What *FILE-PATTERN-LENGTH-MOST* is for a pattern in a language's colouring
rules, where the longest, a list of words, has some 6,000 characters.")

(defvar *pattern-skips* t
  "True where a scanner finds the plain text of its pattern by skipping
\(cl-ppcre's Boyer-Moore-Horspool tables): quicker in a long text, for nine
megabytes with each scanner.")

(defmacro with-file-pattern ((pattern &optional (longest '*file-pattern-length-most*)) &body body)
  "Run BODY, which makes a scanner of PATTERN, a text from a file, under the
limits of such patterns: PATTERN-REFUSED is signalled when it is longer than
LONGEST, before anything reads it, or weighs more than *FILE-PATTERN-WEIGHT-MOST*
in BODY. It is made without *PATTERN-SKIPS*, as it is tried on names and tags,
and a hundred with tables would fill the memory."
  `(let ((*pattern-weight-most* *file-pattern-weight-most*) (*pattern-skips* nil))
     (when (> (length ,pattern) ,longest)
       (refuse-pattern "not run from a file: it is longer than ~:d characters" ,longest))
     ,@body))

(defun group-node-p (node)
  "True when NODE of a cl-ppcre parse tree is a group whose match is kept."
  (and (consp node) (member (first node) '(:register :named-register)) t))

(defun tree-group-count (tree)
  "How many groups whose match is kept TREE, a cl-ppcre parse tree, has."
  (if (consp tree)
      (+ (if (group-node-p tree) 1 0) (loop for part in (rest tree) sum (tree-group-count part)))
      0))

(defun tree-weight (tree &optional (most most-positive-fixnum))
  "What making a scanner of TREE, a cl-ppcre parse tree, costs at the most, in
parts, each some hundred octets of memory. Every node is one at least, whatever
it is. What a repeat holds counts as often as cl-ppcre may copy it, a \\k<name>
as all the groups it may mean, a set as its items and a text by its length, the
texts it joins one at a time by what is copied for that. A node not known here
weighs more than MOST, and counting ends once MOST is passed.
Complexity: O(nodes)."
  (declare (type fixnum most))
  (let ((groups (tree-group-count tree))
        ;; the length of the texts just before, which one after them is joined to
        (joined 0)
        ;; that of the texts TREE begins with, which are joined as well; NIL once something else came
        (start 0))
    (declare (type fixnum groups joined) (type (or null fixnum) start))
    (labels ((within (parts)
               (declare (type unsigned-byte parts))
               (if (> parts most) (return-from tree-weight (1+ most)) parts))
             ;; each of these gives what is left in the scanner, what was made on the way, and whether a group is kept
             (leaf (parts) (values (within parts) parts nil))
             (text (length)
               (multiple-value-prog1 (leaf (+ 1 (floor length 16) (floor joined 64) (floor (or start 0) 64)))
                 (incf joined length)
                 (when start (incf start length))))
             (all (parts &optional apart)
               ;; APART: no text in one of them is joined to one outside it
               (let ((left 1) (made 1) (kept nil))
                 (declare (type fixnum left made))
                 (dolist (part parts (values left made kept))
                   (when apart (setf joined 0))
                   (multiple-value-bind (more on-the-way group) (weigh part)
                     (declare (type fixnum more on-the-way))
                     (setf left (within (+ left more)) made (within (+ made on-the-way)) kept (or kept group)))
                   (when apart (setf joined 0)))))
             (weigh (node)
               (cond ((stringp node) (text (length node)))
                     ((characterp node) (text 1))
                     ((member node *tree-marks*) (leaf 1))
                     ((atom node)
                      (setf joined 0)
                      (unless (member node *tree-places*) (setf start nil))
                      (leaf (if (or (member node *tree-places*) (member node *tree-classes*)) 1 (1+ most))))
                     ((member (first node) '(:sequence :group)) (all (rest node)))
                     ((eq (first node) :flags) (leaf (length node)))
                     ((and (member (first node) '(:greedy-repetition :non-greedy-repetition))
                           (eql 1 (second node)) (eql 1 (third node)))
                      (weigh (fourth node)))
                     ((group-node-p node)
                      (multiple-value-bind (left made) (all (if (eq (first node) :register) (rest node) (cddr node)) t)
                        (values left made t)))
                     (t (setf start nil)
                        (case (first node)
                          ((:alternation :standalone :positive-lookahead :negative-lookahead :positive-lookbehind
                            :negative-lookbehind)
                           (all (rest node) t))
                          ;; asks for a group by its number, or for what a look finds
                          (:branch (all (if (integerp (second node)) (cddr node) (rest node)) t))
                          ((:greedy-repetition :non-greedy-repetition) (weigh-repeat (rest node)))
                          (:back-reference (leaf (if (stringp (second node)) (1+ groups) 1)))
                          ((:char-class :inverted-char-class :filter :property :inverted-property)
                           (setf joined 0)
                           (leaf (length node)))
                          (t (leaf (1+ most)))))))
             (weigh-repeat (repeat)
               (destructuring-bind (low high inner) repeat
                 (multiple-value-bind (left made kept) (weigh inner)
                   (declare (type fixnum left made))
                   (setf joined 0)
                   ;; the times it must and those it may are made apart, and so is the last when a group is kept
                   (let* ((copies (cond ((or (eql low high) (and (eql low 0) (eql high 1))) 1)
                                        (kept (if (< low 2) 2 3))
                                        ((eql low 0) 1)
                                        (t 2)))
                          (result (within (+ 3 (* copies left)))))
                     (values result (within (+ made left result)) kept))))))
      (values (nth-value 1 (weigh tree))))))

(defun backward-repeat (tree)
  "The first repeat in the parse TREE that asks for at least more than at most,
as {3,1} does, as (LEAST MOST); NIL when there is none."
  (when (consp tree)
    (if (and (member (first tree) '(:greedy-repetition :non-greedy-repetition))
             (integerp (third tree))
             (> (second tree) (third tree)))
        (list (second tree) (third tree))
        (some #'backward-repeat tree))))

(defun check-pattern-weight (tree &optional (before 0))
  "TREE, a cl-ppcre parse tree a scanner is about to be made of, and as a second
value what it weighs (TREE-WEIGHT) with BEFORE, the weight of the trees that go
with it. Signals PATTERN-REFUSED when that is more than *PATTERN-WEIGHT-MOST*."
  (let ((weight (+ before (tree-weight tree *pattern-weight-most*))))
    (when (> weight *pattern-weight-most*)
      (refuse-pattern "too large: written out, it has more than ~:d parts" *pattern-weight-most*))
    (values tree weight)))

(defun check-backward-repeats (tree)
  "Signal PATTERN-REFUSED when TREE, a cl-ppcre parse tree, has a repeat of at
least more times than at most, which cl-ppcre takes for one of the least alone,
finding what was never asked for."
  (let ((backward (backward-repeat tree)))
    (when backward
      (refuse-pattern "invalid: {~d,~d} asks for more at least than at most" (first backward) (second backward)))))

(defun engine-tree (text)
  "The parse tree cl-ppcre reads TEXT as, a pattern ENGINE-PATTERN gave or one
written for cl-ppcre itself. Every pattern is read here, so that none goes deeper
than the stack has room for (CHECK-PATTERN-DEPTH) or weighs more than a pattern
may (CHECK-PATTERN-WEIGHT), and that each is read by itself, whatever was read
before (WITH-PATTERN-SYNTAX). Signals PATTERN-REFUSED for one that would, and
cl-ppcre's syntax error for one that is wrong."
  (with-pattern-syntax
    (let ((cl-ppcre::*syntax-error-string* text))
      (check-pattern-depth text)
      (let ((tree (handler-case (cl-ppcre:parse-string text)
                    ;; it reads a number as a fixnum
                    (type-error () (refuse-pattern "invalid: a number in it is too large")))))
        (check-backward-repeats tree)
        (check-pattern-weight tree)))))

(defun repeated-size (text)
  "How large TEXT, a pattern as cl-ppcre reads it, is once its repeats are
counted: each character once, what a repeat {N} or {N,M} holds N or M times,
and what + or * holds twice, so that a short pattern repeating itself a
thousand times a thousand times is seen as the million copies it stands for.
The length of TEXT when it cannot be read."
  (labels ((size (tree)
             (cond ((stringp tree) (length tree))
                   ((and (consp tree) (member (first tree) '(:greedy-repetition :non-greedy-repetition)))
                    (destructuring-bind (low high inner) (rest tree)
                      (* (max 1 (or high (* 2 (max 1 low)))) (size inner))))
                   ((consp tree) (max 1 (reduce #'+ (rest tree) :key #'size)))
                   (t 1))))
    (handler-case (size (engine-tree text))
      (error () (length text)))))

(defun regex-special-char-p (char)
  "True when CHAR is special in a regular expression, standing for itself
only with a backslash before it: one of \\ ^ $ . | ? * + ( ) [ ] { }."
  (and (find char "\\^$.|?*+()[]{}") t))

(defun literal-pattern-p (pattern)
  "True when PATTERN has none of the characters that make a regular expression
special (REGEX-SPECIAL-CHAR-P), nor a raw byte (which as plain octets would be
found inside a valid character too), so searching for it as plain text finds
exactly the same matches."
  (not (find-if (lambda (c) (or (regex-special-char-p c) (tuatara.text:raw-byte-code-p (char-code c)))) pattern)))

(defun regex-case-fold-p (pattern)
  "True when a search for PATTERN ignores case (smart case). That is when it
has no upper-case letter, in quoted text (\\Q...\\E) too, outside an escape
such as \\W or \\S, a character's code (\\x4A, \\x{1F600}), a control
character (\\cA), the name of a group ((?<Year>...), \\k<Year>) and the
name of a character property (\\pL, \\p{Greek}). It must name no case
either: no [:upper:] or [:lower:] (or [:^upper:], [:^lower:]) in a set, no
\\p{Lu}, \\p{Ll} or \\p{Lt} (written in any case, or by its long name,
Uppercase_Letter), which ask for case as a capital letter does."
  (let ((i 0) (n (length pattern)))
    (flet ((past (char from)
             ;; just past the next CHAR at or after FROM, or the end
             (let ((at (position char pattern :start (min from n)))) (if at (1+ at) n))))
      (loop while (< i n)
            do (let ((c (char pattern i))
                     (d (and (< (1+ i) n) (char pattern (1+ i)))))
                 (cond ((char= c #\\)
                        (cond ((eql d #\Q)
                               ;; quoted text to \E: each letter in it as itself
                               (let ((close (or (search "\\E" pattern :start2 (+ i 2)) n)))
                                 (when (find-if #'upper-case-p pattern :start (+ i 2) :end close)
                                   (return-from regex-case-fold-p nil))
                                 (setf i (min n (+ close 2)))))
                              ((and (eql d #\x) (< (+ i 2) n) (char= (char pattern (+ i 2)) #\{))
                               (setf i (past #\} i)))
                              ((eql d #\x)
                               ;; up to two hexadecimal digits
                               (incf i 2)
                               (loop repeat 2 while (and (< i n) (digit-char-p (char pattern i) 16)) do (incf i)))
                              ((and (eql d #\k) (< (+ i 2) n) (char= (char pattern (+ i 2)) #\<))
                               (setf i (past #\> i)))
                              ((eql d #\c)
                               ;; a control character, which has no case, by the letter after \c
                               (incf i 3))
                              ((not (and (< (+ i 2) n) (find d "pP"))) (incf i 2))
                              ((char= (char pattern (+ i 2)) #\{)
                               (let ((close (or (position #\} pattern :start i) n)))
                                 (when (case-property-p (subseq pattern (+ i 3) close))
                                   (return-from regex-case-fold-p nil))
                                 (setf i (1+ close))))
                              (t (incf i 3))))
                       ((and (char= c #\() (< (+ i 3) n) (string= "?<" pattern :start2 (1+ i) :end2 (+ i 3))
                             (not (find (char pattern (+ i 3)) "=!")))
                        ;; a named group: its name is no capital letter
                        (setf i (past #\> i)))
                       ((upper-case-p c) (return-from regex-case-fold-p nil))
                       ((char= c #\[)
                        (multiple-value-bind (after name) (posix-class-at pattern i)
                          (when (member (string-left-trim "^" (or name "")) '("upper" "lower") :test #'equal)
                            (return-from regex-case-fold-p nil))
                          (setf i (or after (1+ i)))))
                       (t (incf i))))))
    t))
