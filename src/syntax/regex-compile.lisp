;;;; src/syntax/regex-compile.lisp --- A pattern made into a scanner, the scanners kept while in use.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; COMPILE-REGEX gives the cl-ppcre scanner for a pattern with its
;;;; REGEX-TRAITS, and keeps what it made for as long as it is used.
;;;; COMPILE-PATTERN reads a pattern as text or as a regular expression, and
;;;; refuses one that would take too long to match.

(in-package #:tuatara.syntax)

(sb-ext:defglobal **compiled-regexes** (make-hash-table :test 'equal :weakness :value :synchronized t)
  "The scanners COMPILE-REGEX made that are still in use, by the pattern and
how it was compiled (case folding, thoroughness and *PATTERN-SKIPS*): the same
pattern is compiled once while its scanner is kept.")

(sb-ext:defglobal **recent-regexes** (make-array 4 :initial-element nil)
  "The scanners COMPILE-REGEX made last, kept so that a pattern compiled again
soon after, as a prompt is drawn again, is not compiled anew.")

(sb-ext:defglobal **recent-regex-count** 0
  "How many scanners COMPILE-REGEX has made, which place of **RECENT-REGEXES** the next goes in.")
(declaim (type fixnum **recent-regex-count**))

(defun forget-compiled-regexes ()
  "Compile every pattern anew from now on: what a named pattern stands for changed."
  (sb-ext:with-locked-hash-table (**compiled-regexes**)
    (clrhash **compiled-regexes**)
    (fill **recent-regexes** nil)))

(defun compile-regex (regex &key (case-fold (regex-case-fold-p regex)) (thorough *regex-thorough*))
  "A cl-ppcre scanner for REGEX (PCRE-style syntax) in which ^ and $ match at
line boundaries. CASE-FOLD ignores case; by default when REGEX has no upper-case
letter outside an escape. Case is ignored as Unicode simple case folding has
it: s matches the long s too, k the Kelvin sign, sigma the final sigma
\(FOLD-TREE). What cl-ppcre lacks is put in first (ENGINE-PATTERN):
named patterns ([[:ipv4:]], [[:creditcard:]], whose card numbers must pass the
Luhn check), POSIX classes in a set, \\Q...\\E, \\h, \\v, \\R, \\xNN from 80 to
FF the octet NN standing on its own; named groups and character properties
\(\\p{L}) are read too (WITH-PATTERN-SYNTAX). Lines end as they do in every
text: ^ and $ match at a newline, at a carriage return and a newline, and at a
carriage return alone; \\n matches any one of those line ends, [\\n] the newline
alone; and . matches neither a carriage return nor a newline (LINE-TREE).
THOROUGH, by default *REGEX-THOROUGH*, has a scan find every match of up to
*REGEX-LONGEST-MATCH* octets whole, looking as far as the pattern can reach
\(TREE-OCTETS). What the pattern allows a scan to skip (REGEX-TRAITS) is
registered with the scanner. The same REGEX compiled the same way gives the same
scanner while one is kept, or soon after. Signals PATTERN-REFUSED, or cl-ppcre's
syntax error, for a pattern that cannot be used (REGEX-PROBLEM words why). A
scan that runs out of stack, as a group repeated over a great many lines does,
signals an error saying that the pattern is too deep for the text, never the
storage condition itself."
  (let ((key (list regex (and case-fold t) (and thorough t) (and *pattern-skips* t))))
    (or (gethash key **compiled-regexes**)
        (let ((scanner (with-pattern-syntax
                         (compile-engine-pattern (engine-pattern regex) case-fold thorough))))
          (setf (first key) (copy-seq regex))
          (sb-ext:with-locked-hash-table (**compiled-regexes**)
            (setf (gethash key **compiled-regexes**) scanner
                  (svref **recent-regexes** (mod (incf **recent-regex-count**) (length **recent-regexes**)))
                  scanner))))))

(defparameter *set-items-most* 8
  "The most characters and ranges of a pattern's set tried one after another; one
with more is looked up in a table (QUICK-SETS).")

(defparameter *set-table-codes* #x3000
  "The codes below which the table of a set tells of each character; those from
there on are looked for in the set's ranges.")

(defun set-table-test (items)
  "A function true of the characters ITEMS hold, characters and ranges of a parse
tree's set, however many they are: at once below *SET-TABLE-CODES*."
  (let ((bits (make-array *set-table-codes* :element-type 'bit :initial-element 0)) (rest '()))
    (dolist (item items)
      (destructuring-bind (low . high)
          (if (characterp item)
              (cons (char-code item) (char-code item))
              (cons (char-code (second item)) (char-code (third item))))
        (loop for code from low to (min high (1- (length bits))) do (setf (sbit bits code) 1))
        (when (>= high (length bits)) (push (cons low high) rest))))
    (lambda (char)
      (let ((code (char-code char)))
        (if (< code (length bits))
            (= 1 (sbit bits code))
            (loop for (low . high) in rest thereis (<= (the fixnum low) code (the fixnum high))))))))

(defun quick-sets (tree)
  "TREE, a cl-ppcre parse tree, with the characters and ranges of each set that
has more than *SET-ITEMS-MOST* of them made one test (SET-TABLE-TEST), as
cl-ppcre tries each in turn for every character of a text."
  (let ((tests (make-hash-table :test 'equal)))
    (labels ((listed-p (item) (or (characterp item) (and (consp item) (eq (first item) :range))))
             (walk (node)
               (cond ((atom node) node)
                     ((member (first node) '(:char-class :inverted-char-class))
                      (let ((listed (remove-if-not #'listed-p (rest node))))
                        (if (> (length listed) *set-items-most*)
                            `(,(first node) ,@(remove-if #'listed-p (rest node))
                              (:property ,(or (gethash listed tests)
                                              (setf (gethash listed tests) (set-table-test listed)))))
                            node)))
                     (t (mapcar #'walk node)))))
      (walk tree))))

(defun start-passed-over-p (tree)
  "True when cl-ppcre, given the parse TREE, would pass over places where a match
starts. Of a pattern that begins with .* it tries the text's start and the
places after a newline alone, or in single-line mode the first place alone. It
takes one for such a pattern too when something of no width stands before the
.*, as \\b does in \\b.*b, though the match may start wherever that holds. And
a .* that a group takes, for the pattern to meet again, as in (.*)b\\1, may
match only from further on, and so may one round a group that a condition asks
for, as in (.)*b(?(1)a|c). After ^ the starts of lines are right, but not in
single-line mode."
  (let ((elsewhere nil) (single (tree-has tree :single-line-mode-p)) (groups 0) (asked '()) (conditions '()))
    ;; the parts in turn, as cl-ppcre reads them, up to the first that takes text or that it stops at;
    ;; INSIDE: the numbers and names of the groups a part stands in
    (labels ((note-asked (part)
               ;; ASKED: the groups a :BACK-REFERENCE or a :BRANCH in PART asks for, CONDITIONS those of a :BRANCH
               (when (consp part)
                 (when (member (first part) '(:back-reference :branch)) (push (second part) asked))
                 (when (eq (first part) :branch) (push (second part) conditions))
                 (mapc #'note-asked (rest part))))
             (walk (part inside)
               (case (if (consp part) (first part) part)
                 ((:word-boundary :non-word-boundary :end-anchor :modeless-end-anchor
                   :modeless-end-anchor-no-newline)
                  (setf elsewhere t))
                 (:start-anchor (if single (setf elsewhere t) (return-from start-passed-over-p nil)))
                 ((:void :flags :case-insensitive-p :case-sensitive-p :multi-line-mode-p :not-multi-line-mode-p
                   :single-line-mode-p :not-single-line-mode-p))
                 ((:sequence :group) (dolist (each (rest part)) (walk each inside)))
                 (:register (walk (second part) (cons (incf groups) inside)))
                 (:named-register (walk (third part) (list* (incf groups) (second part) inside)))
                 ((:greedy-repetition :non-greedy-repetition)
                  (destructuring-bind (least most repeated) (rest part)
                    (when (and (eql least 1) (eql most 1))
                      (return-from walk (walk repeated inside)))
                    (note-asked tree)
                    (return-from start-passed-over-p
                      (and (eql least 0) (null most)
                           (or elsewhere
                               (intersection inside asked :test #'equal)
                               (let ((last (+ groups (tree-group-count repeated))))
                                 (some (lambda (group) (and (integerp group) (< groups group (1+ last))))
                                       conditions)))
                           t))))
                 (t (unless (equal part "") (return-from start-passed-over-p nil))))))
      (walk tree '())
      nil)))

(defun every-start-scanner (tree &key case-fold multi-line)
  "The cl-ppcre scanner of the parse TREE that finds a match wherever one starts
\(START-PASSED-OVER-P), ignoring case with CASE-FOLD, ^ and $ matching at lines
with MULTI-LINE. Every pattern somebody writes is compiled by it, so the tree is
weighed here as cl-ppcre is given it, whatever was added to the pattern before
\(CHECK-PATTERN-WEIGHT)."
  (check-pattern-weight tree)
  ;; cl-ppcre looks for no start to go by inside a choice, and drops a choice of one
  (handler-case (with-pattern-syntax
                  (cl-ppcre:create-scanner (if (start-passed-over-p tree) (list :alternation tree) tree)
                                           :case-insensitive-mode case-fold :multi-line-mode multi-line))
    ;; it counts the characters of the shortest match in a fixnum
    (type-error () (refuse-pattern "too large: a match would be longer than any text"))))

(defun tree-scanner (tree filtered case-fold)
  "The cl-ppcre scanner of TREE, a parse tree ready for it, FILTERED and CASE-FOLD
as ENGINE-SCANNERS takes them."
  ;; card numbers: read by code as they are matched
  (every-start-scanner (quick-sets (if filtered (filter-tree tree) tree)) :case-fold case-fold :multi-line t))

(defun engine-scanners (tree filtered case-fold &key (guarded t))
  "The scanners of TREE, a cl-ppcre parse tree with its case folded
\(FOLD-TREE): the one for any text, its lines ending as every text's do
\(LINE-TREE), and as a second value the one for a text whose lines end at
newlines alone, which is quicker, or NIL when it would be the same; as a
third value the tree the first is made from. At the end of a window cut short
of the text (WINDOW-CUT-TREE) those answer as the text would for \\z and \\Z
alone. A fourth value, unless not GUARDED, is a cons of the two that answer so
for $, \\b, \\B and lookaheads too, or NIL when they would be the same
\(REGEX-TRAITS-GUARDED). FILTERED when TREE holds named patterns read by code
\(FILTER-TREE); CASE-FOLD as for COMPILE-REGEX."
  (let ((cl-ppcre:*use-bmh-matchers* *pattern-skips*))
    ;; constant text found by skipping (Boyer-Moore-Horspool): three times faster
    ;; where matches are many and case is folded
    (flet ((trees-of (exact)
             (let ((cut (window-cut-tree tree :case-fold case-fold :exact exact)))
               (cons (line-tree cut :exact exact) (line-tree cut :returns nil :exact exact))))
           (scanners-of (trees)
             (flet ((scanner-of (tree) (tree-scanner tree filtered case-fold)))
               (cons (scanner-of (car trees)) (and (not (equal (cdr trees) (car trees))) (scanner-of (cdr trees)))))))
      (let* ((trees (trees-of nil))
             (scanners (scanners-of trees))
             (exact (and guarded (trees-of t))))
        (values (car scanners) (cdr scanners) (car trees)
                (and exact (not (equal exact trees)) (scanners-of exact)))))))

(defun touching-scanner (tree filtered case-fold)
  "A function of no arguments giving the scanner that notes where TREE, a
cl-ppcre parse tree with its case folded, meets a window's cut (TOUCHING-TREE),
FILTERED and CASE-FOLD as ENGINE-SCANNERS takes them: compiled the first time,
as few patterns come to a cut. It gives NIL for one too large to be made, as
each character of a long text is a few parts there (CHECK-PATTERN-WEIGHT)."
  (let ((made nil))
    (lambda ()
      (first (or made
                 (setf made (list (handler-case
                                      (let ((cl-ppcre:*use-bmh-matchers* *pattern-skips*))
                                        (tree-scanner (line-tree (touching-tree tree case-fold)) filtered case-fold))
                                    (pattern-refused () nil)))))))))

(defun telling-too-deep (scanner)
  "SCANNER, a cl-ppcre scanner, made to signal TUATARA.RUNTIME:TOO-DEEP where it
runs out of stack or memory, which cl-ppcre does not: it says that the pattern
is too deep for the text, whoever scans with it. It gives what SCANNER gives.
This holds for a scan, which asks for no memory as it goes deeper; taking a
pattern apart does, and has its depth counted first (CHECK-PATTERN-DEPTH)."
  (declare (type function scanner))
  (lambda (string start end)
    (handler-case (funcall scanner string start end)
      (storage-condition () (error 'tuatara.runtime:too-deep)))))

(defun backward-range (tree)
  "The first range of a set in the parse TREE that runs backwards, as z-b does,
as (:RANGE FROM TO); NIL when there is none."
  (when (consp tree)
    (if (and (eq (first tree) :range) (char> (second tree) (third tree)))
        tree
        (some #'backward-range tree))))

(defun compile-engine-pattern (regex case-fold thorough &optional (change #'identity))
  "COMPILE-REGEX's work on REGEX, as ENGINE-PATTERN gives it. CHANGE, a function
of its parse tree, gives the one compiled, as COMPILE-LOOK-ALIKES widens it."
  (let* ((parsed (engine-tree regex))
         ;; refused before any set is made a table, in cl-ppcre's words whatever the set's length
         (backward (backward-range parsed))
         (tree (progn (when backward (cl-ppcre:create-scanner (list :char-class backward)))
                      (funcall change parsed)))
         ;; widened, a letter may be many parts; what else is added is counted where a scanner is made (TREE-SCANNER)
         (tree (if (eq tree parsed) tree (check-pattern-weight tree)))
         (filtered (search *filter-mark* regex))
         ;; case ignored as Unicode folds it: s the long s too, sigma the final sigma
         (folded (multiple-value-list (fold-tree tree case-fold)))
         (scanners (multiple-value-list (engine-scanners (first folded) filtered case-fold)))
         (scanner (telling-too-deep (first scanners)))
         (plain (second scanners))
         ;; the pattern as it was before its letters took in what they fold with past ASCII: it finds
         ;; the same in text that is all ASCII, and quicker; not when a character of it past ASCII
         ;; folds with an ASCII letter, which only the pattern folded finds there
         (narrow (and (second folded) (notany #'folds-with-ascii-p (second folded))
                      (multiple-value-bind (scanner plain) (engine-scanners tree filtered case-fold :guarded nil)
                        (cons scanner plain)))))
    ;; (?i) and the like, and a group's own, (?i:a): what a match must hold, and
    ;; whether it stays within a line, cannot be read from the text then
    (let ((flags (tree-has tree :flags :case-insensitive-p :case-sensitive-p :multi-line-mode-p
                           :not-multi-line-mode-p :single-line-mode-p :not-single-line-mode-p)))
      (multiple-value-bind (literal prefix-p) (and (not flags) (required-literal tree))
        ;; octet folding knows ASCII only: letters beyond it keep the full scan
        (unless (or (not case-fold)
                    (every (lambda (c) (or (< (char-code c) 128) (not (or (both-case-p c) (fold-class c)))))
                           (or literal "")))
          (setf literal nil))
        (multiple-value-bind (shape shape-prefix-p) (and (not flags) (required-shape tree case-fold))
          ;; a shape where the text is none or too short to skip by, telling more than
          ;; it, and enough to be worth looking for
          (if (and shape (>= (shape-bits (coerce shape 'list)) 20)
                   (or (null literal) (< (tuatara.text:string-octet-length literal) 3))
                   (> (shape-bits (coerce shape 'list))
                      (if literal (* (if case-fold 7 8) (tuatara.text:string-octet-length literal)) 0)))
              (setf literal nil prefix-p shape-prefix-p)
              (setf shape nil))
          (setf (gethash scanner **regex-traits**)
                (let* ((line-bound (and (not flags) (not (crosses-lines-p tree))))
                       (most (tree-octets tree :most))
                       ;; how far a scan looks: as far as the shortest match may take, or for a
                       ;; thorough one the longest
                       (needed (if (and thorough (not line-bound)) most (tree-octets tree :least)))
                       (reach (if needed
                                  (min *regex-longest-match* (max +regex-overlap+ needed))
                                  *regex-longest-match*))
                       (room (let ((least (tree-least-characters (first folded))))
                               (and (not flags) (>= least +regex-overlap+) least)))
                       ;; whether a match may be longer than a scan looks for it
                       (runs-past (or (null most) (> most (if line-bound *regex-longest-match* reach)))))
                  (make-regex-traits :needle (and literal (needle-octets literal case-fold)) :fold case-fold
                                     :shape shape :plain plain :guarded (fourth scanners) :far (looks-far-p tree)
                                     :taken (and (or (fourth scanners) runs-past room)
                                                 (ascii-taken (first folded) case-fold))
                                     :thorough (and thorough t) :room room
                                     :line-ends (and runs-past (tree-most-line-ends (first folded)))
                                     :touching (and runs-past (touching-scanner (first folded) filtered case-fold))
                                     :variants (and (or literal shape) (fold-variants (second folded)))
                                     :narrow narrow
                                     :prefix (and (or literal shape) prefix-p)
                                     :line-bound line-bound
                                     ;; a filter may read the lines around its own
                                     :alone (and line-bound (not filtered) (line-alone-p tree))
                                     :end-anchored (end-anchored-p tree)
                                     ;; a character more than the lookbehinds reach: the first of a window, taken
                                     ;; for the text's (\A), is never one they land on but at the text's start
                                     :context (max +regex-context+ (+ 4 (lookbehind-octets (third scanners))))
                                     :reach reach))))))
    scanner))

(defun pattern-tree (pattern)
  "The parse tree of PATTERN, a regular expression as every search reads one; NIL
when it cannot be used."
  (handler-case (engine-tree (engine-pattern pattern))
    ((or cl-ppcre:ppcre-syntax-error pattern-refused) () nil)))

(defun pattern-group-count (pattern)
  "How many numbered groups PATTERN, a regular expression, has, its named
groups among them; 0 for a pattern that cannot be used."
  (tree-group-count (tuatara.runtime:ignoring-errors-reported ("counting the groups of ~s" pattern)
                      (pattern-tree pattern))))

(defun pattern-goes-on-p (old new)
  "True when NEW, a regular expression, is OLD with characters standing for
themselves after it, so that every match of NEW starts where one of OLD does.
It is read off the two as they are parsed, so that anything else typed at the
end of OLD, such as a repeat, a choice or the rest of an escape, is not taken
for that. Whether each ignores case is not looked at. NIL when one of them
cannot be used."
  (labels ((parts (tree)
             (cond ((stringp tree) (coerce tree 'list))
                   ((and (consp tree) (eq (first tree) :sequence)) (mapcan #'parts (rest tree)))
                   ((eq tree :void) '())
                   (t (list tree)))))
    (tuatara.runtime:ignoring-errors-reported ("reading what was added to ~s" old)
      (let ((old (pattern-tree old)) (new (pattern-tree new)))
        (and old new
             (let* ((old (parts old)) (new (parts new)) (end (mismatch old new :test #'equal)))
               (or (null end)
                   (and (= end (length old)) (every #'characterp (nthcdr end new))))))))))

(defparameter *repeat-bound-most* 10
  "The largest bound of a repeat taken as bounded by NESTED-REPEAT-TREE-P: a
repeat up to more times counts as one without bound.")

(defun class-matches-p (items inverted char)
  "True when the set ITEMS of a parse tree's (:CHAR-CLASS ...), the whole set
taken the other way round when INVERTED, matches CHAR in either case."
  (flet ((one (c)
           (some (lambda (item)
                   (cond ((characterp item) (char= item c))
                         ((symbolp item)
                          (ecase item
                            (:digit-class (char<= #\0 c #\9))
                            (:non-digit-class (not (char<= #\0 c #\9)))
                            (:whitespace-char-class (tuatara.text:blank-char-p c))
                            (:non-whitespace-char-class (not (tuatara.text:blank-char-p c)))
                            (:word-char-class (tuatara.text:name-char-p c))
                            (:non-word-char-class (not (tuatara.text:name-char-p c)))))
                         ((eq (first item) :range) (char<= (second item) c (third item)))
                         ((eq (first item) :property) (funcall (character-property (second item)) c))
                         ((eq (first item) :inverted-property) (not (funcall (character-property (second item)) c)))))
                 items)))
    (let ((found (or (one char) (one (char-upcase char)) (one (char-downcase char)))))
      (if inverted (not found) (and found t)))))

(defun class-characters (items inverted)
  "Every character the set ITEMS of a parse tree's (:CHAR-CLASS ...) matches,
or :OPEN when there are too many to list: a set taken the other way round
\(INVERTED), one naming a property or a class without end (\\w, \\D), or a
range of more than 65536 characters."
  (if inverted
      :open
      (let ((characters '()))
        (dolist (item items characters)
          (cond ((characterp item) (push item characters))
                ((eq item :digit-class) (setf characters (append (coerce "0123456789" 'list) characters)))
                ((eq item :whitespace-char-class) (setf characters (append tuatara.text:*blank-characters* characters)))
                ((and (consp item) (eq (first item) :range)
                      (<= (- (char-code (third item)) (char-code (second item))) 65536))
                 (loop for code from (char-code (second item)) to (char-code (third item))
                       do (push (code-char code) characters)))
                (t (return :open)))))))

(defun choices-apart-p (alternation)
  "True when each choice of ALTERNATION, a parse tree's (:ALTERNATION ...),
starts with a character, a set or a class (\\d, \\s) that no other choice's
first one shares in either case, so that at any place one choice at most can
match: (\\d|-) and (?:\\s|,) are, (a|ab) and (\\w|\\d) are not."
  (labels ((first-set (x)
             ;; the first character's set as (ITEMS . INVERTED), or NIL when it is not known
             (cond ((characterp x) (list (list x)))
                   ((stringp x) (and (plusp (length x)) (list (list (char x 0)))))
                   ((member x '(:digit-class :non-digit-class :whitespace-char-class :non-whitespace-char-class
                                :word-char-class :non-word-char-class))
                    (list (list x)))
                   ((atom x) nil)
                   ((eq (first x) :char-class) (list (rest x)))
                   ((eq (first x) :inverted-char-class) (cons (rest x) t))
                   ((member (first x) '(:property :inverted-property)) (list (list x)))
                   ((eq (first x) :sequence) (and (rest x) (first-set (second x))))
                   ((member (first x) '(:group :register :named-register :standalone))
                    (first-set (car (last x))))
                   ((and (member (first x) '(:greedy-repetition :non-greedy-repetition)) (plusp (second x)))
                    (first-set (fourth x)))
                   (t nil)))
           (apart-p (a b)
             (let ((listed (class-characters (car a) (cdr a)))
                   (other b))
               (when (eq listed :open)
                 (setf listed (class-characters (car b) (cdr b)) other a))
               (and (listp listed)
                    (notany (lambda (char) (class-matches-p (car other) (cdr other) char)) listed)))))
    (let ((firsts (mapcar #'first-set (rest alternation))))
      (and (every #'identity firsts)
           (loop for (a . others) on firsts
                 always (every (lambda (b) (apart-p a b)) others))))))

(defun nested-repeat-tree-p (tree &key alternations)
  "True when TREE, a regular expression as CL-PPCRE:PARSE-STRING reads one,
repeats without bound, or more than *REPEAT-BOUND-MOST* times, a part that
itself repeats, as (a+)+ or (x*y){2,30} do, or a back-reference to a group
that repeats, as (a*)\\1+ does; or with ALTERNATIONS one that holds a choice
whose choices may start alike (CHOICES-APART-P), as (a|aa)* does: a scan of
such a pattern can take time growing exponentially with the text it fails on.
The true value says which: :REPEAT, :BACK-REFERENCE or :CHOICE. Repeats one
after another, as .*.*.*x, take time growing as a power of the text's length,
and are not refused."
  (let ((groups '()))
    (labels ((repeat-p (x) (and (consp x) (member (first x) '(:greedy-repetition :non-greedy-repetition))))
             (find-groups (x)
               (when (consp x)
                 (when (member (first x) '(:register :named-register)) (push x groups))
                 (mapc #'find-groups (rest x))))
             (named-p (reference group)
               (if (integerp reference)
                   (eql reference (1+ (position group groups)))
                   (and (eq (first group) :named-register) (equal reference (second group)))))
             (holds-repeat-p (x seen)
               (and (consp x)
                    (cond ((and (repeat-p x) (not (eql (third x) 1))) :repeat)
                          ((eq (first x) :back-reference)
                           (and (not (member (second x) seen :test #'equal))
                                (some (lambda (group)
                                        (and (named-p (second x) group)
                                             (holds-repeat-p (car (last group)) (cons (second x) seen))))
                                      groups)
                                :back-reference))
                          ((and alternations (eq (first x) :alternation) (not (choices-apart-p x))) :choice)
                          (t (some (lambda (part) (holds-repeat-p part seen)) (rest x))))))
             (walk (x)
               (and (consp x)
                    (or (and (repeat-p x) (or (null (third x)) (> (third x) *repeat-bound-most*))
                             (holds-repeat-p (fourth x) '()))
                        (some #'walk (rest x))))))
      (find-groups tree)
      (setf groups (nreverse groups))
      (walk tree))))

(defun nested-repeat-p (pattern)
  "True when PATTERN, a regular expression as every search reads one, repeats
without bound a part that itself repeats, a back-reference to a group that
repeats or a choice whose choices may start alike; the true value says which,
as NESTED-REPEAT-TREE-P's does."
  (nested-repeat-tree-p (pattern-tree pattern) :alternations t))

(defun literal-scanner (string case-fold)
  "A scanner for STRING's text, nothing in it special, ignoring case when
CASE-FOLD (COMPILE-REGEX)."
  (compile-regex (cl-ppcre:quote-meta-chars string) :case-fold case-fold))

(defun compile-pattern (pattern &key (regex t) (case-fold nil fold-given) or-text untrusted)
  "A scanner for PATTERN as every search reads it (COMPILE-REGEX): a regular
expression when REGEX is true, else literal text, nothing in it special.
CASE-FOLD ignores case; when it is not given, case is ignored while PATTERN
has no upper-case letter (for a regular expression, outside an escape, and
naming no case: REGEX-CASE-FOLD-P). With OR-TEXT, a PATTERN that is no
regular expression is taken as literal text; otherwise that signals, as
COMPILE-REGEX does, and so does one that is refused when it is UNTRUSTED.
With UNTRUSTED, for a pattern from a file, a regular expression that repeats a
repeated part without bound (NESTED-REPEAT-P), or that stands for more characters
than one of your own named patterns may (*OWN-NAMED-PATTERN-MOST*, REPEATED-SIZE),
is refused as one that is no regular expression is, and the limits of such
patterns hold, for literal text too (WITH-FILE-PATTERN). What it finds is looked
for with FILE-PATTERN-TEST. With UNTRUSTED :OWN, for a pattern of a setting,
which nobody is there to stop, only the repeat of a repeat is refused: it may be
as long and as large as a typed one."
  (labels ((text ()
             (literal-scanner pattern (if fold-given case-fold (case-fold-p pattern))))
           (regex ()
             (when (and untrusted (not (eq untrusted :own)))
               (let ((text (engine-pattern pattern)))
                 (when (or (> (length text) *own-named-pattern-most*) (> (repeated-size text) *own-named-pattern-most*))
                   (refuse-pattern "not run from a file: it stands for more than ~:d characters"
                                   *own-named-pattern-most*))))
             (let ((cause (and untrusted (nested-repeat-p pattern))))
               (when cause
                 (refuse-pattern "~:[not run from a file: ~;~]~a, which can take for ever" (eq untrusted :own)
                                 (ecase cause
                                   (:repeat "a repeat of a part that itself repeats")
                                   (:back-reference "a repeat of a back-reference to a group that repeats")
                                   (:choice "a repeat of a choice whose choices may start alike")))))
             (compile-regex pattern :case-fold (if fold-given case-fold (regex-case-fold-p pattern))))
           (scanner ()
             (cond ((not regex) (text))
                   (or-text (let ((refused nil))
                              (or (tuatara.runtime:ignoring-errors-reported
                                      ("reading ~s as a regular expression" pattern)
                                    (handler-case (regex)
                                      (cl-ppcre:ppcre-syntax-error () nil)
                                      (pattern-refused (e) (setf refused e) nil)))
                                  (if (and untrusted refused) (error refused) (text)))))
                   (t (regex)))))
    (case untrusted
      ((nil) (scanner))
      ;; tried on short texts, where skipping gains nothing and its tables take megabytes
      (:own (let ((*pattern-skips* nil)) (scanner)))
      (t (with-file-pattern (pattern) (scanner))))))

(defparameter *file-pattern-seconds* 5
  "The seconds a pattern from a file may take in all for the texts it is tried on
\(FILE-PATTERN-TEST).")

(defun file-pattern-test (scanner pattern)
  "A function of a text, true when SCANNER matches it, made of PATTERN, a regular
expression from a file (COMPILE-PATTERN with UNTRUSTED). Some that pass as
harmless there still take for ever on a text made for them, so each match is a
stoppable call (TUATARA.RUNTIME:STOPPABLE), and once those of this function have
taken *FILE-PATTERN-SECONDS* together the one under way is left and signals a
TUATARA.RUNTIME:REFUSAL, as every later one does: the texts from there on were
not looked at. Inside work given seconds for its calls, those hold for a single
match instead."
  (let ((left (* *file-pattern-seconds* internal-time-units-per-second)))
    (flet ((give-up ()
             (setf left 0)
             (tuatara.runtime:refuse "~a takes too long to match: not all was looked at"
                                     (if (> (length pattern) 40)
                                         (concatenate 'string (subseq pattern 0 39) "…")
                                         pattern))))
      (lambda (text)
        (unless (plusp left) (give-up))
        (let ((began (get-internal-real-time)))
          (multiple-value-bind (found slow)
              (tuatara.runtime:call-stoppable-for (/ left internal-time-units-per-second)
                                                  (lambda () (cl-ppcre:scan scanner text)))
            (when slow (give-up))
            (decf left (- (get-internal-real-time) began))
            found))))))

(defun compile-pattern-or-why (pattern &rest options)
  "A scanner for PATTERN as COMPILE-PATTERN makes it with OPTIONS, or NIL and,
as a second value, the condition saying why it is no regular expression, or
why it was refused (PATTERN-REFUSED)."
  (handler-case (apply #'compile-pattern pattern options)
    ((or cl-ppcre:ppcre-syntax-error pattern-refused) (condition)
      (values nil condition))))
