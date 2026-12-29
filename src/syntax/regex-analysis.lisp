;;;; src/syntax/regex-analysis.lisp --- What a pattern's matches hold, found from its parse tree before reading text.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The fixed text or the run of places every match holds, whether a match can
;;;; cross a line, and how far before and after a range a match may reach, so
;;;; that a scan can jump to the text it needs and decode no more than it must
;;;; (REGEX-TRAITS).

(in-package #:tuatara.syntax)

;;; Regular expressions
;;;
;;; A pattern is matched against windows of decoded text: each window starts
;;; +REGEX-CONTEXT+ octets before the range it answers for, so ^, $, \b and
;;; short lookbehinds see the neighbouring characters. It ends after the line
;;; holding the range's last start when the pattern cannot match across lines
;;; (most can't), else +REGEX-OVERLAP+ octets past the range, growing to twice
;;; its size while a match reaches its end, up to *REGEX-LONGEST-MATCH* octets.
;;; When every match holds some fixed text, the scan jumps to it at literal
;;; speed. Invalid UTF-8 decodes byte by byte as raw bytes, U+DC80 to U+DCFF,
;;; so that a pattern can name them (\xA9) and they match only themselves.

(defconstant +regex-context+ 64
  "Octets of text before a regex window's range decoded with it, at the
least, so that ^ and \b see the characters before the range; a pattern with
a longer lookbehind has as many as it looks back (REGEX-TRAITS-CONTEXT).")

(defvar *regex-longest-match* (* 1024 1024)
  "Octets a regular-expression window may grow to so that a long match is found
whole; a match longer than this is cut short, but for a block that a filter
reads on past the window, Base32 or Base64 (TEXT-READER).")

(defconstant +known-run-most+ 4096
  "The most characters of fixed text, or places of a shape, that the analysis
of a pattern makes of one repeat (LITERAL-RUNS, SHAPE-RUNS), and the most
places of one shape it gathers: of a{200000} only the first of them, which
every match still holds, so that a large repeat or a long text is compiled at
once and in little room.")

(defun repeated-copies (min length)
  "How many of MIN copies of a run LENGTH long the analysis of a pattern
makes: all of them, or as many as +KNOWN-RUN-MOST+ holds, one at least."
  (if (> (* min length) +known-run-most+) (max 1 (floor +known-run-most+ (max 1 length))) min))

(defun newlines-apart (string)
  "The :SEQUENCE of a cl-ppcre parse tree that matches as STRING does, each
newline of it an item of its own and the text between them whole. O(STRING)."
  (cons :sequence
        (loop with start = 0
              for end = (position #\Newline string :start start)
              unless (eql start (or end (length string))) collect (subseq string start end)
              while end
              collect #\Newline
              do (setf start (1+ end)))))

(defun literal-runs (tree)
  "Three values for a cl-ppcre parse TREE: the text of every match when TREE
matches exactly one text (\"\" for an assertion, which matches none), else NIL;
a list of texts each of which every match contains; and the text every match
starts with, or NIL. A newline is no known text, since it matches a line end
of either kind (LINE-TREE). Forms not understood contribute nothing, which is
always safe. Complexity: O(the texts) for each sequence they lie in."
  (cond ((and (stringp tree) (find #\Newline tree))
         ;; a newline matches a line end of one or two octets: no text of it is known
         (literal-runs (newlines-apart tree)))
        ((stringp tree) (values tree (list tree) tree))
        ((eql tree #\Newline) (values nil '() nil))
        ((characterp tree) (let ((s (string tree))) (values s (list s) s)))
        ((zero-width-node-p tree) (values "" '() ""))
        ((atom tree) (values nil '() nil))
        (t (case (first tree)
             ((:register :group :standalone) (literal-runs (car (last tree))))
             (:named-register
              (if (uiop:string-prefix-p *filter-mark* (second tree))
                  ;; text a filter reads: nothing known of it
                  (values nil '() nil)
                  (literal-runs (third tree))))
             (:sequence
              ;; the texts of the items since the last whose text is not known, the latest first
              (let ((runs '()) (current '()) (prefix nil))
                (flet ((joined (&optional (end ""))
                         (uiop:reduce/strcat (reverse (cons end current)))))
                  (dolist (item (rest tree))
                    (multiple-value-bind (w r p) (literal-runs item)
                      (if w
                          (push w current)
                          (let ((run (joined)))
                            (unless prefix (setf prefix (joined (or p ""))))
                            (when (plusp (length run)) (push run runs))
                            (setf current '() runs (append r runs))))))
                  (let ((run (joined)))
                    (when (plusp (length run)) (push run runs))
                    ;; every item's text known, or the text before the first whose is not
                    (if prefix (values nil runs prefix) (values run runs run))))))
             ((:greedy-repetition :non-greedy-repetition)
              (destructuring-bind (min max item) (rest tree)
                (if (and (integerp min) (plusp min))
                    (multiple-value-bind (w r p) (literal-runs item)
                      (if w
                          (let* ((copies (repeated-copies min (length w)))
                                 (text (make-string (* copies (length w)))))
                            (dotimes (k copies) (replace text w :start1 (* k (length w))))
                            (if (and (eql min max) (= copies min))
                                (values text (list text) text)
                                (values nil (list text) text)))
                          (values nil r p)))
                    (values nil '() nil))))
             (t (values nil '() nil))))))

(defun required-literal (tree)
  "Two values: the text every match of the cl-ppcre parse TREE contains, or
NIL when there is none or the text holds raw bytes' characters; and true when
every match starts with that text. A prefix of three octets or more, or as
long as the longest text, is preferred. TREE sets no flags of its own, (?i)
or a group's (?i:a): what a match holds cannot be read from such a pattern."
  (flet ((octets (text) (tuatara.text:string-octet-length text)))
    (multiple-value-bind (whole runs prefix) (literal-runs tree)
      (declare (ignore whole))
      (let ((best nil) (best-length 0))
        (dolist (run runs)
          (when (> (octets run) best-length) (setf best run best-length (octets run))))
        (multiple-value-bind (text prefix-p)
            (if (and prefix (plusp (length prefix)) (>= (octets prefix) (min 3 best-length)))
                (values prefix t)
                (values best nil))
          (when (and text (notany (lambda (c) (tuatara.text:raw-byte-code-p (char-code c))) text))
            (values text prefix-p)))))))

;;; Shapes: what every match holds when no text does, a run of places each of
;;; which is one of a few octets ([0-9A-Fa-f]{8}- in a UUID), found at the speed
;;; of a loop over the octets rather than by trying the pattern everywhere.

(defun octet-set (&rest codes)
  "A set of octets, a bit for each of the 256, holding CODES."
  (let ((set (make-array 256 :element-type 'bit :initial-element 0)))
    (dolist (code codes set) (setf (sbit set code) 1))))

(sb-ext:defglobal **odd-cases** nil
  "The letters that are neither the lower case they have nor its upper case,
as the title case letters ǅ and ǈ, by that lower case, once looked for.")

(defun odd-cases (char)
  "The letters whose lower case is CHAR that are neither CHAR nor its upper
case, as ǅ is for ǆ: found once for every character."
  (gethash char (or **odd-cases**
                    (setf **odd-cases**
                          (let ((table (make-hash-table)))
                            (dotimes (code char-code-limit table)
                              (let* ((c (code-char code)) (down (and c (char-downcase c))))
                                (unless (or (null c) (char= c down) (char= c (char-upcase down)))
                                  (push c (gethash down table))))))))))

(defun case-octet-sets (char)
  "The sets of octets (OCTET-SET) that CHAR and the characters it matches
ignoring case are written in, one for each octet, when all of them take as
many octets; else NIL. Those characters are the ones CHAR-EQUAL takes as the
same letter: its upper and lower case, theirs, and the title case letters of
its lower case (ODD-CASES)."
  (let* ((cases (list* char (char-upcase char) (char-downcase char)
                       (char-upcase (char-downcase char)) (char-downcase (char-upcase char))
                       (append (odd-cases (char-downcase char)) (odd-cases (char-downcase (char-upcase char))))))
         (forms (mapcar (lambda (c) (tuatara.text:string-octets (string c)))
                        (remove-duplicates (remove-if-not (lambda (c) (char-equal c char)) cases))))
         (n (length (first forms))))
    (when (every (lambda (form) (= (length form) n)) forms)
      (loop for k below n
            collect (apply #'octet-set (mapcar (lambda (form) (aref form k)) forms))))))

(defun char-octet-sets (char case-fold)
  "The sets of octets (OCTET-SET) CHAR is written in, one for each of its
octets, the octets of its other case in them when CASE-FOLD
\(CASE-OCTET-SETS). NIL when CHAR cannot be told by its octets. That is a
newline, which matches a carriage return and line feed (CR LF) too, a raw
octet's character, a letter whose cases are written in different numbers of
octets, or with CASE-FOLD a character past ASCII that an ASCII letter matches
too (FOLDS-WITH-ASCII-P)."
  (let ((code (char-code char)))
    (cond ((or (char= char #\Newline) (tuatara.text:raw-byte-code-p code)) nil)
          ((and case-fold (folds-with-ascii-p char)) nil)
          ((and case-fold (both-case-p char)) (case-octet-sets char))
          (t (map 'list #'octet-set (tuatara.text:string-octets (string char)))))))

(defun class-octet-set (items case-fold)
  "The set of octets (OCTET-SET) a character class of ITEMS (a cl-ppcre parse
tree's) matches, when all it matches is ASCII other than a newline; else NIL."
  (let ((set (octet-set)))
    (flet ((add (char)
             (let ((sets (char-octet-sets char case-fold)))
               (unless (and sets (null (rest sets)) (< (char-code char) 128))
                 (return-from class-octet-set nil))
               (bit-ior set (first sets) set))))
      (dolist (item items set)
        (cond ((characterp item) (add item))
              ((and (consp item) (eq (first item) :range) (< (char-code (third item)) 128))
               (loop for code from (char-code (second item)) to (char-code (third item))
                     do (add (code-char code))))
              (t (return nil)))))))

(defun shapes-union (shapes)
  "One shape from SHAPES, each a list of octet sets: at each place, as far as
the shortest, every octet any of them allows there. Complexity: O(the places
of SHAPES)."
  (loop with left = (copy-list shapes)
        while (every #'consp left)
        collect (let ((set (octet-set)))
                  (dolist (shape left set) (bit-ior set (first shape) set)))
        do (map-into left #'rest left)))

(defun shape-runs (tree case-fold)
  "Three values for a cl-ppcre parse TREE, as LITERAL-RUNS gives them for
text, each shape a list of octet sets, a set for each octet (CHAR-OCTET-SETS).
The first is the shape of every match when every match is of one length and
shape, else :NONE. The second is a list of shapes each of which every match
holds. The third is the shape every match starts with, perhaps empty. A
positive lookahead at the start gives the shape the text there starts with.
Forms not understood contribute nothing, which is always safe. A text longer
than +KNOWN-RUN-MOST+ places gives the shapes of its parts, its whole :NONE.
TREE sets no flags of its own (REQUIRED-LITERAL). Complexity: O(the places)
for each sequence they lie in."
  (flet ((fixed (sets) (if sets (values sets (list sets) sets) (values :none '() '()))))
    (cond ((characterp tree) (fixed (char-octet-sets tree case-fold)))
          ((stringp tree) (shape-runs (cons :sequence (coerce tree 'list)) case-fold))
          ((and (consp tree) (eq (first tree) :positive-lookahead))
           ;; no text of the match, but what the text from here starts with
           (multiple-value-bind (w r p) (shape-runs (second tree) case-fold)
             (declare (ignore w r))
             (values '() (and p (list p)) '() p)))
          ((zero-width-node-p tree) (values '() '() '()))
          ((atom tree) (values :none '() '()))
          (t (case (first tree)
               (:char-class (let ((set (class-octet-set (rest tree) case-fold)))
                              (if set (fixed (list set)) (values :none '() '()))))
               ((:register :group :standalone) (shape-runs (car (last tree)) case-fold))
               (:named-register
                (if (uiop:string-prefix-p *filter-mark* (second tree))
                    (values :none '() '())
                    (shape-runs (third tree) case-fold)))
               (:sequence
                ;; CURRENT holds the places since the last item of no one shape, the latest first, COUNT of them
                (let ((runs '()) (current '()) (count 0) (prefix :open) (ahead nil))
                  (flet ((end-run (after)
                           (when (eq prefix :open) (setf prefix (revappend current after)))
                           (when current (push (reverse current) runs))
                           (setf current '() count 0)))
                    (dolist (item (rest tree))
                      (multiple-value-bind (w r p looked) (shape-runs item case-fold)
                        (when (and looked (eq prefix :open) (null current) (null ahead)) (setf ahead looked))
                        (cond ((listp w)
                               (setf current (revappend w current) runs (append r runs))
                               (when (> (incf count (length w)) +known-run-most+) (end-run '())))
                              (t (end-run p)
                                 (setf runs (append r runs))))))
                    (let* ((whole (if (eq prefix :open) (reverse current) :none))
                           (prefix (progn (end-run '()) prefix)))
                      (values whole runs (if (and ahead (> (shape-bits ahead) (shape-bits prefix))) ahead prefix))))))
               (:alternation
                (let ((branches (mapcar (lambda (branch) (multiple-value-list (shape-runs branch case-fold)))
                                        (rest tree))))
                  (let ((wholes (mapcar #'first branches)) (prefixes (mapcar #'third branches)))
                    (let ((whole (if (and (notany (lambda (w) (eq w :none)) wholes)
                                          (= 1 (length (remove-duplicates (mapcar #'length wholes)))))
                                     (shapes-union wholes)
                                     :none))
                          (prefix (if (every #'identity prefixes) (shapes-union prefixes) '())))
                      (values whole (and prefix (list prefix)) prefix)))))
               ((:greedy-repetition :non-greedy-repetition)
                (destructuring-bind (min max item) (rest tree)
                  (if (and (integerp min) (plusp min))
                      (multiple-value-bind (w r p) (shape-runs item case-fold)
                        (if (and (listp w) w)
                            (let* ((copies (repeated-copies min (length w)))
                                   (least (loop repeat copies append w)))
                              (if (and (eql min max) (= copies min))
                                  (fixed least)
                                  (values :none (list least) least)))
                            (values :none r p)))
                      (values :none '() '()))))
               (t (values :none '() '())))))))

(defun shape-bits (shape)
  "How much SHAPE, a list of octet sets, tells of a text: for each place, the
bits of the octets it rules out, eight for one octet allowed. Complexity: O(its
places)."
  (loop for set in shape sum (log (/ 256 (max 1 (count 1 (the (simple-bit-vector 256) set)))) 2)))

(defun required-shape (tree case-fold)
  "Two values: the shape (SHAPE-RUNS) every match of the parse TREE holds that
tells most of a text, as a vector of octet sets, or NIL; and true when every
match starts with it, or the text at a match's start does. A prefix telling
nearly as much is preferred. TREE sets no flags of its own (REQUIRED-LITERAL)."
  (multiple-value-bind (whole runs prefix) (shape-runs tree case-fold)
    (declare (ignore whole))
    (let ((best nil) (most -1))
      ;; each looked at once: a long text with many line ends has many of them
      (dolist (run runs)
        (let ((bits (shape-bits run)))
          (when (> bits most) (setf best run most bits))))
      (multiple-value-bind (shape prefix-p)
          (if (and prefix (>= (shape-bits prefix) (* 3/4 (if best most 0))))
              (values prefix t)
              (values best nil))
        (when shape (values (coerce shape 'simple-vector) prefix-p))))))

(defun class-item-covers (item char surely)
  "Whether the char-class ITEM of a parse tree includes CHAR, a character that
ends a line (the newline or the carriage return). Items not understood count
as including it unless SURELY is true."
  (cond ((characterp item) (char= item char))
        ((and (consp item) (eq (first item) :range)) (char<= (second item) char (third item)))
        ((member item '(:whitespace-char-class :non-digit-class :non-word-char-class)) t)
        ((member item '(:digit-class :word-char-class :non-whitespace-char-class)) nil)
        (t (not surely))))

(defparameter *filters-crossing-lines* '("base32" "base64")
  "The filters a named pattern may hold (*PATTERN-FILTERS*) whose matches
may go on over lines.")

(defun filter-crosses-lines-p (name)
  "True when NAME, a group's name in a parse tree, marks a filter whose
matches may go on over lines (*FILTERS-CROSSING-LINES*)."
  (and (stringp name) (uiop:string-prefix-p *filter-mark* name)
       (member (subseq name (length *filter-mark*)) *filters-crossing-lines* :test #'string=)
       t))

(defun crosses-lines-p (tree)
  "True unless every match of the cl-ppcre parse TREE, and all its lookaheads
inspect, surely lies within one line (with . matching neither a newline nor
a carriage return, as COMPILE-REGEX makes it). Forms not understood count as
crossing."
  (labels ((walk (x)
             (cond ((stringp x) (or (find #\Newline x) (find #\Return x)))
                   ((characterp x) (or (char= x #\Newline) (char= x #\Return)))
                   ((and (symbolp x) (zero-width-node-p x)) nil)
                   ((member x '(:everything :digit-class :word-char-class :non-whitespace-char-class)) nil)
                   ((atom x) t)
                   (t (case (first x)
                        ((:sequence :alternation) (some #'walk (rest x)))
                        ((:group :register :standalone :positive-lookahead :negative-lookahead) (walk (car (last x))))
                        (:named-register (or (filter-crosses-lines-p (second x)) (walk (third x))))
                        ;; one that takes nothing stands for a boundary, and looks no further than the line's end
                        (:filter (not (eql 0 (third x))))
                        ((:greedy-repetition :non-greedy-repetition) (walk (fourth x)))
                        ((:positive-lookbehind :negative-lookbehind) nil) ; before the match, in the context
                        (:property (or (funcall (character-property (second x)) #\Newline)
                                       (funcall (character-property (second x)) #\Return)))
                        (:inverted-property (not (and (funcall (character-property (second x)) #\Newline)
                                                      (funcall (character-property (second x)) #\Return))))
                        (:char-class (some (lambda (item) (or (class-item-covers item #\Newline nil)
                                                              (class-item-covers item #\Return nil)))
                                           (rest x)))
                        (:inverted-char-class
                         (notevery (lambda (char) (some (lambda (item) (class-item-covers item char t)) (rest x)))
                                   '(#\Newline #\Return)))
                        (t t))))))
    (and (walk tree) t)))

(defun line-alone-p (tree)
  "True when a match of the parse TREE, one that lies within a line
\(CROSSES-LINES-P says so), depends on nothing outside that line: it has no
lookbehind, which may look into the line before, and none of \\A, \\z and
\\Z, which tell where the text begins and ends. Such a pattern finds the
same in a file whatever stands before and after it."
  (not (tree-has tree :positive-lookbehind :negative-lookbehind :modeless-start-anchor :modeless-end-anchor
                 :modeless-end-anchor-no-newline)))

(defun tree-has (tree &rest keywords)
  "True when one of KEYWORDS occurs anywhere in the parse TREE."
  (labels ((walk (x) (or (and (symbolp x) (member x keywords)) (and (consp x) (or (walk (car x)) (walk (cdr x)))))))
    (and (walk tree) t)))

(defun end-anchored-p (tree)
  "True when every match of the parse TREE ends at the end of the text: it
ends in \\z or \\Z, outside any repeat or lookaround, or each of its
choices does."
  (labels ((walk (x)
             (cond ((member x '(:modeless-end-anchor :modeless-end-anchor-no-newline)) t)
                   ((atom x) nil)
                   (t (case (first x)
                        (:sequence (walk (car (last x))))
                        (:alternation (every #'walk (rest x)))
                        ((:group :register :named-register) (walk (car (last x))))
                        (t nil))))))
    (walk tree)))

(define-record (regex-traits (:constructor make-regex-traits
                                          (&key needle shape fold variants narrow prefix line-bound alone end-anchored
                                             reach context plain guarded far thorough taken room line-ends touching))
                            (:copier nil))
  "What COMPILE-REGEX learnt about a pattern for scanning a rope. NEEDLE is the
octets of text every match holds (ASCII case folded when FOLD), or NIL. SHAPE,
when it tells more than NEEDLE, is a vector of octet sets (REQUIRED-SHAPE)
every match holds in its place, or NIL. VARIANTS are the octets of the
characters past ASCII that a letter of the pattern is one with when case is
ignored (FOLD-VARIANTS): a match may hold one in place of a letter of NEEDLE or
SHAPE, so where one stands is looked at as where they stand is. NARROW, for
such a pattern, is a cons of its scanners without those characters, the one for
any text and the one for text without a carriage return (or NIL when they are
the same): a window that is all ASCII is searched with them. There are none
when a character of the pattern past ASCII is one with an ASCII letter
\(FOLDS-WITH-ASCII-P), as such a window may then hold what only the pattern
folded finds. PREFIX is true when every match starts with the one or the other.
LINE-BOUND is true when every match lies within a line. ALONE is true when,
more than that, no match depends on anything outside its line (LINE-ALONE-P).
END-ANCHORED is true when the pattern uses \\z or \\Z, which only match at the
end of the text. REACH is the octets past the stretch a match starts in that a
scan looks, +REGEX-OVERLAP+ or what the shortest match can take when that is
more, or for a thorough scanner the most the pattern can take (TREE-OCTETS),
*REGEX-LONGEST-MATCH* at most.
CONTEXT is the octets before a window's range decoded with it, enough for the
longest lookbehind. PLAIN is the scanner for text without a carriage return, or
NIL when it is the same. GUARDED, for a pattern with $, \\b, \\B or a
lookahead, is a cons of its scanners that answer at a window's cut as on the
whole text (WINDOW-CUT-TREE, LINE-TREE), the one for any text and the one for
text without a carriage return (or NIL). They are tried on the last stretch
of a window made of what the pattern may take, TAKEN (ASCII-TAKEN):
elsewhere nothing reaches the cut, and the scanners above find the same. FAR is
true when a lookahead may look over any number of lines (LOOKS-FAR-P): then
GUARDED are tried everywhere, as they count what the lookaheads read, which is
bounded unless the pattern is THOROUGH (LOOK-READ).
ROOM is how many characters no match is shorter than (TREE-LEAST-CHARACTERS),
when they are +REGEX-OVERLAP+ or more, all of them of TAKEN: a stretch of such
characters that is shorter is passed over at once (PLACE-WITH-ROOM), or NIL.
LINE-ENDS is the most line ends a match may take, or NIL (TREE-MOST-LINE-ENDS).
TOUCHING, for a pattern whose matches may be longer than a scan looks for them,
is a function of no arguments giving a scanner that notes where it meets a
window's cut (WINDOW-TOUCHED-P), compiled the first time it is asked for."
  (needle nil :documentation "The octets of text every match of the pattern holds, or NIL.")
  (shape nil :documentation "The octet sets every match of the pattern holds
in their place, or NIL.")
  (fold nil :documentation "True when the needle is ASCII case folded and is looked for so.")
  (variants nil :documentation "The octets of each character past ASCII a letter of
the pattern is one with when case is ignored, a list of octet vectors.")
  (narrow nil :documentation "The pattern's scanners for text that is all
ASCII, a cons of the one for any line ends and the one for none with a
carriage return, or NIL: when no letter of it folds with a character past
ASCII, and when a character of it past ASCII folds with an ASCII letter.")
  (prefix nil :documentation "True when every match of the pattern starts
with its needle or shape.")
  (line-bound nil :documentation "True when every match of the pattern lies within a line.")
  (alone nil :documentation "True when no match of the pattern depends on
anything outside the line it lies on.")
  (end-anchored nil :documentation "True when the pattern matches only at
the end of the text (\\z, \\Z).")
  (reach +regex-overlap+ :documentation "Octets past the stretch a match starts in that
a scan for the pattern looks.")
  (context +regex-context+ :documentation "Octets before a window's range a scan for the
pattern decodes with it, for its lookbehinds to see.")
  (plain nil :documentation "The pattern's scanner for text without a
carriage return, or NIL when it is the same.")
  (guarded nil :documentation "The pattern's scanners that answer at a window's cut as on the whole text, a
cons of the one for any text and the one for text without a carriage return, or NIL.")
  (far nil :documentation "True when a lookahead of the pattern may look over any number of lines.")
  (thorough nil :documentation "True when the pattern was compiled thoroughly: its lookaheads read all they need.")
  (taken nil :documentation "The ASCII characters the pattern may take (ASCII-TAKEN), or NIL for any.")
  (room nil :documentation "How many characters in a row of TAKEN every match holds at the least, or NIL when
they are few.")
  (line-ends nil :documentation "The most line ends a match of the pattern may take, or NIL when nothing bounds it.")
  (touching nil :documentation "A function giving the pattern's scanner that notes where it meets a window's cut,
or NIL when no match is longer than a scan looks for."))

(setf (documentation 'make-regex-traits 'function) "Return the REGEX-TRAITS of a pattern from what its keys say.")

(defvar *regex-thorough* nil
  "True while a thorough command runs (regex-search-forward-thorough and the
others): the scanners COMPILE-REGEX makes then find every match of up to
*REGEX-LONGEST-MATCH* octets whole, however many lines it spans, where the
others may miss one that needs text more than +REGEX-OVERLAP+ octets past the
stretch of +SEARCH-CHUNK+ it starts in, or more than the pattern's shortest
match can take when that is longer. About twice as slow for a pattern whose
matches may cross lines; the same for one kept within a line.")

(sb-ext:defglobal **regex-traits** (make-hash-table :test 'eq :weakness :key :synchronized t)
  "The REGEX-TRAITS of each scanner COMPILE-REGEX made.")

(defun line-tree (tree &key (returns t) (exact t))
  "TREE, a cl-ppcre parse tree, with its lines ending as every text's do
\(TUATARA.TEXT:LINE-END-OCTET-P). ^ matches after a newline and after a
carriage return no newline follows. $ matches before a newline no carriage
return comes before and before a carriage return, neither between a carriage
return and its newline. A newline in the pattern outside a set (\\n) matches
one line end as $ sees it: a carriage return and its newline together, a
newline, or a carriage return no newline follows; in a lookbehind, which
looks back over a fixed length, a newline or a carriage return no newline
follows. In a set it is the newline alone. . matches neither a carriage
return nor a newline, but in single-line mode ((?s)). Where (?-m) makes ^
the text's start it is left as it is, and $ is \\Z there
\(TEXT-END-OR-LAST-NEWLINE-FILTER). Without RETURNS, for a text whose lines end
at newlines alone, only $ is changed. At the end of a window cut short of the
text, $ and \"no newline follows\" read the octet after the cut
\(LINE-END-FILTER, NEWLINE-END-FILTER, NO-NEWLINE-NEXT-FILTER); without EXACT
they do not, for a scanner tried only where nothing reaches the cut
\(ASCII-TAKEN). Plain text stays plain: a tree that is a string alone is given
as a sequence."
  (labels ((mode-after (flags mode on off)
             (cond ((member on flags) t)
                   ((member off flags) nil)
                   (t mode)))
           (no-newline ()
             (if exact `(:filter ,#'no-newline-next-filter 0) '(:negative-lookahead #\Newline)))
           (walk (node single multi behind)
             (cond ((and multi (eq node :end-anchor))
                    (cond ((and returns exact)
                           `(:alternation (:positive-lookahead #\Return)
                                          (:sequence (:negative-lookbehind #\Return) (:positive-lookahead #\Newline))
                                          (:sequence :end-anchor (:filter ,#'line-end-filter 0))))
                          (returns
                           '(:alternation (:positive-lookahead #\Return)
                             (:sequence (:negative-lookbehind #\Return) (:positive-lookahead #\Newline))
                             :modeless-end-anchor-no-newline))
                          (exact `(:sequence :end-anchor (:filter ,#'newline-end-filter 0)))
                          (t node)))
                   ((eq node :end-anchor) (list :filter #'text-end-or-last-newline-filter 0))
                   ((and returns multi (eq node :start-anchor))
                    `(:alternation :modeless-start-anchor (:positive-lookbehind #\Newline)
                                   (:sequence (:positive-lookbehind #\Return) ,(no-newline))))
                   ((and returns (eq node :everything)) (if single node '(:inverted-char-class #\Return #\Newline)))
                   ((and returns (eql node #\Newline))
                    (if behind
                        `(:alternation #\Newline (:sequence #\Return ,(no-newline)))
                        `(:alternation (:sequence #\Return #\Newline) #\Newline
                                       (:sequence #\Return ,(no-newline)))))
                   ((and returns (stringp node) (find #\Newline node))
                    (walk (newlines-apart node) single multi behind))
                   ((atom node) node)
                   ((eq (first node) :sequence)
                    ;; inline flags change the mode for the rest of the sequence
                    (let ((single single) (multi multi))
                      (cons :sequence
                            (loop for child in (rest node)
                                  collect (if (and (consp child) (eq (first child) :flags))
                                              (progn (setf single (mode-after (rest child) single :single-line-mode-p
                                                                              :not-single-line-mode-p)
                                                           multi (mode-after (rest child) multi :multi-line-mode-p
                                                                             :not-multi-line-mode-p))
                                                     child)
                                              (walk child single multi behind))))))
                   ((eq (first node) :group)
                    (let ((flags (butlast (rest node))))
                      (append (list :group) flags
                              (list (walk (car (last node))
                                          (mode-after flags single :single-line-mode-p :not-single-line-mode-p)
                                          (mode-after flags multi :multi-line-mode-p :not-multi-line-mode-p)
                                          behind)))))
                   ((member (first node) '(:positive-lookbehind :negative-lookbehind))
                    (list (first node) (walk (second node) single multi t)))
                   ((member (first node)
                            '(:char-class :inverted-char-class :property :inverted-property :back-reference :filter))
                    node)
                   (t (cons (first node) (mapcar (lambda (child) (walk child single multi behind)) (rest node)))))))
    (let ((walked (walk tree nil t nil)))
      (if (stringp walked) (list :sequence walked) walked))))

(defun fold-tree (tree case-fold)
  "TREE, a cl-ppcre parse tree, with each character it matches ignoring case
that is one with more than its other case (FOLD-CLASS) made the set of all of
them: s also the long s, k the Kelvin sign, sigma the final sigma, as Unicode
simple case folding has it; a set holding such a character gains the others,
and so does a range holding a letter of theirs that has two cases. CASE-FOLD
tells whether the pattern ignores case where it sets no flag of its own; (?i)
and (?-i) turn it on and off for what follows them, and a group's own for the
group. As a second value, every such character met. TREE itself when it has
none."
  (let ((met '()) (widened (make-hash-table :test 'equal)))
    (labels ((mode-after (flags fold)
               (cond ((member :case-insensitive-p flags) t)
                     ((member :case-sensitive-p flags) nil)
                     (t fold)))
             (folds-of (char)
               (let ((class (fold-class char)))
                 (when class (pushnew char met))
                 class))
             (widened-items (items)
               ;; the items of a set, and the characters those of them fold with
               (let ((more '()))
                 (dolist (item items)
                   (cond ((characterp item)
                          (loop for other across (or (folds-of item) "") do (pushnew other more)))
                         ;; a range gains what a letter in it folds with, not what a sign in it does:
                         ;; a to z the long s, but all past ASCII no k for the Kelvin sign in it
                         ((and (consp item) (eq (first item) :range))
                          (maphash (lambda (char class)
                                     (when (and (both-case-p char) (char<= (second item) char (third item)))
                                       (pushnew char met)
                                       (loop for other across class do (pushnew other more))))
                                   **fold-classes**))))
                 (append items (set-difference more items))))
             (set-items (items)
               ;; WIDENED-ITEMS, once for sets that are alike
               (or (gethash items widened) (setf (gethash items widened) (widened-items items))))
             (walk (node fold)
               (cond ((characterp node)
                      (let ((class (and fold (folds-of node))))
                        (if class (cons :char-class (coerce class 'list)) node)))
                     ((stringp node)
                      (if (and fold (some #'fold-class node))
                          (cons :sequence
                                (let ((parts '()) (start 0))
                                  (loop for i from 0 below (length node)
                                        do (when (fold-class (char node i))
                                             (when (< start i) (push (subseq node start i) parts))
                                             (push (walk (char node i) t) parts)
                                             (setf start (1+ i))))
                                  (when (< start (length node)) (push (subseq node start) parts))
                                  (nreverse parts)))
                          node))
                     ((atom node) node)
                     ((member (first node) '(:char-class :inverted-char-class))
                      (if fold (cons (first node) (set-items (rest node))) node))
                     ((eq (first node) :sequence)
                      ;; inline flags change the mode for the rest of the sequence
                      (let ((fold fold))
                        (cons :sequence
                              (loop for child in (rest node)
                                    collect (if (and (consp child) (eq (first child) :flags))
                                                (progn (setf fold (mode-after (rest child) fold)) child)
                                                (walk child fold))))))
                     ((eq (first node) :group)
                      (let ((flags (butlast (rest node))))
                        (append (list :group) flags (list (walk (car (last node)) (mode-after flags fold))))))
                     ((eq (first node) :named-register)
                      (list :named-register (second node) (walk (third node) fold)))
                     ((member (first node) '(:property :inverted-property :back-reference :filter :flags)) node)
                     (t (cons (first node) (mapcar (lambda (child) (walk child fold)) (rest node)))))))
      (let ((walked (walk tree case-fold)))
        (if met (values walked met) (values tree nil))))))

(defun text-end-filter (position)
  "A cl-ppcre filter standing for \\z: POSITION when the text scanned ends
there and that is where the text the pattern may see ends, not a window cut
short of it (*WINDOW-CUT*); else NIL."
  (and (= position (scan-end)) (null *window-cut*) position))

(defun text-end-or-last-newline-filter (position)
  "A cl-ppcre filter standing for \\Z: POSITION when the text the pattern may
see ends there, or one newline that ends it stands there; else NIL. Where
the text scanned is a window cut short of that end (*WINDOW-CUT*), the rope
tells what is left after it (*WINDOW-ROPE*)."
  (let ((end (scan-end)) (cut *window-cut*))
    (declare (type fixnum position end))
    (cond ((= position end)
           (and (or (null cut)
                    (destructuring-bind (rope context octet bound) *window-rope*
                      (declare (ignore context octet))
                      (and (= (1+ cut) bound) (= 10 (tuatara.text:rope-octet rope cut)))))
                position))
          ((and (null cut) (= position (1- end)) (char= (char (scan-text) position) #\Newline))
           position))))

(defvar *window-cut-met* nil
  "Set true while a pattern is tried on a window cut short (*WINDOW-CUT*)
when a lookahead met the cut and so could not be decided (WINDOW-CUT-TREE):
that way of matching was given up, and a larger window would tell.")

(defvar *window-cut-touched* nil
  "True once the body of a lookahead tried on a window cut short (*WINDOW-CUT*)
has met the cut, until that lookahead is decided (WINDOW-CUT-TREE).")

(defvar *touching-below* 0
  "The first place of the window where a match no longer counts for the scanner
that notes where it meets the window's cut (TOUCHING-START-FILTER).")

(defun touching-start-filter (length)
  "A cl-ppcre filter standing LENGTH characters into a pattern tried to see
whether it meets a window's cut (TOUCHING-TREE). It keeps the place while a match
starting there counts and the cut was not met yet; else the scan is left, by a
throw to TOUCHING."
  (declare (type fixnum length))
  (lambda (position)
    (declare (type fixnum position))
    (if (or *window-cut-touched* (>= (- position length) (the fixnum *touching-below*)))
        (throw 'touching nil)
        position)))

(defvar *window-cut-gave-up* nil
  "True between a condition's lookahead that could not be decided at the cut
of a window and the way the condition then takes, which is given up
\(WINDOW-CUT-TREE).")

(defun line-end-after-cut-p ()
  "True when the rope a window cut short (*WINDOW-CUT*) was decoded from holds
a line end as $ sees one right after the cut: a carriage return, or a newline
no carriage return comes before."
  (let ((rope (first *window-rope*)) (cut *window-cut*))
    (case (tuatara.text:rope-octet rope cut)
      (13 t)
      (10 (or (zerop cut) (/= 13 (tuatara.text:rope-octet rope (1- cut))))))))

(defun line-end-filter (position)
  "A cl-ppcre filter standing for the end of the text where $ matches
\(LINE-TREE): POSITION when the text scanned ends there and so does the text
the pattern may see, or when the text scanned is a window cut short of that
end (*WINDOW-CUT*) and a line end comes after the cut
\(LINE-END-AFTER-CUT-P). Else NIL."
  (and (= position (scan-end))
       (or (null *window-cut*) (line-end-after-cut-p))
       position))

(defun newline-end-filter (position)
  "A cl-ppcre filter standing after cl-ppcre's own $ for a text whose lines end
at newlines alone (LINE-TREE): POSITION, unless it is the end of a window cut
short (*WINDOW-CUT*) and no line end comes after the cut
\(LINE-END-AFTER-CUT-P). Else NIL."
  (and (or (null *window-cut*)
           (/= position (scan-end))
           (line-end-after-cut-p))
       position))

(defun no-newline-next-filter (position)
  "A cl-ppcre filter standing for \"no newline follows\" after a carriage
return (LINE-TREE): POSITION unless a newline stands there, in the text
scanned or, at the end of a window cut short (*WINDOW-CUT*), in the rope after
the cut. Else NIL."
  (declare (type fixnum position))
  (and (if (< position (scan-end))
           (char/= (char (scan-text) position) #\Newline)
           (let ((cut *window-cut*))
             (or (null cut) (/= 10 (tuatara.text:rope-octet (first *window-rope*) cut)))))
       position))

(defun cut-boundary-p (position word)
  "Whether \\b, when WORD, else \\B, holds at POSITION, the end of a window cut
short (*WINDOW-CUT*), the character after the cut read from the rope: as a
second value, whether it holds as the window alone has it, with nothing
after its end."
  (declare (type fixnum position))
  (let ((before (and (plusp position) (tuatara.text:name-char-p (char (scan-text) (1- position)))))
        (after (let ((char (tuatara.text:rope-char-at (first *window-rope*) *window-cut*)))
                 (tuatara.text:name-char-p char))))
    (values (eq word (not (eq before after))) (eq word before))))

(defun make-boundary-filters (word)
  "The two cl-ppcre filters a \\b, when WORD, else a \\B, is made of where it
may stand at the end of a window cut short (*WINDOW-CUT*), as a cons: the first
follows cl-ppcre's own and keeps the place unless it is that end and the
boundary does not hold there; the second stands at that end alone and keeps
it where the boundary holds and cl-ppcre's own says it does not
\(CUT-BOUNDARY-P)."
  (cons (lambda (position)
          (declare (type fixnum position))
          (if (and *window-cut* (= position (scan-end)))
              (and (cut-boundary-p position word) position)
              position))
        (lambda (position)
          (declare (type fixnum position))
          (and *window-cut* (= position (scan-end))
               (multiple-value-bind (holds alone) (cut-boundary-p position word)
                 (and holds (not alone)))
               position))))

(sb-ext:define-load-time-global **boundary-filters** (cons (make-boundary-filters t) (make-boundary-filters nil))
  "The filters of \\b and of \\B where they may stand at a window's cut
\(MAKE-BOUNDARY-FILTERS).")

(defun cut-touch-filter (position)
  "A cl-ppcre filter standing beside what the body of a lookahead takes, tried
where that would have been read: at the end of a window cut short
\(*WINDOW-CUT*) it notes that the body met the cut (*WINDOW-CUT-TOUCHED*).
Matches nowhere."
  (when (and *window-cut* (= position (scan-end)))
    (setf *window-cut-touched* t))
  nil)

(defun room-touch-filter (length)
  "A cl-ppcre filter standing where a repeat, in the body of a lookahead, of
what takes LENGTH characters each time could not be taken: where fewer than
LENGTH are left before the end of a window cut short (*WINDOW-CUT*), the
repeat would have read past it, and it notes that the body met the cut, as
CUT-TOUCH-FILTER does. Matches nowhere."
  (declare (type fixnum length))
  (lambda (position)
    (declare (type fixnum position))
    (when (and *window-cut* (< (- (scan-end) position) length))
      (setf *window-cut-touched* t))
    nil))

(defun back-reference-touch-filter (register)
  "A cl-ppcre filter standing beside a back-reference to the group numbered
REGISTER in the body of a lookahead, tried where the back-reference failed:
when the group's text would have reached past the end of a window cut short
\(*WINDOW-CUT*), it notes that the body met the cut, as CUT-TOUCH-FILTER
does. Matches nowhere."
  (lambda (position)
    (declare (type fixnum position))
    (when *window-cut*
      (multiple-value-bind (start end) (scan-register register)
        (when (and start end (> (+ position (- (the fixnum end) (the fixnum start)))
                                (scan-end)))
          (setf *window-cut-touched* t))))
    nil))

(defun lookahead-matched-filter (position)
  "A cl-ppcre filter ending the body of a lookahead (WINDOW-CUT-TREE): the body
matched, within the window, so whether it met the cut on the way no longer
counts (*WINDOW-CUT-TOUCHED*). Keeps the place."
  (when *window-cut-touched*
    (setf *window-cut-touched* nil))
  position)

(define-record (look-reading (:constructor make-look-reading (left on)) (:copier nil))
  "What the lookaheads of a pattern have read in one call of MAP-REGEX-MATCHES.
GROWS is true when the window tried is looked at again in a larger one if a
lookahead cannot be decided there. LEFT is how many characters they may still
read before ON is asked, a function of the LOOK-READING that lets them read on
by giving LEFT more, or leaves it below 0, and the call is then given up. AT is
where the last one read."
  (grows nil :documentation "True when a larger window is looked at if a lookahead cannot be decided in this one.")
  (left 0 :type fixnum :documentation "How many characters the lookaheads may still read, below 0 once passed.")
  (on nil :documentation "A function that gives the lookaheads more to read once LEFT is passed, or does not.")
  (at 0 :type fixnum :documentation "Where in the window a lookahead read last."))

(setf (documentation 'make-look-reading 'function) "A LOOK-READING of which LEFT characters may be read
before ON is asked.")

(defvar *look-reading* nil
  "The LOOK-READING of the call whose window a pattern is tried on with its
lookaheads guarded (WINDOW-SCAN); NIL elsewhere, where nothing is counted.")

(defun look-start-filter (position)
  "A cl-ppcre filter beginning the body of a lookahead: what it reads is
counted from there (LOOK-READING). Keeps the place."
  (let ((reading *look-reading*))
    (when reading (setf (look-reading-at reading) position)))
  position)

(defun look-read (position)
  "Count what the body of a lookahead read to come to POSITION, on or back
\(LOOK-READING); once more was read than may be, and no more is allowed, the try
is left, by a throw to UNDECIDED."
  (declare (type fixnum position))
  (let ((reading *look-reading*))
    (when reading
      (let ((read (abs (- position (look-reading-at reading)))))
        (setf (look-reading-at reading) position)
        (when (minusp (decf (look-reading-left reading) (max 1 read)))
          (funcall (the function (look-reading-on reading)) reading)
          (when (minusp (look-reading-left reading)) (throw 'undecided nil)))))))

(defun repeat-read-filter (length)
  "A cl-ppcre filter standing after a repeat, or after each time round of one,
in the body of a lookahead: what was read is counted (LOOK-READ), and where
fewer than LENGTH characters are left, what another time round takes, before
the end of a window cut short (*WINDOW-CUT*), it notes that the body met the
cut (*WINDOW-CUT-TOUCHED*). Keeps the place."
  (declare (type fixnum length))
  (lambda (position)
    (declare (type fixnum position))
    (when (and *window-cut* (< (- (scan-end) position) length))
      (setf *window-cut-touched* t))
    (look-read position)
    position))

(defun lookahead-failed-filter (way outermost)
  "A cl-ppcre filter tried where the body of a lookahead failed
\(WINDOW-CUT-TREE). When the body met the end of a window cut short
\(*WINDOW-CUT-TOUCHED*), the lookahead could not be decided there: it sets
*WINDOW-CUT-MET* and gives that way of matching up. WAY says how: :NEGATIVE,
for a negative lookahead, by matching, so that the lookahead fails; :POSITIVE
by failing; :CONDITION by failing and noting that the way the condition takes
is to be given up (*WINDOW-CUT-GAVE-UP*). The note of the meeting is cleared
when OUTERMOST, the lookahead in no other's body; one inside another's is
the other's too. The whole try is left, by a throw to UNDECIDED, when a larger
window is looked at then (LOOK-READING). Else it fails, as the body did."
  (lambda (position)
    (when *window-cut-touched*
      (setf *window-cut-met* t)
      ;; a larger window is looked at: the rest of the try is of no use
      (when (and *look-reading* (look-reading-grows *look-reading*)) (throw 'undecided nil))
      (when outermost
        (setf *window-cut-touched* nil))
      (case way
        (:negative position)
        (:condition (setf *window-cut-gave-up* t) nil)))))

(defun condition-taken-filter (position)
  "A cl-ppcre filter beginning the way a condition takes when its lookahead's
body failed (WINDOW-CUT-TREE): it gives that way up when the lookahead could
not be decided at a window's cut (*WINDOW-CUT-GAVE-UP*). Else keeps the
place."
  (if *window-cut-gave-up*
      (setf *window-cut-gave-up* nil)
      position))

(defun leaf-after-cut-filter (leaf case-fold negative)
  "A cl-ppcre filter standing for a lookahead on LEAF, one character of a
parse tree, at the end of the text scanned, NEGATIVE for a negative one: at
the end of a window cut short (*WINDOW-CUT*) it reads the character after the
cut from the rope; at the end of the text there is none. CASE-FOLD as for
COMPILE-REGEX."
  (let ((scanner (cl-ppcre:create-scanner `(:sequence :modeless-start-anchor ,leaf) :case-insensitive-mode case-fold)))
    (lambda (position)
      (let* ((cut *window-cut*)
             (char (and cut (tuatara.text:rope-char-at (first *window-rope*) cut)))
             (found (and char (cl-ppcre:scan scanner (string char)))))
        (and (if negative (not found) found) position)))))

(defun register-numbers (tree)
  "The numbers of the groups of the parse TREE that have a name, as a list of
\(NAME . NUMBER), counting every group that captures in the order it opens, as
cl-ppcre numbers them."
  (let ((count 0) (named '()))
    (labels ((walk (node)
               (when (consp node)
                 (case (first node)
                   (:register (incf count))
                   (:named-register (push (cons (second node) (incf count)) named)))
                 (unless (member (first node) '(:char-class :inverted-char-class :property :inverted-property
                                                :back-reference :filter :flags))
                   (mapc #'walk (rest node))))))
      (walk tree))
    named))

(defun ascii-taken (tree case-fold)
  "The ASCII characters a match of the cl-ppcre parse TREE may take, its
lookaheads' bodies and the groups it matches again among it, as a bit for each
of the 128, or NIL when it may take any; every character past ASCII may be
taken. Where it cannot be told it counts as taken. CASE-FOLD, or a flag in
TREE ignoring case, takes both cases of a letter."
  (let ((taken (make-array 128 :element-type 'bit :initial-element 0))
        (sets (make-hash-table :test 'equal))
        (fold (or case-fold (tree-has tree :case-insensitive-p)))
        (single (tree-has tree :single-line-mode-p)))
    (labels ((all () (return-from ascii-taken nil))
             (take (code)
               (when (< code 128)
                 (setf (sbit taken code) 1)
                 (when fold
                   (let ((c (code-char code)))
                     (setf (sbit taken (char-code (char-upcase c))) 1
                           (sbit taken (char-code (char-downcase c))) 1)))))
             (class-p (name code)
               ;; whether the class keyword NAME may take the character of CODE; :UNKNOWN when not one
               (let ((c (code-char code)))
                 (case name
                   (:digit-class (char<= #\0 c #\9))
                   (:non-digit-class (not (char<= #\0 c #\9)))
                   (:word-char-class (tuatara.text:name-char-p c))
                   (:non-word-char-class (not (tuatara.text:name-char-p c)))
                   (:whitespace-char-class (<= code 32))
                   (:non-whitespace-char-class (not (member c '(#\Space #\Tab #\Newline #\Return #\Page))))
                   (:everything (or single (not (member c '(#\Newline #\Return)))))
                   (t :unknown))))
             (item-p (item code)
               ;; whether the item of a set may take the character of CODE, or :UNKNOWN
               (cond ((characterp item) (or (= code (char-code item))
                                            (and fold (char-equal item (code-char code)))))
                     ((and (consp item) (eq (first item) :range))
                      (or (char<= (second item) (code-char code) (third item))
                          (and fold (or (char<= (second item) (char-upcase (code-char code)) (third item))
                                        (char<= (second item) (char-downcase (code-char code)) (third item))))))
                     ((and (consp item) (member (first item) '(:property :inverted-property))
                           (functionp (second item)))
                      (let ((has (funcall (second item) (code-char code))))
                        (if (eq (first item) :property) has (not has))))
                     ((symbolp item) (class-p item code))
                     (t :unknown)))
             (set-codes (node)
               ;; the codes the set NODE may take, a list, worked out once for sets that are alike
               (multiple-value-bind (codes known) (gethash node sets)
                 (if known
                     codes
                     (setf (gethash node sets)
                           (if (eq (first node) :inverted-char-class)
                               ;; taken unless an item surely holds it
                               (loop for code below 128
                                     unless (some (lambda (item) (eq t (item-p item code))) (rest node)) collect code)
                               (let ((items (if (eq (first node) :char-class) (rest node) (list node))))
                                 (loop for code below 128
                                       when (some (lambda (item) (item-p item code)) items) collect code)))))))
             (walk (node)
               (cond ((characterp node)
                      (take (char-code node))
                      ;; a newline matches a carriage return and its newline too
                      (when (char= node #\Newline) (take 13)))
                     ((stringp node) (loop for c across node do (walk c)))
                     ((symbolp node)
                      (unless (eq (class-p node 0) :unknown)
                        (dotimes (code 128) (when (class-p node code) (take code)))))
                     ((atom node) nil)
                     (t (case (first node)
                          ((:char-class :inverted-char-class :property :inverted-property)
                           (mapc #'take (set-codes node)))
                          ((:filter) (all))
                          ((:back-reference :flags) nil)
                          (:named-register
                           (if (uiop:string-prefix-p *filter-mark* (second node)) (all) (walk (third node))))
                          ((:greedy-repetition :non-greedy-repetition) (walk (fourth node)))
                          (t (mapc #'walk (rest node))))))))
      (walk tree)
      (if (find 0 taken) taken nil))))

(defun tree-most-line-ends (tree)
  "The most line ends a match of the cl-ppcre parse TREE may take, those its
lookaheads look over among them, or NIL when nothing bounds them or it cannot be
told."
  (labels ((total (nodes)
             (let ((sum 0))
               (dolist (node nodes sum)
                 (let ((most (walk node))) (if most (incf sum most) (return nil))))))
           (walk (node)
             (cond ((stringp node) (count-if (lambda (c) (find c '(#\Newline #\Return))) node))
                   ((regex-leaf-p node)
                    (let ((taken (ascii-taken node nil)))
                      (if (and taken (zerop (sbit taken 10)) (zerop (sbit taken 13))) 0 1)))
                   ((symbolp node) 0)
                   (t (case (first node)
                        ((:sequence :alternation) (total (rest node)))
                        ((:group :register :named-register :standalone) (walk (car (last node))))
                        ((:greedy-repetition :non-greedy-repetition)
                         (let ((most (third node)) (one (walk (fourth node))))
                           (cond ((null one) nil) ((zerop one) 0) (t (and most (* most one))))))
                        ((:positive-lookahead :negative-lookahead) (walk (second node)))
                        ((:positive-lookbehind :negative-lookbehind) 0)
                        (t nil))))))
    ;; a flag may have . take a line end
    (and (not (tree-has tree :flags)) (walk tree))))

(defun regex-leaf-p (node)
  "True when NODE of a cl-ppcre parse tree takes one character each time:
a character, a set, a property or a class such as \\d or \\w."
  (or (characterp node)
      (member node '(:everything :digit-class :word-char-class :whitespace-char-class
                     :non-digit-class :non-word-char-class :non-whitespace-char-class))
      (and (consp node) (member (first node) '(:char-class :inverted-char-class :property :inverted-property)))))

(defun tree-fixed-length (node)
  "The characters every match of NODE, a cl-ppcre parse tree, takes, or NIL
when that varies; lookarounds, anchors and flags take none."
  (cond ((regex-leaf-p node) 1)
        ((stringp node) (length node))
        ((symbolp node) 0)
        ((atom node) nil)
        (t (case (first node)
             (:sequence (loop for child in (rest node)
                              for length = (tree-fixed-length child)
                              unless length return nil
                              sum length))
             (:alternation (let ((lengths (mapcar #'tree-fixed-length (rest node))))
                             (and (every #'identity lengths) (apply #'= lengths) (first lengths))))
             ((:group :register :standalone) (tree-fixed-length (car (last node))))
             ;; what a filter reads varies
             (:named-register (and (not (uiop:string-prefix-p *filter-mark* (second node)))
                                   (tree-fixed-length (third node))))
             ((:greedy-repetition :non-greedy-repetition)
              (destructuring-bind (least most body) (rest node)
                (let ((length (tree-fixed-length body)))
                  (and length (eql least most) (* least length)))))
             ((:flags :positive-lookahead :negative-lookahead :positive-lookbehind :negative-lookbehind) 0)
             (:filter (third node))
             (t nil)))))

(defun looks-far-p (tree)
  "True when a lookahead of TREE, a cl-ppcre parse tree, may look over any
number of lines: tried from a great many places it reads the text as many times
\(LOOK-READING)."
  (labels ((walk (node)
             (and (consp node)
                  (or (and (member (first node) '(:positive-lookahead :negative-lookahead))
                           (null (tree-octets (second node) :most))
                           (not (eql 0 (tree-most-line-ends (second node)))))
                      (some #'walk (rest node))))))
    (walk tree)))

(defun zero-width-node-p (node)
  "True when NODE of a cl-ppcre parse tree takes no character wherever it
matches: an anchor, a word boundary, a flag or a lookaround."
  (or (member node '(:start-anchor :end-anchor :modeless-start-anchor :modeless-end-anchor
                     :modeless-end-anchor-no-newline :word-boundary :non-word-boundary :void))
      (and (consp node) (member (first node) '(:flags :positive-lookahead :negative-lookahead
                                               :positive-lookbehind :negative-lookbehind)))))

(defun repeat-to-cut (kind least most body length)
  "The repeat, KIND the first of its parse tree, of BODY, a parse tree taking
LENGTH characters each time, from LEAST to MOST times, in what notes where it
meets the end of a window cut short (WINDOW-CUT-TREE). It is repeated as
cl-ppcre repeats what has a fixed length, without calling itself each time
round, and the cut noted after it (REPEAT-READ-FILTER). With a LEAST the cut may
leave too few characters for it: then the times there is room for are taken, and
the cut noted after those (CUT-TOUCH-FILTER, ROOM-TOUCH-FILTER). So it may take nothing, which
lets a repeat before it go up to the cut."
  (let* ((one (and (regex-leaf-p body) (not (eql body #\Newline))))
         ;; tried once more without its groups, so that the pattern's keep their numbers
         (bare (labels ((bare (node)
                          (cond ((atom node) node)
                                ((member (first node) '(:register :named-register)) (bare (car (last node))))
                                (t (mapcar #'bare node)))))
                 (bare body)))
         ;; a line end the body takes may be two characters (LINE-TREE)
         (room (if (or one (eql 0 (tree-most-line-ends body))) length (* 2 length)))
         (touch (if one
                    `(:sequence :modeless-end-anchor-no-newline (:filter ,#'cut-touch-filter 0))
                    `(:filter ,(room-touch-filter room) 0)))
         (repeat `(:sequence (,kind ,least ,most ,body) (:filter ,(repeat-read-filter room) 0))))
    (cond ((zerop least) repeat)
          ((= least 1) `(:alternation ,repeat ,touch))
          (t `(:alternation ,repeat
                            (:sequence (:standalone (:greedy-repetition 0 ,(1- least) ,bare)) ,touch))))))

(defun touching-tree (tree case-fold)
  "TREE, a cl-ppcre parse tree with its case folded, made to note where any way
of matching it, whether it then matches or not, would read past the end of a
window cut short of the text (*WINDOW-CUT-TOUCHED*), as the body of a lookahead
does in WINDOW-CUT-TREE, which takes CASE-FOLD. A scan of it ends at the first
place a match no longer counts (TOUCHING-START-FILTER). Plain text a match
begins with is left first, so that the scan skips to it."
  (let* ((lead (and (consp tree) (eq (first tree) :sequence) (typep (second tree) '(or string character))
                    (second tree)))
         (rest (window-cut-tree (if lead `(:sequence ,@(cddr tree)) tree) :case-fold case-fold :touching t)))
    `(:sequence ,@(and lead (list lead))
                (:filter ,(touching-start-filter (if lead (length (string lead)) 0)) 0)
                ,rest)))

(defun window-cut-tree (tree &key case-fold (exact t) touching)
  "TREE, a cl-ppcre parse tree with its case folded, made to answer at the end
of a window cut short of the text the pattern may see (*WINDOW-CUT*) as on the
whole text, or not to match there; LINE-TREE comes after. \\z and \\Z become
filters that match at the end of that text and not at a window's
\(TEXT-END-FILTER, TEXT-END-OR-LAST-NEWLINE-FILTER). A \\b or \\B that may
stand at the cut reads the character after it (MAKE-BOUNDARY-FILTERS); one
before anything the pattern takes stands where a match begins, never at the
cut, and is left as it is. A lookahead on one character reads the character
after the cut (LEAF-AFTER-CUT-FILTER). Any other lookahead, and the lookahead
a condition asks, notes where its body meets the cut (CUT-TOUCH-FILTER): when
the body then fails, the lookahead could not be decided, and that way of
matching is given up for the window to grow (LOOKAHEAD-FAILED-FILTER).
Without EXACT, only \\z and \\Z are made so, for a scanner tried only where
nothing it takes reaches the cut (ASCII-TAKEN). With TOUCHING, all of TREE
notes where it meets the cut, as a lookahead's body does (TOUCHING-TREE).
CASE-FOLD as for COMPILE-REGEX. TREE itself when it has none of these."
  (if (not (or touching
               (tree-has tree :modeless-end-anchor :modeless-end-anchor-no-newline :word-boundary :non-word-boundary
                         :negative-lookahead :positive-lookahead)))
      tree
      (let ((named (register-numbers tree))
            ;; a character's own case cannot be read from the text where a flag sets it
            (own-case (not (tree-has tree :flags :case-insensitive-p :case-sensitive-p))))
        (labels ((touching (node)
                   ;; what the body of a lookahead takes, noting the cut where it would read past it; a
                   ;; newline, which LINE-TREE makes a carriage return and its newline too, after a carriage
                   ;; return as well
                   `(:alternation ,node (:sequence ,@(and (eql node #\Newline) '((:greedy-repetition 0 1 #\Return)))
                                                   :modeless-end-anchor-no-newline
                                                   (:filter ,#'cut-touch-filter 0))))
                 (body (node way inside)
                   ;; a lookahead's body, given up where it met the cut and failed
                   `(:alternation (:sequence (:filter ,#'look-start-filter 0) ,(walk node nil t)
                                             ,@(and (not inside) `((:filter ,#'lookahead-matched-filter 0))))
                                  (:filter ,(lookahead-failed-filter way (not inside)) 0)))
                 (guard (node inside)
                   (let ((leaf (second node)) (negative (eq (first node) :negative-lookahead)))
                     (if (and own-case (regex-leaf-p leaf) (not (member leaf '(#\Newline :everything))))
                         ;; one character: the one after the cut read where the window ends
                         (let ((at-end `(:sequence :modeless-end-anchor-no-newline
                                                   (:filter ,(leaf-after-cut-filter leaf case-fold negative) 0))))
                           (if negative
                               `(:alternation (:sequence (:negative-lookahead :modeless-end-anchor-no-newline) ,node)
                                              ,at-end)
                               `(:alternation ,node ,at-end)))
                         (list (first node) (body leaf (if negative :negative :positive) inside)))))
                 (guard-condition (node inside)
                   (destructuring-bind (test choices) (rest node)
                     (let* ((two (and (consp choices) (eq (first choices) :alternation)))
                            (yes (walk (if two (second choices) choices) nil inside))
                            (no (if two (walk (third choices) nil inside) :void))
                            (check `(:filter ,#'condition-taken-filter 0)))
                       ;; the way taken when the body failed begins by asking whether it could be decided
                       (if (eq (first test) :positive-lookahead)
                           (setf no `(:sequence ,check ,no))
                           (setf yes `(:sequence ,check ,yes)))
                       `(:branch (,(first test) ,(body (second test) :condition inside)) (:alternation ,yes ,no)))))
                 (walk (node leading inside)
                   ;; LEADING: nothing taken before NODE in a match; INSIDE: NODE is in a lookahead's body,
                   ;; :REPEAT in a repeat of a fixed length there, whose characters are left as they are
                   (cond ((eq node :modeless-end-anchor-no-newline) (list :filter #'text-end-filter 0))
                         ((eq node :modeless-end-anchor) (list :filter #'text-end-or-last-newline-filter 0))
                         ((member node '(:word-boundary :non-word-boundary))
                          (if (or (not exact) (and leading (not inside)))
                              node
                              (let ((filters (if (eq node :word-boundary)
                                                 (car **boundary-filters**)
                                                 (cdr **boundary-filters**))))
                                `(:alternation (:sequence ,node (:filter ,(car filters) 0))
                                               (:sequence :modeless-end-anchor-no-newline
                                                          (:filter ,(cdr filters) 0))))))
                         ((and (eq inside t) (stringp node))
                          (cons :sequence (map 'list #'touching node)))
                         ((and (eq inside t) (regex-leaf-p node)) (touching node))
                         ((atom node) node)
                         ((and (eq inside t) (eq (first node) :back-reference))
                          (let ((numbers (if (integerp (second node))
                                             (list (second node))
                                             (loop for (name . number) in named
                                                   when (equal name (second node)) collect number))))
                            `(:alternation ,node ,@(loop for number in numbers
                                                         collect `(:filter ,(back-reference-touch-filter number)
                                                                           0)))))
                         ((member (first node) '(:char-class :inverted-char-class :property :inverted-property
                                                 :back-reference :filter :flags))
                          node)
                         ((member (first node) '(:positive-lookahead :negative-lookahead))
                          (if exact
                              (guard node inside)
                              ;; its \z and \Z made filters all the same
                              (list (first node) (walk (second node) nil nil))))
                         ((and (eq (first node) :branch) (consp (second node))
                               (member (first (second node)) '(:positive-lookahead :negative-lookahead)))
                          (if exact
                              (guard-condition node inside)
                              (list :branch (list (first (second node)) (walk (second (second node)) nil nil))
                                    (walk (third node) nil inside))))
                         ((eq (first node) :branch)
                          (list :branch (second node) (walk (third node) nil inside)))
                         ((eq (first node) :sequence)
                          (cons :sequence
                                (loop for child in (rest node)
                                      collect (walk child leading inside)
                                      do (setf leading (and leading (zero-width-node-p child))))))
                         ((eq (first node) :alternation)
                          (cons :alternation (mapcar (lambda (child) (walk child leading inside)) (rest node))))
                         ((member (first node) '(:group :register :standalone))
                          (append (butlast node) (list (walk (car (last node)) leading inside))))
                         ((eq (first node) :named-register)
                          (list :named-register (second node) (walk (third node) leading inside)))
                         ((member (first node) '(:greedy-repetition :non-greedy-repetition))
                          (destructuring-bind (kind least most body) node
                            (let ((length (and (eq inside t) (tree-fixed-length body))))
                              (if (and length (plusp length))
                                  (repeat-to-cut kind least most (walk body nil :repeat) length)
                                  (list kind least most
                                        (if (eq inside t)
                                            `(:sequence ,(walk body nil inside) (:filter ,(repeat-read-filter 0) 0))
                                            (walk body nil inside)))))))
                         ;; a lookbehind ends where it stands, which may be the cut
                         (t (cons (first node) (mapcar (lambda (child) (walk child nil nil)) (rest node)))))))
          (walk tree t (and touching t))))))

(defun tree-octets (tree which)
  "The octets a match of TREE, a cl-ppcre parse tree, and the text it looks at
past its end take at the most when WHICH is :MOST, NIL when nothing bounds
them (a repetition with no most, a back-reference). For :LEAST, what suffices
for the shortest match, whatever its characters, what nothing bounds counted
as none. Each character counts as four, and a filter's mark (*FILTER-MARK*) as
90 characters. Complexity: O(the tree)."
  (let* ((most-p (eq which :most)) (unknown (if most-p nil 0)))
    (labels ((walk (node)
               (cond ((regex-leaf-p node) 4)
                     ((stringp node) (* 4 (length node)))
                     ;; anchors, boundaries, flags and :void take no text
                     ((symbolp node) 0)
                     (t (case (first node)
                          (:sequence (let ((total 0))
                                       (dolist (child (rest node) total)
                                         (let ((octets (walk child)))
                                           (if octets (incf total octets) (return nil))))))
                          (:alternation (let ((each (mapcar #'walk (rest node))))
                                          (and (every #'identity each) (reduce (if most-p #'max #'min) each))))
                          (:named-register
                           (cond ((filter-crosses-lines-p (second node)) unknown)
                                 ;; text a filter reads: at most a Bitcoin address's 90 characters
                                 ((uiop:string-prefix-p *filter-mark* (second node)) (* 4 90))
                                 (t (walk (car (last node))))))
                          ((:group :register :standalone) (walk (car (last node))))
                          ((:greedy-repetition :non-greedy-repetition)
                           (destructuring-bind (least most body) (rest node)
                             (let ((one (walk body)) (times (if most-p most least)))
                               (and times one (* times one)))))
                          (:positive-lookahead (walk (second node)))
                          (:negative-lookahead (if most-p (walk (second node)) 0))
                          ((:positive-lookbehind :negative-lookbehind :flags) 0)
                          ;; a filter of a known length: those standing for anchors take none
                          (:filter (let ((length (third node))) (if length (* 4 length) unknown)))
                          (t unknown))))))
      (walk tree))))

(defun tree-least-characters (tree)
  "A number of characters no match of TREE, a cl-ppcre parse tree, is shorter
than: what cannot be told of a part, as of a lookahead, a filter or a
back-reference, counts as none. Complexity: O(the tree)."
  (labels ((walk (node)
             (cond ((regex-leaf-p node) 1)
                   ((stringp node) (length node))
                   ((symbolp node) 0)
                   (t (case (first node)
                        (:sequence (reduce #'+ (rest node) :key #'walk))
                        (:alternation (if (rest node) (reduce #'min (rest node) :key #'walk) 0))
                        ((:group :register :standalone) (walk (car (last node))))
                        ((:greedy-repetition :non-greedy-repetition) (* (second node) (walk (fourth node))))
                        (t 0))))))
    (walk tree)))

(defun lookbehind-octets (tree)
  "The most octets the lookbehinds of TREE, a cl-ppcre parse tree, look back
from where they stand, a lookbehind inside one adding to it, counting four
for each character (TREE-OCTETS); 0 when it has none."
  (labels ((walk (node)
             (cond ((atom node) 0)
                   ((member (first node) '(:positive-lookbehind :negative-lookbehind))
                    (+ (or (tree-octets (second node) :most) *regex-longest-match*) (walk (second node))))
                   (t (reduce #'max (rest node) :key #'walk :initial-value 0)))))
    (walk tree)))
