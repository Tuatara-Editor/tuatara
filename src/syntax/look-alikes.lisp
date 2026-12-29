;;;; src/syntax/look-alikes.lisp --- What reads like the text searched for and is written with other characters.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A search is exact: kiwi does not find a kiwi with a Cyrillic letter, a
;;;; soft hyphen or a no-break space in it. COMPILE-LOOK-ALIKES makes of a
;;;; pattern a wider one that takes those, by changing its parse tree, and
;;;; LOOK-ALIKE-PLACES gives the places it matches where the pattern itself
;;;; does not. The table of letters is Tuatara's own, small and of characters
;;;; drawn alike in common fonts.

(in-package #:tuatara.syntax)

(defparameter *look-alike-groups*
  '("aаαɑ" "bЬ" "cсϲ" "dԁ" "eеҽ" "gɡ" "hһ" "iіıι" "jјϳ" "kкκ" "lӏӀІΙ" "mм" "nη" "oоο" "pрρ" "qԛ" "rг" "sѕ" "tтτ"
    "uυ" "vνѵ" "wԝωѡ" "xхχ" "yуγү" "AАΑ" "BВΒ" "CСϹ" "EЕΕ" "FϜ" "GԌ" "HНΗ" "IІΙӀ" "JЈͿ" "KКΚ" "MМΜ" "NΝ" "OОΟ" "PРΡ"
    "QԚ" "SЅ" "TТΤ" "VѴ" "WԜ" "XХΧ" "YУΥҮ" "ZΖ" "0ОоΟο" "3Зз" "6б"
    ;; Cyrillic and Greek without a Latin letter like them; the micro sign and mu
    "пπ" "фφ" "ГΓ" "ПΠ" "ФΦ" "ЛΛ" "єε" "µμ"
    ;; hyphens, dashes and the minus; apostrophes; quotation marks; slashes
    "-‐‑‒–—−﹣" "'‘’‛′ʼʹ´" "\"“”‟″" "/⁄∕")
  "Characters drawn alike, a string for each group: Latin, Cyrillic and Greek
letters, the digits such letters are taken for, and the hyphens, apostrophes,
quotation marks and slashes. No group holds two characters of ASCII, so that
text all of ASCII never holds a look-alike of a pattern all of ASCII. The
full-width and mathematical forms of a letter are not listed: Unicode gives
them (*WRITTEN-FORMS*).")

(defparameter *look-alike-spaces*
  (map 'string #'code-char '(#x85 #xA0 #x1680 #x2000 #x2001 #x2002 #x2003 #x2004 #x2005 #x2006 #x2007 #x2008 #x2009
                             #x200A #x2028 #x2029 #x202F #x205F #x2800 #x3000 #x3164))
  "The characters that look like a space or a wide one and are not it: the
no-break space, the spaces of a given width, the full-width one, the empty
braille pattern, the Hangul filler, and the line ends of Unicode that end no
line here (U+0085, U+2028, U+2029). A tab is not among them: it is of ASCII, as
the space is, and \\s finds both.")

(defun ranges-joined (ranges)
  "RANGES, a list of (LOW . HIGH), in order, those that touch or overlap made one."
  (let ((joined '()))
    (loop for (low . high) in (sort (copy-list ranges) #'< :key #'car)
          do (if (and joined (<= low (1+ (cdr (first joined)))))
                 (setf (first joined) (cons (car (first joined)) (max high (cdr (first joined)))))
                 (push (cons low high) joined)))
    (nreverse joined)))

(defun code-ranges (codes)
  "CODES as a list of ranges, (LOW . HIGH), in order: one for each row of them."
  (ranges-joined (loop for code in codes collect (cons code code))))

(defparameter *invisible-ranges*
  (ranges-joined
   (append (code-ranges (loop for (low . high) in tuatara.runtime:*invisible-characters*
                              append (loop for code from low to high
                                           unless (find (code-char code) *look-alike-spaces*) collect code)))
           '((#x034F . #x034F) (#x180B . #x180F) (#x2060 . #x206F) (#xFE00 . #xFE0F) (#xFFF0 . #xFFFB)
             (#x1BCA0 . #x1BCA3) (#xE0000 . #xE0FFF))))
  "The code ranges of the characters that draw nothing inside a word: those
shown as their codes (TUATARA.RUNTIME:*INVISIBLE-CHARACTERS*), and the others
Unicode has a program draw nothing for (Default_Ignorable_Code_Point), as the
variation selectors and the grapheme joiner. Those that look like a space are
not among them.")

(defparameter *mark-ranges*
  '((#x0300 . #x034E) (#x0350 . #x036F) (#x1AB0 . #x1AFF) (#x1DC0 . #x1DFF) (#x20D0 . #x20FF) (#xFE20 . #xFE2F))
  "The code ranges of the marks of any alphabet that combine with the letter
before them.")

(defparameter *look-alike-range-most* 2000
  "The most characters of a set's range whose letters with marks are looked for
written as a letter and its marks.")

(defparameter *look-alike-table*
  (let ((table (make-hash-table :test 'eql)))
    (dolist (group *look-alike-groups* table)
      (loop for char across group
            do (setf (gethash char table) (union (coerce group 'list) (gethash char table))))))
  "Each character of *LOOK-ALIKE-GROUPS* to the list of those drawn like it,
itself among them.")

(defparameter *look-alike-forms*
  (let ((forms (make-hash-table :test 'eql)) (joined '()))
    (loop for (low . high) in '((#xFF01 . #xFF5E) (#x1D400 . #x1D7FF) (#x2100 . #x214F) (#x2160 . #x217F)
                                (#x2024 . #x2026) (#x0132 . #x0133) (#x01C4 . #x01CC) (#x01F1 . #x01F3)
                                (#xFB00 . #xFB06))
          do (loop for code from low to high
                   for char = (code-char code)
                   for plain = (sb-unicode:normalize-string (string char) :nfkd)
                   do (cond ((string= plain (string char)))
                            ((= (length plain) 1) (push char (gethash (char plain 0) forms)))
                            (t (push (cons char plain) joined)))))
    (cons forms (append '((#\ß . "ss") (#\β . "ss") (#\ẞ . "SS") (#\œ . "oe") (#\Œ . "OE") (#\æ . "ae") (#\Æ . "AE"))
                        (nreverse joined))))
  "What Unicode has as another form of plain characters (its compatibility
decompositions): the table of *WRITTEN-FORMS* and the list of
*JOINED-LETTERS*.")

(defparameter *written-forms* (car *look-alike-forms*)
  "Each plain character to the list of its other forms: full-width, bold, italic
and the like in mathematics, a Roman numeral that is one letter.")

(defparameter *joined-letters* (cdr *look-alike-forms*)
  "The characters that stand for two letters or more, each with those: the
ligature of f and i, ß and the beta drawn like it, œ, æ, the ellipsis.")

(defparameter *joined-letters-most* (reduce #'max *joined-letters* :key (lambda (joined) (length (cdr joined))))
  "The most letters that one of *JOINED-LETTERS* stands for.")

(defparameter *plain-forms*
  (let ((plain (make-hash-table :test 'eql)))
    (maphash (lambda (char forms) (dolist (form forms) (setf (gethash form plain) char))) *written-forms*)
    plain)
  "Each character of *WRITTEN-FORMS* to the plain one it is a form of.")

(sb-ext:defglobal **composed** nil
  "What each string of a letter and its marks, decomposed, is written as in one
character, a list, once asked for (COMPOSED-FORMS), and as a second item the
code ranges of what may follow a letter there (MARK-RANGES).")

(defun invisible-char-p (char)
  "True when CHAR draws nothing inside a word (*INVISIBLE-RANGES*)."
  (and (tuatara.runtime:in-ranges-p (char-code char) *invisible-ranges*) t))

(defun mark-char-p (char)
  "True when CHAR combines with the letter before it."
  (tuatara.runtime:mark-code-p (char-code char)))

(defun plain-form (char)
  "The plain character CHAR is another form of, as k for the full-width one; CHAR
itself for any other."
  (gethash char *plain-forms* char))

(defun decomposed (string)
  "STRING with each letter with marks written as the letter and its marks, in
Unicode's order (normalization form D)."
  (sb-unicode:normalize-string string :nfd))

(defun composed-tables ()
  "The table of COMPOSED-FORMS and the ranges of MARK-RANGES, a list of the two,
made the first time in some tenths of a second."
  (or **composed**
      (setf **composed**
            (let ((table (make-hash-table :test 'equal)) (after (make-hash-table)))
              ;; no Han characters or Hangul syllables: these are composed by rule
              (loop for code from #xC0 to #x1D1FF
                    for char = (code-char code)
                    unless (or (<= #x3400 code #x9FFF) (<= #xAC00 code #xD7A3) (<= #xD800 code #xF8FF)
                               (<= #x13000 code #x1CFFF))
                      do (let ((parts (decomposed (string char))))
                           (unless (string= parts (string char))
                             (push char (gethash parts table))
                             (loop for i from 1 below (length parts)
                                   do (setf (gethash (char-code (char parts i)) after) t)))))
              (list table
                    ;; the vowels and last consonants of a Hangul syllable too
                    (ranges-joined (append '((#x1161 . #x11FF)) *mark-ranges*
                                           (code-ranges (alexandria:hash-table-keys after)))))))))

(defun composed-forms (string)
  "The characters each of which is STRING, a letter and its marks decomposed, or
one character, written in another way: é for e and its accent, the Kelvin sign
for K."
  (gethash string (first (composed-tables))))

(defun mark-ranges ()
  "The code ranges of the characters that a letter written in its parts may have
after the first: marks, vowel signs, the parts of a Hangul syllable."
  (second (composed-tables)))

(defun look-alikes (char fold)
  "The characters drawn like CHAR, itself first, their full-width and
mathematical forms among them; with FOLD, like either case of it. A space's are
*LOOK-ALIKE-SPACES*."
  (if (or (char= char #\Space) (find char *look-alike-spaces*))
      (remove-duplicates (list* char #\Space (coerce *look-alike-spaces* 'list)) :from-end t)
      (let ((all '()) (plain (plain-form char)))
        (dolist (one (if fold (list plain (char-upcase plain) (char-downcase plain)) (list plain)))
          (dolist (other (cons one (gethash one *look-alike-table*)))
            (pushnew other all)
            (dolist (form (gethash other *written-forms*)) (pushnew form all))))
        (cons char (remove char all)))))

(defun range-items (ranges)
  "RANGES of codes as the items of a parse tree's set."
  (loop for (low . high) in ranges collect (list :range (code-char low) (code-char high))))

(defun invisibles-tree (first)
  "The parse tree of any number of invisible characters. With FIRST, for where a
match may begin or anything may stand before, they are taken from the first of
them on alone, so that a long row of them is read once, not from each of them."
  (let ((set (cons :char-class (range-items *invisible-ranges*))))
    (if first
        `(:greedy-repetition 0 1 (:sequence (:negative-lookbehind ,set) (:greedy-repetition 1 nil ,set)))
        `(:greedy-repetition 0 nil ,set))))

(defun unseen-row-tree (ranges)
  "The parse tree of a row of characters in RANGES, a list as *INVISIBLE-RANGES*
is, taken whole or not at all."
  `(:standalone (:greedy-repetition 1 nil (:char-class ,@(range-items ranges)))))

(defun leaf-matches-p (leaf char)
  "True when LEAF of a parse tree, which takes one character (REGEX-LEAF-P),
takes CHAR, in either case."
  (cond ((eq leaf :everything) (not (find char '(#\Newline #\Return))))
        ((and (consp leaf) (eq (first leaf) :char-class)) (class-matches-p (rest leaf) nil char))
        ((and (consp leaf) (eq (first leaf) :inverted-char-class)) (class-matches-p (rest leaf) t char))
        (t (class-matches-p (list leaf) nil char))))

(defun leaf-invisibles (leaf)
  "The code ranges of the invisible characters LEAF of a parse tree takes, NIL for
none; as a second value, true when it takes them all."
  (flet ((takes-p (code) (leaf-matches-p leaf (code-char code))))
    (let ((taken (loop for (low . high) in *invisible-ranges*
                       append (if (< (- high low) 256)
                                  (code-ranges (loop for code from low to high when (takes-p code) collect code))
                                  ;; the long row of tags and what is kept for more of them, by its ends
                                  (and (takes-p low) (takes-p high) (list (cons low high)))))))
      (values taken (equal taken *invisible-ranges*)))))

(defun leaf-without (leaf ranges newlines)
  "The parse tree of one character that LEAF takes and that is not in RANGES.
With NEWLINES the pattern may have the dot take a line's end."
  (let ((items (range-items ranges)))
    (cond ((and (eq leaf :everything) (not newlines)) `(:inverted-char-class #\Newline #\Return ,@items))
          ((and (consp leaf) (eq (first leaf) :inverted-char-class)) (append leaf items))
          ((and (consp leaf) (eq (first leaf) :inverted-property))
           `(:inverted-char-class (:property ,(second leaf)) ,@items))
          (t (let ((turned (assoc leaf '((:non-digit-class . :digit-class) (:non-word-char-class . :word-char-class)
                                         (:non-whitespace-char-class . :whitespace-char-class)))))
               (if turned
                   `(:inverted-char-class ,(cdr turned) ,@items)
                   `(:sequence (:negative-lookahead (:char-class ,@items)) ,leaf)))))))

(defun sequence-tree (&rest parts)
  "The parse tree of PARTS one after another, those that are NIL left out."
  (let ((parts (remove nil parts)))
    (if (rest parts) (cons :sequence parts) (first parts))))

(defun either-tree (trees)
  "The parse tree that matches what one of TREES does, tried in order; those that
begin alike have that part once, so that it is not tried again for each."
  (labels ((elements (tree)
             ;; TREE as the parts it is a row of
             (cond ((eq tree :void) '())
                   ((and (consp tree) (eq (first tree) :sequence)) (mapcan #'elements (rest tree)))
                   (t (list tree))))
           (row (elements) (if elements (apply #'sequence-tree elements) :void))
           (either (rows)
             (let ((shared '()) (groups '()))
               ;; what all begin with is passed in a loop: thousands of letters, one call for each, overran the stack
               (loop while (and (rest rows) (first rows)
                                (every (lambda (row) (and row (equal (first row) (first (first rows))))) (rest rows)))
                     do (push (first (first rows)) shared)
                        (setf rows (mapcar #'rest rows)))
               (dolist (row rows)
                 (let ((group (and row (find-if (lambda (group) (equal (first (first group)) (first row)))
                                                groups))))
                   (if group (nconc group (list row)) (push (list row) groups))))
               (let* ((trees (loop for group in (nreverse groups)
                                   collect (if (rest group) (either group) (row (first group)))))
                      (tree (if (rest trees) (cons :alternation trees) (first trees))))
                 (if shared (apply #'sequence-tree (nreconc shared (list tree))) tree)))))
    (either (mapcar #'elements trees))))

(defun letter-tree (string fold)
  "The parse tree of STRING, one letter and the marks on it, taking in every way
of writing it: a letter drawn like it (LOOK-ALIKES), the marks each a character
of its own or in one with the letter, invisible characters between them."
  (let* ((parts (decomposed string)) (base (char parts 0)) (marks (subseq parts 1)) (between (invisibles-tree nil)))
    (flet ((one-of (chars)
             (let ((chars (remove-duplicates chars)))
               (if (rest chars) (cons :char-class chars) (first chars))))
           (apart (marks) (loop for mark across marks append (list between mark))))
      (cond ((not (every #'mark-char-p marks))
             ;; a Hangul syllable: as it is, in one, or in its parts
             (list :alternation string (sb-unicode:normalize-string string :nfc)
                   (apply #'sequence-tree base (apart marks))))
            (t
             (let ((bases (look-alikes base fold)) (ways '()))
               (dolist (order (mark-orders base marks))
                 (loop for taken from (length order) downto 0
                       for forms = (append (and (zerop taken) bases)
                                           (loop for base in bases
                                                 append (composed-forms
                                                         (decomposed (concatenate 'string (string base)
                                                                                  (subseq order 0 taken))))))
                       when forms
                         do (pushnew (apply #'sequence-tree (one-of forms) (apart (subseq order taken))) ways
                                     :test #'equal)))
               (if (rest ways) (cons :alternation (nreverse ways)) (first ways))))))))

(defun mark-orders (base marks)
  "The orders MARKS, a string, may stand in after BASE and mean the same, as
strings; their own alone when there are more than three."
  (let ((orders '()))
    (if (<= 2 (length marks) 3)
        (map-permutations (lambda (order)
                            (let ((order (coerce order 'string)))
                              (when (string= (decomposed (concatenate 'string (string base) order))
                                             (concatenate 'string (string base) marks))
                                (pushnew order orders :test #'string=))))
                          marks)
        (push marks orders))
    orders))

(defun letters-of (string)
  "STRING as a list of strings, a letter and the marks after it each; the parts
of a Hangul syllable are one."
  (let ((letters '()) (start 0))
    (loop for i from 1 to (length string)
          when (or (= i (length string))
                   (not (let ((char (char string i)))
                          (or (mark-char-p char)
                              (and (<= #x1161 (char-code char) #x11FF)
                                   (<= #x1100 (char-code (char string (1- i))) #x11FF))))))
            do (push (subseq string start i) letters)
               (setf start i))
    (nreverse letters)))

(defun leaf-takes-p (leaf char fold)
  "True when LEAF of a parse tree takes CHAR, a letter of the pattern in either
case with FOLD."
  (if (and (characterp leaf) (not fold)) (char= leaf char) (leaf-matches-p leaf char)))

(defun joined-at (letters fold)
  "The characters that stand for the first letters of LETTERS, a list of strings,
each with how many it stands for; with FOLD in either case."
  (loop for (char . plain) in *joined-letters*
        when (loop for part across plain
                   for (letter . more) on letters
                   for count from 1
                   always (and (= (length letter) 1)
                               (funcall (if fold #'char-equal #'char=) part (char letter 0)))
                   finally (return (>= count (length plain))))
          collect (cons char (length plain))))

(defun weigher ()
  "A function of a parse tree that returns it, weighed together with those given
before: the first that makes them too large is refused (CHECK-PATTERN-WEIGHT), so
that no more is made of a pattern far too large."
  (let ((weight 0))
    (lambda (tree)
      (setf weight (nth-value 1 (check-pattern-weight tree weight)))
      tree)))

(defun letters-tree (letters fold first said room-p)
  "The parse tree of LETTERS, strings of a letter and its marks each, one after
another in every way of writing them (LETTER-TREE), invisible characters between
them, and those one character can stand for so written too (*JOINED-LETTERS*),
all that stand for the same ones as one set, as long as ROOM-P, called with how
many letters and sets the ways of writing a few of them take, answers true; SAID
is called with each such character that is not looked for. FIRST as
INVISIBLES-TREE has it. Refused as soon as it is too large (WEIGHER)."
  (let ((letters (coerce letters 'vector)) (parts '()) (at 0) (weighed (weigher)) (between (invisibles-tree nil))
        (made (make-hash-table :test 'equal)))
    (labels ((joined (i)
               (joined-at (coerce (subseq letters i (min (+ i *joined-letters-most*) (length letters))) 'list) fold))
             (joined-sets (i end)
               ;; what stands for the letters from I on that end by END: (SET . HOW MANY)
               (let ((sets '()))
                 (loop for (char . count) in (joined i)
                       for known = (assoc count sets)
                       do (cond ((> (+ i count) end))
                                (known (push char (cdr known)))
                                (t (push (list count char) sets))))
                 (loop for (count . chars) in sets
                       collect (cons (if (rest chars) (cons :char-class chars) (first chars)) count))))
             (gap (i) (if (and first (zerop i)) (invisibles-tree t) between))
             (one (letter)
               (or (gethash letter made) (setf (gethash letter made) (letter-tree letter fold))))
             (ways (i end)
               ;; each way to write the letters from I below END, a list of trees each
               (if (= i end)
                   (list '())
                   (append (loop with one = (one (aref letters i))
                                 for rest in (ways (1+ i) end) collect (list* (gap i) one rest))
                           (loop for (set . count) in (joined-sets i end)
                                 append (loop for rest in (ways (+ i count) end)
                                              collect (list* (gap i) set rest)))))))
      (loop while (< at (length letters))
            do (tuatara.runtime:job-check-stop)
               (let ((end (1+ at)))
                 (loop for i from at
                       while (and (< i end) (< (- end at) 8))
                       do (loop for (nil . count) in (joined i) do (setf end (max end (+ i count)))))
                 (loop for i from at below end
                       do (loop for (char . count) in (joined i)
                                when (> (+ i count) end) do (funcall said char)))
                 (let ((ways (ways at end)))
                   (unless (or (null (rest ways)) (funcall room-p (reduce #'+ ways :key #'length)))
                     ;; the first way writes each letter by itself
                     (setf ways (list (first ways)))
                     (loop for i from at below end do (loop for (char) in (joined i) do (funcall said char))))
                   (let ((trees (mapcar (lambda (way) (apply #'sequence-tree way)) ways)))
                     (push (funcall weighed (if (rest trees) (cons :alternation trees) (first trees))) parts)))
                 (setf at end))))
    (if parts (apply #'sequence-tree (nreverse parts)) :void)))

(defun joined-across (tree fold named)
  "The characters that stand for two letters or more which may come from two parts
of TREE, a parse tree, or from one that is counted, where they are not looked
for as one. NAMED is what NAMED-TREES gives, whose insides do not count."
  (let ((found '()))
    (labels ((ends (node last)
               ;; the leaves a match of NODE may begin with, or with LAST end with
               (cond ((stringp node)
                      (if (string= node "") '() (list (char node (if last (1- (length node)) 0)))))
                     ((regex-leaf-p node) (list node))
                     ((or (atom node) (assoc node named :test #'equal)) '())
                     (t (case (first node)
                          (:sequence (loop for child in (if last (reverse (rest node)) (rest node))
                                           append (ends child last)
                                           until (plusp (tree-least-characters child))))
                          (:alternation (loop for child in (rest node) append (ends child last)))
                          ;; what comes after is looked at there
                          (:positive-lookahead (and (not last) (ends (second node) nil)))
                          ((:group :register :standalone :named-register :greedy-repetition :non-greedy-repetition)
                           (ends (car (last node)) last))
                          (t '())))))
             (meet (before after)
               (loop for (char . plain) in *joined-letters*
                     when (flet ((takes-p (leaves i)
                                   (some (lambda (leaf) (leaf-takes-p leaf (char plain i) fold)) leaves)))
                            (loop for i from 1 below (length plain)
                                    thereis (and (takes-p before (1- i)) (takes-p after i))))
                       do (pushnew char found)))
             (walk (node)
               (when (and (consp node) (not (regex-leaf-p node)) (not (assoc node named :test #'equal)))
                 (case (first node)
                   (:sequence
                    (loop for (one . after) on (rest node)
                          do (loop for next in after
                                   do (meet (ends one t) (ends next nil))
                                   until (plusp (tree-least-characters next))))
                    (mapc #'walk (rest node)))
                   ((:greedy-repetition :non-greedy-repetition)
                    (destructuring-bind (least most body) (rest node)
                      (unless (or (eql most 1) (and (regex-leaf-p body) (null most) (<= least 1)))
                        (meet (ends body t) (ends body nil)))
                      (walk body)))
                   ((:back-reference :negative-lookahead :positive-lookbehind :negative-lookbehind) nil)
                   (t (mapc #'walk (rest node)))))))
      (walk tree)
      found)))

(defun joined-parts (start)
  "The parts of the letters that each of *JOINED-LETTERS* stands for which a match
may take while the rest lies outside it: with START the first of them, else the
last; a list of (LETTERS . CHARACTERS)."
  (let ((parts '()))
    (loop for (char . plain) in *joined-letters*
          do (loop for i from 1 below (length plain)
                   for part = (if start (subseq plain 0 i) (subseq plain i))
                   for known = (assoc part parts :test #'string=)
                   do (if known (push char (cdr known)) (push (list part char) parts))))
    parts))

(defparameter *joined-starts* (joined-parts t)
  "What a match may end with inside a character for two letters (JOINED-PARTS).")

(defparameter *joined-ends* (joined-parts nil)
  "What a match may begin with inside a character for two letters (JOINED-PARTS).")

(defun empty-inside-p (tree)
  "True when TREE, a parse tree, matches the empty text between two letters of a word."
  (cond ((stringp tree) (string= tree ""))
        ((atom tree) (member tree '(:void :non-word-boundary)))
        (t (case (first tree)
             (:flags t)
             (:sequence (every #'empty-inside-p (rest tree)))
             (:alternation (some #'empty-inside-p (rest tree)))
             ((:group :register :standalone :positive-lookahead) (empty-inside-p (car (last tree))))
             ((:greedy-repetition :non-greedy-repetition) (or (zerop (second tree)) (empty-inside-p (fourth tree))))
             (t nil)))))

(defun tree-rests (tree letters last fold named)
  "Parse trees of what may follow LETTERS, a string, in a match of TREE that
begins with them; with LAST, of what may stand before them in one that ends with
them. FOLD as LEAF-TAKES-P has it; NAMED is what NAMED-TREES gives, into which
no letter is followed."
  (labels ((beside (rest others)
             ;; REST where a child of a sequence was, OTHERS the children after it, or before it from the last on
             (let ((parts (remove :void (if last (append (reverse others) (list rest)) (cons rest others)))))
               (if parts (apply #'sequence-tree parts) :void)))
           (rests (node char tail)
             ;; TAIL when what follows NODE may be nothing: a lazy repeat takes no more there than it has to
             (cond ((stringp node)
                    (let ((end (length node)))
                      (cond ((zerop end) '())
                            ((not (leaf-takes-p (char node (if last (1- end) 0)) char fold)) '())
                            (t (list (if last (subseq node 0 (1- end)) (subseq node 1)))))))
                   ((regex-leaf-p node) (and (leaf-takes-p node char fold) (list :void)))
                   ((or (atom node) (assoc node named :test #'equal)) '())
                   (t (tuatara.runtime:job-check-stop)
                      (case (first node)
                        (:sequence
                         (loop with flags = '()
                               for (child . others) on (if last (reverse (rest node)) (rest node))
                               append (loop for rest in (rests child char
                                                               (and tail (or last (every #'empty-inside-p others))))
                                            collect (let ((beside (beside rest others)))
                                                      (if flags `(:sequence ,@(reverse flags) ,beside) beside)))
                               while (empty-inside-p child)
                               do (when (and (not last) (consp child) (eq (first child) :flags)) (push child flags))))
                        (:alternation (loop for child in (rest node) append (rests child char tail)))
                        ((:group :register :standalone)
                         (loop for rest in (rests (car (last node)) char tail)
                               collect (append (butlast node) (list rest))))
                        ((:greedy-repetition :non-greedy-repetition)
                         (destructuring-bind (how least most body) node
                           (when (and tail (eq how :non-greedy-repetition)) (setf most least))
                           (and (not (eql most 0))
                                (loop with more = (if (eql most 1)
                                                      '()
                                                      `((,how ,(max 0 (1- least)) ,(and most (1- most)) ,body)))
                                      for rest in (rests body char tail)
                                      collect (beside rest more)))))
                        (t '()))))))
    (let ((trees (list tree)))
      (loop for char across (if last (reverse letters) letters)
            do (setf trees (loop for one in trees append (rests one char t))))
      (remove-duplicates trees :test #'equal))))

(defun joined-cuts (tree last fold named)
  "What of TREE, a parse tree, is left where a match begins, or with LAST ends,
inside a character for two letters: a list of (REST . CHARACTERS), REST a parse
tree of the match less the letters in that character, any of CHARACTERS, those
TREE itself takes there left out. FOLD and NAMED as TREE-RESTS has them."
  (let ((cuts '()))
    (loop for (letters . chars) in (if last *joined-starts* *joined-ends*)
          do (dolist (rest (tree-rests tree letters last fold named))
               (let ((known (assoc rest cuts :test #'equal))
                     (chars (remove-if (lambda (char)
                                         (member rest (tree-rests tree (string char) last fold named) :test #'equal))
                                       chars)))
                 (cond (known (setf (cdr known) (union (cdr known) chars)))
                       (chars (push (cons rest chars) cuts))))))
    cuts))

(defun never-empty-tree (tree named &aux (parts 0))
  "TREE, a parse tree, matching what it does, in the same order, but never the
empty text; NIL when it matches nothing else, when that cannot be told, as where
it has a back-reference, or when more than sixteen parts of it, those inside
others too, may match nothing. NAMED is what NAMED-TREES gives, whose insides are
not looked into. For a tree without lazy repeats."
  (labels ((never-empty (node)
             (cond ((assoc node named :test #'equal) (give-up))
                   ((plusp (tree-least-characters node)) node)
                   ((atom node) nil)
                   ;; the ways grow with the square of the parts, in a row or one inside another
                   ((> (incf parts) 16) (give-up))
                   (t (case (first node)
                        (:sequence
                         ;; one of the parts takes something, those before it what they may: a way for each part
                         (either (loop for (part . later) on (rest node)
                                       for some = (never-empty part)
                                       when some collect `(:sequence ,@before ,some ,@later)
                                         collect part into before)))
                        (:alternation
                         ;; no way is tried after one that may match nothing, unless that asks for something there
                         (either (loop for (way . later) on (rest node)
                                       for some = (never-empty way)
                                       when some collect some
                                         until (cond ((plusp (tree-least-characters way)) nil)
                                                     ((and later (asks-p way)) (give-up))
                                                     (t t)))))
                        ((:group :register :standalone)
                         (let ((some (never-empty (car (last node)))))
                           (and some (append (butlast node) (list some)))))
                        (:greedy-repetition
                         (destructuring-bind (how least most body) node
                           (let ((some (and (not (eql most 0)) (never-empty body))))
                             (cond ((null some) nil)
                                   ((eq some body) (list how 1 most body))
                                   ;; the first of two may match nothing where only that holds
                                   ((and (> least 1) (asks-p body)) (give-up))
                                   ((eql most 1) some)
                                   ;; not SOME from one time on: a scanner has that twice, and all inside it
                                   (t `(:sequence ,some (,how ,(max 0 (1- least)) ,(and most (1- most)) ,body)))))))
                        ((:positive-lookahead :negative-lookahead :positive-lookbehind :negative-lookbehind :flags)
                         nil)
                        (t (give-up))))))
           (asks-p (node)
             ;; true when NODE looks at what is around it: an anchor, a look ahead or behind
             (cond ((or (regex-leaf-p node) (stringp node) (eq node :void)) nil)
                   ((atom node) t)
                   (t (case (first node)
                        ((:sequence :alternation) (some #'asks-p (rest node)))
                        ((:group :register :standalone :greedy-repetition) (asks-p (car (last node))))
                        (t t)))))
           (either (trees) (if (rest trees) (cons :alternation trees) (first trees)))
           (give-up () (return-from never-empty-tree nil)))
    (if (tree-has tree :back-reference) (give-up) (never-empty tree))))

(defun trees-with-cut-ones (tree fold named wide)
  "Parse trees of all that looks like a match of TREE, a parse tree, to be tried in
order: what WIDE, a function that makes of a tree what looks like it, gives, and
the matches that begin or end inside a character standing for two letters or
more, as if on the ligature of two f and i before it, which take that character
whole. Where a match may stop before such a character or go on into it, as that of
kiwis? before ß, it goes on. FOLD and NAMED as TREE-RESTS has them."
  (labels ((ways (tree starts)
             ;; TREE made wider, and cut at its start, as STARTS has it, or at its end; the latter begin as the
             ;; whole does, and stand beside it for EITHER-TREE
             (let* ((ends (joined-cuts tree t fold named)) (whole (funcall wide tree))
                    ;; one that takes nothing would leave the cut ones untried; a lazy repeat asks for that first
                    (some (if (tree-has tree :non-greedy-repetition) tree (never-empty-tree tree named)))
                    (chars (reduce #'union (append starts ends) :key #'rest :initial-value '()))
                    (cut (append (loop for (rest . chars) in starts
                                       append (loop for more in (ways rest '())
                                                    collect (sequence-tree (cons :char-class chars) more)))
                                 (loop for (rest . chars) in ends
                                       collect (sequence-tree (funcall wide rest) (invisibles-tree nil)
                                                              (cons :char-class chars))))))
               (if (or (null chars) (tree-fixed-length tree))
                   (cons whole cut)
                   `((:sequence (:standalone ,(if (or (null some) (eq some tree)) whole (funcall wide some)))
                                (:negative-lookahead ,(sequence-tree (invisibles-tree nil) (cons :char-class chars))))
                     ,@cut ,whole))))
           (within ()
             ;; between the first and the last letter of one of three or more
             (loop for (char . plain) in *joined-letters*
                   when (loop for from from 1 below (1- (length plain))
                                thereis (loop for to from (1+ from) below (length plain)
                                                thereis (some #'empty-inside-p
                                                              (tree-rests tree (subseq plain from to) nil fold named))))
                     collect char)))
    (append (ways tree (joined-cuts tree nil fold named))
            (let ((chars (within))) (and chars (list (cons :char-class chars)))))))

(defun set-tree (leaf fold said digits run)
  "LEAF, a set or a class of characters that is not turned round, taking in the
characters that look like its members; and as a second value parse trees of its
letters with marks, written apart. SAID is called with words for what is not
looked for, and DIGITS, a function of none, when LEAF takes a digit: true when it
answers so takes in the letters drawn like digits. With RUN, for a set taken any
number of times, one character for two letters of the set is taken in too."
  (let* ((given (and (consp leaf) (eq (first leaf) :char-class)))
         (items (if given (rest leaf) (list leaf))) (more '()) (written '()))
    (labels ((add (char) (unless (class-matches-p items nil char) (pushnew char more)))
             (add-forms (char) (mapc #'add (gethash char *written-forms*)))
             (write-apart (char)
               (when (and (char> char #\~) (> (length (decomposed (string char))) 1))
                 (pushnew (letter-tree (string char) fold) written :test #'equal)))
             (add-digit (digit)
               (add-forms digit)
               (when (gethash digit *look-alike-table*)
                 (when (funcall digits)
                   (dolist (other (gethash digit *look-alike-table*)) (add other) (add-forms other))))))
      (dolist (item items)
        (cond ((characterp item)
               (mapc #'add (look-alikes item fold))
               (write-apart item))
              ((eq item :whitespace-char-class) (map nil #'add *look-alike-spaces*))
              ((eq item :digit-class) (loop for digit across "0123456789" do (add-digit digit)))
              ((and (consp item) (eq (first item) :range))
               (destructuring-bind (low high) (rest item)
                 (flet ((in-p (char)
                          (or (char<= low char high)
                              (and fold (or (char<= low (char-upcase char) high)
                                            (char<= low (char-downcase char) high))))))
                   (when (in-p #\Space) (map nil #'add *look-alike-spaces*))
                   (loop for code from 33 to 126
                         for char = (code-char code)
                         when (in-p char) do (if (digit-char-p char) (add-digit char) (add-forms char)))
                   (maphash (lambda (char others)
                              (when (and (in-p char) (not (digit-char-p char)))
                                (dolist (other others)
                                  (unless (digit-char-p other)
                                    (add other)
                                    (add-forms other)))))
                            *look-alike-table*)
                   (when (char> high #\~)
                     (if (> (- (char-code high) (char-code low)) *look-alike-range-most*)
                         (funcall said "the letters with accents of a wide range")
                         (loop for code from (char-code low) to (char-code high)
                               do (write-apart (code-char code))))))))
              ((and (consp item) (member (first item) '(:property :inverted-property)))
               (funcall said "the letters like those of a property (\\p{…})"))))
      (when run
        (loop for (char . plain) in *joined-letters*
              when (every (lambda (letter) (class-matches-p items nil letter)) plain) do (add char))))
    (values (if (or more given)
                (cons :char-class (append items (range-items (code-ranges (mapcar #'char-code more)))))
                leaf)
            (nreverse written))))

(defun named-trees (regex)
  "The parse tree of each named pattern in REGEX ([[:email:]]), as it stands in
that of the whole, with how it is written."
  (loop for i from 0 below (length regex)
        append (multiple-value-bind (after pattern) (named-piece-at regex i)
                 (and after
                      (loop for form in '("(?:~a)" "(?:(?-x)~a)")
                            collect (cons (engine-tree (format nil form pattern))
                                          (subseq regex i after)))))))

(defun literal-tree (string fold first said room-p)
  "The parse tree of STRING, text that stands for itself in a pattern, made to
match what looks like it (LETTERS-TREE, which takes the rest): its invisible
characters left out, one that stands for two letters written as those."
  (let ((plain (with-output-to-string (out)
                 (loop for char across (remove-if #'invisible-char-p string)
                       do (write-string (or (cdr (assoc char *joined-letters*)) (string char)) out)))))
    (if (string= plain "") :void (letters-tree (letters-of plain) fold first said room-p))))

(defun joined-rows (char fold)
  "The characters that stand for CHAR two times or more, as ß for ss; with FOLD in
either case."
  (loop with same = (if fold #'char-equal #'char=)
        for (joined . plain) in *joined-letters*
        when (every (lambda (one) (funcall same one char)) plain) collect joined))

(defun unseen-leaf-p (node)
  "True when NODE of a parse tree is an invisible character, or a set of them."
  (or (and (characterp node) (invisible-char-p node))
      (and (consp node) (eq (first node) :char-class)
           (every (lambda (item) (and (characterp item) (invisible-char-p item))) (rest node)))))

(defun endless-tree-p (node)
  "True when NODE of a parse tree is repeated without end and takes every
invisible character itself, as .* does."
  (and (consp node) (member (first node) '(:greedy-repetition :non-greedy-repetition))
       (null (third node)) (regex-leaf-p (fourth node)) (not (unseen-leaf-p (fourth node)))
       (nth-value 1 (leaf-invisibles (fourth node)))))

(defun wide-leaf (leaf first fold said digits newlines run)
  "The parse tree of LEAF, a dot, a set or a class, taking one character that is
seen: one LEAF takes or one that looks like it, the invisible ones before it and
the marks after; and as a second value the ranges of the invisible characters LEAF
takes.
FIRST as INVISIBLES-TREE has it, NEWLINES as LEAF-WITHOUT, the rest as SET-TREE."
  (multiple-value-bind (set written)
      (if (or (eq leaf :everything)
              (and (atom leaf) (search "NON-" (symbol-name leaf)))
              (and (consp leaf) (member (first leaf) '(:inverted-char-class :inverted-property))))
          (values leaf '())
          (set-tree leaf fold said digits run))
    (let* ((marks (and (leaf-matches-p set (code-char #xE9)) (leaf-matches-p set #\e) (mark-ranges)))
           (unseen (leaf-invisibles set))
           (seen (if (or unseen (and marks (leaf-matches-p set (code-char #x301))))
                     (leaf-without set (append (and unseen *invisible-ranges*) marks) newlines)
                     set))
           (one (sequence-tree
                 seen
                 (and marks `(:greedy-repetition 0 nil (:sequence ,(invisibles-tree nil)
                                                                  (:char-class ,@(range-items marks))))))))
      (values (sequence-tree (invisibles-tree first) (if written (list* :alternation one written) one))
              unseen))))

(defparameter *look-alike-alone-most* 8
  "The most dots and other sets of a pattern, each taken once, that also take a
row of invisible characters and nothing more: each doubles the ways to try.")

(defparameter *look-alike-ways-most* 2000
  "The most letters written for a pattern where a few in a row can be written in
several ways, as one character may stand for two of them: a long row of s, each
two of which may be ß, would take memory without end. Past it each letter is
looked for by itself. They may weigh two thirds of what a pattern may
\(CHECK-PATTERN-WEIGHT), so that there is room for the rest.")

(defun joined-strings (trees)
  "TREES, the parse trees of a sequence, with letters side by side as one string."
  (let ((out '()))
    (dolist (tree trees (nreverse out))
      (if (and (typep tree '(or character string)) (typep (first out) '(or character string)))
          (setf (first out) (concatenate 'string (string (first out)) (string tree)))
          (push tree out)))))

(defun before-no-mark (tree)
  "TREE, a parse tree, matching only where no combining mark comes next."
  (if (eq tree :void)
      tree
      `(:sequence ,tree (:negative-lookahead (:char-class ,@(range-items (mark-ranges)))))))

(define-record (passed-row (:copier nil) (:predicate nil))
  "The last row of characters that draw nothing and of marks which \\b was asked
within, for the next place of the row not to go through all of it again."
  (text nil :documentation "The text scanned, a window of a rope.")
  (from 0 :type fixnum :documentation "The octet of the rope where that window begins.")
  (to 0 :type fixnum :documentation "The octet of the rope where that window ends.")
  (start 0 :type fixnum :documentation "Where in the text the row begins.")
  (end 0 :type fixnum :documentation "Where in the text the row ends.")
  (edge nil :documentation "True when a word begins or ends at the row."))

(defvar *passed-row* nil
  "The PASSED-ROW of the scan under way (SCAN-LOOK-ALIKES), or NIL where none is
kept.")

(defun next-seen-char (position after)
  "The character a reader sees next to POSITION of the text scanned: the last
before it, or with AFTER the first from it on, past those that draw nothing and
the marks on a letter; NIL when there is none. The second value is where in the
text the row passed ends. Where the text scanned is a window of a rope
\(*WINDOW-ROPE*), the rope is read on past either end. For a filter of
cl-ppcre's. Complexity: O(characters passed)."
  (declare (type fixnum position))
  (flet ((seen-p (char) (not (or (invisible-char-p char) (mark-char-p char)))))
    (let ((text (scan-text)) (end (scan-end)))
      (destructuring-bind (&optional rope (context 0) octet (bound 0)) *window-rope*
        (declare (ignore octet) (type fixnum end context bound))
        (if after
            (loop for i of-type fixnum from position below end
                  when (seen-p (char text i)) do (return (values (char text i) i))
                  finally (return
                            (values (loop with at of-type fixnum = (or *window-cut* bound)
                                          while (and rope (< at bound))
                                          do (let ((char (tuatara.text:rope-char-at rope at)))
                                               (when (seen-p char) (return char))
                                               (setf at (tuatara.text:rope-next-boundary rope at))))
                                    end)))
            (loop for i of-type fixnum from position above 0
                  when (seen-p (char text (1- i))) do (return (values (char text (1- i)) i))
                  finally (return
                            (values (loop with at of-type fixnum = context
                                          while (and rope (plusp at))
                                          do (setf at (tuatara.text:rope-char-start rope (1- at)))
                                             (let ((char (tuatara.text:rope-char-at rope at)))
                                               (when (seen-p char) (return char))))
                                    0))))))))

(defun seen-edge-p (position)
  "True when a word begins or ends at POSITION of the text scanned, as a reader
sees it: between what is seen on either side (NEXT-SEEN-CHAR). Complexity: O(1)
for each place of a row of what is not seen but the first (*PASSED-ROW*)."
  (declare (type fixnum position))
  (let ((row *passed-row*) (text (scan-text)) (from (or (second *window-rope*) 0)) (to (or (third *window-rope*) 0)))
    (declare (type fixnum from to))
    (if (and row (eq text (passed-row-text row)) (= from (passed-row-from row)) (= to (passed-row-to row))
             (<= (passed-row-start row) position (passed-row-end row)))
        (passed-row-edge row)
        (flet ((word-p (char) (and char (tuatara.text:name-char-p char) t)))
          (multiple-value-bind (before start) (next-seen-char position nil)
            (multiple-value-bind (after end) (next-seen-char position t)
              (let ((edge (not (eq (word-p before) (word-p after)))))
                (when (and row (< start end))
                  (setf (passed-row-text row) text (passed-row-from row) from (passed-row-to row) to
                        (passed-row-start row) start (passed-row-end row) end (passed-row-edge row) edge))
                edge)))))))

(defun seen-boundary-filter (position)
  "A cl-ppcre filter standing for \\b in what looks like a pattern: POSITION where a
word begins or ends as a reader sees the text (SEEN-EDGE-P), else NIL."
  (and (seen-edge-p position) position))

(defun seen-no-boundary-filter (position)
  "A cl-ppcre filter standing for \\B in what looks like a pattern: POSITION where
SEEN-BOUNDARY-FILTER gives NIL, else NIL."
  (and (not (seen-edge-p position)) position))

(defun edge-tree (node first)
  "What the end of a text or a line, \\b and \\B are in a pattern for what looks like
it, NODE being such a part, or NIL for any other. FIRST as INVISIBLES-TREE has
it."
  (case node
    ((:end-anchor :modeless-end-anchor :modeless-end-anchor-no-newline)
     (sequence-tree (invisibles-tree first) node))
    (:word-boundary `(:filter ,#'seen-boundary-filter 0))
    (:non-word-boundary `(:filter ,#'seen-no-boundary-filter 0))))

(defun lookahead-tree (looked-at fold named wide)
  "A lookahead on what looks like LOOKED-AT, a parse tree, which may end inside a
character for two letters. WIDE makes of a tree what looks like it; FOLD and
NAMED as TREE-RESTS has them."
  (list :positive-lookahead
        (either-tree (cons (funcall wide looked-at)
                           (loop for (rest . chars) in (joined-cuts looked-at t fold named)
                                 collect (sequence-tree (funcall wide rest) (invisibles-tree nil)
                                                        (cons :char-class chars)))))))

(defun look-alike-tree (tree fold said digits named)
  "TREE, a cl-ppcre parse tree, made to match also what looks like the text it
matches: letters drawn alike, letters and their marks in one or apart, two
letters in one character, odd spaces, and invisible characters inside. Those of
the pattern may be missing from the text. A part that takes any invisible
character, as the dot does, takes one character that is seen, with the invisible
ones before it and the marks after, so that k.wi and .{4} count what is seen;
repeated without end it takes all of them as before. No text is taken in two ways
by a part that is repeated. \\b and \\B hold between what is seen. FOLD when the
pattern ignores case. SAID is called with words for each thing taken as it is
written, and with each character for two letters not looked for in every place;
DIGITS as SET-TREE has it. NAMED is what NAMED-TREES gives of the pattern.
Refused as soon as it is too large (WEIGHER)."
  (let ((newlines (tree-has tree :single-line-mode-p)) (alone 0) (weighed (weigher))
        ;; true when a row of invisible characters may stand for one, and a letter without the marks on it
        (parts t) (room *look-alike-ways-most*))
    (labels ((whole (tree) (funcall weighed (if parts tree (before-no-mark tree))))
             (letters (string first)
               (whole (literal-tree string fold first said (lambda (size) (>= (decf room size) 0)))))
             (as-written (node words) (funcall said words) node)
             (last-walked (node first counted) (append (butlast node) (list (walk (car (last node)) first counted))))
             (leaf (node first counted run)
               (multiple-value-bind (tree unseen) (wide-leaf node first fold said digits newlines run)
                 (setf tree (whole tree))
                 (if (and unseen parts (not counted) (<= (incf alone) *look-alike-alone-most*))
                     ;; a row of those it takes by itself, as the pattern takes one
                     (list :alternation tree (unseen-row-tree unseen))
                     tree)))
             (repeated (node first)
               (destructuring-bind (how least most body) node
                 (cond ((endless-tree-p node)
                        (if (or (zerop least) (and parts (= least 1)))
                            node
                            `(:sequence (:greedy-repetition ,least ,least ,(leaf body first t nil))
                                        (,how 0 nil ,body))))
                       ((and (regex-leaf-p body) (not (characterp body)) (not (unseen-leaf-p body)))
                        (list how least most (leaf body first t (and (null most) (<= least 1)))))
                       (t (let ((walked (walk body first t))
                                (rows (and (characterp body) (null most) (<= least 1) (joined-rows body fold))))
                            (when rows
                              (setf walked `(:alternation ,walked
                                                          (:sequence ,(invisibles-tree first) (:char-class ,@rows)))))
                            (if (eq walked :void) :void (list how least most walked)))))))
             (walk (node first counted)
               (cond ((and (consp node) (assoc node named :test #'equal))
                      (as-written node (format nil "the named pattern ~a" (cdr (assoc node named :test #'equal)))))
                     ((unseen-leaf-p node) :void)
                     ((characterp node) (letters (string node) first))
                     ((stringp node) (letters node first))
                     ((edge-tree node first))
                     ((regex-leaf-p node) (leaf node first counted nil))
                     ((atom node) node)
                     (t (case (first node)
                          (:sequence
                           (cons :sequence
                                 (loop for child in (joined-strings (rest node))
                                       collect (walk child first counted)
                                       do (cond ((endless-tree-p child) (setf first t))
                                                ((plusp (tree-least-characters child)) (setf first nil))))))
                          (:alternation
                           (cons :alternation (mapcar (lambda (child) (walk child first counted)) (rest node))))
                          ((:group :register :standalone) (last-walked node first counted))
                          (:positive-lookahead (lookahead-tree (second node) fold named
                                                                (lambda (tree) (walk tree first counted))))
                          (:named-register
                           (if (uiop:string-prefix-p *filter-mark* (second node))
                               (as-written node "a named pattern")
                               (last-walked node first counted)))
                          ((:greedy-repetition :non-greedy-repetition) (repeated node first))
                          (:back-reference (as-written node "a back-reference"))
                          ((:negative-lookahead :positive-lookbehind :negative-lookbehind)
                           (as-written node "a lookbehind or a negative lookahead"))
                          (:branch-register (as-written node "a condition"))
                          (t node))))))
      (let ((wide (walk tree t nil)))
        (cond ((tree-has tree :non-greedy-repetition)
               ;; a lazy repeat would stop at those and not go on to what is seen: without them first
               (setf parts nil room *look-alike-ways-most*)
               (list :alternation (walk tree t nil) wide))
              (t wide))))))

(defun past-ascii-tree-p (tree)
  "True when every match of TREE, a cl-ppcre parse tree, holds a character past
ASCII."
  (flet ((past-p (test)
           ;; nor one that is an ASCII letter when case is ignored: the long s and the Kelvin sign
           (and (loop for code below 128 never (funcall test (code-char code)))
                (notany test (list (code-char #x17F) (code-char #x212A))))))
    (cond ((characterp tree) (past-p (lambda (char) (char= char tree))))
          ((stringp tree) (some #'past-ascii-tree-p tree))
          ((regex-leaf-p tree) (past-p (lambda (char) (leaf-matches-p tree char))))
          ((atom tree) nil)
          (t (case (first tree)
               (:sequence (some #'past-ascii-tree-p (rest tree)))
               (:alternation (every #'past-ascii-tree-p (rest tree)))
               ((:group :register :standalone) (past-ascii-tree-p (car (last tree))))
               ((:greedy-repetition :non-greedy-repetition)
                (and (plusp (second tree)) (past-ascii-tree-p (fourth tree))))
               (t nil))))))

(defun ascii-tree-p (tree)
  "True when every character TREE, a cl-ppcre parse tree, names is of ASCII."
  (cond ((characterp tree) (< (char-code tree) 128))
        ((stringp tree) (every #'ascii-tree-p tree))
        ((consp tree) (every #'ascii-tree-p (rest tree)))
        (t t)))

(define-record (look-alike-pattern
                (:constructor make-look-alike-pattern
                    (scanner strict tree fold as-written across past-ascii
                     &aux (skips-ascii (and (or past-ascii (ascii-tree-p tree))
                                            (if (regex-within-line-p scanner) :lines t)))
                          (alone (and skips-ascii
                                      (or past-ascii (not (tree-has tree :positive-lookahead :word-boundary
                                                                    :non-word-boundary)))))))
                (:copier nil))
  "A pattern made to find what looks like what it matches (COMPILE-LOOK-ALIKES)."
  (scanner nil :type function :read-only t :documentation "The scanner of the wider pattern.")
  (strict nil :type (or null function) :read-only t
              :documentation "The same without letters for the digits of a set, where there are any: what counts
in a match that holds no digit.")
  (tree nil :read-only t :documentation "The parse tree of the pattern as it was given.")
  (fold nil :read-only t :documentation "True when the pattern ignores case.")
  (as-written '() :type list :read-only t
              :documentation "Words for each part whose look-alikes are not looked for.")
  (across '() :type list :read-only t
          :documentation "The characters for two letters that two parts, or a long row of letters, may make, not
looked for there.")
  (past-ascii nil :read-only t
              :documentation "True when every match of the wider pattern holds a character past ASCII.")
  (skips-ascii nil :read-only t
               :documentation "True when a match has to hold a character past ASCII, or stand before one, to be one
the pattern does not make itself; :LINES when that is on its own line.")
  (alone nil :read-only t
         :documentation "True when a match all of ASCII is one the pattern makes itself."))

(defparameter *look-alike-pattern-most* 4000
  "The most characters of a pattern whose look-alikes are looked for: one with
groups in groups takes some stack for each, and where the stack runs out as
memory is asked for, the program ends.")

(defun compile-look-alikes (regex fold &optional (length (length regex)))
  "A LOOK-ALIKE-PATTERN for REGEX, a regular expression as COMPILE-REGEX reads
one, FOLD saying whether it ignores case: everything REGEX matches in text that
is seen, and what differs from that in odd spaces, invisible characters, how
letters with marks are written, letters written as one, and letters drawn alike.
Signals what COMPILE-REGEX does for one that cannot be used, and the same for
one longer than *LOOK-ALIKE-PATTERN-MOST*, or that is too large with all that
looks like it (CHECK-PATTERN-WEIGHT), as repeats in each other soon are.
LENGTH is how many characters were typed, where REGEX is literal text with its
special characters escaped. Part of work that is stopped, it is left at once."
  (when (> length *look-alike-pattern-most*)
    (refuse-pattern "too long to look for what looks like it"))
  (tuatara.runtime:stoppable
   (handler-case
       (let ((before nil) (after nil) (words '()) (across '()) (digits nil))
         (with-pattern-syntax
           (let ((named (named-trees regex)))
             (flet ((compiled (letters-for-digits)
                      (compile-engine-pattern
                       (engine-pattern regex) fold t
                       (lambda (tree)
                         (let ((fold (or fold (tree-has tree :flags :case-insensitive-p))) (others 0))
                           (flet ((said (said)
                                    (if (characterp said) (pushnew said across) (pushnew said words :test #'string=))))
                             (mapc #'said (joined-across tree fold named))
                             (flet ((wide (tree)
                                      (tuatara.runtime:job-check-stop)
                                      ;; a match may be cut in a great many ways: a quarter of each counts,
                                      ;; as most are alike and only one of those is kept
                                      (multiple-value-bind (wide weight)
                                          (check-pattern-weight
                                           (look-alike-tree tree fold #'said
                                                            (lambda () (setf digits t) letters-for-digits) named)
                                           others)
                                        (incf others (floor (- weight others) 4))
                                        wide)))
                               (setf before tree
                                     after (either-tree (trees-with-cut-ones tree fold named #'wide))))))))))
               (let* ((strict (compiled nil)) (scanner (if digits (compiled t) strict)))
                 (make-look-alike-pattern scanner (and digits strict) before
                                          (and (or fold (tree-has before :flags :case-insensitive-p)) t)
                                          (nreverse words) across (past-ascii-tree-p after)))))))
     (storage-condition () (refuse-pattern "too long to look for what looks like it")))))

(defparameter *ascii-octets* (loop for octet below 128 collect octet)
  "The octets of the characters of ASCII.")

(defparameter *no-digit-octets* (loop for octet below 256 unless (<= 48 octet 57) collect octet)
  "Every octet but those of the digits 0 to 9.")

(defparameter *look-alike-block* 65536
  "How many octets, at least, are searched at once from a line that is not all of ASCII.")

(defun ascii-between-p (rope start end)
  "True when ROPE holds nothing but ASCII from START below END."
  (>= (tuatara.text:rope-skip-octets rope start *ascii-octets* :bound end) end))

(defun hidden-end (rope start end &key (spaces t) marks)
  "Where what a reader does not see, from START on in ROPE, ends, at END at the
latest: characters that draw nothing, with SPACES odd spaces too, with MARKS the
marks drawn on the letter before. Complexity: O(characters passed * log n)."
  (declare (type fixnum start end))
  (loop with at of-type fixnum = start
        while (and (< at end)
                   (let ((char (tuatara.text:rope-char-at rope at)))
                     (or (invisible-char-p char) (and spaces (find char *look-alike-spaces*))
                         (and marks (mark-char-p char)))))
        do (setf at (tuatara.text:rope-next-boundary rope at))
        finally (return (min at end))))

(defun next-past-ascii (rope from to bound lines)
  "Where the next character past ASCII stands in ROPE from FROM on that a match
beginning before TO and ending by BOUND may hold: before TO, or no further past
it than a match is looked for; with LINES, for matches within a line, none past
the line TO is on. NIL when there is none."
  (let ((next (tuatara.text:rope-skip-octets rope from *ascii-octets* :bound to)))
    (cond ((< next to) next)
          ((and lines (tuatara.text:rope-find-line-end-backward rope :start (max from (1- to)) :end to)) nil)
          (t (let* ((bound (min bound (+ to *regex-longest-match*)))
                    (next (tuatara.text:rope-skip-octets rope to *ascii-octets* :bound bound)))
               (and (< next bound)
                    (not (and lines (tuatara.text:rope-find-line-end rope :start to :end next)))
                    next))))))

(defun stretch-past-ascii (rope pos to bound skips block)
  "Where to look next from POS on for a match beginning before TO and ending by
BOUND that holds a character past ASCII, or stands beside one, as a word's edge
does: from where and up to where, or NIL when there is none. SKIPS is what
LOOK-ALIKE-PATTERN-SKIPS-ASCII says; with :LINES the stretch is whole lines, of
at least BLOCK octets from the character on."
  (declare (type fixnum pos to bound block))
  (let ((next (if (and (plusp pos) (> (tuatara.text:rope-octet rope (1- pos)) 127))
                  pos
                  (next-past-ascii rope pos to bound (eq skips :lines))))
        (stop to))
    (when next
      ;; from as far before it as a match may reach that is looked for, or from its line's start
      (setf pos (max pos (tuatara.text:rope-char-start rope (max 0 (- next *regex-longest-match*)))))
      (when (eq skips :lines)
        (let ((before (tuatara.text:rope-find-line-end-backward rope :start pos :end (min next to)))
              (after (and (< (+ next block) to)
                          (tuatara.text:rope-find-line-end rope :start (+ next block) :end to))))
          (when before (setf pos (1+ before)))
          (when after (setf stop (1+ after)))))
      (values pos stop))))

(defun digit-between-p (rope start end)
  "True when ROPE holds a digit from START below END, a full-width or mathematical
one too."
  (or (< (tuatara.text:rope-skip-octets rope start *no-digit-octets* :bound end) end)
      (and (<= (- end start) 65536)
           (some (lambda (char) (digit-char-p (plain-form char))) (tuatara.text:rope-string rope :start start :end end))
           t)))

(defparameter *matches-at-once* 256
  "The most matches of the pattern as written looked up at a time while its
look-alikes are looked for (NEXT-MATCH-FINDER).")

(defun matches-collector (scan)
  "A function of START and END that gives the first *MATCHES-AT-ONCE* matches
beginning there, a list of (START . END). SCAN, called with a function of a
match's two ends and with START and END, calls it for each in order and stops
when it answers true."
  (declare (type function scan))
  (lambda (start end)
    (let ((found '()) (count 0))
      (declare (type fixnum count))
      (funcall scan (lambda (s e) (push (cons s e) found) (>= (incf count) *matches-at-once*)) start end)
      (nreverse found))))

(defun next-match-finder (search limit)
  "A function of START and END, called with places further and further on, that
gives where the first match beginning from START below END lies, two values, or
NIL. SEARCH, as MATCHES-COLLECTOR makes it, finds them; it is asked for a stretch
at a time, up to LIMIT, and what it finds is kept for the places after, so that
the text is not searched again for each place."
  (declare (type function search) (type fixnum limit))
  ;; the matches found and not passed yet; nothing else begins below KNOWN
  (let ((ahead '()) (known 0))
    (declare (type fixnum known) (type list ahead))
    (lambda (start end)
      (declare (type fixnum start end))
      (loop while (and ahead (< (the fixnum (car (first ahead))) start))
            do (if (> (the fixnum (cdr (first ahead))) start)
                   ;; from inside a match: another may begin there
                   (setf known start ahead '())
                   (pop ahead)))
      (loop until (or ahead (>= known end))
            do (let ((begin (max start known)))
                 ;; this may be left at any point: what is known changes last, after what is ahead
                 (let* ((below (max end (min limit (+ begin *regex-longest-match*))))
                        (found (funcall search begin below)))
                   (declare (type list found))
                   (setf ahead found
                         known (if (>= (length found) *matches-at-once*) (cdr (first (last found))) below)))))
      (if (and ahead (< (the fixnum (car (first ahead))) end))
          (values (car (first ahead)) (cdr (first ahead)))
          nil))))

(defun match-holding (rope exact start end)
  "Where a match of the pattern as written ends that holds all a reader sees of
ROPE from START below END, or NIL when none does; and then as a second value
true when one begins there. EXACT is a NEXT-MATCH-FINDER. Such a match may begin
after what is hidden at START (HIDDEN-END), and one of nothing but that, as a
dot makes of an invisible character, is passed over; it may lack at END what is
hidden and the marks of the last letter."
  (declare (type function exact) (type fixnum start end))
  (let ((seen nil) (from start) (part nil)
        ;; what is hidden after a match, from ASKED to HIDDEN: the matches that end within it do not ask again
        (asked -1) (hidden -1))
    (declare (type fixnum from asked hidden) (type (or null fixnum) seen))
    (loop
      (multiple-value-bind (a b) (funcall exact from end)
        (declare (type (or null fixnum) a b))
        (unless a (return (values nil part)))
        (setf part t)
        ;; most begin at START and hold it all: nothing more is read then
        (when (and (> a start) (> a (the fixnum (or seen (setf seen (hidden-end rope start end))))))
          (return (values nil part)))
        (when (>= b end) (return b))
        (unless (<= asked b hidden)
          (setf hidden (hidden-end rope b end :marks t)
                asked b))
        (when (= hidden end) (return b))
        (setf from (if (<= b (the fixnum (or seen (setf seen (hidden-end rope start end)))))
                       b
                       (tuatara.text:rope-next-boundary rope a)))
        (when (> from (the fixnum seen)) (return (values nil part)))))))

(defun strict-match-finder (rope pattern to bound)
  "A NEXT-MATCH-FINDER below TO of ROPE for what PATTERN, a LOOK-ALIKE-PATTERN,
matches where no letter counts for a digit, text seen up to BOUND; NIL when
PATTERN takes none for one."
  (let ((strict (look-alike-pattern-strict pattern)))
    (when strict
      (next-match-finder (matches-collector
                          (lambda (take start end)
                            (declare (type function take))
                            (map-regex-matches (lambda (s e m g) (declare (ignore m g)) (funcall take s e))
                                               rope strict start end :bound bound :texts nil)))
                         to))))

(defun scan-look-alikes (function rope pattern exact from to bound halt block seconds)
  "Call FUNCTION with (START END HOW) for each place of ROPE from FROM on that
begins before TO and ends by BOUND, past which no text is seen, where PATTERN, a
LOOK-ALIKE-PATTERN, matches and no one match EXACT finds holds all of it that a
reader sees (MATCH-HOLDING): in order, as one scan from FROM finds them. HOW is
:PART when EXACT finds a match that begins inside, and :UNSURE for a place left
out; :CUT is a stretch given up, as a try of a pattern took longer than SECONDS
there. EXACT gives the matches of the pattern as written that begin from a START
below an END, as MATCHES-COLLECTOR makes it. Returns how far the last match
looked at goes. HALT ends it when it answers true. Where lines all of ASCII are
passed over, at least BLOCK octets are searched at once from one that is not. A
letter drawn like a digit counts for one of a set only where the place holds a
digit too, so that the words of a Russian text are no numbers; the others are
the places left out."
  (declare (type fixnum from to bound block))
  (let ((scanner (look-alike-pattern-scanner pattern)) (skips (look-alike-pattern-skips-ascii pattern))
        (alone (look-alike-pattern-alone pattern)) (pos from) (reach from) (again nil)
        (*passed-row* (make-passed-row))
        ;; once a try took too long: how much to scan at a time, and to give up where one takes too long again
        (step nil) (given-up +search-chunk+)
        (exact (next-match-finder exact to))
        (strict (strict-match-finder rope pattern to bound)))
    (declare (type fixnum pos reach))
    (labels ((look (start end matched groups)
               (declare (ignore matched groups) (type fixnum start end))
               (if (or (null strict) (digit-between-p rope start end))
                   (judge start end nil)
                   (multiple-value-bind (s e) (funcall strict start end)
                     ;; counted after the judging, which may be left as too slow and done again
                     (prog1 (cond (s (judge s e (or (/= s start) (/= e end))))
                                  (t (setf pos end reach (max reach end))
                                     nil))
                       (unless (and (eql s start) (eql e end)) (funcall function start end :unsure))))))
             (judge (start end moved)
               (declare (type fixnum start end))
               (multiple-value-bind (found part) (if (or (and alone (ascii-between-p rope start end))
                                                         ;; nothing seen, as a mark that a dot takes by itself
                                                         (= end (the fixnum (hidden-end rope start end :spaces nil
                                                                                                       :marks t))))
                                                     end
                                                     ;; thousands of matches may begin in one place: they are timed
                                                     (tuatara.runtime:stoppable (match-holding rope exact start end)))
                 (declare (type (or null fixnum) found))
                 (cond (found
                        ;; found whole by the pattern itself: what looks like it goes on from where that match ends
                        (setf pos found reach (max reach found))
                        (setf again (or moved (/= found end))))
                       (t (funcall function start end (and part :part))
                          (setf pos end reach (max reach end))
                          (setf again moved)))))
             (scanned-p (stop)
               ;; true when the text below STOP was scanned, and no try took too long
               (values (tuatara.runtime:stoppable-work ((list nil) :slow seconds)
                         (map-regex-matches #'look rope scanner pos stop :bound bound :texts nil :halt halt)
                         t)))
             (give-up (stop)
               ;; a try took too long before STOP: less at a time next, down to a line, which is passed over
               (declare (type fixnum stop))
               (if (and (< pos stop)
                        (tuatara.text:rope-find-line-end rope :start pos :end (max pos (1- stop))))
                   (setf step (min +search-chunk+ (max 1 (floor (or step (- stop pos)) 32))))
                   (let ((end (min stop (tuatara.text:rope-char-start rope (min stop (+ pos given-up))))))
                     (when (< pos end) (funcall function pos end :cut))
                     (setf pos (max pos end) reach (max reach pos) step +search-chunk+ given-up (* 2 given-up))))))
      (loop until (or (>= pos to) (funcall halt))
            do (let ((stop to))
                 (declare (type fixnum stop))
                 (when skips
                   (multiple-value-bind (from below) (stretch-past-ascii rope pos to bound skips block)
                     (unless from (return))
                     (setf pos from stop below)))
                 (when (and step (< (+ pos step) stop))
                   (let ((line-end (tuatara.text:rope-find-line-end rope :start (+ pos step -1) :end stop)))
                     (when line-end (setf stop (1+ line-end)))))
                 (setf again nil)
                 (cond ((not (scanned-p stop)) (give-up stop))
                       (t (unless again (setf pos (max pos stop)))
                          (when step (setf step +search-chunk+ given-up +search-chunk+))))))
      reach)))

(defun characters-between (rope chars start end)
  "How many characters of ROPE from START below END are of CHARS, a list of
characters past ASCII."
  (let* ((leads (loop for char in chars
                      collect (tuatara.text:rope-octet (tuatara.text:string->rope (string char)) 0)))
         (others (loop for octet below 256 unless (member octet leads) collect octet)))
    (loop for pos = (tuatara.text:rope-skip-octets rope start others :bound end)
            then (tuatara.text:rope-skip-octets rope (1+ pos) others :bound end)
          while (< pos end)
          count (member (tuatara.text:rope-char-at rope pos) chars))))

(defparameter *look-alike-seconds* 2
  "The most seconds that one try of a pattern may take while its look-alikes are
looked for, before the line it is stuck on is passed over.")

(defun look-alike-places (rope pattern exact &key (start 0) (end (tuatara.text:rope-octet-length rope)) (most 2000)
                                               (threads 1) (stop (constantly nil)))
  "The places of ROPE from START to END, the text past END not seen, where
PATTERN, a LOOK-ALIKE-PATTERN, matches and no one match of the pattern as
written holds all of it, EXACT telling (SCAN-LOOK-ALIKES), as a list of (START
END PART) in order, the first MOST of them, PART true for one the pattern as
written finds a part of. The values after it say how many there are in all; how
many were left out as nothing but letters drawn like digits; how many characters
the text has that stand for two letters PATTERN does not look for in every
place; and where stretches were given up, as a try took longer than
*LOOK-ALIKE-SECONDS*, their starts in order. Looked for in pieces of
*PARALLEL-PIECE* octets on THREADS threads, the same as in one scan; as many
pieces at a time as keep the places held few. NIL and :STOPPED once STOP answers
true."
  (declare (type fixnum start end))
  (let ((places '()) (total 0) (unsure 0) (joined 0) (cuts '()) (reach -1) (from start)
        (block *look-alike-block*) (seconds *look-alike-seconds*) (across (look-alike-pattern-across pattern)))
    (declare (type fixnum total unsure joined reach from block))
    (flet ((piece-end (from)
             ;; at a line's start where one is near, so that few matches run over it
             (let ((near (+ from *parallel-piece*)))
               (if (>= near end)
                   end
                   (let ((line (tuatara.text:rope-find-line-end-backward
                                rope :start (max from (- near block)) :end near)))
                     (if line
                         (1+ line)
                         ;; a character at least, as nothing is given up of less
                         (max (tuatara.text:rope-next-boundary rope from)
                              (tuatara.text:rope-char-start rope near)))))))
           (scan (from to halt)
             (let ((found '()) (count 0) (unsure 0) (cut '()))
               (declare (type fixnum count unsure))
               (let ((reach (scan-look-alikes (lambda (s e how)
                                                (cond ((eq how :unsure) (incf unsure))
                                                      ((eq how :cut) (push s cut))
                                                      ((<= (incf count) most) (push (list s e how) found))))
                                              rope pattern exact from to end halt block seconds)))
                 (list (nreverse found) count unsure (nreverse cut) reach)))))
      (loop while (< from end)
            do (let ((ends (list from)))
                 (loop repeat (* 4 threads)
                       while (< (first ends) end)
                       do (push (piece-end (first ends)) ends))
                 (let* ((ends (coerce (nreverse ends) 'simple-vector)) (count (1- (length ends)))
                        (results (run-pieces count
                                             (lambda (k halt)
                                               (let ((from (svref ends k)) (to (svref ends (1+ k))))
                                                 (cons (if across (characters-between rope across from to) 0)
                                                       (scan from to halt))))
                                             stop threads)))
                   (unless results (return-from look-alike-places (values nil :stopped)))
                   (loop for (count) across results do (incf joined (the fixnum count)))
                   (setf reach
                         (join-pieces count (lambda (k) (svref ends k))
                                      (lambda (k from)
                                        (destructuring-bind (found count without cut reach)
                                            (if from
                                                (scan (min from (svref ends (1+ k))) (svref ends (1+ k)) stop)
                                                (rest (aref results k)))
                                          (setf places (nconc places (subseq found 0 (min (length found)
                                                                                          (max 0 (- most total)))))
                                                cuts (nconc cuts cut))
                                          (incf total count)
                                          (incf unsure without)
                                          reach))
                                      reach)
                         from (svref ends count))))))
    (if (funcall stop) (values nil :stopped) (values places total unsure joined cuts))))

(defun look-alike-differences (pattern text &optional literal)
  "The characters of TEXT, a place PATTERN (a LOOK-ALIKE-PATTERN) matches, that
the pattern as it was given does not have there, each once, in order. LITERAL
is the text searched for, for one that is no regular expression, which TEXT is
then held against letter by letter; for a regular expression they are those
that no part of it takes, or, where a part takes any character, those of the
kinds that look like others."
  (let ((fold (look-alike-pattern-fold pattern)))
    (remove-duplicates
     (coerce (if literal
                 (literal-differences literal text fold)
                 (regex-differences (look-alike-pattern-tree pattern) text fold))
             'list)
     :from-end t)))

(defun letters-stood-for (char)
  "CHAR as the letters it stands for, or as a letter and its marks."
  (or (cdr (assoc char *joined-letters*)) (decomposed (string char))))

(defun literal-differences (literal text fold)
  "The characters of TEXT that LITERAL, which it looks like, has otherwise: both
gone through letter by letter, their invisible characters apart."
  (let ((wanted (loop for char across (remove-if #'invisible-char-p literal)
                      ;; each part, with the character it is of when it begins it
                      append (loop for part across (letters-stood-for char) for first = char then nil
                                   collect (cons part first))))
        (unseen (not (equal (remove-if-not #'invisible-char-p text) (remove-if-not #'invisible-char-p literal))))
        (begun nil) (out '()))
    (flet ((letters-begun (char)
             ;; how many letters of LITERAL the first of TEXT is, which may begin before it
             (let ((letters (letters-stood-for char)))
               (or (and (assoc char *joined-letters*)
                        (loop for count from (length letters) downto 1
                              when (and (<= count (length wanted))
                                        (every (lambda (letter there)
                                                 (if fold (char-equal letter (car there)) (char= letter (car there))))
                                               (subseq letters (- (length letters) count)) wanted))
                                return count))
                   (length letters)))))
      (loop for char across text
            do (if (invisible-char-p char)
                   (when unseen (push char out))
                   (let ((there (cdr (first wanted))))
                     (unless (and there (if fold (char-equal char there) (char= char there))) (push char out))
                     (setf wanted (nthcdr (if begun (length (letters-stood-for char)) (letters-begun char)) wanted)
                           begun t)))))
    (nreverse out)))

(defun regex-differences (tree text fold)
  "The characters of TEXT that no part of TREE, the parse tree of a regular
expression TEXT looks like a match of, takes; those of the kinds that look like
others when some part takes any."
  (let ((leaves '()))
    (labels ((walk (node)
               (cond ((stringp node) (map nil #'walk node))
                     ((regex-leaf-p node) (pushnew node leaves :test #'equal))
                     ((atom node) nil)
                     ((member (first node) '(:negative-lookahead :negative-lookbehind)) nil)
                     (t (mapc #'walk (rest node)))))
             (narrow-p (leaf)
               (or (characterp leaf) (and (consp leaf) (eq (first leaf) :char-class))))
             (untaken (leaves test)
               (remove-if-not (lambda (char)
                                (and (funcall test char) (notany (lambda (leaf) (leaf-takes-p leaf char fold)) leaves)))
                              text)))
      (walk tree)
      (let ((out (untaken leaves (constantly t))))
        (if (plusp (length out))
            out
            (untaken (remove-if-not #'narrow-p leaves)
                     (lambda (char)
                       (and (> (char-code char) 127)
                            (or (invisible-char-p char) (mark-char-p char) (find char *look-alike-spaces*)
                                (gethash char *look-alike-table*) (char/= char (plain-form char))
                                (assoc char *joined-letters*)
                                (> (length (decomposed (string char))) 1))))))))))
