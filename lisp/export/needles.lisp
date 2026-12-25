;;;; lisp/export/needles.lisp --- Hidden texts looked for wherever they stand.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; What a file hides is looked for in the file itself (redactions.lisp) and
;;;; in the document made of it (written.lisp), by one rule. A text is read as
;;;; its letters and digits in small letters, one space for whatever is between
;;;; them (WORDS-READ), and all that is hidden is looked for in one pass
;;;; (NEEDLES-IN). A name counts as a word of its own and with an ending
;;;; (Eks, Otago's), a longer one at the beginning of any word; in the name of a
;;;; file, a link or another identifier, and in a script written without spaces
;;;; between words, it counts anywhere; elsewhere not inside another word
;;;; (Ellen in excellent). A number counts however its digits are parted.

(in-package #:tuatara.export)

(defparameter *redaction-shortest-part* 3
  "The fewest characters a word of a hidden text has to be looked for alone
\(Otago of John Otago), so that short words do not crowd what is found.")

(defparameter *hidden-text-compared* 100
  "The most characters of a hidden text looked for: a longer one is found by its
beginning.")

(defparameter *hidden-text-any-ending* 5
  "The fewest letters and digits a hidden name has to count at the beginning of a
word whatever follows it there, as Otago in Otagohuset; a shorter one counts with one of
*NAME-ENDINGS* alone.")

(defparameter *name-endings* '("s" "es" "ens")
  "The endings a short name has in a sentence, written against it: Eks, Lindes. One
after an apostrophe or a colon is a word of its own already.")

(defparameter *hidden-number-length* 8
  "The fewest digits of a hidden number found by its last ones too, so that
0701234567 is found as +46 70-123 45 67 and 850312-1234 in 19850312-1234.")

(defparameter *name-titles* '("dr" "mr" "ms" "hr" "fr" "st" "sr" "jr" "fk")
  "Words of two letters beside a name that give nothing away.")

(defparameter *redaction-trimmed* '(#\Space #\Tab #\( #\) #\[ #\] #\{ #\} #\, #\. #\; #\: #\' #\")
  "The characters taken off both ends of a hidden text before it is looked for
elsewhere (REDACTION-NEEDLES).")

(defparameter *address-words* '("http" "https" "www" "mailto" "file" "com" "org" "net")
  "Words of an address that give nothing away, not looked for alone.")

;;; A text read as its words

(define-record (read-words (:constructor make-read-words (text marks starts ends)) (:copier nil))
  "A text read as its words (WORDS-READ)."
  (text "" :type simple-string :read-only t
           :documentation "The letters and digits of READ-WORDS in small letters, a space between words.")
  (marks nil :read-only t :documentation "What is known of each character of READ-WORDS, bits: 1 for one of an
identifier, 2 for a capital after a small letter, 4 for a capital.")
  (starts nil :read-only t :documentation "Where in the text read each character of READ-WORDS begins, or NIL.")
  (ends nil :read-only t :documentation "Where in the text read each character of READ-WORDS ends, or NIL."))

(defun needle-blank-p (c)
  "True when C is a blank between two words: a tab, a line end, a space or one of
Unicode's other spaces."
  (or (find c '(#\Tab #\Newline #\Return #\Space #\Page))
      (and (>= (char-code c) 128) (eq (sb-unicode:general-category c) :zs))))

(defun token-read (text start)
  "Where the token of TEXT that begins at START ends, a stretch without blanks, brackets,
quotes, commas or semicolons, and as a second value true when it is an identifier: the name
of a file, an address, a word with _ or a digit in it, or what an Org link leads to."
  (let ((n (length text)) (before nil)
        (identifier (and (>= start 2) (char= #\[ (char text (1- start)) (char text (- start 2))))))
    (loop for i from start below n
          for c = (char text i)
          until (or (needle-blank-p c) (find c "()[]{}<>\"|,;"))
          do (unless identifier
               (setf identifier
                     (and before (alphanumericp before)
                          (if (find c "_@/.")
                              (and (< (1+ i) n) (alphanumericp (char text (1+ i))))
                              (and (alphanumericp c) (not (eq (not (digit-char-p c)) (not (digit-char-p before)))))))
                     before c))
          finally (return (values (max i (1+ start)) (and (> i start) identifier))))))

(defun percent-code-end (text at)
  "Where the octet written %XX at AT of TEXT ends, a \\ before the % or not, as LaTeX has
it; NIL when none is there."
  (let ((percent (if (eql #\\ (char text at)) (1+ at) at)))
    (and (< (+ percent 2) (length text))
         (char= #\% (char text percent))
         (tuatara.text:ascii-digit-p (char text (+ percent 1)) 16)
         (tuatara.text:ascii-digit-p (char text (+ percent 2)) 16)
         (+ percent 3))))

(defun words-read (text &key places joined identifier)
  "TEXT as its words, a READ-WORDS: its letters and digits in small letters, one space for
whatever else is between them, so that John%20Otago, john_otago and \"John  Otago\" are all
john otago; in Unicode's compatibility form (NFKC), octets written %XX read as UTF-8, marks
on letters and characters that draw nothing left out. With PLACES, where each character
stands in TEXT is kept. With IDENTIFIER all of TEXT is one; with JOINED, for a text whose
parts were put together with nothing between them, none of it is, and a capital in a word
means nothing. Complexity: O(length of TEXT)."
  (let* ((n (length text)) (size (+ n 8)) (fill 0) (i 0) (token-end 0) (bits (if identifier 1 0))
         (blank nil) (small nil)
         (out (make-string size))
         (marks (make-array size :element-type '(unsigned-byte 8)))
         (starts (and places (make-array size :element-type '(unsigned-byte 32))))
         (ends (and places (make-array size :element-type '(unsigned-byte 32)))))
    (labels ((put (c from to mark)
               (when (= fill size)
                 (setf size (* 2 size)
                       out (adjust-array out size)
                       marks (adjust-array marks size))
                 (when places (setf starts (adjust-array starts size) ends (adjust-array ends size))))
               (setf (char out fill) c (aref marks fill) mark)
               (when places (setf (aref starts fill) from (aref ends fill) to))
               (incf fill))
             (letter (c from to)
               (when (and blank (plusp fill)) (put #\Space from from 0))
               (setf blank nil)
               (let* ((capital (upper-case-p c))
                      (mark (logior bits (if capital 4 0) (if (and capital small (not joined)) 2 0))))
                 (setf small (lower-case-p c))
                 (if (< (char-code c) 128)
                     (put (char-downcase c) from to mark)
                     (loop for folded across (sb-unicode:casefold (string c))
                           for first = t then nil
                           do (put folded from to (if first mark (logandc2 mark 2)))))))
             (any (c from to)
               (cond ((alphanumericp c) (letter c from to))
                     ((and (>= (char-code c) 128)
                           (or (tuatara.display:invisible-code-p (char-code c)) (tuatara.text:combining-mark-p c))))
                     (t (setf blank t small nil))))
             (run (string from to) (loop for c across string do (any c from to)))
             (percent-run-end (at)
               (loop with end = at
                     for next = (and (< end n) (percent-code-end text end))
                     while next do (setf end next)
                     finally (return end)))
             (cluster-end (at)
               ;; a letter with its marks, and the parts of a Hangul syllable, are read together
               (or (position-if-not (lambda (c) (or (tuatara.text:combining-mark-p c) (<= #x1100 (char-code c) #x11ff)))
                                    text :start (1+ at))
                   n)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (when (and (>= i token-end) (not joined) (not identifier))
                   (multiple-value-bind (end name) (token-read text i)
                     (setf token-end end bits (if name 1 0))))
                 (cond ((and (char= c #\\) (< 0 i (- n 2)) (char= #\- (char text (1+ i)))
                            (alpha-char-p (char text (1- i))) (alpha-char-p (char text (+ i 2))))
                       ;; \-, where a word may be broken, parts none (Ota\-go)
                       (incf i 2))
                      ((and (find c "%\\") (percent-code-end text i))
                        (let ((end (percent-run-end i)))
                          (run (sb-unicode:normalize-string
                                (tuatara.io:percent-decoded (remove #\\ (subseq text i end))) :nfkc)
                               i end)
                          (setf i end)))
                       ((and (< (char-code c) 128) (or (= (1+ i) n) (< (char-code (char text (1+ i))) #x300)))
                        (any c i (1+ i))
                        (incf i))
                       (t (let ((end (cluster-end i)))
                            (run (sb-unicode:normalize-string (subseq text i end) :nfkc) i end)
                            (setf i end)))))))
    (make-read-words (subseq out 0 fill) marks starts ends)))

(defun bare-words (text)
  "The letters and digits of TEXT in small letters, one space for whatever else is
between them (WORDS-READ). Complexity: O(length of TEXT)."
  (read-words-text (words-read text :joined t)))

;;; What is looked for

(define-record (needle (:constructor make-needle (key text &key owner digits capital)) (:copier nil))
  "A text looked for (NEEDLES-IN)."
  (key "" :type simple-string :read-only t :documentation "NEEDLE as BARE-WORDS has it, or its letters and digits
alone for one of DIGITS.")
  (text "" :read-only t :documentation "NEEDLE as it is written where it is hidden.")
  (owner nil :read-only t :documentation "What NEEDLE belongs to, as the caller has it.")
  (digits nil :read-only t :documentation "True for a NEEDLE compared with no regard to what parts its digits; :LAST
for the last digits of a number, which may have more before them.")
  (capital nil :read-only t :documentation "True for a NEEDLE that counts with its capital only."))

(defun needle-long-p (needle)
  "True when NEEDLE counts at the beginning of a word whatever follows it."
  (let ((key (needle-key needle)))
    (and (>= (length key) *hidden-text-any-ending*) (find-if #'alpha-char-p key) t)))

(define-record (needles-index (:constructor make-needles-index ()) (:copier nil))
  "Texts to look for all at once (NEEDLES-IN), as a tree of their characters."
  (steps (make-hash-table)
         :read-only t
         :documentation "From a node of NEEDLES-INDEX and a character, as one number, to the next node.")
  (ends (make-hash-table) :read-only t :documentation "From a node of NEEDLES-INDEX to the needle that ends there.")
  (nodes 3
         :documentation "How many nodes NEEDLES-INDEX has: 0 begins the words, 1 those of digits however parted, 2
the words in plain letters (PLAIN-LETTER)."))

(defun plain-letter (c)
  "C without the marks on it when it is a Latin letter, as the names of files and addresses
are mostly written: o for ö and ø, e for é; any other as it is."
  (if (< (char-code c) 128)
      c
      (let* ((stroked (position c "øđłħı")) (base (char (sb-unicode:normalize-string (string c) :nfd) 0)))
        (cond (stroked (char "odlhi" stroked))
              ((< (char-code base) 128) base)
              (t c)))))

(declaim (inline needles-step))
(defun needles-step (index node c)
  "The node of INDEX after NODE by the character C, or NIL."
  (gethash (+ (* node char-code-limit) (char-code c)) (needles-index-steps index)))

(defun add-needle (needle index)
  "Have NEEDLE looked for with INDEX, a NEEDLES-INDEX, unless one like it is already; one
for the last digits of a longer number, which counts in more places, in place of another."
  (let* ((first (if (needle-digits needle) 1 0)) (node first))
    (flet ((next (node c)
             (or (needles-step index node c)
                 (setf (gethash (+ (* node char-code-limit) (char-code c)) (needles-index-steps index))
                       (1- (incf (needles-index-nodes index)))))))
      (loop for c across (needle-key needle) do (setf node (next node c)))
      (let ((there (gethash node (needles-index-ends index))))
        (when (or (null there) (and (eq :last (needle-digits needle)) (not (eq :last (needle-digits there)))))
          (setf (gethash node (needles-index-ends index)) needle)))
      ;; again with plain letters, for the names of files and addresses
      (when (zerop first)
        (let ((node 2))
          (loop for c across (needle-key needle) do (setf node (next node (plain-letter c))))
          (unless (gethash node (needles-index-ends index))
            (setf (gethash node (needles-index-ends index)) needle)))))))

(defun needles-indexed (needles)
  "A NEEDLES-INDEX of NEEDLES, a list; the first of those alike counts."
  (let ((index (make-needles-index)))
    (dolist (needle needles index) (add-needle needle index))))

(defun distinct-texts (texts)
  "TEXTS, a list of strings, with only the first of those alike but for case.
Complexity: O(their length)."
  (let ((seen (make-hash-table :test 'equalp)))
    (loop for text in texts
          unless (gethash text seen)
            do (setf (gethash text seen) t) and collect text)))

(defun redaction-needles (inside &optional (whole inside))
  "What to look for elsewhere of INSIDE, a hidden text, WHOLE what it stands
for where it is (REDACTION-WHOLE): WHOLE; when INSIDE has several words, each
word of *REDACTION-SHORTEST-PART* characters or more, without the punctuation
at its ends (Otago of \"Otago: the suspect\"), even when it is the only one so
long (Otago of Dr Otago); and each run of letters and digits in INSIDE so long
that holds a letter, as in a name joined to another (Otago of Otago/Smith, of
Smith-Otago, of john.otago@example.com)."
  (flet ((trimmed (text) (string-trim *redaction-trimmed* text))
         (long-p (word) (>= (length word) *redaction-shortest-part*)))
    (let* ((all (mapcar (lambda (w) (string-trim ".:-/_@" (trimmed w)))
                        (tuatara.text:split-words (trimmed inside)
                                                  (remove-if #'token-char-p
                                                             (remove-duplicates (coerce inside 'list))))))
           (runs (loop with n = (length inside)
                       for start = (position-if #'name-char-p inside) then (position-if #'name-char-p inside :start end)
                       for end = (and start (or (position-if-not #'name-char-p inside :start start) n))
                       while start
                       when (some #'alpha-char-p (subseq inside start end)) collect (subseq inside start end)))
           (words (remove-if (lambda (word) (member word *address-words* :test #'string-equal))
                             (append (and (rest all) all) runs))))
      (distinct-texts (remove-if-not #'long-p (cons (trimmed whole) words) :start 1)))))

(defun short-names (text)
  "The names of two letters in TEXT, a hidden text, when it is a name by its looks: two to
four words, each with a capital (Ek of Anna Ek), *NAME-TITLES* left out."
  (let ((words (tuatara.text:split-words (string-trim *redaction-trimmed* text) '(#\Space #\Tab #\Newline))))
    (and (<= 2 (length words) 4)
         (every (lambda (word) (upper-case-p (char word 0))) words)
         (remove-if-not (lambda (word) (and (= 2 (length word)) (every #'alpha-char-p word)
                                            (not (member word *name-titles* :test #'string-equal))))
                        words))))

(defun hidden-numbers (text)
  "What is looked for of the numbers in TEXT, a hidden text, however their digits are
parted, each a list of the digits (and letters) and true for the last digits of a longer
number: 070-123 45 67 as 701234567, ABC 123 as abc123."
  (let* ((words (tuatara.text:split-words (bare-words text) '(#\Space))) (found '()) (before nil))
    (flet ((digits-p (word) (every #'digit-char-p word))
           (last-of (digits)
             ;; without the country's code, the century, or the 0 an area begins with
             (let* ((bare (string-left-trim "0" digits))
                    (foreign (or (uiop:string-prefix-p "00" digits) (cl-ppcre:scan "(?:^|[^0-9])\\+[0-9]" text)))
                    (century (and (= 12 (length digits))
                                  (member (subseq digits 0 2) '("18" "19" "20") :test #'string=))))
               (loop for drop in (cond (foreign '(0 1 2 3)) (century '(0 2)) (t '(0)))
                     when (< drop (length bare))
                       do (let ((rest (string-left-trim "0" (subseq bare drop))))
                            (when (>= (length rest) *hidden-number-length*) (push (list rest t) found)))))))
      (loop for rest on words
            do (unless (and before (digits-p before))
                 (let ((digits (format nil "~{~a~}" (loop for word in rest while (digits-p word) collect word))))
                   (when (<= 5 (length digits) *hidden-text-compared*)
                     (push (list digits nil) found)
                     (last-of digits))))
               (setf before (first rest)))
      (when (and (<= (length words) 4) (some #'digits-p words) (notevery #'digits-p words))
        (push (list (format nil "~{~a~}" words) nil) found))
      ;; one word of both, written apart elsewhere
      (when (and (null (rest words)) words (find-if #'digit-char-p (first words))
                 (find-if #'alpha-char-p (first words)))
        (push (list (first words) nil) found)))
    (remove-if (lambda (number) (< (length (first number)) 4)) (nreverse found))))

(defun hidden-text-needles (hidden &key whole owner)
  "What is looked for of HIDDEN, a text a file hides, each a NEEDLE with OWNER: the whole
of it, its words (REDACTION-NEEDLES), the names of two letters in it (SHORT-NAMES) and its
numbers however they are parted (HIDDEN-NUMBERS). With WHOLE, what HIDDEN stands for where
it is (REDACTION-WHOLE), that is looked for in its place, however short."
  (let* ((shown (string-trim *redaction-trimmed* hidden))
         (needles '()))
    (flet ((add (text &rest more)
             (let ((words (bare-words text)))
               (when (or (>= (length words) *redaction-shortest-part*)
                         (and (>= (length words) (if whole 1 2)) (or whole (find-if #'alpha-char-p words))))
                 (push (apply #'make-needle (subseq words 0 (min (length words) *hidden-text-compared*))
                              text :owner owner more)
                       needles)))))
      (dolist (text (distinct-texts (append (and (null whole) (list shown))
                                            (redaction-needles shown (or whole shown)))))
        (add text))
      (dolist (name (short-names shown)) (add name :capital t))
      (loop for (key last) in (hidden-numbers (or whole shown))
            do (push (make-needle key (or whole shown) :owner owner :digits (if last :last t)) needles)))
    (nreverse needles)))

;;; Looking for them

(declaim (inline unspaced-char-p))
(defun unspaced-char-p (c)
  "True when C is of a script written without spaces between words, or with endings
written against them: Chinese, Japanese, Korean, Thai, Lao, Burmese, Khmer."
  (let ((code (char-code c)))
    (or (>= code #x2e80) (<= #x0e00 code #x0fff) (<= #x1000 code #x109f) (<= #x1780 code #x17ff))))

(defun needle-stands-p (needle read start end digits-before)
  "True when the stretch of READ, a READ-WORDS, from START below END, which is the same as
NEEDLE, counts as it: a word, or the beginning of one with an ending, or of any for a long
one; anywhere in an identifier or a script without spaces. A number never beside another
digit, but for the last ones of a number, which DIGITS-BEFORE digits may stand before."
  (let* ((text (read-words-text read)) (marks (read-words-marks read)) (n (length text))
         (first (char text start)) (last (char text (1- end)))
         (before (if (plusp start) (char text (1- start)) #\Space))
         (after (if (< end n) (char text end) #\Space))
         (begins (or (char= before #\Space) (logtest 2 (aref marks start))))
         (identifier (logtest 1 (aref marks start)))
         (number (notany #'alpha-char-p (needle-key needle))))
    (and (or (not (digit-char-p first)) (not (digit-char-p before))
             (and (eq :last (needle-digits needle)) (<= digits-before 4)))
         (or (not (digit-char-p last)) (not (digit-char-p after))
             (= (length (needle-key needle)) *hidden-text-compared*))
         (or (not (needle-capital needle)) (logtest 4 (aref marks start)) (and identifier begins))
         (or number begins identifier (unspaced-char-p first) (unspaced-char-p before))
         (or number identifier (char= after #\Space) (logtest 2 (aref marks end))
             (unspaced-char-p last) (unspaced-char-p after)
             (needle-long-p needle)
             (let ((word-end (or (position #\Space text :start end :end (min n (+ end 4))) (min n (+ end 4)))))
               (and (member (subseq text end word-end) *name-endings* :test #'string=) t))))))

(defun needles-in (function read index &key measure (accept (constantly t)))
  "Call FUNCTION on each needle of INDEX (NEEDLES-INDEXED) that READ, a text as WORDS-READ
gives it, holds where it counts (NEEDLE-STANDS-P), with the needle and where it begins and
ends in READ's own text, in order; the longest where one is within another. One is passed
over where ACCEPT, a function of where it begins, is false. With MEASURE, for a piece that
gives a size, a number is passed over. Complexity: O(length of READ), each character
compared with as much of a needle as is the same there, *HIDDEN-TEXT-COMPARED* at most."
  (let* ((text (read-words-text read)) (marks (read-words-marks read)) (n (length text))
         (needles (needles-index-ends index)) (reach 0) (digits 0))
    (dotimes (start n)
      (let* ((c (char text start)) (before (if (plusp start) (char text (1- start)) #\Space))
             (digit (digit-char-p c)) (best nil) (best-end 0))
        (flet ((look (node &key parted plain)
                 ;; with PARTED, a space beside a digit is stepped over; with PLAIN, letters count without marks
                 (loop for i from start below n
                       for c = (char text i)
                       do (unless (and parted (char= c #\Space) (> i start)
                                       (or (digit-char-p (char text (1- i)))
                                           (and (< (1+ i) n) (digit-char-p (char text (1+ i))))))
                            (setf node (needles-step index node (if plain (plain-letter c) c)))
                            (unless node (return))
                            (let ((needle (gethash node needles)))
                              (when (and needle (> (1+ i) best-end) (needle-stands-p needle read start (1+ i) digits)
                                         (not (and measure (notany #'alpha-char-p (needle-key needle)))))
                                (setf best needle best-end (1+ i))))))))
          (unless (char= c #\Space)
            (when (or (char= before #\Space) (plusp (aref marks start)) (and digit (<= digits 4))
                      (unspaced-char-p c) (unspaced-char-p before))
              (if (logtest 1 (aref marks start)) (look 2 :plain t) (look 0))
              (when (or digit (char= before #\Space)) (look 1 :parted t))))
          (setf digits (if digit (1+ digits) 0)))
        (when (and best (> best-end reach) (funcall accept start))
          (setf reach best-end)
          (funcall function best start best-end))))))

(defun needle-place (read start end)
  "Where the words of READ, a READ-WORDS, that the stretch from START below END is in
begin and end, two values: Martini for Martin; the stretch alone in a script without
spaces, or where a word goes on for more than 60 characters."
  (let* ((text (read-words-text read)) (low (max 0 (- start 60))) (high (min (length text) (+ end 60))))
    (values (cond ((unspaced-char-p (char text start)) start)
                  ((position #\Space text :start low :end start :from-end t)
                   (1+ (position #\Space text :start low :end start :from-end t)))
                  ((zerop low) 0)
                  (t start))
            (cond ((unspaced-char-p (char text (1- end))) end)
                  ((position #\Space text :start end :end high))
                  ((= high (length text)) high)
                  (t end)))))

(defun needle-as-written (read text start end)
  "How the words of the stretch of READ from START below END (NEEDLE-PLACE) are written in
TEXT, which it was read from with its places."
  (multiple-value-bind (from to) (needle-place read start end)
    (subseq text (aref (read-words-starts read) from) (aref (read-words-ends read) (1- to)))))
