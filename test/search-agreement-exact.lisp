;;;; test/search-agreement-exact.lisp --- Every match found, held against a matcher that shares nothing.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The group search-agreement holds the ways of searching against one scan of
;;;; the whole text. This one stands on its own and runs in a minute or two:
;;;; random texts and patterns, of a fixed seed, against a plain matcher written
;;;; here (literal text compared character by character with its own table of
;;;; cases; regular expressions by cl-ppcre given the pattern as written), and
;;;; matches laid across the edges of what a search reads at a time.
;;;; TUATARA_SEARCH_ROUNDS multiplies the rounds.

(in-package #:tuatara.tests)

(define-test search-agreement-exact
  :description "Literal and regex search and replacement against an independent matcher, random and at the edges.")

(defun exact-rounds (standard)
  "STANDARD rounds of a random check, times TUATARA_SEARCH_ROUNDS when that is
set."
  (* standard (or (parse-integer (or (uiop:getenv "TUATARA_SEARCH_ROUNDS") "") :junk-allowed t) 1)))

(defparameter *exact-sizes* '((nil nil) (1 1) (2 3) (7 5) (16 11))
  "The window and piece sizes a random text is searched at, NIL for the
standard ones: small ones, so that every match crosses an edge at one of them.")

(defmacro with-exact-sizes ((sizes) &body body)
  "Run BODY with the window and piece sizes SIZES, one of *EXACT-SIZES*."
  `(let* ((given ,sizes)
          (tuatara.syntax:*serial-window* (or (first given) tuatara.syntax:*serial-window*))
          (tuatara.syntax:*parallel-piece* (or (second given) tuatara.syntax:*parallel-piece*)))
     ,@body))

(defun exact-pick (vector)
  "One element of VECTOR at random."
  (aref vector (random (length vector))))

;;; the text of a random round: units, each a character or an octet that is part of none

(defun unit-octets (unit)
  "The octets of UNIT, a character or an octet standing for no character."
  (if (characterp unit)
      (sb-ext:string-to-octets (string unit) :external-format :utf-8)
      (vector unit)))

(defun units-octets (units)
  "The octets of UNITS, one after another, and as a second value where each
unit starts, the length of all last."
  (let ((offsets (make-array (1+ (length units)) :element-type 'fixnum))
        (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for unit across units for i from 0
          do (setf (aref offsets i) (fill-pointer out))
             (loop for octet across (unit-octets unit) do (vector-push-extend octet out)))
    (setf (aref offsets (length units)) (fill-pointer out))
    (values (coerce out '(simple-array (unsigned-byte 8) (*))) offsets)))

(defparameter *exact-case-classes*
  (mapcar (lambda (codes) (mapcar #'code-char codes))
          '((#x61 #x41) (#x62 #x42) (#x65 #x45) (#xE9 #xC9) (#x3C3 #x3A3 #x3C2) (#xDF #x1E9E) (#x69 #x49)
            (#x6B #x4B #x212A) (#x73 #x53 #x17F)))
  "The characters of the random texts that Unicode simple case folding makes
one, written out; the capital I with a dot and the dotless i are with none.")

(defun exact-same-p (a b fold)
  "True when the units A and B are the same, with FOLD letter case ignored as
*EXACT-CASE-CLASSES* has it."
  (or (eql a b)
      (and fold (characterp a) (characterp b)
           (some (lambda (class) (and (member a class) (member b class))) *exact-case-classes*)
           t)))

(defun plain-at-p (units needle at fold)
  "True when NEEDLE, a string, stands at unit AT of UNITS."
  (and (<= (+ at (length needle)) (length units))
       (loop for i from 0 below (length needle)
             always (exact-same-p (aref units (+ at i)) (char needle i) fold))))

(defun plain-matches (units offsets needle fold)
  "Every match of NEEDLE in UNITS, one after the other without overlapping, as
\(START END) octet offsets."
  (let ((out '()) (i 0))
    (loop while (< i (length units))
          do (if (plain-at-p units needle i fold)
                 (progn (push (list (aref offsets i) (aref offsets (+ i (length needle)))) out)
                        (incf i (length needle)))
                 (incf i)))
    (nreverse out)))

;;; what the editor finds, each way

(defun expected-stepped-back (matcher wanted octets size)
  "What stepping back through the SIZE octets of OCTETS with MATCHER finds:
the matches WANTED of one scan from the start, but the one of no length at the
end; for literal text the nearest that starts before each place, which visits
matches that overlap, too."
  (if (eq (tuatara.defaults::matcher-kind matcher) :literal)
      (let* ((needle (to-octets (tuatara.defaults::matcher-pattern matcher)))
             (length (length needle))
             (out '()) (place size))
        (loop for at = (search needle octets :from-end t :end2 (min size (+ place length -1))
                                             :test (lambda (a b) (ascii-same-octet-p a b matcher)))
              while (and at (plusp length))
              do (push (list at (+ at length)) out)
                 (setf place at))
        out)
      (remove size wanted :key #'first)))

(defun ascii-same-octet-p (a b matcher)
  "True when the octets A and B are the same for MATCHER, ASCII case ignored
when it ignores case."
  (if (tuatara.defaults::matcher-fold matcher)
      (char-equal (code-char a) (code-char b))
      (= a b)))

(defun editor-lines (rope matcher)
  "Where the lines of ROPE start that a filter for MATCHER leaves."
  (let* ((filter (tuatara.defaults::make-search-filter "x"))
         (size (tuatara.text:rope-octet-length rope)))
    (setf (tuatara.defaults::search-filter-matcher filter) matcher)
    (runs-starts rope (tuatara.defaults::lines-matching (list filter) rope (runs-of (list (list 0 size))) nil) nil nil)))

(defun lines-of-matches (octets matches)
  "Where the lines of OCTETS, ended by newlines alone, start that any of
MATCHES, (START END), lies on; an empty match after the last newline lies on
none."
  (let ((starts '()) (length (length octets)))
    (loop for start = 0 then (1+ newline)
          for newline = (position 10 octets :start start)
          for end = (or newline length)
          when (and (< start length)
                    (some (lambda (m)
                            (destructuring-bind (s e) m
                              (and (<= s end) (>= (max s (1- e)) start))))
                          matches))
            do (push start starts)
          while newline)
    (nreverse starts)))

(defun editor-all-ways (rope matcher)
  "What gathering for a replacement, counting and stepping forward give for
MATCHER in ROPE."
  (list (matcher-matches rope matcher)
        (tuatara.defaults::count-line-matches rope matcher 0 (tuatara.text:rope-octet-length rope))
        (stepped-matches rope matcher t)))

(defun first-apart (wanted found)
  "NIL when the lists WANTED and FOUND are EQUAL, else where they part and what
each holds there."
  (unless (equal wanted found)
    (let ((at (or (mismatch wanted found :test #'equal) 0)))
      (list :at at :wanted (nth at wanted) :found (nth at found)
            :counts (list (length wanted) (length found))))))

;;; plain text

(defparameter *exact-letters*
  (concatenate 'vector
               (mapcar #'code-char '(#x61 #x61 #x41 #x62 #x65 #xE9 #xC9 #x3C3 #x3A3 #x3C2 #xDF #x1E9E #x69 #x49
                                     #x130 #x131 #x6B #x212A #x73 #x17F #x301 #xA0 0 #x20 #x1F600)))
  "The characters random literal texts and needles are made of: letters whose
other case has another length, a combining accent, a no-break space, NUL.")

(defun random-units (length &key (breaks t) (raw t))
  "LENGTH units of *EXACT-LETTERS*, with BREAKS line ends of every kind among
them, with RAW octets that are part of no character."
  (coerce (loop repeat length
                collect (let ((r (random 20)))
                          (cond ((and breaks (< r 2)) #\Newline)
                                ((and breaks (= r 2)) #\Return)
                                ((and raw (= r 3)) (if (zerop (random 2)) #xFF #xFE))
                                ((< r 11) (exact-pick #(#\a #\a #\b #\A)))
                                (t (exact-pick *exact-letters*)))))
          'simple-vector))

(defun random-needle (units)
  "A needle of one to four characters for UNITS: more often than not a piece of
them, so that it is there to find; never a line end or a lone octet."
  (flet ((fit-p (unit) (and (characterp unit) (not (find unit '(#\Newline #\Return))))))
    (let ((n (1+ (random 4))))
      (or (and (plusp (random 4)) (> (length units) n)
               (let ((piece (let ((at (random (- (length units) n)))) (subseq units at (+ at n)))))
                 (and (every #'fit-p piece) (coerce piece 'string))))
          (coerce (loop repeat (min n 3) collect (if (zerop (random 2)) #\a (exact-pick *exact-letters*))) 'string)))))

(define-test (search-agreement-exact literals-as-a-plain-scan)
  ;; plain text, case kept and ignored, over texts of letters of every length, lone octets and NUL: the matches
  ;; gathered, counted and stepped, the next from anywhere, the one before, and the lines a filter leaves
  (let ((*random-state* (sb-ext:seed-random-state 20261225))
        (wrong '()) (found 0))
    (dotimes (round (exact-rounds 1500))
      (let* ((units (random-units (random 60)))
             (needle (random-needle units))
             (fold (zerop (random 2))))
        (multiple-value-bind (octets offsets) (units-octets units)
          (let* ((rope (tuatara.text:octets->rope octets))
                 (matcher (tuatara.defaults::make-pattern-matcher needle :regex nil :fold fold))
                 (wanted (plain-matches units offsets needle fold))
                 (starts (loop for i from 0 below (length units)
                               when (plain-at-p units needle i fold) collect i)))
            (incf found (length wanted))
            (dolist (sizes *exact-sizes*)
              (with-exact-sizes (sizes)
                (let ((ways (editor-all-ways rope matcher)))
                  (unless (equal ways (list wanted (length wanted) wanted))
                    (push (list round needle fold sizes units (first-apart wanted (first ways)) ways) wrong)))
                (loop repeat 6
                      for i = (random (1+ (length units)))
                      for at = (aref offsets i)
                      for next = (find i starts :test #'<=)
                      ;; literal text back from a place finds the nearest; a needle found as a pattern, as a pattern
                      ;; does, the last of the matches one scan from the start has that ends there
                      for before = (if (eq (tuatara.defaults::matcher-kind matcher) :literal)
                                       (find-if (lambda (s) (<= (+ s (length needle)) i)) starts :from-end t)
                                       (let ((match (find at wanted :key #'second :from-end t :test #'>=)))
                                         (and match (position (first match) offsets))))
                      do (let ((forward (tuatara.defaults::matcher-search rope matcher at (length octets)
                                                                           :bound (length octets)))
                               (back (tuatara.defaults::matcher-search rope matcher at 0 :forward nil)))
                           (unless (eql forward (and next (aref offsets next)))
                             (push (list round :forward needle fold sizes units at forward) wrong))
                           ;; a match whose characters are longer than the needle's may end past the place
                           (unless (or (eql back (and before (aref offsets before)))
                                       (find-if (lambda (s)
                                                  (and (eql back (aref offsets s)) (< s i)
                                                       (/= (- (aref offsets (+ s (length needle))) back)
                                                           (length (to-octets needle)))))
                                                starts))
                             (push (list round :backward needle fold sizes units at back) wrong))))))
            (let ((lines (lines-of-matches octets wanted)))
              (unless (or (find #\Return units) (equal lines (editor-lines rope matcher)))
                (push (list round :filter needle fold units lines (editor-lines rope matcher)) wrong)))))))
    (is = 0 (length wrong) "seed 20261225: ~s" (car (last wrong)))
    (true (> found (exact-rounds 200)) "the needles are found: ~d" found)))

;;; regular expressions

(defparameter *exact-atoms*
  #("a" "a" "a" "b" "b" "c" "1" " " "é" "[ab]" "[^a]" "[^a\\n]" "." "\\d" "\\w" "\\s" "\\W" "\\S" "\\n")
  "What one character of a random pattern may be.")

(defun random-regex ()
  "A random regular expression as a string, of the syntax the editor and
cl-ppcre read alike; a second value true when it has a capital letter."
  (let ((groups 0) (capital nil) (out (make-string-output-stream)))
    (labels ((atom-of ()
               (if (zerop (random 40))
                   (progn (setf capital t) "A")
                   (exact-pick *exact-atoms*)))
             (quantifier ()
               (if (< (random 5) 2)
                   (concatenate 'string (exact-pick #("*" "+" "?" "{2}" "{1,3}" "{2,}" "{0,2}"))
                                (if (zerop (random 3)) "?" ""))
                   ""))
             (plain (n) (format nil "~{~a~}" (loop repeat n collect (atom-of))))
             (item ()
               (case (random 14)
                 (0 (exact-pick #("^" "$" "\\b" "\\B" "\\A" "\\z")))
                 (1 (let* ((first (plain 1))
                           (other (if (zerop (random 2)) (concatenate 'string first (plain 1)) (plain 1))))
                      (incf groups)
                      (format nil "(~a|~a)~a" first other (quantifier))))
                 (2 (format nil "(?:~a|~a)~a" (plain 2) (plain 1) (quantifier)))
                 (3 (format nil "(?~a~a)" (exact-pick #("=" "!")) (plain (1+ (random 2)))))
                 (4 (format nil "(?<~a~a)" (exact-pick #("=" "!"))
                            (exact-pick #("a" "b" "ab" "\\n" "[ab]" "a " "\\d" "c\\n"))))
                 (5 (if (plusp groups)
                        (format nil "\\~d" (1+ (random groups)))
                        (progn (incf groups) (format nil "(~a)" (plain 1)))))
                 (t (concatenate 'string (atom-of) (quantifier))))))
      (loop repeat (1+ (random 4)) do (write-string (item) out))
      (values (get-output-stream-string out) capital))))

(defun random-regex-text ()
  "A random text for RANDOM-REGEX: few letters, so that matches are many."
  (coerce (loop repeat (1+ (random 30))
                collect (exact-pick #(#\a #\a #\a #\b #\b #\c #\A #\B #\1 #\Space #\Newline #\Newline #\é #\É)))
          'string))

(defun scan-reference (pattern text fold &optional (low 0) (high (length text)))
  "Every match of PATTERN, given to cl-ppcre as written, in TEXT from character
LOW up to HIGH, seeing no text past HIGH, empty ones too: (START END GROUPS)
in characters, one character on after an empty one. Just after a last newline
there is no line, so no empty match."
  (let ((scanner (cl-ppcre:create-scanner pattern :multi-line-mode t :case-insensitive-mode fold))
        (seen (subseq text 0 high))
        (from low)
        (out '()))
    (loop while (<= from high)
          do (multiple-value-bind (s e starts ends) (cl-ppcre:scan scanner seen :start from :real-start-pos 0)
               (unless s (return))
               (unless (and (= s e high) (plusp high) (char= (char seen (1- high)) #\Newline))
                 (push (list s e (map 'list (lambda (a z) (and a (subseq seen a z))) starts ends)) out))
               (setf from (if (= s e) (1+ s) e))))
    (nreverse out)))

(defun random-regex-case ()
  "A random text and pattern the editor takes: the text, the pattern, whether
case is ignored and the matcher; a pattern it refuses is passed over, once it
has said why."
  (loop
    (let ((text (random-regex-text)))
      (multiple-value-bind (pattern capital) (random-regex)
        (multiple-value-bind (matcher why) (tuatara.defaults::make-pattern-matcher pattern :regex t)
          (cond (matcher (return (values text pattern (not capital) matcher)))
                (t (assert (and (stringp why) (plusp (length why))) () "~s refused without words" pattern))))))))

(define-test (search-agreement-exact patterns-as-a-plain-scan)
  ;; random patterns of classes, alternation, greedy, lazy and counted repeats, groups met again, anchors, word
  ;; edges and lookarounds: every way of searching finds what cl-ppcre finds in the whole text
  (let ((*random-state* (sb-ext:seed-random-state 20261226))
        (wrong '()) (found 0) (seen '()))
    (dotimes (round (exact-rounds 3000))
      (multiple-value-bind (text pattern fold matcher) (random-regex-case)
        (let* ((scanned (make-scanned text))
               (offsets (scanned-offsets scanned))
               (rope (tuatara.text:string->rope text))
               (size (tuatara.text:rope-octet-length rope))
               (wanted (mapcar (lambda (m) (list (aref offsets (first m)) (aref offsets (second m))))
                               (scan-reference pattern text fold))))
          (incf found (length wanted))
          (flet ((fault (&rest what) (push (list* round pattern text what) wrong)))
            (dolist (sizes *exact-sizes*)
              (with-exact-sizes (sizes)
                (let ((ways (editor-all-ways rope matcher)))
                  (unless (equal ways (list wanted (length wanted) wanted))
                    (fault sizes (first-apart wanted (first ways)) :count (second ways)
                           (first-apart wanted (third ways)))))
                (let ((back (stepped-matches rope matcher nil)))
                  (let ((expected (expected-stepped-back matcher wanted (to-octets text) size)))
                    (unless (equal back expected)
                      (fault sizes :stepped-back (first-apart expected back)))))
                (loop repeat 4
                      for i = (random (1+ (length text)))
                      for at = (aref offsets i)
                      for next = (first (scan-reference pattern text fold i))
                      for before = (find at wanted :key #'first :from-end t :test #'>)
                      do (let ((forward (tuatara.defaults::matcher-search rope matcher at size :bound size))
                               (back (tuatara.defaults::matcher-search rope matcher at 0 :forward nil :bound size)))
                           (unless (eql forward (and next (aref offsets (first next))))
                             (fault sizes :next-from at forward))
                           (unless (or (eq (tuatara.defaults::matcher-kind matcher) :literal) (eql back (first before)))
                             (fault sizes :before at back (first before)))))))
            ;; what is shaded and what lines a filter leaves
            (let ((shaded (tuatara.defaults::matcher-shading rope matcher (list (cons 0 size)) :high size))
                  (changes (mapcar (lambda (m)
                                     (destructuring-bind (s e) m
                                       (list s (if (< s e) e (min size (1+ s))))))
                                   wanted)))
              (unless (equal shaded changes) (fault :shaded (first-apart changes shaded))))
            (let ((lines (lines-of-matches (to-octets text) wanted))
                  (left (editor-lines rope matcher)))
              (unless (equal lines left) (fault :filter lines left)))))))
    (format t "~&~{FAULT ~s~%~}" (loop for w in (reverse wrong) unless (find (second w) seen :test (function string=)) collect (progn (push (second w) seen) w)))
    (is = 0 (length wrong) "seed 20261226: ~s" (car (last wrong)))
    (true (> found (exact-rounds 1500)) "the patterns are found: ~d" found)))


;;; matches laid across what a search reads at a time

(defparameter *exact-plants*
  '(("needle" "needle" nil) ("é€😀é" "é€😀é" nil) ("aaa" "aaaaaaa" nil)
    ("Q(?=Y1)" "QY1" t) ("(?<=K1)ea" "K1ea" t) ("(?<!K)ea1" "Jea1" t) ("Q(?!Y2)" "QY1" t)
    ("(ab)\\d\\1" "ab7ab" t) ("(\\w)\\1\\1" "zzz" t) ("o\\nf" "o~f" t) ("Q[^,]*Y" "Q.~..~Y," t)
    ("q$" "q~" t) ("^zz" "~zz" t) ("\\bQ1\\b" " Q1 " t) ("QY*?1" "QYYY1" t) ("Q(?:Y1|Y1Y2)" "QY1Y2" t))
  "Each (PATTERN PLANTED REGEX): what is searched for, what is put across the
edges for it, a ~ standing for a line end, and whether PATTERN is a regular
expression.")

(defun planted-text (planted edge lines)
  "A text of dots with PLANTED put at every offset about a multiple of EDGE
where it lies before, on, across and after it, one offset to a multiple; with
LINES, a line end every 50 characters of the filler, else none but
PLANTED's own."
  (let* ((planted (substitute #\Newline #\~ planted))
         (length (length (to-octets planted)))
         (deltas (loop for d from (- (1+ length)) to 1 collect d))
         (size (* edge (+ 2 (length deltas))))
         (dots (make-string size :initial-element #\.))
         (at 0))
    (when lines
      (loop for i from 49 below size by 50 do (setf (char dots i) #\Newline)))
    ;; PLANTED's characters beyond ASCII take more octets than one: the offsets are counted in octets
    (with-output-to-string (o)
      (loop for delta in deltas
            for k from 1
            for start = (+ (* k edge) delta)
            for filler = (- start at)
            do (write-string dots o :start 0 :end filler)
               (write-string planted o)
               (setf at (+ start length)))
      (write-string dots o :start 0 :end 100))))

(defun listed-line-numbers (lines)
  "The numbers of the lines a search of files listed, as CORPUS-LINES lists them."
  (mapcar #'second lines))

(defun files-line-numbers (rope pattern)
  "The numbers of the lines of ROPE's text a search of files lists for PATTERN,
from memory and from a file on disk, two values."
  (let ((corpus (tuatara.defaults::make-file-corpus rope (vector "x.txt") (vector 0) "/tmp/")))
    (values (listed-line-numbers (tuatara.defaults::corpus-lines corpus pattern :most 1000000))
            (uiop:with-temporary-file (:stream s :pathname file :direction :output :element-type '(unsigned-byte 8))
              (write-sequence (tuatara.text:rope-octets rope) s)
              (finish-output s)
              (mapcar (lambda (candidate) (second (tuatara.command::candidate-value candidate)))
                      (tuatara.defaults::lines-on-disk (uiop:native-namestring file) "x.txt" "/tmp/" pattern
                                                       :most 1000000))))))

(define-test (search-agreement-exact matches-across-edges)
  ;; a match before, on, across and after each edge of the windows and pieces a search reads, its lookahead,
  ;; lookbehind or back reference across the edge too, in a text of lines and in one long line
  :time-limit 600
  (dolist (edge '(4096 65536))
    (dolist (plant *exact-plants*)
      (destructuring-bind (pattern planted regex) plant
        (dolist (lines '(t nil))
          (let* ((text (planted-text planted edge lines))
                 (scanned (make-scanned text))
                 (offsets (scanned-offsets scanned))
                 (rope (tuatara.text:string->rope text))
                 (octets (to-octets text))
                 (matcher (tuatara.defaults::make-pattern-matcher pattern :regex regex))
                 (wanted (mapcar (lambda (m) (list (aref offsets (first m)) (aref offsets (second m))))
                                 (scan-reference (if regex pattern (cl-ppcre:quote-meta-chars pattern)) text nil)))
                 (wanted-lines (lines-of-matches octets wanted))
                 (numbers (loop for start in wanted-lines
                                collect (1+ (count 10 octets :end start)))))
            (true (> (length wanted) 3) "~s is planted" pattern)
            (let ((tuatara.syntax:*serial-window* edge) (tuatara.syntax:*parallel-piece* edge)
                  (tuatara.defaults::*search-disk-piece* edge) (tuatara.defaults::*filter-piece* edge))
              (let ((ways (editor-all-ways rope matcher)))
                (false (first-apart wanted (first ways)) "~s gathered, edge ~d, lines ~a" pattern edge lines)
                (is = (length wanted) (second ways) "~s counted, edge ~d, lines ~a" pattern edge lines)
                (false (first-apart wanted (third ways)) "~s stepped, edge ~d, lines ~a" pattern edge lines))
              (false (first-apart (expected-stepped-back matcher wanted octets (length octets))
                                  (stepped-matches rope matcher nil))
                     "~s stepped back, edge ~d, lines ~a" pattern edge lines)
              (false (first-apart wanted-lines (editor-lines rope matcher))
                     "~s filtered, edge ~d, lines ~a" pattern edge lines)
              (multiple-value-bind (memory disk) (files-line-numbers rope (if regex pattern
                                                                              (cl-ppcre:quote-meta-chars pattern)))
                (false (first-apart numbers memory) "~s in files, edge ~d, lines ~a" pattern edge lines)
                (false (first-apart numbers disk) "~s in a file on disk, edge ~d, lines ~a"
                       pattern edge lines)))))))))

;;; lines and records hidden or deleted by what they hold

(defmacro with-octets-session ((editor f path) (text keys &key (type "csv")) &body body)
  "Run BODY after KEYS typed in a buffer visiting a file of TYPE that holds
TEXT, a string that may hold raw bytes: EDITOR the session's, F its frontend,
PATH the file."
  `(uiop:with-temporary-file (:pathname ,path :type ,type)
     (with-open-file (out ,path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
       (write-sequence (tuatara.text:string-octets ,text) out))
     (multiple-value-bind (,f ,editor)
         (run-keys ,keys :file (uiop:native-namestring ,path) :width 200 :height 16)
       (declare (ignorable ,f ,editor))
       (let ((tuatara.command:*editor* ,editor))
         (unwind-protect (progn ,@body)
           (tuatara.buffer:kill-buffer (exact-buffer ,editor)))))))

(defun exact-buffer (editor)
  "The buffer EDITOR's window shows."
  (tuatara.display:window-buffer (tuatara.command:editor-window editor)))

(defun buffer-lines-shown (buffer)
  "The lines of BUFFER, each with its line end, that no search filter hides."
  (let ((text (tuatara.buffer:buffer-string buffer))
        (bounds (tuatara.display:hidden-bounds buffer))
        (octet 0))
    (with-output-to-string (out)
      (loop for start = 0 then next
            while (< start (length text))
            for newline = (position #\Newline text :start start)
            for next = (if newline (1+ newline) (length text))
            for line = (subseq text start next)
            do (unless (and bounds
                            (loop for i from 0 below (length bounds) by 2
                                  ;; a range from the very start hides the lines up to its end
                                  thereis (if (zerop (aref bounds i))
                                              (< octet (aref bounds (1+ i)))
                                              (< (aref bounds i) octet (1+ (aref bounds (1+ i)))))))
                 (write-string line out))
               (incf octet (length (tuatara.text:string-octets line)))))))

(defparameter *record-values*
  (vector "" "a" "a" "b b" "ab" "x,y" "say \"hi\"" (format nil "one~%two") "é" "ß" (string (code-char 1))
          (string (tuatara.text:raw-byte-char #xFF)) "A" (make-string 3000 :initial-element #\z))
  "What a field of a random record may hold: separators, quotes, a line end,
a control character, an octet that is no UTF-8, a long value.")

(defun csv-field (value)
  "VALUE as a field of a comma-separated file, quoted where it must be."
  (if (find-if (lambda (c) (member c '(#\, #\" #\Newline #\Return))) value)
      (format nil "\"~a\"" (cl-ppcre:regex-replace-all "\"" value "\"\""))
      value))

(defun random-records-of-csv (crlf)
  "A random file of records: its header, and each record (TEXT NAME NOTE),
TEXT as written with its line end, the values of its second and third field
beside it; the last record now and then with none."
  (let* ((end (if crlf (format nil "~c~c" #\Return #\Newline) (string #\Newline)))
         (count (+ 2 (random 8)))
         (records (loop for i below count
                        for name = (exact-pick *record-values*)
                        for note = (exact-pick *record-values*)
                        for last = (and (= i (1- count)) (zerop (random 3)))
                        ;; in a CR LF file a line end inside a field is one too
                        for n = (if crlf (cl-ppcre:regex-replace-all "\\n" name end) name)
                        for m = (if crlf (cl-ppcre:regex-replace-all "\\n" note end) note)
                        collect (list (format nil "~d,~a,~a~a" i (csv-field n) (csv-field m) (if last "" end)) n m))))
    (values (format nil "id,name,note~a" end) records)))

(defparameter *record-patterns*
  '((nil "a") (nil "b b") (nil "zzz") (nil "é") (nil "1") (nil "x,y") (nil "two") (nil "^\\d+,a") (nil "b$")
    (nil "one\\ntwo") (nil "a|é") (nil "[^,]*,,")
    ("name" "a") ("name" "^a$") ("name" "b b") ("name" "x,y") ("name" "one") ("name" "^$") ("note" "\"hi\"")
    ("note" "é|ß") ("note" "^[^a]*$") ("note" "two$"))
  "What random records are kept, deleted, shown and hidden by: (COLUMN
PATTERN), no COLUMN for the whole record.")

(defun records-matched (header records column pattern)
  "Those of RECORDS, after HEADER, that PATTERN, given to cl-ppcre as written,
is found in; case ignored, as a pattern without a capital has it. With COLUMN,
in that field's value. Without, in the whole text: a record is found when a
match lies on any of its lines, as flush-lines has it, so that one running
over a line end finds the record before it too."
  (let* ((scanner (cl-ppcre:create-scanner pattern :multi-line-mode t :case-insensitive-mode t))
         (plain (mapcar (lambda (text) (remove #\Return text)) (cons header (mapcar #'first records))))
         (whole (format nil "~{~a~}" plain))
         (matches (scan-reference pattern whole t))
         (start (length (first plain))))
    (loop for record in records
          for text in (rest plain)
          for end = (+ start (length text) (if (char= (char text (1- (length text))) #\Newline) -1 0))
          when (if column
                   (cl-ppcre:scan scanner (remove #\Return (if (equal column "name") (second record) (third record))))
                   (some (lambda (m) (and (<= (first m) end) (>= (max (first m) (1- (second m))) start))) matches))
            collect record
          do (incf start (length text)))))

(defun exact-file-octets (path)
  "The octets of the file at PATH."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun typed-text (text)
  "TEXT, a pattern, as the keys that type it."
  (format nil "~{~a~^ ~}" (map 'list (lambda (c) (if (char= c #\Space) "SPC" (string c))) text)))

(defun record-keys (key column pattern)
  "The keys of the command on C-x / KEY for PATTERN tried on COLUMN, NIL the
whole record."
  (format nil "C-x / ~a ~@[~a ~]RET ~a RET" key (and column (typed-text column)) (typed-text pattern)))

(define-modal-test (search-agreement-exact records-hidden-and-deleted-as-a-model)
  ;; random records with quoted separators, quotes and line ends, control characters, raw bytes, CR LF and a last line with no end:
  ;; show and hide share the records out between them, filters stack, keep and delete leave just the records
  ;; named, one undo gives back the very octets, and saving while filtered writes every record
  :time-limit 600
  (let ((*random-state* (sb-ext:seed-random-state 20261227)))
    (dotimes (round (exact-rounds 30))
      (let ((crlf (zerop (random 3))))
        (multiple-value-bind (header records) (random-records-of-csv crlf)
          (destructuring-bind ((column pattern) (other-column other)) (list (exact-pick (coerce *record-patterns* 'vector))
                                                                            (exact-pick (coerce *record-patterns* 'vector)))
            (let* ((text (format nil "~a~{~a~}" header (mapcar #'first records)))
                   (matching (records-matched header records column pattern))
                   (rest (remove-if (lambda (r) (member r matching)) records))
                   ;; a filter after another looks at the text whole, and leaves what both leave
                   (both (remove-if-not (lambda (r) (member r (records-matched header records other-column other)))
                                        rest)))
              (flet ((of (records) (format nil "~a~{~a~}" header (mapcar #'first records)))
                     (words () (format nil "seed 20261227, round ~d, ~a ~s then ~a ~s~:[~;, CR LF~]: ~s"
                                       round column pattern other-column other crlf text)))
                (flet ((shown-after (keys wanted what)
                         (with-octets-session (editor f path) (text keys)
                           (let ((b (exact-buffer editor)))
                             (is string= wanted (buffer-lines-shown b) "~a; ~a" what (words))
                             (is string= text (tuatara.buffer:buffer-string b) "text ~a; ~a" what (words)))))
                       (deleted-after (keys wanted what)
                         (with-octets-session (editor f path) (text keys)
                           (is string= wanted (session-text editor) "~a; ~a" what (words)))
                         (with-octets-session (editor f path) (text (concatenate 'string keys " u"))
                           (is equalp (tuatara.text:string-octets text)
                               (tuatara.text:rope-octets (tuatara.buffer:buffer-text (exact-buffer editor)))
                               "undone ~a; ~a" what (words)))))
                  (shown-after (record-keys "f" column pattern) (of matching) "shown")
                  (shown-after (record-keys "h" column pattern) (of rest) "hidden")
                  (shown-after (format nil "~a ~a" (record-keys "h" column pattern)
                                       (record-keys "f" other-column other))
                               (of both) "hidden then shown")
                  (shown-after (format nil "~a M-x ~a RET" (record-keys "h" column pattern)
                                       (typed-text "search-filter-remove-all"))
                               text "all shown again")
                  (deleted-after (record-keys "d" column pattern) (of rest) "deleted")
                  (deleted-after (record-keys "k" column pattern) (of matching) "kept")
                  (with-octets-session (editor f path)
                      (text (format nil "~a M-x n o t - m o d i f i e d RET C-u M-x n o t - m o d i f i e d RET C-x C-s"
                                    (record-keys "h" column pattern)))
                    (is equalp (tuatara.text:string-octets text) (exact-file-octets path) "saved; ~a" (words))))))))))))

(defun random-plain-text (crlf)
  "Random lines for keep-lines and the like: repeats, empty lines, a control
character, a raw byte, a long line; the last now and then with no end."
  (let* ((end (if crlf (format nil "~c~c" #\Return #\Newline) (string #\Newline)))
         (lines (loop repeat (+ 1 (random 10))
                      collect (exact-pick (vector "" "" "a" "a" "A" "ab" "b a" "cab" "é" "a " " a"
                                                  (string (code-char 1)) (string (tuatara.text:raw-byte-char #xFE))
                                                  (make-string 5000 :initial-element #\b))))))
    (format nil (concatenate 'string "~{~a~^" "~}~a")
            (loop for (line . more) on lines collect (if more (concatenate 'string line end) line))
            (if (zerop (random 3)) "" end))))

(defun split-ended (text)
  "The lines of TEXT, each with its line end."
  (loop for start = 0 then next
        while (< start (length text))
        for newline = (position #\Newline text :start start)
        for next = (if newline (1+ newline) (length text))
        collect (subseq text start next)))

(defun lines-matched (text pattern)
  "For each line of TEXT, true when a match of PATTERN, found by one scan of the
whole text with its line ends written as newlines, lies on it."
  (let* ((lines (split-ended text))
         (plain (format nil "~{~a~}" (mapcar (lambda (line) (remove #\Return line)) lines)))
         (matches (scan-reference pattern plain t))
         (start 0))
    (loop for line in lines
          for length = (length (remove #\Return line))
          for ended = (and (plusp length) (char= (char line (1- (length line))) #\Newline))
          collect (let ((end (+ start length (if ended -1 0))))
                    (prog1 (and (some (lambda (m)
                                        (destructuring-bind (s e groups) m
                                          (declare (ignore groups))
                                          (and (<= s end) (>= (max s (1- e)) start))))
                                      matches)
                                t)
                      (incf start length))))))

(defun deduplicated (text variant)
  "TEXT with all but one of each set of identical lines gone, as
delete-duplicate-lines says for VARIANT, its prefix argument: NIL the first
kept, 4 the last, 16 only a repeat of the line before, 64 blank lines all
kept."
  (let* ((lines (split-ended text))
         (keys (mapcar (lambda (line) (string-right-trim '(#\Return #\Newline) line)) lines)))
    (format nil "~{~a~}"
            (loop for line in lines
                  for key in keys
                  for i from 0
                  unless (case variant
                           (4 (find key keys :start (1+ i) :test #'string=))
                           (16 (and (plusp i) (string= key (nth (1- i) keys))))
                           (64 (and (plusp (length key)) (find key keys :end i :test #'string=)))
                           (t (find key keys :end i :test #'string=)))
                  collect line))))

(define-modal-test (search-agreement-exact lines-deleted-as-a-model)
  ;; keep-lines, flush-lines and delete-duplicate-lines on random lines, literal and regex, matches over line ends
  ;; too: just the lines named go, and one undo gives back the very octets
  :time-limit 600
  (let ((*random-state* (sb-ext:seed-random-state 20261228)))
    (dotimes (round (exact-rounds 30))
      (let* ((crlf (zerop (random 3)))
             (text (random-plain-text crlf))
             (pattern (exact-pick #("a" "ab" "^a" "a$" "^$" "é" "\\s+a" "a\\nab" "a\\n" "b{100,}" " " "a|é" "\\ba\\b")))
             (matched (lines-matched text pattern))
             (variant (exact-pick #(nil 4 16 64))))
        (flet ((check (keys wanted what)
                 (with-octets-session (editor f path) (text keys :type "txt")
                   (is string= wanted (session-text editor) "~a; seed 20261228, round ~d, ~s~:[~;, CR LF~]: ~s"
                       what round pattern crlf text))
                 (with-octets-session (editor f path) (text (concatenate 'string keys " u") :type "txt")
                   (is equalp (tuatara.text:string-octets text)
                       (tuatara.text:rope-octets (tuatara.buffer:buffer-text (exact-buffer editor)))
                       "undone ~a; seed 20261228, round ~d, ~s: ~s" what round pattern text))))
          ;; where matches run over a line's end it is asked: yes
          (with-questions (prompts t)
            (loop for (command keep) in '(("flush-lines" nil) ("keep-lines" t))
                  do (check (format nil "C-x h M-x ~a RET ~a RET" (typed-text command) (typed-text pattern))
                            (format nil "~{~a~}" (loop for line in (split-ended text)
                                                       for match in matched
                                                       when (eq keep match) collect line))
                            command)))
          (check (format nil "C-x h ~@[~a ~]M-x ~a RET"
                         (case variant (4 "C-u") (16 "C-u C-u") (64 "C-u C-u C-u"))
                         (typed-text "delete-duplicate-lines"))
                 (deduplicated text variant) (format nil "duplicates ~a" variant)))))))

(define-modal-test (search-agreement-exact hidden-lines-never-changed)
  ;; with records hidden by a pattern, literal or regex, no command that goes by what lines hold changes or
  ;; deletes a hidden one, or any other in the same step: it is refused and said
  (let ((text (format nil "name,n~%apple,1~%kiwi,2~%apple,1~%banana,3~%kiwi,2~%")))
    (dolist (hide '("apple" "^a.*1$"))
      (dolist (keys (list "C-x h M-x f l u s h - l i n e s RET RET 1 RET"
                          "C-x h M-x k e e p - l i n e s RET RET k i w i RET"
                          "C-x / d RET 1 RET"
                          "C-x / k RET k i w i RET"
                          "C-x h M-x d e l e t e - d u p l i c a t e - l i n e s RET"
                          "C-x h M-x s o r t - l i n e s RET"
                          "C-x h r r , / ; RET"
                          "C-x h r q , / ; RET !"))
        (with-octets-session (editor f path)
            (text (format nil "~a ~a" (record-keys "h" nil hide) keys))
          (is string= text (session-text editor) "~s with ~s hidden" keys hide)
          (true (tuatara.frontend.fake:fake-frame-showing f "That would change lines the search filters hide")
                "~s with ~s hidden is said" keys hide))))))

(define-modal-test (search-agreement-exact unusable-pattern-hides-and-deletes-nothing)
  ;; a pattern that does not compile is said in words: nothing is deleted or hidden, and nothing is said to be
  ;; found none
  (let ((text (format nil "name,n~%a(,1~%kiwi,2~%")))
    (dolist (pattern '("(" "[" "*a" "(?<=a+)b" "a{3,1}" "x(?:ab){5,2}?"
                       "[z-a]" "[acegikmoz-b]" "k(?:i|[^acegikmoz-b])"))
      (dolist (keys (list (format nil "C-x h M-x f l u s h - l i n e s RET RET ~a RET" (typed-text pattern))
                          (format nil "C-x h M-x k e e p - l i n e s RET RET ~a RET" (typed-text pattern))
                          (record-keys "d" nil pattern)
                          (record-keys "k" nil pattern)
                          (record-keys "h" nil pattern)
                          (record-keys "f" nil pattern)
                          (format nil "C-x h r r ~a / x RET" (typed-text pattern))))
        (with-octets-session (editor f path) (text keys)
          (let ((b (exact-buffer editor)))
            (is string= text (tuatara.buffer:buffer-string b) "~s" keys)
            (false (tuatara.display:hidden-bounds b) "~s hides nothing" keys)
            (false (some (lambda (words) (tuatara.frontend.fake:fake-frame-showing f words))
                         '("Deleted 0" "Replaced 0" "Nothing matched" "0 of "))
                   "~s says no count of none" keys)))))))

;;; replacement

(defun plain-case-like (matched replacement)
  "REPLACEMENT in the letter case of MATCHED, as a replacement whose pattern
ignores case writes it: all capitals when MATCHED has no small letter and a
word of two or more, a capital at each word's start when every word of
MATCHED starts with one, else as it is."
  (let ((words (cl-ppcre:all-matches-as-strings "[^\\W_]+" matched)))
    (flet ((capital-start-p (word) (upper-case-p (char word 0))))
      (cond ((and (notany #'lower-case-p matched) (some (lambda (word) (> (length word) 1)) words))
             (string-upcase replacement))
            ((and (some #'upper-case-p matched) (every #'capital-start-p words))
             (cl-ppcre:regex-replace-all "[^\\W_]+" replacement
                                         (lambda (word &rest more)
                                           (declare (ignore more))
                                           (let ((word (copy-seq word)))
                                             (setf (char word 0) (char-upcase (char word 0)))
                                             word))
                                         :simple-calls t))
            (t replacement)))))

(defun plain-expansion (parts matched groups)
  "The text PARTS, a replacement as a list of its pieces, writes for a match of
MATCHED with GROUPS: a string as it is, a number that group's text, 0 the
match, a keyword the case of what follows."
  (let ((mode nil) (once nil))
    (with-output-to-string (out)
      (dolist (part parts)
        (case part
          ((:upper-once :lower-once) (setf once part))
          ((:upper :lower :end) (setf mode (and (not (eq part :end)) part)))
          (t (loop for c across (cond ((stringp part) part)
                                      ((zerop part) matched)
                                      (t (or (nth (1- part) groups) "")))
                   do (write-char (cond (once (prog1 (if (eq once :upper-once) (char-upcase c) (char-downcase c))
                                                (setf once nil)))
                                        ((eq mode :upper) (char-upcase c))
                                        ((eq mode :lower) (char-downcase c))
                                        (t c))
                                  out))))))))

(defun random-replacement (groups)
  "A random replacement for a pattern of GROUPS groups, as typed, and as the
parts PLAIN-EXPANSION takes."
  (let ((typed '()) (parts '()))
    (loop repeat (random 4)
          do (destructuring-bind (written part)
                 (exact-pick (vector '("x" "x") '("-" "-") '("é" "é") '("&" 0) '("\\0" 0) '("\\U" :upper)
                                     '("\\L" :lower) '("\\u" :upper-once) '("\\l" :lower-once) '("\\E" :end)
                                     '("\\&" "&") '("\\n" #.(string #\Newline))
                                     (if (plusp groups)
                                         (let ((group (1+ (random (min 9 groups)))))
                                           (list (format nil "\\~d" group) group))
                                         '("y" "y"))))
               (push written typed)
               (push part parts)))
    (values (format nil "~{~a~}" (reverse typed)) (reverse parts))))

(defun plain-replaced (text matches parts fold)
  "TEXT with each of MATCHES, (START END GROUPS) in characters, replaced by what
PARTS writes for it, the case of the match followed when FOLD and PARTS set
none."
  (let ((follow (and fold (not (intersection parts '(:upper :lower :upper-once :lower-once))))))
    (with-output-to-string (out)
      (let ((at 0))
        (loop for (start end groups) in matches
              for matched = (subseq text start end)
              for new = (plain-expansion parts matched groups)
              do (write-string text out :start at :end start)
                 (write-string (if follow (plain-case-like matched new) new) out)
                 (setf at end))
        (write-string text out :start at)))))

(define-modal-test (search-agreement-exact replacements-as-a-plain-replacement)
  ;; replacing at once, and asked with ! at the first: the text after is the plain matcher's own replacement,
  ;; group references, case changes and empty matches among them, the count said is how many matched, and one
  ;; undo gives back the very octets
  :time-limit 600
  (let ((*random-state* (sb-ext:seed-random-state 20261229)))
    (dotimes (round (exact-rounds 60))
      (multiple-value-bind (text pattern fold) (random-regex-case)
        (let ((matches (scan-reference pattern text fold)))
          (multiple-value-bind (typed parts) (random-replacement (if matches (length (third (first matches))) 0))
            (let* ((wanted (plain-replaced text matches parts fold))
                   (line (typed-text (format nil "~a/~a" pattern typed)))
                   (keys (if (zerop (mod round 3))
                             (format nil "C-x h r q ~a RET !" line)
                             (format nil "C-x h r r ~a RET" line))))
              (multiple-value-bind (f editor) (run-keys-in-turns (list keys "") :text text)
                (is string= wanted (session-text editor)
                    "seed 20261229, round ~d: ~s in ~s by ~s" round (format nil "~a/~a" pattern typed) text keys)
                (when matches
                  (true (tuatara.frontend.fake:fake-frame-showing
                         f (format nil "Replaced ~d occurrence" (length matches)))
                        "~s: ~d matches said" keys (length matches))))
              (is string= text (session-text (nth-value 1 (run-keys-in-turns (list keys "u" "") :text text)))
                  "seed 20261229, round ~d, undone: ~s" round keys))))))))

;;; letters that look alike, pinned

(define-test (search-agreement-exact look-alikes-are-other-characters)
  ;; text that reads the same but is written with other characters is found only as written: a search says no
  ;; more than that, so what is pinned here is what a person looking for one of them will not find
  (let ((composed (format nil "caf~c" (code-char #xE9)))
        (decomposed (format nil "cafe~c" (code-char #x301))))
    (loop for (needle text found)
            in (list (list composed decomposed 0)
                     (list decomposed composed 0)
                     ;; the letter alone is found in the decomposed word, not in the composed
                     (list "cafe" decomposed 1)
                     (list "cafe" composed 0)
                     (list "a b" (format nil "a~cb" (code-char #xA0)) 0)
                     (list "a\\sb" (format nil "a~cb" (code-char #xA0)) 0)
                     (list "password" (format nil "pass~cword" (code-char #xAD)) 0)
                     (list "password" (format nil "pass~cword" (code-char #x200B)) 0)
                     (list "password" (format nil "p~cssword" (code-char #x430)) 0)
                     (list "-5" (format nil "~c5" (code-char #x2212)) 0)
                     (list "1" (format nil "~c" (code-char #xFF11)) 0))
          for regex = (and (find #\\ needle) t)
          for rope = (tuatara.text:string->rope text)
          for count = (tuatara.defaults::count-line-matches
                       rope (tuatara.defaults::make-pattern-matcher needle :regex regex) 0
                       (tuatara.text:rope-octet-length rope))
          do (is = found count "~s in ~s" needle (map 'list #'char-code text)))))

;;; search in files

(define-test (search-agreement-exact file-read-to-part-of-it-counted-not-searched)
  ;; a file searched from disk whose reading fails part way is counted among those not searched: the lines found
  ;; before are kept, and nothing says that the whole was looked through
  (uiop:with-temporary-file (:stream s :pathname file :direction :output :type "txt")
    (dotimes (i 3000)
      (format s "kiwi ~d~%" i))
    (finish-output s)
    (let ((reads 0))
      (sb-int:encapsulate 'tuatara.io:read-fd-at 'failing
                          (lambda (function &rest arguments)
                            (if (< (incf reads) 3) (apply function arguments) (error "a read that fails"))))
      (unwind-protect
           (let ((tuatara.defaults::*search-disk-piece* 4096) (tuatara.defaults::*search-disk-before* 64)
                 (tuatara.syntax:*regex-longest-match* 4096))
             (multiple-value-bind (found unread)
                 (tuatara.defaults::lines-on-disk (uiop:native-namestring file) "x.txt" "/tmp/" "kiwi"
                                                  :most 100000)
               (true (< 0 (length found) 3000) "~d lines found" (length found))
               (true unread "counted as not searched")))
        (sb-int:unencapsulate 'tuatara.io:read-fd-at 'failing)))))

(define-test (search-agreement-exact files-read-counted-while-more-may-come)
  ;; how many files the pieces of a search hold, while more may come to them
  (let* ((corpus (tuatara.defaults::make-file-corpus (tuatara.text:string->rope (format nil "a~%b~%"))
                                                     (vector "a.txt" "b.txt") (vector 0 2) "/tmp/"))
         (pieces (tuatara.defaults::make-file-pieces (list corpus corpus) '() nil)))
    (is eql 4 (tuatara.defaults::file-pieces-files-read pieces))
    (setf (tuatara.defaults::file-pieces-read-all pieces) t)
    (false (tuatara.defaults::file-pieces-files-read pieces))))

;;; records chosen by hand, and what is shaded

;; an undo may change hidden lines: here it joins the second chosen line with those split off it, so that the two
;; runs chosen meet
(define-test (search-agreement-exact chosen-records-an-edit-joins-stay-chosen)
  (let ((text (format nil "name,n~%~{~a~%~}" '("r1,x" "r2,xr4,x" "r5,x" "r6,x"))))
    (with-records (f buffer path)
        ((list (lambda ()
                 (let ((b (tuatara.command:current-buffer)))
                   (tuatara.buffer:buffer-insert b (+ 4 (tuatara.buffer:buffer-goto-line b 2))
                                                 (format nil "~%r3,x~%"))))
               :tick
               (lambda () (hide-lines-by-hand (tuatara.command:current-buffer) '(1 2 4 5)))
               "M-x u n d o RET" :tick)
         :text text)
      (is string= text (tuatara.buffer:buffer-string buffer))
      (is equal '("name,n" "r6,x") (shown-after-refilter buffer)))))

(define-test (search-agreement-exact typed-filter-stays-when-chosen-records-go)
  ;; the whole text replaced: the chosen records' filter goes, and the filter being typed, none of those gone,
  ;; stays
  (with-records (f buffer path)
      ((list (lambda ()
               (let ((b (tuatara.command:current-buffer)))
                 (hide-lines-by-hand b '(1 2))
                 (let ((typed (tuatara.defaults::make-search-filter "kiwi"))
                       (filtering (tuatara.defaults::list-filtering b)))
                   (setf (tuatara.defaults::list-filtering-typing filtering) typed)
                   ;; as for a text replaced whole, whose chosen records cannot be carried to it
                   (sb-int:encapsulate 'tuatara.defaults::chosen-records-now 'gone (constantly nil))
                   (unwind-protect (tuatara.defaults::carry-chosen-filters b filtering)
                     (sb-int:unencapsulate 'tuatara.defaults::chosen-records-now 'gone))
                   (is = 0 (count-if #'tuatara.defaults::search-filter-chosen
                                     (tuatara.defaults::list-filtering-filters filtering)))
                   (is eq typed (tuatara.defaults::list-filtering-typing filtering)))))))))

(define-test (search-agreement-exact ends-shaded-at-the-ends-of-the-job-alone)
  ;; $ and \z shaded for a replacement waiting its turn: at the end only of what the job replaces in, not at the
  ;; end of the stretch shown
  (let ((rope (tuatara.text:string->rope (format nil "ab~%cd"))))
    (loop for (pattern stretch high wanted)
            in '(("$" (0 . 5) 5 ((2 3) (5 5))) ("\\z" (0 . 5) 5 ((5 5))) ("\\z" (0 . 2) 5 ())
                 ("$" (0 . 2) 5 ()))
          do (is equal wanted
                 (mapcar (lambda (range) (subseq range 0 2))
                         (tuatara.defaults::matcher-shading
                          rope (tuatara.defaults::make-pattern-matcher pattern :regex t) (list stretch)
                          :high high))
                 "~s over ~a up to ~a" pattern stretch high))))
