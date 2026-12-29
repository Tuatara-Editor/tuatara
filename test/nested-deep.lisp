;;;; test/nested-deep.lisp --- What is nested too deep is refused in words, before the stack runs out.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; SBCL ends the process, nothing signalled, when the stack runs out while
;;;; memory is asked for. So each reader that goes deeper with its text is
;;;; given one far too deep in a process of its own, many times over; and what
;;;; is counted is held against how deep the text really goes.

(in-package #:tuatara.tests)

(define-test nested-deep
  :description "A pattern, a rule or a list of words that would use up the stack or the memory is refused in words.")

(defparameter *nested-too-deep*
  '(("typed" "groups or empty choices inside one another")
    ("from a file" "groups or empty choices inside one another")
    ("repeated groups" "groups or empty choices inside one another")
    ("repeats" "too large: written out, it has more than 200,000 parts")
    ("lazy counted repeats" "too large: written out, it has more than 200,000 parts")
    ("named patterns pasted" "too large: written out, it is more than 1,000,000 characters longer")
    ("look-alikes of repeats" "too large: written out, it has more than 200,000 parts")
    ("groups kept in lookaheads" "too large: written out, it has more than 200,000 parts")
    ("large ones typed" nil) ("large ones from a file" nil) ("large ones for their look-alikes" nil)
    ("link of groups in repeats" "… is too large: written out, it has more than 10,000 parts")
    ("links one after another" 100) ("links on four threads" 100)
    ("link of backward repeats" "… is invalid: {2,1} asks for more at least than at most")
    ("backward repeats in a rule" :never) ("doubled repeats in a rule" :never)
    ("evidence's pattern" "cannot be used: invalid: {2,1} asks for more at least than at most")
    ("empty choices" "groups or empty choices inside one another")
    ("choices" "more than 10,000 choices")
    ("look-alikes" "not supported: ")
    ("look-alikes of a search" "too large: written out, it has more than 200,000 parts")
    ("look-alikes of literal brackets" 0) ("look-alikes of the deepest groups" 0)
    ("look-alikes of the longest row" 0)
    ("filter of a list" t) ("filters lit as one" "more than 250 groups or empty choices inside one another")
    ("file names of a mode" "not supported: more than 250 groups")
    ("link" "(ab(ab(ab(ab(ab(ab(ab(ab(ab(ab(ab(ab(ab… is not supported: more than 250 groups")
    ("block" :bad) ("block in Org's syntax" :bad)
    ("agenda match" "is not run: not supported: more than 250 groups")
    ("colouring rule's pattern" :never)
    ("colouring rules" "A pattern of the rules is nested more than 200 deep")
    ("braces" "The {} of a file pattern is nested more than 100 deep")
    ("repeating task" 1) ("table of contents" 1))
  "The cases of test/nested-deep/each-way.lisp, each with what comes of it: part
of the words that refuse it, or the value given.")

(define-test (nested-deep process-goes-on)
  :time-limit 600
  (loop for (case expected) in *nested-too-deep*
        do (surviving (came case :script "test/nested-deep/each-way.lisp" :heap "1GB")
             (is = 1 (length came) "~a: ~s" case came)
             (true (if (stringp expected)
                       (and (stringp (first came)) (search expected (first came)))
                       (eql expected (first came)))
                   "~a: ~s" case came))))

(defun pattern-taken-p (pattern &rest options)
  "Whether PATTERN is compiled, given OPTIONS (TUATARA.SYNTAX:COMPILE-PATTERN):
T, or the words that refuse it."
  (multiple-value-bind (scanner why) (apply #'tuatara.syntax:compile-pattern-or-why pattern options)
    (if scanner t (tuatara.defaults::regex-problem why))))

(defun levels-text (open middle close levels)
  "MIDDLE inside LEVELS times OPEN and CLOSE."
  (format nil "~v@{~a~:*~}~*~a~v@{~a~:*~}" levels open middle levels close))

(define-test (nested-deep limits-of-a-pattern)
  (let ((groups "not supported: more than 250 groups or empty choices inside one another")
        (choices "not supported: more than 10,000 choices, a|b"))
    (dolist (open '("(" "(?:" "(?=" "(?i:"))
      (true (eq t (pattern-taken-p (levels-text open "a" ")" 250))) "~a" open)
      (is equal groups (pattern-taken-p (levels-text open "a" ")" 251)) "~a" open))
    (is equal "aaa" (cl-ppcre:scan-to-strings (tuatara.syntax:compile-pattern (levels-text "(" "a+" ")" 250)) "baaa"))
    ;; read from a file too, where more is looked at
    (is eq t (pattern-taken-p (levels-text "(" "a" ")" 250) :untrusted t))
    (is equal groups (pattern-taken-p (levels-text "(" "a" ")" 251) :untrusted t))
    (is eq t (pattern-taken-p (format nil "x~a" (levels-text "|ab" "" "" 10000))))
    (is equal choices (pattern-taken-p (format nil "x~a" (levels-text "|ab" "" "" 10001))))
    ;; an empty choice holds those after it: the last has none
    (is eq t (pattern-taken-p (format nil "a~a" (levels-text "|" "" "" 251))))
    (is equal groups (pattern-taken-p (format nil "a~a" (levels-text "|" "" "" 252))))
    ;; one that is no regular expression is refused as such first where that is met first
    (is equal "incomplete" (pattern-taken-p (levels-text "(" "a" "" 200)))))

(define-test (nested-deep only-groups-counted)
  ;; brackets and bars that are text, and groups beside each other, are none inside one another
  (dolist (pattern (list (levels-text "\\(" "a" "\\)" 400) (levels-text "[(]" "a" "[)|]" 400)
                         (format nil "[~a]" (levels-text "(" "" "" 400))
                         (format nil "[]~a]" (levels-text "(" "" "" 400))
                         (format nil "\\Q~a\\Ea" (levels-text "(|" "" "" 400))
                         (format nil "(?#~a)a" (levels-text "(|" "" "" 400))
                         (format nil "(?x)a # ~a~%b" (levels-text "(|" "" "" 400))
                         (levels-text "(a)" "" "" 400) (levels-text "(?:a|b)" "" "" 5000)
                         (levels-text "[[:ipv4:]]|" "a" "" 40)))
    (true (eq t (pattern-taken-p pattern)) "~a: ~a" (subseq pattern 0 (min 60 (length pattern)))
          (pattern-taken-p pattern)))
  ;; literal text of brackets is searched for
  (is eq t (pattern-taken-p (levels-text "(" "a" ")" 9000) :regex nil)))

(defun pattern-of-depth (depth)
  "A pattern at random, and how many groups stand inside one another in it at
the most, DEPTH or fewer, among brackets and bars that are no group's."
  (let ((deepest 0))
    (labels ((pick (&rest choices) (elt choices (random (length choices))))
             (text ()
               (pick "a" "b+" "c*?" "\\(" "\\)" "\\|" "[(|]" "[)]" "[]()]" "[^](|]" "[\\](]" "(?#((|)" "\\Q((|\\E"
                     "x{2,3}"
                     "(?i)" "\\x28" "\\101" "^" "$" "\\b" "[\\d(]" "." "{"))
             (part (left)
               (if (and (plusp left) (< (random 10) 6))
                   (format nil "~a~a~a~a" (pick "(" "(?:" "(?=" "(?!" "(?<=a)(?:" "(?>" "(?<name>" "(?i:" "(?s-i:")
                           (parts (1- left)) ")" (pick "" "" "?" "{1,2}"))
                   (text)))
             (parts (left)
               (setf deepest (max deepest (- depth left)))
               (format nil "~{~a~}" (loop repeat (1+ (random 3)) for first = t then nil
                                          collect (if (and (not first) (zerop (random 4))) "|" "")
                                          collect "k" collect (part left)))))
      (let ((pattern (parts depth)))
        (values pattern (max deepest (if (search "(?<=a)" pattern) 1 0)))))))

(define-test (nested-deep counted-as-the-parser-goes)
  ;; a pattern is refused at a limit one less than its depth and not at its depth
  (let ((*random-state* (sb-ext:seed-random-state 250)) (deep 0))
    (dotimes (i 3000)
      (multiple-value-bind (pattern depth) (pattern-of-depth 6)
        (flet ((refused-p (most)
                 (let ((tuatara.syntax::*pattern-levels-most* most))
                   (handler-case (progn (tuatara.syntax:engine-tree (tuatara.syntax::engine-pattern pattern)) nil)
                     (tuatara.syntax:pattern-refused () t)
                     (cl-ppcre:ppcre-syntax-error (e) (princ-to-string e))))))
          (when (plusp depth)
            (incf deep)
            (is eq t (refused-p (1- depth)) "~s is ~d deep" pattern depth))
          (is eq nil (refused-p depth) "~s is ~d deep" pattern depth))))
    (true (> deep 1500))))

(defmacro with-file-name-mode ((pattern) &body body)
  "Run BODY with NESTED-DEEP-MODE the mode of files whose path PATTERN, a regular
expression, matches; the modes and their patterns are as before after it."
  `(let ((tuatara.modes::*modes* (alexandria:copy-hash-table tuatara.modes::*modes*))
         (tuatara.modes::*auto-mode-patterns* tuatara.modes::*auto-mode-patterns*))
     (tuatara.modes:register-major-mode 'nested-deep-mode 'tuatara.defaults::text-mode "A mode for the tests."
                                        :patterns (list ,pattern))
     ,@body))

(define-test (nested-deep patterns-read-each-by-itself)
  ;; (?x) in the pattern of a mode's files or of a colouring rule holds for that one alone
  (flet ((rule-finds-p (pattern text)
           (and (funcall (tuatara.syntax::compile-regex-for-query pattern) text 0 (length text)) t))
         (mode-finds-p (pattern path)
           (with-file-name-mode (pattern) (eq 'nested-deep-mode (tuatara.modes:mode-for-file path)))))
    (dolist (first (list (lambda () (true (rule-finds-p "(?x)k e a # a bird" "kea")))
                         (lambda () (true (mode-finds-p "(?x)k e a # a bird" "/tmp/kea")))))
      (let ((cl-ppcre::*extended-mode-p* nil))
        (funcall first)
        (true (rule-finds-p "a b" "a b"))
        (true (mode-finds-p "a b" "/tmp/a b"))
        (false (rule-finds-p "a b" "ab"))
        (false (mode-finds-p "a b" "/tmp/ab"))))
    ;; both read what a search reads: a property, a group with a name
    (dolist (pattern '("\\p{Lu}ea" "(?<n>K)ea"))
      (true (rule-finds-p pattern "Kea") "~a" pattern)
      (true (mode-finds-p pattern "/tmp/Kea") "~a" pattern))
    (false (mode-finds-p "\\p{Lu}ea" "/tmp/kea"))))

(define-test (nested-deep limits-of-size)
  ;; a repeat of at least once is made twice, so that each level doubles what is in it; others are made once
  (let ((large "too large: written out, it has more than 200,000 parts"))
    (dolist (repeat '("+" "{1,}" "{2,}?" "{3,9}"))
      (true (eq t (pattern-taken-p (levels-text "(?:" "s" (format nil ")~a" repeat) 12))) "~a" repeat)
      (is equal large (pattern-taken-p (levels-text "(?:" "s" (format nil ")~a" repeat) 16)) "~a" repeat))
    ;; and in what tells the files of a mode
    (is equal large (handler-case (with-file-name-mode ((levels-text "(?:" "s" ")+" 16)) :taken)
                      (tuatara.syntax:pattern-refused (e) (tuatara.defaults::regex-problem e))))
    ;; one repeat of a long text is told in words that fit it
    (is equal large (pattern-taken-p (format nil "(?:~a)+" (levels-text "word[- ]" "" "" 30000))))
    ;; so is one whose look-alikes are searched for, once each letter stands for all that look like it
    (true (tuatara.syntax:compile-look-alikes (levels-text "(?:\\p{L}" "s" ")+" 3) nil))
    (true (tuatara.syntax:compile-look-alikes "(\\w+\\s*)+" t))
    (is equal large (handler-case (tuatara.syntax:compile-look-alikes (levels-text "(?:\\p{L}" "s" ")+" 12) nil)
                      (tuatara.syntax:pattern-refused (e) (tuatara.defaults::regex-problem e))))
    ;; numbers past what cl-ppcre counts with
    (is equal "invalid: a number in it is too large" (pattern-taken-p "a{99999999999999999999}"))
    (is equal "too large: a match would be longer than any text" (pattern-taken-p (levels-text "(?:" "a" "){4}" 70)))
    ;; one that asks for more at least than at most is refused as that, however deep
    (dolist (repeat '("{2,1}" "{2,1}?" "{1,0}"))
      (true (uiop:string-prefix-p "invalid: {" (pattern-taken-p (format nil "k(?:s)~a" repeat))) "~a" repeat)
      (true (uiop:string-prefix-p "invalid: {" (pattern-taken-p (levels-text "(" "s" (format nil ")~a" repeat) 26)))
            "~a" repeat))
    ;; groups kept inside one another, the length of each varying
    (is eq t (pattern-taken-p (levels-text "(k" "s" ")?" 60)))
    (is eq t (pattern-taken-p (levels-text "(k" "s" ")*" 10)))
    (dolist (repeat '("*" "?" "{4}" "{0,3}"))
      (true (eq t (pattern-taken-p (levels-text "(?:" "s" (format nil ")~a" repeat) 25))) "~a" repeat))
    ;; many repeats beside one another, and a long text repeated
    (is eq t (pattern-taken-p (levels-text "[ks]+" "" "" 5000)))
    (is eq t (pattern-taken-p (format nil "(?:~a)+" (levels-text "kea" "" "" 5000))))
    (is equal "ssss"
        (cl-ppcre:scan-to-strings (tuatara.syntax:compile-pattern (levels-text "(?:" "s" ")+" 12)) "kssssk"))))

(define-test (nested-deep many-groups-looked-at-once)
  ;; whether a condition asks for one of the groups in a repeat is not looked for once for each of them
  (let ((tree (tuatara.syntax:engine-tree (format nil "(?:~a)*(?(30000)a|b)" (levels-text "(a)" "" "" 20000))))
        (began (get-internal-real-time)))
    (false (tuatara.syntax::start-passed-over-p tree))
    (true (< (- (get-internal-real-time) began) (* 2 internal-time-units-per-second)))))

(define-test (nested-deep limits-of-a-pattern-from-a-file)
  (let ((large "too large: written out, it has more than 10,000 parts")
        (long "not run from a file: it is longer than 2,000 characters"))
    (is eq t (pattern-taken-p (levels-text "[kx]" "" "" 500) :untrusted t))
    (is equal long (pattern-taken-p (levels-text "[kx]" "k" "" 500) :untrusted t))
    ;; taken as text where it is no regular expression, it is no longer either
    (is equal long (pattern-taken-p (levels-text "(" "" "" 2001) :untrusted t :or-text t))
    (is eq t (pattern-taken-p (levels-text "(a" "" "" 200) :untrusted t :or-text t))
    ;; but not where it is refused, as a search for its text would find nothing and not say why
    (true (search "more than 250 groups" (pattern-taken-p (levels-text "(" "" "" 2000) :untrusted t :or-text t)))
    (is equal large (pattern-taken-p (levels-text "(?:" (levels-text "(?=" "k" ")" 200) ")?" 40) :untrusted t))
    ;; the rules that colour a language hold lists of words
    (flet ((found-p (words)
             (let ((rule (format nil "^(~{~a~^|~})$" (loop for i from 1000 repeat words collect (format nil "w~d" i)))))
               (and (funcall (tuatara.syntax::compile-regex-for-query rule) "w1001" 0 5) t))))
      (is eq t (found-p 1600))
      (is eq nil (found-p 1700)))))

(define-test (nested-deep what-is-not-known-is-refused)
  ;; a node or a word the weighing does not know may be of any size
  (dolist (tree '((:sequence "a" (:new-kind "b")) (:sequence "a" :new-word) (:greedy-repetition 0 nil (:new-kind))))
    (fail (tuatara.syntax::check-pattern-weight tree) 'tuatara.syntax:pattern-refused "~s" tree)))

(define-test (nested-deep weighed-again-as-it-is-made)
  ;; line ends make a pattern larger than it was read: what the engine is given counts
  (let* ((pattern (levels-text "\\n" "" "" 100))
         (read (tuatara.syntax:engine-tree (tuatara.syntax::engine-pattern pattern)))
         (tuatara.syntax::*pattern-weight-most* (tuatara.syntax::tree-weight read)))
    (true (tuatara.syntax::check-pattern-weight read))
    (is equal (format nil "too large: written out, it has more than ~:d parts" tuatara.syntax::*pattern-weight-most*)
        (pattern-taken-p pattern))))

(define-test (nested-deep growth-of-a-pattern)
  ;; however many named patterns, what they stand for is bounded; many short ones and long lists of words are taken
  (true (stringp (tuatara.syntax::engine-pattern (levels-text "[[:datedmy:]]" "" "" 19000))))
  (fail (tuatara.syntax::engine-pattern (levels-text "[[:datedmy:]]" "" "" 26000)) 'tuatara.syntax:pattern-refused)
  (is eq t (pattern-taken-p (format nil "~{word~d~^|~}" (loop for i below 9000 collect i)))))

(define-test (nested-deep scanner-kept-for-its-maker)
  ;; one made without the tables that skip, for a file's pattern, is not given to a typed search
  (let* ((pattern "kakapo ridge") (from-a-file (tuatara.syntax:compile-pattern pattern :untrusted t))
         (typed (tuatara.syntax:compile-pattern pattern)))
    (false (eq from-a-file typed))
    (true (eq typed (tuatara.syntax:compile-pattern pattern)))
    (true (eq from-a-file (tuatara.syntax:compile-pattern pattern :untrusted t)))))

(defun tree-shape-at-random ()
  "A function of a number giving a cl-ppcre parse tree of that size, one of its
kind larger than the next: a few nodes at random round each other so many times
over, or a part at random as many times in a row as two to that number."
  (labels ((pick (&rest choices) (elt choices (random (length choices))))
           (leaf ()
             (pick "k" #\s "kea" (make-string (1+ (random 40)) :initial-element #\a) :everything :digit-class :void
                   :word-boundary :start-anchor '(:char-class #\a (:range #\0 #\9)) '(:inverted-char-class #\k)
                   '(:property "L") '(:flags :case-insensitive-p) '(:back-reference 1) '(:back-reference "n")
                   (list :filter #'identity 0)))
           (node ()
             (let ((beside (leaf)) (kind (random 14)) (repeat (pick :greedy-repetition :non-greedy-repetition))
                   (times (pick '(0 nil) '(1 nil) '(0 1) '(1 1) '(2 5) '(3 nil) '(4 4) '(0 0) '(1 2))))
               (lambda (tree)
                 (case kind
                   (0 (list :register tree))
                   (1 (list :named-register "n" tree))
                   (2 (list :group tree))
                   (3 (list :standalone tree))
                   (4 (list :positive-lookahead tree))
                   (5 (list :negative-lookahead tree))
                   (6 (list :sequence tree beside))
                   (7 (list :sequence beside tree))
                   (8 (list :alternation tree beside))
                   (9 (list :alternation beside tree tree))
                   (10 `(:branch (:positive-lookahead ,beside) (:alternation ,tree ,beside)))
                   (t (list repeat (first times) (second times) tree))))))
           (within (tree nodes) (reduce (lambda (tree node) (funcall node tree)) nodes :initial-value tree)))
    (let* ((nodes (loop repeat (1+ (random 4)) collect (node))) (core (leaf)) (row (zerop (random 3)))
           (part (within core nodes)))
      (lambda (size)
        `(:sequence (:named-register "n" #\q)
                    ,@(if row
                          (loop repeat (ash 1 (min size 17)) collect part)
                          (list (within core (loop repeat size append nodes)))))))))

(defun made-octets (tree)
  "The octets of memory asked for as the scanner of TREE, a cl-ppcre parse tree,
is made, and the seconds that took; NIL when cl-ppcre refuses it."
  (let ((tree (copy-tree tree)) (cl-ppcre:*use-bmh-matchers* nil)
        (octets (sb-ext:get-bytes-consed)) (began (get-internal-run-time)))
    (when (handler-case (tuatara.syntax::with-pattern-syntax
                          (cl-ppcre:create-scanner tree :case-insensitive-mode t :multi-line-mode t))
            ;; a lookbehind of no one length, or a match longer than a fixnum counts
            ((or cl-ppcre:ppcre-syntax-error type-error) () nil))
      (values (- (sb-ext:get-bytes-consed) octets)
              (/ (- (get-internal-run-time) began) internal-time-units-per-second)))))

(define-test (nested-deep weighed-for-no-less-than-is-made)
  :time-limit 300
  ;; whatever nodes a tree is of, making its scanner takes no more memory and time than its weight says
  (let ((*random-state* (sb-ext:seed-random-state 5)) (made 0))
    (dotimes (i 1500)
      (loop with shape = (tree-shape-at-random)
            for size from 1 to 60
            for tree = (funcall shape size)
            for weight = (tuatara.syntax::tree-weight tree 50000)
            while (<= weight 50000)
            do (multiple-value-bind (octets seconds) (made-octets tree)
                 (unless octets (return))
                 (incf made)
                 (unless (and (<= octets (+ 2000000 (* 1500 weight))) (<= seconds (+ 2 (/ weight 50000))))
                   (true nil "~d octets, ~,2f s, for a weight of ~d: ~s" octets seconds weight (funcall shape 1))
                   (return)))))
    (true (> made 5000) "~d made" made)))

(defparameter *slow-pattern* "a*a*a*a*a*a*a*a*a*[!?]"
  "A pattern no rule for patterns from a file refuses that never ends on a long row of a.")

(defmacro with-slow-name ((dir) &body body)
  "Run BODY with your files with formatted names in DIR, a new directory: one
*SLOW-PATTERN* never ends on and one it finds; a pattern from a file is given
half a second."
  (let ((was (gensym "WAS")))
    `(with-test-directory (,dir)
       (dolist (name (list (format nil "20260101T101010--~a__x.org" (make-string 200 :initial-element #\a))
                           "20260102T101010--what!__x.org"))
         (alexandria:write-string-into-file (format nil "Text~%") (tuatara.io:path-join (tuatara.io:native ,dir) name)))
       (let ((tuatara.defaults::*formatted-file-directory* (namestring ,dir))
             (tuatara.defaults::*directory-indexes* '())
             (,was tuatara.syntax::*file-pattern-seconds*))
         ;; for every thread
         (setf tuatara.syntax::*file-pattern-seconds* 1/2)
         (unwind-protect (progn ,@body)
           (setf tuatara.syntax::*file-pattern-seconds* ,was))))))

(define-test (nested-deep pattern-from-a-file-has-a-time)
  (let* ((tuatara.syntax::*file-pattern-seconds* 1/4)
         (row (make-string 200 :initial-element #\a))
         (matches-p (tuatara.syntax:file-pattern-test (tuatara.syntax:compile-pattern *slow-pattern* :untrusted t)
                                                      *slow-pattern*)))
    (true (funcall matches-p "what!"))
    (false (funcall matches-p "what"))
    (is equal "a*a*a*a*a*a*a*a*a*[!?] takes too long to match: not all was looked at"
        (handler-case (funcall matches-p row) (tuatara.runtime:refusal (e) (princ-to-string e))))
    ;; the time is for all its texts: none is tried after
    (fail (funcall matches-p "what!") 'tuatara.runtime:refusal)))

(define-test (nested-deep pattern-from-a-file-is-stopped)
  ;; C-g ends the match under way, not the question alone
  (let* ((row (make-string 200 :initial-element #\a))
         (inside nil)
         (matches-p (tuatara.syntax:file-pattern-test (tuatara.syntax:compile-pattern *slow-pattern* :untrusted t)
                                                      *slow-pattern*))
         (gathering (tuatara.defaults::start-gathering "a slow match"
                                                       (lambda (give cancel)
                                                         (declare (ignore cancel))
                                                         (setf inside t)
                                                         (funcall matches-p row)
                                                         (funcall give :ended)))))
    (loop repeat 200 until inside do (sleep 0.01))
    (sleep 0.1)
    (tuatara.defaults::stop-gathering gathering)
    (true (tuatara.defaults::wait-for-gathering gathering 2))
    (is eq nil (tuatara.defaults::take-gathered gathering))))

(define-modal-test (nested-deep slow-link-says-what-was-not-done)
  (with-slow-name (dir)
    (let ((link (format nil "[[formatted-match:~a\\[!?\\]][x]]~%" (string-right-trim "[!?]" *slow-pattern*))))
      ;; listed from the disk, and from the index where the directory is kept read
      (dolist (indexed '(nil t))
        (let ((tuatara-user:*indexed-directories* (and indexed (list (namestring dir)))))
          ;; read as the editor starts
          (when indexed
            (run-keys "")
            (true (nth-value 1 (tuatara.defaults::indexed-files (namestring dir)))))
          (let ((f (run-keys '("M-x o r g - m o d e RET C-c C-o" :wait :tick :tick) :text link :width 160 :height 12)))
            (true (tuatara.frontend.fake:fake-frame-showing f "(takes too long: not all were looked at)")
                  "indexed ~a" indexed)))))))

(define-modal-test (nested-deep slow-block-says-so)
  ;; the block stays as it was, and why is said
  (with-slow-name (dir)
    (dolist (key '(":regexp" ":not-regexp"))
      (let ((text (format nil "#+BEGIN: formatted-links ~a ~s~%old~%#+END:~%" key *slow-pattern*)))
        (is string= text (org-text-after "C-c C-c" text) "~a" key)
        (true (search "takes too long to match: not all was looked at" (last-message)) "~a" (last-message))))))

(define-modal-test (nested-deep slow-clock-table-says-so)
  (let ((text (format nil "* A :~a:~%:LOGBOOK:~%CLOCK: [2026-10-02 Fri 08:00]--[2026-10-02 Fri 09:00] =>  1:00~%:END:~%~
                           #+BEGIN: clocktable :match \"{~a}\"~%old~%#+END:~%"
                      (make-string 200 :initial-element #\a) *slow-pattern*))
        (was tuatara.syntax::*file-pattern-seconds*))
    (setf tuatara.syntax::*file-pattern-seconds* 1/2)
    (unwind-protect
         (progn (is string= text (org-text-after "C-u 4 j C-c C-c" text))
                (true (search "takes too long to match: not all was looked at" (last-message)) "~a" (last-message)))
      (setf tuatara.syntax::*file-pattern-seconds* was))))

(define-test (nested-deep limits-of-braces-and-rules)
  (is equal '("a") (tuatara.defaults::glob-alternatives (levels-text "{" "a" "}" 100)))
  (fail (tuatara.defaults::glob-alternatives (levels-text "{" "a" "}" 101)) 'tuatara.runtime:refusal)
  (is = 1 (length (nth-value 1 (tuatara.syntax::read-query-source (levels-text "(a " "(b)" ")" 190)))))
  (fail (tuatara.syntax::read-query-source (levels-text "(a " "(b)" ")" 210)) 'tuatara.runtime:refusal)
  ;; for a language, as every fault of its rules is told
  (fail (tuatara.syntax:compile-query (tuatara.syntax:find-grammar "json") (levels-text "(array " "(array)" ")" 300))
      'tuatara.syntax:query-error))

(define-test (nested-deep server-told-in-words)
  ;; a language server that asks for a file pattern of braces too deep is answered with an error saying so
  (let ((server (fake-server "/tmp/")) (sent '()))
    (sb-int:encapsulate 'tuatara.lsp::lsp-send 'kept
                        (lambda (function server message)
                          (declare (ignore function server))
                          (push (tuatara.text:json-text (tuatara.text:json-get message "error") "message") sent)))
    (unwind-protect
         (tuatara.lsp::lsp-answer-request
          server 7 "client/registerCapability"
          (tuatara.text:json-object
           "registrations"
           (vector (tuatara.text:json-object
                    "id" "w" "method" "workspace/didChangeWatchedFiles"
                    "registerOptions" (tuatara.text:json-object
                                       "watchers" (vector (tuatara.text:json-object
                                                           "globPattern" (levels-text "{" "a" "}" 101))))))))
      (sb-int:unencapsulate 'tuatara.lsp::lsp-send 'kept))
    (is equal '("The {} of a file pattern is nested more than 100 deep") sent)))

(define-modal-test (nested-deep link-followed-says-why)
  (let ((f (run-keys "M-x o r g - m o d e RET C-c C-o"
                     :text (format nil "[[formatted-match:~a][x]]~%" (levels-text "(ab" "a" ")" 300))
                     :width 160 :height 12)))
    (true (tuatara.frontend.fake:fake-frame-showing
           f "is not supported: more than 250 groups or empty choices inside one another"))))
