;;;; test/nested-deep/each-way.lisp --- Text nested far too deep given to each reader of it, in a process of its own.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Run by test/nested-deep.lisp with sbcl --script: CASE OUT DIRECTORY,
;;;; DIRECTORY not used. The reader CASE names is given its text many times,
;;;; the stack a little fuller each time, on the first thread and on others,
;;;; as where SBCL finds the stack used up decides whether it signals that or
;;;; ends the process. OUT gets a list of what came of it, each thing once: a
;;;; refusal's words, what a message said, or :STACK-USED-UP.

(load (merge-pathnames "../../tools/quicklisp.lisp" *load-truename*))
(push (merge-pathnames "../../" (make-pathname :name nil :type nil :defaults *load-truename*)) asdf:*central-registry*)
(ql:quickload :tuatara/defaults :silent t)
(load (merge-pathnames "../../tools/fence.lisp" *load-truename*))
(tuatara.fence:fence-person-data nil)

(defun nested (open middle close levels)
  "MIDDLE inside LEVELS times OPEN and CLOSE."
  (with-output-to-string (out)
    (loop repeat levels do (write-string open out))
    (write-string middle out)
    (loop repeat levels do (write-string close out))))

(defun repeated (string times)
  "STRING written TIMES times."
  (nested string "" "" times))

(defun said (values)
  "What VALUES, a scanner or NIL and why there is none, came to."
  (destructuring-bind (scanner &optional why) values
    (if scanner :read (princ-to-string why))))

(defparameter *letters* (repeated "abcdefghij" 20)
  "Letters enough in each group for the parser to ask for memory at every level.")

(defparameter *todo-words* (loop for i below 60000 collect (format nil "W~d" i))
  "More keywords than a #+TODO: line has stack for, tried one inside the next.")

(defun large-patterns ()
  "Patterns short enough to be read whose scanners take gigabytes, as (NAME . PATTERN)."
  (flet ((in-repeats (middle &optional (repeat ")+")) (nested "(?:" middle repeat 14)))
    (list (cons "lookaheads in counted repeats" (in-repeats (nested "(?=" "k" ")" 200) "){1,2}"))
          (cons "lookaheads in repeats" (in-repeats (nested "(?=" "k" ")" 200)))
          (cons "groups that give nothing back" (in-repeats (nested "(?>" "k" ")" 200)))
          (cons "parts that may be missing" (in-repeats (nested "(?:" "kk" ")?" 150)))
          (cons "groups repeated once" (in-repeats (nested "(" "kk" "){1,1}" 230)))
          (cons "line ends" (in-repeats (nested "(?=" "\\n" ")" 200)))
          (cons "groups of one name" (concatenate 'string (repeated "(?<n>q)" 2500) (repeated "\\k<n>" 2500)))
          (cons "a name in repeats" (concatenate 'string (repeated "(?<n>q)" 300) (in-repeats "\\k<n>")))
          (cons "a long row in fixed repeats" (nested "(?:" (repeated "(?=k)" 30000) "){2}" 30))
          (cons "groups in a row" (repeated "(?:a)" 400000)))))

(defun not-refused (patterns make)
  "The names of those of PATTERNS, (NAME . PATTERN) each, that MAKE, a function
of a pattern, does not refuse."
  (loop for (name . pattern) in patterns
        when (handler-case (progn (funcall make pattern) t) (tuatara.syntax:pattern-refused () nil)) collect name))

(defun links-read (from below)
  "How many patterns, each unlike the others and near the most a link may hold,
are read, those numbered from FROM below BELOW."
  (loop for i from from below below
        count (tuatara.syntax:compile-pattern (format nil "~a~d" (nested "(?:" "(?=$^\\n)k" "){1,2}" 4) i)
                                              :untrusted t)))

(defun look-alikes-listed (pattern regex)
  "How many places of a short text look like PATTERN, a regular expression when
REGEX is true, as the command that lists them finds them."
  (let ((buffer (or (tuatara.buffer:find-buffer "deep") (tuatara.buffer:make-buffer "deep" :text "kiwi (( sss"))))
    (nth-value 1 (tuatara.defaults::look-for-look-alikes
                  buffer (tuatara.buffer:buffer-version buffer) 0 11 pattern regex
                  (or (tuatara.defaults::make-pattern-matcher pattern :regex regex)
                      (error "~a is not searched for" pattern))))))

(defun case-tried (case)
  "A function that gives the reader CASE names its text once, and returns what came of it."
  (let* ((open (concatenate 'string "(" *letters*))
         (groups (nested open "a" ")" 9000))
         ;; as long as a pattern from a file may be, or a few octets less
         (few-letters (nested "(ab" "a" ")" 499)))
    (flet ((is-p (name) (string= case name))
           (rule-tried (pattern text)
             (lambda ()
               (if (funcall (tuatara.syntax::compile-regex-for-query pattern) text 0 (length text)) :found :never)))
           (from-file (pattern)
             (lambda () (said (multiple-value-list (tuatara.syntax:compile-pattern-or-why pattern :untrusted t))))))
      (cond ((is-p "typed") (lambda () (tuatara.syntax:compile-regex groups)))
            ((is-p "from a file") (from-file few-letters))
            ((is-p "repeated groups") (lambda () (tuatara.syntax:compile-regex (nested "(?:b" "a" ")*" 9000))))
            ((is-p "repeats") (lambda () (tuatara.syntax:compile-regex (nested "(" "s" ")+" 28))))
            ((is-p "lazy counted repeats") (lambda () (tuatara.syntax:compile-regex (nested "(?:k" "s" "){2,5}?" 28))))
            ((is-p "named patterns pasted") (lambda () (tuatara.syntax:compile-regex (repeated "[[:ipv6:]]" 10000))))
            ((is-p "groups kept in lookaheads")
             (lambda () (tuatara.syntax:compile-regex (nested "((?=" "s" ")k)*" 28))))
            ((is-p "large ones typed") (lambda () (not-refused (large-patterns) #'tuatara.syntax:compile-regex)))
            ((is-p "large ones from a file")
             (lambda ()
               (not-refused (large-patterns) (lambda (pattern) (tuatara.syntax:compile-pattern pattern :untrusted t)))))
            ((is-p "large ones for their look-alikes")
             (lambda ()
               (not-refused (list* (cons "a row of s" (repeated "s" 500)) (cons "a long row of s" (repeated "s" 4000))
                                   (cons "sets" (repeated "\\w" 2000)) (cons "sets and s" (repeated "ssss\\d" 1000))
                                   (large-patterns))
                            (lambda (pattern) (tuatara.syntax:compile-look-alikes pattern t)))))
            ;; the whole link has 950 octets
            ((is-p "link of groups in repeats")
             (let ((pattern (cdr (first (large-patterns)))))
               (lambda () (tuatara.defaults::follow-formatted-files-link pattern))))
            ((is-p "links one after another") (lambda () (links-read 0 100)))
            ((is-p "links on four threads")
             (lambda ()
               (reduce #'+ (mapcar #'sb-thread:join-thread
                                   (loop for i below 4
                                         collect (let ((i i))
                                                   (sb-thread:make-thread
                                                    (lambda () (links-read (* 25 i) (* 25 (1+ i)))))))))))
            ;; the whole link has 233 octets
            ((is-p "link of backward repeats")
             (let ((pattern (nested "(" "a" "){2,1}?" 26)))
               (lambda () (tuatara.defaults::follow-formatted-files-link pattern))))
            ((is-p "backward repeats in a rule")
             (rule-tried (nested "(" "a" "){2,1}?" 28) "aaaa"))
            ((is-p "doubled repeats in a rule")
             (rule-tried (nested "(" "a" "){1,2}" 28) "aaaa"))
            ((is-p "evidence's pattern")
             (let ((pattern (nested "(" "a" "){2,1}?" 28)))
               (lambda () (tuatara.defaults::regex-marks pattern "/evidence/" nil))))
            ((is-p "look-alikes of repeats")
             (lambda () (tuatara.syntax:compile-look-alikes (nested "(?:" "s" "){1,}" 28) nil)))
            ((is-p "empty choices")
             (let ((pattern (concatenate 'string "a" (repeated "|" 50000) "b")))
               (lambda () (tuatara.syntax:compile-regex pattern))))
            ((is-p "choices")
             (let ((pattern (concatenate 'string "x" (repeated "|ab" 200000))))
               (lambda () (tuatara.syntax:compile-regex pattern))))
            ((is-p "look-alikes")
             ;; short, as a long pattern may be refused for its length alone
             (lambda () (tuatara.syntax:compile-look-alikes (nested "(abcdef" "a" ")" 400) nil)))
            ;; as the command that lists what looks like the search does: found as it is written, not widened
            ((is-p "look-alikes of a search")
             (lambda () (look-alikes-listed (nested "(?:" "s" ")+" 12) t)))
            ((is-p "look-alikes of literal brackets")
             (lambda () (look-alikes-listed (repeated "(" 700) nil)))
            ;; near the most that is taken, where the stack is fullest
            ((is-p "look-alikes of the deepest groups")
             (lambda () (look-alikes-listed (nested "(" "s" ")" 249) t)))
            ((is-p "look-alikes of the longest row")
             (lambda () (look-alikes-listed (repeated "1" 3100) nil)))
            ;; what narrows a list is joined into one pattern to be lit, its groups counted and numbered anew
            ((is-p "filter of a list")
             (lambda ()
               (string= groups (tuatara.defaults::shift-group-references (tuatara.defaults::pattern-closed groups) 1))))
            ((is-p "filters lit as one")
             (let ((filters (format nil "(?i:~a)|(?i:x)" (nested "(" "a" ")" 250))))
               (lambda () (nth-value 1 (tuatara.defaults::make-pattern-matcher filters :regex t)))))
            ((is-p "file names of a mode")
             (lambda ()
               (tuatara.modes::register-major-mode 'nested-deep-mode 'tuatara.defaults::text-mode "Deep."
                                                   :patterns (list groups))))
            ((is-p "link") (lambda () (tuatara.defaults::follow-formatted-files-link few-letters)))
            ((is-p "block")
             (lambda () (tuatara.defaults::formatted-block-scanner (list :regexp few-letters) :regexp nil)))
            ((is-p "block in Org's syntax")
             (let ((params (list :regexp (nested "\\(ab" "a" "\\)" 330))))
               (lambda () (tuatara.defaults::formatted-block-scanner params :regexp t))))
            ((is-p "agenda match")
             (lambda () (tuatara.defaults::org-match-terms (format nil "{~a}" few-letters) t)))
            ((is-p "colouring rule's pattern")
             (rule-tried few-letters "abcdef"))
            ((is-p "colouring rules")
             (let ((source (nested "(abcdefghij " "(a)" ")" 20000)))
               (lambda () (tuatara.syntax::read-query-source source))))
            ((is-p "braces")
             (let ((glob (nested (concatenate 'string *letters* "{") "a" "}" 16000)))
               (lambda () (tuatara.defaults::glob-alternatives glob))))
            ((is-p "repeating task")
             (lambda () (nth-value 1 (tuatara.defaults::org-subtasks-reopened '("** W7 one") *todo-words* "TODO"))))
            ((is-p "table of contents")
             (let ((text (format nil "* Contents :TOC:~%* W7 One~%#+TODO: TODO | ~{~a~^ ~}~%" *todo-words*)))
               (lambda () (length (tuatara.defaults::toc-entries text)))))
            (t (error "No case ~s" case))))))

(defun deeper (frames function)
  "Call FUNCTION with FRAMES calls more on the stack, and return what it returns."
  (declare (optimize (debug 2)) (notinline deeper))
  (if (zerop frames)
      (funcall function)
      (let ((value (deeper (1- frames) function)))
        (if (eq value 'none) 'never value))))

(destructuring-bind (case out &rest ignored) (rest sb-ext:*posix-argv*)
  (declare (ignore ignored))
  (let ((try (case-tried case)) (came '()))
    (flet ((try-at (frames)
             (deeper frames (lambda ()
                              (handler-case (let ((read (funcall try))) (if (functionp read) :read read))
                                (storage-condition () :stack-used-up)
                                (error (condition) (princ-to-string condition)))))))
      (dotimes (i 12)
        (pushnew (try-at (* 7 i)) came :test #'equal)
        (let ((i i))
          (pushnew (sb-thread:join-thread (sb-thread:make-thread (lambda () (try-at (+ 3 (* 11 i))))))
                   came :test #'equal))))
    (with-open-file (stream out :direction :output)
      (with-standard-io-syntax (prin1 came stream))))
  (finish-output)
  (sb-ext:exit :code 0 :abort t))
