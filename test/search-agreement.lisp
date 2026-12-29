;;;; test/search-agreement.lisp --- Every way of searching agrees with one scan of the whole text.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A search over a rope goes window by window and piece by piece on every
;;;; core, from a needle every match holds, counted without keeping the
;;;; matches, the first on each line for a replacement, forward and backward
;;;; from anywhere. Each of these is held against one scan of the whole text as
;;;; a string (REGEX-ORACLE, ORACLE-POSITIONS), for patterns of every kind, on
;;;; texts of logs, addresses and every kind of character, with the windows
;;;; and pieces made small so that matches fall across their edges. What
;;;; investigators search for has to be found every time, and only that.

(in-package #:tuatara.tests)

(define-test search-agreement
  :description "Literal and regex search, serial and parallel, all, counted, first per line, forward and backward, against one scan of the whole text.")

(defun evidence-text (lines &key crlf mixed)
  "LINES lines like those an investigation searches: logs with dates, times,
addresses, users, hashes, amounts and messages in several languages and
cases, a line now and then empty or long, or a block of Base64 and an onion
address. They end with a carriage return and line feed when CRLF, and with
MIXED any of a line feed, a carriage return and line feed, or a carriage
return alone. The same each time it is asked for, so that a text that shows a
fault shows it again."
  (let ((*random-state* (sb-ext:seed-random-state 2026))
        (users '("aroha" "Hemi" "JOE" "mere.smith" "tane_99" "Ōtautahi" "ζωή" "李明"))
        (words '("login" "LOGIN" "failed" "kia ora" "transfer" "Transfer" "ERROR" "error" "warn" "kōrero"
                 "payment" "Αθήνα" "中文" "😀" "café" "naïve" "x" "")))
    (with-output-to-string (o)
      (dotimes (i lines)
        (let ((r (random 20)))
          (cond ((zerop r) nil)
                ((= r 1) (write-string (make-string (+ 200 (random 1000)) :initial-element #\a) o))
                ;; a block of Base64 wrapped over lines of one length, and an onion address
                ((= r 2) (format o "S2lhIG9yYSBrb3V0b3Uga2F0b2Es~%IHRoZSBrZWEgaXMgYSBwYXJyb3Q=~%via ~a.onion"
                                 (if (zerop (random 2))
                                     "duckduckgogg42xjoc72x3sjasowoarfbgcmvfimaftt6twagswzczad" "expyuzz4wqqyqhjn")))
                ;; identifiers in hex, found by their shape: a UUID or GUID, a MAC address, a digest
                ((= r 3) (format o "session ~(~8,'0x-~4,'0x-~x~3,'0x-~x~3,'0x-~12,'0x~) {~:@(~8,'0x-~4,'0x-~4,'0x-~4,'0x-~12,'0x~)} ~
                                    on ~(~2,'0x:~2,'0x:~2,'0x:~2,'0x:~2,'0x:~2,'0x~) sum ~(~32,'0x~) seen ~d.~d.2026 ~d/~d/2026 13:05 PM in 2026"
                                 (random (expt 16 8)) (random (expt 16 4)) (random 10) (random (expt 16 3))
                                 (+ 8 (random 6)) (random (expt 16 3)) (random (expt 16 12))
                                 (random (expt 16 8))
                                 (random (expt 16 4))
                                 (random (expt 16 4))
                                 (random (expt 16 4))
                                 (random (expt 16 12))
                                 (random 256) (random 256) (random 256) (random 256) (random 256) (random 256)
                                 (random (expt 16 32))
                                 (1+ (random 31))
                                 (1+ (random 12))
                                 (1+ (random 12))
                                 (1+ (random 31))))
                (t (format o "2026-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d ~a user=~a ip=~d.~d.~d.~d ~a ~a@example.~a #~36r £~:d.~2,'0d ~a"
                           (1+ (random 12)) (1+ (random 28)) (random 24) (random 60) (random 60)
                           (nth (random (length words)) words) (nth (random (length users)) users)
                           (random 256) (random 256) (random 256) (random 256)
                           (nth (random (length words)) words) (nth (random (length users)) users)
                           (nth (random 3) '("org" "nz" "com")) (random (expt 36 12))
                           (random 100000) (random 100) (nth (random (length words)) words)))))
        (write-string (cond (mixed (case (random 3)
                                     (0 (string #\Newline))
                                     (1 (format nil "~c~c" #\Return #\Newline))
                                     (t (string #\Return))))
                            (crlf (format nil "~c~c" #\Return #\Newline))
                            (t (string #\Newline)))
                      o)))))

(defparameter *agreement-patterns*
  '(;; first, a pattern that reads spaces and # its own way: those after it keep theirs
    "(?x) \\d{4} - \\d\\d  # a year and a month"
    ;; that way for a group alone, blanks before a quantifier that gives nothing back, and quoted text in a set
    "(?x: user = [a-z] ++ )\\ ip" "[\\Q]\\E:]\\d++"
    ;; plain text, and plain text a regex holds
    "login" "LOGIN" "kia ora" "kōrero" "中文" "😀" "café" "user=Hemi"
    ;; sets, named sets, short sets, properties
    "[0-9]+" "[[:digit:]]{4}-[[:digit:]]{2}" "[[:alpha:]]+" "[[:upper:]]{2,}" "[[:^alnum:][:space:]]+" "[[:xdigit:]]{8,}"
    "\\d+\\.\\d+" "\\w+@\\w+\\.(?:org|nz|com)" "\\b\\d{1,3}(?:\\.\\d{1,3}){3}\\b" "\\s{2,}" "\\h+" "\\S+=\\S+"
    "\\p{L}+" "\\p{Lu}\\p{Ll}+" "\\p{Greek}+" "\\p{Han}+" "\\P{L}{5,}" "\\p{Sc}\\d"
    ;; anchors and edges
    "^2026-0[1-6]" "\\d$" "\\bfailed\\b" "\\Bor" "^\\S+ \\d\\d:"
    ;; how many: greedy, lazy, possessive
    "a{100,}" "user=.*? " "#\\w+?\\b" "\\d++\\." "(?:ab|a)+b"
    ;; possessive after an escape of several characters: \xNN, \x with one digit, an octal code
    "\\x61++" "\\x61{3}+" "\\x9*+\\d" "\\105+?" "\\40++\\d"
    ;; groups, either, again
    "(error|warn)" "(?i)transfer|payment" "(\\w)\\1" "(?<d>\\d)\\k<d>" "(?>\\d+)-"
    ;; groups inside one another, choices of nothing among them
    "((((((((e(r)+)o)?r)))|(log(i(n|))))))" "(?:(?:(?:(?:kia|) )ora||x)er)"
    ;; looking around, conditions, flags
    "(?<=user=)\\w+" "\\w+(?=@)" "^(?!.*ERROR).*kia" "(?<!\\d)\\d{2}(?!\\d)" "(<)?\\d+(?(1)>)" "(?i:t)RANSFER" "(?s)login.{0,40}failed"
    ;; named patterns: addresses, and card numbers checked by Luhn as they are matched
    "[[:ipv4:]]" "[[:ipaddress:]]" "[[:email:]]" "[[:creditcard:]]" "[[:onion:]]" "[[:base32:]]" "[[:base64:]]" "[[:xdigit:]]{4}|[[:md5:]]" "[[:email:]] [[:ipv4:]]" "(?<=user=)\\w+ ip=[[:ipv4:]]"
    ;; found from their shape, every match a run of sets of octets: hex identifiers, dates
    "[[:uuid:]]" "[[:guid:]]" "[[:macaddress:]]" "[[:md5:]]" "[0-9a-f]{12}" "[0-9A-F]{8}-" "sum [0-9a-f]{32}"
    "[[:date:]]" "[[:dateutc<2026-07-01:]]" "[[:date:2026-03-01..2026-03-31:]]" "[[:datedmy:]]" "[[:datemdy<06/30/2026:]]"
    "[[:datemdy:]]"
    "[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:" "(?:on|sum) [0-9a-f]{2}"
    ;; across lines
    "ora\\nfailed" "\\d\\n2026" "\\R2026"
    ;; the text's ends, a group met again, lines' ends inside a match and looked at around it, sets taken
    ;; the other way round that run over lines, a lookbehind longer than the context a window keeps
    "\\A\\S+" "\\S+\\s*\\z" "(\\w+) \\1" "(?-m)^\\S+" "(?<=\\d\\n)\\S+" "\\d(?=\\n2026)" "[^a]+" "\\D+"
    "(?<=a{80})a" "$\\n^\\d" "[\\r\\n]+" "x\\Z|ERROR \\w+" "x\\r$" "\\r$"
    ;; looked at past where a window ends: a negative lookahead, a condition's, \\b in a lookahead, and
    ;; lookaheads running on over lines that find what they look for in every text
    "\\d+(?!\\S*@)" "(?(?=\\d)\\d{4}|[a-z]{3})" "\\w(?=\\w{0,3}\\b@)" "\\w+(?!\\s*=)" "^(?!\\s*#)\\w+"
    "(?(?=\\w+\\s)\\w+|\\d)")
  "Patterns of every kind, none of which matches an empty text, searched for
in every evidence text.")

(defun agreement-sizes ()
  "The window and piece sizes the agreement is checked at: as they are, and
small, so that matches fall across their edges."
  (list (list tuatara.syntax:*serial-window* tuatara.syntax:*parallel-piece*) '(700 900)))

(defmacro with-evidence-seed (&body body)
  "Run BODY with the random numbers always the same, so that a text that shows
a fault shows it again on every run."
  `(let ((*random-state* (sb-ext:seed-random-state 2026)))
     ,@body))

;; A text and where each of its characters starts in its octets
(defstruct (scanned (:constructor %make-scanned (string offsets)) (:copier nil))
  "A text searched by one scan of it whole: STRING, and OFFSETS, the octet
each of its characters starts at, its length in octets last."
  string offsets)

(setf (documentation '%make-scanned 'function) "Return a SCANNED of STRING and its OFFSETS."
      (documentation 'scanned-p 'function) "True when OBJECT is a SCANNED."
      (documentation 'scanned-string 'function) "A SCANNED's text, a string."
      (documentation 'scanned-offsets 'function)
      "The octet each character of a SCANNED's text starts at, its length last.")

(defun make-scanned (string)
  "STRING with the octet each of its characters starts at."
  (let ((offsets (make-array (1+ (length string)) :element-type 'fixnum)) (b 0))
    (dotimes (i (length string))
      (setf (aref offsets i) b)
      (incf b
            (let ((code (char-code (char string i))))
              (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4)))))
    (setf (aref offsets (length string)) b)
    (%make-scanned string offsets)))

(defun next-match-at (scanner scanned start)
  "The octet offsets where the first match of SCANNER in SCANNED's text at or
after the octet offset START begins and ends, two values, scanning from
there as a search from START does; NIL when there is none."
  (let* ((offsets (scanned-offsets scanned))
         (from (let ((low 0) (high (1- (length offsets))))
                 ;; the first character starting at or after START
                 (loop while (< low high)
                       do (let ((middle (ash (+ low high) -1)))
                            (if (< (aref offsets middle) start) (setf low (1+ middle)) (setf high middle))))
                 low)))
    (multiple-value-bind (ms me) (cl-ppcre:scan scanner (scanned-string scanned) :start from :real-start-pos 0)
      (and ms (values (aref offsets ms) (aref offsets me))))))

(defun nearest-before-p (scanner scanned oracle found start)
  "True when FOUND, an octet offset, is where a backward search from START
may stop in SCANNED's text: a match starts there, before START, and none of
the matches of one scan of the whole text, ORACLE as (START END), lies whole
between where that match ends and START."
  (multiple-value-bind (at end) (next-match-at scanner scanned found)
    (and (< found start) (eql at found)
         (notany (lambda (m) (and (>= (first m) end) (< (first m) start))) oracle))))

(defun matcher-matches (rope matcher)
  "Every match of MATCHER in ROPE as (START END), as a replacement gathers them
in parallel (LINE-MATCHES)."
  (mapcar (lambda (m) (subseq m 0 2))
          (tuatara.defaults::line-matches rope matcher t 0 (tuatara.text:rope-octet-length rope))))

(defun regex-oracle-ends (pattern text)
  "Where cl-ppcre alone finds PATTERN in TEXT, case ignored, a list of (START END)
in characters, the empty matches left out."
  (loop for (start end) on (cl-ppcre:all-matches (cl-ppcre:create-scanner pattern :case-insensitive-mode t
                                                                                  :multi-line-mode t)
                                                 text)
          by #'cddr
        when (< start end) collect (list start end)))

(define-test (search-agreement regex-agrees)
  :time-limit 900
  ;; each pattern on each text, at each size: every match, how many, the first on each
  ;; line, and the next and the one before from anywhere, as the whole text's scan has them
  (with-evidence-seed
    (dolist (crlf '(nil t :mixed))
      (let* ((text (evidence-text 600 :crlf (eq crlf t) :mixed (eq crlf :mixed)))
             (scanned (make-scanned text))
             (rope (tuatara.text:string->rope text))
             (size (tuatara.text:rope-octet-length rope)))
        (dolist (pattern *agreement-patterns*)
          (let* ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex t))
                 (scanner (tuatara.syntax:compile-regex pattern))
                 (oracle (mapcar (lambda (m) (subseq m 0 2)) (regex-oracle text scanner))))
            (true matcher "~a compiles" pattern)
            (dolist (sizes (agreement-sizes))
              (let ((tuatara.syntax:*serial-window* (first sizes)) (tuatara.syntax:*parallel-piece* (second sizes)))
                ;; where the matches part, not the lists of them, is what the report keeps
                (let ((apart (mismatch oracle (matcher-matches rope matcher) :test #'equal)))
                  (false apart
                         "every match of ~s~:[~;, CRLF~] at ~a: apart at match ~a" pattern
                         (eq crlf t) sizes apart))
                (is = (length oracle) (tuatara.defaults::count-line-matches rope matcher 0 size)
                    "how many ~s~:[~;, CRLF~] at ~a" pattern (eq crlf t) sizes)
                (loop repeat 3
                      for start = (tuatara.text:rope-char-start rope (random size))
                      do (is eql (next-match-at scanner scanned start)
                             (tuatara.syntax:regex-search-forward rope pattern :start start :threads 3)
                             "next ~s from ~a at ~a~:[~;, CRLF~]" pattern start sizes (eq crlf t))
                         (let ((before (tuatara.syntax:regex-search-backward rope pattern :start start :threads 3)))
                           ;; the start of the last match one scan of the whole text has before START
                           (is eql (first (car (last (remove-if-not (lambda (m) (< (first m) start)) oracle)))) before
                               "before ~s from ~a at ~a~:[~;, CRLF~]" pattern start sizes (eq crlf t))
                           (when before
                             (true (nearest-before-p scanner scanned oracle before start)
                                   "before ~s from ~a at ~a: ~a" pattern start sizes before))))))))))))

(define-test (search-agreement named-pattern-in-extended-mode)
  ;; a named pattern with blanks of its own, in extended mode, finds what it stands for, however it is searched for
  (unwind-protect
       (progn
         (tuatara-user:define-named-pattern "greeting" "a greeting and who by" "kia ora user=\\w+")
         (with-evidence-seed
           (dolist (crlf '(nil t))
             (let* ((text (evidence-text 600 :crlf crlf))
                    (rope (tuatara.text:string->rope text))
                    (size (tuatara.text:rope-octet-length rope))
                    (oracle (matches-of-scan text "kia ora user=\\w+")))
               (true oracle)
               (dolist (pattern '("(?x)[[:greeting:]]" "(?x) [[:greeting:]] # who greets" "(?x: [[:greeting:]] )"))
                 (let ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex t)))
                   (is eq t (filter-scan-agrees text pattern :crlf crlf))
                   (is equal oracle (matches-of-scan text pattern) "one scan of ~s" pattern)
                   (dolist (sizes (agreement-sizes))
                     (let ((tuatara.syntax:*serial-window* (first sizes))
                           (tuatara.syntax:*parallel-piece* (second sizes)))
                       (is equal oracle (matcher-matches rope matcher) "every ~s at ~a" pattern sizes)
                       (is = (length oracle) (tuatara.defaults::count-line-matches rope matcher 0 size)
                           "how many ~s at ~a" pattern sizes)
                       (is eql (first (first oracle))
                           (tuatara.syntax:regex-search-forward rope pattern :start 0 :threads 3)
                           "the first ~s at ~a" pattern sizes)
                       (is eql (first (car (last oracle)))
                           (tuatara.syntax:regex-search-backward rope pattern :start size :threads 3)
                           "the last ~s at ~a" pattern sizes)))))))))
    (tuatara.syntax:forget-own-named-pattern "greeting")))

(define-test (search-agreement literal-agrees)
  ;; plain text, case kept and folded, ASCII and every kind of character: all of it, how
  ;; many, and from anywhere both ways the nearest place it stands, at each size
  (with-evidence-seed
    (let* ((text (evidence-text 1500))
           (rope (tuatara.text:string->rope text))
           (size (tuatara.text:rope-octet-length rope)))
      (dolist (needle '("login" "LOGIN" "user=" "example.nz" "kōrero" "Αθήνα" "中文" "😀" "café" "aaaaaaaaaaaaaaaa"
                        "@example.org #" "2026-1" "£1" "ζωή" "kŌrero" "αθήνα" "CAFÉ" "ōtautahi"))
        (dolist (fold '(nil t))
          (let ((oracle (oracle-positions text needle :case-fold fold))
                (wanted (to-octets (if fold (string-downcase needle) needle)))
                (in (to-octets (if fold (string-downcase text) text))))
            (dolist (sizes (agreement-sizes))
              (let ((tuatara.syntax:*serial-window* (first sizes)) (tuatara.syntax:*parallel-piece* (second sizes)))
                (is equalp
                    (coerce oracle 'simple-vector)
                    (literal-match-starts rope needle :case-fold fold :threads 4)
                    "every ~s~:[~;, case folded~] at ~a" needle fold sizes)
                (is = (length oracle)
                    (tuatara.defaults::count-line-matches rope (tuatara.defaults::make-pattern-matcher needle :fold fold) 0 size)
                    "how many ~s~:[~;, case folded~] at ~a" needle fold sizes)
                (loop repeat 6
                      for start = (random size)
                      do (is eql (search wanted in :start2 start)
                             (tuatara.syntax:search-forward rope needle :start start :case-fold fold :threads 3)
                             "next ~s from ~a" needle start)
                         (is eql (search wanted in :from-end t :end2 (min (length in) (+ start (length wanted) -1)))
                             (tuatara.syntax:search-backward rope needle :start start :case-fold fold :threads 3)
                             "before ~s from ~a" needle start))))))))))

(define-test (search-agreement counted-before)
  ;; how many matches come before a match, as C-s counts its place, over a text of
  ;; many pieces: the whole text's scan has as many
  (with-evidence-seed
    (let* ((text (evidence-text 4000))
           (rope (tuatara.text:string->rope text))
           (tuatara.syntax:*parallel-piece* 1000))
      (dolist (pattern '("\\d+" "user=\\w+" "[[:alpha:]]{3}" "kia ora" "\\p{L}+@"))
        (let ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex t))
              (starts (mapcar #'first (regex-oracle text (tuatara.syntax:compile-regex pattern)))))
          (loop repeat 10
                for k = (random (max 1 (length starts)))
                for start = (nth k starts)
                when start
                  do (is = k (tuatara.defaults::count-line-matches rope matcher 0 start)
                         "matches of ~s before the ~:r" pattern (1+ k))))))))

(defun matches-of-scan (text pattern)
  "Every match of PATTERN in TEXT, non-empty ones only, as (START END) octet
offsets, by one scan of the whole text as a string."
  (mapcar (lambda (m) (subseq m 0 2)) (regex-oracle text (tuatara.syntax:compile-regex pattern))))

(defun found-span (&optional start end &rest more)
  "What a search found, as (START END), or NIL when it found nothing."
  (declare (ignore more))
  (and start (list start end)))

(define-test (search-agreement long-line-starts-agree)
  ;; a match whose fixed text lies far into a long line is found from where it begins,
  ;; forward, backward and gathered, as one scan of the whole text finds it
  (dolist (case (list (list (format nil "~a~afoo~%x foo~%" (make-string 5000 :initial-element #\x) "")
                            '("x+foo" "^.*foo" "x{2,}foo" "^x foo"))
                      (list (format nil "~a~a~a~%" (make-string 100 :initial-element #\x)
                                    (make-string 20 :initial-element #\a) (make-string 65530 :initial-element #\b))
                            '("a+" "a+b" "x+a"))))
    (destructuring-bind (text patterns) case
      (let* ((rope (tuatara.text:string->rope text)) (size (tuatara.text:rope-octet-length rope)))
        (dolist (pattern patterns)
          (let ((oracle (matches-of-scan text pattern))
                (matcher (tuatara.defaults::make-pattern-matcher pattern :regex t)))
            (true oracle "~s matches" pattern)
            (is equal oracle (matcher-matches rope matcher) "every match of ~s" pattern)
            (is equal
                (first oracle)
                (multiple-value-call #'found-span (tuatara.syntax:regex-search-forward rope pattern :threads 2))
                "first ~s" pattern)
            (is eql
                (first (car (last oracle)))
                (tuatara.syntax:regex-search-backward rope pattern :start size :threads 2)
                "last ~s" pattern)))))))

(define-test (search-agreement word-characters-as-the-scan-has-them)
  ;; \w, \b and a class of \w take the characters one scan of the whole text takes for a word's, an
  ;; Arabic-Indic zero among them, across the edges of small windows
  (let* ((zero (string (code-char #x660)))
         (text (format nil "~{~a~}" (loop repeat 300 collect (format nil "x~a~a _~a~a.ab " zero zero zero zero))))
         (rope (tuatara.text:string->rope text)))
    (dolist (pattern (list "\\w+" "\\b\\w" "[\\w.]+" "\\W+" (format nil "\\b~a" zero) (format nil "~a\\b" zero)))
      (let ((tuatara.syntax:*serial-window* 700) (tuatara.syntax:*parallel-piece* 900))
        (is equal (matches-of-scan text pattern)
            (matcher-matches rope (tuatara.defaults::make-pattern-matcher pattern :regex t))
            "every match of ~s" pattern)))))

(define-test (search-agreement symbol-characters-one-set)
  ;; a whole symbol is fenced by the same characters that pick it: the pattern of a symbol's
  ;; characters takes what SYMBOL-CHAR-P takes, in Lisp and elsewhere, spaces beyond ASCII too
  (dolist (mode '(tuatara.defaults::lisp-mode tuatara.defaults::text-mode))
    (let ((b (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "symbols") :text "")))
      (unwind-protect
           (progn
             (tuatara.defaults::set-major-mode b mode)
             (let ((scanner (tuatara.syntax:compile-regex (tuatara.defaults::symbol-chars-pattern b))))
               (dolist (code (append (loop for code below 300 collect code) '(#xA0 #x2003 #x3000 #x660 #x1F600)))
                 (let ((char (code-char code)))
                   (is eq (and (tuatara.defaults::symbol-char-p char b) t)
                       (and (regex-oracle (string char) scanner) t)
                       "~a U+~4,'0x" mode code)))))
        (tuatara.buffer:kill-buffer b)))))

(define-test (search-agreement joined-filters-find-what-each-finds)
  ;; the patterns of several filters lit as one find what each finds alone, a back reference and a
  ;; condition on a group's number asking about the filter's own group, an octal character no group
  (let* ((text (format nil "xy ab c ee kn~%o _S8"))
         (patterns '("(x)y" "(a)?(?(1)b|c)" "(e)\\1" "((((((((((((k))))))))))))" "n\\12" "\\137" "\\1238"))
         (groups 0)
         (joined (format nil "~{(?:~a)~^|~}"
                         (mapcar (lambda (pattern)
                                   (prog1 (tuatara.defaults::shift-group-references pattern groups)
                                     (incf groups (tuatara.syntax:pattern-group-count pattern))))
                                 patterns))))
    (is equal (sort (loop for pattern in patterns append (regex-oracle text pattern)) #'< :key #'first)
        (regex-oracle text joined)
        "~s" joined)))

(define-test (search-agreement raw-bytes-stand-alone)
  ;; a raw byte in a pattern finds that byte standing alone, never the same octet inside a
  ;; character: as plain text, as a pattern of no special character, and as \xA9
  (let* ((rope (tuatara.text:octets->rope (coerce #(#xC3 #xA9 32 #xA9 32 #xC3 #xA9) '(vector (unsigned-byte 8)))))
         (size (tuatara.text:rope-octet-length rope))
         (raw (string (code-char #xDCA9))))
    (dolist (way (list (list raw nil) (list raw t) (list "\\xA9" t) (list (concatenate 'string " " raw) nil)))
      (destructuring-bind (pattern regex) way
        (let ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex regex)))
          (is = 1
              (tuatara.defaults::count-line-matches rope matcher 0 size)
              "how many ~s~:[~;, a pattern~]" pattern regex)
          (is equal (if (char= (char pattern 0) #\Space) '(2 4) '(3 4))
              (multiple-value-call #'found-span (tuatara.defaults::matcher-search rope matcher 0 size))
              "where ~s~:[~;, a pattern~]" pattern regex))))))

(define-test (search-agreement empty-match-at-the-end-sees-raw-bytes)
  ;; the empty match at a text's end is judged on the text as a scan decodes it: an octet that is no
  ;; UTF-8 is its raw byte, never a question mark
  (dolist (way '(("(?<=\\?)" nil) ("(?<=\\xFF)" ((2 2))) ("(?<=a\\xFF)" ((2 2)))))
    (destructuring-bind (pattern expected) way
      (let* ((rope (tuatara.text:octets->rope (coerce #(97 #xFF) 'tuatara.text:octets)))
             (matcher (tuatara.defaults::make-pattern-matcher pattern :regex t))
             (found '()))
        (tuatara.defaults::stretch-matches (lambda (s e m g) (declare (ignore m g)) (push (list s e) found) nil)
                                           rope matcher 0 2 t nil nil)
        (is equal expected (reverse found) "~s counted" pattern)
        (is equal (first expected)
            (multiple-value-call #'found-span (tuatara.defaults::matcher-search rope matcher 0 2))
            "~s searched" pattern)))))

(defun stepped-matches (rope matcher forward)
  "Every match of MATCHER in ROPE as C-s and C-r step through them, (START
END) each in order of the text: from one end, from each match on, one
character on after an empty one going forward."
  (let ((size (tuatara.text:rope-octet-length rope))
        (out '())
        (from (if forward 0 (tuatara.text:rope-octet-length rope))))
    (loop
      (multiple-value-bind (s e) (tuatara.defaults::matcher-search rope matcher from
                                                                   (if forward size 0)
                                                                   :forward forward
                                                                   :bound size)
        (unless s (return))
        (push (list s e) out)
        (setf from (cond ((not forward) s)
                         ((< s e) e)
                         ((< e size) (loop for next from (1+ e)
                                           when (= next (tuatara.text:rope-char-start rope next)) return next))
                         (t (return))))))
    (if forward (nreverse out) out)))

(define-test (search-agreement empty-matches-stepped)
  ;; C-s and C-r step through the empty matches as well, just those that are counted and
  ;; replaced, both ways
  (dolist (text (list (format nil "kia ora~%~%tūī  kea~%~%end") (format nil "kea~%~%tui~%")))
    (dolist (crlf '(nil t))
      (let* ((text (if crlf (cl-ppcre:regex-replace-all "\n" text (format nil "~c~c" #\Return #\Newline)) text))
             (rope (tuatara.text:string->rope text)))
        (dolist (pattern '("^$" "^" "$" "\\b" "(?=k)" "a*" "\\s*" "(?<=a)"))
          (let ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex t))
                (counted '()))
            (tuatara.defaults::stretch-matches (lambda (s e m g) (declare (ignore m g)) (push (list s e) counted) nil)
                                               rope matcher 0 (tuatara.text:rope-octet-length rope) t nil nil)
            (setf counted (nreverse counted))
            (true counted "~s matches" pattern)
            (is =
                (length counted)
                (tuatara.defaults::count-line-matches rope matcher 0 (tuatara.text:rope-octet-length rope))
                "how many ~s" pattern)
            (is equal counted (stepped-matches rope matcher t) "~s stepped forward~:[~;, CRLF~]" pattern crlf)
            (is equal (remove (tuatara.text:rope-octet-length rope) counted :key #'first)
                (stepped-matches rope matcher nil) "~s stepped backward~:[~;, CRLF~]" pattern crlf))))))
  ;; just after the last line end is no line: no empty match there, of any pattern
  (let ((rope (tuatara.text:string->rope (format nil "a~%b~%"))))
    (dolist (case '(("$" 2) ("x*" 4) ("^" 2) ("^$" 0) ("\\z" 0) ("\\b" 4)))
      (is = (second case)
          (tuatara.defaults::count-line-matches rope (tuatara.defaults::make-pattern-matcher (first case) :regex t) 0 4)
          "how many ~s" (first case)))))

(define-test (search-agreement files-line-ends-agree)
  ;; search-in-files reads each file's lines as they end: $ before a carriage return and a
  ;; newline in a Windows file, as a search of that file in a buffer finds it, the line
  ;; listed without its carriage return; a file of newlines alone beside it as before
  (let* ((lf (format nil "error~%ok error~%"))
         (crlf (format nil "error~c~%fine~c~%x error~c~%" #\Return #\Return #\Return))
         (text (concatenate 'string lf crlf))
         (corpus (tuatara.defaults::make-file-corpus (tuatara.text:string->rope text)
                                                     (vector "notes.txt" "log.txt")
                                                     (vector 0 (length lf)) "/tmp/")))
    (is equal (list (list 0 1 0 "error") (list 0 2 3 "ok error") (list 1 1 0 "error") (list 1 3 2 "x error"))
        (tuatara.defaults::corpus-lines corpus "error$"))
    (is equal (list (list 1 2 0 "fine")) (tuatara.defaults::corpus-lines corpus "^f.*$ ine"))
    (is equal '() (tuatara.defaults::corpus-lines corpus "error."))))

(define-test (search-agreement files-lines-a-match-runs-over)
  ;; search-in-files lists every line any part of the longest word's match lies on, once,
  ;; the other words checked on each; a match never runs from one file into the next; a
  ;; text cut into chunks for the cores lists the same lines
  (dolist (crlf '(nil t))
    (flet ((text (&rest lines)
             (format nil "~{~a~:[~*~;~c~]~%~}" (loop for line in lines collect line collect crlf collect #\Return))))
      (let* ((one (text "a,b" "foo,c" "zz"))
             (two (text "x,b"))
             (three (text "foo" "head,1" "S2lhIG9yYSBrb3V0b3Uga2F0b2Es" "IHRoZSBrZWEgaXMgYSBwYXJyb3Q=" "tail,2"))
             (corpus (tuatara.defaults::make-file-corpus (tuatara.text:string->rope (concatenate 'string one two three))
                                                         (vector "one.txt" "two.txt" "three.txt")
                                                         (vector 0 (length one) (+ (length one) (length two))) "/tmp/")))
        (dolist (parallel '(nil t))
          (let ((tuatara.defaults::*search-chunk* (if parallel 4 tuatara.defaults::*search-chunk*)))
            (is equal '((0 1 2 "a,b") (0 2 0 "foo,c") (2 1 0 "foo"))
                (tuatara.defaults::corpus-lines corpus "[^,]*foo" :parallel parallel))
            (is equal '((0 1 3 "a,b"))
                (tuatara.defaults::corpus-lines corpus "\\s+foo b" :parallel parallel))
            (is equal '((2 3 0 "S2lhIG9yYSBrb3V0b3Uga2F0b2Es") (2 4 0 "IHRoZSBrZWEgaXMgYSBwYXJyb3Q="))
                (tuatara.defaults::corpus-lines corpus "(?:[A-Za-z0-9+/]{4}\\s*){12,}=*" :parallel parallel))))))))

(define-test (search-agreement files-without-the-fixed-text-passed-over)
  ;; a pattern searched file by file (a lookbehind) reads only the files holding the text every match holds,
  ;; and finds what reading each finds
  (let* ((count 2000)
         (texts (loop for i below count collect (format nil "file ~d~%~:[~;x-needle here~%~]" i (= i 1234))))
         (starts (let ((at 0)) (map 'vector (lambda (text) (prog1 at (incf at (length text)))) texts)))
         (corpus (tuatara.defaults::make-file-corpus (tuatara.text:string->rope (apply #'concatenate 'string texts))
                                                     (map 'vector (lambda (i) (format nil "~d.txt" i))
                                                          (alexandria:iota count))
                                                     starts "/tmp/"))
         (scans 0))
    (sb-int:encapsulate 'tuatara.syntax:map-regex-matches 'counted
                        (lambda (function &rest arguments) (incf scans) (apply function arguments)))
    (unwind-protect
         (progn
           (is equal '((1234 2 2 "x-needle here")) (tuatara.defaults::corpus-lines corpus "(?<=-)needle" :parallel nil))
           (true (< scans 10) "~d scans for ~d files" scans count))
      (sb-int:unencapsulate 'tuatara.syntax:map-regex-matches 'counted))))

(define-test (search-agreement files-lines-of-empty-matches)
  ;; a line a pattern matches as nothing (an empty line, a lookahead alone, x*) is listed by a
  ;; search of files, from memory and from disk, as a search filter keeps it: files of LF and of
  ;; CR LF, ending with a line end or without, a second word that matches as nothing too
  (dolist (crlf '(nil t))
    (dolist (final '(t nil))
      (flet ((text (&rest lines)
               (let ((end (if crlf (format nil "~c~%" #\Return) (string #\Newline))))
                 (format nil "~{~a~^~}~:[~;~a~]"
                         (loop for (line . more) on lines collect line when more collect end) final end))))
        (let* ((texts (list (text "one" "" "  " "two" "foo bar" "xo") (text "foo" "" "  x")))
               (corpus (tuatara.defaults::make-corpus
                        (loop for text in texts for i from 0
                              collect (cons (format nil "~d.txt" i) (tuatara.text:string-octets text)))
                        (loop for text in texts sum (1+ (length text))) "/tmp/")))
          (flet ((listed (input)
                   (mapcar (lambda (line) (subseq line 0 2))
                           (tuatara.defaults::corpus-lines corpus input :parallel nil)))
                 (kept (text pattern)
                   (let ((rope (tuatara.text:string->rope text)))
                     (mapcar (lambda (start) (1+ (tuatara.text:byte->line rope start)))
                             (scan-kept-starts rope (tuatara.defaults::search-filter-matcher
                                                     (tuatara.defaults::make-search-filter pattern))
                                               crlf)))))
            (dolist (pattern '("^$" "^[\\t\\x20]*$" "^(?!.*o).*$" "^(?=foo)" "x*" "$" "\\b" "o$" "(?<=o)" "^\\x20x*"))
              (let ((expected (loop for text in texts for i from 0
                                    append (mapcar (lambda (line) (list i line)) (kept text pattern)))))
                (true expected "~s matches" pattern)
                (is equal expected (listed pattern)
                    "~s from memory~:[~;, CR LF~]~:[~;, a line end last~]" pattern crlf final)
                (uiop:with-temporary-file (:stream s :pathname file :direction :output :type "txt")
                  (write-string (first texts) s)
                  (finish-output s)
                  (is equal (kept (first texts) pattern)
                      (mapcar (lambda (candidate) (second (tuatara.command::candidate-value candidate)))
                              (tuatara.defaults::lines-on-disk (uiop:native-namestring file) "0.txt" "/tmp/"
                                                               pattern :parallel nil))
                      "~s from disk~:[~;, CR LF~]~:[~;, a line end last~]" pattern crlf final))))
            ;; a second word matching as nothing finds the lines the first finds
            (is equal (listed "o") (listed "o ^")
                "a second word ^~:[~;, CR LF~]~:[~;, a line end last~]" crlf final)))))))

(define-test (search-agreement disk-pieces-keep-lines-whole)
  ;; a file searched from disk a piece at a time: a line longer than the piece is searched
  ;; whole, a match across the piece's edge found, ^ only at the line's start, listed once
  (uiop:with-temporary-file (:stream s :pathname file :direction :output :type "txt")
    (format s
            "kia ora~%~aneedle~a~%tail~%"
            (make-string 60 :initial-element #\x)
            (make-string 100 :initial-element #\y))
    (finish-output s)
    (let ((path (uiop:native-namestring file))
          (tuatara.defaults::*search-disk-piece* 64))
      (flet ((found (input)
               (mapcar (lambda (candidate) (second (tuatara.command::candidate-value candidate)))
                       (tuatara.defaults::lines-on-disk path "long.txt" "/tmp/" input :parallel nil))))
        (is equal '(2) (found "needle"))
        (is equal '(2) (found "x+needle"))
        (is equal '(2) (found "^x"))
        (is equal '() (found "^y"))
        (is equal '(3) (found "tail"))))))

(define-test (search-agreement disk-line-too-long-is-told)
  ;; a line longer than is read at once is searched in pieces, a match across their edge missed: the file then
  ;; counts as one not searched whole, its lines found listed all the same
  (uiop:with-temporary-file (:stream s :pathname file :direction :output :type "txt")
    (format s "kia ora~%~a kia~%tail~%" (make-string 20000 :initial-element #\x))
    (finish-output s)
    (let ((path (uiop:native-namestring file))
          (tuatara.defaults::*search-disk-piece* 64) (tuatara.syntax:*regex-longest-match* 64))
      (loop for (longest cut) in '((40000 nil) (100 t))
            do (let ((tuatara.defaults::*search-disk-longest-line* longest))
                 (multiple-value-bind (found unread)
                     (tuatara.defaults::lines-on-disk path "long.txt" "/tmp/" "kia" :parallel nil)
                   (is equal '(1 2)
                       (mapcar (lambda (candidate) (second (tuatara.command::candidate-value candidate))) found))
                   (is eq cut unread)))))))

(define-test (search-agreement disk-pieces-see-the-text-before)
  ;; a file searched from disk a piece at a time is one text: \A matches where the file begins
  ;; alone, and a lookbehind sees the end of the piece before, as in a search of it in memory
  (uiop:with-temporary-file (:stream s :pathname file :direction :output :type "txt")
    (let ((text (format nil "~{foo ~3,'0d~%~}" (loop for i from 1 to 100 collect i))))
      (write-string text s)
      (finish-output s)
      (let ((corpus (tuatara.defaults::make-corpus (list (cons "x.txt" (tuatara.text:string-octets text)))
                                                   (1+ (length text)) "/tmp/"))
            (tuatara.defaults::*search-disk-piece* 64)
            (tuatara.syntax:*regex-longest-match* 64))
        (dolist (pattern '("\\Afoo" "(?<=\\n)foo" "(?<=9\\n)foo" "(?<![\\s\\S])foo"))
          (is equal (mapcar #'second (tuatara.defaults::corpus-lines corpus pattern :parallel nil))
              (mapcar (lambda (candidate) (second (tuatara.command::candidate-value candidate)))
                      (tuatara.defaults::lines-on-disk (uiop:native-namestring file) "x.txt" "/tmp/" pattern
                                                       :parallel nil))
              "~s" pattern))))))

(defun crossing-texts (crlf)
  "Texts whose matches of *CROSSING-AGREEMENT-PATTERNS* run over line ends,
their lines ending with a carriage return and a newline when CRLF: the
evidence, and short lines where a match ends just on the line a fresh scan
from it would match again."
  (flet ((text (&rest lines)
           (format nil "~{~a~:[~*~;~c~]~%~}" (loop for line in lines collect line collect crlf collect #\Return))))
    (list (evidence-text 120 :crlf crlf)
          (text "k,x"
                (make-string 20 :initial-element #\y) "foo,1"
                (make-string 20 :initial-element #\z) "zz,foo" "end")
          (text (concatenate 'string (make-string 20 :initial-element #\z) "a") "b"
                (concatenate 'string "c" (make-string 20 :initial-element #\z))
                "a" "b" "c" "tail,2")
          (text "head,1"
                "S2lhIG9yYSBrb3V0b3Uga2F0b2Es"
                "IHRoZSBrZWEgaXMgYSBwYXJyb3Q="
                "S2lhIG9yYSBrb3V0b3Uga2F0b2Es" "tail,2"))))

(defparameter *crossing-agreement-patterns*
  '("[^,]*foo" "\\s+foo" "\\Wfoo" "[a-c]\\r?\\n[a-c]" "[^,]*login" "\\s+2026" "\\W2026"
    "(?:[A-Za-z0-9+/]{4}\\s*){10,}=*")
  "Patterns whose matches run over line ends, for the ways of finding lines
worked out in pieces.")

(defun kept-by-scan (text pattern crlf keep)
  "TEXT with only the lines one scan of it finds PATTERN on (SCAN-KEPT-STARTS)
left, or with KEEP false those it does not find it on."
  (let* ((rope (tuatara.text:string->rope text))
         (starts (scan-kept-starts rope (tuatara.defaults::search-filter-matcher
                                         (tuatara.defaults::make-search-filter pattern))
                                   crlf)))
    ;; each line's start counted in octets, as the oracle gives them
    (with-output-to-string (o)
      (loop with octet = 0
            for start = 0 then next
            while (< start (length text))
            for next = (let ((newline (position #\Newline text :start start))) (if newline (1+ newline) (length text)))
            when (eq keep (and (member octet starts) t))
              do (write-string text o :start start :end next)
            do (incf octet (length (sb-ext:string-to-octets text :start start :end next :external-format :utf-8)))))))

(define-test (search-agreement keep-and-flush-lines-agree-with-a-scan)
  ;; keep-lines and flush-lines keep or delete every line one scan finds a match on, a
  ;; match running over line ends too: at once, in the background, and in the background
  ;; in pieces of a few lines, where a piece begins inside a match; a pattern slow on
  ;; this text given the time it takes on a busy machine
  (let ((tuatara.runtime:*slow-call-seconds* 10))
    (dolist (crlf '(nil t))
      (dolist (text (crossing-texts crlf))
        (dolist (pattern *crossing-agreement-patterns*)
          (loop for (on-disk here) in '((nil t) (nil nil) (t nil))
                do (dolist (keep '(t nil))
                     (is string= (kept-by-scan text pattern crlf keep)
                         (let ((tuatara.defaults::*rewrite-piece* (if on-disk 16 tuatara.defaults::*rewrite-piece*))
                               (tuatara.defaults::*sort-in-memory-limit* (if on-disk 0
                                                                             tuatara.defaults::*sort-in-memory-limit*)))
                           ;; where matches run over a line's end it is asked: yes
                           (with-questions (prompts t)
                             (session-text
                              (nth-value 1 (run-keys (list (lambda ()
                                                             (let ((b (tuatara.buffer:find-buffer "*scratch*")))
                                                               (when here
                                                                 (setf (tuatara.buffer:buffer-local b :plaintext) t))
                                                               (when crlf (setf (tuatara.buffer:buffer-line-ending b) :crlf))))
                                                           (format nil "C-x h M-x ~a RET ~a RET"
                                                                   (key-string (if keep "keep-lines" "flush-lines"))
                                                                   (key-string pattern)))
                                                     :text text :width 200)))))
                         "~:[flush~;keep~] ~a~:[~;, CRLF~]~:[~;, at once~]~:[~;, in pieces~]" keep pattern crlf here on-disk))))))))

(defun over-ends-by-hand (string pattern crlf ends)
  "The matches of PATTERN in STRING that lie on two lines or more, or records
ending as ENDS says (RECORD-ENDS), as LINES-FOUND gives them: each of one scan's
matches looked at on its own."
  (let* ((rope (tuatara.text:string->rope string))
         (matcher (tuatara.defaults::search-filter-matcher (tuatara.defaults::make-search-filter pattern)))
         (count 0) (first nil))
    (tuatara.defaults::map-matcher-matches
     (lambda (s e m g)
       (declare (ignore m g))
       (when (< s e)
         (let ((after (if ends
                          (nth-value 1 (tuatara.defaults::record-bounds
                                        rope (funcall ends rope (tuatara.text:rope-line-start rope s) t) ends))
                          (nth-value 2 (tuatara.defaults::line-holding
                                        rope s (tuatara.text:rope-line-start rope s) crlf)))))
           (when (< after e)
             (incf count)
             (unless first (setf first s)))))
       nil)
     rope matcher 0 (tuatara.text:rope-octet-length rope))
    (and first (cons count first))))

(define-test (search-agreement matches-over-line-ends-counted)
  ;; the matches running over a line's end and where the first is, in one go and in pieces of a few octets, where a
  ;; match runs from one piece into the next
  (dolist (crlf '(nil t))
    (dolist (text (crossing-texts crlf))
      (dolist (pattern (list* "foo" "o$" "^" "o\\r?\\n" *crossing-agreement-patterns*))
        (let* ((wanted (over-ends-by-hand text pattern crlf nil))
               (rope (tuatara.text:string->rope text))
               (filter (tuatara.defaults::make-search-filter pattern))
               (all (runs-of (list (list 0 (tuatara.text:rope-octet-length rope))))))
          (is equal wanted (nth-value 4 (tuatara.defaults::lines-matching (list filter) rope all crlf))
              "~s~:[~;, CRLF~]" pattern crlf)
          (dolist (piece '(1 40 300))
            (let ((tuatara.defaults::*filter-piece* piece))
              (is equal wanted
                  (nth-value 4 (tuatara.defaults::lines-matching-everywhere filter rope all crlf nil nil nil))
                  "~s~:[~;, CRLF~], in pieces of ~d" pattern crlf piece))))))))

;; a range that runs backwards is refused in the same words however many items its set has, wherever the set stands
(define-test (search-agreement backward-ranges-refused)
  (flet ((why (pattern)
           (multiple-value-bind (matcher why) (tuatara.defaults::make-pattern-matcher pattern :regex t)
             (and (null matcher) why)))
         (set-of (count inverted)
           ;; COUNT characters, no two side by side, and the range from z to b
           (format nil "[~:[~;^~]~{~a~}z-b]" inverted
                   (loop for i below count collect (code-char (+ #x100 (* 2 i)))))))
    (let ((short (why "[z-b]")))
      (true (and (stringp short) (search "nvalid" short)) "~a" short)
      (dolist (count '(1 2 7 8 9 60))
        (dolist (inverted '(nil t))
          (dolist (around '("~a" "k~a" "(k|~a)+" "(?i)~a{2}" "(?:x(?=~a))" "(?<!~a)k" "~a[acegikmoqsuwy]"))
            (let ((pattern (cl-ppcre:regex-replace "~a" around (list (set-of count inverted)))))
              (is equal short (why pattern) "~a" pattern)
              (true (handler-case (progn (tuatara.syntax:compile-look-alikes pattern t) nil) (error () t))
                    "look-alikes of ~a" pattern))))))
    ;; every set is taken or refused alike with the table and without it
    (let ((*random-state* (sb-ext:seed-random-state 20261229))
          (items '("a" "c-e" "z-b" "\\d" "\\w" "\\]" "-" "^" "&" "9-0" "[" "é" "\\S")))
      (dotimes (round (exact-rounds 300))
        (let ((pattern (format nil "x[~{~a~}]" (loop repeat (+ 1 (random 24))
                                                     collect (nth (random (length items)) items)))))
          (flet ((outcome (most)
                   (let ((tuatara.syntax::*set-items-most* most))
                     (handler-case (progn (tuatara.syntax::compile-engine-pattern
                                           (tuatara.syntax::engine-pattern pattern) nil t)
                                          :taken)
                       (error (e) (princ-to-string e))))))
            (is equal (outcome 1000000) (outcome 8) "round ~d of seed 20261229: ~a" round pattern)))))))

;; a set of many characters and ranges is looked up in a table, a small one tried item by item: both by hand here, past
;; the table's end too
(define-test (search-agreement sets-of-many-items-by-hand)
  (loop for (count kinds) in '((8 (:range)) (9 (:property)))
        for items = (loop for i below count collect `(:range ,(code-char (+ 65 (* 3 i))) ,(code-char (+ 66 (* 3 i)))))
        for quick = (tuatara.syntax::quick-sets `(:char-class ,@items))
        do (is equal kinds (remove-duplicates (mapcar #'first (rest quick))) "~d ranges" count))
  (let ((*random-state* (sb-ext:seed-random-state 20261228)) (codes '(#x30 #x41 #x61 #xE0 #x400 #x2FF0 #x3000 #x1D400)))
    (dotimes (round (exact-rounds 60))
      (let* ((ranges (loop repeat (+ 2 (random 14))
                           for low = (+ (nth (random (length codes)) codes) (random 40))
                           collect (cons low (+ low (random 6)))))
             (inverted (zerop (random 2))) (fold (zerop (random 2)))
             (chars (loop repeat 200 collect (code-char (+ (nth (random (length codes)) codes) (random 50)))))
             (pattern (format nil "[~:[~;^~]~{\\x{~x}-\\x{~x}~}~:[~;\\d~]]" inverted
                              (loop for (low . high) in ranges append (list low high)) (zerop (random 3))))
             (digits (search "\\d" pattern))
             (matcher (tuatara.defaults::make-pattern-matcher pattern :regex t :fold fold)))
        (is equal
            (loop for char in chars
                  for taken = (or (and digits (char<= #\0 char #\9))
                                  (some (lambda (one)
                                          (tuatara.runtime:in-ranges-p (char-code one) ranges))
                                        (if fold (list char (char-upcase char) (char-downcase char)) (list char))))
                  collect (if inverted (not taken) (and taken t)))
            (loop for char in chars
                  for rope = (tuatara.text:string->rope (string char))
                  for end = (tuatara.text:rope-octet-length rope)
                  collect (and (tuatara.defaults::matcher-search rope matcher 0 end) t))
            "round ~d of seed 20261228: ~a~:[~;, case ignored~] on ~s" round pattern fold (coerce chars 'string))))))

(define-test (search-agreement sets-in-a-table-as-tried-in-turn)
  ;; what cl-ppcre finds itself, trying each item, on every character below the table's end and some way past it
  (let ((rope (tuatara.text:string->rope
               (coerce (loop for code below #x3400 append (list (code-char code) #\Newline)) 'string))))
    (dolist (set '("[a-ik-mxyzq]" "[abcdefghij]" "[^abcdefghij]" "[abcdefghiſK]" "[α-ωabcdefgh12]" "[\\dabcdefghij]"
                   "[^\\s,;:.!?()]" "[aaaaaaaaaa]" "[\\x{100}-\\x{4000}abcdefgh12]" "[^\\x{2FFF}-\\x{3001}abcdefgh12]"
                   "[^ABCDEFGHIJ]" "[ǅabcdefghij]" "[ßabcdefghij]" "[İıabcdefghij]"))
      (dolist (fold '(nil t))
        (flet ((found (most)
                 (let ((tuatara.syntax::*set-items-most* most) (found '()))
                   (tuatara.syntax:map-regex-matches
                    (lambda (s e m g) (declare (ignore e m g)) (push s found) nil)
                    rope (tuatara.syntax::compile-engine-pattern (tuatara.syntax::engine-pattern set) fold nil)
                    0 (tuatara.text:rope-octet-length rope) :texts nil)
                   found)))
          (let ((found (found 8)))
            (true found "~a" set)
            (is equal (found 1000000) found "~a~:[~;, case ignored~]" set fold)))))))

;; Look-alikes: what is listed is never what the search finds, the wider pattern finds all that it finds, and pieces
;; list what one scan does
(define-test (search-agreement look-alikes-are-what-is-not-found)
  (let* ((swaps '((#\e . #x435) (#\o . #x3BF) (#\0 . #x41E) (#\Space . #xA0) (#\a . #xFF41) (#\- . #x2010)))
         (text (with-evidence-seed
                 (with-output-to-string (out)
                   (loop for char across (evidence-text 60)
                         for swap = (and (zerop (random 12)) (cdr (assoc char swaps)))
                         do (when (zerop (random 90)) (write-char (code-char #x200B) out))
                            (write-char (if swap (code-char swap) char) out)))))
         (rope (tuatara.text:string->rope text))
         (size (tuatara.text:rope-octet-length rope))
         (listed 0))
    (dolist (pattern (append *agreement-patterns* '("failed" "kia ora" "café" "[0-9]+-[0-9]+" "user=\\w+ ip" "o\\w*$")))
      (let ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex t)))
        (multiple-value-bind (places total wider) (look-alikes-in rope pattern)
          (incf listed total)
          (dolist (place places)
            (multiple-value-bind (start end)
                (tuatara.defaults::matcher-search rope matcher (first place) (second place) :bound size)
              (false (and (eql start (first place)) (>= end (second place)))
                     "~a found whole at ~d and listed" pattern (first place))))
          (let ((missed '()))
            (tuatara.defaults::map-matcher-matches
             (lambda (s e m g)
               (declare (ignore m g))
               ;; the wider pattern counts the characters seen, and has a word's edge between those, so that a match
               ;; holding others, or beside one, may be another there
               (unless (or (some (lambda (char)
                                   (or (tuatara.syntax::invisible-char-p char)
                                       (tuatara.runtime:in-ranges-p (char-code char) (tuatara.syntax::mark-ranges))))
                                 (tuatara.text:rope-string
                                  rope :start (tuatara.text:rope-char-start rope (max 0 (1- s)))
                                       :end (tuatara.text:rope-next-boundary rope e)))
                           (tuatara.syntax:map-regex-matches
                            (lambda (a b x y) (declare (ignore b x y)) (<= a s))
                            rope (tuatara.syntax::look-alike-pattern-scanner wider) s (max e (1+ s))
                            :texts nil :bound size))
                 (push s missed))
               nil)
             rope matcher 0 size)
            (is equal '() missed "what ~a finds, and the wider pattern does not" pattern))
          (let ((tuatara.syntax:*parallel-piece* 700) (tuatara.syntax::*look-alike-block* 50))
            (is equal places (look-alikes-in rope pattern :threads 3) "~a in pieces" pattern)))))
    (true (plusp listed))))

;; Look-alikes against a plain oracle: a text is made and written otherwise, letter by letter, so that a reader still
;; sees the first; what the pattern matches there is what the list or the search has to have of the second
(defun written-otherwise (plain)
  "PLAIN, a text of ASCII and é, with some of its characters written in other
ways, and as a second value a vector of where each character of PLAIN then
stands, (START . END), two in one ligature both in the same place."
  (let ((out '()) (at 0) (places (make-array (length plain))) (i 0))
    (flet ((put (&rest codes)
             (dolist (code codes) (push (code-char code) out) (incf at))))
      (loop while (< i (length plain))
            do (let* ((char (char plain i)) (way (random 12)) (count 1)
                      (joined (and (< way 6)
                                   (cdr (find-if (lambda (joined) (eql 2 (mismatch (car joined) plain :start2 i)))
                                                 '(("ss" . #xDF) ("fi" . #xFB01) ("ff" . #xFB00) ("oe" . #x153)))))))
                 (when (= way 6) (apply #'put (nth (random 3) '((#xAD) (#x200B #x2060) (#xFEFF)))))
                 (let ((start at))
                   (cond (joined (put joined) (setf count 2))
                         ((and (= way 7) (char= char #\é)) (put #x65 #x301))
                         (t (put (or (and (= way 7)
                                          (cdr (assoc char '((#\k . #x43A) (#\i . #x456) (#\s . #x455) (#\e . #x435)
                                                             (#\1 . #xFF11) (#\2 . #xFF12) (#\Space . #xA0)))))
                                     (char-code char)))))
                   (loop repeat count do (setf (aref places i) (cons start at)) (incf i))))))
    (values (coerce (nreverse out) 'string) places)))

(defun random-look-alike-pattern ()
  "One to four parts, most of them repeated in one of the ways there are, with a
word's edge at either end or a lookahead after them now and then."
  (flet ((one-of (&rest parts) (nth (random (length parts)) parts)))
    (format nil "~a~{~a~}~a" (if (zerop (random 8)) "\\b" "")
            (loop repeat (1+ (random 4))
                  collect (one-of "a" "k" "i" "s" "f" "o" "e" "ki" "[a-k]" "[a-z]" "\\d" "\\w" "\\s" "." "(?:ki|s)"
                                  "(?:fi)" "[^a]" "1" "é" "[eé]")
                  collect (one-of "" "" "" "+" "*" "?" "{2}" "{2,}" "{1,2}" "+?" "*?" "??" "{2,}?"))
            (case (random 12) (0 "\\b") (1 "(?=[a-k])") (2 "(?=i)") (t "")))))

(define-test (search-agreement look-alikes-as-a-reader-sees-them)
  (let ((*random-state* (sb-ext:seed-random-state 20261230)) (seen 0) (listed 0))
    (dotimes (round (exact-rounds 1500))
      (let* ((pattern (random-look-alike-pattern))
             (plain (map-into (make-string (+ 3 (random 14))) (lambda () (char "aakkiissffoe12  xé" (random 18)))))
             (scanner (tuatara.syntax:compile-regex pattern :case-fold t)))
        (multiple-value-bind (text at) (written-otherwise plain)
          (let ((scanned (make-scanned text)))
            (labels ((octet (index) (aref (scanned-offsets scanned) index))
                     (matches (rope from)
                       (let ((found '()))
                         (tuatara.syntax:map-regex-matches
                          (lambda (s e m g) (declare (ignore m g)) (push (list s e) found) nil)
                          rope scanner from (tuatara.text:rope-octet-length rope) :texts nil)
                         (nreverse found)))
                     (blank-p (start end marks)
                       (every (lambda (char) (or (find char (coded "~~~~~" #xAD #x200B #x2060 #xFEFF #xA0))
                                                 (and marks (char= char (code-char #x301)))))
                              (tuatara.text:rope-string (tuatara.text:string->rope text) :start start :end end)))
                     (holds-p (match start end)
                       ;; MATCH holds what is seen from START to END
                       (destructuring-bind (s e) match
                         (and (< s end) (> e start)
                              (or (<= s start) (blank-p start s nil))
                              (or (>= e end) (blank-p e end t))))))
              (let* ((rope (tuatara.text:string->rope text))
                     (found (matches rope 0))
                     ;; where what a reader sees PATTERN match stands
                     (wanted (loop for (s e) in (regex-oracle-ends pattern plain)
                                   collect (list (octet (car (aref at s))) (octet (cdr (aref at (1- e)))))))
                     (result (multiple-value-list (look-alikes-in text pattern)))
                     (places (first result)))
                (incf seen (length wanted))
                (incf listed (length places))
                (loop for (start end) in wanted
                      do (true (or (some (lambda (place) (and (< (first place) end) (> (second place) start))) places)
                                   (some (lambda (match) (holds-p match start end)) found)
                                   ;; begun inside what is found before it, where no search looks for another
                                   (some (lambda (match) (< (first match) start (second match))) found)
                                   ;; or in one character with it
                                   (and (< 1 (count start at :key (lambda (place) (octet (car place)))))
                                        (find start found :key #'first))
                                   ;; left out, and said so
                                   (some #'plusp (list (fourth result) (fifth result))) (sixth result))
                               "round ~d: ~a on ~s, ~s missed at ~d" round pattern plain text start))
                (loop for (start end) in places
                      ;; what makes it one is in it or beside it, where a word's edge or a lookahead asks
                      do (true (find-if (lambda (char) (> (char-code char) 127))
                                        (tuatara.text:rope-string
                                         rope :start (tuatara.text:rope-char-start rope (max 0 (1- start)))
                                              :end (tuatara.text:rope-next-boundary rope end))))
                         ;; no match holds it, begun where it does or behind what is not seen there
                         (false (loop for from across (scanned-offsets scanned)
                                      while (< from end)
                                      thereis (and (>= from start) (blank-p start from nil)
                                                   (some (lambda (match) (holds-p match start end))
                                                         (matches rope from))))
                                "round ~d: ~a on ~s, ~s found at ~d and listed" round pattern plain text start)
                         ;; a part that takes any character may take a row of invisible ones, and one that takes e the
                         ;; e of é written apart: the search does so too, and a reader sees otherwise
                         (true (or (find #\. pattern) (find #\^ pattern) (find (code-char #x301) text)
                                   (some (lambda (seen) (and (< (first seen) end) (> (second seen) start))) wanted))
                               "round ~d: ~a on ~s, ~s listed at ~d for nothing" round pattern plain text start))))))))
    (true (> seen (exact-rounds 500)) "~d seen" seen)
    (true (> listed (exact-rounds 50)) "~d listed" listed)))

(define-test (search-agreement disk-pieces-agree-with-a-scan)
  ;; a file searched from disk a piece at a time lists the lines one scan of the whole
  ;; file lists, a match running over a piece's end too, LF and CRLF: a text of matches
  ;; running over line ends, larger than a piece and what is read ahead of it together
  (dolist (crlf '(nil t))
    (let* ((block (format nil "~{~a~}" (rest (crossing-texts crlf))))
           (text (with-output-to-string (o)
                   (loop repeat (ceiling (* 1600 1024) (length block)) do (write-string block o))))
           (corpus (tuatara.defaults::make-file-corpus (tuatara.text:string->rope text)
                                                       (vector "x.txt")
                                                       (vector 0) "/tmp/")))
      (uiop:with-temporary-file (:stream s :pathname file :direction :output :type "txt" :external-format :utf-8)
        (write-string text s)
        (finish-output s)
        (dolist (pattern *crossing-agreement-patterns*)
          (dolist (piece '(400009 523777))
            (let* ((tuatara.defaults::*search-disk-piece* piece)
                   (scanned (mapcar (lambda (line) (subseq line 1 3))
                                    (tuatara.defaults::corpus-lines corpus pattern :parallel nil :most 100000)))
                   (from-disk (mapcar (lambda (candidate)
                                        (subseq (rest (tuatara.command::candidate-value candidate)) 0 2))
                                      (tuatara.defaults::lines-on-disk (uiop:native-namestring file) "x.txt" "/tmp/" pattern
                                                                       :parallel nil :most 100000)))
                   (apart (mismatch scanned from-disk :test #'equal)))
              ;; only where they part is kept in the report, not lists of a hundred thousand lines
              (false apart "~a in pieces of ~d~:[~;, CRLF~]: ~d lines against ~d, apart at ~a: ~s against ~s"
                     pattern piece crlf (length scanned) (length from-disk) apart
                     (and apart (nth apart scanned)) (and apart (nth apart from-disk))))))))))

;; How a file's lines end is judged once, from its start, however it is read: the lines a search of files lists have
;; their line ends left off alike from memory, in chunks, among other files and from disk in pieces, held against the
;; lines of the file cut by hand as a visit to it cuts them.
(define-test (search-agreement files-listed-with-their-line-ends-off)
  (flet ((control (text) (substitute #\Return #\r (substitute #\Newline #\n text)))
         (listed (lines) (mapcar (lambda (line) (list (second line) (fourth line))) lines)))
      (loop for (text . wanted) in
            (list (cons (control (format nil "~{x~dyrn~}" (loop for i below 40 collect i)))
                        (loop for i below 40 collect (list (1+ i) (format nil "x~dy" i))))
                  ;; the first line ends in a newline alone: a visit shows the others' carriage returns
                  (cons (control (format nil "xn~{x~dyrn~}" (loop for i below 20 collect i)))
                        (cons (list 1 "x")
                              (loop for i below 20 collect (list (+ i 2) (format nil "x~dy~c" i #\Return)))))
                  ;; the first in both, the others in a newline alone or a carriage return alone
                  (cons (control (format nil "xrn~{x~dyn~}" (loop for i below 20 collect i)))
                        (cons (list 1 "x") (loop for i below 20 collect (list (+ i 2) (format nil "x~dy" i)))))
                  (cons (control "xnx1r") (list (list 1 "x") (list 2 "x1")))
                  (cons (control "xrnx1r") (list (list 1 "x") (list 2 "x1")))
                  (cons (control "xrx1r") (list (list 1 "x") (list 2 "x1")))
                  (cons (control "xnx1rr") (list (list 1 "x") (list 2 "x1")))
                  (cons (control "xnx1rn") (list (list 1 "x") (list 2 (format nil "x1~c" #\Return))))
                  (cons (control "xr") (list (list 1 "x"))))
            do (let ((octets (tuatara.text:string-octets text)) (other (tuatara.text:string-octets (control "zrnzrn"))))
                 (dolist (parallel '(nil t))
                   (let ((tuatara.defaults::*search-chunk* (if parallel 8 tuatara.defaults::*search-chunk*)))
                     (is equal wanted (listed (tuatara.defaults::corpus-lines
                                               (tuatara.defaults::make-file-corpus (tuatara.text:octets->rope octets)
                                                                                   (vector "x.txt") (vector 0) "/")
                                               "x" :parallel parallel))
                         "alone~:[~;, in chunks~] ~s" parallel text)
                     (is equal wanted (listed (tuatara.defaults::corpus-lines
                                               (tuatara.defaults::make-corpus
                                                (list (cons "a" other) (cons "x.txt" octets) (cons "b" other))
                                                (+ 3 (length octets) (* 2 (length other))) "/")
                                               "x" :parallel parallel))
                         "among others~:[~;, in chunks~] ~s" parallel text)))
                 (uiop:with-temporary-file (:stream s :pathname file :direction :output :type "txt"
                                            :element-type '(unsigned-byte 8))
                   (write-sequence octets s)
                   (finish-output s)
                   ;; every way a piece, and the octets read with it before it, can part a line's end
                   (loop for before from 0 to 9
                         do (loop for piece from 10 to 17
                                  do (let ((tuatara.defaults::*search-disk-before* before)
                                           (tuatara.defaults::*search-disk-piece* piece)
                                           (tuatara.syntax:*regex-longest-match* 16))
                                       (is equal wanted
                                           (mapcar (lambda (candidate)
                                                     (let ((value (tuatara.command::candidate-value candidate)))
                                                       (list (second value) (fourth value))))
                                                   (tuatara.defaults::lines-on-disk (uiop:native-namestring file)
                                                                                    "x.txt"
                                                                                    "/" "x" :parallel nil))
                                           "from disk in pieces of ~d, ~d before, ~s" piece before text)))))))))

;; A line of megabytes a search of files finds is listed by its start alone, read no further, and is not offered for
;; editing; one just within what is read is listed whole.
(define-test (search-agreement long-line-listed-by-its-start)
  (let* ((most tuatara.defaults::*listed-line-octets*)
         (long (concatenate 'string "é needle" (make-string (* 40 most) :initial-element #\a)))
         (corpus (tuatara.defaults::make-file-corpus (tuatara.text:string->rope (format nil "one~%~a~%needle" long))
                                                     (vector "x.txt") (vector 0) "/")))
    (tuatara.defaults::corpus-lines corpus "needle")
    (let* ((before (sb-ext:get-bytes-consed))
           (lines (tuatara.defaults::corpus-lines corpus "needle" :parallel nil))
           (made (- (sb-ext:get-bytes-consed) before)))
      (is equal '((2 3) (3 0)) (mapcar (lambda (line) (subseq line 1 3)) lines))
      (true (< made (* 20 most)) "~d octets made" made)
      (true (uiop:string-prefix-p (fourth (first lines)) long))
      ;; one cut says so
      (is equal '(t nil)
          (mapcar (lambda (candidate) (uiop:string-suffix-p (tuatara.command::candidate-string candidate) "a…"))
                  (tuatara.defaults::line-candidates corpus lines)))
      (is equal '(nil "needle")
          (mapcar (lambda (candidate) (fourth (tuatara.command::candidate-value candidate)))
                  (tuatara.defaults::line-candidates corpus lines))))
    ;; blanks alone in what is read of a line are not taken for the whole of it
    (let ((corpus (tuatara.defaults::make-file-corpus
                   (tuatara.text:string->rope (concatenate 'string (make-string (+ most 9) :initial-element #\Space)
                                                           "needle"))
                   (vector "x.txt") (vector 0) "/")))
      (is equal '(nil) (mapcar (lambda (candidate) (fourth (tuatara.command::candidate-value candidate)))
                               (tuatara.defaults::line-candidates corpus
                                                                  (tuatara.defaults::corpus-lines corpus "needle")))))))

;; Filters one after another over the lines of a text, or the records of a CSV that run over several lines.

(defun units-left-plainly (specs string units)
  "Which of UNITS, the lines or records of STRING as (START TEXT-END AFTER) in
characters, the filters of SPECS, (PATTERN HIDE) each, leave: what one leaves in
a row is a text of its own to the next, scanned once from its start. The starts
of those left."
  (dolist (spec specs (mapcar #'first units))
    (destructuring-bind (pattern hide) spec
      (let ((scanner (tuatara.syntax:compile-regex pattern)) (left '()))
        (loop while units
              do (let* ((run (loop for unit = (pop units)
                                   collect unit
                                   while (and units (= (third unit) (first (first units))))))
                        (low (first (first run))) (text (subseq string low (third (first (last run)))))
                        (matches '()))
                   (cl-ppcre:do-scans (start end group-starts group-ends scanner text)
                     ;; no empty match on the empty line after a last line end, which is no line
                     (unless (and (= start end (length text)) (find (char text (1- end)) '(#\Newline #\Return)))
                       (push (cons (+ low start) (+ low end)) matches)))
                   (loop for unit in run
                         for (start text-end after) = unit
                         when (eq (not hide)
                                  (loop for (from . to) in matches
                                        thereis (if (= from to)
                                                    (<= start from text-end)
                                                    (and (< from after) (> to start)))))
                           do (push unit left))))
        (setf units (nreverse left))))))

(defun random-records (lines line-ends)
  "A text of about LINES random lines, LINE-ENDS the ends they may have, a
vector of strings: some are records of a CSV whose quoted field holds line ends
and quotes written double; the last may lack its line end."
  (flet ((pick (vector) (aref vector (random (length vector)))))
    (with-output-to-string (o)
      (loop for i from 1 to lines
            do (if (zerop (random 3))
                   (format o "~d,\"~a~a~a~a\",z" i (pick #("a" "keep" "\"\"" "é")) (pick line-ends)
                           (pick #("b" "START" "\"\"," "END \"\"x\"\"")) (if (zerop (random 3)) (pick line-ends) ""))
                   (loop repeat (random 5)
                         do (write-string (pick #("a" "b" "ab" "é" "x" " " "START" "END" "keep" ",")) o)))
               (unless (and (= i lines) (zerop (random 2))) (write-string (pick line-ends) o))))))

(defun two-values (first second &rest more)
  "FIRST and SECOND, of the values something gives, MORE left out."
  (declare (ignore more))
  (values first second))

(define-test (search-agreement filters-in-turn-as-a-plain-scan)
  (with-evidence-seed
    (let ((patterns #("a" "é" "keep" "b$" "^a" "^" "x*" "$" "\\s*$" "a\\nb" "b\\s+a" "\\s" "START[\\s\\S]*?END"
                      "START[^k]*END" "(?<=a)b" "(?<=\\n)b" "a(?!\\s*b)" "b(?=\\s+k)" "a|b" "[^a]+" "\"\"" "z\\s*\\d"
                      "\\w+" "\\d$" "(?<=keep\\n)x"))
          (newline (string #\Newline)) (both (format nil "~c~%" #\Return))
          (delimited (tuatara.defaults::csv-record-ends 44)))
      (flet ((pick (vector) (aref vector (random (length vector))))
             (held (specs text crlf ends sizes)
               (let* ((rope (tuatara.text:string->rope text)) (size (tuatara.text:rope-octet-length rope))
                      (all (runs-of (list (list 0 size))))
                      (chain (loop for (pattern hide) in specs
                                   collect (tuatara.defaults::make-search-filter pattern :hide hide)))
                      (octets (coerce (loop for i from 0 to (length text)
                                            collect (tuatara.text:string-octet-length (subseq text 0 i)))
                                      'vector))
                      (units (loop for unit in (filter-units rope crlf ends)
                                   collect (mapcar (lambda (at) (position at octets)) unit)))
                      (left (mapcar (lambda (at) (aref octets at)) (units-left-plainly specs text units))))
                 (flet ((same (what expected runs count)
                          (is equal expected (runs-starts rope runs crlf ends) "~a: ~s of ~s" what specs text)
                          (is = (length expected) count "~a counted: ~s of ~s" what specs text)))
                   (multiple-value-call #'same "whole" left
                     (multiple-value-call #'two-values
                                          (tuatara.defaults::lines-matching chain rope all crlf :ends ends)))
                   (dolist (piece sizes)
                     (let ((tuatara.defaults::*filter-screen-piece* piece) (tuatara.defaults::*filter-piece* piece))
                       (multiple-value-call #'same (format nil "the first, in pieces of ~d" piece) left
                         (multiple-value-call #'two-values (tuatara.defaults::lines-matching chain rope all crlf
                                                                                             :ends ends :most 100000)))
                       ;; as the job works them out, one filter after another
                       (let ((runs nil) (count 0))
                         (dolist (filter chain)
                           (multiple-value-setq (runs count)
                             (tuatara.defaults::lines-matching-everywhere filter rope (or runs all) crlf nil nil nil
                                                                          ends runs)))
                         (same (format nil "the job, in pieces of ~d" piece) left runs count))))))))
        ;; cut at every octet round a record of several lines
        (dolist (end (list newline both))
          (dolist (last '("" "tail"))
            (let ((text (format nil "a b~a1,\"one keep~aSTART \"\"b\"\"~aEND\",z~ab a~a~a" end end end end end last)))
              (dolist (specs '((("START" nil)) (("START" t)) (("END" nil) ("keep" nil)) (("one" nil) ("END" t))
                               (("$" nil) ("\"\"b" nil) ("z" nil)) (("a" nil) ("START[\\s\\S]*?END" t) ("$" nil))
                               (("x*" nil) ("o" nil) ("END" nil) ("keep" nil))))
                (held specs text (string= end both) delimited (loop for size from 1 to (length text) collect size))))))
        (dotimes (i 400)
          (let* ((crlf (zerop (random 2))) (records (plusp (random 3)))
                 (text (random-records (1+ (random 25)) (case (random 3)
                                                          (0 (vector newline))
                                                          (1 (vector both))
                                                          (t (vector newline both (string #\Return)))))))
            (when (plusp (length text))
              (held (loop repeat (1+ (random 4)) collect (list (pick patterns) (zerop (random 3))))
                    text crlf (and records delimited) '(1 13 60)))))))))

;; A pattern typed a key at a time, some keys taken back and some typed further in, ends where the whole of it searched
;; for at once does, on the way forward and back: what each key adds may widen what the ones before it match.
(define-test (search-agreement typed-as-searched-at-once)
  (with-evidence-seed
    (let ((parts #("a" "b" "A" "B" "[^a]" "[^b]" "(?<!a)" "(?!b)" "a+" "b*" "a?" "\\b" "\\w" "\\W" "^" "$" "." " " "\\s"
                   "(a)\\1" "(?:ab|b)" "|" "x{1,2}" "\\x61" "\\x4" "\\u0041" "\\Qa" "\\E" "[ab]" "(?i)" "é" "\\d" "1"
                   "\\n" "\\t" "\\101" "(?<=A)" "4" "\\\\" "\\.b" "{" "}" "(?x) a #" "++"))
          (words #("a" "b" "A" "B" "ab" "AB" " " "x" "xx" "1" "é" "bA" "aB" "\\" "\\d" "." "{"))
          (checked 0)
          ;; every search takes long enough to say so, with no editor to say it in
          (tuatara.defaults::*search-notice-delay* 0))
      (flet ((pick (vector) (aref vector (random (length vector)))))
        (dotimes (i 3000)
          (let ((text (with-output-to-string (o)
                        (dotimes (i (+ 3 (random 12)))
                          (write-string (pick words) o)
                          (when (zerop (random 7)) (terpri o)))))
                (pattern (apply #'concatenate 'string (loop repeat (1+ (random 4)) collect (pick parts))))
                (forward (zerop (random 2))) (regex (plusp (random 5))))
            (with-test-buffer (b (tuatara.buffer:unique-buffer-name "typed") :text text)
              (tuatara.command:with-buffer-current (b)
                (let* ((rope (tuatara.buffer:buffer-text b)) (size (tuatara.buffer:buffer-size b))
                       (from (if forward
                                 (tuatara.text:rope-char-start rope (random (1+ (floor size 2))))
                                 (tuatara.text:rope-char-start rope (- size (random (1+ (floor size 3)))))))
                       (typed "") (keys '()))
                  (flet ((state ()
                           (let ((state (tuatara.defaults::make-search-state from forward regex)))
                             (setf (tuatara.defaults::search-state-version state) (tuatara.buffer:buffer-version b))
                             state))
                         (end-of (state)
                           (if (tuatara.defaults::search-state-failing state)
                               :failing
                               (tuatara.defaults::search-state-match state))))
                    (let ((state (state)) (at-once (state)))
                      (flet ((now (text)
                               (push text keys)
                               (setf typed text)
                               (tuatara.defaults::search-text-changed state text)))
                        (loop with left-out = (and (> (length pattern) 1) (zerop (random 3))
                                                   (random (1- (length pattern))))
                              for i from 1 to (length pattern)
                              do (now (if (and left-out (> i left-out))
                                          (concatenate 'string (subseq pattern 0 left-out)
                                                       (subseq pattern (1+ left-out) i))
                                          (subseq pattern 0 i)))
                                 (when (and (plusp (length typed)) (zerop (random 5)))
                                   ;; a key too many, or one of its own, taken back and typed again
                                   (let ((before typed))
                                     (if (zerop (random 2))
                                         (now (concatenate 'string before (string (pick "a|*b\\?1"))))
                                         (now (subseq before 0 (1- (length before)))))
                                     (now before))))
                        ;; the character left out put in where it belongs
                        (unless (string= typed pattern) (now pattern)))
                      (tuatara.defaults::search-set-string at-once pattern)
                      (unless (tuatara.defaults::search-problem at-once)
                        (incf checked)
                        ;; the test keeps what it compares, and must not keep the states: a scanner takes megabytes
                        (let ((expected (end-of at-once)) (found (end-of state)) (keys (reverse keys)))
                          (is equal expected found "~s ~:[back~;on~] from ~d in ~s, typed ~s"
                              pattern forward from text keys)))))))))))
      (true (> checked 1500) "~d patterns checked" checked)))
  ;; with real keys
  (loop for (keys text point) in `(("C-s \\ d RET" "id 7 C:\\x 8" 4) ("C-s \\ b f o o RET" "a foo C:\\foo" 5)
                                   ("C-s [ ^ a ] B RET" "AB xB" 2) ("C-s ( ? < ! a ) b C RET" "AbC xbC" 3)
                                   ("M-> C-r ^ f o o RET" ,(format nil "foo~%bar~%foo") 8)
                                   ("M-> C-r \\ b f o o RET" "foo bar foo" 8) ("M-> C-r x * f o o RET" "foo bar foo" 8))
        do (is = point (session-point (nth-value 1 (run-keys keys :text text :width 80))) "~a in ~s" keys text)))

;; Going back too: a match typed further on may end past the one shown, but never after where the search began.
(define-test (search-agreement typed-back-as-searched-at-once)
  (with-evidence-seed
    (let ((differ '()))
      (flet ((pick (vector) (aref vector (random (length vector)))))
        (dotimes (i 4000)
          (let* ((text (with-output-to-string (o) (loop repeat 16 do (write-string (pick #("a" "a" "b" "ab" "x")) o))))
                 (from (- (length text) (random 8))) (regex (plusp (random 4)))
                 (parts (loop repeat (+ 2 (random 3))
                              collect (if regex (pick #("a" "b" "." "[ab]" "x")) (pick #("a" "a" "b"))))))
            (with-test-buffer (b (tuatara.buffer:unique-buffer-name "back") :text text)
              (tuatara.command:with-buffer-current (b)
                (flet ((found (strings)
                         (let ((state (tuatara.defaults::make-search-state from nil regex)))
                           (setf (tuatara.defaults::search-state-version state) (tuatara.buffer:buffer-version b))
                           (dolist (string strings) (tuatara.defaults::search-set-string state string))
                           (if (tuatara.defaults::search-state-failing state)
                               :failing
                               (tuatara.defaults::search-state-match state)))))
                  (let ((typed (loop with sofar = "" for part in parts
                                     collect (setf sofar (concatenate 'string sofar part)))))
                    (unless (equal (found typed) (found (last typed)))
                      (push (list text from regex (first (last typed))) differ)))))))))
      (is = 0 (length differ) "~s" (first differ))))
  ;; with real keys: none that starts where the search began, or after
  (is = 0 (session-point (nth-value 1 (run-keys "M-> C-b C-b C-b C-b C-b C-b C-b C-r . a b RET"
                                                :text (format nil "aabxx xxb1~%1xBaabxxB "))))))

;; A record of a CSV longer than the search for a record's start reads back, among many: the records left, and how many,
;; are those of one scan, however the text is cut into pieces.
(define-test (search-agreement long-record-over-pieces-counted-once)
  (dolist (inner '("inner line of the long field" "inner line, \"\"quoted\"\", of it"))
    (let* ((text (with-output-to-string (o)
                   (format o "id,text,end~%")
                   (dotimes (i 30000)
                     (if (= i 9000)
                         (progn (format o "~d,\"" i)
                                (dotimes (k 60000) (format o "~a ~d~%" inner k))
                                (format o "last\",z~%"))
                         (format o "~d,plain word,~a~%" i (if (zerop (mod i 100)) "NEEDLE" "y"))))))
           (rope (tuatara.text:string->rope text))
           (all (runs-of (list (list 0 (tuatara.text:rope-octet-length rope)))))
           (ends (tuatara.defaults::csv-record-ends 44)))
      (true (> (tuatara.text:rope-octet-length rope) (* 3/2 tuatara.defaults::+csv-scan-limit+)))
      (dolist (hide '(nil t))
        (let ((filter (tuatara.defaults::make-search-filter "NEEDLE" :hide hide)))
          (destructuring-bind (runs count &rest more)
              (multiple-value-list (tuatara.defaults::lines-matching (list filter) rope all nil :ends ends))
            (declare (ignore more))
            (dolist (piece '(300000 1000000))
              (let ((tuatara.defaults::*filter-piece* piece))
                (multiple-value-bind (runs-here count-here)
                    (tuatara.defaults::lines-matching-everywhere filter rope all nil nil nil nil ends)
                  (true (equalp runs runs-here) "the same lines, in pieces of ~d" piece)
                  (is = count count-here "hide ~a, in pieces of ~d" hide piece))))))))))

(defun every-way-ends (pattern text)
  "How each way of searching TEXT, a string, for PATTERN, a regular expression
over many lines, ends, as a list of (WAY FOUND SHORT): how many it finds, or
:DEEP when the pattern is too deep for the text; SHORT is true when it says that
a longer match may be missing."
  (let* ((rope (tuatara.text:string->rope text)) (size (tuatara.text:rope-octet-length rope))
         (all (runs-of (list (list 0 size)))) (filter (tuatara.defaults::make-search-filter pattern))
         (matcher (tuatara.defaults::search-filter-matcher filter)))
    (macrolet ((way (name form)
                 `(let ((tuatara.syntax:*scan-cut-short* (list nil)))
                    (let ((found (handler-case ,form
                                   (tuatara.runtime:too-deep () :deep)
                                   (storage-condition () :not-told))))
                      (list ,name found (and (car tuatara.syntax:*scan-cut-short*) t))))))
      (list (way "one scan" (nth-value 1 (tuatara.defaults::lines-matching (list filter) rope all nil)))
            (way "a window" (nth-value 1 (tuatara.defaults::lines-matching (list filter) rope all nil :most 10000000)))
            (way "in pieces"
                 (nth-value 1 (tuatara.defaults::lines-matching-everywhere filter rope all nil nil nil nil)))
            (way "counted" (values (tuatara.defaults::count-line-matches rope matcher 0 size)))
            (way "gathered" (length (matcher-matches rope matcher)))
            (way "searched for" (if (tuatara.defaults::matcher-search rope matcher 0 size) 1 0))
            (way "a search of files"
                 (destructuring-bind (lines stopped reach &optional deep)
                     (multiple-value-list
                      (tuatara.defaults::corpus-lines
                       (tuatara.defaults::make-file-corpus rope (vector "x.txt") (vector 0) "/") pattern
                       :most 10000000))
                   (declare (ignore stopped reach))
                   (if deep :deep (length lines))))
            (way "a search of a file on disk"
                 (uiop:with-temporary-file (:stream s :pathname file :direction :output :type "txt")
                   (write-string text s)
                   (finish-output s)
                   (destructuring-bind (lines unread &optional deep)
                       (multiple-value-list
                        (tuatara.defaults::lines-on-disk (uiop:native-namestring file) "x.txt" "/tmp/" pattern
                                                         :most 10000000))
                     (declare (ignore unread))
                     (if deep :deep (length lines)))))))))

;; Letters of two, three and four octets, and line ends of two, wherever a piece is cut: a match of nothing before one
;; is found once, by every way of going through a text in pieces, and a replacement changes nothing else.
(define-test (search-agreement empty-matches-where-a-piece-cuts-a-letter)
  (let ((texts (list (format nil "~{~a~}" (loop repeat 12 collect (format nil "ébb~%€b~c~%😀b b~%" #\Return)))
                     (format nil "~{~a~}" (loop repeat 40 collect "é€😀a")))))
    (dolist (text texts)
      (let* ((rope (tuatara.text:string->rope text)) (size (tuatara.text:rope-octet-length rope)))
        (dolist (pattern '("^" "$" "\\b" "\\B" "(?=é)" "(?=€)" "(?=[😀€])" "(?<!b)(?=é)" "b*" "x*" "(?<=\\n)" "€|"))
          (let* ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex t))
                 (whole '()))
            (tuatara.defaults::stretch-matches (lambda (s e m g) (declare (ignore m g)) (push (list s e) whole) nil)
                                               rope matcher 0 size t nil nil)
            (setf whole (nreverse whole))
            (dolist (piece '(1 2 3 5 7 11))
              (let ((tuatara.syntax:*parallel-piece* piece) (tuatara.syntax:*serial-window* piece))
                (is = (length whole) (tuatara.defaults::count-line-matches rope matcher 0 size)
                    "~s counted in pieces of ~d" pattern piece)
                (is equal whole
                    (mapcar (lambda (match) (subseq match 0 2)) (tuatara.defaults::line-matches rope matcher t 0 size))
                    "~s gathered in pieces of ~d" pattern piece)
                (is equal whole (stepped-matches rope matcher t) "~s forward in pieces of ~d" pattern piece)
                (is equal (remove size whole :key #'first) (stepped-matches rope matcher nil)
                    "~s backward in pieces of ~d" pattern piece)))))))))

(define-modal-test (search-agreement replaced-where-a-piece-cuts-a-letter)
  ;; what a replacement puts in at a match of nothing stands before the letter, never inside it
  (let ((text (format nil "~{~a~%~}" (loop repeat 40 collect "é€😀b"))))
    (dolist (piece '(3 5 7))
      (let ((tuatara.syntax:*parallel-piece* piece) (tuatara.syntax:*serial-window* piece))
        (loop for (pattern wanted) in '(("^" "-é€😀b") ("(?=é)" "-é€😀b") ("(?=€)" "é-€😀b") ("\\b" "-é-€😀-b-"))
              do (is string= (format nil "~{~a~%~}" (loop repeat 40 collect wanted))
                     (session-text (nth-value 1 (run-keys-in-turns
                                                 (list (format nil "% r r ~a / - RET" (typed-keys pattern)) "")
                                                 :text text)))
                     "~s in pieces of ~d" pattern piece))))))

;; A repeated group over more lines than the control stack holds: every way of searching says that the pattern is too
;; deep, and none gives what it found before. The same block, shorter, is found by all.
(define-test (search-agreement too-deep-said-every-way)
  (flet ((block-of (rows)
           (format nil "a~%START~%~{ERROR ~7,'0d something wrong~%~}END~%b~%" (loop for i below rows collect i)))
         (whole (way rows) (if (member way '("counted" "gathered" "searched for") :test #'string=) 1 (+ rows 2))))
    (loop for (pattern deep) in '(("START\\n(?:ERROR.*\\n)+END" t)
                                  ("START\\n(?:ERROR\\s\\d+\\s\\w+\\s(wrong)\\n)*END" t)
                                  ;; one that the engine runs without the depth finds it
                                  ("START\\n(?:ERROR.*?\\n)+?END" nil))
          do (loop for (way found short) in (every-way-ends pattern (block-of 20000))
                   do (is eql (if deep :deep (whole way 20000)) found "~a, ~a" way pattern))
             (loop for (way found short) in (every-way-ends pattern (block-of 200))
                   do (is eql (whole way 200) found "~a, ~a" way pattern)
                      (false short "~a, ~a" way pattern)))))

;; A block longer than the longest match looked for: every way of searching that does not find it says that it may be
;; missing one, and none says so of a block that it finds.
(define-test (search-agreement cut-short-said-every-way)
  (flet ((block-of (rows) (format nil "a~%START~%~{~7,'0d~%~}END~%b~%" (loop for i below rows collect i))))
    (dolist (pattern '("START[\\d\\n]+END" "START[\\s\\S]*?END" "START[^E]*END" "START(?=[\\s\\S]*END)"
                       "\\ASTART[^E]*END|T[^E]*END"))
      (loop for (way found short) in (every-way-ends pattern (block-of 300000))
            do (is eql 0 found "~a, ~a" way pattern)
               (true short "~a, ~a" way pattern))
      (loop for (way found short) in (every-way-ends pattern (block-of 3000))
            do (true (and (integerp found) (plusp found)) "~a, ~a" way pattern)
               (false short "~a, ~a, a block found" way pattern)))))

;; The same for a repeat with a least count, before which another repeat may stop short of the cut.
(define-test (search-agreement cut-short-said-of-counted-repeats)
  (flet ((block-of (rows)
           (format nil "a~%START~%~{~a~}line 77 END~%b~%"
                   (loop repeat rows collect (format nil "some words here, more~%")))))
    (let ((long (block-of 110000)) (short (block-of 1000)))
      (dolist (pattern '("START[\\s\\S]*\\d+\\sEND" "START[\\s\\S]*?\\d+\\sEND" "START[^;]*[0-9]{2}\\sEND"
                         "START[\\s\\S]*(?:\\d\\d)+\\sEND" "START[^;]*?(?:7){2,}\\sEND" "START(?=[\\s\\S]*\\d+\\sEND)"))
        (loop for (way found said) in (every-way-ends pattern long)
              do (is eql 0 found "~a, ~a" way pattern)
                 (true said "~a, ~a" way pattern))
        (loop for (way found said) in (every-way-ends pattern short)
              do (true (and (integerp found) (plusp found)) "~a, ~a" way pattern)
                 (false said "~a, ~a, a block found" way pattern))))
    ;; a lookahead over a text longer than a window is decided by the text, by C-s as by a filter
    (let* ((text (block-of 4500)) (rope (tuatara.text:string->rope text)))
      (loop for (pattern right) in '(("START(?![\\s\\S]*\\d+\\sEND)" 0) ("START(?![\\s\\S]*[0-9]{2}\\sEND)" 0)
                                     ("START(?=[\\s\\S]*\\d+\\sEND)" 1) ("START(?=[^;]*(?:\\d\\d)+\\sEND)" 1))
            do (dolist (thorough '(nil t))
                 (let ((count 0))
                   (tuatara.syntax:map-regex-matches
                    (lambda (&rest match) (declare (ignore match)) (incf count) nil) rope
                    (tuatara.syntax:compile-regex pattern :case-fold nil :thorough thorough)
                    0 (length text) :texts nil)
                   (is = right count "~a, thorough ~a" pattern thorough)))))))

(define-test (search-agreement repeats-note-every-cut)
  ;; a text cut anywhere: where the whole text has a match running on past the cut, the try up to the cut notes it
  (let ((patterns '(";[ab]{2}1" ";[ab]{2,3}1" ";(?:ab){2}1" ";(?:a|b){3,}1" "[^;]*\\d+;" ";a+b+1+" "(?:a\\n){2}b"
                    "\\n{2,}a" ";(a)(?:[ab]){2,}?1" "(;[ab]){2,}1" "a(?:b1|1b){1,2};" "(?:[^;]b){2,4}?[\\n1]")))
    (with-evidence-seed
      (dolist (newline (list (string #\Newline) (format nil "~c~%" #\Return)))
        (loop repeat 60
              for lines = (map 'string (lambda (i) (char (format nil "ab1;ab~%") i))
                               (loop repeat 24 collect (random 7)))
              for text = (cl-ppcre:regex-replace-all "\\n" lines newline)
              for rope = (tuatara.text:string->rope text)
              do (dolist (pattern patterns)
                   (let* ((scanner (progn (tuatara.syntax::forget-compiled-regexes)
                                          ;; a cut anywhere, so any match may be longer than is looked for
                                          (let ((tuatara.syntax:*regex-longest-match* 1))
                                            (tuatara.syntax:compile-regex pattern :case-fold nil :thorough t))))
                          (traits (gethash scanner tuatara.syntax::**regex-traits**))
                          (missed '()))
                     (dotimes (start (length text))
                       (multiple-value-bind (from to) (cl-ppcre:scan scanner text :start start :real-start-pos 0)
                         (when (eql from start)
                           (loop for cut from (1+ start) below to
                                 unless (tuatara.syntax::window-touched-p traits text start (1+ start) cut
                                                                          (list rope 0 cut (length text)) cut)
                                   do (push (list start to cut) missed)))))
                     (is equal '() missed "~s in ~s" pattern text)))))
      (tuatara.syntax::forget-compiled-regexes))))

;; Matches are looked for up to a small length, so that a text need not be over a megabyte to hold a longer one.
(defmacro looking-less-far ((octets) &body body)
  "Run BODY with matches of up to OCTETS octets looked for, on every thread, the patterns compiled for that."
  (let ((standard (gensym "STANDARD")))
    `(let ((,standard tuatara.syntax:*regex-longest-match*))
       (unwind-protect
            (progn (setf tuatara.syntax:*regex-longest-match* ,octets)
                   (tuatara.syntax::forget-compiled-regexes)
                   ,@body)
         (setf tuatara.syntax:*regex-longest-match* ,standard)
         (tuatara.syntax::forget-compiled-regexes)))))

(defun wait-for-running-jobs ()
  "Wait until no job runs."
  (loop while (find-if #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*) do (sleep 0.01)))

(defun long-match-text ()
  "A text of 6,004 lines with a match for START[\\s\\S]*\\d+\\sEND over 130,000 octets long."
  (format nil "head~%START~%~{~a~%~}line 77 END~%tail~%" (loop repeat 6000 collect "some words here, more")))

(defparameter *long-match-pattern* "START[\\s\\S]*\\d+\\sEND"
  "A pattern for the one long match of LONG-MATCH-TEXT.")

;; A lookahead that reads the rest of the text at each place reads it over and over. A quick search and a count shown
;; beside a question leave the rest after so much, the same each time, and say so; everything that lists, counts for
;; good, changes or deletes reads on to the end, and says once that this may take long.
(defmacro looking-little ((most) &body body)
  "Run BODY with lookaheads reading MOST characters before a quick search leaves the rest, on every thread."
  (let ((standard (gensym "STANDARD")))
    `(let ((,standard tuatara.syntax::*look-most*))
       (unwind-protect (progn (setf tuatara.syntax::*look-most* ,most) ,@body)
         (setf tuatara.syntax::*look-most* ,standard)))))

(defun looking-far-text (rows &optional (end (format nil "line 77 END~%")))
  "ROWS lines of words, then END."
  (format nil "~{~a~}~a" (loop repeat rows collect (format nil "some words here, more~%")) end))

(define-test (search-agreement lookaheads-too-far-given-up)
  (let* ((text (looking-far-text 140000 "")) (rope (tuatara.text:string->rope text)))
    (looking-little (20000000)
      (dolist (pattern '("some(?![\\s\\S]*\\d+ END)" "some(?=[^;]*;)" "some(?=.*\\n[^;]*;)"))
        (loop for (thorough bounded) in '((nil nil) (t t))
              do (let* ((matcher (let ((tuatara.syntax:*regex-thorough* thorough))
                                   (tuatara.defaults::make-pattern-matcher pattern :regex t)))
                        (ends (loop repeat 2
                                    collect (let ((tuatara.syntax:*scan-cut-short* (list nil))
                                                  (tuatara.syntax:*looks-bounded* bounded))
                                              (list (tuatara.defaults::count-line-matches rope matcher 0 (length text))
                                                    (tuatara.defaults::cut-short-words
                                                     tuatara.syntax:*scan-cut-short*))))))
                   (is equal (first ends) (second ends) "~a" pattern)
                   (is string= "; part of the text not searched: the pattern looks too far ahead"
                       (second (first ends)) "~a" pattern)))))))

(define-test (search-agreement lookaheads-read-to-the-end)
  (looking-little (1000000)
    (let ((said 0) (hook tuatara.syntax:*long-look-hook*))
      (unwind-protect
           (progn
             (setf tuatara.syntax:*long-look-hook* (lambda () (incf said)))
             (loop for (way found short) in (every-way-ends "some(?=[\\s\\S]*\\d+\\sEND)" (looking-far-text 1500))
                   do (is eql (if (string= way "searched for") 1 1500) found "~a" way)
                      (false short "~a" way))
             ;; one place read from is little; all of them are much, said once by each of the seven that go on
             (is = 7 said))
        (setf tuatara.syntax:*long-look-hook* hook)))
    ;; work given seconds, as on the editor's thread, is left as slow, however short each try
    (let ((rope (tuatara.text:string->rope (looking-far-text 1500))) (tuatara.runtime:*slow-call-seconds* 10)
          (matcher (tuatara.defaults::search-filter-matcher
                    (tuatara.defaults::make-search-filter "some(?=[\\s\\S]*\\d+\\sEND)"))))
      (is equal '(nil :slow)
          (multiple-value-list
           (tuatara.runtime:stoppable-work ((list nil) :slow 10)
             (tuatara.defaults::count-line-matches rope matcher 0 (tuatara.text:rope-octet-length rope))))))))

;; A search of files cuts its text into more chunks the more processors there are: it lists the same with any number.
(define-test (search-agreement files-with-lookaheads-on-any-number-of-processors)
  (looking-little (1000000)
    (let* ((text (looking-far-text 2500)) (cores tuatara.runtime::**cpu-count**)
           (corpus (tuatara.defaults::make-file-corpus (tuatara.text:string->rope text) (vector "x.txt")
                                                       (vector 0) "/")))
      (unwind-protect
           (dolist (count '(1 3 32))
             (setf tuatara.runtime::**cpu-count** count)
             (dolist (parallel '(nil t))
               (let ((tuatara.syntax:*scan-cut-short* (list nil :quiet)))
                 (is = 2500 (length (tuatara.defaults::corpus-lines corpus "some(?=[\\s\\S]*\\d+\\sEND)"
                                                                    :most 10000 :parallel parallel))
                     "~d processors, parallel ~a" count parallel)
                 (false (car tuatara.syntax:*scan-cut-short*) "~d processors, parallel ~a" count parallel))))
        (setf tuatara.runtime::**cpu-count** cores)))))

;; A pattern whose shortest match is long passes over a run of its characters too short for it at once, and finds what
;; one scan of the whole text finds: runs of just the length, one less, one more, several times it, at the text's
;; start and end, of letters of one octet and more, however the text is cut into pieces.
(define-test (search-agreement long-repeats-with-and-without-room)
  (flet ((run-of (text count) (format nil "~v@{~a~:*~}" count text)))
    (let ((texts (list (format nil "~a;~a é;~a~%~a~%b" (run-of "x" 5000) (run-of "x" 4999) (run-of "xX" 5100)
                               (run-of "x" 5001))
                       (format nil "é~a~%~a;~a;a" (run-of "É" 4999) (run-of "éÉ" 2600) (run-of "é" 5000))
                       (format nil "ab;~a~%;~a" (run-of "ab" 2499) (run-of "ab" 7600)))))
      (dolist (text texts)
        (let* ((rope (tuatara.text:string->rope text)) (size (tuatara.text:rope-octet-length rope)))
          (dolist (pattern '("x{5000}" "X{5000}" "é{5000}" "[xé]{5000,}" "x{5000}$" "(?:ab){2500}" "(?:ab){2500,}b?$"
                             "x{4999};" "é{5000}(?=;)" "(?<=;)x{4999}" "x{2500}x{2500}|b{9000}" "[^;]{5000}"))
            (let* ((tree (if (string= pattern "X{5000}") pattern (format nil "(?i)~a" pattern)))
                   (whole (loop with start = 0
                                for (from to) = (multiple-value-list
                                                 (cl-ppcre:scan (cl-ppcre:create-scanner tree :multi-line-mode t) text
                                                                :start start))
                                while from
                                collect (list (tuatara.text:string-octet-length (subseq text 0 from))
                                              (tuatara.text:string-octet-length (subseq text 0 to)))
                                do (setf start to))))
              (dolist (thorough '(nil t))
                (let ((matcher (let ((tuatara.syntax:*regex-thorough* thorough))
                                 (tuatara.defaults::make-pattern-matcher pattern :regex t))))
                  (dolist (piece '(11003 1000000))
                    (let ((tuatara.syntax:*parallel-piece* piece) (tuatara.syntax:*serial-window* piece))
                      (is equal whole
                          (mapcar (lambda (match) (subseq match 0 2))
                                  (tuatara.defaults::line-matches rope matcher t 0 size))
                          "~a, pieces of ~d" pattern piece)
                      (is = (length whole) (tuatara.defaults::count-line-matches rope matcher 0 size)
                          "~a counted, pieces of ~d" pattern piece))))))))))))

;; Each place of such a run is not tried on its own: the scan reads it some few times, not once from each place.
(define-test (search-agreement runs-without-room-passed-over)
  (dolist (letter '("x" "é"))
    (let* ((text (format nil "~a~v@{~a~:*~}~%~a" (looking-far-text 3000) 69999 letter (looking-far-text 3000)))
           (rope (tuatara.text:string->rope text)) (size (tuatara.text:rope-octet-length rope))
           (matcher (tuatara.defaults::make-pattern-matcher (format nil "~a{70000}" letter) :regex t))
           (tries 0))
      (unwind-protect
           (progn (sb-int:encapsulate 'tuatara.syntax::window-scan 'tried
                                      (lambda (scan &rest arguments) (incf tries) (apply scan arguments)))
                  (false (tuatara.defaults::matcher-search rope matcher 0 size)))
        (sb-int:unencapsulate 'tuatara.syntax::window-scan 'tried))
      (true (< tries 100) "~a tried ~d times" letter tries))))

;; The same through the commands: what is replaced, asked at or at once, split, and filtered is all there is.
(define-modal-test (search-agreement lookaheads-read-to-the-end-by-commands)
  (looking-little (1000000)
    (let ((text (looking-far-text 1500)) (pattern (key-string "some(?=[\\s\\S]*\\d+\\sEND)")))
      (dolist (threshold '(33554432 0))
        (let ((tuatara.defaults::*rewrite-threshold* threshold))
          (dolist (keys '("% r r ~a / X RET" "C-x h M-x k e e p - l i n e s RET ~a RET"
                          "% M-x s p l i t - s e l e c t i o n RET ~a RET"))
            (multiple-value-bind (f editor)
                (run-keys-in-turns (list (format nil keys pattern) "") :text text)
              (false (search "not searched" (session-message editor)) "~a" keys)
              (case (char keys 2)
                (#\r (is = 1500 (count #\X (session-text editor)) "~a" keys))
                (#\x (is = 1500 (count #\Newline (session-text editor)) "~a" keys))
                (t (true (tuatara.frontend.fake:fake-frame-showing f "1,500") "~a" keys)))))
          (multiple-value-bind (f editor)
              (run-keys (list (format nil "% M-x q u e r y - r e p l a c e - r e g e x p RET ~a / X RET" pattern)
                              "y" "!" #'wait-for-running-jobs :tick)
                        :text text :width 120)
            (declare (ignore f))
            (is = 1500 (count #\X (session-text editor)) "asked, threshold ~d" threshold)))))))

;; A match longer than is looked for, or left out so, is told of at the end of an asked replacement as of any other.
(define-modal-test (search-agreement asked-replacement-says-what-it-missed)
  (looking-less-far (20000)
    (let ((text (format nil "START~%1 END~%~a" (long-match-text))))
      (dolist (answers '(("y") ("!")))
        (multiple-value-bind (f editor)
            (run-keys (append (list (format nil "% M-x q u e r y - r e p l a c e - r e g e x p RET ~a / X RET"
                                            (key-string "START[^;]*?\\d+\\sEND")))
                              answers (list :tick))
                      :text text :width 120)
          (declare (ignore f))
          (is = 1 (count #\X (session-text editor)))
          (is string= "Replaced 1 occurrence; a match may be longer than the 19.5 KiB looked through"
              (session-message editor)
              "~a" answers))))))

(defun keys-typed-later (keys later seconds text &key asking mode)
  "Run an editor session on a scratch buffer holding TEXT with KEYS, and LATER,
more keys as strings half a second apart, typed SECONDS after them; return the
editor, and the seconds until the editor read the first of LATER and until no
work was left running. ASKING is true when KEYS leave a question open, which
ends with the last event: small ones keep it there meanwhile. MODE names the
buffer's major mode."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 120 :height 8)) (typed nil) (read nil))
    (setf (tuatara.frontend.fake::fake-pending f) #'tuatara.frontend.fake::fake-events)
    (flet ((since (time) (/ (- time typed) internal-time-units-per-second)))
      (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
        (when scratch (tuatara.buffer:kill-buffer scratch)))
      (let ((buffer (tuatara.buffer:make-buffer "*scratch*" :text text)))
        (when mode (tuatara.defaults::set-major-mode buffer mode)))
      (tuatara.frontend.fake:fake-queue-keys f keys)
      (when asking
        (loop repeat (* 25 seconds) do (tuatara.frontend.fake:fake-queue-event f (lambda () (sleep 1/20)))))
      (let* ((typing (sb-thread:make-thread
                      (lambda ()
                        (sleep seconds)
                        (setf typed (get-internal-real-time))
                        (tuatara.frontend.fake:fake-queue-event f (lambda () (setf read (get-internal-real-time))))
                        (loop for (keys . more) on later
                              do (tuatara.frontend.fake:fake-queue-keys f keys)
                                 (when more (sleep 1/2))))
                      :name "test keys typed later"))
             (editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                                   :buffer (tuatara.buffer:find-buffer "*scratch*"))))
        (sb-thread:join-thread typing)
        (wait-for-running-jobs)
        (values editor (and read (since read)) (since (get-internal-real-time)))))))

;; However long the lookaheads read, the editor goes on reading keys, and C-g or C-x J ends the work soon, with the
;; text as it was: the pattern reads some 20,000 million characters here, and none of its lookaheads needs more than the
;; longest window.
(define-modal-test (search-agreement long-lookaheads-stop-soon)
  (let ((text (looking-far-text 40000)) (pattern (key-string "some(?=[\\s\\S]*\\d+\\sEND)")))
    (loop for (keys . later) in '(("% r r ~a / X RET" "C-x J y")
                                  ("C-x h M-x k e e p - l i n e s RET ~a RET" "C-x J y")
                                  ("% M-x s p l i t - s e l e c t i o n RET ~a RET" "C-x J y")
                                  ("% M-x q u e r y - r e p l a c e - r e g e x p RET ~a / X RET !" "C-g")
                                  ("C-x / s ~a" "C-g") ("C-s ~a" "C-g"))
          do (multiple-value-bind (editor read ended) (keys-typed-later (format nil keys pattern) later 2 text
                                                                   :asking (char= #\a (char keys (1- (length keys))))
                                                                   :mode (and (eql 0 (search "C-x /" keys))
                                                                              'tuatara.defaults::log-mode))
               (is string= text (session-text editor) "~a" keys)
               (true (and read (< read 2)) "~a: read after ~a" keys read)
               (true (< ended 6) "~a: ended after ~a" keys ended)))))

;; A search standing at a match, or failing, while its text is edited: afterwards it stands at a match its pattern has
;; in the text as it is, or fails where a search begun then does too. What a pattern looks at past a match's own ends,
;; and text that comes where nothing was found, count as the match's own text does.
(define-test (search-agreement standing-while-edited-as-searched-after)
  (with-evidence-seed
    (let ((words #("a" "b" "foo" "x" " " "yy" "é" "bar")) (found 0) (failed 0))
      (flet ((pick (vector) (aref vector (random (length vector)))))
        (dotimes (i 1500)
          (with-test-buffer (b (tuatara.buffer:unique-buffer-name "standing")
                               :text (with-output-to-string (o)
                                       (dotimes (i 40)
                                         (write-string (pick words) o)
                                         (when (zerop (random 8)) (terpri o)))))
            (tuatara.command:with-buffer-current (b)
              (labels ((place ()
                         (tuatara.text:rope-char-start (tuatara.buffer:buffer-text b)
                                                       (random (1+ (tuatara.buffer:buffer-size b)))))
                       (edit ()
                         (let ((at (place)))
                           (if (or (zerop (random 2)) (= at (tuatara.buffer:buffer-size b)))
                               (tuatara.buffer:buffer-insert b at (pick #("foo" "b" "x" "bar" " " "zq")))
                               (tuatara.buffer:buffer-delete b at (tuatara.buffer:buffer-forward-char b at 1)))))
                       (settle (state)
                         (loop repeat 4000
                               do (tuatara.defaults::search-keep-up state)
                                  (when (tuatara.defaults::search-state-background state)
                                    (tuatara.defaults::search-take-in state))
                               while (tuatara.defaults::search-state-background state) do (sleep 0.001)))
                       (first-from (state from)
                         (multiple-value-bind (start end)
                             (funcall (tuatara.defaults::search-finder state from) (constantly nil))
                           (and start (cons start end)))))
                (let* ((forward (plusp (random 3)))
                       (pattern (pick #("foo" "zq" "foo(?=.*bar)" "(?<=x)b" "\\bfoo" "foo$" "a.*b" "b\\s+a" "x(?!.*x)"
                                        "foo\\n" "(?<=bar\\n)." "yy")))
                       (low (place)) (high (max low (place)))
                       (region (and (zerop (random 2)) (< low high) (cons low high)))
                       (state (tuatara.defaults::make-search-state (cond ((null region) (place)) (forward low) (t high))
                                                                   forward t region)))
                  (setf (tuatara.defaults::search-state-version state) (tuatara.buffer:buffer-version b))
                  (tuatara.defaults::search-set-string state pattern)
                  (settle state)
                  (loop repeat (1+ (random 2)) do (edit))
                  (settle state)
                  (let ((match (tuatara.defaults::search-state-match state))
                        (afresh (first-from state (tuatara.defaults::search-start-offset state))))
                    (cond ((tuatara.defaults::search-state-failing state)
                           (incf failed)
                           (is eq nil afresh "~s fails, ~:[back~;on~]" pattern forward))
                          (t
                           (incf found)
                           (setf (tuatara.defaults::search-state-direction state) t)
                           (is equal (first-from state (car match)) match "~s ~:[back~;on~]" pattern forward))))))))))
      (true (and (> found 300) (> failed 300)) "~d found, ~d failed" found failed))))

;; A filtered list drawn again with entries it had, marked, moved, some gone or some changed: what its filters are
;; carried over with, without matching again, is what they leave when worked out for the list as it is.
(define-test (search-agreement list-drawn-again-as-filtered-afresh)
  (with-evidence-seed
    (let ((carried-over 0) (anew 0))
      (flet ((pick (vector) (aref vector (random (length vector))))
             (source (lines entries)
               (tuatara.defaults::make-list-source (format nil "~{~a~%~}" lines) nil nil (coerce entries 'simple-vector)
                                                   0)))
        (dotimes (i 2000)
          (let* ((count (+ 2 (random 5)))
                 (texts (loop repeat count
                              collect (format nil "~a ~a" (pick #("alpha" "beta" "gamma" "D")) (random 3))))
                 (entries (loop for k below count collect (list :entry k)))
                 (old (source (loop for text in texts collect (concatenate 'string "  " text)) entries))
                 (again (loop for text in texts
                              for entry in entries
                              unless (zerop (random 12))
                                collect (cons (format nil "~a~a" (pick #("  " "  " "> " " D"))
                                                      (if (zerop (random 12)) (pick #("alpha 1" "beta 2")) text))
                                              entry)))
                 (again (if (zerop (random 3)) (reverse again) again))
                 (new (source (mapcar #'car again) (mapcar #'cdr again)))
                 (filtering (tuatara.defaults::make-list-filtering))
                 (filters (loop repeat (1+ (random 2))
                                collect (tuatara.defaults::make-search-filter
                                         (pick #("alpha" "a \\d" "alpha\\s+\\d" "\\d\\s+beta" "[^x]*beta" "^>" "^\\s+D"
                                                 "(?<=\\n)  a" "\\Dalpha" "2$" "\\bD" "D" "1\\n"))
                                         :hide (zerop (random 3))))))
            (setf (tuatara.defaults::list-filtering-apart filtering) (zerop (random 2))
                  (tuatara.defaults::list-filtering-filters filtering) filters)
            (flet ((worked-out (source)
                     (let ((bits nil))
                       (loop for filter in filters
                             for row = (multiple-value-list
                                        (tuatara.defaults::work-out-filter filtering filter source bits))
                             do (setf bits (first row))
                                (apply #'tuatara.defaults::keep-worked-out filter source row)
                             collect (cons filter row)))))
              (worked-out old)
              (let* ((held (tuatara.defaults::filters-held-for filtering old))
                     (carried (tuatara.defaults::carried-filters filtering old new (cdr held))))
                (if carried (incf carried-over) (incf anew))
                (when carried
                  (is equal (worked-out new) carried "~s of ~s, was ~s"
                      (mapcar #'tuatara.defaults::search-filter-string filters) again texts)))))))
      (true (and (> carried-over 200) (> anew 200)) "~d carried over, ~d anew" carried-over anew))))

;; A match over many lines, longer than the quick reach of a search as it is typed, is found whole by a filter, alone
;; and after another, however it comes to be made, and by a search of files, as a count and a replacement find it.
(define-test (search-agreement long-matches-in-filters-and-files)
  (let* ((line (format nil "keep ~a~%" (make-string 58 :initial-element #\k)))
         (text (with-output-to-string (o)
                 (dotimes (i 4)
                   (dotimes (j (- 16384 (floor 40000 128))) (write-string line o))
                   (format o "keep START~%")
                   (dotimes (k 600) (write-string line o))
                   (format o "keep END~%"))
                 (dotimes (i 300) (write-string line o))))
         (pattern "START[\\s\\S]*?END") (wanted (* 4 602))
         (rope (tuatara.text:string->rope text))
         (all (coerce (list 0 (tuatara.text:rope-octet-length rope)) '(simple-array fixnum (*))))
         (keep (tuatara.defaults::make-search-filter "keep")) (block (tuatara.defaults::make-search-filter pattern)))
    (flet ((left (filters &rest keys)
             (nth-value 1 (apply #'tuatara.defaults::lines-matching filters rope all nil keys))))
      (is = wanted (left (list block)))
      (is = wanted (left (list keep block)))
      (is = wanted (left (list keep block) :most 10000000))
      ;; the filter a prompt makes of what is typed
      (let ((state (tuatara.defaults::make-search-state 0 t t nil nil (tuatara.buffer:make-buffer "*typed filter*"))))
        (unwind-protect
             (progn
               (setf (tuatara.defaults::search-state-string state) pattern)
               (is = wanted (left (list keep (tuatara.defaults::make-search-filter
                                              pattern :matcher (tuatara.defaults::search-matcher state))))))
          (tuatara.buffer:kill-buffer (tuatara.defaults::search-state-filtering state)))))
    (is = 4 (tuatara.defaults::count-line-matches
             rope (let ((tuatara.syntax:*regex-thorough* t)) (tuatara.defaults::make-pattern-matcher pattern :regex t))
             0 (tuatara.text:rope-octet-length rope)))
    (is = wanted (length (tuatara.defaults::corpus-lines
                          (tuatara.defaults::make-file-corpus rope (vector "x.txt") (vector 0) "/") pattern
                          :most 100000)))))

;; What a pattern looking back finds in the columns of a rectangle, small and large, and in a stretch replaced, is what
;; one scan of the text finds there: the text before is seen, past the line before too, none after.
(define-test (search-agreement rectangle-and-replacement-look-back)
  (with-evidence-seed
    (dotimes (i 150)
      (let* ((text (with-output-to-string (o)
                     (dotimes (row (+ 2 (random 5)))
                       (dotimes (k (random 7)) (write-string (aref #("a" "b" "x" " " "é") (random 5)) o))
                       (terpri o))))
             (left (random 4)) (right (+ left 1 (random 4))))
        (with-test-buffer (b (tuatara.buffer:unique-buffer-name "columns") :text text)
          (tuatara.command:with-buffer-current (b)
            (let* ((rope (tuatara.buffer:buffer-text b)) (size (tuatara.buffer:buffer-size b))
                   (block (tuatara.defaults::make-block-scope 0 size left right nil nil 8))
                   (rows (loop for line below (tuatara.buffer:buffer-line-count b)
                               for at = (tuatara.buffer:buffer-goto-line b line)
                               for (start end) = (and (< at size)
                                                      (multiple-value-list
                                                       (tuatara.display:buffer-screen-slice b at left right)))
                               when (and start (< start end)) collect (cons start end))))
              (flet ((plainly (pattern stretches)
                       (flet ((index (octet) (length (tuatara.text:rope-string rope :end octet)))
                              (octet (index) (tuatara.text:string-octet-length (subseq text 0 index))))
                         (loop with scanner = (tuatara.syntax:compile-regex pattern)
                               for (start . end) in stretches
                               append (loop with from = (index start)
                                            for (s e) = (multiple-value-list
                                                         (cl-ppcre:scan scanner text :start from :end (index end)
                                                                                     :real-start-pos 0))
                                            while s
                                            collect (cons (octet s) (octet e))
                                            do (setf from e))))))
                (dolist (pattern '("(?<=[ab]\\s)\\w" "(?<=b\\n.)a" "(?<!b\\n)a" "(?<=x\\n)a" "(?<=\\n\\n)a" "\\ba" "^a"
                                   "(?<=a.)b" "a(?!b)"))
                  (let ((expected (plainly pattern rows)))
                    (is equal expected
                        (values (tuatara.defaults::split-search (tuatara.defaults::split-matcher pattern nil) rows))
                        "~s in columns ~d-~d of ~s" pattern left right text)
                    (is equal expected
                        (mapcar (lambda (match) (cons (first match) (second match)))
                                (tuatara.defaults::block-matches rope (tuatara.defaults::split-matcher pattern t) block
                                                                 (list (cons 0 size))))
                        "~s in columns ~d-~d of ~s, large" pattern left right text))
                  ;; replaced in the whole text: as many as one scan finds, where it finds them
                  (let* ((expected (plainly pattern (list (cons 0 size))))
                         (wanted (with-output-to-string (o)
                                   (loop with from = 0
                                         for (start . end) in expected
                                         do (write-string (tuatara.text:rope-string rope :start from :end start) o)
                                            (write-string "<>" o)
                                            (setf from end)
                                         finally (write-string (tuatara.text:rope-string rope :start from) o)))))
                    (with-test-buffer (c (tuatara.buffer:unique-buffer-name "replaced") :text text)
                      (tuatara.command:with-buffer-current (c)
                        (is = (length expected)
                            (tuatara.defaults::run-substitution
                             c (tuatara.defaults::make-search-line :pattern pattern :replacement "<>" :flags "g")
                             t 0 (tuatara.buffer:buffer-size c) "in the test" 0)
                            "~s in ~s" pattern text)
                        (is string= wanted (tuatara.buffer:buffer-string c) "~s in ~s" pattern text)))))))))))))

(define-test (search-agreement byte-order-mark-is-text)
  ;; UTF-8 text starting with a byte order mark is searched, its first line too
  (uiop:with-temporary-file (:stream s :pathname file :direction :output :type "txt" :element-type '(unsigned-byte 8))
    (write-sequence (append (list #xEF #xBB #xBF)
                            (coerce (sb-ext:string-to-octets (format nil "kiwi one~%two~%kiwi three~%")) 'list)) s)
    (finish-output s)
    (is equal '(1 3) (mapcar (lambda (candidate) (second (tuatara.command::candidate-value candidate)))
                             (tuatara.defaults::lines-on-disk (uiop:native-namestring file) "bom.txt" "/tmp/" "kiwi"
                                                              :parallel nil)))))

(defun scan-spans (rope pattern)
  "Every non-empty match of PATTERN in ROPE as (START END), as a scan of the
rope window by window finds them (MAP-REGEX-MATCHES)."
  (let ((spans '()))
    (tuatara.syntax:map-regex-matches (lambda (start end &rest more)
                                        (declare (ignore more))
                                        (when (> end start) (push (list start end) spans))
                                        nil)
                                      rope (tuatara.syntax:compile-regex pattern) 0
                                      (tuatara.text:rope-octet-length rope))
    (nreverse spans)))

(define-test (search-agreement inverted-class-of-one-line-end-crosses)
  ;; a set leaving out only one kind of line end holds the other, so its matches go over lines
  (flet ((crosses (pattern) (tuatara.syntax::crosses-lines-p (cl-ppcre:parse-string pattern))))
    (true (crosses "[^\\r]*x"))
    (true (crosses "[^\\n]"))
    (false (crosses "[^\\n\\r]+"))
    (false (crosses "[^\\r\\n,]*x")))
  (dolist (case (list (list (format nil "xx~%bar") "[^\\r]*bar")
                      (list (format nil "ab~%bar") "\\w+[^\\r]bar")
                      (list (format nil "ab~cbar" #\Return) "\\w+[^\\n]bar")))
    (destructuring-bind (text pattern) case
      (let ((oracle (matches-of-scan text pattern)))
        (true oracle "~s matches" pattern)
        (is equal oracle (scan-spans (tuatara.text:string->rope text) pattern) "every match of ~s" pattern)))))

(define-test (search-agreement end-anchor-inside-looks-at-every-window)
  ;; \z inside a lookahead or one choice of several does not keep the scan to the text's end
  (let* ((text (concatenate 'string "xfoo" (make-string (* 2 1024 1024) :initial-element #\b)))
         (rope (tuatara.text:string->rope text)))
    (dolist (case '(("x(?!\\z)" 0) ("foo|\\z" 1) ("(?:foo|bar)(?=b)" 1)))
      (destructuring-bind (pattern at) case
        (is eql at (tuatara.syntax:regex-search-forward rope pattern) "first ~s" pattern)))
    (is eql (1- (length text)) (tuatara.syntax:regex-search-forward rope "b\\z"))
    (is eql (1- (length text)) (tuatara.syntax:regex-search-forward rope "(?:a|b)\\z"))
    (true (tuatara.syntax::end-anchored-p (cl-ppcre:parse-string "(x|y\\Z)\\z")))
    (false (tuatara.syntax::end-anchored-p (cl-ppcre:parse-string "x(?!\\z)")))
    (false (tuatara.syntax::end-anchored-p (cl-ppcre:parse-string "foo|\\z")))))

(define-test (search-agreement hex-octets-found-as-they-are)
  ;; octets asked for in hex are found as exactly those octets: 0a is the line feed alone,
  ;; never a carriage return, and the octets of a character are found inside it
  (let ((rope (tuatara.text:string->rope (format nil "a~cb~c~cc~cé" #\Return #\Return #\Newline #\Newline))))
    (flet ((forward (hex &optional (start 0))
             (multiple-value-list (tuatara.syntax:search-forward rope (tuatara.defaults::parse-octets hex)
                                                                 :start start)))
           (backward (hex)
             (tuatara.syntax:search-backward rope (tuatara.defaults::parse-octets hex))))
      (is equal '(4 5) (forward "0a"))
      (is equal '(6 7) (forward "0a" 5))
      (is eql 6 (backward "0a"))
      (is equal '(6 9) (forward "0a c3 a9"))
      (is equal '(8 9) (forward "a9"))
      (is equal '(nil) (forward "0D 0A 0D"))))
  ;; only ASCII hex digits ask for octets: a digit of another script, Arabic-Indic or full-width, asks for none
  (false (tuatara.defaults::parse-octets (format nil "~c1" (code-char #x663))))
  (false (tuatara.defaults::parse-octets (format nil "3~c" (code-char #xff11)))))

(define-test (search-agreement shaded-past-the-stretch-shown)
  ;; a queued replacement's shade sees the text past the last row shown up to where the job ends, so that a
  ;; match running past that row, or looking ahead past it, is shaded as the job will change it
  (with-test-buffer (b "*shade-past*" :text (format nil "foo bar~%"))
    (let ((rope (tuatara.buffer:buffer-text b)))
      (dolist (case '(("foo(?= bar)" (0)) ("o b" (2)) ("bar$" ())))
        (destructuring-bind (pattern starts) case
          (let ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex t)))
            (is equal starts
                (mapcar #'first (tuatara.defaults::matcher-shading rope matcher (list (cons 0 3)) :high 8))
                "~s" pattern)))))))

;;; the matches lit while a replacement is typed, as MATCHES-IN-VIEW finds them for a state
(defun lit-for-replacement (rope matcher pieces)
  "The (START END) of the matches lit in the whole of ROPE while a replacement
of MATCHER's matches is typed, limited to PIECES, or to the whole text for
NIL."
  (let ((state (tuatara.defaults::make-search-state 0 t t nil (list :flags "")))
        (size (tuatara.text:rope-octet-length rope)))
    (sb-int:encapsulate 'tuatara.defaults::search-pieces 'given (lambda (function state)
                                                                 (declare (ignore function state))
                                                                 pieces))
    (unwind-protect
         (mapcar (lambda (m) (subseq m 0 2))
                 (tuatara.defaults::matches-in-view state rope matcher (list (cons 0 size)) size))
      (sb-int:unencapsulate 'tuatara.defaults::search-pieces 'given))))

(define-test (search-agreement lit-while-typed-as-replaced)
  ;; the matches lit while a replacement is typed are those it replaces, over the whole text and over pieces
  ;; (cursors, a block) that begin and end inside lines
  (let ((tuatara.syntax:*parallel-piece* 7))
    (dolist (crlf '(nil t))
      (let ((text (let ((end (if crlf (format nil "~c~c" #\Return #\Newline) (string #\Newline))))
                    (format nil "foo foo~afoo~ao~aab o~afo~aoo foo~aaaa aaa~a" end end end end end end end))))
        (dolist (pattern '("foo" "o\\s+f" "o\\r?\\n" "o$" "\\b" "o+" "aa"))
          (with-test-buffer (b "*lit-as-replaced*" :text text)
            (let* ((rope (tuatara.buffer:buffer-text b))
                   (size (tuatara.text:rope-octet-length rope))
                   (matcher (tuatara.defaults::make-pattern-matcher pattern :regex t)))
              (dolist (pieces (list nil (list (cons 1 6) (cons 9 size)) (list (cons 0 2) (cons 2 13) (cons 30 size))))
                (is equal (mapcar (lambda (m) (subseq m 0 2))
                                  (tuatara.defaults::pieces-line-matches rope matcher t (or pieces (list (cons 0 size)))))
                    (lit-for-replacement rope matcher pieces)
                    "~s in ~s~:[~;, CR LF~]" pattern pieces crlf)))))))))

(defun searched-in-pieces (rope matcher ranges &key (piece 1))
  "What a split's search in the background finds of MATCHER in RANGES of ROPE:
its pieces, of about PIECE
octets ending at line starts (a line each as standard), done one by one and
then joined as its job joins them (MEND-SEAMS). The matches, (START . END) in
order."
  (let* ((tuatara.defaults::*rewrite-piece* piece)
         (groups (tuatara.defaults::scope-groups rope ranges))
         (pieces (coerce (loop for group in groups append (cdr group)) 'simple-vector))
         (index (make-hash-table :test 'eq))
         (found (make-array (length pieces) :initial-element #()))
         (job (tuatara.defaults::%make-search-rewrite
               :rope rope :matcher matcher :scope ranges :groups groups :found found
               :index index :count (list 0) :hidden (list 0) :pieces pieces)))
    (loop for piece across pieces for i from 0 do (setf (gethash piece index) i))
    (loop for piece across pieces do (tuatara.defaults::run-piece job piece))
    (tuatara.defaults::mend-seams job)
    (loop for offsets across found
          nconc (loop for k from 0 below (length offsets) by 2
                      collect (cons (aref offsets k) (aref offsets (1+ k)))))))

(define-test (search-agreement split-as-replaced)
  ;; s on a selection holds every match in it: found at once, and piece by piece as in the background, the
  ;; same as each range searched alone, and as a replacement replaces them
  (dolist (crlf '(nil t))
    (let ((text (let ((end (if crlf (format nil "~c~c" #\Return #\Newline) (string #\Newline))))
                  (format nil "foo foo~afoo~ao~aab o~afo~aoo foo~aaaa aaa~a" end end end end end end end))))
      (dolist (pattern '("foo" "o\\s+f" "o\\r?\\n" "o$" "\\b" "o+" "aa"))
        (with-test-buffer (b "*split-every*" :text text)
          (let* ((rope (tuatara.buffer:buffer-text b))
                 (size (tuatara.text:rope-octet-length rope))
                 (matcher (tuatara.defaults::make-pattern-matcher pattern :regex t)))
            (dolist (ranges (list (list (cons 0 size)) (list (cons 1 6) (cons 9 size))
                                  (list (cons 0 2) (cons 2 13) (cons 30 size))))
              (tuatara.command:with-buffer-current (b)
                (let ((wanted (loop for range in ranges
                                    append (tuatara.defaults::split-search matcher (list range)))))
                  (true wanted "~s in ~s finds some" pattern ranges)
                  (is equal wanted (tuatara.defaults::split-search matcher ranges)
                      "~s in ~s at once~:[~;, CR LF~]" pattern ranges crlf)
                  (is equal wanted (searched-in-pieces rope matcher ranges)
                      "~s in ~s by pieces~:[~;, CR LF~]" pattern ranges crlf)
                  (unless (member pattern '("o$" "\\b") :test #'string=)
                    (is equal wanted
                        (mapcar (lambda (m) (cons (first m) (second m)))
                                (tuatara.defaults::pieces-line-matches rope matcher t ranges))
                        "~s in ~s as replaced~:[~;, CR LF~]" pattern ranges crlf)))))))))))

(define-test (search-agreement gone-to-in-pieces-as-replaced)
  ;; going from match to match in a replacement limited to pieces (cursors, a block), forward or back, goes
  ;; to the matches it replaces, each piece searched on its own: a match running past a piece's end is
  ;; left out, one starting on a character of several octets too, never looked for without end; the empty
  ;; match just at a piece's end is gone to both ways
  (dolist (case `(("éa b éa" "éa?" ((0 . 2)) t) ("ab c ab" "ab?" ((0 . 1)) t) ("ab c ab" "ab?" ((0 . 1) (5 . 7)) t)
                  ("éa éa" "a|éa" ((2 . 3) (4 . 7)) t) (,(format nil "x~%y~%x") "^" ((0 . 3) (4 . 5)) t)
                  (,(format nil "abc def~%ghi~%") "$" ((0 . 3) (8 . 11)) t)
                  (,(format nil "abc def~%ghi~%") "x*" ((0 . 3) (8 . 11)) t)
                  (,(format nil "abc def~%ghi~%") "\\b" ((0 . 3) (8 . 11)) t)
                  ("ab c ab" "ab" ((0 . 1) (5 . 7)) nil) ("abab" "ab" ((1 . 3)) nil)))
    (destructuring-bind (text pattern pieces regex) case
      (let* ((rope (tuatara.text:string->rope text))
             (size (tuatara.text:rope-octet-length rope))
             (matcher (tuatara.defaults::make-pattern-matcher pattern :regex regex))
             (replaced (mapcar (lambda (m) (subseq m 0 2))
                               (tuatara.defaults::pieces-line-matches rope matcher t pieces)))
             (forward (handler-case
                          (sb-ext:with-timeout 10
                            (loop with from = 0
                                  for (s e) = (multiple-value-list
                                               (tuatara.defaults::pieces-search pieces nil rope matcher from size t
                                                                                size nil))
                                  while s
                                  collect (list s e)
                                  do (setf from (cond ((/= s e) e)
                                                      ((>= e size) (1+ size))
                                                      (t (tuatara.text:rope-next-boundary rope e))))
                                  while (<= from size)))
                        (sb-ext:timeout () :endless)))
             (backward (handler-case
                           (sb-ext:with-timeout 10
                             (loop with from = size
                                   for (s e) = (multiple-value-list
                                                (tuatara.defaults::pieces-search pieces nil rope matcher from 0 nil
                                                                                 size nil))
                                   while s
                                   collect (list s e) into found
                                   do (setf from s)
                                   finally (return (reverse found))))
                         (sb-ext:timeout () :endless))))
        (is equal replaced forward "~s in ~s, pieces ~s" pattern text pieces)
        (is equal replaced backward "~s in ~s, pieces ~s, going back" pattern text pieces)))))

(define-modal-test (search-agreement line-end-asked-as-replaced-at-once)
  ;; a match taking a line's end replaced at each question leaves the next line's match to ask at, as the
  ;; replacement made at once replaces it
  (let ((text (format nil "o~%ab o~%cd~%")))
    (is string= (session-text (nth-value 1 (run-keys (format nil "C-x h r r ~a RET" (key-string "o\\n/X")) :text text)))
        (session-text (nth-value 1 (run-keys (format nil "C-x h r q ~a RET X RET y y" (key-string "o\\n"))
                                             :text text))))))

(define-test (search-agreement replacement-parts-read-once)
  ;; & \1 \n \u \l \U \E in a replacement, and what each match costs: the text it makes, no more
  (dolist (case '(("<&>" "ab" nil "<ab>") ("\\2-\\1" "ab" #("a" "b") "b-a") ("\\u\\1\\n\\l&" "Ab" #("xy") "Xy~%ab")
                  ("\\U&\\E c" "ab" nil "AB c") ("\\L\\uFOO\\e" "x" nil "Foo") ("\\3" "x" #("a") "")))
    (destructuring-bind (replacement matched groups wanted) case
      (is string= (format nil wanted) (tuatara.defaults::expand-replacement replacement matched groups)
          "~s" replacement)))
  (let ((text-of (tuatara.defaults::replacement-text-function "<\\1>&\\n" t nil))
        (groups (vector "b")))
    (funcall text-of "abc" groups)
    (let ((before (bytes-consed)))
      (dotimes (i 10000) (funcall text-of "abc" groups))
      (let ((per-match (/ (- (bytes-consed) before) 10000.0)))
        (true (< per-match 96) "~,1f octets made for each match" per-match)))))

(define-test (search-agreement needle-line-at-a-carriage-return)
  ;; a needle's line in a block of text read: a carriage return ends a line unless a newline follows it, and
  ;; one at the block's end, whose next octet is not read yet, ends none
  (flet ((line (text from)
           (let ((octets (tuatara.text:string-octets text)))
             (multiple-value-list (tuatara.syntax::needle-line octets (length octets) (tuatara.text:string-octets "ab")
                                                               nil from)))))
    (is equal '(2 5) (line (format nil "x~cab~cy" #\Return #\Return) 0))
    (is equal '(3 7) (line (format nil "x~c~cab~c~cy" #\Return #\Newline #\Return #\Newline) 0))
    (is equal '(2 5) (line (format nil "x~cab~c" #\Return #\Return) 0))
    (is equal '(1 3) (line (format nil "xab") 1))
    (is equal '(nil) (line "xyz" 0))))

(define-modal-test (search-agreement sight-then-job-replaces-as-at-once)
  ;; a replacement over a large scope, made at once on the lines in sight and by a job on the rest, leaves
  ;; the text one made at once in memory leaves: matches taking a line's end at the edge of sight, a
  ;; lookbehind into a line changed in sight, replacements that add and take away lines
  (let ((text (with-output-to-string (o) (loop for i below 400 do (format o "foo ~d bar  ~%" i))))
        (in-sight 0))
    (sb-int:encapsulate 'tuatara.defaults::mapper-after-sight 'counted
                        (lambda (function &rest arguments)
                          (incf in-sight)
                          (apply function arguments)))
    (unwind-protect
         (dolist (case '(("%o/0" t) ("%\\n/;" nil) ("%\\s+/_" nil) ("%bar\\s*\\nfoo/X" nil) ("%  \\n/|" nil)
                         ("%\\s+$/" nil) ("%r  $\\n?/R" nil) ("%(?<=\\n)foo/F" t) ("%^foo/F" t)
                         ("%\\d+ bar  \\nfoo \\d+/J" nil) ("\\n/;" nil) ("bar\\s*\\nfoo/X" nil)
                         ("%(?<=bar  \\n)foo|bar/Z" t) ("%bar/\\n" t) ("%o \\d+ b/" t) ("%$/;" t) ("%^/> " t)
                         ("o/0" t) ("%\\d+/<&&>" t) ("%r  \\z|foo 0/E" t) ("%\\bfoo\\b(?= 1)/G" t)))
           (destructuring-bind (typed sight) case
             (dolist (reach '(65536 60))
               ;; % here: the whole buffer selected; else a cursor selecting the whole text
               (let* ((keys (format nil "r r ~a RET" (key-string (string-left-trim "%" typed))))
                      (turns (if (char= (char typed 0) #\%)
                                 (list (format nil "C-x h ~a" keys) "")
                                 (one-cursor-over-all keys "")))
                      (in-memory (session-text (nth-value 1 (run-keys-in-turns turns :text text :width 120))))
                      (before in-sight)
                      ;; every scope goes to the background, the job in tiny pieces
                      (mixed (let ((tuatara.defaults::*split-sight-octets* reach)
                                   (tuatara.defaults::*rewrite-threshold* 0)
                                   (tuatara.defaults::*rewrite-piece* 40)
                                   (tuatara.defaults::*rewrite-checkpoint* 16))
                               (session-text (nth-value 1 (run-keys-in-turns turns :text text :width 120
                                                                                   :height 12))))))
                 (false (string= text in-memory) "~a changes nothing" typed)
                 (is string= in-memory mixed "~a with ~d octets in sight" typed reach)
                 ;; the lines in sight are replaced at once only for a pattern kept within a line
                 (when (= reach 60)
                   (is eq sight (> in-sight before) "~a replaced in sight first" typed))))))
      (sb-int:unencapsulate 'tuatara.defaults::mapper-after-sight 'counted))))

(define-test (search-agreement escape-repeated-whole)
  ;; a quantifier after an escape written with digits repeats the character the escape stands for,
  ;; as the same character written another way: possessive, greedy and lazy
  (let ((text (format nil "AAAA4111 ~c~c1 a~c~c ab 1111" #\Tab #\Tab #\Tab #\Tab)))
    (dolist (case '(("\\x41++" "A++") ("\\x41*+" "A*+") ("\\x41{2}+" "A{2}+") ("\\x41?+4" "A?+4")
                    ("\\x9++" "\\t++") ("\\x9++1" "\\t++1") ("\\101++" "A++") ("\\11++" "\\t++")
                    ("(a)\\1++" "(a)(?>\\1+)") ("(1)\\1++" "(1)(?>\\1+)") ("\\0101++" "\\x081++")
                    ("\\x41+" "A+") ("\\x41+?" "A+?")))
      (destructuring-bind (pattern same) case
        (is equal (cl-ppcre:all-matches (tuatara.syntax:compile-regex same :case-fold nil) text)
            (cl-ppcre:all-matches (tuatara.syntax:compile-regex pattern :case-fold nil) text)
            "~s finds what ~s finds" pattern same)))))

(define-test (search-agreement folded-letters-compiled-once)
  ;; a search ignoring case for text with a letter another letter folds to (s, the long s) goes by the
  ;; pattern in each stretch holding that other letter, the pattern compiled once for all of them
  (let* ((text (with-output-to-string (o)
                 (dotimes (i 40) (format o "~a~c~%" (make-string 40000 :initial-element #\x) (code-char #x17F)))
                 (write-string "KISS" o)))
         (rope (tuatara.text:string->rope text))
         (compiled 0)
         (kiss (- (tuatara.text:rope-octet-length rope) 4)))
    (sb-int:encapsulate 'tuatara.syntax::literal-scanner 'counted
                        (lambda (function &rest arguments) (incf compiled) (apply function arguments)))
    (unwind-protect
         (let ((tuatara.syntax:*serial-window* (* 64 1024 1024)))
           (is = kiss (tuatara.syntax:search-forward rope "kiss" :case-fold t :threads 1))
           (is = 1 compiled "forward")
           (setf compiled 0)
           (is = kiss (tuatara.syntax:search-backward rope "kiss" :case-fold t :threads 1))
           (setf compiled 0)
           (false (tuatara.syntax:search-backward rope "kiss" :case-fold t :threads 1 :start kiss))
           (is = 1 compiled "backward")
           (setf compiled 0)
           (let ((found 0))
             (tuatara.syntax:map-literal-matches (lambda (s e m g) (declare (ignore s e m g)) (incf found) nil)
                                                 rope "kiss" 0 (tuatara.text:rope-octet-length rope) :case-fold t)
             (is = 1 found))
           (is = 1 compiled "every match"))
      (sb-int:unencapsulate 'tuatara.syntax::literal-scanner 'counted))))

(defun walked-match (pattern string)
  "A function of a place in STRING giving where the first match of PATTERN at or
after it starts and ends, two values, NIL when there is none: cl-ppcre asked at
one place after another whether a match starts there, and never where one may."
  (let* ((at 0)
         (scanner (cl-ppcre:create-scanner
                   `(:sequence (:filter ,(lambda (place) (and (= place at) place)) 0)
                               ,(tuatara.syntax::with-pattern-syntax (cl-ppcre:parse-string pattern)))
                   :case-insensitive-mode t :multi-line-mode t)))
    (lambda (from)
      (loop for start from from to (length string)
            do (setf at start)
               (multiple-value-bind (s e) (cl-ppcre:scan scanner string :start start :real-start-pos 0)
                 (when s (return (values s e))))))))

(defun random-dot-star-pattern (&key across)
  "A pattern of a .* or the like, most often after something of no width, and
something after it; one that reads no line end when ACROSS, but a . that takes
any character."
  (flet ((one-of (&rest parts) (nth (random (length parts)) parts)))
    (let* ((edges (if across '("\\b" "\\B" "\\A" "\\z") '("\\b" "\\B" "^" "$" "\\A" "\\Z" "\\z" "(?-m)" "(?-m:$)")))
           (star (one-of ".*" ".*?" ".+" ".{0,}" "(.*)" "(.*?)" "(?:.*)" "(?:.)*" "(?:.){0,}?" "(?>.*?)" "(?>.*)"
                         "(.)*" "((.)*)" "(?:(.)){0,}" "(?<n>.)*" "(?:.*|b)" "(?:.*b)?"
                         "(?i:.*)" "a?.*" "(?:.*b|a)" "(.*a)" ".*.*"))
           (before (loop repeat (random 3)
                         collect (let ((edge (nth (random (length edges)) edges)))
                                   (one-of edge edge edge (format nil "(~a)" edge) (format nil "(?:~a|b)" edge)
                                           (format nil "(?:~a)?" edge) (format nil "(?:~a){1}" edge)
                                           "(?=a)" "(?!b)" "(?<=a)" "(?<!b)" "()" "(?:)" "(?i)" "(?#n)")))))
      (format nil "~:[~a~;(?s)~*~]~{~a~}~a~a" across (one-of "" "" "(?s)") before star
              (one-of "" "b" "b" "a\\b" "\\w*" "\\b" "(a|b)b" (if across "\\z" "$")
                      ;; the first group met again, where there is one
                      (if (find #\( (cl-ppcre:regex-replace-all "\\(\\?(?!<n>)" (format nil "~{~a~}~a" before star) ""))
                          (one-of "b\\1" "b(?(1)a|b)" "b?(?(1)b|a)")
                          "[^a]"))))))

(define-test (search-agreement dot-star-found-wherever-it-starts)
  ;; from every place in a text, the match a walk over every place finds first: cl-ppcre passes places over
  ;; for a pattern it takes to begin with .*
  (let ((*random-state* (sb-ext:seed-random-state 20261228)) (found 0) (inside 0))
    (dotimes (round (exact-rounds 3000))
      (let* ((across (zerop (random 4)))
             (pattern (random-dot-star-pattern :across across))
             (string (map-into (make-string (1+ (random 9)))
                               (lambda () (char (if across (format nil "aabb  é~c~c" #\Return #\Newline)
                                                    (format nil "aabb  é~%~%"))
                                                (random 9)))))
             (offsets (scanned-offsets (make-scanned string)))
             (rope (tuatara.text:string->rope string))
             (scanner (tuatara.syntax:compile-regex pattern :case-fold t))
             (walked (walked-match pattern string))
             (apart '()))
        (loop for from from 0 to (length string)
              do (multiple-value-bind (start end) (funcall walked from)
                   (when start (incf found) (when (< from start) (incf inside)))
                   (multiple-value-bind (s e) (cl-ppcre:scan scanner string :start from :real-start-pos 0)
                     (unless (and (eql s start) (eql e end)) (push (list from :in-a-string s e) apart)))
                   ;; an empty match at the text's end is none for this one, which finds what starts before it
                   (let ((first nil))
                     (tuatara.syntax:map-regex-matches
                      (lambda (s e m g) (declare (ignore m g)) (setf first (list s e)))
                      rope scanner (aref offsets from) (tuatara.text:rope-octet-length rope) :texts nil :empty t)
                     (unless (equal first (and start (< start (length string))
                                               (list (aref offsets start) (aref offsets end))))
                       (push (list from first) apart)))))
        (is equal '() apart "round ~d: ~s on ~s" round pattern string)))
    (true (> found (exact-rounds 3000)) "~d found" found)
    (true (> inside (exact-rounds 500)) "~d past where looked from" inside)))

(define-test (search-agreement dot-star-keeps-to-the-starts-of-lines)
  ;; where .* does begin the pattern nothing is lost by it, and its places are not all tried
  (dolist (case '((".*b" nil) ("(.*)b" nil) ("(?:.*)b" nil) ("(?i).*b" nil) ("(?s).*b" nil) ("^.*b" nil) ("\\b^.*b" nil)
                  (".*(a)\\1" nil) ("(.*)(a)\\2" nil) ("(?:.*b|c)" nil) ("a.*b" nil) ("\\ba.*b" nil) ("\\b.+b" nil)
                  ("\\b.*b" t) ("$.*b" t) ("(?s)^.*b" t) ("(.*)b\\1" t) ("(?<n>.*)b\\k<n>" t)
                  ("((.)*)(?(2)b|a)" t) ("(?<n>.)*(?(1)b|a)" t) (".*(a)?(?(1)b|a)" nil) ("(.)*(a)?(?(2)b|a)" nil)
                  ("(.)*b\\1" nil)))
    (destructuring-bind (pattern all) case
      (is eq all (tuatara.syntax::start-passed-over-p (tuatara.syntax::pattern-tree pattern)) "~s" pattern))))

(define-test (search-agreement text-end-anchors-match-at-the-end-alone)
  ;; \z and \Z in one choice of several or in a lookahead match where the text ends, never at the end of
  ;; a window or a line the scan tries the pattern on: every match, how many, the first and the last, held
  ;; against answers written out
  (dolist (final-newline '(t nil))
    (let* ((lines 40000)
           (text (let ((all (format nil "~{line ~d x~%~}" (loop for i below lines collect i))))
                   (if final-newline all (subseq all 0 (1- (length all))))))
           (rope (tuatara.text:string->rope text))
           (size (tuatara.text:rope-octet-length rope))
           ;; where the last x stands
           (x (if final-newline (- size 2) (- size 1))))
      (dolist (case (list (list "x\\Z|qqq" (list (list x (1+ x))))
                          (list "\\d x(?=\\Z)" (list (list (- x 2) (1+ x))))
                          (list "x(?=\\z)" (if final-newline '() (list (list x (1+ x)))))
                          (list "x\\z|line 7 " (if final-newline '((63 70)) (list '(63 70) (list x (1+ x)))))
                          (list "(?:qqq|x)\\n?\\z" (list (list x size)))
                          (list "9 x(?!\\n?\\z)" (1- (/ lines 10)))
                          (list "(?=line 3999\\d x\\n?(\\z|l))line" 10)))
        (destructuring-bind (pattern wanted) case
          (let ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex t)))
            (dolist (sizes (agreement-sizes))
              (let ((tuatara.syntax:*serial-window* (first sizes)) (tuatara.syntax:*parallel-piece* (second sizes))
                    (found (matcher-matches rope matcher)))
                (if (listp wanted)
                    (is equal wanted found "every ~s~:[, no final newline~;~] at ~a" pattern final-newline sizes)
                    (is = wanted (length found) "how many ~s~:[, no final newline~;~] at ~a"
                        pattern final-newline sizes))
                (is = (if (listp wanted) (length wanted) wanted)
                    (tuatara.defaults::count-line-matches rope matcher 0 size)
                    "~s counted~:[, no final newline~;~] at ~a" pattern final-newline sizes)
                (when (listp wanted)
                  (is equal (first wanted)
                      (multiple-value-call #'found-span (tuatara.defaults::matcher-search rope matcher 0 size))
                      "first ~s~:[, no final newline~;~] at ~a" pattern final-newline sizes)
                  (is equal (car (last wanted))
                      (multiple-value-call #'found-span
                        (tuatara.defaults::matcher-search rope matcher size 0 :forward nil :bound size))
                      "last ~s~:[, no final newline~;~] at ~a" pattern final-newline sizes))))))))))

(define-test (search-agreement shortest-match-longer-than-the-reach)
  ;; a pattern whose shortest match is longer than a scan otherwise looks past the stretch it starts in is found
  ;; across the edge of a stretch, forward and backward, whether the search is thorough or not
  (flet ((lines (n &optional (letter #\a))
           ;; N characters, every fortieth a line end
           (let ((text (make-string n :initial-element letter)))
             (loop for i from 39 below n by 40 do (setf (char text i) #\Newline))
             text)))
    (loop for (pattern match)
            in (list (list (cl-ppcre:quote-meta-chars (format nil "b~aZ" (lines 6000)))
                           (format nil "b~aZ" (lines 6000)))
                     (list "[a-z\\n]{5000}Z" (format nil "~aZ" (lines 5000)))
                     (list "b(?:[a\\n]{5000}|[a\\n]{7000}y)Z" (format nil "b~ayZ" (lines 7000)))
                     (list "b(?:.|\\n){6000}Z" (format nil "b~aZ" (lines 6000 #\é)))
                     (list "b(?=[a\\n]{6000}Z)" (format nil "b~aZ" (lines 6000)))
                     (list "(b)[a\\n]{4500}\\1Z" (format nil "b~abZ" (lines 4500))))
          do (let* ((text (format nil "~a~a~a" (make-string 65500 :initial-element #\-) match
                                  (make-string 70000 :initial-element #\-)))
                    (rope (tuatara.text:string->rope text)))
               (dolist (thorough '(nil t))
                 (let* ((scanner (tuatara.syntax:compile-regex pattern :case-fold nil :thorough thorough))
                        (wanted (mapcar (lambda (m) (subseq m 0 2)) (regex-oracle text scanner)))
                        (what (subseq pattern 0 (min 30 (length pattern)))))
                   (is = 1 (length wanted) "~a" what)
                   (is equal wanted
                       (mapcar (lambda (m) (subseq m 0 2)) (tuatara.syntax:regex-search-all rope scanner))
                       "every ~a~:[~;, thorough~]" what thorough)
                   (is equal (first wanted)
                       (multiple-value-call #'found-span (tuatara.syntax:regex-search-forward rope scanner))
                       "first ~a~:[~;, thorough~]" what thorough)
                   (is equal (first wanted)
                       (multiple-value-call #'found-span
                         (tuatara.syntax:regex-search-backward rope scanner))
                       "last ~a~:[~;, thorough~]" what thorough)))))))

(define-test (search-agreement window-ends-answer-as-the-text)
  ;; $, \\b, \\B, a lookahead and a condition's lookahead at the end of a window cut short of the
  ;; text, and \\A reached by a lookbehind at a window's first character, answer as one scan of the
  ;; whole text does: no match is found that the whole text does not have, and one whose lookahead
  ;; runs on over lines is found wherever the window holds what decides it. The longest match is made
  ;; small so that a line of a few hundred kilobytes is cut as one of megabytes is.
  (let* ((tuatara.syntax:*regex-longest-match* (* 64 1024))
         (ones (* 300 1024))
         (far (with-output-to-string (o)
                ;; an a near the end of a stretch, then a line going on far past the window
                (dotimes (i 6540) (write-string "012345678" o) (terpri o))
                (write-string "a" o) (dotimes (i 80000) (write-char #\c o)) (write-string "b9" o) (terpri o)
                (write-string "t..l" o) (terpri o)))
         ;; an a whose lookahead is decided past the window: atomic, it is no match, as in the text
         (beyond (with-output-to-string (o)
                   (dotimes (i 6540) (write-string "012345678" o) (terpri o))
                   (write-string "acd" o) (dotimes (i 80000) (write-char #\c o)) (write-string "z" o) (terpri o)))
         (cases (list (list (format nil "~a2~%tail" (make-string ones :initial-element #\1))
                            '("1$" "(?-m)1$" "1\\b" "1(?=1{0,8}\\b)"))
                      (list (format nil "~a2~c~%tail" (make-string ones :initial-element #\1) #\Return)
                            '("1$" "1(?=1{0,8}\\b)"))
                      (list (format nil "~a9 x~%" (make-string ones :initial-element #\a))
                            '("a(?=[a-z]{0,8}\\b)" "a\\B" "(?(?=a{0,8}9)a|b)" "a(?!a{0,8}9)"))
                      (list far '("a(?=[^b]*$)" "a(?=[^b\\n]*$)" "a(?![^\\n]*b)" "a(?=c*$)" "c(?!c)" "a(?=[a-z\\n]*\\b)"
                                  "(?(?=a[a-z\\n]*b)x|a)"))
                      (list (substitute #\Return #\Newline far) '("a(?=[^b]*$)" "a(?![^\\n]*b)" "a(?![^\\r]*b)"))
                      (list beyond '("(?>a(?=[^z]*z)|ac)d" "(?:a(?=[^z]*z))?+acd"))
                      (list (with-output-to-string (o) (dotimes (i 200000) (write-line "foo bar" o)))
                            '("foo(?!\\s*\\()" "\\w+(?!\\s*=)" "^(?!\\s*#)\\w+" "(?(?=\\w+\\s)foo|bar)"))
                      (list (format nil "0123456789~ax tail" (make-string 16 :initial-element (code-char #x1F600)))
                            '("(?<=\\A.{16})x" "(?<=\\A[^z]{16})x" "(?<=^.{16})x")))))
    (dolist (case cases)
      (destructuring-bind (text patterns) case
        (let ((rope (tuatara.text:string->rope text)))
          (dolist (pattern patterns)
            (dolist (thorough '(nil t))
              (let ((scanner (tuatara.syntax:compile-regex pattern :thorough thorough)))
                (is equal (mapcar (lambda (m) (subseq m 0 2)) (regex-oracle text scanner))
                    (mapcar (lambda (m) (subseq m 0 2)) (tuatara.syntax:regex-search-all rope scanner))
                    "every ~s~:[~;, thorough~]" pattern thorough)))))))
    ;; a match reaching the cut through $ where the line goes on: none, though the window ends in it
    (let ((rope (tuatara.text:string->rope (format nil "~a2~%tail" (make-string ones :initial-element #\1)))))
      (false (tuatara.syntax:regex-search-all rope (tuatara.syntax:compile-regex ".*1$")) ".*1$ in a long line"))
    ;; a lookahead decided a little past a window's first cut: the window grows to find it
    (let* ((tuatara.syntax:*regex-longest-match* (* 1024 1024))
           (text (with-output-to-string (o)
                   (dotimes (i 6540) (write-line "012345678" o))
                   (write-string "acd" o) (dotimes (i 20000) (write-char #\c o)) (write-line "z" o)))
           (rope (tuatara.text:string->rope text)))
      (dolist (pattern '("a(?=[^z]*z)|ac" "(?>a(?=[^z]*z)|ac)d"))
        (dolist (thorough '(nil t))
          (let ((scanner (tuatara.syntax:compile-regex pattern :thorough thorough)))
            (is equal (mapcar (lambda (m) (subseq m 0 2)) (regex-oracle text scanner))
                (mapcar (lambda (m) (subseq m 0 2)) (tuatara.syntax:regex-search-all rope scanner))
                "every ~s~:[~;, thorough~] decided past the first window" pattern thorough)))))
    ;; $ and \\b written for a text whose lines end at newlines alone find what cl-ppcre's own find
    (let* ((text (with-output-to-string (o) (dotimes (i 2000) (format o "word ~d end  ~%" i))))
           (rope (tuatara.text:string->rope text)))
      (dolist (pattern '("\\d+$" "\\s+$" "[a-z]+$" "\\d\\b" "\\w\\B\\w" "d\\b \\d"))
        (is equal (regex-oracle text (cl-ppcre:create-scanner pattern :multi-line-mode t))
            (regex-oracle text (tuatara.syntax::scanner-for-rope (tuatara.syntax:compile-regex pattern) rope))
            "~s as cl-ppcre finds it" pattern)))
    ;; ^ in a text whose lines end in a carriage return and a newline is decided at each window's end
    ;; without the window made again
    (flet ((windows (text)
             (let ((count 0))
               (sb-int:encapsulate 'tuatara.syntax::decode-window 'counted
                                   (lambda (function &rest arguments) (incf count) (apply function arguments)))
               (unwind-protect (tuatara.syntax:regex-search-all (tuatara.text:string->rope text)
                                                                (tuatara.syntax:compile-regex "^\\S+"))
                 (sb-int:unencapsulate 'tuatara.syntax::decode-window 'counted))
               count)))
      (let ((lf (windows (with-output-to-string (o) (dotimes (i 100000) (format o "word ~d~%" i)))))
            (crlf (windows (with-output-to-string (o) (dotimes (i 100000) (format o "word ~d~c~%" i #\Return))))))
        (true (<= crlf (+ 2 (* 3/2 lf))) "~d windows for CRLF lines against ~d for LF lines" crlf lf)))))

(define-test (search-agreement files-search-stops-inside-a-slow-pattern)
  ;; a search of files is stopped in the middle of a pattern that takes for ever on a line, as a key
  ;; typed stops it, and gives such a pattern up by itself after the seconds it is given
  (let* ((line (format nil "~a!~%" (make-string 34 :initial-element #\a)))
         (corpus (tuatara.defaults::make-corpus (list (cons "a.txt" (to-octets line))) (1+ (length line)) "/tmp/")))
    (flet ((search-slowly (&rest keys)
             (apply #'tuatara.defaults::start-gathering "test slow search of files"
                    (lambda (give cancel)
                      (declare (ignore give))
                      (tuatara.defaults::corpus-lines corpus "^(a+)+$" :stop (lambda () (car cancel))))
                    keys)))
      (let ((gathering (search-slowly)))
        (sleep 0.3)
        (tuatara.defaults::stop-gathering gathering)
        (true (tuatara.defaults::wait-for-gathering gathering 5) "stopped inside the pattern")
        (false (tuatara.defaults::gathering-slow-p gathering)))
      (let ((gathering (search-slowly :slow 0.2)))
        (true (tuatara.defaults::wait-for-gathering gathering 5) "given up as slow")
        (true (tuatara.defaults::gathering-slow-p gathering))))
    ;; the question says so, beside what else it notes
    (is string= "slow pattern: search stopped; 2 files not searched whole"
        (tuatara.defaults::found-lines-note 3 2000 2 t))
    (is string= "first 2,000 lines only; 1 file not searched whole" (tuatara.defaults::found-lines-note 2000 2000 1))
    (false (tuatara.defaults::found-lines-note 3 2000 0))))

(define-test (search-agreement files-searched-each-as-its-own-text)
  ;; search-in-files finds in each file what a search of that file alone finds: the newline put after
  ;; a file's text is never matched or looked at, \A, \z and \Z match where the file begins and ends,
  ;; and a lookbehind sees nothing of the file before; held against answers written out, on one thread
  ;; and with the text cut into chunks
  (flet ((octets (control) (to-octets (format nil control))))
    (let* ((texts (list (cons "a.txt" (octets "x~%foo")) (cons "b.txt" (octets "y~%z~%"))
                        (cons "c.txt" (octets "q~%")) (cons "d.txt" (octets "foo~%")) (cons "e.txt" (octets ""))
                        (cons "f.txt" (octets "bar foo"))))
           (corpus (tuatara.defaults::make-corpus texts (loop for (nil . text) in texts sum (1+ (length text)))
                                                  "/tmp/")))
      (dolist (case '(("foo\\n" ((3 1 0 "foo")))
                      ("foo\\n\\n" ())
                      ("z\\n\\n" ())
                      ("y\\nz\\n" ((1 1 0 "y") (1 2 0 "z")))
                      ("x\\nfoo" ((0 1 0 "x") (0 2 0 "foo")))
                      ("foo\\z" ((0 2 0 "foo") (5 1 4 "bar foo")))
                      ("foo\\Z" ((0 2 0 "foo") (3 1 0 "foo") (5 1 4 "bar foo")))
                      ("foo$" ((0 2 0 "foo") (3 1 0 "foo") (5 1 4 "bar foo")))
                      ("^foo" ((0 2 0 "foo") (3 1 0 "foo")))
                      ("o\\b" ((0 2 2 "foo") (3 1 2 "foo") (5 1 6 "bar foo")))
                      ("\\A\\w" ((0 1 0 "x") (1 1 0 "y") (2 1 0 "q") (3 1 0 "foo") (5 1 0 "bar foo")))
                      ("(?<=o\\n)y" ())
                      ("(?<=\\n)z" ((1 2 0 "z")))
                      ("(?<!\\n)bar" ((5 1 0 "bar foo")))
                      ("(?<![\\s\\S])\\w+" ((0 1 0 "x") (1 1 0 "y") (2 1 0 "q") (3 1 0 "foo") (5 1 0 "bar foo")))
                      ("foo(?!\\n)" ((0 2 0 "foo") (5 1 4 "bar foo")))
                      ("foo(?=\\n)" ((3 1 0 "foo")))
                      ("q\\s+foo" ())
                      ("foo\\s+bar" ())
                      ("[^a]+\\z" ((0 1 0 "x") (0 2 0 "foo") (1 1 0 "y") (1 2 0 "z") (2 1 0 "q") (3 1 0 "foo")
                                   (5 1 2 "bar foo")))
                      ;; the other words see their file's text too, each from the line asked of
                      ("(?:foo) o\\z" ((0 2 0 "foo") (5 1 4 "bar foo")))
                      ("(?:foo|y) \\A\\w" ((1 1 0 "y") (3 1 0 "foo") (5 1 4 "bar foo")))))
        (destructuring-bind (input wanted) case
          (dolist (parallel '(nil t))
            (let ((tuatara.defaults::*search-chunk* (if parallel 3 tuatara.defaults::*search-chunk*)))
              (is equal wanted (tuatara.defaults::corpus-lines corpus input :parallel parallel)
                  "~s~:[~;, in chunks~]" input parallel))))))))

(define-modal-test (search-agreement asked-each-replaces-what-at-once-replaces)
  ;; a replacement asking at each match walks the matches of the text as it was: answered y at every
  ;; one, or ! at the first, it leaves what the replacement made at once leaves, also where a
  ;; replacement uncovers or writes text the pattern matches; and n leaves a match as it is
  (dolist (case '(("%\\ba" "" "aab aab~%ab~%" "ab ab~%b~%" 3)
                  ("%\\ba" "" "aaa a~%" "aa ~%" 2)
                  ("%a" "aa" "a ba~%a~%" "aa baa~%aa~%" 3)
                  ("%^" "> " "x~%~%y~%" "> x~%> ~%> y~%" 3)
                  ("%(?<=a)b" "a" "abbb ab~%" "aabb aa~%" 2)
                  ("%o\\n" "X" "o~%ab o~%cd~%" "Xab Xcd~%" 2)
                  ("\\bo" "" "oo oo~%oo~%" "o o~%o~%" 3)))
    (destructuring-bind (typed replacement before after matches) case
      (let* ((text (format nil before))
             (wanted (format nil after))
             ;; % here: the whole buffer selected; else a cursor selecting the whole text
             (scope (if (char= (char typed 0) #\%) "C-x h" "g g s ^ RET V M->"))
             (typed (string-left-trim "%" typed))
             (at-once (format nil "~a r r ~a RET" scope (key-string (format nil "~a/~a" typed replacement))))
             (asked (format nil "~a r q ~a RET ~@[~a ~]RET" scope (key-string typed)
                            (and (plusp (length replacement)) (key-string replacement)))))
        (flet ((typed-on (keys) (session-text (nth-value 1 (run-keys keys :text text :width 120)))))
          (is string= wanted (typed-on at-once) "~a at once" typed)
          (is string= wanted (typed-on (format nil "~a~{ ~a~}" asked (loop repeat matches collect "y")))
              "~a, y at each" typed)
          (is string= wanted (typed-on (format nil "~a !" asked)) "~a, ! at the first" typed)
          (is string= wanted (typed-on (format nil "~a y !" asked)) "~a, y then !" typed)))))
  ;; n at the first, y at the rest: the first match stays, the others go as they stood
  (is string= (format nil "aab ab~%b~%")
      (session-text (nth-value 1 (run-keys (format nil "C-x h r q ~a RET RET n y y" (key-string "\\ba"))
                                           :text (format nil "aab aab~%ab~%") :width 120)))))

(define-modal-test (search-agreement asked-rest-in-background-replaces-what-at-once-replaces)
  ;; y, then ! with more matches left than memory may hold: the rest, replaced in the background (and in
  ;; sight at once, the text taller than the window), are the matches of the text as it was when the
  ;; asking began, though the answer just before changed what the pattern sees at the next one; one u
  ;; takes back all of it
  (let ((tuatara.defaults::*replacement-budget* 1)
        (lines (lambda (first line) (format nil "~a~%~{~a~%~}" first (loop repeat 40 collect line)))))
    (dolist (case (list (list "(?<!x)a" "x" (format nil "aaa~%") (format nil "xxx~%"))
                        (list "^x|\\n" "" (format nil "a~%x~%") "a")
                        (list "(?<!x)a" "x" (funcall lines "aaa" "ab") (funcall lines "xxx" "xb"))))
      (destructuring-bind (typed replacement text after) case
        (let ((keys (format nil "C-x h r q ~a RET ~@[~a ~]RET y !" (key-string typed)
                            (and (plusp (length replacement)) (key-string replacement)))))
          (is string= after (session-text (nth-value 1 (run-keys-in-turns (list keys "") :text text))) "~a" typed)
          (is string= text (session-text (nth-value 1 (run-keys-in-turns (list keys "u" "") :text text)))
              "~a, undone" typed))))))

(defun every-way-found (rope pattern regex)
  "What each way of searching finds of PATTERN in ROPE, a regular expression
with REGEX, as a list of lists of (START END): gathered for a replacement,
stepped through forward and backward, and how many are counted, as one
number last."
  (let ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex regex)))
    (list (matcher-matches rope matcher)
          (stepped-matches rope matcher t)
          (stepped-matches rope matcher nil)
          (tuatara.defaults::count-line-matches rope matcher 0 (tuatara.text:rope-octet-length rope)))))

(define-test (search-agreement case-ignored-as-unicode-folds)
  ;; ignoring case, a letter finds every character Unicode simple case folding makes one with it: the long s
  ;; with s, the Kelvin sign with k, the Angstrom sign with a with ring, the final sigma with sigma; as
  ;; literal text and as a pattern, gathered, stepped both ways and counted, against answers written out
  (flet ((text (control &rest codes) (apply #'format nil control (mapcar #'code-char codes))))
    (dolist (case (list (list (text "~cs S" #x17F) "s" t '((0 2) (2 3) (4 5)))
                        (list (text "~ck K" #x212A) "k" t '((0 3) (3 4) (5 6)))
                        (list (text "~c ~c ~c" #x212B #xE5 #xC5) (text "~c" #xE5) t '((0 3) (4 6) (7 9)))
                        (list "ΟΔΌΣ οδός Οδός ΟΔΟΣ οδος" "οδός" t '((0 8) (9 17) (18 26)))
                        (list "ΟΔΌΣ οδός Οδός ΟΔΟΣ οδος" "οδόσ" t '((0 8) (9 17) (18 26)))
                        (list "ΟΔΌΣ οδός Οδός ΟΔΟΣ οδος" "οδος" t '((27 35) (36 44)))
                        (list (text "~celvin kelvin KELVIN" #x212A) "kelvin" t '((0 8) (9 15) (16 22)))
                        (list (text "u~cer USER user" #x17F) "user" t '((0 5) (6 10) (11 15)))
                        (list (text "~c ~c ~c" #xB5 #x3BC #x39C) (text "~c" #xB5) t '((0 2) (3 5) (6 8)))
                        (list (text "~c ~c ~c" #xB5 #x3BC #x39C) (text "~c" #x3BC) t '((0 2) (3 5) (6 8)))
                        ;; the capital I with dot above and the dotless i fold with nothing
                        (list (text "~c i I ~c" #x130 #x131) "i" t '((3 4) (5 6)))
                        (list (text "~c s S" #x17F) (text "~c" #x17F) t '((0 2) (3 4) (5 6)))
                        (list (text "~c~c" #xDF #x1E9E) (text "~c" #xDF) t '((0 2) (2 5)))
                        (list (text "~c ~c ~c" #x1C5 #x1C6 #x1C4) (text "~c" #x1C6) t '((0 2) (3 5) (6 8)))
                        (list (text "~c ~c" #x2167 #x2177) (text "~c" #x2177) t '((0 3) (4 7)))
                        ;; folded together only by simple folding, or of letters newer than this Lisp knows
                        (list (text "~c ~c" #x1FD3 #x390) (text "~c" #x390) t '((0 3) (4 6)))
                        (list (text "~c ~c" #x3B0 #x1FE3) (text "~c" #x1FE3) t '((0 2) (3 6)))
                        (list (text "~c ~c" #xFB05 #xFB06) (text "~c" #xFB06) t '((0 3) (4 7)))
                        (list (text "~c ~c" #x1F88 #x1F80) (text "~c" #x1F80) t '((0 3) (4 7)))
                        (list (text "~c ~c" #x1FBC #x1FB3) (text "~c" #x1FB3) t '((0 3) (4 7)))
                        (list (text "~c ~c" #x1C89 #x1C8A) (text "~c" #x1C8A) t '((0 3) (4 7)))
                        (list (text "~c ~c" #x10D50 #x10D70) (text "~c" #x10D70) t '((0 4) (5 9)))
                        (list (text "~c ~c ~c" #x1DF95 #xDF #x1E9E) (text "~c" #xDF) t '((0 4) (5 7) (8 11)))
                        ;; a capital in what is searched for keeps case: only that character
                        (list (text "~cs S" #x17F) "S" t '((4 5)))
                        (list (text "~ck K" #x212A) "K" t '((5 6)))
                        ;; as patterns only: a set, a range, a set taken the other way round, flags
                        (list (text "u~cer user" #x17F) "u[a-z]er" nil '((0 5) (6 10)))
                        (list (text "USER=x u~cer=y" #x17F) "user=\\w+" nil '((0 6) (7 14)))
                        (list (text "a~ck ask a-k" #x17F) "a[^s]k" nil '((9 12)))
                        (list (text "~c s" #x17F) "(?i)S" nil '((0 2) (3 4)))
                        (list (text "~c s S" #x17F) "(?-i)s" nil '((3 4)))
                        (list (text "~c1 k1 K1" #x212A) "[jkl]\\d" nil '((0 4) (5 7) (8 10)))))
      (destructuring-bind (text pattern literal-too wanted) case
        (let ((rope (tuatara.text:string->rope text)))
          (dolist (regex (if literal-too '(nil t) '(t)))
            (is equal (list wanted wanted wanted (length wanted)) (every-way-found rope pattern regex)
                "~s in ~s~:[~;, a pattern~]" pattern text regex)))))
    ;; a letter written the other way at each place around a chunk's edge, where the octets are searched
    ;; a chunk at a time: found by the octets' search, by a pattern with its fixed text, and from afar
    (dotimes (back 8)
      (let* ((at (- 65536 back))
             (text (concatenate 'string (make-string at :initial-element #\a) (text "u~cer tail user~%" #x17F)))
             (rope (tuatara.text:string->rope text))
             (both (list (list at (+ at 5)) (list (+ at 11) (+ at 15)))))
        (dolist (sizes (agreement-sizes))
          (let ((tuatara.syntax:*serial-window* (first sizes)) (tuatara.syntax:*parallel-piece* (second sizes)))
            (is equal (list both both both 2) (every-way-found rope "user" nil) "user, ~d before the edge" back)
            (is equal (list both both both 2) (every-way-found rope "user\\b" t) "user\\b, ~d before the edge" back)
            (is equal (list (list (list 0 (+ at 5))) (list (list 0 (+ at 5))) (list (list 0 (+ at 5))) 1)
                (every-way-found rope "^a+user" t)
                "^a+user, ~d before the edge" back)
            (is equal (list at (+ at 5)) (multiple-value-list (tuatara.syntax:search-forward rope "user"))
                "first user, ~d before the edge" back)
            (is equal (list at (+ at 5))
                (multiple-value-list (tuatara.syntax:search-backward rope "user" :start (+ at 8)))
                "user before, ~d before the edge" back)))))))

(define-test (search-agreement folded-run-past-the-window-not-ended-at-its-cut)
  ;; a character past ASCII that folds with an ASCII letter, in a pattern ending at the line's end: a run of
  ;; that letter longer than a match may grow is no match where a window over it is cut, only at the line's end
  (let* ((tuatara.syntax:*regex-longest-match* 4096)
         (rope (tuatara.text:string->rope (format nil "a~ax~%" (make-string 80000 :initial-element #\s))))
         (pattern (format nil "a~c+$" (code-char #x17F))))
    (is equal (list '() '() '() 0) (every-way-found rope pattern t))))

(define-test (search-agreement fold-classes-are-unicode-simple-folding)
  ;; the characters written out as folding together are those the Unicode data folds together where
  ;; comparing a letter's two cases does not: every class this Lisp's own data gives, and the classes of
  ;; Unicode 16 to 18 it does not know, and no other. Two characters fold together when their full foldings
  ;; are one string: the simple folding of a character with a longer full one (the Greek capitals with
  ;; prosgegrammeni, the long s t ligature) is the character of the same full folding.
  (let ((classes (make-hash-table :test #'equal)) (apart 0)
        (newer (append '((#x1DF95 #xDF) (#x1C89 #x1C8A) (#x264 #xA7CB) (#xA7CC #xA7CD) (#xA7CE #xA7CF)
                         (#xA7D2 #xA7D3) (#xA7D4 #xA7D5) (#xA7DA #xA7DB) (#x19B #xA7DC) (#x277 #xA7DD)
                         (#x27C #xA7E2) (#xAB4B #xAB6C) (#xAB4C #xAB6D) (#x1DF40 #x1DF41) (#x1DF48 #x1DF49)
                         (#x1DF4A #x1DF4B) (#x1DF4D #x1DF4E) (#x1DF51 #x1DF52) (#x1DF68 #x1DF69)
                         (#x1DF6A #x1DF6B) (#x1DF6C #x1DF6D) (#x1DF6E #x1DF6F) (#x1DF72 #x1DF73)
                         (#x1DF74 #x1DF75) (#x1DF76 #x1DF77) (#x1DF78 #x1DF79) (#x1DF7A #x1DF7B)
                         (#x1DF7C #x1DF7D) (#x1DF7E #x1DF7F))
                       (loop for k below 22 collect (list (+ #x10D50 k) (+ #x10D70 k)))
                       (loop for k below 25 collect (list (+ #x16EA0 k) (+ #x16EBB k))))))
    (loop for code from 0 below char-code-limit
          for char = (code-char code)
          ;; the capital I with dot above has only a full folding and the one for Turkic
          unless (or (<= #xD800 code #xDFFF) (= code #x130))
            do (let ((full (sb-unicode:casefold (string char))))
                 (unless (and (string= full (string char)) (not (both-case-p char)))
                   (pushnew char (gethash full classes))
                   (when (= (length full) 1) (pushnew (char full 0) (gethash full classes))))))
    (loop for (a b) in newer
          for key = (sb-unicode:casefold (string (code-char b)))
          do (pushnew (code-char a) (gethash key classes))
             (pushnew (code-char b) (gethash key classes)))
    (maphash (lambda (folded members)
               (declare (ignore folded))
               (unless (loop for a in members always (loop for b in members always (char-equal a b)))
                 (incf apart)
                 (dolist (member members)
                   (is equal (sort (copy-list members) #'char<)
                       (sort (coerce (tuatara.syntax:fold-class member) 'list) #'char<)
                       "what U+~4,'0x folds with" (char-code member)))))
             classes)
    ;; however much of it this Lisp's CHAR-EQUAL knows already (more, from SBCL 2.6.11)
    (true (<= 96 apart 175))
    (let ((unicode (loop for members being the hash-values of classes collect (sort (copy-list members) #'char<))))
      (is equal ()
          (loop for char being the hash-keys of tuatara.syntax::**fold-classes** using (hash-value class)
                unless (member (sort (coerce class 'list) #'char<) unicode :test #'equal)
                  collect (char-code char))
          "characters written out as folding with others Unicode does not fold them with"))))

(define-test (search-agreement case-ignored-where-the-text-is-all-ascii)
  ;; a character past ASCII in what is searched for that folds with an ASCII letter, the long s with s and the
  ;; Kelvin sign with k, finds that letter in text holding nothing past ASCII, and beside text that does: as
  ;; literal text and as a pattern, gathered, stepped both ways and counted, against answers written out
  (flet ((text (control &rest codes) (apply #'format nil control (mapcar #'code-char codes))))
    (dolist (case (list (list "s S x" (text "~c" #x17F) t '((0 1) (2 3)))
                        (list "mass MASS mast" (text "ma~c~c" #x17F #x17F) t '((0 4) (5 9)))
                        (list "user USER usher" (text "u~cer" #x17F) t '((0 4) (5 9)))
                        (list "xs5 xS5 x55" (text "x~c\\d" #x17F) nil '((0 3) (4 7)))
                        (list (text "x~c5 xs5 xS5" #x17F) (text "x~c\\d" #x17F) nil '((0 4) (5 8) (9 12)))
                        (list "ask a-k" (text "a[^~c]k" #x17F) nil '((4 7)))
                        (list "as ax" (text "a[~cx]" #x17F) nil '((0 2) (3 5)))
                        (list "s S x" (text "(?i)~c" #x17F) nil '((0 1) (2 3)))
                        (list "k K x" (text "(?i)~c" #x212A) nil '((0 1) (2 3)))
                        (list "k1 K1 x1" (text "(?i)~c\\d" #x212A) nil '((0 2) (3 5)))
                        (list "kelvin KELVIN" (text "(?i)~celvin" #x212A) nil '((0 6) (7 13)))
                        ;; case kept: only the character itself, which text that is all ASCII has none of
                        (list "s S x" (text "(?-i)~c" #x17F) nil '())))
      (destructuring-bind (text pattern literal-too wanted) case
        (let ((rope (tuatara.text:string->rope text)))
          (dolist (regex (if literal-too '(nil t) '(t)))
            (is equal (list wanted wanted wanted (length wanted)) (every-way-found rope pattern regex)
                "~s in ~s~:[~;, a pattern~]" pattern text regex)))))
    ;; far into text read a chunk at a time, where the octets every match holds are looked for first
    (let* ((at 70000)
           (rope (tuatara.text:string->rope (concatenate 'string (make-string at :initial-element #\a) " xs5 mass")))
           (digit (list (list (1+ at) (+ at 4))))
           (mass (list (list (+ at 5) (+ at 9)))))
      (is equal (list digit digit digit 1) (every-way-found rope (text "x~c\\d" #x17F) t))
      (is equal (list mass mass mass 1) (every-way-found rope (text "ma~c~c" #x17F #x17F) nil))
      (is equal (list mass mass mass 1) (every-way-found rope (text "ma~c~c\\b" #x17F #x17F) t)))))

(define-test (search-agreement counted-as-thoroughly-as-replaced)
  ;; once a replacement is typed after the pattern, the matches counted while it is typed are found by a
  ;; matcher of the reach the replacement has, not by the one kept from before the slash; those lit in a
  ;; frame by the same where it reads little past the rows, else by the quicker one
  (flet ((reach (matcher)
           (tuatara.syntax:regex-reach (tuatara.defaults::matcher-scanner matcher))))
    (let ((state (tuatara.defaults::make-search-state 0 t t nil (list :flags ""))))
      (setf (tuatara.defaults::search-state-string state) "a[\\s\\S]*?b")
      (let ((searched (tuatara.defaults::search-matcher state)))
        (setf (tuatara.defaults::search-state-string state) "a[\\s\\S]*?b/x")
        (let ((counted (tuatara.defaults::search-matcher state))
              (lit (tuatara.defaults::search-matcher state :light t))
              (replaced (tuatara.defaults::search-line-matcher (tuatara.defaults::search-line-of state) t)))
          (is = (reach replaced) (reach counted))
          (true (< (reach searched) (reach counted)) "a search keeps the shorter reach")
          (is = (reach searched) (reach lit) "lit by the quicker matcher, the thorough one reading too far")))
      (setf (tuatara.defaults::search-state-string state) "a[\\s\\S]{0,9000}b/x")
      (let ((counted (tuatara.defaults::search-matcher state))
            (lit (tuatara.defaults::search-matcher state :light t)))
        (true (< tuatara.syntax::+regex-overlap+ (reach counted)))
        (is = (reach counted) (reach lit) "lit thoroughly when that reads little past the rows")))))

(define-test (search-agreement lit-from-near-the-rows)
  ;; a look for the matches lit in a frame reads no more than some 64 KB past the rows, whatever the pattern, and
  ;; still lights a match that ends within that; one longer is found by the search itself
  (flet ((lines (n)
           (let ((text (make-string n :initial-element #\a)))
             (loop for i from 39 below n by 40 do (setf (char text i) #\Newline))
             text)))
    (loop for (length lit) in '((20000 t) (100000 nil))
          do (let* ((text (format nil "b~aZ" (lines length)))
                    (rope (tuatara.text:string->rope (format nil "~%~a~a" text (lines 300000))))
                    (state (tuatara.defaults::make-search-state 0 t t))
                    (decoded 0))
               (setf (tuatara.defaults::search-state-string state) (cl-ppcre:quote-meta-chars text))
               (let ((matcher (tuatara.defaults::search-matcher state :light t)))
                 (sb-int:encapsulate 'tuatara.syntax::decode-window 'counted
                                     (lambda (function decoder rope from to)
                                       (incf decoded (- to from))
                                       (funcall function decoder rope from to)))
                 (unwind-protect
                      (is equal (and lit (list (list 1 (+ length 3))))
                          (mapcar (lambda (match) (subseq match 0 2))
                                  (tuatara.defaults::matches-in-view state rope matcher '((0 . 2000))
                                                                     (tuatara.text:rope-octet-length rope))))
                   (sb-int:unencapsulate 'tuatara.syntax::decode-window 'counted))
                 (true (< 0 decoded (* 150 1024)) "~:d octets read for a match of ~:d" decoded length)
                 (is equal (list 1 (+ length 3))
                     (multiple-value-call #'found-span
                       (tuatara.syntax:regex-search-forward rope (tuatara.defaults::matcher-scanner matcher)))))))))

;; In a run a pattern matches a part at a time, which matches there are is told by where the run starts, however far
;; back. C-r goes to those, and those are lit in the rows in sight: just those one scan of the whole text finds.
(define-test (search-agreement matches-within-a-long-run)
  (let ((state 7))
    (flet ((pick (n) (setf state (mod (+ (* state 1103515245) 12345) 2147483648)) (mod (ash state -8) n)))
      (loop with run = (make-string 30000 :initial-element #\a)
            with lines = (with-output-to-string (o)
                           (dotimes (i 3000) (format o "~a~%" (subseq "abcdefghij" 0 (1+ (pick 10))))))
            for (pattern text regex) in `(("[^\\n]{61}(?!Q)" ,(concatenate 'string "bQ" run "Q" run) t)
                                          ("a{61}" ,(concatenate 'string "ab" run) t)
                                          ("(?:\\w+\\n){35}" ,(concatenate 'string ";" lines) t)
                                          ("(?:\\w+\\n){2}" ,(concatenate 'string ";" lines) t)
                                          ("START[^;]*?END" ,(format nil "~{START ~a~%~}END ~:*~{START END ~a~%~}"
                                                                     (loop for i below 300 collect i)) t)
                                          ("aa" ,(concatenate 'string "b" run) nil))
            do (let* ((rope (tuatara.text:string->rope text)) (size (tuatara.text:rope-octet-length rope))
                      (search (tuatara.defaults::make-search-state 0 t regex)) (all '())
                      (tuatara.syntax:*serial-window* 1000) (tuatara.syntax:*parallel-piece* 1500))
                 (setf (tuatara.defaults::search-state-string search) pattern)
                 (let ((matcher (tuatara.defaults::search-matcher search)))
                   (tuatara.defaults::stretch-matches (lambda (s e m g) (declare (ignore m g)) (push (list s e) all)
                                                        nil)
                                                      rope matcher 0 size t nil nil)
                   (dotimes (i 25)
                     (let* ((from (if (zerop i) size (pick size))) (to (min size (+ from 2000))))
                       (when regex
                         (is equal (find from all :key #'first :test #'>)
                             (multiple-value-bind (s e) (tuatara.defaults::matcher-search rope matcher from 0
                                                                                          :forward nil :bound size)
                               (and s (list s e)))
                             "~a back from ~d" pattern from))
                       (is equal (reverse (remove-if-not (lambda (m) (<= from (first m) (1- to))) all))
                           (mapcar (lambda (m) (subseq m 0 2))
                                   (tuatara.defaults::matches-in-view search rope matcher (list (cons from to)) size))
                           "~a lit from ~d" pattern from)))))))))

;; What a search of files finds is told by the text alone, not by how many cores the machine has.
(define-test (search-agreement files-searched-alike-on-any-machine)
  (let ((cores 1) (tuatara.defaults::*search-chunk* 3000)
        (rope (tuatara.text:string->rope
               (format nil "head~%~{some words here, more ~d~%~}line 77 END~%tail~%"
                       (loop for i below 700 collect i)))))
    (looking-less-far (9000)
      (unwind-protect
           (progn
             (sb-int:encapsulate 'tuatara.runtime:cpu-count 'said (lambda (f) (declare (ignore f)) cores))
             (dolist (pattern '("some(?=[\\s\\S]*\\d+\\sEND)" "some(?![\\s\\S]*START)" "\\d+$"))
               (flet ((found (machine parallel)
                        (setf cores machine)
                        (mapcar #'second (tuatara.defaults::corpus-lines
                                          (tuatara.defaults::make-file-corpus rope (vector "x.txt") (vector 0) "/")
                                          pattern :most 10000 :parallel parallel))))
                 (let ((first (found 1 t)))
                   (true first)
                   (dolist (machine '(2 8 64)) (is equal first (found machine t) "~a, ~d cores" pattern machine))
                   (is equal first (found 8 nil) "~a, on one thread" pattern)))))
        (sb-int:unencapsulate 'tuatara.runtime:cpu-count 'said)))))

(define-test (search-agreement long-pasted-pattern-compiled-at-once)
  ;; 100,000 characters pasted as a pattern, a line end at every fortieth: compiled within a moment, though every
  ;; line of it is weighed as the text to look for first
  (let ((text (make-string 100000 :initial-element #\a)) (began 0))
    (loop for i from 39 below (length text) by 40 do (setf (char text i) #\Newline))
    (setf began (monotonic-seconds))
    (true (tuatara.syntax:compile-regex (concatenate 'string "q" text)))
    (true (< (- (monotonic-seconds) began) 1) "~,2f s" (- (monotonic-seconds) began))))

(define-test (search-agreement lit-within-a-frame)
  ;; spaces at line ends replaced over the whole of a large buffer: what is lit, and what takes its place
  ;; shown beside it, are found in a small part of a frame, never read a megabyte past the rows each time
  (let ((text (with-output-to-string (s)
                (dotimes (i 100000) (format s "the quick brown fox jumps over the lazy dog ~d  ~%" i))))
        (decoded 0))
    (with-test-buffer (b "*lit within a frame*" :text text)
      (let* ((tuatara.command::*current-buffer* b)
             (state (tuatara.defaults::make-search-state 0 t t nil (list :flags "")))
             (start (floor (length text) 2))
             (end (+ start 8192))
             (shown nil)
             (began (monotonic-seconds)))
        (setf (tuatara.defaults::search-state-string state) "\\s+$/x")
        (sb-int:encapsulate 'tuatara.syntax::decode-window 'counted (lambda (function decoder rope from to)
                                                                      (incf decoded (- to from))
                                                                      (funcall function decoder rope from to)))
        (unwind-protect
             (dotimes (i 10)
               (setf shown (tuatara.defaults::replace-preview-texts state b start end)))
          (sb-int:unencapsulate 'tuatara.syntax::decode-window 'counted))
        (let ((seconds (/ (- (monotonic-seconds) began) 10.0)))
          (false (tuatara.defaults::search-state-slow state))
          (true (< 100 (length shown)) "~d shown" (length shown))
          (true (< (/ decoded 10) (* 2 tuatara.defaults::+search-light-reach+)) "~:d octets read a look"
                (floor decoded 10))
          (true (< seconds tuatara.runtime:*slow-call-seconds*) "~,2f ms a look" (* 1000 seconds)))))))

(define-modal-test (search-agreement replacements-and-counts-reach-long-matches)
  ;; a match that runs over more lines than a search reaches (some 100 KB here, 4 KB past the stretch it
  ;; starts in) is replaced and counted all the same: a line with a replacement is read thoroughly
  (let* ((filler (with-output-to-string (o) (loop repeat 4000 do (format o "filler line of text here~%"))))
         (text (format nil "~{~a~}" (loop for i below 10 collect (format nil "BEGIN ~d~%~aEND~%" i filler))))
         (rope (tuatara.text:string->rope text))
         (size (tuatara.text:rope-octet-length rope)))
    (flet ((counted (typed)
             (tuatara.defaults::count-line-matches
              rope (tuatara.defaults::search-line-matcher (tuatara.defaults::parse-search-line typed t) t) 0 size)))
      (is = 10 (counted "BEGIN[\\s\\S]*?END/X"))
      (is = 10 (counted "BEGIN[\\s\\S]*?END/X/n")))
    (is string= (format nil "~{~a~}" (loop repeat 10 collect (format nil "X~%")))
        (session-text (nth-value 1 (run-keys (format nil "C-x h r r ~a RET" (key-string "BEGIN[\\s\\S]*?END/X"))
                                             :text text :width 120))))))

(define-test (search-agreement texts-of-many-windows-agree)
  :time-limit 900
  ;; texts several times the octets a scan reads at once (TUATARA.SYNTAX::+SEARCH-CHUNK+), so that
  ;; matches, their fixed text and the lines around them fall across those edges as they stand, not
  ;; only across windows made small: every match, how many, the next and the one before
  (with-evidence-seed
    (dolist (crlf '(nil t :mixed))
      (let* ((text (evidence-text 3000 :crlf (eq crlf t) :mixed (eq crlf :mixed)))
             (scanned (make-scanned text))
             (rope (tuatara.text:string->rope text))
             (size (tuatara.text:rope-octet-length rope)))
        (true (> size (* 4 tuatara.syntax::+search-chunk+)))
        (dolist (pattern '("login" "kōrero" "user=Hemi" "\\w+@\\w+\\.(?:org|nz|com)" "\\bfailed\\b" "^2026-0[1-6]"
                           "\\d$" "a{100,}" "(error|warn)" "(?<=user=)\\w+" "^(?!.*ERROR).*kia" "[[:ipv4:]]"
                           "[[:base64:]]" "sum [0-9a-f]{32}" "ora\\nfailed" "\\d\\n2026" "\\A\\S+" "\\S+\\s*\\z"
                           "(?<=\\d\\n)\\S+" "\\d(?=\\n2026)" "$\\n^\\d" "[\\r\\n]+" "(?<=a{80})a" "(\\w+) \\1"
                           "x\\Z|ERROR \\w+"))
          (let* ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex t))
                 (scanner (tuatara.syntax:compile-regex pattern))
                 (oracle (mapcar (lambda (m) (subseq m 0 2)) (regex-oracle text scanner))))
            (false (mismatch oracle (matcher-matches rope matcher) :test #'equal) "every ~s, ~a" pattern crlf)
            (is = (length oracle) (tuatara.defaults::count-line-matches rope matcher 0 size)
                "how many ~s, ~a" pattern crlf)
            (loop repeat 3
                  for start = (tuatara.text:rope-char-start rope (random size))
                  do (is eql (next-match-at scanner scanned start)
                         (tuatara.syntax:regex-search-forward rope pattern :start start :threads 3)
                         "next ~s from ~a, ~a" pattern start crlf)
                     (is eql (first (car (last (remove-if-not (lambda (m) (< (first m) start)) oracle))))
                         (tuatara.syntax:regex-search-backward rope pattern :start start :threads 3)
                         "before ~s from ~a, ~a" pattern start crlf))))))))

(defun plain-engine-matches (text pattern fold)
  "Every match of PATTERN in TEXT, non-empty ones only, as (START END) octet
offsets, by the regular-expression library as it comes: the pattern given to
it as written, none of the editor's reading of patterns, lines or case in
between. A reference for texts whose lines end with a newline alone."
  (let ((scanned (make-scanned text)) (out '()))
    (cl-ppcre:do-matches (s e (cl-ppcre:create-scanner pattern :multi-line-mode t :case-insensitive-mode fold) text)
      (when (< s e)
        (push (list (aref (scanned-offsets scanned) s) (aref (scanned-offsets scanned) e)) out)))
    (nreverse out)))

(define-test (search-agreement second-references-agree)
  ;; references that share nothing with how the editor compiles a pattern: the library given the
  ;; pattern as written, and for a few patterns what plain loops over the text find
  (with-evidence-seed
    (let* ((text (evidence-text 3000))
           (rope (tuatara.text:string->rope text))
           (size (tuatara.text:rope-octet-length rope)))
      (dolist (case '(("login" t) ("LOGIN" nil) ("user=Hemi" nil) ("[0-9]+" t) ("\\d+\\.\\d+" t) ("\\bfailed\\b" t)
                      ("^2026-0[1-6]" t) ("\\d$" t) ("a{100,}" t) ("(error|warn)" t) ("(\\w)\\1" t) ("(?<=user=)\\w+" t)
                      ("\\w+(?=@)" t) ("(?<!\\d)\\d{2}(?!\\d)" t) ("\\d\\n2026" t) ("(\\w+) \\1" t)
                      ("$\\n^\\d" t) ("\\S+\\s*\\z" t) ("\\A\\S+" t) ("x\\Z|ERROR \\w+" nil)))
        (destructuring-bind (pattern fold) case
          (let ((wanted (plain-engine-matches text pattern fold))
                (matcher (tuatara.defaults::make-pattern-matcher pattern :regex t)))
            (true wanted "~s matches" pattern)
            (false (mismatch wanted (matcher-matches rope matcher) :test #'equal) "every ~s" pattern)
            (is = (length wanted) (tuatara.defaults::count-line-matches rope matcher 0 size) "how many ~s" pattern))))
      ;; by plain loops: the runs of digits, the lines beginning 2026-0, the places login stands in any case
      (let ((octets (to-octets text)) (digits '()) (lines '()) (logins '()))
        (loop with i = 0
              while (< i (length octets))
              do (if (<= 48 (aref octets i) 57)
                     (let ((end (or (position-if-not (lambda (o) (<= 48 o 57)) octets :start i) (length octets))))
                       (push (list i end) digits)
                       (setf i end))
                     (incf i)))
        (loop for start = 0 then (1+ newline)
              for newline = (position 10 octets :start start)
              do (when (and (<= (+ start 6) (length octets))
                            (equalp (subseq octets start (+ start 6)) (to-octets "2026-0")))
                   (push (list start (+ start 6)) lines))
              while newline)
        (let ((lower (to-octets (string-downcase text))))
          (loop for at = (search (to-octets "login") lower) then (search (to-octets "login") lower :start2 (+ at 5))
                while at do (push (list at (+ at 5)) logins)))
        (loop for (pattern found regex) in (list (list "[0-9]+" digits t) (list "^2026-0" lines t)
                                                 (list "login" logins t) (list "login" logins nil))
              do (is equal (reverse found)
                     (matcher-matches rope (tuatara.defaults::make-pattern-matcher pattern :regex regex))
                     "~s~:[, as text~;~]" pattern regex))))))

(defun urls-as-written (text)
  "Where the addresses [[:url:]] finds in TEXT lie, each (START END), worked
out plainly: after each scheme's ://, the longest stretch of RFC 3986's
characters and of round brackets held whole that ends with a character an
address may end with, a closing round bracket, or a square one opened in it.
The reference for the code that reads an address however long."
  (let* ((inside "[A-Za-z0-9._~:/?#\\[\\]@!$&'*+,;=%-]")
         (group (format nil "\\(~a*\\)" inside))
         (scheme (cl-ppcre:create-scanner
                  "(?<![A-Za-z0-9+.-])(?:[Hh][Tt][Tt][Pp][Ss]?|[Ff][Tt][Pp][Ss]?)://"))
         (whole (cl-ppcre:create-scanner (format nil "^(?:~a|~a)+$" inside group)))
         (reach (cl-ppcre:create-scanner (format nil "(?:~a|[()])*" inside))))
    (flet ((address-p (string)
             (and (cl-ppcre:scan whole string)
                  (let ((last (char string (1- (length string))))
                        (outside (cl-ppcre:regex-replace-all group string "")))
                    (case last
                      (#\) t)
                      (#\] (>= (count #\[ outside) (count #\] outside)))
                      (t (or (alphanumericp last) (find last "_~/#@$&*+=%-"))))))))
      (loop with at = 0
            for (start from) = (multiple-value-list (cl-ppcre:scan scheme text :start at))
            while start
            for end = (loop for e from (nth-value 1 (cl-ppcre:scan reach text :start from)) above from
                            when (address-p (subseq text from e)) return e)
            when end collect (list start end)
            do (setf at (or end (1+ start)))))))

(define-test (search-agreement url-read-whole-at-any-length)
  ;; addresses ending in marks, brackets held or not, cases of the scheme and words
  ;; around, against a plain reading of each; then one of two million characters
  (let* ((*random-state* (sb-ext:seed-random-state 2026))
         (marks "a.,;:()/!?'[]x#=")
         (text (with-output-to-string (o)
                 (write-line "see http://example.org/a, and (https://x.nz/a) and https://nz.org/wiki/Kea_(bird)." o)
                 (write-line "FTP://H.nz/x.y; ftps://a/(b(c)d) http://a/(b http:// x https://a.b/c?d=e#h! end" o)
                 (write-line "xhttp://no.nz/ (http://p/q) file://x/y 'http://q.nz/r' http://a/((b)) http://a.b/c.." o)
                 (write-line "http://[2001:db8::1] (http://[::1]) [http://[::1]] http://[::1]:80/x" o)
                 (write-line "[http://a.nz/b] http://a/x[1]." o)
                 (write-line "[[https://a.nz/b][text]] http://[fe80::1]] http://a/(x[1) http://a/[b(c]d)e]" o)
                 (write-line "http://a/[b http://a/]b[c] http://a/b]" o)
                 (dotimes (i 400)
                   (format o "~a~a://~a~%" (char "x (" (random 3)) (nth (random 3) '("http" "HTTPS" "ftp"))
                           (coerce (loop repeat (random 30) collect (char marks (random (length marks)))) 'string)))))
         (rope (tuatara.text:string->rope text))
         (wanted (urls-as-written text)))
    (true (> (length wanted) 150))
    (dolist (sizes (agreement-sizes))
      (let ((tuatara.syntax:*serial-window* (first sizes)) (tuatara.syntax:*parallel-piece* (second sizes)))
        (false (mismatch wanted (matcher-matches rope (tuatara.defaults::make-pattern-matcher "[[:url:]]" :regex t))
                         :test #'equal)
               "every address at ~a" sizes))))
  ;; an address given as numbers (IPv6) keeps its bracket, and one a bracket was put around loses it
  (dolist (case '(("see http://[2001:db8::1] and" (4 24)) ("http://[::1]" (0 12)) ("ftp://[::1]." (0 11))
                  ("[http://[::1]]" (1 13)) ("[http://a.nz/b]" (1 14)) ("http://[::1]:80/x" (0 17))))
    (destructuring-bind (text wanted) case
      (is equal (list wanted)
          (matcher-matches (tuatara.text:string->rope text)
                           (tuatara.defaults::make-pattern-matcher "[[:url:]]" :regex t))
          "~a" text)))
  (let* ((long (+ (length "http://example.org/") 2000000))
         (text (concatenate 'string "see http://example.org/" (make-string 2000000 :initial-element #\a)
                            ". end" (string #\Newline) "and http://b.example/x here" (string #\Newline)))
         (rope (tuatara.text:string->rope text))
         (second (+ 4 long 6 4)))
    (is equal (list (list 4 (+ 4 long)) (list second (+ second 18)))
        (matcher-matches rope (tuatara.defaults::make-pattern-matcher "[[:url:]]" :regex t)))
    (is eql second (tuatara.syntax:regex-search-forward rope "[[:url:]]" :start 5))))

(define-test (search-agreement invalid-utf-8-searched-as-it-stands)
  :time-limit 600
  ;; octets that are no UTF-8, drawn at random among letters, digits and line ends: plain text and
  ;; patterns of ASCII are found where plain loops over the octets find them, at every window size
  (let* ((*random-state* (sb-ext:seed-random-state 2027))
         (octets (let ((all (make-array 20000 :element-type '(unsigned-byte 8))))
                   (dotimes (i (length all) all)
                     (setf (aref all i)
                           (let ((r (random 12)))
                             (cond ((< r 3) (+ 97 (random 2)))       ; a or b
                                   ((< r 5) (+ 48 (random 10)))      ; a digit
                                   ((= r 5) 32)
                                   ((= r 6) 10)
                                   ((= r 7) (+ #xC2 (random 3)))     ; a lead octet, of a character or of none
                                   (t (+ #x80 (random 128)))))))))   ; an octet past ASCII, alone or going on
         (rope (tuatara.text:octets->rope octets))
         (ab '()) (digits '()) (runs '()))
    (loop for at = (search #(97 98) octets) then (search #(97 98) octets :start2 (+ at 2))
          while at do (push (list at (+ at 2)) ab))
    (loop with i = 0
          while (< i (length octets))
          do (cond ((<= 48 (aref octets i) 57)
                    (let ((end (or (position-if-not (lambda (o) (<= 48 o 57)) octets :start i) (length octets))))
                      (push (list i end) digits)
                      (setf i end)))
                   ((= (aref octets i) 97)
                    ;; a run of a and the b after it
                    (let ((end (or (position 97 octets :start i :test #'/=) (length octets))))
                      (when (and (< end (length octets)) (= (aref octets end) 98))
                        (push (list i (1+ end)) runs))
                      (setf i (if (and (< end (length octets)) (= (aref octets end) 98)) (1+ end) end))))
                   (t (incf i))))
    (dolist (sizes (agreement-sizes))
      (let ((tuatara.syntax:*serial-window* (first sizes)) (tuatara.syntax:*parallel-piece* (second sizes)))
        (loop for (pattern found regex) in (list (list "ab" ab nil) (list "ab" ab t) (list "[0-9]+" digits t)
                                                 (list "\\d+" digits t) (list "a+b" runs t))
              do (true found "~s matches" pattern)
                 (is equal (list (reverse found) (reverse found) (reverse found) (length found))
                     (every-way-found rope pattern regex)
                     "~s~:[, as text~;~] at ~a" pattern regex sizes))))))

(define-test (search-agreement literal-newlines-on-crlf-agree)
  ;; plain text holding a line break finds it where the lines end with a carriage return and a
  ;; newline, the two taken together: where the text with both written out stands in the octets
  (with-evidence-seed
    (let* ((text (evidence-text 1500 :crlf t))
           (rope (tuatara.text:string->rope text))
           (size (tuatara.text:rope-octet-length rope)))
      (dolist (needle (list (format nil "~%2026-0") (format nil "x~%2026") (format nil "login~%") (format nil "~%~%")))
        ;; none of them has a capital: case is ignored
        (let ((wanted (oracle-positions
                       text (cl-ppcre:regex-replace-all "\\n" needle (format nil "~c~c" #\Return #\Newline))
                       :case-fold t)))
          (true wanted "~s stands there" needle)
          (dolist (sizes (agreement-sizes))
            (let ((tuatara.syntax:*serial-window* (first sizes)) (tuatara.syntax:*parallel-piece* (second sizes)))
              (is equal wanted
                  (mapcar #'first (matcher-matches rope (tuatara.defaults::make-pattern-matcher needle :regex nil)))
                  "every ~s at ~a" needle sizes)
              (is = (length wanted)
                  (tuatara.defaults::count-line-matches rope (tuatara.defaults::make-pattern-matcher needle :regex nil)
                                                        0 size)
                  "how many ~s at ~a" needle sizes)
              (is eql (first wanted) (tuatara.syntax:search-forward rope needle) "first ~s" needle)
              (is eql (car (last wanted)) (tuatara.syntax:search-backward rope needle) "last ~s" needle))))))))

(define-modal-test (search-agreement split-cursors-are-what-is-replaced)
  ;; the cursors s makes are the matches r r replaces: changing them to a text gives what replacing with it
  ;; gives, with nothing selected, a selection, the whole buffer, cursors that select and cursors on their
  ;; lines, where lines end with a newline or a carriage return and a newline, and when the search is done in
  ;; the background in pieces of a line each; the line at point and each cursor's line have their newline for
  ;; both
  (dolist (crlf '(nil t))
    (let ((text (cl-ppcre:regex-replace-all "\\n" (format nil "a za~%fa a~%~%az~%f a a")
                                            (if crlf (format nil "~c~%" #\Return) (string #\Newline)))))
      (flet ((session (turns)
               (run-keys-in-turns (append turns '("")) :text text :crlf crlf :width 120 :height 12)))
        (dolist (pattern '("a" "^a" "a$" "z\\nf" "^" "a\\r?\\n"))
          (dolist (before '("" "v j j j l " "% " "t t t t v g l " "t t t t "))
            (let ((replaced (session-text
                             (nth-value 1 (session (list (format nil "~ar r ~a RET" before
                                                                 (key-string (format nil "~a/XY" pattern))))))))
                  (split (format nil "~as ~a RET" before (key-string pattern))))
              (dolist (background '(nil t))
                (let ((tuatara.defaults::*rewrite-threshold*
                        (if background 0 tuatara.defaults::*rewrite-threshold*))
                      (tuatara.defaults::*rewrite-piece* (if background 1 tuatara.defaults::*rewrite-piece*)))
                  (if (tuatara.frontend.fake:fake-frame-showing (session (list split)) "Nothing matched")
                      (is string= text replaced "~s ~s: nothing held, something replaced" before pattern)
                      (is string= replaced (session-text (nth-value 1 (session (list split "c X Y C-g"))))
                          "~s ~s~:[~; in the background~]~:[~; with CR LF~]" before pattern background crlf)))))))))))

(define-modal-test (search-agreement jumps-are-what-is-split)
  ;; f goes to the start of each match s holds, in their order after point, round to the first and on: on the
  ;; line at point, in a selection and in the whole buffer, where lines end with a newline or a carriage return
  ;; and a newline, and where a match runs across a line end into the line of a later match
  (dolist (crlf '(nil t))
    (dolist (case '(("a za~%fa a~%~%az~%f a a" "a" "^a" "a$" "z\\nf" "^" "a\\r?\\n" "\\b")
                    ("ay~%yzyQyzy~%" "y\\r?\\n.|y.y")
                    ("b~%c a a a ~%" "b\\r?\\n\\w|\\w a")))
      (let ((text (cl-ppcre:regex-replace-all "\\n" (format nil (first case))
                                              (if crlf (format nil "~c~%" #\Return) (string #\Newline)))))
        (flet ((typed (keys)
                 (nth-value 1 (run-keys-in-turns (list keys "") :text text :crlf crlf :width 120 :height 12))))
          (dolist (pattern (rest case))
            (dolist (before '("" "m p " "% "))
              ;; where s puts its cursors, each at its match's start, marked by a | typed there
              (let* ((marked (let ((tuatara-user:*split-selects-matches* nil))
                               (session-text (typed (format nil "~as ~a RET i | C-g" before (key-string pattern))))))
                     (starts (loop for k from 0
                                   for at = (position #\| marked) then (position #\| marked :start (1+ at))
                                   while at collect (- at k)))
                     (point (session-point (typed before)))
                     (wanted (append (remove-if-not (lambda (start) (> start point)) starts)
                                     (remove-if (lambda (start) (> start point)) starts)))
                     (jump (format nil "f ~a RET" (key-string pattern))))
                (when starts
                  (is equal (loop for k below 3 collect (nth (mod k (length wanted)) wanted))
                      (loop for k from 1 to 3
                            collect (session-point
                                     (typed (format nil "~a~{~a~^ ~}" before (make-list k :initial-element jump)))))
                      "~s ~s~:[~;, CR LF~]" before pattern crlf))))))))))

(define-modal-test (search-agreement cursor-lines-read-as-the-line-at-point)
  ;; cursors that select nothing search each its line as the line at point is searched with no cursors, its
  ;; line end with it, an empty line too: on each line r r and s give what they give there alone
  (dolist (crlf '(nil t))
    (let ((text (format nil "~{~a~a~}" (loop for line in '("oo ab" "" "o o" "abc")
                                             append (list line (if crlf (format nil "~c~%" #\Return) #\Newline))))))
      (flet ((lines-after (keys)
               (uiop:split-string (session-text (nth-value 1 (run-keys-in-turns (list keys "") :text text :crlf crlf
                                                                                               :width 120 :height 12)))
                                  :separator '(#\Newline))))
        (loop for (pattern . keys) in '(("^" . "r r ~a RET") ("$" . "r r ~a RET") ("a*b" . "r r ~a RET")
                                        ("o*" . "r r ~a RET") ("^" . "s ~a RET i X C-g") ("$" . "s ~a RET i X C-g"))
              do (let ((typed (format nil keys (key-string (if (search "r r" keys)
                                                                    (format nil "~a/X" pattern)
                                                                    pattern)))))
                   (is equal (loop for k below 4
                                   for down = (format nil "~{~a~}" (make-list k :initial-element "j "))
                                   collect (nth k (lines-after (concatenate 'string down typed))))
                       (subseq (lines-after (format nil "t t t ~a" typed)) 0 4)
                       "~a~:[~;, CR LF~]" typed crlf)))))))

(define-modal-test (search-agreement replaced-at-a-cursor-as-counted)
  ;; what r r replaces at a cursor selecting the whole text, at once and in the background in pieces of a
  ;; line each, and the count of every match agree
  (dolist (crlf '(nil t))
    (let ((text (cl-ppcre:regex-replace-all "\\n" (format nil "foo foo~%foo~%o~%ab o~%fo~%oo foo~%")
                                            (if crlf (format nil "~c~%" #\Return) (string #\Newline)))))
      (flet ((replaced (keys &key background)
               (let ((tuatara.defaults::*rewrite-threshold* (if background 0 tuatara.defaults::*rewrite-threshold*))
                     (tuatara.defaults::*rewrite-piece* (if background 1 tuatara.defaults::*rewrite-piece*)))
                 (session-text (nth-value 1 (run-keys-in-turns (one-cursor-over-all keys "") :text text :crlf crlf
                                                                                             :width 120 :height 12))))))
        (dolist (pattern '("foo" "o\\s+f" "o\\r?\\n" "o$" "\\b" "o+"))
          (let ((at-once (replaced (format nil "r r ~a RET" (key-string (format nil "~a/X" pattern))))))
            (is string= at-once (replaced (format nil "r r ~a RET" (key-string (format nil "~a/X" pattern)))
                                          :background t)
                "~s in the background~:[~;, CR LF~]" pattern crlf)
            (with-test-buffer (b "*one-body*" :text text)
              (let ((rope (tuatara.buffer:buffer-text b)))
                (is = (count #\X at-once)
                    (tuatara.defaults::count-line-matches
                     rope (tuatara.defaults::make-pattern-matcher pattern :regex t) 0 (length text))
                    "~s counted~:[~;, CR LF~]" pattern crlf))))))))
  ;; a large rectangle: every match r r takes in it, found as in a rectangle read at once
  (dolist (pattern '("o+" "o\\b" "\\b"))
    (flet ((block-text (threshold)
             (let ((tuatara.defaults::*rewrite-threshold* threshold))
               (session-text
                (nth-value 1 (run-keys-in-turns (list (format nil "l l l m v C-u 2 9 9 j l l r r ~a RET"
                                                              (key-string (format nil "~a/X" pattern)))
                                                      "")
                                                :text (format nil "~v@{~a~%~:*~}" 300 "oo oo o ooo")
                                                :width 100 :height 10))))))
      (is string= (block-text tuatara.defaults::*rewrite-threshold*) (block-text 0) "~s in a block" pattern))))

(define-modal-test (search-agreement rows-short-of-a-block-hold-nothing)
  ;; a row that ends before a rectangle's columns holds no match, an empty one neither: r r and s find the
  ;; same in a rectangle read at once and in one too large to, where lines end with a newline or with a
  ;; carriage return and a newline
  (dolist (crlf '(nil t))
    (flet ((text-of (rows)
             (cl-ppcre:regex-replace-all "\\n" (format nil "~v@{~{~a~%~}~:*~}" 10 rows)
                                         (if crlf (format nil "~c~%" #\Return) (string #\Newline)))))
      (let ((text (text-of '("oo oo o ooo" "o" "" "abcoooodef"))))
        (flet ((typed (large &rest turns)
                 (let ((tuatara.defaults::*rewrite-threshold* (if large 0 tuatara.defaults::*rewrite-threshold*))
                       (keys (cons (format nil "l l l m v C-u 3 9 j l l ~a" (first turns)) (rest turns))))
                   (session-text
                    (nth-value 1 (run-keys-in-turns (append keys '("")) :text text :crlf crlf
                                                                        :width 120 :height 12))))))
          ;; the pattern, whether s holds its matches (none that touch, and some), and the rows after
          (loop for (pattern held . rows) in '(("$" t "oo oo Xo ooo" "o" "" "abcoooXodef")
                                               ("\\b" t "oo XooX o ooo" "o" "" "abcoooXodef")
                                               ("o*" nil "oo XX Xo ooo" "o" "" "abcXXodef")
                                               ("^" nil "oo oo o ooo" "o" "" "abcoooodef"))
                do (let ((wanted (text-of rows))
                         (replace (format nil "r r ~a RET" (key-string (format nil "~a/X" pattern))))
                         (find (format nil "s ~a RET" (key-string pattern))))
                     (dolist (large '(nil t))
                       (is string= wanted (typed large replace)
                           "r r ~a~:[~;, too large to read at once~]~:[~;, CR LF~]" pattern large crlf)
                       (when held
                         (is string= wanted (typed large find "i X C-g")
                             "s ~a~:[~;, too large to read at once~]~:[~;, CR LF~]" pattern large crlf))))))))))

(define-test (search-agreement fixed-text-scan-gives-way)
  ;; a scan for a pattern whose every match holds a fixed text asks whether to give way as it looks through a
  ;; text without it, a megabyte at a time, not once for the whole text; and finds the same matches, those
  ;; across a stride's edge too
  (let* ((size (* 4 1024 1024))
         (text (let ((s (make-string size :initial-element #\Space)))
                 (dolist (at '(100 1048575 2097150) s) (replace s "zqx" :start1 at))))
         (rope (tuatara.text:string->rope text))
         (matcher (tuatara.defaults::make-pattern-matcher "\\bzq\\w" :regex t))
         (asked 0))
    (flet ((found (halt from)
             (let ((starts '()))
               (tuatara.defaults::map-matcher-matches (lambda (s e m g) (declare (ignore e m g)) (push s starts) nil)
                                                      rope matcher from size :halt halt)
               (nreverse starts))))
      (is equal '(100 1048575 2097150) (found nil 0))
      (is equal '(100 1048575 2097150) (found (lambda () (incf asked) nil) 0))
      ;; past the last match nothing is found for two megabytes
      (setf asked 0)
      (is equal '() (found (lambda () (incf asked) nil) 2097160))
      (true (>= asked 2) "asked ~d times in the two megabytes after the last match" asked)
      ;; and it gives up when told to
      (setf asked 0)
      (is equal '(100) (found (lambda () (> (incf asked) 1)) 0)))))

(define-test (search-agreement files-left-out-by-whole-directories)
  ;; a .gitignore line **/NAME leaves out of a search the entries named NAME in any directory, and never a file
  ;; whose name only ends in NAME
  (let ((rules (list (cons (tuatara.defaults::gitignore-rule "**/foo") "/top/")
                     (cons (tuatara.defaults::gitignore-rule "/a/**/b") "/top/"))))
    (dolist (case '(("foo" "/top/foo" t) ("foo" "/top/x/y/foo" t) ("barfoo" "/top/barfoo" nil)
                    ("barfoo" "/top/x/barfoo" nil) ("b" "/top/a/b" t) ("b" "/top/a/x/b" t) ("xb" "/top/a/xb" nil)))
      (destructuring-bind (name path expected) case
        (is eq expected (tuatara.defaults::gitignored-p rules name path nil) "~a left out" path)))))

(define-test (search-agreement ibans-of-every-country-found)
  ;; a number of each country the registry lists, its check digits worked out here (ISO 7064), found alone
  ;; whether it stands together or in fours: a country left out would be passed over unsaid
  (dolist (row (append '(("HN" . 28)) tuatara.syntax::*iban-lengths*))
    (destructuring-bind (country . length) row
      (let* ((account (make-string (- length 4) :initial-element #\7))
             (value (parse-integer (format nil "~a~{~d~}00" account
                                           (map 'list (lambda (c) (digit-char-p c 36)) country))))
             (iban (format nil "~a~2,'0d~a" country (- 98 (mod value 97)) account))
             (fours (format nil "~{~a~^ ~}" (loop for i from 0 below length by 4
                                                  collect (subseq iban i (min length (+ i 4))))))
             (text (format nil "to ~a, or ~a." iban fours))
             (found '()))
        (tuatara.syntax:map-regex-matches (lambda (s e match groups)
                                            (declare (ignore match groups))
                                            (push (subseq text s e) found)
                                            nil)
                                          (tuatara.text:string->rope text)
                                          (tuatara.syntax:compile-regex "[[:iban:]]") 0 (length text))
        (is equal (list iban fours) (reverse found))))))

(define-test (search-agreement long-text-with-a-line-end-found-and-compiled-at-once)
  ;; what a scanner of long text costs to make grows with the text, not with its square, and the text is found
  ;; where it stands alone, not where its first few thousand characters do
  (labels ((text (n &optional (first 0))
             (let ((text (make-string n)))
               (dotimes (i n) (setf (char text i) (if (= i 5) #\Newline (code-char (+ 97 (mod (+ first (* i i)) 26))))))
               text))
           (cost (n &aux (first 0))
             ;; another text each time: a scanner made is kept
             (tuatara.bench::least-garbage (lambda () (tuatara.syntax::literal-scanner (text n (incf first)) nil)))))
    (let ((short (cost 8000)) (long (cost 32000)))
      (true (< long (* 6 short)) "~:d octets of garbage for 32,000 characters, ~:d for 8,000" long short))
    ;; nor when every character of it is one a pattern escapes
    (flet ((escaped (n first)
             (let ((text (make-string n :initial-element (code-char #xe9))))
               (replace text (format nil "~d" first))))
           (seconds (function)
             (loop repeat 3 minimize (nth-value 1 (measuring (funcall function))))))
      (let* ((first 0)
             (short (seconds (lambda () (tuatara.syntax::engine-pattern
                                         (cl-ppcre:quote-meta-chars (escaped 8000 (incf first)))))))
             (long (seconds (lambda () (tuatara.syntax::engine-pattern
                                        (cl-ppcre:quote-meta-chars (escaped 32000 (incf first))))))))
        (true (< long (* 8 (max short 0.002))) "~,4f s for 32,000 characters, ~,4f for 8,000" long short)))
    (let* ((needle (text 12000))
           (near (concatenate 'string (subseq needle 0 11999) "."))
           (rope (tuatara.text:string->rope (format nil "~a~%~a~%~a" near needle near))))
      (is eql 12001 (tuatara.syntax:regex-search-forward rope (tuatara.syntax::literal-scanner needle nil))))))
