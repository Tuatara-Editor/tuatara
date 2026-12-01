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
                                    on ~(~2,'0x:~2,'0x:~2,'0x:~2,'0x:~2,'0x:~2,'0x~) sum ~(~32,'0x~) seen ~d.~d.2026 ~d/~d/2026"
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
    ;; groups, either, again
    "(error|warn)" "(?i)transfer|payment" "(\\w)\\1" "(?<d>\\d)\\k<d>" "(?>\\d+)-"
    ;; looking around, conditions, flags
    "(?<=user=)\\w+" "\\w+(?=@)" "^(?!.*ERROR).*kia" "(?<!\\d)\\d{2}(?!\\d)" "(<)?\\d+(?(1)>)" "(?i:t)RANSFER" "(?s)login.{0,40}failed"
    ;; named patterns: addresses, and card numbers checked by Luhn as they are matched
    "[[:ipv4:]]" "[[:ipaddress:]]" "[[:email:]]" "[[:creditcard:]]" "[[:onion:]]" "[[:base32:]]" "[[:base64:]]" "[[:xdigit:]]{4}|[[:md5:]]" "[[:email:]] [[:ipv4:]]" "(?<=user=)\\w+ ip=[[:ipv4:]]"
    ;; found from their shape, every match a run of sets of octets: hex identifiers, dates
    "[[:uuid:]]" "[[:guid:]]" "[[:macaddress:]]" "[[:md5:]]" "[0-9a-f]{12}" "[0-9A-F]{8}-" "sum [0-9a-f]{32}"
    "[[:date:]]" "[[:dateutc<2026-07-01:]]" "[[:date:2026-03-01..2026-03-31:]]" "[[:datedmy:]]" "[[:datemdy<06/30/2026:]]"
    "[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:" "(?:on|sum) [0-9a-f]{2}"
    ;; across lines
    "ora\\nfailed" "\\d\\n2026" "\\R2026"
    ;; the text's ends, a group met again, lines' ends inside a match and looked at around it, sets taken
    ;; the other way round that run over lines, a lookbehind longer than the context a window keeps
    "\\A\\S+" "\\S+\\s*\\z" "(\\w+) \\1" "(?-m)^\\S+" "(?<=\\d\\n)\\S+" "\\d(?=\\n2026)" "[^a]+" "\\D+"
    "(?<=a{80})a" "$\\n^\\d" "[\\r\\n]+" "x\\Z|ERROR \\w+"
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
                (is = (length (tuatara.defaults::first-per-line rope oracle))
                    (tuatara.defaults::count-first-per-line rope matcher 0 size)
                    "first on each line of ~s~:[~;, CRLF~] at ~a" pattern (eq crlf t) sizes)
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

(define-modal-test (search-agreement first-per-line-after-empty)
  ;; without g one match on each line, also when the first is an empty one at a line's start
  (let* ((text (format nil "foo bar~%foo bar~%bxx~%"))
         (rope (tuatara.text:string->rope text))
         (size (tuatara.text:rope-octet-length rope)))
    (dolist (case '(("\\b" ((0 0) (8 8) (16 16))) ("x*" ((0 0) (8 8) (16 16)))))
      (destructuring-bind (pattern wanted) case
        (let ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex t)) (all '()))
          (tuatara.defaults::stretch-matches (lambda (s e m g) (declare (ignore m g)) (push (list s e) all) nil)
                                             rope matcher 0 size t nil nil)
          (is equal wanted (mapcar (lambda (m) (subseq m 0 2)) (tuatara.defaults::first-per-line rope (nreverse all)))
              "first on each line of ~s" pattern)
          (is = (length wanted) (tuatara.defaults::count-first-per-line rope matcher 0 size) "how many of ~s" pattern))))
    ;; r r over the whole text selected
    (is string= (format nil "|foo bar~%|foo bar~%|bxx~%")
        (session-text (nth-value 1 (run-keys (format nil "C-x h r r ~a RET" (key-string "\\b/|")) :text text :width 200))))))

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
                           (session-text
                            (nth-value 1 (run-keys (list (lambda ()
                                                           (let ((b (tuatara.buffer:find-buffer "*scratch*")))
                                                             (when here
                                                               (setf (tuatara.buffer:buffer-local b :plaintext) t))
                                                             (when crlf (setf (tuatara.buffer:buffer-local b :line-ending) :crlf))))
                                                         (format nil "C-x h M-x ~a RET ~a RET"
                                                                 (key-string (if keep "keep-lines" "flush-lines"))
                                                                 (key-string pattern)))
                                                   :text text :width 200))))
                         "~:[flush~;keep~] ~a~:[~;, CRLF~]~:[~;, at once~]~:[~;, in pieces~]" keep pattern crlf here on-disk))))))))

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

(defun first-per-line-walked (buffer matcher)
  "The matches of MATCHER in the whole of BUFFER that a replacement asking at
each without a prefix visits, all left as they are, as (START END)."
  (let ((next (tuatara.defaults::pieces-next-match buffer matcher t (list (cons 0 (tuatara.buffer:buffer-size buffer)))
                                                   nil))
        (pos 0) (walked '()))
    (loop for m = (and (<= pos (tuatara.buffer:buffer-size buffer)) (funcall next pos))
          while m
          do (push (subseq m 0 2) walked)
             (setf pos (if (= (first m) (second m)) (1+ (second m)) (second m))))
    (nreverse walked)))

(define-test (search-agreement first-per-line-counted-replaced-and-lit-alike)
  ;; without a prefix what is counted, walked at each question and lit while a replacement waits are the
  ;; first match on each line, on a line holding two, with a match running past a line's end, in CR LF text
  (let ((tuatara.syntax:*parallel-piece* 7))
    (dolist (crlf '(nil t))
      (let ((text (let ((end (if crlf (format nil "~c~c" #\Return #\Newline) (string #\Newline))))
                    (format nil "foo foo~afoo~ao~aab o~afo~aoo foo~a" end end end end end end))))
        (dolist (pattern '("foo" "o\\s+f" "o\\r?\\n" "o$" "\\b" "o+"))
          (with-test-buffer (b "*first-per-line*" :text text)
            (let* ((rope (tuatara.buffer:buffer-text b))
                   (size (tuatara.text:rope-octet-length rope))
                   (matcher (tuatara.defaults::make-pattern-matcher pattern :regex t))
                   (all '()))
              (tuatara.defaults::stretch-matches (lambda (s e m g) (declare (ignore m g)) (push (list s e) all) nil)
                                                 rope matcher 0 size t nil nil)
              (let ((kept (tuatara.defaults::first-per-line rope (nreverse all))))
                (is = (length kept) (tuatara.defaults::count-first-per-line rope matcher 0 size)
                    "~s counted~:[~;, CR LF~]" pattern crlf)
                (is equal kept (first-per-line-walked b matcher) "~s walked~:[~;, CR LF~]" pattern crlf)
                (is equal (mapcar #'first kept)
                    (mapcar #'first (tuatara.defaults::matcher-shading rope matcher (list (cons 0 size)) nil))
                    "~s lit~:[~;, CR LF~]" pattern crlf)))))))))

(define-test (search-agreement first-per-line-walked-as-scanned)
  ;; asking at the first match on each line walks the matches one scan finds: a match passed over that
  ;; runs into the next line hides the match there, as it does from a replacement made at once
  (dolist (case `((,(format nil "x b~%c~%") "x|b\\nc|c") (,(format nil "a b~%c c~%") "a|b\\nc|c")
                  (,(format nil "a bb~%b~%c~%") "a|b+\\n?")))
    (destructuring-bind (text pattern) case
      (with-test-buffer (b "*walked*" :text text)
        (let* ((rope (tuatara.buffer:buffer-text b))
               (size (tuatara.text:rope-octet-length rope))
               (matcher (tuatara.defaults::make-pattern-matcher pattern :regex t))
               (all '()))
          (tuatara.defaults::stretch-matches (lambda (s e m g) (declare (ignore m g)) (push (list s e) all) nil)
                                             rope matcher 0 size t nil nil)
          (let ((kept (tuatara.defaults::first-per-line rope (nreverse all))))
            (is = (length kept) (tuatara.defaults::count-first-per-line rope matcher 0 size) "~s counted" pattern)
            (is equal kept (first-per-line-walked b matcher) "~s walked" pattern)))))))

(define-test (search-agreement first-per-line-lit-below-a-match-running-in)
  ;; with only the lines below in sight, a match of the lines above running into them hides the match it hides
  ;; from a replacement made at once, so what is lit is what is replaced
  (with-test-buffer (b "*lit-below*" :text (format nil "a b~%c c~%"))
    (let* ((rope (tuatara.buffer:buffer-text b))
           (matcher (tuatara.defaults::make-pattern-matcher "a|b\\nc|c" :regex t)))
      (is equal '(6) (mapcar #'first (tuatara.defaults::matcher-shading rope matcher (list (cons 4 8)) nil))))))

(define-test (search-agreement shaded-past-the-stretch-shown)
  ;; a queued replacement's shade sees the text past the last row shown up to where the job ends, so that a
  ;; match running past that row, or looking ahead past it, is shaded as the job will change it
  (with-test-buffer (b "*shade-past*" :text (format nil "foo bar~%"))
    (let ((rope (tuatara.buffer:buffer-text b)))
      (dolist (case '(("foo(?= bar)" (0)) ("o b" (2)) ("bar$" ())))
        (destructuring-bind (pattern starts) case
          (let ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex t)))
            (is equal starts
                (mapcar #'first (tuatara.defaults::matcher-shading rope matcher (list (cons 0 3)) t :high 8))
                "~s" pattern)))))))

;;; the matches lit while a replacement is typed, as MATCHES-IN-VIEW finds them for a state
(defun lit-for-replacement (rope matcher pieces all)
  "The (START END) of the matches lit in the whole of ROPE while a replacement
of MATCHER's matches is typed, limited to PIECES, or to the whole text for
NIL, every match of a line with ALL, else the first of each."
  (let ((state (tuatara.defaults::make-search-state 0 t t nil (list :flags "")))
        (size (tuatara.text:rope-octet-length rope)))
    (sb-int:encapsulate 'tuatara.defaults::search-pieces 'given (lambda (function state)
                                                                 (declare (ignore function state))
                                                                 pieces))
    (sb-int:encapsulate 'tuatara.defaults::search-every-p 'given (lambda (function state)
                                                                  (declare (ignore function state))
                                                                  all))
    (unwind-protect
         (mapcar (lambda (m) (subseq m 0 2))
                 (tuatara.defaults::matches-in-view state rope matcher (list (cons 0 size)) 0 size))
      (sb-int:unencapsulate 'tuatara.defaults::search-pieces 'given)
      (sb-int:unencapsulate 'tuatara.defaults::search-every-p 'given))))

(define-test (search-agreement lit-while-typed-as-replaced)
  ;; the matches lit while a replacement is typed are those it replaces: the first on each line, or every
  ;; one after - or %, over the whole text and over pieces (cursors, a block) that begin and end inside lines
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
                (dolist (all '(nil t))
                  (is equal (mapcar (lambda (m) (subseq m 0 2))
                                    (tuatara.defaults::pieces-line-matches rope matcher t (or pieces (list (cons 0 size)))
                                                                           all))
                      (lit-for-replacement rope matcher pieces all)
                      "~s in ~s~:[~;, every~]~:[~;, CR LF~]" pattern pieces all crlf))))))))))

(defun searched-in-pieces (rope matcher ranges first-only &key (piece 1))
  "What a split's search in the background finds of MATCHER in RANGES of ROPE,
the first match on each line only with FIRST-ONLY: its pieces, of about PIECE
octets ending at line starts (a line each as standard), done one by one and
then joined as its job joins them (MEND-SEAMS). The matches, (START . END) in
order."
  (let* ((tuatara.defaults::*rewrite-piece* piece)
         (groups (tuatara.defaults::scope-groups rope ranges))
         (pieces (coerce (loop for group in groups append (cdr group)) 'simple-vector))
         (index (make-hash-table :test 'eq))
         (found (make-array (length pieces) :initial-element #()))
         (job (tuatara.defaults::%make-search-rewrite
               :rope rope :matcher matcher :first-only first-only :scope ranges :groups groups :found found
               :index index :count (list 0) :hidden (list 0) :pieces pieces)))
    (loop for piece across pieces for i from 0 do (setf (gethash piece index) i))
    (loop for piece across pieces do (tuatara.defaults::run-piece job piece))
    (tuatara.defaults::mend-seams job)
    (loop for offsets across found
          nconc (loop for k from 0 below (length offsets) by 2
                      collect (cons (aref offsets k) (aref offsets (1+ k)))))))

(define-test (search-agreement split-first-per-line-as-replaced)
  ;; f without a prefix on a selection holds the first match on each line of it: found at once, and piece by
  ;; piece as in the background, the same as the first of each line of what f - finds there, and as a
  ;; replacement without a prefix replaces them
  (dolist (crlf '(nil t))
    (let ((text (let ((end (if crlf (format nil "~c~c" #\Return #\Newline) (string #\Newline))))
                  (format nil "foo foo~afoo~ao~aab o~afo~aoo foo~aaaa aaa~a" end end end end end end end))))
      (dolist (pattern '("foo" "o\\s+f" "o\\r?\\n" "o$" "\\b" "o+" "aa"))
        (with-test-buffer (b "*split-first*" :text text)
          (let* ((rope (tuatara.buffer:buffer-text b))
                 (size (tuatara.text:rope-octet-length rope))
                 (matcher (tuatara.defaults::make-pattern-matcher pattern :regex t)))
            (dolist (ranges (list (list (cons 0 size)) (list (cons 1 6) (cons 9 size))
                                  (list (cons 0 2) (cons 2 13) (cons 30 size))))
              (tuatara.command:with-buffer-current (b)
                (let ((wanted (loop for range in ranges
                                    append (mapcar (lambda (m) (cons (first m) (second m)))
                                                   (tuatara.defaults::first-per-line
                                                    rope (mapcar (lambda (span) (list (car span) (cdr span)))
                                                                 (tuatara.defaults::split-search matcher
                                                                                                 (list range))))))))
                  (is equal wanted (tuatara.defaults::split-search matcher ranges :first-only t)
                      "~s in ~s at once~:[~;, CR LF~]" pattern ranges crlf)
                  (is equal wanted (searched-in-pieces rope matcher ranges t)
                      "~s in ~s by pieces~:[~;, CR LF~]" pattern ranges crlf)
                  (unless (member pattern '("o$" "\\b") :test #'string=)
                    (is equal wanted
                        (mapcar (lambda (m) (cons (first m) (second m)))
                                (tuatara.defaults::pieces-line-matches rope matcher t ranges nil))
                        "~s in ~s as replaced~:[~;, CR LF~]" pattern ranges crlf)))))))))))

(define-modal-test (search-agreement first-per-line-across-many-line-ends)
  ;; a kept first match that runs over two or more line ends shuts out the lines it reaches, the same at
  ;; once, piece by piece with a piece starting on every line, and as f holds them
  (let ((text (format nil "xa~%b~%c a~%b~%c~%q a~%b~%c~%a~%b c~%a~%b~%c"))
        (tuatara.defaults::*rewrite-piece* 1))
    (dolist (pattern '("a\\nb\\nc" "a\\n[^\\n]*\\n[^\\n]*" "a(\\n.){2}"))
      (with-test-buffer (b "*first-many-lines*" :text text)
        (let* ((rope (tuatara.buffer:buffer-text b))
               (size (tuatara.text:rope-octet-length rope))
               (matcher (tuatara.defaults::make-pattern-matcher pattern :regex t))
               (ranges (list (cons 0 size)))
               (wanted (tuatara.defaults::first-per-line
                        rope (let ((all '()))
                               (tuatara.defaults::stretch-matches
                                (lambda (s e m g) (declare (ignore m g)) (push (list s e) all) nil)
                                rope matcher 0 size t nil nil)
                               (nreverse all))))
               (spans (mapcar (lambda (m) (cons (first m) (second m))) wanted)))
          (tuatara.command:with-buffer-current (b)
            (is equal spans (tuatara.defaults::split-search matcher ranges :first-only t) "~s at once" pattern))
          (is equal spans (searched-in-pieces rope matcher ranges t) "~s in pieces of a line" pattern)
          (let ((marked (copy-seq text)))
            (loop for m in (reverse wanted)
                  do (setf marked (concatenate 'string (subseq marked 0 (first m)) "X" (subseq marked (first m)))))
            (is string= marked (every-match-text (list (format nil "% f ~a RET" (key-string pattern)) "i X C-g")
                                                 text)
                "~s held" pattern)))))))

(define-test (search-agreement first-per-line-over-a-long-chain)
  ;; first matches each running into the next line, every other line shut out, over more than a megabyte:
  ;; the same at once and in pieces
  (let ((text (with-output-to-string (o)
                (format o "xa~%")
                (loop repeat 300001 do (format o "b a~%"))
                (write-string "b" o))))
    (with-test-buffer (b "*long-chain*" :text text)
      (let* ((rope (tuatara.buffer:buffer-text b))
             (size (tuatara.text:rope-octet-length rope))
             (matcher (tuatara.defaults::make-pattern-matcher "a\\nb" :regex t))
             (ranges (list (cons 0 size)))
             (all '()))
        (tuatara.defaults::stretch-matches (lambda (s e m g) (declare (ignore m g)) (push (list s e) all) nil)
                                           rope matcher 0 size t nil nil)
        (let ((wanted (mapcar (lambda (m) (cons (first m) (second m)))
                              (tuatara.defaults::first-per-line rope (nreverse all)))))
          (is = 150001 (length wanted))
          (tuatara.command:with-buffer-current (b)
            (is equal wanted (tuatara.defaults::split-search matcher ranges :first-only t) "at once"))
          (is equal wanted (searched-in-pieces rope matcher ranges t :piece 4096) "in pieces"))))))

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
                               (tuatara.defaults::pieces-line-matches rope matcher t pieces t)))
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

(define-modal-test (search-agreement first-per-line-asked-as-replaced-at-once)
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
    (let ((before (sb-ext:get-bytes-consed)))
      (dotimes (i 10000) (funcall text-of "abc" groups))
      (let ((per-match (/ (- (sb-ext:get-bytes-consed) before) 10000.0)))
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
               (let* ((keys (format nil "C-x h r r ~a RET" (key-string typed)))
                      (in-memory (replaced-text keys text))
                      (before in-sight)
                      ;; every scope goes to the background, the job in tiny pieces
                      (mixed (let ((tuatara.defaults::*split-sight-octets* reach)
                                   (tuatara.defaults::*rewrite-threshold* 0)
                                   (tuatara.defaults::*rewrite-piece* 40)
                                   (tuatara.defaults::*rewrite-checkpoint* 16))
                               (session-text (nth-value 1 (run-keys keys :text text :width 120 :height 12))))))
                 (false (string= text in-memory) "~a changes nothing" typed)
                 (is string= in-memory mixed "~a with ~d octets in sight" typed reach)
                 ;; the lines in sight are replaced at once only for a pattern kept within a line
                 (when (= reach 60)
                   (is eq sight (> in-sight before) "~a replaced in sight first" typed))))))
      (sb-int:unencapsulate 'tuatara.defaults::mapper-after-sight 'counted))))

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
    (is string= "slow pattern: search stopped; 2 files not searched"
        (tuatara.defaults::found-lines-note 3 2000 2 t))
    (is string= "first 2,000 lines only; 1 file not searched" (tuatara.defaults::found-lines-note 2000 2000 1))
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
                  ("\\bo" "" "oo oo~%oo~%" "o oo~%o~%" 2)))
    (destructuring-bind (typed replacement before after matches) case
      (let* ((text (format nil before))
             (wanted (format nil after))
             (at-once (format nil "C-x h r r ~a RET" (key-string (format nil "~a/~a" typed replacement))))
             (asked (format nil "C-x h r q ~a RET ~@[~a ~]RET" (key-string typed)
                            (and (plusp (length replacement)) (key-string replacement)))))
        (flet ((typed-on (keys) (session-text (nth-value 1 (run-keys keys :text text :width 120)))))
          (is string= wanted (typed-on at-once) "~a at once" typed)
          (is string= wanted (typed-on (format nil "~a~{ ~a~}" asked (loop repeat matches collect "y")))
              "~a, y at each" typed)
          (is string= wanted (typed-on (format nil "~a !" asked)) "~a, ! at the first" typed)
          (is string= wanted (typed-on (format nil "~a y !" asked)) "~a, y then !" typed)))))
  ;; n at the first, y at the rest: the first match stays, the others go as they stood
  (is string= (format nil "aab ab~%b~%")
      (session-text (nth-value 1 (run-keys (format nil "C-x h r q ~a RET RET n y y" (key-string "%\\ba"))
                                           :text (format nil "aab aab~%ab~%") :width 120)))))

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

(define-test (search-agreement fold-classes-are-unicode-simple-folding)
  ;; the characters written out as folding together are those the Unicode data folds together where
  ;; comparing a letter's two cases does not: every such class, and no other
  (let ((classes (make-hash-table)) (apart 0))
    (loop for code from 0 below char-code-limit
          for char = (code-char code)
          ;; the capital I with dot above has only a full folding and the one for Turkic
          unless (or (<= #xD800 code #xDFFF) (= code #x130))
            do (let* ((full (sb-unicode:casefold (string char)))
                      (folded (if (= (length full) 1) (char full 0) (char-downcase char))))
                 (unless (and (char= folded char) (not (both-case-p char)))
                   (pushnew char (gethash folded classes))
                   (pushnew folded (gethash folded classes)))))
    (maphash (lambda (folded members)
               (declare (ignore folded))
               (unless (loop for a in members always (loop for b in members always (char-equal a b)))
                 (incf apart)
                 (dolist (member members)
                   (is equal (sort (copy-list members) #'char<)
                       (sort (coerce (tuatara.syntax:fold-class member) 'list) #'char<)
                       "what U+~4,'0x folds with" (char-code member)))))
             classes)
    (is = 69 apart)
    ;; and the capital sharp s, which the Unicode data folds to the small one and this Lisp gives no other case
    (is string= (format nil "~c~c" (code-char #xDF) (code-char #x1E9E)) (tuatara.syntax:fold-class (code-char #x1E9E)))
    (is = (1+ apart)
        (loop for class being the hash-values of tuatara.syntax::**fold-classes** sum (/ 1 (length class))))))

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

(define-test (search-agreement lit-within-a-frame)
  ;; spaces at line ends replaced over the whole of a large buffer: what is lit, and what takes its place
  ;; shown beside it, are found in a small part of a frame, never read a megabyte past the rows each time
  (let ((text (with-output-to-string (s)
                (dotimes (i 100000) (format s "the quick brown fox jumps over the lazy dog ~d  ~%" i))))
        (decoded 0))
    (with-test-buffer (b "*lit within a frame*" :text text)
      (let* ((tuatara.command::*current-buffer* b)
             (state (tuatara.defaults::make-search-state 0 t t nil (list :flags "" :every-after-percent t)))
             (start (floor (length text) 2))
             (end (+ start 8192))
             (shown nil)
             (began (get-internal-real-time)))
        (setf (tuatara.defaults::search-state-string state) "%\\s+$/x")
        (sb-int:encapsulate 'tuatara.syntax::decode-window 'counted (lambda (function decoder rope from to)
                                                                      (incf decoded (- to from))
                                                                      (funcall function decoder rope from to)))
        (unwind-protect
             (dotimes (i 10)
               (setf shown (tuatara.defaults::replace-preview-texts state b start end)))
          (sb-int:unencapsulate 'tuatara.syntax::decode-window 'counted))
        (let ((seconds (/ (- (get-internal-real-time) began) internal-time-units-per-second 10.0)))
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
      (is = 10 (counted "%BEGIN[\\s\\S]*?END/X"))
      (is = 10 (counted "%BEGIN[\\s\\S]*?END/X/n")))
    (is string= (format nil "~{~a~}" (loop repeat 10 collect (format nil "X~%")))
        (session-text (nth-value 1 (run-keys (format nil "C-x h r r ~a RET" (key-string "%BEGIN[\\s\\S]*?END/X"))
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

(define-modal-test (search-agreement f-cursors-are-what-is-replaced)
  ;; the cursors f, f - and f % make are the matches r r, r r - and r r % replace: changing them to a text
  ;; gives what replacing with it gives, with nothing selected, a selection, cursors that select and cursors
  ;; on their lines, where lines end with a newline or a carriage return and a newline, and when the search is
  ;; done in the background in pieces of a line each; the line at point and each cursor's line have their
  ;; newline for both
  (dolist (crlf '(nil t))
    (let ((text (cl-ppcre:regex-replace-all "\\n" (format nil "a za~%fa a~%~%az~%f a a")
                                            (if crlf (format nil "~c~%" #\Return) (string #\Newline)))))
      (flet ((session (turns)
               (run-keys-in-turns (append turns '("")) :text text :crlf crlf :width 120 :height 12)))
        (dolist (pattern '("a" "^a" "a$" "z\\nf" "^" "a\\r?\\n"))
          (dolist (prefix '("" "-" "%"))
            (dolist (before '("" "v j j j l " "t t t t v g l " "t t t t "))
              ;; f with no prefix jumps and holds nothing, with nothing selected or from cursors that select nothing
              (unless (and (string= prefix "") (member before '("" "t t t t ") :test #'string=))
                (let ((replaced (session-text
                                 (nth-value 1 (session (list (format nil "~ar r ~a RET" before
                                                                     (key-string (format nil "~a~a/XY" prefix pattern))))))))
                      (find (format nil "~af ~a RET" before (key-string (format nil "~a~a" prefix pattern)))))
                  (dolist (background '(nil t))
                    (let ((tuatara.defaults::*rewrite-threshold*
                            (if background 0 tuatara.defaults::*rewrite-threshold*))
                          (tuatara.defaults::*rewrite-piece* (if background 1 tuatara.defaults::*rewrite-piece*)))
                      (if (tuatara.frontend.fake:fake-frame-showing (session (list find)) "Nothing matched")
                          (is string= text replaced "~s ~s ~s: nothing held, something replaced" before prefix pattern)
                          (is string= replaced (session-text (nth-value 1 (session (list find "c X Y C-g"))))
                              "~s ~s ~s~:[~; in the background~]~:[~; with CR LF~]"
                              before prefix pattern background crlf)))))))))))))

(define-modal-test (search-agreement cursor-lines-read-as-the-line-at-point)
  ;; cursors that select nothing search each its line as the line at point is searched with no cursors, its
  ;; line end with it, an empty line too: on each line r r, r r - and f - give what they give there alone
  (dolist (crlf '(nil t))
    (let ((text (format nil "~{~a~a~}" (loop for line in '("oo ab" "" "o o" "abc")
                                             append (list line (if crlf (format nil "~c~%" #\Return) #\Newline))))))
      (flet ((lines-after (keys)
               (uiop:split-string (session-text (nth-value 1 (run-keys-in-turns (list keys "") :text text :crlf crlf
                                                                                               :width 120 :height 12)))
                                  :separator '(#\Newline))))
        (loop for (pattern . keys) in '(("^" . "r r ~a RET") ("$" . "r r ~a RET") ("o*" . "r r ~a RET")
                                        ("-^" . "r r ~a RET") ("-$" . "r r ~a RET") ("-o*" . "r r ~a RET")
                                        ("-^" . "f ~a RET i X C-g") ("-$" . "f ~a RET i X C-g"))
              do (let ((typed (format nil keys (key-string (if (search "r r" keys)
                                                                    (format nil "~a/X" pattern)
                                                                    pattern)))))
                   (is equal (loop for k below 4
                                   for down = (format nil "~{~a~}" (make-list k :initial-element "j "))
                                   collect (nth k (lines-after (concatenate 'string down typed))))
                       (subseq (lines-after (format nil "t t t ~a" typed)) 0 4)
                       "~a~:[~;, CR LF~]" typed crlf)))))))

(define-modal-test (search-agreement first-per-line-one-body)
  ;; the first match on each line is decided in one place: what r r replaces at once, in the background in
  ;; pieces of a line each and in a rectangle too large to read at once, the cursors f holds and the count
  ;; before the prompt all agree
  (let ((callers (loop for (nil . tokens) in (core-tokens)
                       sum (count "next-line-start-after" tokens :test #'string=))))
    (is = 2 callers "NEXT-LINE-START-AFTER defined and called once, in FIRST-ON-LINE-GATE"))
  (dolist (crlf '(nil t))
    (let* ((text (cl-ppcre:regex-replace-all "\\n" (format nil "foo foo~%foo~%o~%ab o~%fo~%oo foo~%")
                                             (if crlf (format nil "~c~%" #\Return) (string #\Newline))))
           (size (length text)))
      (flet ((replaced (keys &key background)
               (let ((tuatara.defaults::*rewrite-threshold* (if background 0 tuatara.defaults::*rewrite-threshold*))
                     (tuatara.defaults::*rewrite-piece* (if background 1 tuatara.defaults::*rewrite-piece*)))
                 (session-text (nth-value 1 (run-keys-in-turns (list keys "") :text text :crlf crlf :point 0
                                                                              :mark size :width 120 :height 12))))))
        (dolist (pattern '("foo" "o\\s+f" "o\\r?\\n" "o$" "\\b" "o+"))
          (let ((at-once (replaced (format nil "r r ~a RET" (key-string (format nil "~a/X" pattern))))))
            (is string= at-once (replaced (format nil "r r ~a RET" (key-string (format nil "~a/X" pattern)))
                                          :background t)
                "~s in the background~:[~;, CR LF~]" pattern crlf)
            ;; o\r?\n has matches that touch, which f does not hold
            (unless (string= pattern "o\\r?\\n")
              (is string= at-once (replaced (format nil "f ~a RET c X C-g" (key-string pattern)))
                  "~s held by f~:[~;, CR LF~]" pattern crlf))
            (with-test-buffer (b "*one-body*" :text text)
              (let ((rope (tuatara.buffer:buffer-text b)))
                (is = (count #\X at-once)
                    (tuatara.defaults::count-first-per-line
                     rope (tuatara.defaults::make-pattern-matcher pattern :regex t) 0 size)
                    "~s counted~:[~;, CR LF~]" pattern crlf))))))))
  ;; a large rectangle: the rows in sight, and the rest by the job, as a rectangle read at once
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
  ;; a row that ends before a rectangle's columns holds no match, an empty one neither: r r and f find the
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
          ;; the pattern, whether f holds its matches (none that touch, and some), and the rows after
          (loop for (pattern held . rows) in '(("-$" t "oo oo Xo ooo" "o" "" "abcoooXodef")
                                               ("$" t "oo oo Xo ooo" "o" "" "abcoooXodef")
                                               ("-\\b" t "oo XooX o ooo" "o" "" "abcoooXodef")
                                               ("-o*" nil "oo XX Xo ooo" "o" "" "abcXXodef")
                                               ("-^" nil "oo oo o ooo" "o" "" "abcoooodef"))
                do (let ((wanted (text-of rows))
                         (replace (format nil "r r ~a RET" (key-string (format nil "~a/X" pattern))))
                         (find (format nil "f ~a RET" (key-string pattern))))
                     (dolist (large '(nil t))
                       (is string= wanted (typed large replace)
                           "r r ~a~:[~;, too large to read at once~]~:[~;, CR LF~]" pattern large crlf)
                       (when held
                         (is string= wanted (typed large find "i X C-g")
                             "f ~a~:[~;, too large to read at once~]~:[~;, CR LF~]" pattern large crlf))))))))))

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
