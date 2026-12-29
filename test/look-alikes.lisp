;;;; test/look-alikes.lisp --- The places that look like what is searched for and are written with other characters.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test look-alikes
  :description "What a search misses for an odd space, an invisible character, an accent written apart or a letter
drawn alike is listed, and nothing the search finds.")

(defun coded (string &rest codes)
  "STRING with each ~ in it replaced by the character of the next of CODES."
  (with-output-to-string (out)
    (loop for char across string
          do (write-char (if (char= char #\~) (code-char (pop codes)) char) out))))

(defun look-alikes-in (text pattern &key (regex t) (threads 1) (start 0) end)
  "The look-alikes of PATTERN in TEXT, a string or a rope, as (START END) in
octets, how many there are, the LOOK-ALIKE-PATTERN they were found with, how
many were left out as letters drawn like digits alone, how many characters for
two letters were not looked for in every place, and where stretches were given up."
  (let* ((rope (if (stringp text) (tuatara.text:string->rope text) text))
         (matcher (tuatara.defaults::make-pattern-matcher pattern :regex regex))
         (wider (tuatara.syntax:compile-look-alikes (tuatara.defaults::pattern-regex pattern regex)
                                                    (tuatara.defaults::matcher-fold matcher) (length pattern))))
    (multiple-value-bind (places total unsure joined cuts)
        (tuatara.syntax:look-alike-places
         rope wider
         (tuatara.defaults::matcher-collector matcher rope (or end (tuatara.text:rope-octet-length rope)))
         :threads threads :start start :end (or end (tuatara.text:rope-octet-length rope)))
      (values (mapcar (lambda (place) (subseq place 0 2)) places) total wider unsure joined cuts))))

(defun look-alike-texts (text pattern &key (regex t))
  "The text of each place in TEXT that looks like PATTERN and is not found by it."
  (let ((rope (tuatara.text:string->rope text)))
    (mapcar (lambda (place) (tuatara.text:rope-string rope :start (first place) :end (second place)))
            (look-alikes-in text pattern :regex regex))))

(define-test (look-alikes each-kind-listed)
  (loop for (pattern written . others)
          in `(("kiwi tree" "kiwi tree"
                ,(coded "kiwi~tree" #xA0) ,(coded "kiwi~tree" #x202F) ,(coded "kiwi~tree" #x3000)
                ,(coded "ki~wi tree" #xAD) ,(coded "k~iwi tree" #x200B) ,(coded "kiwi~ tree" #x200E)
                ,(coded "ki~~~wi tree" #x200B #x2060 #xFEFF)
                ,(coded "k~wi tree" #x456) ,(coded "kiwi tr~~" #x435 #x435) ,(coded "~iwi tree" #x3BA)
                ,(coded "~~~~ tree" #xFF4B #xFF49 #xFF57 #xFF49) ,(coded "K~WI TREE" #x406)
                ,(coded "k~~wi~~ree" #xAD #x456 #xA0 #x442))
               ;; é in one character, and apart; both ways round, a Cyrillic letter under the accent
               (,(coded "caf~" #xE9) ,(coded "caf~" #xE9)
                ,(coded "cafe~" #x301) ,(coded "caf~~" #x435 #x301) ,(coded "cafe~~" #xAD #x301))
               (,(coded "cafe~" #x301) ,(coded "cafe~" #x301) ,(coded "caf~" #xE9))
               ;; two marks, one or both of them apart
               (,(coded "Vi~t" #x1EC7) ,(coded "Vi~t" #x1EC7)
                ,(coded "Vie~~t" #x323 #x302) ,(coded "Vie~~t" #x302 #x323) ,(coded "Vi~~t" #xEA #x323)
                ,(coded "Vi~~t" #x1EB9 #x302))
               ;; the other way round: Cyrillic, a no-break space or an invisible character looked for
               (,(coded "к~но" #x438) ,(coded "к~но" #x438) ,(coded "k~но" #x438) ,(coded "к~нo" #x438))
               (,(coded "a~b" #xA0) ,(coded "a~b" #xA0) "a b" ,(coded "a~b" #x2003))
               (,(coded "ki~wi" #xAD) ,(coded "ki~wi" #xAD) "kiwi" ,(coded "ki~wi" #x200B))
               ;; a Hangul syllable and its parts
               (,(coded "~" #xD55C) ,(coded "~" #xD55C) ,(coded "~~~" #x1112 #x1161 #x11AB))
               ("10-30" "10-30" ,(coded "1~-30" #x41E) ,(coded "10~30" #x2013) ,(coded "10-~0" #x417))
               ("o'brien" "o'brien" ,(coded "o~brien" #x2019)))
        do (dolist (regex '(nil t))
             (is equal '() (look-alike-texts (format nil "x ~a y~%" written) pattern :regex regex)
                 "~a, as written" pattern)
             (dolist (other others)
               (is equal (list other)
                   (look-alike-texts (format nil "x ~a y ~a z~%~a~%" other written written) pattern :regex regex)
                   "~a for ~a~:[~;, a regex~]" other pattern regex)
               ;; the search itself stays exact
               (let ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex regex)))
                 (false (tuatara.defaults::matcher-search (tuatara.text:string->rope other) matcher 0
                                                          (tuatara.text:string-octet-length other))
                        "the search finds ~a for ~a" other pattern))))))

(define-test (look-alikes other-text-not-listed)
  ;; what differs in more than that, and a case the pattern asks for
  (dolist (text (list "kiwis tree" "kiwi  tree" "kiwitree" "kiwi, tree" (coded "ki~i tree" #x44F)))
    (is equal '() (look-alike-texts text "kiwi tree") "~a" text))
  (is equal '() (look-alike-texts (coded "k~wi" #x456) "Kiwi"))
  (is equal (list (coded "K~wi" #x456)) (look-alike-texts (coded "K~wi kiwi" #x456) "Kiwi")))

(define-test (look-alikes in-a-regular-expression)
  (loop for (pattern text . wanted)
          in `(("ki+wi" ,(coded "k~iwi kiiwi" #x456) ,(coded "k~iwi" #x456))
               ("ID\\s\\d{3}" ,(coded "ID 123 ID~123 ID ~~~" #xA0 #xFF11 #xFF12 #xFF13)
                ,(coded "ID~123" #xA0) ,(coded "ID ~~~" #xFF11 #xFF12 #xFF13))
               ("[a-z]+@kiwi" ,(coded "tui@kiwi t~i@kiwi" #x443) ,(coded "t~i@kiwi" #x443))
               ("(kiwi|tui) nest" ,(coded "tui nest tu~ nest" #x456) ,(coded "tu~ nest" #x456))
               ("(?i)KIWI" ,(coded "k~wi" #x456) ,(coded "k~wi" #x456))
               ("(ki)+" ,(coded "kik~ki" #x456) ,(coded "kik~ki" #x456))
               ("^kiwi$" ,(coded "~kiwi~%kiwi~~%kiwi~%" #x200B 10 #x200B 10 10)
                ,(coded "~kiwi" #x200B) ,(coded "kiwi~" #x200B))
               ("\\bkiwi\\b" ,(coded "k~wi kiwi" #x456) ,(coded "k~wi" #x456))
               ("kiwi(?= tree)" ,(coded "kiwi~tree" #xA0) "kiwi")
               ("caf[eé]s" ,(coded "cafe~s cafés" #x301) ,(coded "cafe~s" #x301))
               ("r\\w+ x" ,(coded "re~sume~ x" #x301 #x301) ,(coded "re~sume~ x" #x301 #x301))
               ;; found by the search, whatever stands before or after in the match
               ("\\s*kiwi" ,(coded "~kiwi" #xA0))
               ("[^x]iwi" ,(coded "~iwi" #x43A))
               (".*kiwi" ,(coded "k~wi kiwi" #x456)))
        for text-of = (cl-ppcre:regex-replace-all "%" text "")
        do (is equal wanted (look-alike-texts text-of pattern) "~a in ~a" pattern text-of)))

(define-test (look-alikes found-only-in-part)
  ;; a match of the search that stops early, begins late or both does not hold the whole place; two that hold a half
  ;; each do not either
  (loop for (pattern text . wanted)
          in `(("ID \\d+" ,(coded "ID 12~34 ID 56" #x200B) ,(coded "ID 12~34" #x200B))
               ("ID \\d{2,}" ,(coded "ID 12~34" #x200B) ,(coded "ID 12~34" #x200B))
               ("\\d+" ,(coded "a 12~34 b 5" #x200B) ,(coded "12~34" #x200B))
               ("kiwis?" ,(coded "kiwi~s kiwis" #xAD) ,(coded "kiwi~s" #xAD))
               ("kiwis?" ,(coded "kiwi~ tree" #xAD)) ("kiwis?" ,(coded "kiwi~" #x455) ,(coded "kiwi~" #x455))
               ("ab+" ,(coded "ab~bb" #xAD) ,(coded "ab~bb" #xAD)) ("ab*" ,(coded "a~b" #xAD) ,(coded "a~b" #xAD))
               ("[a-z]+" ,(coded "pay~pal@x" #x200B) ,(coded "pay~pal" #x200B))
               ("kiwi( tree)?" ,(coded "kiwi~tree" #xA0) ,(coded "kiwi~tree" #xA0))
               ("t?ui" ,(coded "~ui" #x442) ,(coded "~ui" #x442))
               ("t?uis?" ,(coded "~ui~s" #x442 #xAD) ,(coded "~ui~s" #x442 #xAD))
               ;; a lazy repeat asks for no more than it has to
               ("ab+?" ,(coded "ab~bb" #xAD)) ("ab+?c" ,(coded "ab~bc" #xAD) ,(coded "ab~bc" #xAD))
               ("a.+?" ,(coded "a~b" #x200B) ,(coded "a~b" #x200B))
               ;; what is left at an end draws nothing, or on the letter before
               ("\\s*kiwi\\s*" ,(coded "~kiwi~" #xA0 #x2003)) ("caf." ,(coded "cafe~" #x301))
               ("\\w" ,(coded "e~" #x301)) ("\\w+" ,(coded "cafe~s" #x301) ,(coded "cafe~s" #x301))
               ;; one character for two letters, the match going on into it or not
               ("of?" ,(coded "o~" #xFB00) ,(coded "o~" #xFB00)) ("of??" ,(coded "o~" #xFB00))
               ("kiwis*" ,(coded "kiwi~" #xDF) ,(coded "kiwi~" #xDF)) ("i*" ,(coded "~" #xFB01) ,(coded "~" #xFB01))
               ("(?:is)*o?" ,(coded "ii~" #xDF) ,(coded "i~" #xDF))
               ;; and where it may take nothing: all it can first, then such a character, and no way that is never tried
               ("\\w*|[a-z0-9]" ,(coded "~~zs" #xDF #x200B) ,(coded "~~zs" #xDF #x200B))
               ("(?:\\w*|[a-z0-9])k?" ,(coded "~~zs" #x153 #x200B) ,(coded "~~zs" #x153 #x200B))
               ("\\d*|\\w*" ,(coded "k~wi" #x200B)) ("(?:^|k)s*" ,(coded "k~s" #x200B))
               ("i*?" ,(coded "~" #xFB01))
               ;; a part taken twice, whose other way asks for the line's end: not once and no more
               ("(?:kiwi|$){2}" ,(coded "k~wi x" #x456)) ("(?:[a-z]|^){2}" ,(coded ".~a." #x430) ,(coded "~a" #x430))
               ("(?:s?){2}" ,(coded "x~x" #x455) ,(coded "~" #x455))
               ;; a word's edge is between what is seen: an invisible character makes none, nor hides one
               ("foo\\s+\\bbar" ,(coded "foo ~bar" #x200B) ,(coded "foo ~bar" #x200B))
               ("tui\\b" ,(coded "tui~s tui" #x200B)) ("\\bbar" ,(coded "foo~bar" #x200B))
               ("tui\\Bs" ,(coded "tui~s" #x200B) ,(coded "tui~s" #x200B))
               ("\\bk.wi\\b" ,(coded "~k~wi~" #x200B #x456 #x200B)))
        do (is equal wanted (look-alike-texts text pattern) "~a in ~a" pattern text)))

(define-test (look-alikes never-empty-way-of-a-repeat)
  ;; the way of a repeat that takes something: none where it cannot be told, nor for a great many parts
  (flet ((way (pattern) (tuatara.syntax::never-empty-tree (cl-ppcre:parse-string pattern) '())))
    (true (way "(?:k|s?){2}"))
    (false (way "(?:k|^){2}"))
    (true (way "(?:k?s?)*"))
    (false (way (apply #'concatenate 'string (loop repeat 17 collect "k?"))))))

(define-test (look-alikes found-behind-what-is-not-seen)
  ;; a part that takes any one character takes an invisible one by itself, and the letter after it by itself too: found
  (let ((texts (list (coded "~name,age" #xFEFF) (coded "Do~nau~dampf~schiff" #xAD #xAD #xAD)
                     ;; Persian, whose spelling has the zero-width non-joiner
                     (coded "می~خواهم کتاب~ها را بخوانم" #x200C #x200C)
                     ;; Arabic with its vowels and a mark of direction, Hindi with a joiner, Thai with
                     ;; a zero-width space
                     (coded "السَّلَامُ~ عَلَيْكُمْ" #x200F) (coded "क्~ष में लिखा" #x200D) (coded "สวัสดี~ครับ ผมชื่อ" #x200B)
                     (coded "ok ~~ yes" #x2714 #xFE0F))))
    (dolist (text texts)
      (dolist (pattern '("." "[^,]" "\\S" "[^q]" ".+?" ".+" "\\S+" "[^\\s,]+"))
        (is equal '() (look-alike-texts text pattern) "~a on ~a" pattern text))))
  ;; what no one match holds is listed all the same, and a disguised letter
  (loop for (pattern text . wanted)
          in `(("^." ,(coded "~name" #xFEFF) ,(coded "~n" #xFEFF)) ("a.{2}" ,(coded "ab~~c" #x200B #x200B)
                                                                    ,(coded "ab~~c" #x200B #x200B))
               ("k.wi" ,(coded "~ki~wi" #x200B #x200B) ,(coded "~ki~wi" #x200B #x200B))
               ("[^q]iwi" ,(coded "~k~wi" #x200B #x456) ,(coded "~k~wi" #x200B #x456)))
        do (is equal wanted (look-alike-texts text pattern) "~a on ~a" pattern text)))

(define-test (look-alikes nothing-seen-is-no-place)
  ;; marks and what draws nothing, taken by themselves, are no place; an odd space is one
  (loop for text in (list (coded "س~ ا" #x200F) (coded "السَّلَامُ~ عَلَيْكُمْ" #x200F) (coded "สวัสดี~ครับ" #x200B)
                          (coded "kiwi~" #x200B) (coded "e~~f" #x301 #x200B))
        do (dolist (pattern '("\\B." "\\b." ".\\b" "\\W\\b" "x?$" "\\s*$"))
             (false (find-if (lambda (place) (every (lambda (char) (or (tuatara.syntax::invisible-char-p char)
                                                                       (tuatara.syntax::mark-char-p char)))
                                                    place))
                             (look-alike-texts text pattern))
                    "~a on ~a" pattern text)))
  (is equal (list (coded "~" #xA0)) (look-alike-texts (coded "tui~moa" #xA0) " ")))

(define-test (look-alikes word-edge-in-a-long-row)
  ;; a row of what is not seen is gone through once, not again from each place in it
  (dolist (code '(#x200B #x301))
    (let ((row (make-string 20000 :initial-element (code-char code))))
      (multiple-value-bind (places total wider unsure joined cuts)
          (look-alikes-in (concatenate 'string "a" row (coded " k~wi" #x456)) "\\bkiwi\\b")
        (declare (ignore places wider unsure joined))
        (is = 1 total)
        (is eq nil cuts "a row of ~x" code))))
  ;; it is read on past either end of the window scanned: of 300 before a piece, and of more than a window after it
  (flet ((row (count) (make-string count :initial-element (code-char #x200B))))
    (let ((tuatara.syntax:*parallel-piece* 2) (tuatara.syntax::*look-alike-block* 1))
      (is equal '() (look-alikes-in (concatenate 'string "foo" (row 300) (coded "~ki" #x456)) "\\biki")))
    (is equal '((0 5)) (look-alikes-in (concatenate 'string (coded "k~wi" #x456) (row 400000) "s") "k.wi\\B"))))

(define-test (look-alikes word-edge-after-a-mark)
  ;; what stands behind the last character past ASCII is looked at too, wherever a piece of the text begins
  (let ((text (coded "x ye~ tui, tui" #x301)))
    (is equal '((6 7)) (look-alikes-in text "\\b\\s\\b"))
    (dolist (piece '(1 2 3 6))
      (let ((tuatara.syntax:*parallel-piece* piece) (tuatara.syntax::*look-alike-block* 1))
        (is equal '((6 7)) (look-alikes-in text "\\b\\s\\b") "in pieces of ~d" piece)))))

(define-test (look-alikes looked-at-inside-a-character)
  ;; what a lookahead asks for may be the first letter of a character for two; one that begins before it is counted
  (is equal '("e") (look-alike-texts (coded "e~ x" #xFB01) "e(?=[a-z])"))
  (is equal '("e") (look-alike-texts (coded "e~ x" #x153) "e(?=o)"))
  (is equal '() (look-alike-texts (coded "e~ x" #x153) "e(?=k)"))
  (is = 1 (nth-value 4 (look-alikes-in (coded "~ x" #xFB01) "f(?=i)")))
  ;; one that may ask for nothing holds inside such a character too
  (is equal (list (coded "~" #xFB01)) (look-alike-texts (coded "a~ x" #xFB01) "f(?= ?)")))

(define-test (look-alikes nothing-seen-past-the-end)
  ;; as the text a buffer is narrowed to ends: no place runs over it, and one that ends with it is whole
  (let ((text (coded "xx k~wi yy ki~" #x456 #x456)))
    (loop for (pattern end wanted) in '(("kiwi" 4 ()) ("kiwi" 7 ()) ("kiwi" 8 ((3 8))) ("ki?w?i?" 6 ((3 6)))
                                        ("ki$" 6 ((3 6))) ("ki$" 8 ()) ("ki(?=w)" 6 ()) ("ki(?=w)" 7 ((3 6))))
          do (is equal wanted (look-alikes-in text pattern :end end) "~a to ~d" pattern end))))

;; A pattern of some thousands of letters needs more stack or memory than there is: said in words, never Lisp's own.
(define-test (look-alikes pattern-too-long-said)
  ;; the longest taken fits in the stack of a job's thread, in letters that join or as groups in groups
  (flet ((tried (pattern)
           (sb-thread:join-thread
            (tuatara.runtime:make-guarded-thread
             (lambda ()
               (handler-case (progn (look-alikes-in "kiwi" pattern) :taken)
                 (tuatara.syntax:pattern-refused (e) (princ-to-string e))
                 (serious-condition (e) (type-of e))))
             :name "a long pattern")
            :default :died))
         (row (count char) (make-string count :initial-element char)))
    (is eq :taken (tried (row 300 #\s)))
    (is eq :taken (tried (row 3000 #\1)))
    (is eq :taken (tried (concatenate 'string (row 200 #\() "s" (row 200 #\)))))
    (is equal "too large: written out, it has more than 200,000 parts" (tried (row 4000 #\s)))
    (is equal "too long to look for what looks like it" (tried (row 4001 #\s))))
  ;; literal text is as long as it was typed, not as it is with its stars escaped
  (let ((stars (make-string 3000 :initial-element #\*)))
    (is = 0 (nth-value 1 (look-alikes-in "kiwi" stars :regex nil)))
    (is equal "too long to look for what looks like it"
        (handler-case (look-alikes-in "kiwi" (make-string 4001 :initial-element #\*) :regex nil)
          (tuatara.syntax:pattern-refused (e) (princ-to-string e))))
    (let* ((buffer (tuatara.buffer:make-buffer "kiwi" :text "kiwi")) (version (tuatara.buffer:buffer-version buffer)))
      (is = 0 (nth-value 1 (tuatara.defaults::look-for-look-alikes
                            buffer version 0 4 stars nil (tuatara.defaults::make-pattern-matcher stars :regex nil)))))))

(defun look-alikes-made-ready (pattern seconds)
  "Make PATTERN ready for its look-alikes on a thread of its own, asked to stop
after SECONDS: :MADE, :REFUSED, :STOPPED or, when it is still at it five seconds
after that, :DEAF; and how many seconds it took."
  (let* ((cancel (list nil)) (start (get-internal-real-time))
         (thread (tuatara.runtime:make-guarded-thread
                  (lambda ()
                    (or (tuatara.runtime:stoppable-work (cancel)
                          (handler-case (progn (tuatara.syntax:compile-look-alikes pattern t) :made)
                            (tuatara.syntax:pattern-refused () :refused)
                            (tuatara.runtime:job-stopped () :stopped)))
                        :stopped))
                  :name "an odd pattern")))
    (values (or (sb-thread:join-thread thread :timeout seconds :default nil)
                (progn (tuatara.runtime:stop-work cancel)
                       (sb-thread:join-thread thread :timeout 5 :default nil))
                (progn (sb-thread:terminate-thread thread) :deaf))
            (/ (- (get-internal-real-time) start) internal-time-units-per-second 1.0))))

(define-test (look-alikes odd-patterns-are-made-ready-or-stopped)
  (flet ((nested (depth open inside close)
           (format nil "~{~a~}~a~{~a~}" (make-list depth :initial-element open) inside
                   (make-list depth :initial-element close))))
    ;; each star in a star may cost twice as much
    (is eq :made (look-alikes-made-ready (nested 6 "(" "s" ")*") 20))
    (is eq :refused (look-alikes-made-ready (nested 40 "(" "s" ")*") 20))
    ;; one that would take all memory, and end the program, is refused
    (is eq :refused (look-alikes-made-ready (nested 20 "(?:s|" "f" ")*") 60))
    ;; one that would take minutes is left within a moment
    (is eq :stopped (look-alikes-made-ready (nested 1333 "" "" "\\w*") 1/2)))
  (let ((*random-state* (sb-ext:seed-random-state 20261228)))
    (labels ((one-of (&rest things) (elt things (random (length things))))
             (odd (depth)
               (if (zerop depth)
                   (one-of "s" "f" "i" "ss" "[a-z]" "\\w" "." "\\b" "s?" "f*")
                   (format nil (one-of "(~a)" "(?:~a|~a)" "(?:~a~a)" "~a(?=~a)" "(?:s?~a)" "(?>~a)" "(?:~a|$)")
                           (repeated (1- depth)) (repeated (random depth)))))
             (repeated (depth)
               (format nil "(?:~a)~a" (odd depth) (one-of "" "*" "+" "?" "{2}" "{0,3}" "{2,}" "*?"))))
      (loop repeat 40
            for pattern = (repeated (+ 2 (random 6)))
            do (multiple-value-bind (how seconds) (look-alikes-made-ready pattern 1/2)
                 (isnt eq :deaf how "~a" pattern)
                 ;; and asked half way
                 (when (eq how :made)
                   (isnt eq :deaf (look-alikes-made-ready pattern (/ seconds 2)) "~a, half way" pattern)))))))

(define-test (look-alikes long-row-of-letters-that-join)
  ;; each two s may be ß: past so many each is looked for by itself, and said; what one more costs does not grow
  (flet ((octets (count)
           (loop repeat 3
                 minimize (let ((before (sb-ext:get-bytes-consed)))
                            (tuatara.syntax:compile-look-alikes (make-string count :initial-element #\s) t)
                            (- (sb-ext:get-bytes-consed) before)))))
    (octets 8)
    (let ((few (octets 150)) (many (octets 300)))
      (true (< (/ (- many few) 150) 1000000) "~d octets a letter" (floor (- many few) 150))))
  (let ((row (make-string 300 :initial-element #\s)))
    (is = 1 (nth-value 1 (look-alikes-in (substitute (code-char #x455) #\s row :start 150 :end 151) row)))
    (is = 1 (nth-value 1 (look-alikes-in (concatenate 'string (string (code-char #xDF)) (subseq row 2)) row)))
    (is = 1 (nth-value 4 (look-alikes-in (concatenate 'string (subseq row 2) (string (code-char #xDF))) row))))
  ;; in a short row, one place in eight is counted and not listed
  (let ((row (make-string 24 :initial-element #\s)))
    (is equal '(7 15)
        (loop for at from 0 to 22
              for text = (concatenate 'string (subseq row 0 at) (string (code-char #xDF)) (subseq row (+ at 2)))
              for (nil total nil nil joined) = (multiple-value-list (look-alikes-in text row))
              do (true (plusp (+ total joined)) "ß at ~d" at)
              when (zerop total) collect at)))
  ;; asked to stop, it does before it is compiled
  (let ((tuatara.runtime::*work-cancel* (list t)))
    (fail (tuatara.syntax:compile-look-alikes "kiwi" t) 'tuatara.runtime:job-stopped)))

(define-test (look-alikes what-is-taken-as-written-is-said)
  (flet ((said (pattern)
           (tuatara.syntax:look-alike-pattern-as-written (nth-value 2 (look-alikes-in "x" pattern)))))
    (loop for (pattern words) in '(("(k)iwi\\1" "a back-reference") ("(?<=k)iwi" "a lookbehind or a negative lookahead")
                                   ("kiwi(?!s)" "a lookbehind or a negative lookahead")
                                   ("kiwi [[:ipv4:]]" "the named pattern [[:ipv4:]]")
                                   ("\\p{Lu}iwi" "the letters like those of a property (\\p{…})"))
          do (true (member words (said pattern) :test #'string=) "~a says ~s" pattern (said pattern)))
    ;; a named pattern by its name, not by the lookarounds it is made of
    (is equal '("the named pattern [[:email:]]") (said "[[:email:]]"))
    (is equal '() (said "ki+w[ia] \\d\\s(tree|nest)$"))))

(define-test (look-alikes counted-characters-are-those-seen)
  ;; a dot, a set turned round or a class counts one character seen, with what is invisible before it and the marks
  ;; after; a row of invisible ones by itself too, as the pattern takes one
  (loop for (pattern text)
          in `(("k.wi" ,(coded "k~iwi" #xAD)) ("k.wi" ,(coded "ki~wi" #x301))
               ("k.wi" ,(coded "k~~~iwi" #x200B #xAD #xFE0F))
               ("^.{4}$" ,(coded "k~iwi" #xAD)) ("^[^,]{4}$" ,(coded "k~iwi" #x200B))
               ("^\\S{4},$" ,(coded "ki~wi," #x200B))
               ("^\\w{4}$" ,(coded "caf~~" #x65 #x301)) ("^[^x][^y]wi$" ,(coded "k~i~wi" #xAD #xAD))
               ("^.{2,3}w$" ,(coded "k~~i~w" #xAD #xAD #x200B)) ("^\\D{4,}$" ,(coded "k~i~w" #xAD #xAD) t)
               ("^k.{2}i$" ,(coded "k~w~i" #x456 #xAD)) ("k.wi" ,(coded "k~~wi" #xAD #x200B))
               ("(?s)^k.w$" ,(coded "k~iw" #xAD)) ("^\\P{Lu}iwi$" ,(coded "k~iwi" #xAD)))
        for text-of = (remove #\Newline text)
        do (let ((matcher (tuatara.defaults::make-pattern-matcher pattern :regex t))
                 (rope (tuatara.text:string->rope text-of)))
             (is equal (if (tuatara.defaults::matcher-search rope matcher 0 (tuatara.text:rope-octet-length rope))
                           '()
                           (list text-of))
                 (look-alike-texts text-of pattern) "~a in ~s" pattern text-of)))
  ;; rows of them that no match ends after are gone through once for each place, not in every way there is
  (let ((text (apply #'concatenate 'string (loop repeat 3000 collect (coded "a~~~" #xAD #xAD #x200B))))
        (start (get-internal-real-time)))
    (dolist (pattern '(".*kiwi" ".{0,30}kiwi" "([^x]{2})+kiwi" "\\S+ kiwi"))
      (is equal '() (look-alikes-in text pattern) "~a" pattern))
    (true (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 20))))

(define-test (look-alikes all-that-draws-nothing-is-passed-over)
  ;; every character Unicode has a program draw nothing for, and none taken for a mark too
  (loop for code from #x80 below #xE1000
        for char = (code-char code)
        when (and (sb-unicode:default-ignorable-p char) (not (find char tuatara.syntax::*look-alike-spaces*))
                  (not (tuatara.syntax::invisible-char-p char))
                  ;; signs before a number and those that join hieroglyphs are drawn, whatever SBCL has
                  (not (tuatara.runtime:in-ranges-p code '((#x600 . #x605) (#x890 . #x891) (#x8E2 . #x8E2)
                                                           (#x110BD . #x110CD) (#x13430 . #x1343F)))))
          collect code into missed
        finally (is equal '() missed))
  (dolist (code '(#x34F #xFE00 #xFE0F #xE0100 #xE01EF #x180B #x180D #x2065 #x1BCA0))
    (is equal (list (coded "k~iwi" code)) (look-alike-texts (coded "a k~iwi b" code) "kiwi") "~x" code)
    (false (tuatara.runtime:in-ranges-p code (tuatara.syntax::mark-ranges)) "~x" code)))

(define-test (look-alikes letters-for-digits-beside-digits)
  (dolist (pattern '("[0-9]{4}" "\\d{4}" "[[:digit:]]{4}" "2026"))
    (dolist (year (list (coded "2~26" #x43E) (coded "2~2~" #x3BF #x431) (coded "2~26" #xFF10) (coded "2~26" #x1D7CE)))
      (is equal (list year) (look-alike-texts (format nil "in ~a, 2026" year) pattern) "~a for ~a" year pattern)))
  (is equal (list (coded "2026-~~" #x41E #x417)) (look-alike-texts (coded "on 2026-~~ or" #x41E #x417) "\\d{4}-\\d\\d"))
  ;; the words of a Russian text are no numbers
  (let ((russian (coded "~~~ ~ ~~~" #x43E #x431 #x43E #x43E #x437 #x43E #x431)))
    (dolist (pattern '("[0-9]+" "\\d\\d" "[0-9]{3}")) (is equal '() (look-alike-texts russian pattern) "~a" pattern)))
  ;; what looks like it for another reason is listed though a digit might stand before it
  (is equal (list (coded "k~wi" #x456)) (look-alike-texts (coded "~ k~wi" #x43E #x456) "(\\d )?kiwi")))

(define-test (look-alikes one-character-for-two-letters)
  (loop for (pattern text) in `(("file" ,(coded "~le" #xFB01)) ("office" ,(coded "o~ce" #xFB03))
                                ("office" ,(coded "of~ce" #xFB01))
                                ("office" ,(coded "o~ice" #xFB00))
                                ("strasse" ,(coded "stra~e" #xDF)) (,(coded "stra~e" #xDF) "strasse")
                                ("oeuvre" ,(coded "~uvre" #x153)) ("aeon" ,(coded "~on" #xE6))
                                (,(coded "~le" #xFB01) "file")
                                ("wait\\.\\.\\." ,(coded "wait~" #x2026)) ("strasse" ,(coded "stra~e" #x3B2))
                                ("[a-z]+ file" ,(coded "a~x ~le" #xFB02 #xFB01))
                                ("^s+$" ,(coded "s~" #xDF)))
        do (is equal (list text) (look-alike-texts (format nil "~a~%" text) pattern) "~a for ~a" text pattern))
  (is equal '(#xFB01) (map 'list #'char-code
                           (tuatara.syntax:look-alike-differences (nth-value 2 (look-alikes-in "" "a file"))
                                                                  (coded "a ~le" #xFB01) "a file"))))

(define-test (look-alikes matches-cut-inside-a-character)
  ;; the place is listed with the whole of the character the match begins or ends in
  (loop for (pattern text . wanted)
          in `(("if" ,(coded "di~er" #xFB00) ,(coded "i~" #xFB00)) ("ef" ,(coded "e~ect" #xFB00) ,(coded "e~" #xFB00))
               ("ile" ,(coded "a ~le" #xFB01) ,(coded "~le" #xFB01)) ("se" ,(coded "stra~e" #xDF) ,(coded "~e" #xDF))
               ("\\.x" ,(coded "~x" #x2026) ,(coded "~x" #x2026))
               ("ifl" ,(coded "~~" #xFB01 #xFB02) ,(coded "~~" #xFB01 #xFB02))
               ("i" ,(coded "~" #xFB01) ,(coded "~" #xFB01)) ("E" ,(coded "~" #x2121) ,(coded "~" #x2121))
               ("(d|i)le" ,(coded "~le" #xFB01) ,(coded "~le" #xFB01))
               ("x?[hi]le" ,(coded "~le" #xFB01) ,(coded "~le" #xFB01))
               ("ILE" ,(coded "~le ~LE" #xFB01 #x132) ) ("s{1}e" ,(coded "~e" #xDF) ,(coded "~e" #xDF))
               ("i~f" ,(coded "i~~" #xAD #xFB00) ,(coded "i~~" #xAD #xFB00))
               ;; found by the search, or no match there: a word's start is not inside a character
               ("[^x]le" ,(coded "~le" #xFB01)) ("\\bile" ,(coded "~le" #xFB01)) ("^ile" ,(coded "~le" #xFB01)))
        for pattern-of = (substitute (code-char #xAD) #\~ pattern)
        do (is equal wanted (look-alike-texts text pattern-of) "~a in ~a" pattern text))
  (flet ((differ (pattern text)
           (map 'list #'char-code (tuatara.syntax:look-alike-differences (nth-value 2 (look-alikes-in "" pattern))
                                                                         text pattern))))
    (is equal '(#xFB01) (differ "ile" (coded "~le" #xFB01)))
    (is equal '(#xFB00) (differ "if" (coded "i~" #xFB00)))))

(define-test (look-alikes characters-for-two-letters-counted)
  ;; those a pattern does not look for in every place are said only where the text has them, and how many
  (loop for (pattern text count) in `(("f[a-z]le" "a file" 0) ("f[a-z]le" ,(coded "a ~le ~x" #xFB01 #xFB01) 2)
                                      ("[a-z]+ tree" ,(coded "stra~e" #xDF) 0) ("kiwi" ,(coded "a ~le" #xFB01) 0))
        do (is = count (nth-value 4 (look-alikes-in text pattern)) "~a in ~a" pattern text))
  (false (search "two letters" (look-alikes-listed "M-s l f [ a - z ] l e RET" (coded "f~le file" #x456))))
  (true (search "1 character for two letters" (or (look-alikes-listed "M-s l f [ a - z ] l e RET"
                                                                      (coded "f~le ~le" #x456 #xFB01))
                                                  ""))))

(define-test (look-alikes stuck-line-passed-over-and-said)
  ;; [0-9]+x tries a long row of letters drawn like digits from each of them: given up in time, the lines beside it not
  (let* ((row (make-string 20000 :initial-element (code-char #x43E))) (kiwi (coded "k~wi" #x456))
         (text (format nil "~a~%a~%~a~%b ~a~%" kiwi row kiwi)) (pattern "[0-9]+x|kiwi"))
    (dolist (threads '(1 3))
      (let ((tuatara.syntax::*look-alike-seconds* 1/4))
        (multiple-value-bind (places total wider unsure joined cuts) (look-alikes-in text pattern :threads threads)
          (declare (ignore wider unsure joined))
          (is = 2 total)
          (is equal (tuatara.text:string-octet-length (format nil "~a~%a~%~a~%b " kiwi row))
              (first (second places)))
          (is equal (list (tuatara.text:string-octet-length (format nil "~a~%a~%" kiwi))) cuts))))
    ;; a row that ends nowhere, in parts; asked to stop meanwhile, it does
    (let ((start (get-internal-real-time)))
      (flet ((seconds () (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
        (is eq :stopped (nth-value 1 (tuatara.syntax:look-alike-places
                                      (tuatara.text:string->rope (concatenate 'string row row))
                                      (tuatara.syntax:compile-look-alikes "[0-9]+x" t) (constantly '())
                                      :stop (lambda () (> (seconds) 1/2)))))
        (true (< (seconds) 5) "~,1f s" (seconds))))
    (let ((tuatara.syntax::*look-alike-seconds* 1/4))
      (true (search "1 stretch where the pattern takes too long, the first on line 3"
                    (or (look-alikes-listed "M-s l [ 0 - 9 ] + x | k i w i RET" text) ""))))))

(define-test (look-alikes nothing-is-silent)
  ;; a text a pattern matches, with one character changed in one way: the search finds something in it, it is listed,
  ;; or what is not looked for is said
  (let ((*random-state* (sb-ext:seed-random-state 20261227)) (silent '()) (tried 0) (listed 0))
    (labels ((pick (list) (nth (random (length list)) list))
             (changes (text i)
               ;; TEXT changed at I in each way there is, with words for the way
               (let* ((char (char text i)) (before (subseq text 0 i)) (after (subseq text (1+ i))))
                 (flet ((with (new) (concatenate 'string before (string new) after)))
                   (append
                    (list (cons "invisible"
                                (with (coerce (list (code-char (pick '(#xAD #x200B #xFE0F #x34F #x2060 #xE0101 #x180B)))
                                                    char)
                                              'string))))
                    (when (char= char #\Space)
                      (list (cons "space" (with (code-char (pick '(#xA0 #x2003 #x3000 #x2028 #x85)))))))
                    (let ((parts (tuatara.syntax::decomposed (string char))))
                      (when (> (length parts) 1) (list (cons "mark" (with parts)))))
                    (let ((others (remove-if (lambda (c) (< (char-code c) 128))
                                             (tuatara.syntax::look-alikes char nil))))
                      (when (and others (char/= char #\Space))
                        (list (cons (if (digit-char-p char) "digit" "letter") (with (pick others))))))
                    (loop for (one . plain) in tuatara.syntax::*joined-letters*
                          when (eql (mismatch plain text :start2 i) (length plain))
                            collect (cons "joined" (concatenate 'string before (string one)
                                                                (subseq text (+ i (length plain))))))))))
             (cut-changes (text matcher)
               ;; TEXT with its first letters, or its last, the end or the beginning of a character for more, where
               ;; MATCHER finds it with that character written in letters
               (flet ((cut (way one plain before after)
                        (and (found-p matcher (concatenate 'string before plain after))
                             (list (cons way (concatenate 'string before (string one) after))))))
                 (loop for (one . plain) in tuatara.syntax::*joined-letters*
                       for size = (length plain)
                       append (loop for i from 1 below size
                                    when (eql (mismatch plain text :start1 i) size)
                                      append (cut "begins inside" one plain "" (subseq text (- size i)))
                                    when (eql (mismatch plain text :end1 i :from-end t) 0)
                                      append (cut "ends inside" one plain (subseq text 0 (- (length text) i)) "")))))
             (found-p (matcher text)
               (tuatara.defaults::matcher-search (tuatara.text:string->rope text) matcher 0
                                                 (tuatara.text:string-octet-length text))))
      (loop for (pattern text)
              in `(("kiwi tree" "kiwi tree") ("a file" "a file") (,(coded "caf~ au" #xE9) ,(coded "caf~ au" #xE9))
                   ("k.wi" "kiwi") ("f.le" "file") ("^.{4}$" ,(coded "caf~" #xE9)) ("[^,]{4}," "file,")
                   ("\\d{4}-\\d\\d" "2026-03") ("[0-9]+ off" "360 off") ("[[:digit:]]{2}\\sx" "36 x")
                   ("\\S+@x" "tui@x") ("\\w{4} \\w+" ,(coded "caf~ tree" #xE9)) ("\\W\\w" " x") ("\\D\\d" "x3")
                   ("(kiwi|tui) nest" "tui nest") ("(ki)+wi" "kikiwi") ("(f)(i)le" "file")
                   ("files?" "files") ("ma[st]se" "masse")
                   ("[a-z]{4}" "file") ("[a-z]+ tree" "leaf tree") ("[^ ]+ [^ ]+" "kiwi tree") ("^kiwi$" "kiwi")
                   ("\\bkiwi\\b" "kiwi") ("(?i)KIWI \\d" "kiwi 6") ("(k)i\\1" "kik")
                   ("(?<=k)iwi" "kiwi") ("kiwi(?!s)" "kiwi")
                   ("kiwi(?= tree)" "kiwi tree")
                   ("[[:email:]]" "tui@kiwi.nz") ("\\p{Lu}iwi" "Kiwi") ("[à-ü]+x" ,(coded "~x" #xE9))
                   (".*kiwi" "a kiwi") ("(?>kiwi) t" "kiwi t") ("ki{1,3}wi" "kiiwi")
                   ("k?iwi" "kiwi") ("a\\.\\.\\.b" "a...b")
                   ("x(?:a|e)?e" "xae") ("k.*?wi tree" "kiwi tree"))
            for matcher = (tuatara.defaults::make-pattern-matcher pattern :regex t)
            for said = (tuatara.syntax:look-alike-pattern-as-written (nth-value 2 (look-alikes-in "" pattern)))
            do (true (found-p matcher text) "~a matches ~a" pattern text)
               (loop repeat (exact-rounds 4)
                     do (dotimes (i (1+ (length text)))
                          (loop for (way . changed)
                                  in (if (< i (length text)) (changes text i) (cut-changes text matcher))
                                do (incf tried)
                                   (cond ((look-alike-texts changed pattern) (incf listed))
                                         ((found-p matcher changed))
                                         ((or said (destructuring-bind (unsure joined cuts)
                                                       (nthcdr 3 (multiple-value-list (look-alikes-in changed pattern)))
                                                     (or (plusp unsure) (plusp joined) cuts))))
                                         (t (push (list pattern way (map 'list #'char-code changed)) silent)))))))
      (is equal '() silent "seed 20261227")
      (true (> listed (floor tried 3)) "~d of ~d listed" listed tried))))

(define-test (look-alikes differing-characters-named)
  (flet ((differ (pattern text &optional regex)
           (let ((wider (nth-value 2 (look-alikes-in text pattern :regex regex))))
             (map 'list #'char-code (tuatara.syntax:look-alike-differences wider text (and (not regex) pattern))))))
    (is equal '(#x456 #xA0) (differ "kiwi tree" (coded "k~w~~tree" #x456 #x456 #xA0)))
    (is equal '(#x456 #xA0) (differ "kiwi tree" (coded "k~w~~tree" #x456 #x456 #xA0) t))
    ;; a Latin i where the pattern has the Cyrillic one, and the other way round, in one place
    (is equal '(#x69 #x456) (differ (coded "k~wi" #x456) (coded "kiw~" #x456)))
    (is equal '(#x65 #x301) (differ (coded "caf~" #xE9) (coded "cafe~" #x301)))
    (is equal '(#xE9) (differ (coded "cafe~" #x301) (coded "caf~" #xE9)))
    (is equal '(#xAD) (differ "kiwi" (coded "ki~wi" #xAD)))
    (is equal '(#x456) (differ (coded "ki~wi" #xAD) (coded "k~~wi" #x456 #xAD)))
    ;; where the dot takes anything
    (is equal '(#x456) (differ "k.wi.*" (coded "kiw~ tree" #x456) t))))

(defparameter *look-alike-pieces*
  (list (list "kiwi tree" nil) (list "kiwi tree" nil)
        (list "tui nest " nil) (list (coded "~~~ " #x43B #x435 #x441) nil) (list (string #\Newline) nil)
        (list (coded "kiwi~tree" #xA0) t) (list (coded "k~wi tree" #x456) t) (list (coded "ki~~wi tree" #xAD #x200B) t)
        (list (coded "KIWI TR~E" #x415) t) (list (coded "~iwi~ tree" #xFF4B #x200D) t))
  "Pieces a text is put together of, each with whether it is a look-alike of kiwi tree.")

(define-test (look-alikes all-of-a-random-text-listed)
  ;; against where they were put, at pieces and blocks of a few octets and on several threads
  (let ((*random-state* (sb-ext:seed-random-state 20261226)))
    (dotimes (round (exact-rounds 40))
      (let ((wanted '()) (at 0) (parts '()))
        (dotimes (i (random 60))
          (destructuring-bind (piece other) (nth (random (length *look-alike-pieces*)) *look-alike-pieces*)
            (let ((octets (tuatara.text:string-octet-length piece)))
              (when other (push (list at (+ at octets)) wanted))
              (push piece parts)
              (push ";" parts)
              (incf at (1+ octets)))))
        (setf wanted (nreverse wanted))
        (let ((text (apply #'concatenate 'string (nreverse parts))))
          (loop for (piece block threads) in '((1000000 65536 1) (1 1 3) (7 3 2) (40 20 4))
                do (let ((tuatara.syntax:*parallel-piece* piece) (tuatara.syntax::*look-alike-block* block))
                     (dolist (pattern '("kiwi tree" "k[h-j]w[i] tre+"))
                       (multiple-value-bind (places total) (look-alikes-in text pattern :threads threads)
                         (is equal wanted places "round ~d of seed 20261226, ~a, pieces of ~d: ~s"
                             round pattern piece text)
                         (is = (length wanted) total))))))))))

(define-test (look-alikes few-kept-all-counted)
  (let* ((one (coded "k~wi~" #x456 10))
         (rope (tuatara.text:string->rope (apply #'concatenate 'string (loop repeat 500 collect one))))
         (tuatara.syntax:*parallel-piece* 100))
    (let ((wider (tuatara.syntax:compile-look-alikes "kiwi" t)))
      (multiple-value-bind (places total)
          (tuatara.syntax:look-alike-places rope wider (constantly '()) :most 7 :threads 3)
        (is = 500 total)
        (is equal (loop for i below 7 collect (list (* i 6) (+ (* i 6) 5) nil)) places))
      (is eq :stopped
          (nth-value 1 (tuatara.syntax:look-alike-places rope wider (constantly nil) :stop (constantly t)))))))

(define-test (look-alikes long-row-of-invisibles-read-once)
  ;; a hundred thousand zero-width spaces before, inside and after: each row gone through once
  (let* ((row (make-string 100000 :initial-element (code-char #x200B)))
         (text (concatenate 'string row "k" row "iwi" row "tui" (string #\Newline)))
         (start (get-internal-real-time)))
    (is = 1 (nth-value 1 (look-alikes-in text "kiwi")))
    (true (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 10)))
  ;; where the pattern finds each of them by itself too
  (let ((text (coded "a~b" #x200B)))
    (dolist (pattern '("." "[^,]"))
      (is equal '(() 0 () 0)
          (multiple-value-bind (places total pattern unsure joined cuts)
              (look-alikes-in (cl-ppcre:regex-replace-all (code-char #x200B) text
                                                          (make-string 100000 :initial-element (code-char #x200B)))
                              pattern)
            (declare (ignore pattern unsure))
            (list places total cuts joined))
          "~a" pattern))))

(define-test (look-alikes dot-star-in-pieces-as-in-one)
  ;; a pattern whose .* comes after a word's edge begins where the edge is, in one scan as in small pieces
  (let ((text (coded "s~~2kk1~~ sfk" #x200D #x200D #xAD #x200D)))
    (let ((whole (look-alikes-in text "\\b.*?\\w*")))
      (dolist (piece '(1 3 7 20))
        (let ((tuatara.syntax:*parallel-piece* piece) (tuatara.syntax::*look-alike-block* 1))
          (is equal whole (look-alikes-in text "\\b.*?\\w*") "in pieces of ~d" piece))))))

(define-test (look-alikes slow-matches-of-a-place-are-given-up)
  ;; the matches the search finds in one place, a few at a time, take no longer together than one try may
  (let* ((rope (tuatara.text:string->rope
                (concatenate 'string (make-string 20000 :initial-element (code-char #x200B)) "a")))
         (tuatara.syntax::*look-alike-seconds* 1/5))
    (true (nth-value 4 (tuatara.syntax:look-alike-places
                        rope (tuatara.syntax:compile-look-alikes "." t)
                        (lambda (start end)
                          (sleep 1/50)
                          (loop for at from start below (min end 60000) by 3
                                repeat tuatara.syntax::*matches-at-once* collect (cons at (+ at 3)))))))))

(define-test (look-alikes given-up-in-the-smallest-pieces)
  ;; pieces that begin and end between characters, all Cyrillic here: what is given up is never less than one
  (let* ((rope (tuatara.text:string->rope "е ѕк еііѕ ееік2а"))
         (tuatara.syntax::*look-alike-seconds* 1/50) (tuatara.syntax:*parallel-piece* 1)
         (late (+ (get-internal-real-time) (* 20 internal-time-units-per-second))))
    (multiple-value-bind (places total unsure joined cuts)
        (tuatara.syntax:look-alike-places rope (tuatara.syntax:compile-look-alikes "(?:\\w+|.*?)*?e{1,2}(?=\\s{2,}?)" t)
                                          (constantly '()) :stop (lambda () (> (get-internal-real-time) late)))
      (declare (ignore unsure joined))
      (is eq '() places)
      (isnt eq :stopped total)
      (true cuts))))

(define-test (look-alikes text-is-searched-once-for-all-places)
  ;; not again for each place the search finds itself, nor where a match has to hold a character past ASCII
  (flet ((asked (line pattern)
           ;; how often the matches of the pattern as written are asked for over 3000 of LINE
           (let* ((rope (tuatara.text:string->rope (apply #'concatenate 'string (loop repeat 3000 collect line))))
                  (matcher (tuatara.defaults::make-pattern-matcher pattern :regex t))
                  (find (tuatara.defaults::matcher-collector matcher rope (tuatara.text:rope-octet-length rope)))
                  (count 0))
             (tuatara.syntax:look-alike-places rope (tuatara.syntax:compile-look-alikes pattern t)
                                               (lambda (start end) (incf count) (funcall find start end)))
             count)))
    (true (< (asked (coded "the br~wn dog;~" #x43E 10) ".*dog") 40))
    (true (< (asked (coded "the br~wn dog;" #x43E) "[^;]*brown") 40)))
  (loop for (pattern skips) in `((,(coded "caf~" #xE9) :lines) (,(coded "к~но" #x438) :lines) ("kiwi" :lines)
                                 ("a\\sb" t) (,(coded "a~b" #xA0) nil) (,(coded "~?a" #xE9) nil))
        do (is eq skips (tuatara.syntax::look-alike-pattern-skips-ascii (tuatara.syntax:compile-look-alikes pattern t))
               "~a" pattern)))

(define-test (look-alikes no-group-holds-two-of-ascii)
  ;; what lines all of ASCII are passed over by
  (dolist (group tuatara.syntax::*look-alike-groups*)
    (true (<= (count-if (lambda (char) (< (char-code char) 128)) group) 1) "~a" group)))

(defun look-alikes-listed (keys text &key (width 140))
  "The text of the list of look-alikes after KEYS on TEXT, or NIL when none is
shown, the frontend and the editor."
  (let ((list (tuatara.buffer:find-buffer "*Look-alikes*")))
    (when list (tuatara.buffer:kill-buffer list)))
  (multiple-value-bind (f editor) (run-keys-in-turns (list keys "") :text text :width width :height 20)
    (let ((list (tuatara.buffer:find-buffer "*Look-alikes*")))
      (values (and list (tuatara.buffer:buffer-string list)) f editor))))

(define-test (look-alikes command-lists-and-goes-there)
  (let ((text (coded "kiwi tree~the k~wi~tree~kiwi tree~" 10 #x456 #xA0 10 10)))
    (dolist (keys '("M-s l k i w i SPC t r e e RET"
                    "M-x s e a r c h - l o o k - a l i k e s RET k i w i SPC t r e e RET"))
      (let ((list (look-alikes-listed keys text)))
        (true (search "1 place like kiwi tree that a search for it does not find, or finds only in part"
                      (or list ""))
              "~a" list)
        (true (search (coded "2: the k~wi" #x456) (or list "")))
        (true (search (coded "~ U+0456 CYRILLIC SMALL LETTER BYELORUSSIAN-UKRAINIAN I, U+00A0 NO-BREAK SPACE" #x456)
                      (or list ""))
              "~a" list)))
    ;; RET on it goes there; nothing is changed
    (multiple-value-bind (list f editor) (look-alikes-listed "M-s l k i w i SPC t r e e RET RET" text)
      (declare (ignore list f))
      (is string= text (session-text editor))
      (let ((window (tuatara.command:editor-window editor)))
        (is string= "*scratch*" (tuatara.buffer:buffer-name (tuatara.display:window-buffer window)))
        (is = 14 (tuatara.buffer:buffer-point (tuatara.display:window-buffer window))))))
  ;; none: said, with what was not looked for
  (multiple-value-bind (list f) (look-alikes-listed "M-s l ( k ) i w i \\ 1 RET" (lines-text "kiwik"))
    (false list)
    (true (tuatara.frontend.fake:fake-frame-showing f "Nothing looks like (k)iwi\\1"))
    (true (tuatara.frontend.fake:fake-frame-showing f "Look-alikes left out: a back-reference"))))

(define-test (look-alikes found-in-part-is-said)
  ;; the letters after a Cyrillic one are found by themselves
  (let ((list (look-alikes-listed "M-s l [ a - z ] + SPC t r e e RET"
                                  (coded "~k tree~k~wi tree~~~ tree~" #x456 10 #x456 10 #x456 #x456 10))))
    (is = 2 (cl-ppcre:count-matches "found in part" (or list "")) "~a" list)))
