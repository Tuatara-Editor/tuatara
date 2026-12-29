;;;; test/sums-report.lisp --- The report of files summed: its text, filed and shown.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test sums-report
  :description "The report of files summed or verified: who summed what, when and with what, then every file with its
sums before and after, the gravest first, however many there are; filed in a new read-only file, or told not to be.")

(defparameter *report-outcomes*
  '((:changed "~:d CHANGED" "CHANGED: the sum is not the one kept" "CHANGED")
    (:missing "~:d MISSING" "MISSING: a sum is kept, and the file is not there" "MISSING")
    (:same "~:d the same" "The same" "Same" "Nothing to do."))
  "Outcomes for the tests of reports.")

(defun sum-of-one (char)
  "A made-up SHA-256 sum of CHAR alone."
  (make-string 64 :initial-element char))

(defun made-sum (sum &key (digest :sha256) (size 3) (changed 0) (made 0) (maker "a maker"))
  "What FILE-SUM gives a report, of a made-up file of SIZE octets last CHANGED then, in nanoseconds."
  (tuatara.defaults::make-made-sum digest sum maker made size
                                   (tuatara.io:make-stamp 1 1 size changed 1 #o100600 0 0)))

(defun report-of-three (&rest finish)
  "A report of one file the same, one changed and one missing, told in another order, ended with FINISH."
  (let ((report (tuatara:make-sums-report "Verified" *report-outcomes*))
        (then (encode-universal-time 0 0 12 1 12 2026 0)))
    (tuatara:tell-sums-report report :same "a.jpg" :before (list (list :sha256 (sum-of-one #\a) then))
                                                   :after (made-sum (sum-of-one #\a) :size 1234 :made then))
    (tuatara:tell-sums-report report :missing "c.jpg" :before (list (list :sha256 (sum-of-one #\c) then))
                                                      :after "none: the file is not there")
    (tuatara:tell-sums-report report :changed "b.jpg" :before (list (list :md5 (sum-of-one #\1) nil))
                                                      :after (made-sum (sum-of-one #\2) :digest :md5 :size 5 :made then)
                                                      :notes '("its size was 4 octets, and is 5"))
    (apply #'tuatara:finish-sums-report report finish)))

(defun report-text (report)
  "The whole text of REPORT."
  (tuatara.text:rope-string (tuatara.defaults::sums-report-text report)))

(define-test (sums-report stands-alone)
  ;; who, where, when and with what; the gravest first; both sums one under the other; how many at the end
  (let* ((text (report-text (report-of-three :facts '("Directory: /srv/x/"))))
         (lines (uiop:split-string text :separator '(#\Newline))))
    (flet ((at (what) (or (search what text) (error "~s is not in the report:~%~a" what text))))
      (true (< (at "Result:    1 CHANGED, 1 MISSING, 1 the same") (at "Begun:") (at "Ended:") (at "By:")
               (at "Made with: Tuatara ") (at "Directory: /srv/x/") (at "Name: b.jpg") (at "Name: c.jpg")
               (at (format nil "The same (1)~%Nothing to do.~%"))
               (at "Name: a.jpg") (at "End of the report: 3 files.")))
      (true (search (machine-instance) text))
      (at (format nil "~%Directories were listed, and files looked for by name, one after another: a~%~
                       file that came after that is not in this report, or is told as not found.~%"))
      (at (format nil "  Size:         1,234 octets~%  Last changed: 1970-01-0"))
      (at "  Note:         its size was 4 octets, and is 5")
      (at "  After:        none: the file is not there"))
    (let ((before (find-if (lambda (line) (search (sum-of-one #\1) line)) lines))
          (after (find-if (lambda (line) (search (sum-of-one #\2) line)) lines)))
      (true (search "  Before:" before))
      (true (search "(MD5)" before))
      (true (search "(MD5, 20" after))
      (is = (search (sum-of-one #\1) before) (search (sum-of-one #\2) after))
      (is = 1 (- (position after lines) (position before lines))))))

(define-test (sums-report line-of-its-own)
  ;; nothing a name, a note, a fact or a trouble holds begins a line
  (let* ((forged (format nil "x~%Name: forged~c~%  Result:       Same~a" #\Return (code-char #x2028)))
         (report (tuatara:make-sums-report forged *report-outcomes*)))
    (tuatara:tell-sums-report report :same forged :before forged :after forged :notes (list forged))
    (tuatara:finish-sums-report report :ending forged :facts (list forged))
    (let ((lines (uiop:split-string (report-text report) :separator (list #\Newline #\Return (code-char #x2028)))))
      (is = 0 (count "Name: forged" lines :test (lambda (a line) (uiop:string-prefix-p a line))))
      (is = 1 (count "Name:" lines :test (lambda (a line) (uiop:string-prefix-p a line))))
      (is = 1 (count "  Result:" lines :test (lambda (a line) (uiop:string-prefix-p a line)))))))

(define-test (sums-report filed)
  ;; in a new file, read-only, what the report's text is; never over a file; not through a link, nor where there is
  ;; nothing: the report is there all the same and says that it is not filed
  (with-test-directory (dir)
    (let* ((native (tuatara.io:native dir)) (path (concatenate 'string native "report.txt"))
           (first (report-of-three :directory native :name "report.txt"))
           (second (report-of-three :directory native :name "report.txt" :ending "Stopped")))
      (is string= path (tuatara:sums-report-path first))
      (is = #o400 (logand #o777 (tuatara.io:stamp-mode (tuatara.io:path-stamp path))))
      (is string= (file-text path) (report-text first))
      (is string= (program-sum path) (tuatara:sums-report-sha256 first))
      (false (tuatara:sums-report-sha256 (report-of-three)))
      (is string= (concatenate 'string native "report (2).txt") (tuatara:sums-report-path second))
      (true (search "Result:    NOT FINISHED, 1 CHANGED" (file-text (tuatara:sums-report-path second))))
      (sb-posix:symlink native (concatenate 'string native "link"))
      (dolist (place '("link/" "none/"))
        (let ((report (report-of-three :directory (concatenate 'string native place) :name "other.txt")))
          (false (tuatara:sums-report-path report))
          (true (stringp (tuatara:sums-report-trouble report)))
          (true (search "NOT FILED: " (report-text report)))
          (true (search "Name: b.jpg" (report-text report)))))
      (is equal '("link" "report (2).txt" "report.txt") (sort (directory-names dir) #'string<)))))

(define-test (sums-report of-many)
  ;; far more than is held in memory: every file is told, in order, from the scratch files, filed or not
  (with-test-directory (dir)
    (let ((tuatara.defaults::*spool-held-octets* 1000) (tuatara.defaults::*report-in-memory* 5000))
      (dolist (directory (list nil (tuatara.io:native dir)))
        (let ((report (tuatara:make-sums-report "Many" *report-outcomes*)))
          (dotimes (i 3000)
            (tuatara:tell-sums-report report (if (evenp i) :same :missing) (format nil "file-~4,'0d" i)))
          (true (< (length (tuatara.defaults::spool-held (tuatara.defaults::report-group-told
                                                          (third (tuatara.defaults::sums-report-groups report)))))
                   100))
          (let* ((text (report-text (tuatara:finish-sums-report report :directory directory :name "many.txt")))
                 (names (loop for line in (uiop:split-string text :separator '(#\Newline))
                              when (uiop:string-prefix-p "Name: file-" line)
                                collect (parse-integer line :start 11))))
            (is equal (append (loop for i from 1 below 3000 by 2 collect i)
                              (loop for i from 0 below 3000 by 2 collect i))
                names)
            (true (search "End of the report: 3,000 files." text))))))))

(define-test (sums-report with-no-room)
  ;; the disk takes nothing: those there was no room for are counted, and it is said
  (let ((tuatara.defaults::*spool-held-octets* 1000) (report (tuatara:make-sums-report "Full" *report-outcomes*)))
    (sb-int:encapsulate 'tuatara.io:open-scratch-file 'full
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (error 'tuatara.io:file-system-error :operation "write" :path "x"
                                                               :reason "the drive is full")))
    (unwind-protect
         (progn (dotimes (i 100) (tuatara:tell-sums-report report :same (format nil "file-~d" i)))
                (tuatara:finish-sums-report report))
      (sb-int:unencapsulate 'tuatara.io:open-scratch-file 'full))
    (is = 100 (tuatara:sums-report-count report :same))
    (true (search "End of the report: 100 files, 100 of them not named." (report-text report)))
    (true (search "and 100 more, not named" (report-text report)))))

(defun exactly-told (text)
  "The names TEXT, a report, gives in the lines that begin with Exactly, each read back from its quotes, as octets."
  (loop for line in (uiop:split-string text :separator '(#\Newline))
        when (uiop:string-prefix-p "  Exactly:      " line)
          collect (loop with quoted = (subseq line 17 (1- (length line)))
                        with i = 0
                        while (< i (length quoted))
                        append (let ((next (and (char= #\\ (char quoted i)) (char quoted (1+ i)))))
                                 (case next
                                   ((nil) (incf i) (coerce (tuatara.text:string-octets (string (char quoted (1- i))))
                                                           'list))
                                   (#\x (incf i 4) (list (parse-integer quoted :start (- i 2) :end i :radix 16)))
                                   (t (incf i 2) (list (ecase next (#\\ 92) (#\n 10) (#\r 13)))))))))

(define-test (sums-report names-told-apart)
  ;; two names that would be written alike each stand by themselves: one that does not show as it is, is given exactly,
  ;; and can be read back; the report is UTF-8, whatever octets a name holds; a name that shows as it is stands alone
  (let ((pairs (list (cons (format nil "a~%b") "a^Jb") (cons (format nil "x~cy" (code-char #x202E)) "x<202E>y")
                     (cons "end " "end") (cons " start" "start") (cons (format nil "r~c" (code-char #xDCFF)) "r\\xff")
                     (cons (format nil "n~cb" (code-char #xA0)) "n b") (cons (format nil "e~c" (code-char #x301)) "é")
                     (cons (format nil "back\\slash~cr" #\Return) "back\\slash^Mr"))))
    (loop for (odd . plain) in pairs
          do (let* ((report (tuatara:make-sums-report "Names" *report-outcomes*)))
               (dolist (name (list odd plain)) (tuatara:tell-sums-report report :same name))
               (let* ((octets (tuatara.text:rope-octets (tuatara.defaults::sums-report-text
                                                         (tuatara:finish-sums-report report))))
                      (text (tuatara.text:octets-string octets)))
                 (is equal (list (coerce (tuatara.text:string-octets odd) 'list)) (exactly-told text) "~s" odd)
                 (true (search (format nil "~%Name: ~a~%  Result:" plain) text) "~s" plain)
                 (false (find-if (lambda (char) (<= #xDC80 (char-code char) #xDCFF)) text) "~s: UTF-8" odd)
                 (true (search "A line that begins with Exactly" text))))))
  (false (search "Exactly" (report-text (report-of-three))))
  ;; in the title, a fact and a note too
  (let ((report (tuatara:make-sums-report (format nil "of a~%b") *report-outcomes*)))
    (tuatara:tell-sums-report report :same "x" :notes (list (format nil "now a~%c")))
    (is = 3 (length (exactly-told (report-text (tuatara:finish-sums-report
                                                report :facts (list (format nil "Directory: /d~%/")))))))))

(define-test (sums-report letters-of-two-scripts)
  ;; a letter of another script in a Latin word is told by its octets; words each of one script, and those of scripts
  ;; that are written together, are left as they are
  (flet ((exactly (&rest parts)
           (tuatara.defaults::exact-words
            (format nil "~{~a~}" (mapcar (lambda (part) (if (integerp part) (code-char part) part)) parts)))))
    (is equal "\"k\\xd0\\xb5a.jpg\"" (exactly "k" #x435 "a.jpg") "a Cyrillic letter in a Latin word")
    (is equal "\"\\xce\\xbfk 1\"" (exactly #x3BF "k 1") "a Greek one that begins it")
    (is equal (format nil "\"~cx \\xd0\\xb0b\"" (code-char #xE9)) (exactly #xE9 "x " #x430 "b") "only in its word")
    (is equal "\"\\xd0\\xb0\\xce\\xbf\"" (exactly #x430 #x3BF) "two scripts, neither Latin")
    (is equal "\"a\\xcc\\x81\\xd0\\xb0\"" (exactly "a" #x301 #x430) "a mark does not part a word")
    (is eq nil (exactly #x43E #x442 #x447 #x451 #x442 " 2026_report.pdf") "a Cyrillic word and a Latin one")
    (is eq nil (exactly #x430 #x435) "a word all Cyrillic")
    (is eq nil (exactly "A" #x7248 #x3042 #x30A2) "Latin with Chinese and Japanese")
    (is eq nil (exactly "caf" #xE9 #xB5 "m") "accents and signs")))

(define-test (sums-report outcome-it-has-not)
  ;; refused in words that name it and those the report takes; nothing is counted
  (let ((report (tuatara:make-sums-report "Verified" *report-outcomes*)))
    (dolist (ask (list (lambda () (tuatara:tell-sums-report report :gone "x"))
                       (lambda () (tuatara:sums-report-count report :gone))))
      (is equal "the report Verified has no outcome :GONE: it takes :CHANGED, :MISSING, :SAME"
          (handler-case (progn (funcall ask) nil)
            (tuatara:refusal (condition) (princ-to-string condition)))))
    (is = 0 (tuatara.defaults::sums-report-told report))))

(define-test (sums-report state-of-the-file-summed)
  ;; size and time come with the sum; of two sums with the file changed between them, both states are told
  (let ((report (tuatara:make-sums-report "Two" *report-outcomes*)) (day (* 86400 1000000000)))
    (tuatara:tell-sums-report report :same "log" :after (list (made-sum (sum-of-one #\1) :size 1 :changed (* 9 day))
                                                              (made-sum (sum-of-one #\2) :digest :md5 :size 2000
                                                                                          :changed (* 40 day))))
    (tuatara:tell-sums-report report :missing "gone" :before "none kept")
    (let ((text (report-text (tuatara:finish-sums-report report))))
      (true (search (format nil "  Size:         1 octet~%  Last changed: 1970-01-") text))
      (true (search "  Note:         changed before its MD5 was made: 2,000 octets, last changed 1970-02-" text))
      (is = 1 (cl-ppcre:count-matches "  Size:" text)))))

(define-test (sums-report told-of-as-many-as-there-were)
  ;; fewer told of than there were is said, and the report is not finished; as many is not remarked on
  (let ((text (report-text (report-of-three :expected 5))))
    (true (search "Result:    NOT FINISHED, 1 CHANGED" text))
    (true (search "NOT FINISHED. There were 5 to tell of, and 3 are told of here" text)))
  (true (search "NOT FINISHED. Stopped. There were 4 to tell of, and 3 are"
                (report-text (report-of-three :expected 4 :ending "Stopped"))))
  (false (search "NOT FINISHED" (report-text (report-of-three :expected 3)))))

;; Regression: a run that ended before any file was told of said that there was none.
(define-test (sums-report none-told-of)
  ;; no file found is said only by work that ended done with none to tell of
  (flet ((words (&rest finish)
           (let ((report (tuatara:make-sums-report "None" *report-outcomes*)))
             (when finish (apply #'tuatara:finish-sums-report report (rest finish)))
             (tuatara:sums-report-words report))))
    (is string= "no file found" (words t))
    (is string= "no file found" (words t :expected 0))
    (is string= "no file was looked at" (words) "before its end")
    (is string= "no file was looked at" (words t :ending "Stopped"))
    (is string= "no file was looked at" (words t :expected 3)))
  (true (search (format nil "Result:    NOT FINISHED, no file was looked at~%")
                (report-text (tuatara:finish-sums-report (tuatara:make-sums-report "None" *report-outcomes*)
                                                         :ending "Stopped")))))

(define-test (sums-report clock-set-back)
  ;; a clock set back while the work went on is said, and one that was not is not
  (let ((report (tuatara:make-sums-report "Clock" *report-outcomes*)))
    (incf (tuatara.defaults::sums-report-began report) 3600)
    (true (search "THE CLOCK WAS SET BACK" (report-text (tuatara:finish-sums-report report)))))
  (false (search "THE CLOCK" (report-text (report-of-three)))))

(define-test (sums-report made-with)
  ;; the head names what made the sums told of: the library, or the program of each digest; nothing when none was made
  (with-test-directory (dir)
    (let ((path (tuatara.io:native (put-file (merge-pathnames "f" dir) "x"))))
      (flet ((made-with (&rest digests)
               (let ((report (tuatara:make-sums-report "Made" *report-outcomes*)))
                 (dolist (digest digests)
                   (tuatara:tell-sums-report report :same "f" :after (nth-value 2 (tuatara:file-sum path digest))))
                 (find-if (lambda (line) (uiop:string-prefix-p "Made with:" line))
                          (uiop:split-string (report-text (tuatara:finish-sums-report report))
                                             :separator '(#\Newline))))))
        (let ((tuatara.defaults::*hash-library* nil))
          (true (uiop:string-suffix-p (made-with :md5 :sha1 :md5)
                                      ", the sums by the program md5sum and the program sha1sum"))
          ;; filed and summed with no library too
          (let ((report (report-of-three :directory (tuatara.io:native dir) :name "r.txt")))
            (is string= (program-sum (tuatara:sums-report-path report)) (tuatara:sums-report-sha256 report))))
        (true (uiop:string-suffix-p (made-with) (tuatara:version-line)))
        (when (tuatara.defaults::hash-library-p)
          (true (search "the sums by OpenSSL's library" (made-with :md5))))))))

(define-test (sums-report another-file-in-its-place)
  ;; what is shown as the report filed is what was written, never another file put there
  (with-test-directory (dir)
    (let ((path (tuatara:sums-report-path (report-of-three :directory (tuatara.io:native dir) :name "r.txt"))))
      (fail (tuatara.defaults::filed-report-text path 10 (sum-of-one #\0)) 'tuatara:refusal))))
