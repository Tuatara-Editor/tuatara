;;;; test/rope.lisp --- Property tests for the rope against a naive string model.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

;;; The oracle: plain strings, with byte-offset tables computed from code points.

(defun utf8-length (char)
  "Number of UTF-8 octets CHAR occupies."
  (let ((c (char-code char)))
    (cond ((< c #x80) 1) ((< c #x800) 2) ((< c #x10000) 3) (t 4))))

(defun byte-offsets (string)
  "Vector of length (1+ (length STRING)): the UTF-8 byte offset of each character index."
  (let ((v (make-array (1+ (length string)) :element-type 'fixnum)) (b 0))
    (setf (aref v 0) 0)
    (loop for i from 0 below (length string)
          do (incf b (utf8-length (char string i))) (setf (aref v (1+ i)) b))
    v))

(defun utf16-offsets (string)
  "Vector of length (1+ (length STRING)): the UTF-16 offset of each character index."
  (let ((v (make-array (1+ (length string)) :element-type 'fixnum)) (u 0))
    (setf (aref v 0) 0)
    (loop for i from 0 below (length string)
          do (incf u (if (>= (char-code (char string i)) #x10000) 2 1)) (setf (aref v (1+ i)) u))
    v))

(defun string-utf16 (string) "UTF-16 code units STRING occupies." (aref (utf16-offsets string) (length string)))
(defun string-line-end-p (string i)
  "True when character I of STRING ends a line: a newline, or a carriage return no newline follows."
  (let ((c (char string i)))
    (or (char= c #\Newline)
        (and (char= c #\Return) (not (and (< (1+ i) (length string)) (char= (char string (1+ i)) #\Newline)))))))
(defun string-lines (string &key (end (length string)))
  "Number of line ends in STRING before index END, as the whole of STRING has them."
  (loop for i from 0 below end count (string-line-end-p string i)))
(defun to-octets (string) "STRING as UTF-8 octets." (sb-ext:string-to-octets string :external-format :utf-8))

(defparameter *alphabet*
  (vector "a" "b" "c" "d" " " "x" "é" "ö" "€" "中" "😀" "🎉" (string #\Newline) (string #\Newline) (string #\Return))
  "Pieces random texts are built from: 1-, 2-, 3- and 4-octet characters, newlines
and carriage returns, alone and before newlines.")

(defun random-text (max-chars)
  "A random string of up to MAX-CHARS pieces from *ALPHABET*."
  (with-output-to-string (out)
    (loop repeat (random (1+ max-chars))
          do (write-string (aref *alphabet* (random (length *alphabet*))) out))))

(defun random-batch (string)
  "Return three values for a random batch of edits against STRING: the edits as
a simple-vector of tuatara.text:edit (byte offsets), the string after applying
them, and the fixnum vector of byte positions APPLY-EDITS should return."
  (let* ((len (length string))
         (offsets (byte-offsets string))
         (count (random (min 12 (1+ len))))
         (starts (sort (remove-duplicates (loop repeat count collect (random (1+ len)))) #'<))
         (edits '()) (pieces '()) (positions '())
         (pos 0) (delta 0))
    (loop for (start . rest) on starts
          do (let* ((limit (if rest (- (car rest) start) (- len start)))
                    (del (random (1+ (min 4 limit))))
                    (ins (if (zerop (random 3)) "" (random-text 4)))
                    (ins-octets (to-octets ins))
                    (start-byte (aref offsets start))
                    (end-byte (aref offsets (+ start del))))
               ;; one insert in two put in as a part of a longer vector, as undo and redo put theirs in
               (push (cond ((zerop (length ins-octets)) (tuatara.text:make-edit start-byte end-byte nil))
                           ((zerop (random 2)) (tuatara.text:make-edit start-byte end-byte ins-octets))
                           (t (let ((around (concatenate 'tuatara.text:octets (to-octets "é<") ins-octets
                                                         (to-octets ">"))))
                                (tuatara.text:make-edit start-byte end-byte around 3 (- (length around) 1)))))
                     edits)
               (push (subseq string pos start) pieces)
               (push ins pieces)
               (push (+ start-byte delta (length ins-octets)) positions)
               (incf delta (- (length ins-octets) (- end-byte start-byte)))
               (setf pos (+ start del))))
    (push (subseq string pos) pieces)
    (values (coerce (nreverse edits) 'simple-vector)
            (apply #'concatenate 'string (nreverse pieces))
            (coerce (nreverse positions) '(simple-array fixnum (*))))))

;;; Tests

(define-test rope
  :description "The persistent rope: building, reading, index conversions, batch edits, undo, invariants.")

(defun check-rope-matches (rope string)
  "Assert that ROPE holds exactly STRING with correct counts and a valid structure."
  (true (tuatara.text:check-rope rope))
  (is string= string (tuatara.text:rope-string rope))
  (is = (length (to-octets string)) (tuatara.text:rope-octet-length rope))
  (is = (length string) (tuatara.text:rope-chars rope))
  (is = (string-utf16 string) (tuatara.text:rope-utf16 rope))
  (is = (string-lines string) (tuatara.text:rope-lines rope)))

(define-test (rope build-and-read)
  (check-rope-matches (tuatara.text:make-rope) "")
  (check-rope-matches (tuatara.text:make-rope "hello") "hello")
  (dotimes (i 20)
    (let ((s (random-text 3000)))
      (check-rope-matches (tuatara.text:string->rope s) s)))
  ;; big enough for two levels of branches
  (let ((s (random-text 80000)))
    (check-rope-matches (tuatara.text:string->rope s) s)))

(define-test (rope ropes-joined-with-octets)
  ;; octet vectors and ropes, large and small, joined in order into one octet vector
  (let* ((big (random-text 80000))
         (pieces (list (tuatara.text:string-octets "été ") (tuatara.text:string->rope big)
                       (tuatara.text:make-rope) (tuatara.text:string-octets "") (tuatara.text:make-rope " fin"))))
    (is equal (concatenate 'string "été " big " fin")
        (tuatara.text:octets-string (tuatara.text:join-octets pieces)))))

(define-test (rope index-conversions)
  (let ((*random-state* (sb-ext:seed-random-state 1301)))
    (dotimes (i 15)
      (let* ((s (random-text (if (< i 12) 2000 40000)))
             (rope (tuatara.text:string->rope s))
             (offsets (byte-offsets s))
             (u16 (utf16-offsets s))
             (line-starts (cons 0 (loop for i from 0 below (length s)
                                        when (string-line-end-p s i) collect (aref offsets (1+ i))))))
        (loop repeat 60
              for c = (random (1+ (length s)))
              do (is = (aref offsets c) (tuatara.text:char->byte rope c))
                 (is = c (tuatara.text:byte->char rope (aref offsets c)))
                 (is = (aref u16 c) (tuatara.text:byte->utf16 rope (aref offsets c)))
                 (is = (aref offsets c) (tuatara.text:utf16->byte rope (aref u16 c)))
                 (is = (string-lines s :end c) (tuatara.text:byte->line rope (aref offsets c)))
                 (true (tuatara.text:char-boundary-p rope (aref offsets c))))
        ;; inner bytes of multi-octet characters are not boundaries
        (loop for c from 0 below (length s)
              when (> (utf8-length (char s c)) 1)
                do (false (tuatara.text:char-boundary-p rope (1+ (aref offsets c)))))
        (loop for l from 0 below (length line-starts)
              do (is = (nth l line-starts) (tuatara.text:line->byte rope l)))))))

(define-test (rope random-edits-match-oracle)
  (dotimes (round 12)
    (let* ((s (random-text (if (< round 9) 3000 60000)))
           (rope (tuatara.text:string->rope s)))
      (dotimes (step 25)
        (multiple-value-bind (edits expected expected-positions) (random-batch s)
          (multiple-value-bind (new batch positions) (tuatara.text:edits-batch rope edits)
            (check-rope-matches new expected)
            (is equalp expected-positions positions)
            ;; the old rope is untouched
            (is string= s (tuatara.text:rope-string rope))
            ;; undo restores the old text
            (is string= s (tuatara.text:rope-string (tuatara.text:batch-rope-before batch new)))
            (setf rope new s expected)))))))

(define-test (rope large-insert-counted-once)
  ;; octets put in that make a leaf too large to keep are counted once, as the leaves cut from it
  (let ((counted 0)
        (octets (make-array (* 4 1024 1024) :element-type '(unsigned-byte 8) :initial-element 97)))
    (sb-int:encapsulate 'tuatara.text::summarise 'counting
                        (lambda (function octets start end)
                          (incf counted (- end start))
                          (funcall function octets start end)))
    (unwind-protect
         (let ((rope (tuatara.text:rope-insert (tuatara.text:string->rope "abc") 1
                                               (coerce octets 'tuatara.text:octets))))
           (is = (+ 3 (length octets)) (tuatara.text:rope-chars rope))
           (true (< counted (* 1.2 (length octets))) "~:d octets counted for ~:d put in" counted (length octets)))
      (sb-int:unencapsulate 'tuatara.text::summarise 'counting))))

(define-test (rope edge-cases)
  (let ((r (tuatara.text:make-rope)))
    (check-rope-matches (tuatara.text:rope-insert r 0 "abc") "abc")
    (check-rope-matches (tuatara.text:rope-insert (tuatara.text:rope-insert r 0 "abc") 3 "😀") "abc😀")
    (check-rope-matches (tuatara.text:rope-delete (tuatara.text:rope-insert r 0 "abc") 0 3) "")
    ;; an insertion larger than a leaf into a small rope
    (let ((big (make-string (* 3 tuatara.text:+max-leaf+) :initial-element #\z)))
      (check-rope-matches (tuatara.text:rope-insert (tuatara.text:make-rope "ab") 1 big)
                          (concatenate 'string "a" big "b")))
    ;; delete almost everything from a many-leaf rope: leaves merge, tree collapses
    (let* ((s (random-text 50000)) (rope (tuatara.text:string->rope s))
           (offsets (byte-offsets s))
           (keep (min 5 (length s))))
      (check-rope-matches (tuatara.text:rope-delete rope (aref offsets keep) (aref offsets (length s)))
                          (subseq s 0 keep)))
    ;; a deletion spanning many leaves plus an insertion at its start
    (let* ((s (random-text 50000)) (rope (tuatara.text:string->rope s))
           (offsets (byte-offsets s)) (a (floor (length s) 4)) (b (floor (* 3 (length s)) 4)))
      (multiple-value-bind (new positions)
          (tuatara.text:apply-edits rope (vector (tuatara.text:make-edit (aref offsets a) (aref offsets b) (to-octets "MID"))))
        (check-rope-matches new (concatenate 'string (subseq s 0 a) "MID" (subseq s b)))
        (is = (+ (aref offsets a) 3) (aref positions 0))))
    ;; empty batch
    (multiple-value-bind (new positions) (tuatara.text:apply-edits (tuatara.text:make-rope "x") #())
      (is string= "x" (tuatara.text:rope-string new))
      (is = 0 (length positions)))
    ;; invalid batches are rejected
    (fail (tuatara.text:apply-edits (tuatara.text:make-rope "abc") (vector (tuatara.text:make-edit 2 1))))
    (fail (tuatara.text:apply-edits (tuatara.text:make-rope "abc")
                                    (vector (tuatara.text:make-edit 0 2) (tuatara.text:make-edit 1 3))))
    (fail (tuatara.text:apply-edits (tuatara.text:make-rope "abc") (vector (tuatara.text:make-edit 0 9))))))

(define-test (rope large-batch-matches-flat-oracle)
  ;; 100,000 lines, one insertion per line, compared with a flat one-pass oracle.
  (let* ((line (to-octets (format nil "The quick brown fox jumps over the lazy dog 0123456789~%")))
         (lines 100000)
         (octets (let ((v (make-array (* lines (length line)) :element-type '(unsigned-byte 8))))
                   (dotimes (i lines v) (replace v line :start1 (* i (length line))))))
         (rope (tuatara.text:octets->rope octets))
         (ins (to-octets "x"))
         (edits (coerce (loop for i from 0 below lines
                              collect (tuatara.text:make-edit (+ (* i (length line)) 4) (+ (* i (length line)) 4) ins))
                        'simple-vector)))
    (multiple-value-bind (new positions) (tuatara.text:apply-edits rope edits)
      (true (tuatara.text:check-rope new))
      (is = (+ (length octets) lines) (tuatara.text:rope-octet-length new))
      (is = (rope-lines-oracle octets) (tuatara.text:rope-lines new))
      (let ((expected (make-array (+ (length octets) lines) :element-type '(unsigned-byte 8)))
            (src 0) (dst 0))
        (loop for e across edits
              do (replace expected octets :start1 dst :start2 src :end2 (tuatara.text:edit-start e))
                 (incf dst (- (tuatara.text:edit-start e) src))
                 (setf src (tuatara.text:edit-start e))
                 (replace expected ins :start1 dst)
                 (incf dst 1))
        (replace expected octets :start1 dst :start2 src)
        (is equalp expected (tuatara.text:rope-octets new))
        (is = (+ 4 1) (aref positions 0))
        (is = (+ (* 99999 (length line)) 4 99999 1) (aref positions 99999))))))

(defun rope-lines-oracle (octets) "Newline count of OCTETS." (count 10 octets))

(define-test (rope bracket-matching)
  ;; f(a [b] {c}) é(x) (open: offsets are octets, é taking two
  (let ((rope (tuatara.text:string->rope (format nil "f(a [b] {c}) ~a(x) (open" (code-char #xe9)))))
    (flet ((forward (p &rest keys) (apply #'tuatara.text:rope-bracket-match rope p keys))
           (backward (p &rest keys) (apply #'tuatara.text:rope-bracket-match rope p :backward t keys)))
      ;; forward: the offset just after the partner
      (is = 12 (forward 1))
      (is = 7 (forward 4))
      (is = 18 (forward 15))
      ;; backward: the offset of the partner
      (is = 1 (backward 12))
      (is = 4 (backward 7))
      (is = 15 (backward 18))
      ;; no partner before the text ends, not a bracket, or past the limit
      (false (forward 19))
      (false (forward 0))
      (false (backward 3))
      (false (forward 1 :limit 5))
      (is = 12 (forward 1 :limit 11))))
  ;; kinds count together, as the text alone cannot tell them apart; the second value says whether they pair
  (is equal '(2 nil) (multiple-value-list (tuatara.text:rope-bracket-match (tuatara.text:string->rope "(]") 0)))
  (is equal '(2 t) (multiple-value-list (tuatara.text:rope-bracket-match (tuatara.text:string->rope "[]") 0)))
  (is equal
      '(0 nil)
      (multiple-value-list (tuatara.text:rope-bracket-match (tuatara.text:string->rope "{)") 2 :backward t)))
  ;; brackets in the spans given, or escaped when asked, count for nothing; nor do those past START or END
  (let ((rope (tuatara.text:string->rope "(a \")\" \\) b)")))
    (is = 5 (tuatara.text:rope-bracket-match rope 0))
    (is = 9 (tuatara.text:rope-bracket-match rope 0 :spans (vector (cons 3 6))))
    (is = 12 (tuatara.text:rope-bracket-match rope 0 :spans (vector (cons 3 6)) :escapes t))
    (is = 0 (tuatara.text:rope-bracket-match rope 12 :backward t :spans (vector (cons 3 6)) :escapes t))
    (false (tuatara.text:rope-bracket-match rope 0 :spans (vector (cons 3 6)) :escapes t :end 11))
    (false (tuatara.text:rope-bracket-match rope 12 :backward t :spans (vector (cons 3 6)) :escapes t :start 1)))
  ;; blanks passed over, either way, as octets
  (let ((rope (tuatara.text:string->rope (format nil "a ~c~% ~cb  " #\Tab #\Return))))
    (is = 6 (tuatara.text:rope-skip-octets rope 1 tuatara.text:*blank-octets*))
    (is = 1 (tuatara.text:rope-skip-octets rope 6 tuatara.text:*blank-octets* :backward t))
    (is = 3 (tuatara.text:rope-skip-octets rope 1 '(32 9)))
    (is = 9 (tuatara.text:rope-skip-octets rope 7 tuatara.text:*blank-octets*))
    (is = 0 (tuatara.text:rope-skip-octets rope 0 '(97) :backward t))
    (is = 4 (tuatara.text:rope-skip-octets rope 1 tuatara.text:*blank-octets* :bound 4)))
  ;; far apart, across many blocks read
  (let* ((text (concatenate 'string "(" (make-string 200000 :initial-element #\x) ")"))
         (rope (tuatara.text:string->rope text)))
    (is = 200002 (tuatara.text:rope-bracket-match rope 0))
    (is = 0 (tuatara.text:rope-bracket-match rope 200002 :backward t)))
  ;; in a file's text, read where it lies on disk
  (let ((path (format nil "~abrackets-~d.txt" (namestring (uiop:temporary-directory)) (random 1000000))))
    (with-open-file (o path :direction :output :if-exists :supersede)
      (write-string "x (" o) (dotimes (i 70000) (write-string "ab" o)) (write-string ") y" o))
    (unwind-protect
         (let ((rope (tuatara.text:open-file-rope path)))
           (is = 140004 (tuatara.text:rope-bracket-match rope 2))
           (is = 2 (tuatara.text:rope-bracket-match rope 140004 :backward t)))
      (delete-file path))))

(define-test (rope pairs-around-and-octets-back)
  ;; a(b(c)d)e: from inside, the pair around
  (let ((rope (tuatara.text:string->rope "a(b(c)d)e")))
    (is = 8 (tuatara.text:rope-bracket-match rope 3 :inside t))
    (is = 1 (tuatara.text:rope-bracket-match rope 3 :inside t :backward t))
    (is = 6 (tuatara.text:rope-bracket-match rope 5 :inside t))
    (is = 3 (tuatara.text:rope-bracket-match rope 5 :inside t :backward t))
    (false (tuatara.text:rope-bracket-match rope 9 :inside t))
    (false (tuatara.text:rope-bracket-match rope 0 :inside t :backward t)))
  ;; the last octet before a place, across blocks
  (let ((rope (tuatara.text:string->rope (concatenate 'string "q" (make-string 150000 :initial-element #\x) "q!"))))
    (is = 150001 (tuatara.text:rope-find-octet-backward rope (char-code #\q)))
    (is = 0 (tuatara.text:rope-find-octet-backward rope (char-code #\q) :end 150001))
    (false (tuatara.text:rope-find-octet-backward rope (char-code #\z)))
    (false (tuatara.text:rope-find-octet-backward rope (char-code #\q) :end 150001 :start 1))))

(define-test (rope blank-lines-and-octet-sets)
  ;; lines: 0 "a", 2 "", 3 "  ", 6 "b", 8 "c", 10 "", 11 "d"; 12 octets
  (let ((rope (tuatara.text:string->rope (format nil "a~%~%  ~%b~%c~%~%d"))))
    (flet ((down (start &rest keys) (apply #'tuatara.text:rope-line-downward rope start keys))
           (up (start &rest keys) (apply #'tuatara.text:rope-line-upward rope start keys)))
      (is = 2 (down 0 :blank t))
      (is = 6 (down 2))
      (is = 10 (down 6 :blank t))
      (is = 12 (down 11 :blank t))
      (is = 11 (down 11))
      (is = 10 (up 11 :blank t))
      (is = 3 (up 8 :blank t))
      (is = 6 (up 6))
      (is = 0 (up 3))
      (is = 2 (up 2 :blank t))
      (false (up 0 :blank t))
      ;; past the limit: no answer, and said so going up
      (false (down 0 :blank t :limit 1))
      (is equal '(nil :limit) (multiple-value-list (up 11 :blank t :limit 1)))))
  ;; a text without a blank line, read to its end
  (let* ((line (format nil "2026-09-28,12.5,note~%"))
         (rope (tuatara.text:string->rope (with-output-to-string (o) (dotimes (i 300000) (write-string line o))))))
    (is = (* 300000 (length line)) (tuatara.text:rope-line-downward rope 0 :blank t))
    (false (tuatara.text:rope-line-upward rope (* 299999 (length line)) :blank t)))
  ;; any of a set of octets, forward and back
  (let ((rope (tuatara.text:string->rope "ab.cd?ef")))
    (is = 2 (tuatara.text:rope-find-any-octet rope (list (char-code #\.) (char-code #\?))))
    (is = 5 (tuatara.text:rope-find-any-octet rope (list (char-code #\.) (char-code #\?)) :from-end t))
    (is = 5 (tuatara.text:rope-find-any-octet rope (list (char-code #\?)) :start 3))
    (false (tuatara.text:rope-find-any-octet rope (list (char-code #\!))))))

(defun column-by-steps (buffer line column)
  "The position COLUMN characters into BUFFER's line starting at LINE, or the
line's end where it is shorter, found a character at a time."
  (let ((end (tuatara.buffer:buffer-line-end buffer line)) (p line))
    (loop repeat column
          while (< p end)
          do (setf p (tuatara.text:rope-next-boundary (tuatara.buffer:buffer-text buffer) p)))
    p))

(defun line-slices-by-steps (buffer left right)
  "Each line's rectangle slice of BUFFER between the columns LEFT and RIGHT,
found a line at a time by the buffer's own steps, as the rows of a rectangle
were before MAP-LINE-SLICES: (LINE START END START-COLUMN END-COLUMN LINE-END)."
  (let ((size (tuatara.buffer:buffer-size buffer)) (rows '()))
    (loop for line = 0 then (let ((end (tuatara.buffer:buffer-line-end buffer line)))
                              (if (>= end size) nil (tuatara.buffer:buffer-forward-char buffer end)))
          while line
          do (let ((s (column-by-steps buffer line left))
                   (e (column-by-steps buffer line right)))
               (push (list line s e (tuatara.buffer:buffer-column buffer s) (tuatara.buffer:buffer-column buffer e)
                           (tuatara.buffer:buffer-line-end buffer line))
                     rows)))
    (nreverse rows)))

(define-test (rope line-slices)
  ;; the same slices as the buffer's steps, over text of every kind: tabs,
  ;; UTF-8, octets that are not UTF-8, CRLF lines, empty and unfinished lines
  (let ((texts (list (vector)
                     (map 'vector #'char-code "abc")
                     (map 'vector #'char-code (format nil "abc~%"))
                     (map 'vector #'char-code (format nil "a~cb~%xyz~%~%q" #\Tab))
                     (concatenate 'vector
                                  #(195 169 228 184 173 120 10 121)
                                  (map 'vector #'char-code (format nil "~%longer line here~%")))
                     #(97 255 98 10 128 99 100 10 228 184 10 240 159 152 128 101 10)
                     (map 'vector #'char-code (format nil "a~c~%bc~c~%~c~%d" #\Return #\Return #\Return))
                     (map 'vector #'char-code (format nil "a~cb~%~c" #\Return #\Return)))))
    (dolist (octets texts)
      (dolist (crlf '(nil t))
        (let ((b (tuatara.buffer:make-buffer (format nil " line-slices-~d" (random 100000))
                                             :text (tuatara.text:octets->rope (coerce octets
                                                                                      '(simple-array (unsigned-byte 8)
                                                                                        (*)))))))
          (unwind-protect
               (progn
                 (when crlf (setf (tuatara.buffer:buffer-line-ending b) :crlf))
                 (loop for left from 0 to 5
                       do (loop for right from left to 7
                                do (let ((found '()))
                                     (tuatara.text:map-line-slices
                                      (lambda (&rest row) (push row found))
                                      (tuatara.buffer:buffer-text b) 0
                                      (1+ (tuatara.buffer:buffer-size b)) left right
                                      :crlf crlf)
                                     (is equal (line-slices-by-steps b left right) (nreverse found)
                                         "~s ~:[LF~;CRLF~] ~d-~d" octets crlf left right)))))
            (tuatara.buffer:kill-buffer b)))))))

(define-test (rope line-slices-read-what-is-asked)
  ;; the columns of one line are read through a block about as large as the
  ;; line, not a megabyte for every line asked about (each key moving point
  ;; down a line asks once): what one more line asked about makes
  (let* ((line (format nil "~{~d~^,~}" (loop for i below 30 collect i)))
         (rope (tuatara.text:string->rope (with-output-to-string (o) (dotimes (i 40000) (write-line line o)))))
         (stride (1+ (length line))))
    (flet ((made (lines)
             (nth-value 2 (measuring
                            (dotimes (i lines)
                              (tuatara.text:map-line-slices (lambda (&rest slice) (declare (ignore slice)))
                                                            rope (* i stride) (1+ (* i stride)) 5 10))))))
      ;; a megabyte a line before; 4 KB now
      (let ((each (/ (- (made 400) (made 100)) 300)))
        (true (< each 20000) "~:d octets a line" (round each)))))
  ;; a line longer than the block: read on to its end, the same as the buffer's own steps find
  (let ((b (tuatara.buffer:make-buffer " long-line-slices"
                                       :text (format nil "ab~%~a~%cd" (make-string 50000 :initial-element #\x)))))
    (unwind-protect
         (dolist (columns '((0 3) (4090 4100) (49990 50010)))
           (destructuring-bind (left right) columns
             (let ((found '()))
               (tuatara.text:map-line-slices (lambda (&rest slice) (push slice found))
                                             (tuatara.buffer:buffer-text b) 0
                                             (1+ (tuatara.buffer:buffer-size b)) left right)
               (is equal (line-slices-by-steps b left right) (nreverse found) "~d-~d" left right))))
      (tuatara.buffer:kill-buffer b))))

(define-test (rope line-slices-stop-at-the-row-asked-for)
  ;; a row of a long line read without its end reads about as much as the row,
  ;; whatever the line's length; the slice's end is given for the line's end
  (let ((rope (tuatara.text:string->rope (format nil "~a~%next" (make-string 3000000 :initial-element #\x)))))
    (flet ((row (left right)
             (let ((found nil))
               (tuatara.text:map-line-slices (lambda (&rest row) (setf found row)) rope 0 1 left right
                                             :octets t :to-line-end nil)
               found)))
      (destructuring-bind (line s e sc ec line-end block block-start block-end) (row 10 20)
        (declare (ignore block block-start))
        (is equal '(0 10 20 10 20 20) (list line s e sc ec line-end))
        (true (< block-end 100000) "read to ~:d" block-end))
      (is = 1000020 (sixth (row 1000000 1000020))))))

(define-test (rope line-slices-block-held-to-a-megabyte)
  ;; the block a row is read through is as large as the lines, never as large as the column asked
  ;; for: a short line asked about at column ten million makes nothing
  (let ((rope (tuatara.text:string->rope (format nil "aaa~%bbb~%"))) (found nil))
    (multiple-value-bind (result seconds made)
        (measuring (tuatara.text:map-line-slices (lambda (&rest row) (setf found row)) rope 0 1 10000000 10000000
                                                 :to-line-end nil))
      (declare (ignore result seconds))
      (true (< made 100000) "~:d octets made" made))
    (is equal '(0 3 3 3 3 3) found))
  ;; lines longer than a block, of characters of every width, read on across the blocks: the
  ;; slices of the plain model
  (let* ((random (sb-ext:seed-random-state 1703))
         (lines (list (map 'string (lambda (c) (declare (ignore c)) (char "aé中" (random 3 random)))
                           (make-string 1300000))
                      "short"
                      (map 'string (lambda (c) (declare (ignore c)) (char "aé" (random 2 random)))
                           (make-string 600000))))
         (rope (tuatara.text:string->rope (format nil "~{~a~^~%~}" lines)))
         ;; each line's start in the text and the octets before each of its characters
         (starts (loop for line in lines
                       for start = 0 then (+ start (length (to-octets before)) 1)
                       for before = line
                       collect start))
         (offsets (mapcar (lambda (line)
                            (let ((v (make-array (1+ (length line)) :element-type 'fixnum)) (at 0))
                              (dotimes (i (length line))
                                (setf (aref v i) at)
                                (incf at (utf8-length (char line i))))
                              (setf (aref v (length line)) at)
                              v))
                          lines))
         (wrong 0) (first-wrong nil))
    (dotimes (trial 12)
      (let* ((left (random 1400000 random))
             (right (+ left (random (if (evenp trial) 100 1200000) random)))
             (rows '()))
        (tuatara.text:map-line-slices (lambda (&rest row) (push (subseq row 0 9) rows)) rope 0
                                      (1+ (tuatara.text:rope-octet-length rope)) left right :octets t)
        (unless (= 3 (length rows)) (incf wrong))
        (loop for (line s e sc ec line-end block block-start block-end) in (nreverse rows)
              for text in lines
              for start in starts
              for v in offsets
              do (let ((l (min left (length text))) (r (min right (length text))))
                   (unless (and (= line start) (= s (+ start (aref v l))) (= e (+ start (aref v r)))
                                (= sc l) (= ec r) (= line-end (+ start (aref v (length text))))
                                ;; a line shorter than a block is in the block given with it
                                (or (> (- line-end line) 1000000)
                                    (and (<= block-start s) (<= e block-end)
                                         (equalp (subseq block (- s block-start) (- e block-start))
                                                 (to-octets (subseq text l r))))))
                     (incf wrong)
                     (unless first-wrong
                       (setf first-wrong (list left right line s e sc ec line-end block-start block-end))))))))
    (is = 0 wrong "first: ~s" first-wrong)))

;; a line longer than a block that begins one to three octets after the block does, or a slice that begins
;; so, has the character at the block's end read whole: its columns as the plain model counts them
(define-test (rope line-slices-character-at-a-block-end)
  (dolist (case '((1 0) (2 0) (3 0) (0 1) (0 2) (0 3)))
    (destructuring-bind (before left) case
      (let* ((line (concatenate 'string "xx" (make-string 3000 :initial-element (code-char #x4e2d))))
             (text (format nil "~a~a~%" (make-string before :initial-element #\Newline) line))
             (row (let ((found '()))
                    (tuatara.text:map-line-slices (lambda (&rest row) (push (subseq row 0 6) found))
                                                  (tuatara.text:string->rope text) 0 (1+ before) left 100000)
                    (first found))))
        (is equal (list before (+ before (if (<= left 2) left (+ 2 (* 3 (- left 2))))) (+ before 2 9000)
                        left 3002 (+ before 2 9000))
            row
            "~d line ends before, from column ~d" before left)))))

(define-test (rope rows-as-newlines-count-them)
  ;; where each row begins, newlines alone ending rows, as the plain model has it, over text with
  ;; carriage returns alone and before newlines, in leaves large and small; and found a word at a
  ;; time, about as quickly as a line's start
  (let ((random (sb-ext:seed-random-state 4417)))
    (dolist (pieces '(1 7 40))
      (let* ((text (with-output-to-string (o)
                     (dotimes (i 30000)
                       (loop repeat (random 6 random) do (write-char #\a o))
                       (write-string (elt (list (string #\Newline) (format nil "~c~%" #\Return) (string #\Return))
                                          (random 3 random))
                                     o))))
             (rope (reduce (lambda (rope piece)
                             (tuatara.text:splice-rope rope (tuatara.text:rope-octet-length rope)
                                                       (tuatara.text:rope-octet-length rope)
                                                       (tuatara.text:string->rope piece)))
                           (loop with step = (ceiling (length text) pieces)
                                 for from from 0 below (length text) by step
                                 collect (subseq text from (min (length text) (+ from step))))
                           :initial-value (tuatara.text:string->rope "")))
             (starts (cons 0 (loop for i from 0 below (length text)
                                   when (char= (char text i) #\Newline) collect (1+ i))))
             (wrong 0))
        (loop for start in starts
              for row from 0
              unless (= start (tuatara.text:row->byte rope row)) do (incf wrong))
        (is = (length text) (tuatara.text:row->byte rope (length starts)))
        (is = 0 wrong "~d pieces" pieces))))
  (let* ((rope (tuatara.text:string->rope (with-output-to-string (o) (dotimes (i 200000) (write-line "kea" o)))))
         (rows (loop for i below 4000 collect (* 13 i))))
    (flet ((seconds (function)
             (loop repeat 3 minimize (nth-value 1 (measuring (dolist (row rows) (funcall function rope row)))))))
      (let ((by-row (seconds #'tuatara.text:row->byte))
            (by-line (seconds #'tuatara.text:line->byte)))
        (true (< by-row (* 3 by-line)) "rows ~,4f s, lines ~,4f s" by-row by-line)))))

(define-test (rope made-from-anything)
  ;; a rope is made from a string, from octets, or is the rope given itself
  (let ((rope (tuatara.text:make-rope "kea é")))
    (is eq rope (tuatara.text:make-rope rope))
    (is equalp (tuatara.text:rope-octets rope) (tuatara.text:rope-octets (tuatara.text:make-rope (to-octets "kea é"))))
    (is = 0 (tuatara.text:rope-octet-length (tuatara.text:make-rope)))))

(define-test (rope uncounted-scans-make-no-blocks)
  ;; the line and character scans read into a kept block: no 64 KB made per call
  (let ((rope (tuatara.text:string->rope (with-output-to-string (o) (dotimes (i 20000) (write-line "line é" o))))))
    (flet ((made (calls)
             (nth-value 2 (measuring
                            (dotimes (i calls)
                              (tuatara.text:rope-nth-newline rope 0 100000 5000)
                              (tuatara.text:rope-count-chars rope 0 100000))))))
      (let ((each (/ (- (made 200) (made 50)) 150)))
        (true (< each 2000) "~:d octets a call" (round each))))))

(define-test (rope octet-searches-make-nothing)
  ;; searching for octets, a bracket's partner or a line makes nothing per call
  (let ((rope (tuatara.text:string->rope (format nil "(a b)~%  ~%text (c)~%"))))
    (flet ((made (calls)
             (nth-value 2 (measuring
                            (dotimes (i calls)
                              (tuatara.text:rope-find-any-octet rope '(40 41) :start 1)
                              (tuatara.text:rope-skip-octets rope 1 tuatara.text:*blank-octets*)
                              (tuatara.text:rope-bracket-match rope 0)
                              (tuatara.text:rope-line-downward rope 6 :blank nil))))))
      ;; once, so that a thread lending scratch vectors (WITH-SCRATCH-VECTORS) keeps those the calls ask for
      (made 1)
      (let ((each (/ (- (made 400) (made 100)) 300)))
        (true (< each 8) "~:d octets a call" (round each))))))

(define-test (rope many-edits-side-by-side-joined)
  ;; edits so close together that they are made as one, more of them than the
  ;; stack holds arguments for, are joined without passing each piece as one
  (let* ((pairs 300000)
         (rope (tuatara.text:string->rope (with-output-to-string (o)
                                            (dotimes (i pairs) (format o "~cx~c" #\Return #\Newline)))))
         (edits (coerce (loop for i below pairs
                              collect (tuatara.text:make-edit (1+ (* 3 i)) (+ 2 (* 3 i))))
                        'simple-vector)))
    (is = (* 2 pairs) (tuatara.text:rope-octet-length (tuatara.text:apply-edits rope edits)))))

(define-test (rope edit-rebuilds-branches-with-little-garbage)
  ;; a character typed into a large text copies its leaf and the branches above
  ;; it once each, nothing grown as it goes
  (let* ((rope (tuatara.text:string->rope (make-string (* 8 1024 1024) :initial-element #\a)))
         (edit (vector (tuatara.text:make-edit 5000000 5000000 (to-octets "x"))))
         (made (loop repeat 3
                     minimize (nth-value 2 (measuring (tuatara.text:apply-edits rope edit))))))
    (true (< made 7000) "~:d octets made" made)))

(define-test (rope line-slices-past-characters-of-no-width)
  ;; a run of characters of no width longer than the block read does not cut
  ;; the line short: what follows it is in the slice, the line's end its end
  (let* ((text (format nil "x~a~a" (make-string 1400 :initial-element (code-char #x200B)) "SECRET"))
         (rope (tuatara.text:string->rope text))
         (total (tuatara.text:rope-octet-length rope))
         (found '()))
    (tuatara.text:map-line-slices (lambda (&rest slice) (push slice found)) rope 0 1 0 10
                                  :width (lambda (code column before)
                                           (declare (ignore column before))
                                           (values (if (= code #x200B) 0 1) code)))
    (destructuring-bind (line start end start-column end-column line-end) (first found)
      (is = 0 line)
      (is = 0 start)
      (is = total end)
      (is = 0 start-column)
      (is = 7 end-column)
      (is = total line-end))))

(define-test (rope conversions-read-leaves-in-place)
  ;; a character's, a UTF-16 unit's or a line's offset is found where its leaf
  ;; lies, nothing copied: what one more call makes is next to nothing (a
  ;; whole leaf, kilobytes, before)
  (let* ((rope (tuatara.text:index-rope
                (tuatara.text:string->rope (with-output-to-string (o) (dotimes (i 20000) (format o "line é😀 ~d~%" i))))))
         (chars (tuatara.text:rope-chars rope))
         (lines (tuatara.text:rope-lines rope)))
    (flet ((made (calls)
             (nth-value 2 (measuring
                            (dotimes (i calls)
                              (tuatara.text:char->byte rope (mod (* i 7919) chars))
                              (tuatara.text:utf16->byte rope (mod (* i 7919) chars))
                              (tuatara.text:line->byte rope (mod (* i 31) lines)))))))
      (let ((each (/ (- (made 2000) (made 500)) 1500)))
        (true (< each 64) "~,1f octets a call" each))))
  ;; and they agree with counting from the start
  (let* ((text "aé😀b
cd")
         (rope (tuatara.text:index-rope (tuatara.text:string->rope text))))
    (is equal '(0 1 3 7 8 9 10 11) (loop for c from 0 to 7 collect (tuatara.text:char->byte rope c)))
    (is equal '(0 1 3 3 7 8) (loop for u from 0 to 5 collect (tuatara.text:utf16->byte rope u)))
    (is = 9 (tuatara.text:line->byte rope 1))))

(define-test (rope searching-back-makes-nothing)
  ;; looking back for an octet (a line's start, every key) reads through a block
  ;; on the stack: however far it looks, it makes next to nothing (twice the
  ;; distance, in new blocks, before)
  (let ((rope (tuatara.text:string->rope (format nil "x~%~a" (make-string 200000 :initial-element #\a)))))
    (flet ((made (back)
             (nth-value 2 (measuring
                            (dotimes (i 20)
                              (tuatara.text:rope-find-octet-backward rope 10 :start (- 200002 back) :end 200002))))))
      ;; once, so that a thread lending scratch vectors (WITH-SCRATCH-VECTORS) keeps those the searches ask for
      (made 64000)
      (let ((each (/ (- (made 64000) (made 4000)) 20)))
        (true (< each 1024) "~:d octets a search" (round each))))
    (is = 2 (tuatara.text:rope-line-start rope 150000))
    (is = 1 (tuatara.text:rope-find-octet-backward rope 10 :end 200002))))

(define-test (rope character-steps-make-nothing)
  ;; a step to the next or the previous character, or a look at one, reads the
  ;; few octets around it on the stack: nothing made for each (a new vector before)
  (let* ((rope (tuatara.text:string->rope (with-output-to-string (o) (dotimes (i 5000) (write-string "aé😀🇳🇿" o)))))
         (total (tuatara.text:rope-octet-length rope)))
    (flet ((made (steps)
             (nth-value 2 (measuring
                            (let ((p 0))
                              (dotimes (i steps)
                                (setf p (tuatara.text:rope-next-boundary rope p))
                                (tuatara.text:char-boundary-p rope p)
                                (tuatara.text:rope-char-at rope p)
                                (tuatara.text:rope-previous-boundary rope p)
                                (tuatara.text:rope-next-boundary rope p t)))))))
      (let ((each (/ (- (made 8000) (made 2000)) 6000)))
        (true (< each 16) "~,1f octets a step" each)))
    (is = 1 (tuatara.text:rope-next-boundary rope 0))
    (is = 3 (tuatara.text:rope-next-boundary rope 1))
    (is = 7 (tuatara.text:rope-next-boundary rope 3))
    (is = 15 (tuatara.text:rope-next-boundary rope 7 t))
    (is = 7 (tuatara.text:rope-previous-boundary rope 15 t))
    (is = 3 (tuatara.text:rope-previous-boundary rope 7))
    (false (tuatara.text:char-boundary-p rope 2))
    (is = total (tuatara.text:rope-next-boundary rope total))))

(define-test (rope long-line-ends)
  ;; a line longer than 64 KB: its ends found by its number once the lines are
  ;; counted, by reading while they are not, the same either way
  (let* ((text (format nil "x~%~a~%y" (make-string 200000 :initial-element #\a)))
         (plain (tuatara.text:string->rope text))
         (counted (tuatara.text:index-rope plain)))
    (true (tuatara.text:rope-indexed-p counted))
    (dolist (rope (list plain counted))
      (is = 200002 (tuatara.text:rope-line-end rope 2))
      (is = 200002 (tuatara.text:rope-line-end rope 150000))
      (is = 2 (tuatara.text:rope-line-start rope 150000))
      (is = 2 (tuatara.text:rope-line-start rope 200002))
      (is = 1 (tuatara.text:rope-line-end rope 0))
      (is = 200003 (tuatara.text:rope-line-start rope (1- (length text))))
      (is = (length text) (tuatara.text:rope-line-end rope (1- (length text)))))))

(define-test (rope lone-line-end-found-wherever-it-stands)
  ;; eight octets without a line end are passed at once: one of either kind is found at each place of the eight, also
  ;; where the search begins in the middle of them
  (dolist (end '(#\Newline #\Return))
    (loop for at from 0 below 24
          for rope = (let ((text (make-string 40 :initial-element #\a)))
                       (setf (char text at) end)
                       (tuatara.text:string->rope text))
          do (loop for start from 0 to at
                   do (is eql at (tuatara.text:rope-find-line-end rope :start start) "~s at ~d from ~d" end at start))
             (is eql nil (tuatara.text:rope-find-line-end rope :start (1+ at)) "~s after ~d" end at))))

(define-test (rope octet-lengths-counted)
  ;; counted without making the octets, the same as making them: raw bytes one, other lone surrogates three
  (let ((pieces (list "a" "é" "€" "😀"
                      (string (code-char #xDC80))
                      (string (code-char #xDCFF))
                      (string (code-char #xD800))
                      (string #\Newline))))
    (dotimes (i 200)
      (let ((s (format nil "~{~a~}" (loop repeat (random 12) collect (nth (random (length pieces)) pieces)))))
        (is = (length (tuatara.text:string-octets s)) (tuatara.text:string-octet-length s))
        (when (> (length s) 2)
          (is = (length (tuatara.text:string-octets s :start 1 :end (1- (length s))))
              (tuatara.text:string-octet-length s :start 1 :end (1- (length s)))))))
    (is = 1 (tuatara.text:char-octet-length (code-char #xDC80)))
    (is = 3 (tuatara.text:char-octet-length (code-char #xD800)))))

(define-test (rope grapheme-clusters)
  ;; with CLUSTERS the boundaries step over what a reader takes for one character
  (flet ((starts (string)
           ;; the cluster starts of STRING, forwards, and backwards from its end
           (let* ((rope (tuatara.text:string->rope string))
                  (size (tuatara.text:rope-octet-length rope))
                  (forward (loop for p = 0 then (tuatara.text:rope-next-boundary rope p t)
                                 while (< p size) collect p))
                  (backward (loop for p = size then (tuatara.text:rope-previous-boundary rope p t)
                                  while (plusp p) collect (tuatara.text:rope-previous-boundary rope p t))))
             (is equal forward (reverse backward))
             forward))
         (text (&rest parts)
           (apply #'concatenate 'string
                  (mapcar (lambda (part) (if (integerp part) (string (code-char part)) part)) parts))))
    ;; a letter and its accents
    (is equal '(0 1 6) (starts (text "a" "e" #x301 #x323 "x")))
    ;; an emoji and its skin tone, a family joined by U+200D
    (is equal '(0 8 9) (starts (text #x1F44D #x1F3FD " " "x")))
    (is equal '(0 18) (starts (text #x1F468 #x200D #x1F469 #x200D #x1F467 "y")))
    ;; flags: regional indicators two by two
    (is equal '(0 8 16) (starts (text #x1F1F3 #x1F1FF #x1F1EF #x1F1F5 #x1F1F3)))
    ;; Hangul jamo making one syllable; Devanagari vowel signs with their letter
    (is equal '(0 9) (starts (text #x1100 #x1161 #x11A8 "x")))
    (is equal '(0 3 6 12) (starts (text #x928 #x92E #x938 #x94D #x924 #x947)))
    ;; a line's end, a tab and a raw byte join nothing, and nothing joins them
    (is equal '(0 3 4 6 7) (starts (text "a" #x301 (string #\Newline) #x301 (string #\Tab) "b")))
    (let ((rope (tuatara.text:octets->rope (coerce #(97 #xFF #xCC #x81 98) 'tuatara.text:octets))))
      (is = 1 (tuatara.text:rope-next-boundary rope 0 t))
      (is = 2 (tuatara.text:rope-next-boundary rope 1 t))
      (is = 1 (tuatara.text:rope-previous-boundary rope 2 t)))
    ;; a run of marks longer than a cluster's reach is cut, never read whole
    (let* ((rope (tuatara.text:string->rope (text "a" (make-string 1000 :initial-element (code-char #x301)))))
           (next (tuatara.text:rope-next-boundary rope 0 t)))
      (true (< 1 next 300)))))

(define-test (rope plain-strings)
  ;; octets in hex, with a separator or none
  (let ((octets (coerce #(0 171 16 255) 'tuatara.text:octets)))
    (is string= "00ab10ff" (tuatara.text:octets-hex octets))
    (is string= "00 AB 10 FF" (tuatara.text:octets-hex octets :upper-case t :separator " "))
    (is string= "AB:10" (tuatara.text:octets-hex octets :start 1 :end 3 :upper-case t :separator ":")))
  ;; a string shortened after a word, or where it must; on one line when asked
  (is string= "short" (tuatara.display:shorten-string "short" 10))
  (is string= "the quick…" (tuatara.display:shorten-string "the quick brown fox" 14))
  (is string= "abcdefghi…" (tuatara.display:shorten-string "abcdefghijklmnop" 10))
  (is string= "one two" (tuatara.display:shorten-string (format nil "one~%two") 20 :one-line t))
  ;; in columns: a wide character takes two
  (is string= "日本語…" (tuatara.display:shorten-string "日本語のテキスト" 7))
  ;; on one line: runs of line ends and other control characters one space, the ends trimmed
  (is string=
      "C:\\photos\\x.jpg: $HOME no face"
      (tuatara.text:one-line (format nil " C:\\photos\\x.jpg:~c$HOME~c~%no face~%" #\Tab #\Return)))
  (false (tuatara.text:one-line nil))
  ;; a name without its namespace's prefix
  (is string= "Description" (tuatara.text:xml-unprefixed "rdf:Description"))
  (is string= "title" (tuatara.text:xml-unprefixed "title"))
  (false (tuatara.text:xml-local-name "text")))

(define-test (rope whole-numbers-read-as-parse-integer)
  ;; whatever parse-integer reads, whole-number reads the same; whatever it refuses, NIL
  (let ((state (sb-ext:seed-random-state 20261101))
        (alphabet (format nil " ~c~c+-0123456789afZ~c" #\Tab #\Newline (code-char #x663))))
    (dotimes (i 4000)
      (let* ((text (coerce (loop repeat (random 7 state) collect (char alphabet (random (length alphabet) state))) 'string))
             (start (random (+ 2 (length text)) state))
             (end (and (plusp (random 3 state)) (random (+ 2 (length text)) state)))
             (radix (if (zerop (random 4 state)) 16 10)))
        (is eql (ignore-errors (and (every (lambda (c) (< (char-code c) 128)) (subseq text start end))
                                    (parse-integer text :start start :end end :radix radix)))
            (tuatara.text:whole-number text :start start :end end :radix radix)
            "~s from ~d to ~s in radix ~d" text start end radix))))
  (is eql -42 (tuatara.text:whole-number " -42 "))
  (is eql 255 (tuatara.text:whole-number "ff" :radix 16))
  (is eql 12 (tuatara.text:whole-number "x12y" :start 1 :end 3))
  (dolist (refused (list nil "" "   " "+" "4 2" "42x" 42 :forty))
    (false (tuatara.text:whole-number refused) "~s" refused))
  (false (tuatara.text:whole-number "12" :start 3))
  (false (tuatara.text:whole-number "12" :end 5))
  (false (tuatara.text:whole-number "12" :start 2 :end 1))
  (is eql 42 (tuatara.text:whole-number "42" :digits-only t))
  (dolist (refused '(" 42" "+42" "-42" "42 "))
    (false (tuatara.text:whole-number refused :digits-only t) "~s" refused)))

(define-test (rope numbers-are-ascii-digits)
  ;; digits of other scripts (Arabic-Indic, full-width) write no number in any reader
  (let ((arabic (coerce (list (code-char #x661) (code-char #x662)) 'string))
        (wide (string (code-char #xFF11))))
    (is eql 11 (tuatara.text:ascii-digit-p #\b 16))
    (false (tuatara.text:ascii-digit-p (code-char #x661)))
    (false (tuatara.text:ascii-digit-p (code-char #xFF11)))
    (false (tuatara.text:whole-number arabic))
    (false (tuatara.text:whole-number wide))
    (false (tuatara.text:whole-number arabic :radix 16))
    (false (tuatara.text:parse-decimal arabic))
    (false (tuatara.text:parse-decimal (format nil "1.~a" arabic)))
    (fail (tuatara.text:number-formatter (format nil "%~ad" wide)))
    (false (tuatara.text:xml-entity (format nil "#~a" arabic)))
    (fail (tuatara.text:json-read arabic))
    (is equalp (tuatara.text:string-octets (format nil "%~a" arabic))
        (tuatara.io::percent-decoded-octets (format nil "%~a" arabic)))
    (is equalp #(18) (tuatara.io::percent-decoded-octets "%12"))
    (false (tuatara.program::place-argument (format nil "+~a" arabic)))
    (is equal '(12 3) (multiple-value-list (tuatara.program::place-argument "+12:3")))))

(define-test (rope shared-character-sets)
  ;; the sets of octets every part of the editor goes by, each written once
  (is equal '(32 9 13) (remove-if-not #'tuatara.text:blank-line-octet-p '(32 9 10 13 65 12)))
  (is equal '(32 9 13) tuatara.text:*blank-line-octets*)
  ;; the same blanks whether asked of characters or octets; the form feed separates, yet makes no line blank
  (is equal '(9 10 12 13 32) (loop for o below 256 when (tuatara.text:separating-octet-p o) collect o))
  (is equal '(9 10 12 13 32) (loop for o below 256 when (tuatara.text:blank-char-p (code-char o)) collect o))
  (is = (- 256 (length tuatara.text:*blank-octets*)) (length tuatara.text:*text-octets*))
  (true (notany (lambda (o) (member o tuatara.text:*blank-octets*)) tuatara.text:*text-octets*))
  (is equal '(40 91 123 41 93 125) tuatara.text:*bracket-octets*)
  (is equal '(40 91 123) tuatara.text:*opening-octets*)
  (is equal '(41 93 125) tuatara.text:*closing-octets*)
  (is equal '((40 . 41) (91 . 93) (123 . 125)) tuatara.syntax::*bracket-pairs*)
  (is equal '(32 9 10 13 40 91 123 41 93 125) tuatara.defaults::*sexp-boundary-octets*)
  ;; a line end of two octets, in a block and in a rope, and the text before it
  (let ((octets (tuatara.text:string-octets (format nil "ab~c~cc~c" #\Return #\Newline #\Return))))
    (true (tuatara.text:crlf-octets-p octets 2 (length octets)))
    (false (tuatara.text:crlf-octets-p octets 5 (length octets)))
    (is = 2 (tuatara.text:line-text-end octets 0 3 t))
    (is = 3 (tuatara.text:line-text-end octets 0 3 nil))
    (let ((rope (tuatara.text:octets->rope octets)))
      (true (tuatara.text:rope-crlf-p rope 2))
      (false (tuatara.text:rope-crlf-p rope 5))
      (false (tuatara.text:rope-crlf-p rope -1)))))

(define-test (rope bracket-match-makes-nothing)
  ;; matching a bracket, as each move of point shows its partner, makes no table of its own
  (let ((rope (tuatara.text:string->rope "(defun f (x) [x {y}])")))
    (is = 21 (tuatara.text:rope-bracket-match rope 0))
    (is = 13 (tuatara.text:rope-bracket-match rope 20 :backward t))
    (is = 20 (tuatara.text:rope-bracket-match rope 13 :openers "[" :closers "]"))
    (let ((consed (loop repeat 3
                        minimize (let ((before (bytes-consed)))
                                   (tuatara.text:rope-bracket-match rope 0)
                                   (- (bytes-consed) before)))))
      (true (< consed 256) "a match consed ~:d octets" consed))))

(define-test (rope lenient-string-as-decoder-replaces)
  ;; what is not UTF-8 becomes the replacement as the external format's decoder has it: a
  ;; sequence cut short as one, any other octet as one each; a text's decoding makes its string alone
  (let ((state (sb-ext:seed-random-state 27)) (differ 0))
    (dotimes (n 20000)
      (let ((octets (make-array (random 14 state) :element-type '(unsigned-byte 8))))
        (dotimes (i (length octets))
          (setf (aref octets i) (case (random 4 state)
                                  (0 (random 128 state))
                                  (1 (+ 128 (random 64 state)))
                                  (t (random 256 state)))))
        (let ((start (random (1+ (length octets)) state)))
          (unless (string= (sb-ext:octets-to-string octets :start start :external-format '(:utf-8 :replacement #\?))
                           (tuatara.text:lenient-string octets :start start))
            (incf differ)))))
    (is = 0 differ))
  (let* ((text (tuatara.text:string-octets
                (with-output-to-string (o) (dotimes (i 20000) (write-string "kia ora tūī ✓ " o)))))
         (per-octet (/ (least-bytes (lambda () (tuatara.text:lenient-string text)) 3) (length text))))
    (true (< per-octet 10) "~,1f octets made for each octet decoded" per-octet)))

(define-test (rope line-pieces-cut-as-reached)
  ;; the pieces handed one by one are those of the list, and leaving at the first reads no further
  (let* ((text (with-output-to-string (o) (dotimes (i 2000) (format o "line number ~d~%" i))))
         (rope (tuatara.text:string->rope text))
         (end (tuatara.text:rope-octet-length rope))
         (calls 0) (mapped '()) (first-only '()) (after-first 0) (after-all 0))
    (sb-int:encapsulate 'tuatara.text:rope-find-line-end 'counted
                        (lambda (function &rest arguments) (incf calls) (apply function arguments)))
    (unwind-protect
         (progn
           (tuatara.text::map-rope-line-pieces (lambda (low high) (push (list low high) mapped)) rope 0 end 1000)
           (setf after-all calls calls 0)
           (block leave
             (tuatara.text::map-rope-line-pieces (lambda (low high)
                                                   (push (list low high) first-only)
                                                   (return-from leave))
                                                 rope 0 end 1000))
           (setf after-first calls))
      (sb-int:unencapsulate 'tuatara.text:rope-find-line-end 'counted))
    (is equal (tuatara.text:rope-line-pieces rope 0 end 1000) (nreverse mapped))
    (true (< 10 after-all) "the whole text was cut with ~d reads" after-all)
    (destructuring-bind ((low high)) first-only
      (is = 0 low)
      (true (and (>= high 1000) (char= #\Newline (char text (1- high)))) "the first piece ended at ~d" high))
    (true (<= after-first 1) "leaving at the first piece read ~d times" after-first)))

(define-test (rope same-octets-as-a-plain-compare)
  ;; two ropes edited at random from one base are the same exactly when their octets are, read or passed over
  (let ((*random-state* (sb-ext:seed-random-state 1709)))
    (dotimes (round 40)
      (let* ((s (random-text (if (< round 30) 3000 60000)))
             (base (tuatara.text:string->rope s))
             (one base) (other base))
        (dotimes (step (random 4))
          (setf one (tuatara.text:apply-edits one (random-batch (tuatara.text:rope-string one)))))
        (dotimes (step (random 4))
          (setf other (tuatara.text:apply-edits other (random-batch (tuatara.text:rope-string other)))))
        ;; now and then the same text made again another way
        (when (zerop (random 4))
          (setf other (tuatara.text:string->rope (tuatara.text:rope-string one))))
        (is eq (not (mismatch (tuatara.text:rope-octets one) (tuatara.text:rope-octets other)))
            (tuatara.text:ropes-same-octets-p one other))
        (true (tuatara.text:ropes-same-octets-p one one))))))

(define-test (rope same-octets-reads-what-differs)
  ;; two ropes of 100,000 leaves differing in one are compared without walking every leaf
  (let* ((octets (make-array 100000 :element-type '(unsigned-byte 8) :initial-element 97))
         (leaves (let ((v (make-array 100000)))
                   (dotimes (i 100000 v) (setf (svref v i) (tuatara.text::make-leaf octets i (1+ i))))))
         (one (tuatara.text::%make-rope (tuatara.text::build-tree leaves)))
         (other (tuatara.text:splice-rope one 50000 50001 (tuatara.text:string->rope "a"))))
    (multiple-value-bind (same seconds bytes) (measuring (tuatara.text:ropes-same-octets-p one other))
      (declare (ignore seconds))
      (true same)
      (true (< bytes 65536) "~:d bytes consed" bytes))))

(defun leaf-edges (rope)
  "The offsets where one leaf of ROPE ends and the next begins."
  (let ((edges '()) (at 0))
    (tuatara.text::map-leaves (lambda (node)
                                (incf at (tuatara.text::node-bytes node))
                                (push at edges))
                              rope)
    (nreverse (rest edges))))

(defun random-line-end-text (size)
  "A random string of SIZE characters, each a, a carriage return or a newline."
  (map 'string (lambda (k) (char (format nil "a~c~%" #\Return) k)) (loop repeat size collect (random 3))))

(defun edits-beside-edges (string edges)
  "A random batch of edits against STRING, of one-octet characters alone, each
starting within two octets of one of EDGES: the edits as a simple-vector, and
the string after them."
  (let ((starts (sort (remove-duplicates (loop for edge in edges
                                               when (zerop (random 2))
                                                 collect (max 0 (min (length string) (+ edge (random 5) -2)))))
                      #'<))
        (edits '()) (pieces '()) (pos 0))
    (loop for (start . rest) on starts
          do (let* ((limit (- (if rest (car rest) (length string)) start))
                    (del (random (1+ (min 3 limit))))
                    (ins (elt (list "" (string #\Return) (string #\Newline) (format nil "~c~%" #\Return) "a")
                              (random 5))))
               (push (tuatara.text:make-edit start (+ start del) (and (plusp (length ins)) (to-octets ins))) edits)
               (push (subseq string pos start) pieces)
               (push ins pieces)
               (setf pos (+ start del))))
    (push (subseq string pos) pieces)
    (values (coerce (nreverse edits) 'simple-vector) (apply #'concatenate 'string (nreverse pieces)))))

(define-test (rope line-ends-across-leaves-match-oracle)
  ;; edits beside the edges of leaves, where a carriage return ending one leaf may come to stand before a newline
  ;; beginning the next, or be parted from it: the counts are those of the text, and no leaf starts with the
  ;; newline of a carriage return ending the one before
  (let ((*random-state* (sb-ext:seed-random-state 1907)))
    (dotimes (round 400)
      ;; leaves of a few octets, and leaves as large as an edit leaves them standing alone
      (let* ((pieces (loop repeat (+ 2 (random 6))
                           collect (random-line-end-text (if (evenp round)
                                                             (1+ (random 12))
                                                             (+ tuatara.text::+min-leaf+ (random 64))))))
             (pieces (loop for (piece next) on pieces
                           collect piece
                           ;; the leaves made by hand keep a carriage return and its newline together
                           do (when (and next (char= (char piece (1- (length piece))) #\Return)
                                         (char= (char next 0) #\Newline))
                                (setf (char next 0) #\a))))
             (s (apply #'concatenate 'string pieces))
             (octets (to-octets s))
             (rope (tuatara.text::%make-rope
                    (tuatara.text::build-tree
                     (let ((at 0))
                       (map 'vector (lambda (piece)
                                      (prog1 (tuatara.text::make-leaf octets at (+ at (length piece)))
                                        (incf at (length piece))))
                            pieces))))))
        (check-rope-matches rope s)
        (dotimes (step 6)
          (multiple-value-bind (edits expected) (edits-beside-edges s (leaf-edges rope))
            (let ((new (tuatara.text:edits-batch rope edits)))
              (check-rope-matches new expected)
              (setf rope new s expected))))))))
