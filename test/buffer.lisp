;;;; test/buffer.lisp --- Buffers: editing, point and mark, undo and redo, files.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test buffer
  :description "Buffers: editing through versions, point and mark following edits, undo and redo, saving and reopening files.")

(defmacro with-test-buffer ((var &rest args) &body body)
  "Run BODY with VAR bound to a fresh buffer made with ARGS, killing it afterwards."
  `(let ((,var (tuatara.buffer:make-buffer ,@args)))
     (unwind-protect (progn ,@body)
       (tuatara.buffer:kill-buffer ,var))))

(define-test (buffer edit-point-mark)
  (with-test-buffer (b "*t*" :text "hello world")
    (is = 0 (tuatara.buffer:buffer-point b))
    (setf (tuatara.buffer:buffer-point b) 5)
    (setf (tuatara.buffer:buffer-mark b) 11)
    (is = 10 (tuatara.buffer:buffer-insert b 5 ", big"))    ; returns the offset after the insertion
    (is string= "hello, big world" (tuatara.buffer:buffer-string b))
    ;; point (bias :after) moved past the insertion; mark followed the text
    (is = 10 (tuatara.buffer:buffer-point b))
    (is = 16 (tuatara.buffer:buffer-mark b))
    (multiple-value-bind (s e) (tuatara.buffer:buffer-region b) (is = 10 s) (is = 16 e))
    (tuatara.buffer:buffer-delete b 0 7)
    (is string= "big world" (tuatara.buffer:buffer-string b))
    (is = 3 (tuatara.buffer:buffer-point b))
    (is = 9 (tuatara.buffer:buffer-mark b))
    (is = 5 (tuatara.buffer:buffer-replace b 0 3 "small"))
    (is string= "small world" (tuatara.buffer:buffer-string b))
    (true (tuatara.buffer:buffer-modified-p b))
    (fail (setf (tuatara.buffer:buffer-point b) 99))
    (with-test-buffer (m "*multi*" :text "aé😀")
      (fail (setf (tuatara.buffer:buffer-point m) 2))       ; inside é
      (is = 3 (tuatara.buffer:buffer-forward-char m 1))
      (is = 3 (tuatara.buffer:buffer-forward-char m 0 2))
      (is = 7 (tuatara.buffer:buffer-forward-char m 0 9))
      (is = 1 (tuatara.buffer:buffer-forward-char m 3 -1))
      (is char= #\😀 (tuatara.buffer:buffer-char-at m 3))
      (false (tuatara.buffer:buffer-char-at m 7)))))

(define-test (buffer splice-spans-checked)
  ;; no spans: nothing done; an edge inside a character, or spans out of order: refused
  (with-test-buffer (b "*spans*" :text "aé b c d")
    (false (tuatara.buffer:buffer-splice-spans b '() nil))
    (is string= "aé b c d" (tuatara.buffer:buffer-string b))
    (fail (tuatara.buffer:buffer-splice-spans b (list (cons 0 2)) nil))
    (fail (tuatara.buffer:buffer-splice-spans b (list (cons 6 7) (cons 0 1)) nil))
    (is string= "aé b c d" (tuatara.buffer:buffer-string b))
    ;; positions in, between and after the spans follow the text, undo brings it back
    (setf (tuatara.buffer:buffer-point b) 8 (tuatara.buffer:buffer-mark b) 5)
    (is = 2
        (tuatara.buffer:buffer-splice-spans b (list (cons 0 1) (cons 4 6) (cons 7 8)) (tuatara.text:string->rope "XY")))
    (is string= "XYé cd" (tuatara.buffer:buffer-string b))
    (is = 6 (tuatara.buffer:buffer-point b))
    (is = 5 (tuatara.buffer:buffer-mark b))
    (tuatara.buffer:buffer-undo b)
    (is string= "aé b c d" (tuatara.buffer:buffer-string b))))

;; the functions told of a splice before it is made see the text it puts in place of its first span:
;; itself, or past a limit its first and last octets with a newline between them when it may hold one
(define-test (buffer splice-told-what-goes-in)
  (with-test-buffer (b "*told*" :text "abcdef")
    (let* ((told '())
           (tuatara.buffer:*before-edit-functions*
             (list (lambda (buffer edits)
                     (declare (ignore buffer))
                     (push (map 'list (lambda (e)
                                        (list (tuatara.text:edit-start e) (tuatara.text:edit-end e)
                                              (map 'string #'code-char (or (tuatara.text:edit-insert e) #()))))
                                edits)
                           told)))))
      (tuatara.buffer:buffer-splice-spans b (list (cons 1 1) (cons 3 4)) (tuatara.text:string->rope "XY"))
      (let ((tuatara.buffer::*spliced-octets-shown* 2))
        (tuatara.buffer:buffer-splice b 0 0 (tuatara.text:string->rope "pqrs"))
        (tuatara.buffer:buffer-splice b 0 0 (tuatara.text:string->rope (format nil "p~%s"))))
      (is equal (list (list (list 1 1 "XY") (list 3 4 ""))
                      (list (list 0 0 "ps"))
                      (list (list 0 0 (format nil "p~%s"))))
          (reverse told)))))

(define-test (buffer replace-joins-undo-group)
  ;; a replacement given :group undoes with the change before it, as typing does
  (with-test-buffer (b "*u*" :text "abc")
    (tuatara.buffer:buffer-insert b 3 "(")
    (tuatara.buffer:buffer-replace b 0 1 "x" :group t)
    (is string= "xbc(" (tuatara.buffer:buffer-string b))
    (true (tuatara.buffer:buffer-undo b))
    (is string= "abc" (tuatara.buffer:buffer-string b))))

(define-test (buffer nothing-for-nothing-changes-nothing)
  ;; nothing put in place of nothing makes no version, no undo step, and leaves the buffer unmodified
  (with-test-buffer (b "*u*" :text "abc")
    (let ((version (tuatara.buffer:buffer-version b))
          (undo (tuatara.buffer:buffer-undo-stack b)))
      (is = 1 (tuatara.buffer:buffer-replace b 1 1 ""))
      (is = 2 (tuatara.buffer:buffer-insert b 2 ""))
      (is = 1 (tuatara.buffer:buffer-delete b 1 1))
      (is eq version (tuatara.buffer:buffer-version b))
      (is eq undo (tuatara.buffer:buffer-undo-stack b))
      (false (tuatara.buffer:buffer-modified-p b)))))

(define-test (buffer undo-redo)
  (with-test-buffer (b "*u*" :text "abc")
    (tuatara.buffer:buffer-insert b 3 "def")
    (tuatara.buffer:buffer-delete b 0 2)
    (is string= "cdef" (tuatara.buffer:buffer-string b))
    (true (tuatara.buffer:buffer-undo b))
    (is string= "abcdef" (tuatara.buffer:buffer-string b))
    (is = 0 (tuatara.buffer:buffer-point b))
    (true (tuatara.buffer:buffer-undo b))
    (is string= "abc" (tuatara.buffer:buffer-string b))
    (false (tuatara.buffer:buffer-undo b))
    (true (tuatara.buffer:buffer-redo b))
    (is string= "abcdef" (tuatara.buffer:buffer-string b))
    (is = 6 (tuatara.buffer:buffer-point b))
    (true (tuatara.buffer:buffer-redo b))
    (is string= "cdef" (tuatara.buffer:buffer-string b))
    (false (tuatara.buffer:buffer-redo b))
    ;; a new edit after undo discards the redo stack
    (tuatara.buffer:buffer-undo b)
    (tuatara.buffer:buffer-insert b 0 "X")
    (false (tuatara.buffer:buffer-redo b))
    (is string= "Xabcdef" (tuatara.buffer:buffer-string b))))

;; whoever holds a version is given every batch made since, whatever the undo
;; history kept of them and whenever the collector ran
(define-test (buffer batches-kept-by-the-version)
  (let ((*random-state* (sb-ext:seed-random-state 2911))
        (tuatara.buffer:*undo-limit* 400) (tuatara.buffer:*undo-let-go-functions* '()))
    (with-test-buffer (b "*batches*" :text "one two three")
      (let ((held '()))
        (dotimes (step 200)
          (push (tuatara.buffer:buffer-version b) held)
          (let ((size (length (tuatara.buffer:buffer-string b))))
            (case (random 7)
              ((0 1 2) (tuatara.buffer:buffer-insert b (random (1+ size)) (string (code-char (+ 97 (random 26))))
                                                     :group (zerop (random 3))))
              (3 (when (plusp size)
                   (let ((start (random size)))
                     (tuatara.buffer:buffer-delete b start (min size (+ start 1 (random 3)))
                                                   :group (zerop (random 3))))))
              (4 (tuatara.buffer:buffer-undo b))
              (5 (tuatara.buffer:buffer-redo b))
              (6 (when (zerop (random 4)) (tuatara.buffer:forget-history b))))))
        (loop repeat 3 do (sb-sys:scrub-control-stack) (sb-ext:gc :full t))
        (let ((now (tuatara.buffer:buffer-version b)))
          (dolist (version held)
            (let ((batches (tuatara.text:version-batches version now)))
              (true (listp batches) "version ~a is given ~s" (tuatara.text:version-number version) batches)
              (when (listp batches)
                (is string= (tuatara.buffer:buffer-string b)
                    (tuatara.text:rope-string
                     (reduce (lambda (rope batch)
                               (tuatara.text:apply-edits rope (tuatara.text::batch-redo-edits batch)))
                             batches :initial-value (tuatara.text:version-rope version))))))))))))

(define-test (buffer lines-and-columns)
  (with-test-buffer (b "*l*" :text (format nil "one~%twoé~%three"))
    (is = 3 (tuatara.buffer:buffer-line-count b))
    (is = 4 (tuatara.buffer:buffer-goto-line b 1))
    (is = 10 (tuatara.buffer:buffer-goto-line b 2))
    (is = 10 (tuatara.buffer:buffer-goto-line b 99))
    (is = 1 (tuatara.buffer:buffer-line-number b 6))
    (is = 4 (tuatara.buffer:buffer-line-start b 7))
    (is = 9 (tuatara.buffer:buffer-line-end b 4))
    (is = 15 (tuatara.buffer:buffer-line-end b 12))
    (is = 4 (tuatara.buffer:buffer-column b 9))             ; t w o é -> byte 9 is after é, column 4
    (is = 7 (column-by-steps b 4 3))
    (is = 9 (column-by-steps b 4 50))))

(define-test (buffer column-position-inverts-column)
  ;; each column of lines with tabs, characters of several octets and octets that are not UTF-8, counted or not
  (let ((octets (concatenate '(vector (unsigned-byte 8))
                             (map 'vector #'char-code (format nil "a~cb" #\Tab)) #(195 169 228 184 173 10)
                             #(255 120 254 10) #(10) (map 'vector #'char-code "end"))))
    (with-temp-file (path (coerce octets '(simple-array (unsigned-byte 8) (*))))
      (dolist (counted '(t nil))
        (let ((rope (tuatara.text:open-file-rope (namestring path))))
          (with-test-buffer (b "*columns*" :text (if counted (tuatara.text:index-rope rope) rope))
            (is eq counted (and (tuatara.buffer:buffer-indexed-p b) t))
            (loop for line-start in '(0 9 13 14)
                  for end = (tuatara.buffer:buffer-line-end b line-start)
                  do (loop for at = line-start then (tuatara.text:rope-next-boundary (tuatara.buffer:buffer-text b) at)
                           for column from 0
                           do (is = at (tuatara.buffer:buffer-column-position b line-start column)
                                  "column ~d of the line at ~d, counted ~a" column line-start counted)
                              (is = column (tuatara.buffer:buffer-column b at))
                           until (>= at end))
                     ;; past the line's end: its end
                     (is = end (tuatara.buffer:buffer-column-position b line-start 50))
                     (is = end (tuatara.buffer:buffer-column-position b line-start 100000000000)))))))))

(define-test (buffer edits-followed-by-lines-and-columns)
  ;; each change told by lines and columns of the text before it, and what it put in by line ends and characters
  (let ((b (tuatara.buffer:make-buffer "follow-edits-test")) (told '()))
    (unwind-protect
         (progn
           (tuatara.buffer:buffer-insert b 0 (format nil "abc~%déf~%ghi~%"))
           (let ((follower (tuatara.buffer:follow-edits b (lambda (buffer edits)
                                                            (declare (ignore buffer))
                                                            (push (if (eq edits :all) :all (coerce edits 'list))
                                                                  told)))))
             ;; "x\ny" typed after the é of line 2
             (tuatara.buffer:buffer-insert b 7 (format nil "x~%y"))
             (is equal '(1 2 1 2 1 1) (first told))
             ;; the end of line 1 and all of lines 2 and 3 taken away: from 1:4 to 4:1 then
             (tuatara.buffer:buffer-delete b 3 12)
             (is equal '(0 3 3 0 0 0) (first told))
             ;; undone: put back, told as an edit of the text then
             (tuatara.buffer:buffer-undo b)
             (is equal '(0 3 0 3 3 0) (first told))
             ;; a large insert counted from the text made, as a small one from its octets
             (let ((tuatara.buffer::*inserted-octets-read* 0))
               (tuatara.buffer:buffer-insert b 4 (format nil "é~%xé"))
               (is equal '(1 0 1 0 1 2) (first told)))
             (tuatara.buffer:buffer-insert b 4 (format nil "é~%xé"))
             (is equal '(1 0 1 0 1 2) (first told))
             (tuatara.buffer:buffer-insert b 4 "éé")
             (is equal '(1 0 1 0 0 2) (first told))
             (tuatara.buffer:stop-following-edits b follower)
             (tuatara.buffer:buffer-insert b 0 "z")
             (is = 6 (length told))))
      (tuatara.buffer:kill-buffer b))))

;; Lines and columns of an octet place, counted as the text counts them, from the octets alone
(defun octets-line-column (octets place)
  "The line (from 0) of OCTETS, UTF-8, PLACE is on and how many characters into it PLACE is, as two values: a
newline ends a line, and so does a carriage return no newline follows; every other character, a carriage return
before a newline or a combining mark too, counts one."
  (let ((line 0) (column 0) (n (length octets)))
    (loop for i from 0 below place
          for octet = (aref octets i)
          do (cond ((or (= octet 10) (and (= octet 13) (or (= (1+ i) n) (/= (aref octets (1+ i)) 10))))
                    (incf line) (setf column 0))
                   ((/= (logand octet #xC0) #x80) (incf column))))
    (values line column)))

(define-test (buffer edits-followed-in-batches-of-several)
  ;; random batches of several edits, over lines ending in LF, CR LF or CR with wide characters and combining
  ;; marks: each edit told by the places of the text before the batch, an edit just after a carriage return taking
  ;; it in, and what it put in by the text after, as counted from the octets
  (let ((random (sb-ext:seed-random-state 1397))
        (pieces (list "a" "é" (format nil "e~c" (code-char #x301)) (format nil "~c~%" #\Return) (format nil "~%")
                      (string #\Return) (string (code-char #x4E2D)) " ")))
    (flet ((text (n) (format nil "~{~a~}" (loop repeat n collect (elt pieces (random (length pieces) random))))))
      (let ((b (tuatara.buffer:make-buffer "follow-batches-test")) (told '()))
        (unwind-protect
             (progn
               (tuatara.buffer:buffer-insert b 0 (text 60))
               (tuatara.buffer:follow-edits b (lambda (buffer edits) (declare (ignore buffer)) (push edits told)))
               (dotimes (round 60)
                 (let* ((octets (to-octets (tuatara.buffer:buffer-string b)))
                        (starts (loop for i from 0 to (length octets)
                                      when (or (= i (length octets)) (/= (logand (aref octets i) #xC0) #x80))
                                        collect i))
                        (places (sort (remove-duplicates (loop repeat (* 2 (1+ (random 4 random)))
                                                               collect (elt starts (random (length starts) random))))
                                      #'<))
                        (edits (loop for (start end) on places by #'cddr
                                     collect (list start (or end start) (to-octets (text (random 4 random)))))))
                   (setf edits (remove-if (lambda (e) (and (= (first e) (second e)) (zerop (length (third e)))))
                                          edits))
                   (when edits
                     (tuatara.buffer:buffer-edit b (map 'vector (lambda (e) (tuatara.text:make-edit
                                                                            (first e) (second e)
                                                                            (and (plusp (length (third e)))
                                                                                 (third e))))
                                                         edits))
                     (let ((vector (pop told)) (after (to-octets (tuatara.buffer:buffer-string b))) (growth 0)
                           (end-before -1))
                       (is = (* 6 (length edits)) (length vector))
                       (loop for (start end insert) in edits
                             for at from 0 by 6
                             do (let* ((back (if (and (plusp start) (< end-before start)
                                                      (= 13 (aref octets (1- start))))
                                                 1 0))
                                       (new-start (+ start growth)))
                                  (multiple-value-bind (from-line from-column)
                                      (octets-line-column after (- new-start back))
                                    (multiple-value-bind (to-line to-column)
                                        (octets-line-column after (+ new-start (length insert)))
                                      (is equal (append (multiple-value-list
                                                         (octets-line-column octets (- start back)))
                                                        (multiple-value-list (octets-line-column octets end))
                                                        (list (- to-line from-line)
                                                              (if (> to-line from-line)
                                                                  to-column
                                                                  (- to-column from-column))))
                                          (coerce (subseq vector at (+ at 6)) 'list))))
                                  (incf growth (- (length insert) (- end start)))
                                  (setf end-before end)))))))
               ;; a splice of more than *large-edit-octets* swaps the text: told as :all
               (let ((tuatara.buffer::*large-edit-octets* 4))
                 (tuatara.buffer:buffer-insert b 0 (tuatara.text:make-rope "0123456789"))
                 (is eq :all (pop told))))
          (tuatara.buffer:kill-buffer b))))))

(define-test (buffer edits-followed-when-a-follower-edits)
  ;; a function told of a change that changes the buffer again: the others are told of both changes in the order
  ;; they were made, each measured against the text before it, and of each once
  (let ((b (tuatara.buffer:make-buffer "follow-nested-test")) (told '()) (done nil))
    (unwind-protect
         (progn
           (tuatara.buffer:buffer-insert b 0 (format nil "ab~%cd~%"))
           (tuatara.buffer:follow-edits b (lambda (buffer edits) (declare (ignore buffer))
                                            (push (coerce edits 'list) told)))
           ;; registered last, so told first: it puts a line in at the top
           (tuatara.buffer:follow-edits b (lambda (buffer edits) (declare (ignore edits))
                                            (unless done
                                              (setf done t)
                                              (tuatara.buffer:buffer-insert buffer 0 (format nil "new~%")))))
           (tuatara.buffer:buffer-insert b 4 "X")
           (is equal '((1 1 1 1 0 1) (0 0 0 0 1 0)) (reverse told)))
      (tuatara.buffer:kill-buffer b))))

(define-test (buffer edits-followed-in-order-when-told-edits)
  ;; a function told of the first of two changes that changes the buffer itself: its change is told after the
  ;; second, each once
  (let ((b (tuatara.buffer:make-buffer "follow-telling-test")) (told '()) (done nil) (put nil))
    (unwind-protect
         (progn
           (tuatara.buffer:buffer-insert b 0 (format nil "ab~%cd~%"))
           (tuatara.buffer:follow-edits b (lambda (buffer edits)
                                            (push (coerce edits 'list) told)
                                            (unless put
                                              (setf put t)
                                              (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer)
                                                                            "Z"))))
           (tuatara.buffer:follow-edits b (lambda (buffer edits) (declare (ignore edits))
                                            (unless done
                                              (setf done t)
                                              (tuatara.buffer:buffer-insert buffer 0 (format nil "new~%")))))
           (tuatara.buffer:buffer-insert b 4 "X")
           (is equal '((1 1 1 1 0 1) (0 0 0 0 1 0) (3 0 3 0 0 1)) (reverse told)))
      (tuatara.buffer:kill-buffer b))))

(define-test (buffer file-round-trip)
  (let* ((s (random-text 30000)) (octets (to-octets s)))
    (with-temp-file (path octets)
      (let ((b (tuatara.io:visit-file path)))
        (unwind-protect
             (progn
               (true (eq b (tuatara.io:visit-file path)))
               (is string= s (tuatara.buffer:buffer-string b))
               (false (tuatara.buffer:buffer-modified-p b))
               (tuatara.buffer:buffer-insert b 0 "PREFIX ")
               (true (tuatara.buffer:buffer-modified-p b))
               (tuatara.io:save-buffer-file b)
               (false (tuatara.buffer:buffer-modified-p b))
               ;; the file on disk has the new content; the old mapping is still valid for the buffer
               (is string= (concatenate 'string "PREFIX " s)
                   (sb-ext:octets-to-string (alexandria:read-file-into-byte-vector path) :external-format :utf-8))
               (is string= (concatenate 'string "PREFIX " s) (tuatara.buffer:buffer-string b)))
          (tuatara.buffer:kill-buffer b))
        ;; reopen: fresh buffer with the saved text
        (let ((b2 (tuatara.io:visit-file path)))
          (unwind-protect (is string= (concatenate 'string "PREFIX " s) (tuatara.buffer:buffer-string b2))
            (tuatara.buffer:kill-buffer b2)))))))

(define-test (buffer new-file)
  (let ((path (merge-pathnames (format nil "tuatara-new-~a.txt" (random 1000000)) (uiop:temporary-directory))))
    (unwind-protect
         (let ((b (tuatara.io:visit-file path)))
           (unwind-protect
                (progn (is = 0 (tuatara.buffer:buffer-size b))
                       (tuatara.buffer:buffer-insert b 0 "created")
                       (tuatara.io:save-buffer-file b)
                       (true (probe-file path))
                       (is string= "created" (sb-ext:octets-to-string (alexandria:read-file-into-byte-vector path))))
             (tuatara.buffer:kill-buffer b)))
      (ignore-errors (delete-file path)))))

(define-test (buffer back-to-saved)
  ;; undoing back to the text last saved leaves the buffer unmodified, and redo modifies it again
  (let ((b (tuatara.buffer:make-buffer "*saved-test*" :text "abc")))
    (unwind-protect
         (progn
           (false (tuatara.buffer:buffer-modified-p b))
           (tuatara.buffer:buffer-insert b 0 "x")
           (true (tuatara.buffer:buffer-modified-p b))
           (tuatara.buffer:buffer-undo b)
           (false (tuatara.buffer:buffer-modified-p b))
           (tuatara.buffer:buffer-redo b)
           (true (tuatara.buffer:buffer-modified-p b))
           ;; saved as "xabc": undo modifies, redo brings the saved text back
           (tuatara.buffer:buffer-mark-saved b)
           (false (tuatara.buffer:buffer-modified-p b))
           (tuatara.buffer:buffer-undo b)
           (true (tuatara.buffer:buffer-modified-p b))
           (tuatara.buffer:buffer-redo b)
           (false (tuatara.buffer:buffer-modified-p b))
           ;; typing grouped into one undo step
           (tuatara.buffer:buffer-insert b 4 "1")
           (tuatara.buffer:buffer-insert b 5 "2" :group t)
           (true (tuatara.buffer:buffer-modified-p b))
           (tuatara.buffer:buffer-undo b)
           (false (tuatara.buffer:buffer-modified-p b))
           ;; a whole-text swap
           (tuatara.buffer:buffer-swap-text b (tuatara.text:string->rope "zz")
                                            (lambda (p bias) (declare (ignore bias)) (min p 2))
                                            (lambda (p bias) (declare (ignore bias)) (min p 4)))
           (true (tuatara.buffer:buffer-modified-p b))
           (tuatara.buffer:buffer-undo b)
           (false (tuatara.buffer:buffer-modified-p b))
           (is string= "xabc" (tuatara.buffer:buffer-string b)))
      (tuatara.buffer:kill-buffer b))))

(define-test (buffer kill-goes-on-past-a-failing-function)
  ;; a function run on killing that fails leaves the others run and the buffer gone, its error said after
  (let* ((b (tuatara.buffer:make-buffer "*failing kill*" :text "x"))
         (ran '())
         (tuatara.buffer:*kill-buffer-functions*
           (list (lambda (buffer) (push :first ran) buffer)
                 (lambda (buffer) (error "no such mount for ~a" (tuatara.buffer:buffer-name buffer)))
                 (lambda (buffer) (push :last ran) buffer))))
    (fail (tuatara.buffer:kill-buffer b) error)
    (is equal '(:last :first) ran)
    (false (tuatara.buffer:live-buffer-p b))
    (false (member b tuatara.buffer:*buffers*))))

(define-test (buffer kill-gone-after-quit)
  ;; C-g in a function run on killing stops the others, and the buffer is gone all the same
  (let* ((b (tuatara.buffer:make-buffer "*quit while killed*" :text "x"))
         (ran '())
         (tuatara.buffer:*kill-buffer-functions*
           (list (lambda (buffer) (declare (ignore buffer)) (error 'tuatara.command:quit))
                 (lambda (buffer) (push :after ran) buffer))))
    (fail (tuatara.buffer:kill-buffer b) tuatara.command:quit)
    (false ran)
    (false (tuatara.buffer:live-buffer-p b))
    (false (member b tuatara.buffer:*buffers*))))

;;; The undo limit

(define-test (buffer undo-of-swap-then-edit-in-one-group)
  ;; a whole-text swap and an edit after it made one group undo together, point left where
  ;; the swap taken back last moves it, never at a place only the longer text had
  (with-test-buffer (b "*undo swap edit*" :text "abc")
    (let ((since (tuatara.buffer:buffer-undo-stack b)))
      (tuatara.buffer:buffer-swap-text b (tuatara.text:string->rope "abcdefgh")
                                       (lambda (p bias) (declare (ignore bias)) p)
                                       (lambda (p bias) (declare (ignore bias)) (min p 3)))
      (tuatara.buffer:buffer-insert b 7 "Q")
      (tuatara.buffer:merge-undo-groups b since)
      (true (tuatara.buffer:buffer-undo b))
      (is string= "abc" (tuatara.buffer:buffer-string b))
      (true (<= (tuatara.buffer:buffer-point b) 3)))))

(defun recounted-undo-octets (buffer)
  "What BUFFER's undo and redo stacks hold, counted afresh batch by batch."
  (loop for group in (append (tuatara.buffer:buffer-undo-stack buffer) (tuatara.buffer:buffer-redo-stack buffer))
        sum (loop for batch in group
                  for swap = (tuatara.text:batch-swap batch)
                  sum (if swap
                          (tuatara.buffer::swap-held-octets swap)
                          (tuatara.text:batch-octets batch)))))

(defun hundred-octets-at-end (buffer)
  "Put a hundred x at the end of BUFFER, an undo group of its own."
  (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer) (make-string 100 :initial-element #\x)))

(define-test (buffer undo-limit-lets-go-oldest)
  ;; each insertion holds 256 octets: past 1300 the oldest go until at most 975 is held
  (let ((tuatara.buffer:*undo-limit* 1300) (tuatara.buffer:*undo-let-go-functions* '()))
    (with-test-buffer (b "*undo limit*" :text "start")
      (let ((texts (list (tuatara.buffer:buffer-string b))))
        (loop repeat 10 do (hundred-octets-at-end b) (push (tuatara.buffer:buffer-string b) texts))
        (is = 4 (length (tuatara.buffer:buffer-undo-stack b)))
        (is = (recounted-undo-octets b) (tuatara.buffer:buffer-undo-octets b))
        (true (<= (tuatara.buffer:buffer-undo-octets b) 1300))
        ;; the four newest undo, the fifth is gone
        (loop for i from 1 to 4
              do (true (tuatara.buffer:buffer-undo b))
                 (is string= (nth i texts) (tuatara.buffer:buffer-string b)))
        (false (tuatara.buffer:buffer-undo b))
        (is string= (nth 4 texts) (tuatara.buffer:buffer-string b))
        (is = (recounted-undo-octets b) (tuatara.buffer:buffer-undo-octets b))
        (loop repeat 4 do (true (tuatara.buffer:buffer-redo b)))
        (is string= (first texts) (tuatara.buffer:buffer-string b))
        (is = (recounted-undo-octets b) (tuatara.buffer:buffer-undo-octets b))))))

(define-test (buffer undo-redo-at-many-places-round-trips)
  ;; edits at many places, some typed on into one group, undone and redone at random: the text is always
  ;; the one the history stands at, and what the stacks hold is what their batches hold
  (let ((*random-state* (sb-ext:seed-random-state 1306)) (tuatara.buffer:*undo-limit* nil))
    (with-test-buffer (b "*undo at places*" :text (random-text 200))
      (let ((done (list (tuatara.buffer:buffer-string b))) (undone '()))
        (dotimes (step 200)
          (case (random 4)
            (0 (when (tuatara.buffer:buffer-undo b)
                 (push (pop done) undone)))
            (1 (when (tuatara.buffer:buffer-redo b)
                 (push (pop undone) done)))
            (t (let ((s (tuatara.buffer:buffer-string b)))
                 (multiple-value-bind (edits expected) (if (zerop (random 2)) (random-batch s) (random-shared-batch s))
                   (when (plusp (length edits))
                     (let ((group (and (rest done) (zerop (random 3)))))
                       (tuatara.buffer:buffer-edit b edits :group group)
                       ;; typed on into the newest group: one undo takes both back
                       (when group (pop done))
                       (push expected done)
                       (setf undone '())))))))
          (is string= (first done) (tuatara.buffer:buffer-string b))
          (is = (recounted-undo-octets b) (tuatara.buffer:buffer-undo-octets b)))))))

(define-test (buffer redo-counts-empty-inserts-alike)
  ;; deletions at four places, each with an empty insert of its own, as a rewrite to nothing gives them; a
  ;; change after; both taken back and the first made again: the count is what the batches hold
  (let ((tuatara.buffer:*undo-limit* nil))
    (with-test-buffer (b "*redo empty inserts*" :text "a1b2c3d4e5")
      (tuatara.buffer:buffer-edit b (coerce (loop for k below 4
                                                  collect (tuatara.text:make-edit
                                                           (+ 1 (* 2 k)) (+ 2 (* 2 k))
                                                           (make-array 0 :element-type '(unsigned-byte 8))))
                                            'simple-vector))
      (tuatara.buffer:buffer-insert b 0 "x")
      (true (tuatara.buffer:buffer-undo b))
      (true (tuatara.buffer:buffer-undo b))
      (true (tuatara.buffer:buffer-redo b))
      (is string= "abcde5" (tuatara.buffer:buffer-string b))
      (is = (recounted-undo-octets b) (tuatara.buffer:buffer-undo-octets b)))))

(define-test (buffer undo-of-one-deletion-copies-it-once)
  ;; one large deletion taken back puts back the octets it kept, not a copy of them: one more octet deleted
  ;; makes its u about one octet more (two before)
  (let ((tuatara.buffer:*undo-limit* nil))
    (flet ((undo-cost (size)
             (with-test-buffer (b "*one deletion*" :text (make-string (+ size 1000) :initial-element #\a))
               (tuatara.buffer:buffer-edit b (vector (tuatara.text:make-edit 500 (+ 500 size))))
               (let ((before (bytes-consed)))
                 (true (tuatara.buffer:buffer-undo b))
                 (prog1 (- (bytes-consed) before)
                   (is = (+ size 1000) (tuatara.buffer:buffer-size b)))))))
      ;; the first u in the image does work of its own, once
      (undo-cost (* 2 1024 1024))
      (let ((small (undo-cost (* 2 1024 1024))) (large (undo-cost (* 4 1024 1024))))
        (true (< (/ (- large small) (* 2 1024 1024)) 1.5))))))

(define-test (buffer undo-and-redo-at-many-places-copy-little)
  ;; replacements of their own at many places, and one insert at many places, taken back and made again
  ;; ten times: the batch each u and redo makes keeps the octets the one before kept, not a copy joined
  ;; again, and the edits applied put in their parts of them and keep nothing of what they take away.
  ;; One more place costs replacements a u about 140 octets and a redo about 245 (290 and 455 when each
  ;; edit had copies of its own). Undo and redo fill in the same EDIT records again, so that one insert
  ;; at many places makes none a place
  (let ((tuatara.buffer:*undo-limit* nil))
    (flet ((costs (n edit)
             (with-test-buffer (b "*places*" :text (with-output-to-string (o) (loop repeat n do (write-string "ab" o))))
               (tuatara.buffer:buffer-edit b (coerce (loop for k below n collect (funcall edit k)) 'simple-vector))
               (let ((made (tuatara.buffer:buffer-string b)) (undo 0) (redo 0))
                 (dotimes (i 10)
                   (let ((before (bytes-consed)))
                     (true (tuatara.buffer:buffer-undo b))
                     (incf undo (- (bytes-consed) before))
                     (setf before (bytes-consed))
                     (true (tuatara.buffer:buffer-redo b))
                     (incf redo (- (bytes-consed) before))))
                 (is string= made (tuatara.buffer:buffer-string b))
                 (values (/ undo 10) (/ redo 10)))))
           (replacement (k)
             (tuatara.text:make-edit (* 2 k) (1+ (* 2 k))
                                     (tuatara.text:string-octets
                                      (concatenate 'string (string (code-char (+ 97 (mod k 26))))
                                                   (make-string 119 :initial-element #\z))))))
      (let ((x (tuatara.text:string-octets "x")))
        (flet ((insert (k) (tuatara.text:make-edit (* 2 k) (* 2 k) x))
               (per-place (edit)
                 ;; the first u and redo in the image do work of their own, once
                 (costs 1000 edit)
                 (multiple-value-bind (undo-few redo-few) (costs 1000 edit)
                   (multiple-value-bind (undo-many redo-many) (costs 2000 edit)
                     (values (/ (- undo-many undo-few) 1000) (/ (- redo-many redo-few) 1000))))))
          (multiple-value-bind (undo redo) (per-place #'replacement)
            (true (< undo 200) "~,1f octets a place for a u" undo)
            (true (< redo 320) "~,1f octets a place for a redo" redo))
          ;; one insert at 4,000 places: a u and a redo make far less than a record a place (main made
          ;; about 617 and 141 KB; with a record a place they made about 90 and 84 octets a place)
          (costs 4000 #'insert)
          (multiple-value-bind (undo redo) (costs 4000 #'insert)
            (true (< undo 300000) "~:d octets a u" undo)
            (true (< redo 60000) "~:d octets a redo" redo)))))))

(define-test (buffer undo-limit-keeps-newest-group)
  ;; a change larger than the limit is kept whole, and undoes
  (let ((tuatara.buffer:*undo-limit* 100) (tuatara.buffer:*undo-let-go-functions* '()))
    (with-test-buffer (b "*undo limit*" :text "abc")
      (tuatara.buffer:buffer-insert b 0 "y")
      (tuatara.buffer:buffer-insert b 0 (make-string 1000 :initial-element #\z))
      (is = 1 (length (tuatara.buffer:buffer-undo-stack b)))
      (let ((held (tuatara.buffer:buffer-undo-octets b)))
        (is = (recounted-undo-octets b) held)
        (true (< 1000 held 1200)))
      (true (tuatara.buffer:buffer-undo b))
      (is string= "yabc" (tuatara.buffer:buffer-string b))
      (false (tuatara.buffer:buffer-undo b)))))

(define-test (buffer undo-limit-nil-keeps-everything)
  (let ((tuatara.buffer:*undo-limit* nil))
    (with-test-buffer (b "*undo limit*" :text "start")
      (loop repeat 200 do (hundred-octets-at-end b))
      (is = 200 (length (tuatara.buffer:buffer-undo-stack b)))
      (loop while (tuatara.buffer:buffer-undo b))
      (is string= "start" (tuatara.buffer:buffer-string b)))))

(define-test (buffer undo-limit-said-once)
  ;; the buffer's oldest changes let go many times over, said the first time only
  (let* ((said '())
         (tuatara.buffer:*undo-limit* 500)
         (tuatara.buffer:*undo-let-go-functions* (list (lambda (buffer)
                                                         (push (tuatara.buffer:buffer-name buffer) said)))))
    (with-test-buffer (b "*undo limit said*" :text "")
      (loop repeat 50 do (hundred-octets-at-end b))
      (is equal '("*undo limit said*") said))))

(define-test (buffer undo-held-matches-recount)
  ;; random edits, undo, redo, merges, swaps and splices: the running count of what undo holds
  ;; is always what counting its batches afresh gives, and keeps within the limit
  (dolist (limit '(nil 3000))
    (let ((tuatara.buffer:*undo-limit* limit)
          (tuatara.buffer:*undo-let-go-functions* '())
          (*random-state* (sb-ext:seed-random-state 41)))
      (with-test-buffer (b "*undo count*" :text (make-string 500 :initial-element #\a))
        (let ((since (tuatara.buffer:buffer-undo-stack b)))
          (loop repeat 400
                for size = (tuatara.buffer:buffer-size b)
                for at = (random (1+ size))
                for to = (min size (+ at (random 40)))
                do (case (random 9)
                     (0 (tuatara.buffer:buffer-insert b at (make-string (1+ (random 30)) :initial-element #\b)))
                     (1 (tuatara.buffer:buffer-insert b at "c" :group t))
                     (2 (tuatara.buffer:buffer-delete b at to))
                     (3 (tuatara.buffer:buffer-replace b at to "dd"))
                     (4 (tuatara.buffer:buffer-undo b))
                     (5 (tuatara.buffer:buffer-redo b))
                     (6 (tuatara.buffer:merge-undo-groups b since)
                        (setf since (tuatara.buffer:buffer-undo-stack b)))
                     (7 (let ((new (concatenate 'string (tuatara.buffer:buffer-string b) "e")) (old size))
                          (tuatara.buffer:buffer-swap-text b (tuatara.text:string->rope new)
                                                           (lambda (p bias) (declare (ignore bias)) p)
                                                           (lambda (p bias) (declare (ignore bias)) (min p old)))))
                     (8 (tuatara.buffer:buffer-splice b at to (tuatara.text:string->rope "ff"))))
                   (is = (recounted-undo-octets b) (tuatara.buffer:buffer-undo-octets b))
                   (when limit
                     (true (or (<= (tuatara.buffer:buffer-undo-octets b) limit)
                               (null (rest (tuatara.buffer:buffer-undo-stack b)))))))
          (unless limit
            (loop while (tuatara.buffer:buffer-undo b))
            (is string= (make-string 500 :initial-element #\a) (tuatara.buffer:buffer-string b))))))))

(define-test (buffer change-where-begun-past-many-keys)
  ;; a job's change laid out where it began, with keys typed meanwhile each its own step: the
  ;; time grows with the number of keys, not as a power of it nor as its square, and undo then
  ;; takes back the keys one by one before the change
  (flet ((seconds (keys)
           (with-test-buffer (b "*typed meanwhile*" :text "abcdef")
             (let* ((since (tuatara.buffer:buffer-undo-stack b))
                    (begun (tuatara.buffer:buffer-text b))
                    (rope (tuatara.text:splice-rope begun 0 3 (tuatara.text:string->rope "ABC")))
                    (same (lambda (p bias) (declare (ignore bias)) p)))
               (dotimes (i keys)
                 (tuatara.buffer:buffer-insert b (tuatara.buffer:buffer-size b) "x"))
               (let ((final (tuatara.text:string->rope (concatenate 'string
                                                                    "ABCdef"
                                                                    (make-string keys :initial-element #\x))))
                     (start (monotonic-seconds)))
                 (is eq :where-begun (tuatara.buffer:buffer-take-in-job-result
                                      b final same same
                                      :since since :begun (tuatara.text:make-swap begun rope same same)))
                 (prog1 (- (monotonic-seconds) start)
                   (is = (1+ keys) (length (tuatara.buffer:buffer-undo-stack b)))
                   (loop repeat keys do (tuatara.buffer:buffer-undo b))
                   (is string= "ABCdef" (tuatara.buffer:buffer-string b))))))))
    (seconds 10)
    (let ((ten (seconds 10)) (twenty (seconds 20)))
      (when (true (< twenty (+ 0.05 (* 4 ten))) "10 keys ~,3f s, 20 keys ~,3f s" ten twenty)
        (let ((thousand (seconds 1000)) (four-thousand (seconds 4000)))
          (true (< four-thousand
                   (+ 0.02 (* 8 thousand))) "1,000 keys ~,3f s, 4,000 keys ~,3f s" thousand four-thousand))))))

(define-test (buffer carry-past-a-batch-grows-with-its-edits)
  ;; a batch of edits made while a job ran is carried past the pieces an earlier batch left in a
  ;; time growing with the edits and pieces, not with their product
  (flet ((carry-time (count)
           (flet ((batch (step offset)
                    (let ((text (make-string (+ offset (* count step)) :initial-element #\a)))
                      (nth-value 1 (tuatara.text:edits-batch
                                    (tuatara.text:make-rope text)
                                    (coerce (loop with x = (tuatara.text:string-octets "x")
                                                  for i below count
                                                  for at = (+ offset (* i step))
                                                  collect (tuatara.text:make-edit at at x))
                                            'simple-vector))))))
             (let ((pieces (tuatara.buffer::carry-pieces)) (same (lambda (p bias) (declare (ignore bias)) p)))
               (tuatara.buffer::carry-pieces-past pieces same (batch 20 0))
               (let ((start (thread-cpu-time)))
                 (tuatara.buffer::carry-pieces-past pieces same (batch 21 5))
                 (prog1 (- (thread-cpu-time) start)
                   (true (> (fill-pointer pieces) (* 3 count)) "pieces after two batches of ~:d" count)))))))
    (carry-time 1000)
    (let ((few (max 1 (carry-time 4000))) (many (carry-time 16000)))
      (true (< many (* 8 few)) "~:d for 16,000 edits against ~:d for 4,000 (internal time units)" many few))))

(define-test (buffer undo-limit-change-where-begun)
  ;; with a limit, a job's change laid out where it began still undoes right: the edits made
  ;; meanwhile first, then the job's change; of the history under it the oldest let go, never
  ;; the part a place in the history stands on
  (let ((tuatara.buffer:*undo-limit* 2000) (tuatara.buffer:*undo-let-go-functions* '()))
    (with-test-buffer (b "*undo where begun*" :text "abcdef")
      (loop repeat 5 do (hundred-octets-at-end b))
      (let* ((since (tuatara.buffer:buffer-undo-stack b))
             (place (tuatara.buffer:make-undo-place b))
             (begun-string (tuatara.buffer:buffer-string b))
             (done-string (concatenate 'string "ABC" (subseq begun-string 3)))
             (same (lambda (p bias) (declare (ignore bias)) p)))
        ;; edits meanwhile take it past the limit: three of the oldest go, the place stays
        (tuatara.buffer:buffer-insert b 0 "Z")
        (loop repeat 4 do (hundred-octets-at-end b))
        (is = 7 (length (tuatara.buffer:buffer-undo-stack b)))
        (let* ((begun (tuatara.buffer:buffer-text-at b since))
               (rope (tuatara.text:splice-rope begun 0 3 (tuatara.text:string->rope "ABC")))
               (now (tuatara.buffer:buffer-string b))
               (final (tuatara.text:string->rope (concatenate 'string "ZABC" (subseq now 4)))))
          (true begun)
          (tuatara.buffer:forget-undo-place b place)
          (is eq :where-begun (tuatara.buffer:buffer-take-in-job-result
                               b final same same :since since :begun (tuatara.text:make-swap begun rope same same)))
          (is = (recounted-undo-octets b) (tuatara.buffer:buffer-undo-octets b))
          (true (<= (tuatara.buffer:buffer-undo-octets b) 2000))
          (loop repeat 5 do (true (tuatara.buffer:buffer-undo b)))
          (is string= done-string (tuatara.buffer:buffer-string b))
          (true (tuatara.buffer:buffer-undo b))
          (is string= begun-string (tuatara.buffer:buffer-string b))
          (loop repeat 2 do (true (tuatara.buffer:buffer-undo b)))
          (false (tuatara.buffer:buffer-undo b))
          (loop repeat 8 do (true (tuatara.buffer:buffer-redo b)))
          (is string= (tuatara.text:rope-string final) (tuatara.buffer:buffer-string b)))))))

(define-test (buffer undo-point-whatever-change-functions-do)
  ;; point after an undo stands where the change taken back began, though a function told of the change
  ;; takes back a change in another buffer meanwhile
  (with-test-buffer (a "*undo point a*" :text "0123456789")
    (with-test-buffer (b "*undo point b*" :text "abcdefghij")
      (tuatara.buffer:buffer-edit a (vector (tuatara.text:make-edit 5 5 (tuatara.text:string-octets "x"))))
      (tuatara.buffer:buffer-edit b (vector (tuatara.text:make-edit 0 0 (tuatara.text:string-octets "y"))))
      (push (lambda (buffer batch)
              (declare (ignore buffer batch))
              (when (tuatara.buffer:buffer-undo-stack b) (tuatara.buffer:buffer-undo b)))
            (tuatara.buffer:buffer-change-functions a))
      (true (tuatara.buffer:buffer-undo a))
      (is string= "0123456789" (tuatara.buffer:buffer-string a))
      (is string= "abcdefghij" (tuatara.buffer:buffer-string b))
      (is = 5 (tuatara.buffer:buffer-point a)))))

(define-test (buffer carried-changes-keep-their-inserts)
  ;; changes made while a job ran, carried onto its result laid out where it began, keep the
  ;; octets they put in as they were kept, not copies of them
  (let ((same (lambda (p bias) (declare (ignore bias)) p)))
    (with-test-buffer (b "*carried inserts*" :text "abcdef")
      (let ((since (tuatara.buffer:buffer-undo-stack b)))
        (tuatara.buffer:buffer-edit b (vector (tuatara.text:make-edit 4 4 (tuatara.text:string-octets "one"))
                                              (tuatara.text:make-edit 6 6 (tuatara.text:string-octets "two"))))
        (let* ((made (first (first (tuatara.buffer:buffer-undo-stack b))))
               (begun (tuatara.buffer:buffer-text-at b since))
               (rope (tuatara.text:splice-rope begun 0 3 (tuatara.text:string->rope "ABC")))
               (final (tuatara.text:string->rope "ABCdoneeftwo")))
          (is eq :where-begun (tuatara.buffer:buffer-take-in-job-result
                               b final same same :since since :begun (tuatara.text:make-swap begun rope same same)))
          (is string= "ABCdoneeftwo" (tuatara.buffer:buffer-string b))
          (let ((carried (find-if (lambda (batch) (and (not (eq batch made)) (null (tuatara.text:batch-swap batch))
                                                       (= 2 (tuatara.text:batch-edit-count batch))))
                                  (apply #'append (tuatara.buffer:buffer-undo-stack b)))))
            (true carried)
            (is eq (tuatara.text::batch-inserts made) (tuatara.text::batch-inserts carried))))))))

(define-test (buffer job-result-checked-against-changes-carried)
  ;; a result that the changes made meanwhile do not lead to, though as long, goes on top, not where the job began
  (let ((same (lambda (p bias) (declare (ignore bias)) p)))
    (with-test-buffer (b "*job against changes*" :text "abcdef")
      (let* ((since (tuatara.buffer:buffer-undo-stack b))
             (begun (tuatara.buffer:buffer-text b))
             (rope (tuatara.text:splice-rope begun 0 3 (tuatara.text:string->rope "ABC"))))
        (tuatara.buffer:buffer-insert b 6 "x")
        (is eq :on-top (tuatara.buffer:buffer-take-in-job-result
                        b (tuatara.text:string->rope "ABCdefy") same same
                        :since since :begun (tuatara.text:make-swap begun rope same same)))
        (true (tuatara.buffer:buffer-undo b))
        (is string= "abcdefx" (tuatara.buffer:buffer-string b)))))
  ;; two versions of a large text made from one are compared by what differs between them
  (let* ((large (tuatara.text:string->rope (make-string (* 1024 1024) :initial-element #\a)))
         (one (tuatara.text:splice-rope large 500000 500001 (tuatara.text:string->rope "b")))
         (other (tuatara.text:splice-rope large 500000 500001 (tuatara.text:string->rope "b"))))
    (true (tuatara.text:ropes-same-octets-p one other))
    (false (tuatara.text:ropes-same-octets-p
            one (tuatara.text:splice-rope other 900000 900001 (tuatara.text:string->rope "c"))))
    (false (tuatara.text:ropes-same-octets-p one large))))

(define-test (buffer take-in-job-result-on-top)
  ;; a job's result goes on top, one step, when its history was undone past where it began
  ;; or it says nothing of where it began; with JOIN it is one step with the change under it
  (let ((same (lambda (p bias) (declare (ignore bias)) p)))
    (with-test-buffer (b "*job on top*" :text "abcdef")
      (tuatara.buffer:buffer-insert b 6 "x")
      (let* ((since (tuatara.buffer:buffer-undo-stack b))
             (begun (tuatara.buffer:buffer-text b))
             (rope (tuatara.text:splice-rope begun 0 3 (tuatara.text:string->rope "ABC"))))
        (true (tuatara.buffer:buffer-undo b))
        (let ((final (tuatara.text:string->rope "ABCdef")))
          (is eq :on-top (tuatara.buffer:buffer-take-in-job-result
                          b final same same :since since :begun (tuatara.text:make-swap begun rope same same)))
          (is string= "ABCdef" (tuatara.buffer:buffer-string b))
          (true (tuatara.buffer:buffer-undo b))
          (is string= "abcdef" (tuatara.buffer:buffer-string b)))))
    (with-test-buffer (b "*job joined on top*" :text "abcdef")
      (tuatara.buffer:buffer-insert b 0 "Z")
      (let ((since (tuatara.buffer:buffer-undo-stack b)))
        (is eq :on-top (tuatara.buffer:buffer-take-in-job-result
                        b (tuatara.text:string->rope "Zabcdef!") same same :since since :join t))
        (is = 1 (length (tuatara.buffer:buffer-undo-stack b)))
        (true (tuatara.buffer:buffer-undo b))
        (is string= "abcdef" (tuatara.buffer:buffer-string b))))
    (with-test-buffer (b "*job without a place*" :text "abc")
      (is eq :on-top (tuatara.buffer:buffer-take-in-job-result b (tuatara.text:string->rope "ABC") same same))
      (true (tuatara.buffer:buffer-undo b))
      (is string= "abc" (tuatara.buffer:buffer-string b)))))

(define-test (buffer text-put-by-lines)
  ;; a buffer's text made another, only the lines between those both begin and end with compared,
  ;; whatever the ends: changed at the start, in the middle or at the end, one the other and more,
  ;; no line end at the last line, empty, lines repeated; the edits alone, applied to the old text,
  ;; give the new
  (flet ((check (old new)
           (with-test-buffer (b "*put*" :text old)
             (tuatara.defaults::put-text-by-lines b (tuatara.buffer:buffer-text b) new)
             (is string= new (tuatara.buffer:buffer-string b) "~s to ~s" old new))
           (let ((rope (tuatara.text:string->rope old)))
             (is string= new (tuatara.text:rope-string
                              (tuatara.text:apply-edits rope (tuatara.defaults::line-edits rope new)))))))
    (let ((lines (format nil "~{line ~d~%~}" (loop for i below 50 collect i))))
      (check lines lines)
      (check lines (cl-ppcre:regex-replace "line 25" lines "line twenty-five"))
      (check lines (concatenate 'string "first" (string #\Newline) lines))
      (check lines (subseq lines (1+ (position #\Newline lines))))
      (check lines (concatenate 'string lines "last"))
      (check lines (concatenate 'string lines "last" (string #\Newline)))
      (check lines (subseq lines 0 (- (length lines) 8)))
      (check (concatenate 'string lines "tail") (concatenate 'string lines "tale"))
      (check (concatenate 'string lines "tail") lines)
      (check lines "")
      (check "" lines)
      (check (format nil "a~%b~%a~%b~%") (format nil "a~%b~%c~%a~%b~%"))
      (check (format nil "x~%same~%same~%") (format nil "y~%same~%same~%same~%"))
      (check (format nil "same~%same~%x~%") (format nil "same~%y~%same~%x~%"))
      (check (format nil "ab") (format nil "abc"))
      (check (format nil "abc") (format nil "ab"))
      (check (format nil "a~%") (format nil "a"))
      (check (format nil "a") (format nil "a~%")))
    ;; a large text with a few lines changed: only those lines' edits
    (let* ((big (format nil "~{~a~%~}" (loop for i below 200000 collect (format nil "line ~d of the big text" i))))
           (changed (cl-ppcre:regex-replace "line 100000 of" big "line one hundred thousand of")))
      (with-test-buffer (b "*put-big*" :text big)
        (is = 1 (tuatara.defaults::put-text-by-lines b (tuatara.buffer:buffer-text b) changed))
        (is string= changed (tuatara.buffer:buffer-string b))))))

(define-test (buffer text-put-by-lines-given-edits)
  ;; edits worked out on a thread of their own are put in as one step to undo while the text is
  ;; the one they were worked out on; once it has changed, they are worked out again from it
  (let* ((old (format nil "one~%two~%three~%four~%"))
         (new (format nil "one~%2~%three~%4~%")))
    (with-test-buffer (b "*put-edits*" :text old)
      (let* ((rope (tuatara.buffer:buffer-text b))
             (edits (tuatara.defaults::line-edits rope new)))
        (is = 2 (tuatara.defaults::put-text-by-lines b rope nil :edits edits))
        (is string= new (tuatara.buffer:buffer-string b))
        (true (tuatara.buffer:buffer-undo b))
        (is string= old (tuatara.buffer:buffer-string b))
        (tuatara.buffer:buffer-insert b 0 "zero")
        (is = 2 (tuatara.defaults::put-text-by-lines b rope new :edits edits))
        (is string= new (tuatara.buffer:buffer-string b))
        (tuatara.buffer:buffer-insert b 0 "zero")
        (is = 0 (tuatara.defaults::put-text-by-lines b rope nil :edits edits))
        (is string= (concatenate 'string "zero" new) (tuatara.buffer:buffer-string b))))))

(define-test (buffer splice-keeps-before-anchors-before)
  ;; text spliced in at a place leaves what stays before it there before it, as a small edit does:
  ;; the mark, and the start of the part narrowed to, which then holds the text put in
  (let ((tuatara.buffer:*large-edit-octets* 4)
        (b (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "splice bias") :text "abcdefgh")))
    (unwind-protect
         (progn
           (setf (tuatara.buffer:buffer-mark b) 4)
           (tuatara.buffer:narrow-buffer b 4 8)
           (tuatara.buffer:buffer-insert b 4 (tuatara.text:string->rope "XXXXXXXX"))
           (is = 4 (tuatara.buffer:buffer-mark b))
           (is equal '(4 16) (multiple-value-list (tuatara.buffer:buffer-bounds b)))
           ;; at the end of the text a splice replaces: before what goes in
           (tuatara.buffer:widen-buffer b)
           (setf (tuatara.buffer:buffer-mark b) 12)
           (tuatara.buffer:buffer-replace b 4 12 (tuatara.text:string->rope "YYYYYYYYYY"))
           (is = 4 (tuatara.buffer:buffer-mark b)))
      (tuatara.buffer:kill-buffer b))))

(define-test (buffer no-edits-change-nothing)
  (let ((b (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "no edits") :text "abc")))
    (unwind-protect
         (let ((version (tuatara.buffer:buffer-version b)))
           (is = 0 (length (tuatara.buffer:buffer-edit b #())))
           (is eq version (tuatara.buffer:buffer-version b))
           (false (tuatara.buffer:buffer-modified-p b))
           (false (tuatara.buffer:buffer-undo-stack b)))
      (tuatara.buffer:kill-buffer b))))

(define-test (buffer undo-of-a-splice-outside-said)
  ;; undoing a change outside the part shown says so, whether it was an edit or a splice; one
  ;; inside does not
  (flet ((outside (large start end narrow-start narrow-end)
           (let ((tuatara.buffer:*large-edit-octets* (if large 2 (* 64 1024 1024)))
                 (b (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "undo outside")
                                                :text "0123456789abcdef")))
             (unwind-protect
                  (progn (tuatara.buffer:buffer-delete b start end)
                         (tuatara.buffer:narrow-buffer b narrow-start narrow-end)
                         (nth-value 1 (tuatara.buffer:buffer-undo b)))
               (tuatara.buffer:kill-buffer b)))))
    (true (outside nil 0 4 6 10))
    (true (outside t 0 4 6 10))
    (false (outside nil 6 7 2 10))))

(define-test (buffer splice-asked-about-its-spans)
  ;; a splice shows the functions that may refuse an edit the spans it takes away, not the whole
  ;; text, and a refusal leaves the text as it was
  (let* ((tuatara.buffer:*large-edit-octets* 4)
         (seen '())
         (refuse nil)
         (tuatara.buffer:*before-edit-functions*
           (list (lambda (buffer edits)
                   (declare (ignore buffer))
                   (push (map 'list (lambda (e) (list (tuatara.text:edit-start e) (tuatara.text:edit-end e))) edits)
                         seen)
                   (when refuse (error "refused for a test")))))
         (b (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "splice asked") :text "0123456789abcdef")))
    (unwind-protect
         (progn
           (tuatara.buffer:buffer-delete b 2 10)
           (is equal '(((2 10))) seen)
           (is string= "01abcdef" (tuatara.buffer:buffer-string b))
           (setf refuse t)
           (fail (tuatara.buffer:buffer-delete b 1 7))
           (is string= "01abcdef" (tuatara.buffer:buffer-string b)))
      (tuatara.buffer:kill-buffer b))))

(define-test (buffer lines-sharing-a-hash-still-differ)
  ;; two lines whose hashes are made the same are still two lines: the differences are found by the
  ;; text, for the edits that change a buffer and for the lines a diff shows
  (flet ((alike (function &rest arguments)
           (let ((hashes (apply function arguments)))
             (make-array (length hashes) :element-type 'fixnum :initial-element 7))))
    (sb-int:encapsulate 'tuatara.defaults::rope-line-hashes 'alike #'alike)
    (sb-int:encapsulate 'tuatara.defaults::string-hashes 'alike #'alike)
    (unwind-protect
         (let* ((old (format nil "one~%two~%three~%"))
                (new (format nil "one~%2~%three~%"))
                (rope (tuatara.text:string->rope old)))
           (is string= new (tuatara.text:rope-string
                            (tuatara.text:apply-edits rope (tuatara.defaults::line-edits rope new))))
           (is equal '((:removed "two") (:added "2"))
               (tuatara.defaults::line-diff '("one" "two" "three") '("one" "2" "three")))
           (true (search "-two" (tuatara.defaults::unified-diff '("one" "two" "three") '("one" "2" "three")))))
      (sb-int:unencapsulate 'tuatara.defaults::rope-line-hashes 'alike)
      (sb-int:unencapsulate 'tuatara.defaults::string-hashes 'alike))))

(defun lengths-by-line (text)
  "How many characters each line of TEXT, a rope, holds, in order."
  (loop with start = 0
        for end = (tuatara.text:rope-line-end text start)
        collect (nth-value 1 (tuatara.buffer::rope-line-column text end))
        until (= end (tuatara.text:rope-octet-length text))
        do (setf start (1+ end))))

(defun lengths-after-edits (lengths edits)
  "LENGTHS, how many characters each line held (LENGTHS-BY-LINE), as EDITS,
told of one change (FOLLOW-EDITS), leave them; NIL for a line EDITS alone do
not tell the length of."
  (loop for at from (- (length edits) 6) downto 0 by 6
        do (destructuring-bind (first-line first-column last-line last-column lines columns)
               (coerce (subseq edits at (+ at 6)) 'list)
             (let ((rest (let ((length (nth last-line lengths))) (and length (- length last-column)))))
               (setf lengths (append (subseq lengths 0 first-line)
                                     (if (zerop lines)
                                         (list (and rest (+ first-column columns rest)))
                                         (append (make-list lines) (list (and rest (+ columns rest)))))
                                     (nthcdr (1+ last-line) lengths))))))
  lengths)

(defun octets-of-list (list)
  "The octets of LIST, a list of them, as an octet vector."
  (coerce list 'tuatara.text:octets))

(define-test (buffer edits-followed-beside-raw-octets)
  ;; edits beside octets that are no whole characters, which join with what is put in or part, touching each
  ;; other and the ends of the text: every change is told, and the columns told add up to the lines' own lengths,
  ;; as they do for whole characters
  (let ((random (sb-ext:seed-random-state 2323)) (trials 1500))
    (dolist (alphabet '(#(97 98 10 13) #(97 10 #xC3 #xA9 #xE2 #x82 #xAC) #(#xF0 #x9F #x98 #x80 97)
                        #(97 #xE2 #x82 #xAC #x80 #x80) #(#xE2 #x82 #x82 #xAC 13 10)))
      (flet ((text (most)
               (map-into (tuatara.text:make-octets (random most random))
                         (lambda () (aref alphabet (random (length alphabet) random))))))
        (let ((wrong '()) (untold '()) (told-whole 0) (checked 0))
          (dotimes (trial trials)
            (with-test-buffer (b "*raw-follow*" :text (text 12))
              (tuatara.buffer:ensure-indexed b)
              (let* ((text (tuatara.buffer:buffer-text b)) (lengths (lengths-by-line text)) (told nil)
                     (size (tuatara.text:rope-octet-length text))
                     (starts (loop for i from 0 to size when (tuatara.text:char-boundary-p text i) collect i))
                     ;; places in order, a place twice making two edits touch; the text's ends often among them
                     (places (sort (loop repeat (* 2 (1+ (random 3 random)))
                                         collect (case (random 6 random)
                                                   (0 0)
                                                   (1 size)
                                                   (t (elt starts (random (length starts) random)))))
                                   #'<))
                     (edits (loop for (start end) on places by #'cddr
                                  for insert = (text 5)
                                  for last-end = -1 then previous
                                  for previous = end
                                  ;; two insertions at one place are one
                                  unless (and (= start end) (or (= start last-end) (zerop (length insert))))
                                    collect (tuatara.text:make-edit start end insert))))
                (when edits
                  (tuatara.buffer:follow-edits b (lambda (b edits) (declare (ignore b)) (setf told edits)))
                  (tuatara.buffer:buffer-edit b (coerce edits 'vector))
                  (cond ((eq told :all) (incf told-whole))
                        ((null told) (push (list (tuatara.text:rope-octets text) edits) untold))
                        (t (incf checked)
                           (let ((now (lengths-by-line (tuatara.buffer:buffer-text b)))
                                 (model (lengths-after-edits lengths told)))
                             (unless (and (= (length now) (length model))
                                          (every (lambda (m n) (or (null m) (= m n))) model now))
                               (push (list (tuatara.text:rope-octets text) edits told) wrong)))))))))
          (false untold "~d changes never told, one ~s" (length untold) (first untold))
          (false wrong "~d changes told wrong, one ~s" (length wrong) (first wrong))
          ;; most changes are told edit by edit and checked; the whole text seldom, never for whole characters
          (true (> checked (floor trials 2)) "~d of ~d changes checked" checked trials)
          (true (< told-whole (if (= 13 (aref alphabet 3)) 1 (floor trials 4))) "~d told as the whole text"
                told-whole)))))
  ;; one character made of what two touching edits put in: told, as the whole text or edit by edit
  (with-test-buffer (b "*raw-follow*" :text "ab")
    (tuatara.buffer:ensure-indexed b)
    (let ((told nil))
      (tuatara.buffer:follow-edits b (lambda (b edits) (declare (ignore b)) (setf told edits)))
      (tuatara.buffer:buffer-edit b (vector (tuatara.text:make-edit 0 1 (octets-of-list '(#xE2)))
                                            (tuatara.text:make-edit 1 2 (octets-of-list '(#x82 #xAC)))))
      (is equal (string (code-char #x20AC)) (tuatara.buffer:buffer-string b))
      (true told))))

(define-test (buffer edits-followed-whole-after-a-failure)
  ;; a change whose lines and columns cannot be worked out is told as the whole text; and after a follower failed,
  ;; the change after is told to it as the whole text, as those it missed were never told
  (with-test-buffer (b "*follow-failing*" :text (format nil "ab~%cd~%"))
    (tuatara.buffer:ensure-indexed b)
    (let ((told '()) (fail-next t))
      (tuatara.buffer:follow-edits b (lambda (b edits) (declare (ignore b))
                                       (push edits told)
                                       (when fail-next (setf fail-next nil) (error "a follower gone wrong"))))
      (let ((tuatara.runtime:*hook-failures-said* nil))
        (tuatara.buffer:buffer-insert b 0 "x")
        (tuatara.buffer:buffer-insert b 0 "y"))
      (is equal :all (first told))
      (is = 2 (length told))
      (setf told '())
      (sb-int:encapsulate 'tuatara.buffer::batch-line-edits 'failing
                          (lambda (function &rest arguments)
                            (declare (ignore function arguments))
                            (error "no lines and columns")))
      (unwind-protect (let ((tuatara.runtime:*hook-failures-said* nil))
                        (tuatara.buffer:buffer-insert b 0 "z"))
        (sb-int:unencapsulate 'tuatara.buffer::batch-line-edits 'failing))
      (is equal '(:all) told))))

