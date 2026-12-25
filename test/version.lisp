;;;; test/version.lisp --- Versions, position mapping and anchors.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defun map-position-slowly (position edits bias)
  "Oracle for MAP-POSITION: apply the edits one at a time, from the last to the
first so that earlier edits' positions stay valid, tracking POSITION through
each with the documented rules."
  (let ((delta-before (make-array (length edits) :element-type 'fixnum))
        (acc 0))
    (loop for k from 0 below (length edits)
          for e = (aref edits k)
          do (setf (aref delta-before k) acc)
             (incf acc (- (tuatara.text:edit-insert-length e) (tuatara.text:edit-delete-length e))))
    ;; Find the edits that "contain" the position and apply the rule for the relevant one.
    (let ((result position) (handled nil))
      (loop for k from (1- (length edits)) downto 0
            for e = (aref edits k)
            for start = (tuatara.text:edit-start e)
            for end = (tuatara.text:edit-end e)
            do (cond (handled)
                     ((> position end)
                      (setf result (+ position (aref delta-before k)
                                      (- (tuatara.text:edit-insert-length e) (tuatara.text:edit-delete-length e)))
                            handled t))
                     ((or (< start position) (and (eq bias :after) (= start position)))
                      (setf result (+ start (aref delta-before k)
                                      (if (eq bias :after) (tuatara.text:edit-insert-length e) 0))
                            handled t))))
      result)))

(define-test version
  :description "Versions link edits into a history; positions and anchors map forward through it.")

(defun collected-p (weak-pointer)
  "True when what WEAK-POINTER pointed at is let go after up to five full
collections, the stack scrubbed before each so that a value left behind by a
call returned from does not keep it."
  (loop repeat 5
        while (sb-ext:weak-pointer-value weak-pointer)
        do (sb-sys:scrub-control-stack)
           (sb-ext:gc :full t))
  (null (sb-ext:weak-pointer-value weak-pointer)))

(define-test (version map-position-matches-oracle)
  (let ((*random-state* (sb-ext:seed-random-state 1302)))
    (dotimes (round 40)
      (let* ((s (random-text 400))
             (v0 (tuatara.text:make-version (tuatara.text:string->rope s))))
        (multiple-value-bind (edits expected) (random-batch s)
          (declare (ignore expected))
          (multiple-value-bind (v1 batch) (tuatara.text:version-commit v0 edits)
            (let ((old-len (tuatara.text:rope-octet-length (tuatara.text:version-rope v0)))
                  (new-len (tuatara.text:rope-octet-length (tuatara.text:version-rope v1)))
                  (last-before -1) (last-after -1))
              (loop for p from 0 to old-len
                    do (let ((b (tuatara.text:map-position p batch :before))
                             (a (tuatara.text:map-position p batch :after)))
                         (is = (map-position-slowly p edits :before) b)
                         (is = (map-position-slowly p edits :after) a)
                         (true (<= 0 b new-len)) (true (<= 0 a new-len))
                         (true (<= b a) "before ~a should not exceed after ~a at ~a" b a p)
                         ;; monotonic in p
                         (true (>= b last-before)) (true (>= a last-after))
                         (setf last-before b last-after a))))))))))

(define-test (version anchors-follow-edits)
  (let* ((s "hello world")
         (v0 (tuatara.text:make-version (tuatara.text:string->rope s)))
         (a-before (tuatara.text:make-anchor v0 5))
         (a-after (tuatara.text:make-anchor v0 5 :bias :after))
         (a-end (tuatara.text:make-anchor v0 11))
         (v1 (tuatara.text:version-commit v0 (vector (tuatara.text:make-edit 5 5 (to-octets ", big")))))
         (v2 (tuatara.text:version-commit v1 (vector (tuatara.text:make-edit 0 6))))) ; delete "hello,"
    (is string= "hello, big world" (tuatara.text:rope-string (tuatara.text:version-rope v1)))
    (is string= " big world" (tuatara.text:rope-string (tuatara.text:version-rope v2)))
    (is = 5 (tuatara.text:anchor-position a-before v1))
    (is = 10 (tuatara.text:anchor-position a-after v1))
    (is = 16 (tuatara.text:anchor-position a-end v1))
    ;; resolving straight from v0 to v2 walks two batches
    (let ((fresh (tuatara.text:make-anchor v0 5 :bias :after)))
      (is = 4 (tuatara.text:anchor-position fresh v2)))
    (is = 0 (tuatara.text:anchor-position a-before v2))
    (is = 4 (tuatara.text:anchor-position a-after v2))
    (is = 10 (tuatara.text:anchor-position a-end v2))
    ;; versions are linked and only the current one accepts edits
    (is equal (list (tuatara.text:version-batch v1)) (tuatara.text:version-batches v0 v1))
    (false (tuatara.text:version-current-p v0))
    (true (tuatara.text:version-current-p v2))
    (fail (tuatara.text:version-commit v0 (vector (tuatara.text:make-edit 0 0 (to-octets "x")))))
    ;; undo edits of v2 restore v1's text
    (let ((v3 (tuatara.text:version-commit v2 (tuatara.text::batch-undo-edits (tuatara.text:version-batch v2)))))
      (is string= "hello, big world" (tuatara.text:rope-string (tuatara.text:version-rope v3))))
    ;; an anchor cannot be resolved against an unrelated version
    (fail (tuatara.text:anchor-position (tuatara.text:make-anchor v2 0) v0))
    (fail (tuatara.text:make-anchor v0 99))))

(define-test (version random-history)
  ;; many versions; anchors created at random points resolve to the same result
  ;; as resolving step by step
  (let* ((s (random-text 300))
         (v (tuatara.text:make-version (tuatara.text:string->rope s)))
         (versions (list v))
         (anchors '()))
    (dotimes (step 30)
      (multiple-value-bind (edits expected) (random-batch s)
        (setf v (tuatara.text:version-commit v edits) s expected)
        (push v versions)
        ;; anchors sit on character boundaries, as every caller's positions do
        (let ((offsets (byte-offsets s)))
          (push (cons (tuatara.text:make-anchor v (aref offsets (random (length offsets)))
                                                :bias (if (zerop (random 2)) :before :after))
                      v)
                anchors))))
    (let ((current v))
      (loop for (a . made-in) in anchors
            do (let* ((stepwise (let ((p (tuatara.text:anchor-position a made-in)))
                                  (dolist (batch (tuatara.text:version-batches made-in current) p)
                                    (setf p (tuatara.text:map-position p batch (tuatara.text:anchor-bias a))))))
                      (resolved (tuatara.text:anchor-position a current)))
                 (is = stepwise resolved)
                 (true (<= 0 resolved (tuatara.text:rope-octet-length (tuatara.text:version-rope current))))
                 (true (tuatara.text:char-boundary-p (tuatara.text:version-rope current) resolved)))))))

(define-test (version anchors-hold-no-text)
  ;; an anchor left unresolved keeps the edits made since, never the texts:
  ;; the rope it was made in, and a whole text swapped since, are let go
  (let* ((v (tuatara.text:make-version (tuatara.text:make-rope (make-string 100000 :initial-element #\a))))
         (anchor (tuatara.text:make-anchor v 5))
         (first-text (sb-ext:make-weak-pointer (tuatara.text:version-rope v))))
    (setf v (tuatara.text:version-commit v (list (tuatara.text:make-edit 0 0 (tuatara.text:string-octets "xy")))))
    (setf v (tuatara.text:version-swap v (tuatara.text:make-rope "whole")
                                       (lambda (p bias) (declare (ignore bias)) (min p 5))
                                       (lambda (p bias) (declare (ignore bias)) p)))
    (setf v (tuatara.text:version-commit v (list (tuatara.text:make-edit 0 0 (tuatara.text:string-octets "z")))))
    (true (collected-p first-text))
    (is = 6 (tuatara.text:anchor-position anchor v))))

;; an anchor left unresolved keeps no octet put in or taken away since, only
;; where the edits fell; the batches go once nothing else (undo) keeps them
(define-test (version anchors-hold-no-edited-text)
  (let* ((v (tuatara.text:make-version (tuatara.text:make-rope "abc")))
         (anchor (tuatara.text:make-anchor v 1))
         (insert (tuatara.text:make-octets 100000))
         (inserted (sb-ext:make-weak-pointer insert))
         (batch nil))
    (setf v (tuatara.text:version-commit v (list (tuatara.text:make-edit 0 0 insert)))
          insert nil)
    (setf batch (sb-ext:make-weak-pointer (tuatara.text:version-batch v)))
    (setf v (tuatara.text:version-commit v (list (tuatara.text:make-edit 0 100000))))
    (true (collected-p inserted))
    (false (sb-ext:weak-pointer-value batch))
    (is = 1 (tuatara.text:anchor-position anchor v))))

;; edit objects handed in a second time leave the first batch's undo as it was
(define-test (version edits-applied-again-keep-the-first-undo)
  (let* ((v0 (tuatara.text:make-version (tuatara.text:make-rope "aXb")))
         (edits (vector (tuatara.text:make-edit 1 2 (to-octets "1"))))
         (v1 (tuatara.text:version-commit v0 edits))
         (v2 (tuatara.text:version-commit v1 edits)))
    (is string= "a1b" (tuatara.text:rope-string (tuatara.text:version-rope v2)))
    (is string= "aXb" (tuatara.text:rope-string (tuatara.text:batch-rope-before (tuatara.text:version-batch v1)
                                                                               (tuatara.text:version-rope v1))))))

(defun versions-after (version)
  "Make versions after VERSION, which must be current: an edit, a swap of the
whole text, then an insertion of 100,000 octets, all let go once made. Weak
pointers to the first later text and to the octets inserted, made in a
frame of its own so that no copy of them stays in the caller's."
  (let* ((v1 (tuatara.text:version-commit version (list (tuatara.text:make-edit 0 0 (tuatara.text:string-octets "x")))))
         (later (sb-ext:make-weak-pointer (tuatara.text:version-rope v1)))
         (insert (tuatara.text:make-octets 100000))
         (inserted (sb-ext:make-weak-pointer insert)))
    (setf v1 (tuatara.text:version-swap v1 (tuatara.text:make-rope "whole") (lambda (p bias) (declare (ignore bias)) p)
                                        (lambda (p bias) (declare (ignore bias)) p)))
    (tuatara.text:version-commit v1 (list (tuatara.text:make-edit 0 0 insert)))
    (values later inserted)))

(define-test (version old-version-holds-no-later-text)
  ;; a version kept by a job holds its own text and the batches since, never a later text, nor what is put
  ;; in after a swap of the whole text
  (let ((v0 (tuatara.text:make-version (tuatara.text:make-rope "abc"))))
    (multiple-value-bind (later inserted) (versions-after v0)
      (true (collected-p later))
      (true (collected-p inserted))
      (is string= "abc" (tuatara.text:rope-string (tuatara.text:version-rope v0))))))

(define-test (version batch-rope-before-undoes-a-batch)
  (let* ((v0 (tuatara.text:make-version (tuatara.text:make-rope "hello world")))
         (v1 (tuatara.text:version-commit v0 (list (tuatara.text:make-edit 0 5 (tuatara.text:string-octets "bye"))
                                                   (tuatara.text:make-edit 6 11 nil)))))
    (is string= "bye " (tuatara.text:rope-string (tuatara.text:version-rope v1)))
    (is string= "hello world"
        (tuatara.text:rope-string (tuatara.text:batch-rope-before (tuatara.text:version-batch v1)
                                                                  (tuatara.text:version-rope v1))))))

;;; A batch's edits as columns

(defun random-shared-batch (string)
  "A random batch of edits against STRING made as at many places at once:
every edit puts in the one octet vector (empty, or NIL, now and then), and
some take away a character or two. Two values: the edits, a simple-vector,
and the string after them."
  (let* ((len (length string))
         (offsets (byte-offsets string))
         (insert (case (random 4) (0 nil) (1 (tuatara.text:make-octets 0)) (t (to-octets (random-text 3)))))
         (count (random (min 40 (1+ len))))
         (starts (sort (remove-duplicates (loop repeat count collect (random (1+ len)))) #'<))
         (edits '()) (pieces '()) (pos 0))
    (loop for (start . rest) on starts
          do (let ((del (random (1+ (min 2 (if rest (- (car rest) start) (- len start)))))))
               (push (tuatara.text:make-edit (aref offsets start) (aref offsets (+ start del)) insert) edits)
               (push (subseq string pos start) pieces)
               (push (if insert (sb-ext:octets-to-string insert :external-format :utf-8) "") pieces)
               (setf pos (+ start del))))
    (push (subseq string pos) pieces)
    (values (coerce (nreverse edits) 'simple-vector) (apply #'concatenate 'string (nreverse pieces)))))

(defun copied-octets (&optional vector start end)
  "The octets of VECTOR from START below END, as a batch gives an edit's
octets, as a fresh vector; NIL when there is no VECTOR."
  (and vector (subseq vector start end)))

(defun batch-readings (batch)
  "What BATCH gives for each of its edits, and the memory it holds, as a list
to compare with another batch's."
  (cons (tuatara.text:batch-octets batch)
        (loop for k from 0 below (tuatara.text:batch-edit-count batch)
              collect (list (tuatara.text:batch-edit-start batch k) (tuatara.text:batch-edit-end batch k)
                            (tuatara.text:batch-edit-position batch k)
                            (multiple-value-call #'copied-octets (tuatara.text:batch-edit-insert batch k))
                            (multiple-value-call #'copied-octets (tuatara.text:batch-edit-deleted batch k))))))

(defun taken-back-readings (batch)
  "What the batch taking BATCH back is to give for each of its edits, as
BATCH-READINGS has them: BATCH's own edits the other way round, no wider."
  (loop with growth = 0
        for (start end nil insert deleted) in (rest (batch-readings batch))
        for from = (+ start growth)
        collect (list from (+ from (length insert)) end deleted insert)
        do (incf growth (- (length insert) (- end start)))))

(define-test (version batch-columns-hold-the-edits)
  ;; what a batch gives back for each edit is what the edit was, and its edits taken back and made again
  ;; lead to the texts before and after, for edits at many places with one insert and with their own
  (let ((*random-state* (sb-ext:seed-random-state 1304)))
    (dotimes (round 300)
      (let* ((s (random-text 200))
             (v0 (tuatara.text:make-version (tuatara.text:string->rope s))))
        (multiple-value-bind (edits expected) (if (evenp round) (random-batch s) (random-shared-batch s))
          (multiple-value-bind (v1 batch positions) (tuatara.text:version-commit v0 edits)
            (is string= expected (tuatara.text:rope-string (tuatara.text:version-rope v1)))
            (is = (length edits) (tuatara.text:batch-edit-count batch))
            (is = (- (length (to-octets expected)) (length (to-octets s))) (tuatara.text:batch-growth batch))
            (loop for k from 0 below (length edits)
                  for e = (aref edits k)
                  do (is = (tuatara.text:edit-start e) (tuatara.text:batch-edit-start batch k))
                     (is = (tuatara.text:edit-end e) (tuatara.text:batch-edit-end batch k))
                     (is = (tuatara.text:edit-insert-length e) (tuatara.text:batch-edit-insert-length batch k))
                     (is = (aref positions k) (tuatara.text:batch-edit-position batch k))
                     (is equalp (and (plusp (tuatara.text:edit-insert-length e))
                                     (tuatara.text::edit-inserted-octets e))
                         (multiple-value-call #'copied-octets (tuatara.text:batch-edit-insert batch k)))
                     (is equalp (and (< (tuatara.text:edit-start e) (tuatara.text:edit-end e))
                                     (subseq (to-octets s) (tuatara.text:edit-start e) (tuatara.text:edit-end e)))
                         (multiple-value-call #'copied-octets (tuatara.text:batch-edit-deleted batch k))))
            (let* ((v2 (tuatara.text:text-before-batch v1 batch))
                   (v3 (tuatara.text:text-after-batch v2 batch)))
              (is string= s (tuatara.text:rope-string (tuatara.text:version-rope v2)))
              (is string= expected (tuatara.text:rope-string (tuatara.text:version-rope v3)))
              ;; the batches made from BATCH's own vectors read as BATCH does, there and back
              (is equalp (taken-back-readings batch) (rest (batch-readings (tuatara.text:version-batch v2))))
              (is equalp (batch-readings batch) (batch-readings (tuatara.text:version-batch v3)))
              ;; taken back again from the batch the redo made
              (is string= s (tuatara.text:rope-string
                             (tuatara.text:batch-rope-before (tuatara.text:version-batch v3)
                                                             (tuatara.text:version-rope v3)))))))))))

(define-test (version batch-undo-chain-round-trips)
  ;; thirty batches, some at many places, taken back newest first to the first text and made again
  (let ((*random-state* (sb-ext:seed-random-state 1305)))
    (dotimes (round 10)
      (let* ((s (random-text 300))
             (v (tuatara.text:make-version (tuatara.text:string->rope s)))
             (texts (list s)) (batches '()))
        (dotimes (step 30)
          (multiple-value-bind (edits expected) (if (zerop (random 2)) (random-batch s) (random-shared-batch s))
            (multiple-value-bind (next batch) (tuatara.text:version-commit v edits)
              (setf v next s expected)
              (push batch batches)
              (push s texts))))
        (dolist (batch batches)
          (pop texts)
          (setf v (tuatara.text:version-commit v (tuatara.text::batch-undo-edits batch)))
          (is string= (first texts) (tuatara.text:rope-string (tuatara.text:version-rope v))))
        (dolist (batch (reverse batches))
          (setf v (tuatara.text:version-commit v (tuatara.text::batch-redo-edits batch))))
        (is string= s (tuatara.text:rope-string (tuatara.text:version-rope v)))))))

(define-test (version batch-shares-one-insert)
  ;; edits made at many places with one insert keep it once, and keep no record for each place
  (let* ((n 2000)
         (text (with-output-to-string (o) (loop repeat n do (write-string "a " o))))
         (insert (tuatara.text:string-octets "xé"))
         (edits (coerce (loop for k from 0 below n collect (tuatara.text:make-edit (* 2 k) (* 2 k) insert))
                        'simple-vector))
         (batch (nth-value 1 (tuatara.text:version-commit (tuatara.text:make-version (tuatara.text:make-rope text))
                                                          edits))))
    (is eq insert (tuatara.text:batch-edit-insert batch (1- n)))
    (is eq insert (tuatara.text:edit-insert (aref (tuatara.text::batch-redo-edits batch) 7)))
    ;; three numbers a place (the shape) and the record: no more than 28 octets a place
    (true (< (tuatara.text:batch-octets batch) (* 28 n)))
    (false (some (lambda (slot) (typep slot 'simple-vector))
                 (loop for slot in (sb-mop:class-slots (class-of batch))
                       collect (slot-value batch (sb-mop:slot-definition-name slot)))))))

(define-test (version each-way-advances-alike)
  (let* ((v0 (tuatara.text:make-version (tuatara.text:make-rope "abc")))
         (v1 (tuatara.text:version-commit v0 (list (tuatara.text:make-edit 1 2 (tuatara.text:string-octets "X")))))
         (v2 (tuatara.text:version-swap v1 (tuatara.text:make-rope "whole") (lambda (p bias) (declare (ignore bias)) p)
                                        (lambda (p bias) (declare (ignore bias)) p)))
         (v3 (tuatara.text:version-adopt v2 (tuatara.text:version-rope v2))))
    (is equal '(0 1 2 3) (mapcar #'tuatara.text:version-number (list v0 v1 v2 v3)))
    (is equal (list (tuatara.text:version-batch v1)) (tuatara.text:version-batches v0 v1))
    (is eq :whole (tuatara.text:version-batches v1 v2))
    (is equal (list (tuatara.text:version-batch v3)) (tuatara.text:version-batches v2 v3))
    (true (tuatara.text:version-current-p v3))
    (is string= "aXc" (tuatara.text:rope-string (tuatara.text:version-rope v1)))
    (multiple-value-bind (v4 batch) (tuatara.text:version-adopt v3 (tuatara.text:version-rope v3))
      (is eq batch (tuatara.text:version-batch v4)))
    ;; only the newest version moves on, whichever way
    (fail (tuatara.text:version-commit v0 '()))
    (fail (tuatara.text:version-swap v1 (tuatara.text:make-rope "") #'identity #'identity))
    (fail (tuatara.text:version-adopt v2 (tuatara.text:version-rope v2)))))

(define-test (version changed-stretches-make-the-text)
  ;; the stretches changed across many versions, each put in place of what it was, make the
  ;; text of the last; the text between them the same then and now
  (let ((*random-state* (sb-ext:seed-random-state 1303)))
    (dotimes (round 60)
      (let* ((s (random-text 200))
             (first (tuatara.text:make-version (tuatara.text:string->rope s)))
             (v first)
             (steps (random 8)))
        (dotimes (step steps)
          (multiple-value-bind (edits expected) (random-batch s)
            (setf v (tuatara.text:version-commit v edits) s expected)))
        (let* ((before (tuatara.text:string-octets (tuatara.text:rope-string (tuatara.text:version-rope first))))
               (after (tuatara.text:string-octets s))
               (stretches (tuatara.text:changed-stretches first v))
               (made (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
               (old-at 0) (new-at 0))
          (loop for (old-start old-end new-start new-end) in stretches
                do (true (<= old-at old-start old-end))
                   (true (<= new-at new-start new-end))
                   (is = (- old-start old-at) (- new-start new-at))
                   (loop for i from old-at below old-start do (vector-push-extend (aref before i) made))
                   (loop for i from new-start below new-end do (vector-push-extend (aref after i) made))
                   (setf old-at old-end new-at new-end))
          (loop for i from old-at below (length before) do (vector-push-extend (aref before i) made))
          (is equalp after (coerce made '(simple-array (unsigned-byte 8) (*))))
          (when (zerop steps) (is equal '() stretches)))))
    ;; a whole text swapped between: not known
    (let* ((v0 (tuatara.text:make-version (tuatara.text:make-rope "abc")))
           (v1 (tuatara.text:version-swap v0
                                          (tuatara.text:make-rope "whole")
                                          (lambda (p bias) (declare (ignore bias)) p)
                                          (lambda (p bias) (declare (ignore bias)) p))))
      (is eq :whole (tuatara.text:changed-stretches v0 v1)))))

(defun raw-edits (octets)
  "Random sorted edits at the character starts of OCTETS, raw bytes among
them: each puts in nothing (NIL or an empty vector), octets of its own, one
vector shared by the batch, or a part of one longer vector."
  (let* ((starts (cons 0 (mapcar (lambda (c) (+ (first c) (second c))) (reference-decode octets))))
         (points (sort (loop repeat (* 2 (random 7)) collect (nth (random (length starts)) starts)) #'<))
         (shared (random-octets (1+ (random 3))))
         (long (random-octets (+ 3 (random 6)))))
    (coerce (loop for (a b) on points by #'cddr
                  collect (ecase (random 4)
                            (0 (if (zerop (random 2))
                                   (tuatara.text:make-edit a b)
                                   (tuatara.text:make-edit a b (tuatara.text:make-octets 0))))
                            (1 (tuatara.text:make-edit a b (random-octets (1+ (random 3)))))
                            (2 (tuatara.text:make-edit a b shared))
                            (3 (let* ((s (random (length long))) (e (+ s (random (1+ (- (length long) s))))))
                                 (tuatara.text:make-edit a b long s e)))))
            'simple-vector)))

(defun raw-edited (octets edits)
  "OCTETS with EDITS made, the plain way."
  (let ((out '()) (at 0))
    (loop for e across edits
          do (push (subseq octets at (tuatara.text:edit-start e)) out)
             (when (tuatara.text:edit-insert e)
               (push (subseq (tuatara.text:edit-insert e) (tuatara.text:edit-insert-start e)
                             (tuatara.text:edit-insert-end e))
                     out))
             (setf at (tuatara.text:edit-end e)))
    (push (subseq octets at) out)
    (coerce (apply #'concatenate '(vector (unsigned-byte 8)) (nreverse out)) 'tuatara.text:octets)))

(define-test (version raw-bytes-and-parts-through-undo-chains)
  ;; batches over raw bytes, putting in nothing, their own octets, a shared vector or parts of a longer
  ;; one: each taken back, made again, taken back again, its undo taken back, and carried; every text
  ;; and its counts as a plain reading has them, and the batches made from another batch's vectors read
  ;; as that one does, there or back, also where its edits were applied wider (the memory they hold aside)
  (let ((*random-state* (sb-ext:seed-random-state 1306)))
    (dotimes (seed 40)
      (let* ((octets (random-octets (+ 5 (random 40))))
             (rope (tuatara.text:octets->rope octets)))
        (dotimes (step 25)
          (let* ((edits (raw-edits octets))
                 (expected (raw-edited octets edits)))
            (multiple-value-bind (after batch) (tuatara.text:edits-batch rope edits)
              (check-against-reference after expected)
              (multiple-value-bind (before back) (tuatara.text:text-before-batch after batch)
                (check-against-reference before octets)
                (is equalp (taken-back-readings batch) (rest (batch-readings back)))
                (multiple-value-bind (again redo) (tuatara.text:text-after-batch before batch)
                  (check-against-reference again expected)
                  (is equalp (rest (batch-readings batch)) (rest (batch-readings redo)))
                  (multiple-value-bind (before2 back2) (tuatara.text:text-before-batch again redo)
                    (check-against-reference before2 octets)
                    (multiple-value-bind (again3 redo3) (tuatara.text:text-before-batch before2 back2)
                      (check-against-reference again3 expected)
                      (check-against-reference (tuatara.text:text-before-batch again3 redo3) octets))))
                (multiple-value-bind (carried moved)
                    (tuatara.text:text-after-batch before batch :map (lambda (p bias) (declare (ignore bias)) p))
                  (check-against-reference carried expected)
                  (is equalp (rest (batch-readings batch)) (rest (batch-readings moved)))
                  (check-against-reference (tuatara.text:text-before-batch carried moved) octets)))
              (setf rope after octets expected))))))))

(define-test (version missing-octets-refused)
  ;; a batch is never made without the octets its edits took away: an undo of it would put others back
  (fail (tuatara.text::columns-batch (vector (tuatara.text:make-edit 1 4)) nil))
  (fail (tuatara.text::columns-batch (vector (tuatara.text:make-edit 1 4) (tuatara.text:make-edit 6 8))
                                     (tuatara.text:make-octets 2))))

(define-test (version octets-counted-as-held)
  ;; what BATCH-OCTETS counts is what the batch leads to, each object once, walked here slot by slot:
  ;; one octet typed, a replacement at many places, and a deletion whose edges join raw bytes (kept as
  ;; applied too)
  (flet ((held (batch)
           (let ((seen (make-hash-table :test #'eq)) (sum 0))
             (labels ((walk (object)
                        (when (and object (not (gethash object seen))
                                   (typep object '(or tuatara.text:batch tuatara.text:edit vector)))
                          (setf (gethash object seen) t)
                          (incf sum (sb-ext:primitive-object-size object))
                          (typecase object
                            (tuatara.text:batch
                             (dolist (slot (sb-mop:class-slots (class-of object)))
                               (walk (slot-value object (sb-mop:slot-definition-name slot)))))
                            (tuatara.text:edit (walk (tuatara.text:edit-insert object)))
                            (simple-vector (map nil #'walk object))))))
               (walk batch))
             sum)))
    (let ((plain (tuatara.text:make-rope "abcdef"))
          (raw (tuatara.text:octets->rope
                (concatenate 'tuatara.text:octets #(#xC3) (make-array 1000 :initial-element 97) #(#xA9)))))
      (dolist (case (list (list plain (vector (tuatara.text:make-edit 3 3 (tuatara.text:string-octets "x"))))
                          (list plain (vector (tuatara.text:make-edit 0 1 (tuatara.text:string-octets "XY"))
                                              (tuatara.text:make-edit 2 4 (tuatara.text:string-octets "Z"))
                                              (tuatara.text:make-edit 5 6 (tuatara.text:string-octets "WVU"))))
                          (list raw (vector (tuatara.text:make-edit 1 1001)))))
        (destructuring-bind (rope edits) case
          (let ((batch (nth-value 1 (tuatara.text:edits-batch rope edits))))
            (is = (held batch) (tuatara.text:batch-octets batch))))))
    ;; a deletion whose edges join raw bytes is kept as applied, and its octets are held once
    (let ((batch (nth-value 1 (tuatara.text:edits-batch
                               (tuatara.text:octets->rope
                                (concatenate 'tuatara.text:octets #(#xC3) (make-array 100000 :initial-element 97)
                                             #(#xA9)))
                               (vector (tuatara.text:make-edit 1 100001))))))
      (true (tuatara.text::batch-applied batch))
      (true (< 100000 (tuatara.text:batch-octets batch) 101000) "~:d octets held" (tuatara.text:batch-octets batch))
      (is equalp (make-array 100000 :element-type '(unsigned-byte 8) :initial-element 97)
          (multiple-value-call #'copied-octets (tuatara.text:batch-edit-deleted batch 0))))
    (true (tuatara.text::batch-applied
           (nth-value 1 (tuatara.text:edits-batch
                         (tuatara.text:octets->rope (concatenate 'tuatara.text:octets #(#xC3 97 97 #xA9)))
                         (vector (tuatara.text:make-edit 1 3))))))))

(define-test (version undo-and-redo-fill-in-their-records-again)
  ;; undo and redo at many places fill in the same EDIT records each time, not new ones; those of a
  ;; change at more places than are kept are not kept
  (tuatara.text::take-spare-edits)      ; none kept by a test before
  (flet ((held () (svref tuatara.text::**spare-edits** 0))
         (inserted (n)
           (tuatara.text:edits-batch (tuatara.text:make-rope (make-string n :initial-element #\a))
                                     (let ((x (tuatara.text:string-octets "x")))
                                       (coerce (loop for k below n collect (tuatara.text:make-edit k k x))
                                               'simple-vector)))))
    (multiple-value-bind (after batch) (inserted 500)
      (let* ((before (tuatara.text:text-before-batch after batch))
             (records (held))
             (again (tuatara.text:text-after-batch before batch)))
        (is eq records (held))
        (is = 500 (length records))
        (is equalp (tuatara.text:rope-octets after) (tuatara.text:rope-octets again))
        (tuatara.text:text-before-batch again batch)
        (is eq records (held))))
    (multiple-value-bind (after batch) (inserted 10000)
      (tuatara.text:text-before-batch after batch)
      (true (<= (length (held)) 4096) "~:d records held" (length (held))))))
