;;;; src/buffer/job-result.lisp --- A job's result taken into a buffer, its undo laid out where it began.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A job's change stands in the undo history where the job began: its text
;;;; is swapped in once, and the changes made while it ran are carried over
;;;; onto its result as pieces, so that undo takes them back first.

(in-package #:tuatara.buffer)

(define-record (carry-piece (:constructor make-carry-piece (start linear move shift)) (:copier nil))
  "A stretch of a text edited while work in the background ran, from START up
to the next piece's START, and where it stands in the work's result with the
edits made there again (CARRIED-POSITION): with LINEAR, text the edits put,
START + MOVE on, at that offset; else the work's map at the position less
MOVE, plus SHIFT."
  (start 0 :type fixnum :documentation "The offset where CARRY-PIECE starts.")
  (linear nil :documentation "True when CARRY-PIECE is text the edits put, standing MOVE on from its offsets.")
  (move 0 :type fixnum
        :documentation "The amount added to a position in CARRY-PIECE when it is LINEAR, else taken from it before the
work's map is used.")
  (shift 0 :type fixnum
         :documentation "The amount added to what the work's map gives for a position in CARRY-PIECE, when it is not
LINEAR."))

(defun carry-pieces ()
  "The pieces (CARRY-PIECE) of a text no edit has touched yet: one, from 0 on,
where the work's map takes it."
  (make-array 1 :adjustable t :fill-pointer 1 :initial-element (make-carry-piece 0 nil 0 0)))

(defun carry-piece-at (pieces position)
  "The index in PIECES of the piece POSITION stands in: the last one starting
at or before it. O(log pieces)."
  (let ((lo 0) (hi (fill-pointer pieces)))
    (loop while (> (- hi lo) 1)
          do (let ((mid (floor (+ lo hi) 2)))
               (if (<= (carry-piece-start (aref pieces mid)) position) (setf lo mid) (setf hi mid))))
    lo))

(defun carried-position (pieces map position bias)
  "Where POSITION in the text PIECES cover stands in the work's result, MAP
taking the text no edit put there, with BIAS, as it takes the text before the
edits."
  (let ((piece (aref pieces (carry-piece-at pieces position))))
    (if (carry-piece-linear piece)
        (+ position (carry-piece-move piece))
        (+ (funcall map (- position (carry-piece-move piece)) bias) (carry-piece-shift piece)))))

(defun carry-pieces-past (pieces map batch)
  "Carry PIECES, a text's pieces as CARRIED-POSITION reads them with MAP, past
the edits of BATCH (applied, in the text before them), made on both: the
pieces of the text after them, an edit's inserted text going to where it is
made again, the rest moved by what the edits before it took and put, in
either text. Only the pieces the edits touch are made again; those after are
moved where they stand, so carrying a batch past costs its edits and the
pieces after them, not the batches carried before."
  (let* ((n (tuatara.text:batch-edit-count batch))
         (theres (let ((v (make-array n)))
                   (dotimes (k n v)
                     (setf (svref v k) (carried-position pieces map (tuatara.text:batch-edit-start batch k) :before)))))
         (ends (let ((v (make-array n)))
                 (dotimes (k n v)
                   (setf (svref v k) (carried-position pieces map (tuatara.text:batch-edit-end batch k) :after)))))
         (count (fill-pointer pieces))
         (first (carry-piece-at pieces (tuatara.text:batch-edit-start batch 0)))
         (last (carry-piece-at pieces (tuatara.text:batch-edit-end batch (1- n))))
         (made '())
         ;; the first piece KEEP may still need: edits and pieces are both in order
         (next first)
         ;; DELTA, how far the edits passed moved this text; SHIFT, the text made elsewhere
         (delta 0) (shift 0))
    (labels ((piece-end (i)
               (if (< (1+ i) count) (carry-piece-start (aref pieces (1+ i))) most-positive-fixnum))
             (moved (piece from)
               ;; PIECE from FROM on, after the edits passed so far
               (if (carry-piece-linear piece)
                   (make-carry-piece (+ from delta) t (+ (carry-piece-move piece) (- delta) shift) 0)
                   (make-carry-piece (+ from delta) nil (+ (carry-piece-move piece) delta)
                                     (+ (carry-piece-shift piece) shift))))
             (keep (from below)
               ;; the old pieces over FROM up to BELOW, in the text before the edits
               (loop while (and (< next last) (<= (piece-end next) from)) do (incf next))
               (loop for i from next to last
                     for piece = (aref pieces i)
                     until (>= (carry-piece-start piece) below)
                     do (let ((a (max from (carry-piece-start piece))))
                          (when (< a (min below (piece-end i)))
                            (push (moved piece a) made))))))
      (let ((from (carry-piece-start (aref pieces first))))
        (loop for k from 0 below n
              for there across theres
              for end across ends
              for start-k = (tuatara.text:batch-edit-start batch k)
              for end-k = (tuatara.text:batch-edit-end batch k)
              for inserted = (tuatara.text:batch-edit-insert-length batch k)
              do (keep from start-k)
                 (when (plusp inserted)
                   (let ((start (+ start-k delta)))
                     (push (make-carry-piece start t (- (+ there shift) start) 0) made)))
                 (incf delta (- inserted (- end-k start-k)))
                 (incf shift (- inserted (- end there)))
                 (setf from end-k))
        (keep from (piece-end last)))
      ;; the pieces after the last one touched: moved where they stand
      (loop for i from (1+ last) below count
            for piece = (aref pieces i)
            do (incf (carry-piece-start piece) delta)
               (if (carry-piece-linear piece)
                   (incf (carry-piece-move piece) (- shift delta))
                   (progn (incf (carry-piece-move piece) delta)
                          (incf (carry-piece-shift piece) shift))))
      ;; the pieces FIRST to LAST give way to those made
      (let* ((made (coerce (nreverse made) 'simple-vector))
             (removed (1+ (- last first)))
             (new-count (+ (- count removed) (length made))))
        (when (> new-count (array-dimension pieces 0))
          (adjust-array pieces (max new-count (* 2 (array-dimension pieces 0)))))
        (setf (fill-pointer pieces) (max count new-count))
        (replace pieces pieces :start1 (+ first (length made)) :start2 (1+ last) :end2 count)
        (replace pieces made :start1 first)
        (setf (fill-pointer pieces) new-count)
        pieces))))

(defvar *made-content-number* 0
  "The last content number given to a text an undo step was made to lead to
without the buffer ever holding it (BUFFER-TAKE-IN-JOB-RESULT): counted down
from 0, so that it is never a version's number nor a file's saved content.")

(defun lay-out-where-begun (buffer since begun final final-forward final-backward join)
  "Make FINAL BUFFER's text as one swap (FINAL-FORWARD and FINAL-BACKWARD map
the text now to it and back), the undo history laid out as if BEGUN, a swap of
the text as it stood when BUFFER's undo stack was SINCE for the work's result
there, had been made then (see BUFFER-TAKE-IN-JOB-RESULT). With JOIN, that
step and the newest one under SINCE are one. NIL, and nothing done, when the
history no longer passes through SINCE, a change made meanwhile swapped the
whole text, or the changes carried over do not lead to FINAL; true otherwise."
  (let* ((rope (tuatara.text:swap-after begun))
         (forward (tuatara.text:swap-forward begun))
         (stack (buffer-undo-stack buffer))
         (later (and (not (eq stack since)) (tailp since stack) (ldiff stack since))))
    (when (and (or (eq stack since) later)
               (notany (lambda (group) (some #'tuatara.text:batch-swap group)) later))
      ;; the changes made meanwhile, carried over onto ROPE, made one after another without the buffer
      (let ((text rope) (pieces (carry-pieces)) (groups '()))
        (dolist (group (reverse later))
          (let ((batches '()))
            (dolist (batch (reverse group))
              ;; each edit made again where the result has its place
              (multiple-value-bind (next made)
                  (tuatara.text:text-after-batch text batch
                                                :map (lambda (position bias)
                                                       (carried-position pieces forward position bias)))
                (setf text next)
                (when (plusp (tuatara.text:batch-edit-count batch)) (carry-pieces-past pieces forward batch))
                (push made batches)))
            (push batches groups)))
        (when (tuatara.text:ropes-same-octets-p text final)
          (let* ((table (buffer-batch-contents buffer))
                 (from (buffer-version buffer))
                 (swapped (tuatara.text:swap-batch (tuatara.text:version-rope from) final final-forward final-backward))
                 (began (let ((oldest (and later (car (last (car (last later)))))))
                          (and oldest (car (gethash oldest table)))))
                 (now (next-content-number buffer))
                 (before (or began (buffer-content-number buffer)))
                 (work (tuatara.text:swap-batch (tuatara.text:swap-before begun) rope forward
                                                (tuatara.text:swap-backward begun)))
                 (made (append groups
                               (if (and join since)
                                   (cons (cons work (car since)) (cdr since))
                                   (cons (list work) since))))
                 (carried (loop for group in groups append group))
                 (work-held (held-if-counted buffer work))
                 (more-held (and work-held
                                 (- (+ work-held (group-held-octets buffer carried))
                                    (loop for group in later sum (group-held-octets buffer group))))))
            (check-swap buffer final nil)
            ;; the content numbers before and after each change, for undo to know the text saved
            (setf (gethash work table) (cons before (if carried (decf *made-content-number*) now)))
            (loop for (batch . more) on (reverse carried)
                  for number = (cdr (gethash work table)) then to
                  for to = (if more (decf *made-content-number*) now)
                  do (setf (gethash batch table) (cons number to)))
            (sb-sys:without-interrupts
              (commit-change buffer from final swapped made '() now more-held 0)
              ;; a place in the history at SINCE or above it stays above the same changes, the work under them
              (dolist (place (buffer-local buffer 'undo-places))
                (when (and (tailp (car place) stack) (tailp since (car place)))
                  (setf (car place) (nthcdr (- (length groups) (length (ldiff (car place) since))) made)))))
            (keep-within-narrowing buffer)
            (unwind-protect (let-go-of-oldest-changes buffer)
              (tell-of-change buffer swapped))
            t))))))

(defun buffer-take-in-job-result (buffer final forward backward &key (since nil since-p) begun join)
  "Make FINAL, a background job's result with the changes made to BUFFER
meanwhile in it, BUFFER's whole text as one undoable step, FORWARD mapping a
byte position and a bias from the text now to FINAL and BACKWARD back, as
BUFFER-SWAP-TEXT does: point, marks and places move once, to where they
belong. SINCE is BUFFER's undo stack when the job began (NIL when it was
empty; for a job that waited its turn, the place in the history kept by
MAKE-UNDO-PLACE), BEGUN a swap (TUATARA.TEXT:MAKE-SWAP) of the text the job
began on for its result there. Given both, the step stands in the undo
history where the job began: undo takes back the changes made meanwhile
first, each its own step, then the job's. It goes on top, as the newest step,
when BEGUN is not given, when the history was undone past SINCE, or when a
change made meanwhile swapped the whole text. With JOIN, the step and the
newest one under SINCE (a change the same work made first, in sight) are one
step, where it began or on top when nothing came between them. Signals an
error when the buffer is read-only. Returns :WHERE-BEGUN or :ON-TOP, for
where it went."
  (if (and since-p begun (lay-out-where-begun buffer since begun final forward backward join))
      :where-begun
      (progn (buffer-swap-text buffer final forward backward
                               :join (and join since (eq (buffer-undo-stack buffer) since)))
             :on-top)))
