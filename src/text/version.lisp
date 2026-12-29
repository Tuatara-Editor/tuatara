;;;; src/text/version.lisp --- Text versions, edit batches and anchors.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A VERSION is a rope plus the batch of edits that produced it, its LINK,
;;;; its place in a chain of the changes made since, and its TRAIL, the
;;;; batches of edits made after it. A link keeps only where each edit of its
;;;; batch begins and ends and how far it moves what follows (its shape), never
;;;; the octets put in or taken away. Anyone holding an old version (a worker
;;;; with a snapshot) can map byte positions forward to the current version by
;;;; walking the links in O(log edits) each, is given every batch of edits made
;;;; since, and keeps its own rope alive but never a later one. An anchor holds
;;;; only a link, so that an anchor resolved long ago keeps a few numbers for
;;;; each edit since and no text.

(in-package #:tuatara.text)

(define-record (swap (:constructor make-swap (before after forward backward &optional shape)) (:copier nil))
  "A change of a whole text too large to describe edit by edit: the rope BEFORE
and the rope AFTER, with FORWARD mapping a byte position and a bias from the
one to the other and BACKWARD mapping back. A replacement across a file of many
gigabytes arrives this way. SHAPE, when the places changed are known, as those
of a splice are, says where they stand."
  (before nil :type rope :read-only t :documentation "The rope a SWAP replaced.")
  (after nil :type rope :read-only t :documentation "The rope a SWAP put in its place.")
  (forward nil :type function :read-only t
           :documentation "SWAP's map of (POSITION BIAS) from the rope before to the rope after.")
  (backward nil :type function :read-only t
            :documentation "SWAP's map of (POSITION BIAS) from the rope after to the rope before.")
  (shape nil :type (or null fixvec) :read-only t
         :documentation "The EDIT-SHAPE of the places SWAP changed, or NIL when they are not known."))

(setf (documentation 'make-swap 'function)
      "Return a swap from rope BEFORE to rope AFTER with the two position maps, and SHAPE, the EDIT-SHAPE of the
places it changes, when they are known.")

(deftype edit-shape ()
  "Where the edits of a batch begin and end and how far each moves what follows,
without their text: a vector of fixnums, three for each edit in order, its
start, its end and the change in length after it and the edits before it."
  'fixvec)

(define-record (batch (:constructor %make-batch
                          (shape inserts insert-ends deleted
                           &optional applied applied-positions deleted-starts joins))
                      (:constructor %make-swap-batch (swap))
                      (:copier nil))
  "An applied change of a text, as an undo step takes it back: its edits, in
order, read by their index through BATCH-EDIT-START and the other BATCH-EDIT
functions, or for a change of the whole text its SWAP and no edits. The edits
are kept as a few vectors of numbers and octets, not a record each: SHAPE
\(their EDIT-SHAPE), INSERTS and INSERT-ENDS (what they put in) and DELETED
\(what they took away). Where the edits joined octets around them into
characters, APPLIED holds them widened to whole characters as APPLY-EDITS
applied them, which undo takes back (BATCH-UNDO-EDITS), APPLIED-POSITIONS
their positions, and JOINS the characters so made (EDITS-JOINS); DELETED is
then what the applied edits took away, and DELETED-STARTS where each edit's
own octets start in it, so that they are held once."
  (shape (make-array 0 :element-type 'fixnum) :type fixvec :read-only t
         :documentation "The EDIT-SHAPE of BATCH's edits.")
  (inserts nil :type (or null octets) :read-only t
           :documentation "The octets BATCH's edits put in: when INSERT-ENDS is NIL, what
every one of them puts in (NIL for nothing); else those of all of them, one
after another.")
  (insert-ends nil :type (or null fixvec) :read-only t
               :documentation "Where each edit's octets end in BATCH's INSERTS, or NIL when
every edit puts in the whole of INSERTS.")
  (deleted nil :type (or null octets) :read-only t
           :documentation "The octets BATCH's edits took away, one after another, or NIL
when they took none.")
  (swap nil :type (or null swap) :read-only t
        :documentation "The SWAP of a batch that replaced the whole text, or NIL.")
  (applied nil :type (or null simple-vector) :read-only t
           :documentation "The edits of BATCH widened to whole characters as they were applied, or NIL when they
were applied as they are.")
  (applied-positions nil :type (or null fixvec) :read-only t
                     :documentation "The positions APPLY-EDITS returned for BATCH's APPLIED edits, or NIL.")
  (deleted-starts nil :type (or null fixvec) :read-only t
                  :documentation "Where each edit's own octets start in BATCH's DELETED when it holds those of
its APPLIED edits, or NIL.")
  (joins nil :type (or null fixvec) :read-only t
         :documentation "The characters BATCH's edits made by joining octets across their edges (EDITS-JOINS), or
NIL."))

(declaim (inline batch-edit-count batch-edit-start batch-edit-end batch-growth-before batch-edit-insert-length
                 batch-inserted-before))

(defun batch-edit-count (batch)
  "How many edits BATCH made: none for a change of the whole text (its SWAP)
or one that only learnt more of the text. Edits are numbered from 0, in the
order of their places. O(1)."
  (floor (length (batch-shape batch)) 3))

(defun batch-edit-start (batch k)
  "Where edit K of BATCH starts in the text before BATCH. O(1)."
  (aref (batch-shape batch) (* 3 k)))

(defun batch-edit-end (batch k)
  "Where edit K of BATCH ends in the text before BATCH: the octets from its
start below this were taken away. O(1)."
  (aref (batch-shape batch) (+ (* 3 k) 1)))

(defun batch-growth-before (batch k)
  "How many octets longer the edits of BATCH before edit K made the text. O(1)."
  (if (zerop k) 0 (aref (batch-shape batch) (- (* 3 k) 1))))

(defun batch-growth (batch)
  "How many octets longer BATCH, a batch of edits, made the text (less than 0
when shorter); 0 for a change of the whole text. Complexity: O(1)."
  (let ((shape (batch-shape batch)))
    (if (zerop (length shape)) 0 (aref shape (1- (length shape))))))

(defun batch-edit-insert-length (batch k)
  "How many octets edit K of BATCH put in. O(1)."
  (let ((ends (batch-insert-ends batch)) (inserts (batch-inserts batch)))
    (cond (ends (- (aref ends k) (if (zerop k) 0 (aref ends (1- k)))))
          (inserts (length inserts))
          (t 0))))

(defun batch-inserted-before (batch k)
  "How many octets the edits of BATCH before edit K put in. O(1)."
  (let ((ends (batch-insert-ends batch)) (inserts (batch-inserts batch)))
    (cond ((zerop k) 0)
          (ends (aref ends (1- k)))
          (inserts (* k (length inserts)))
          (t 0))))

(defun batch-edit-position (batch k)
  "Where the octets edit K of BATCH put in end in the text after BATCH, or
where it took octets away when it put in none, moved on to the end of the
character there when the edit joined octets around it into one, as
APPLY-EDITS gives its positions. O(1), and O(log joins) for a batch that
joined octets."
  (let ((at (+ (batch-edit-start batch k) (batch-growth-before batch k) (batch-edit-insert-length batch k)))
        (joins (batch-joins batch)))
    (if joins (joined-position at joins :after) at)))

(defun batch-edit-insert (batch k)
  "The octets edit K of BATCH put in, as three values: an octet vector, and
where they start and end in it; NIL when it put in none. Nothing is copied:
the vector is BATCH's own and is not to be changed. O(1)."
  (let ((size (batch-edit-insert-length batch k)))
    (when (plusp size)
      ;; one insert put in at every place is kept once
      (let ((start (if (batch-insert-ends batch) (batch-inserted-before batch k) 0)))
        (values (batch-inserts batch) start (+ start size))))))

(defun batch-edit-deleted (batch k)
  "The octets edit K of BATCH took away, as three values: an octet vector,
and where they start and end in it; NIL when it took none. Nothing is
copied: the vector is BATCH's own and is not to be changed. O(1)."
  (let ((size (- (batch-edit-end batch k) (batch-edit-start batch k))))
    (when (plusp size)
      ;; what the edits before took away: what they put in less how much longer they made the text
      (let* ((starts (batch-deleted-starts batch))
             (start (if starts
                        (aref starts k)
                        (- (batch-inserted-before batch k) (batch-growth-before batch k)))))
        (values (batch-deleted batch) start (+ start size))))))

(sb-ext:defglobal **spare-edits** (vector nil)
  "A cell holding EDIT records that undo and redo fill in again in place of
making new ones (TAKE-SPARE-EDITS, GIVE-BACK-EDITS), or NIL while they are
in use.")

(defconstant +spare-edits-most+ 4096
  "The most EDIT records kept for undo and redo to fill in again: past them an
undo or redo makes the rest, few beside what the change itself holds.")

(defun take-spare-edits ()
  "The spare EDIT records (a simple-vector of them), taken for this thread's
use alone; NIL when there are none or another thread has them. O(1)."
  (let ((cell **spare-edits**))
    (loop (let ((old (svref cell 0)))
            (when (eq old (sb-ext:compare-and-swap (svref cell 0) old nil))
              (return old))))))

(defun spare-records (n spare)
  "A simple-vector of N EDIT records to fill in: SPARE (a simple-vector of
them, or NIL) itself when it holds N, else a new one with SPARE's records
first. O(1) for SPARE of N, else O(N)."
  (if (and spare (= (length spare) n))
      spare
      (let ((out (make-array n)) (have (if spare (length spare) 0)))
        (dotimes (k n out)
          (setf (svref out k) (if (< k have) (svref spare k) (make-edit 0 0)))))))

(defun give-back-edits (spare records)
  "Keep the longer of SPARE and RECORDS (NIL when none were filled in), EDIT
records taken and used, as the spare ones, each let go of the octets it put
in; one past +SPARE-EDITS-MOST+ is not kept, SPARE kept in its place.
O(records)."
  (when records
    (loop for e across records do (setf (edit-insert e) nil)))
  (let ((kept (if (or (null records) (> (length records) +spare-edits-most+)
                      (and spare (> (length spare) (length records))))
                  spare
                  records)))
    (when kept
      (setf (svref **spare-edits** 0) kept))))

(declaim (inline fill-edit))
(defun fill-edit (edit start end &optional insert (insert-start 0) (insert-end (if insert (length insert) 0)))
  "EDIT made to take away START below END and put in the octets of INSERT
from INSERT-START below INSERT-END, as MAKE-EDIT makes one."
  (setf (edit-start edit) start (edit-end edit) end (edit-insert edit) insert
        (edit-insert-start edit) insert-start (edit-insert-end edit) insert-end)
  edit)

(defun batch-undo-edits (batch &optional spare)
  "Edits that take BATCH's edits back, sorted, for APPLY-EDITS on the text
BATCH made: each puts back the octets one took away in place of those it put
in, as its part of BATCH's vector of them, not a copy. They are the records
of SPARE filled in again (SPARE-RECORDS), as far as it has them. Edits that
joined octets around them into characters are taken back as they were
applied (BATCH-APPLIED), so that each starts and ends between characters in
both texts. O(edits)."
  (if (batch-applied batch)
      (inverse-edits (batch-applied batch) (batch-applied-positions batch) (batch-deleted batch))
      (let ((out (spare-records (batch-edit-count batch) spare)))
        (dotimes (k (length out) out)
          (let ((after (batch-edit-position batch k)))
            (multiple-value-call #'fill-edit (svref out k) (- after (batch-edit-insert-length batch k)) after
              (batch-edit-deleted batch k)))))))

(defun batch-redo-edits (batch &optional spare)
  "Edits that make BATCH's edits again, for APPLY-EDITS on the text BATCH was
made to: each puts in its part of BATCH's vector of the octets put in, not a
copy, the whole of it at every place when they all put in the same. They are
the records of SPARE filled in again (SPARE-RECORDS), as far as it has them.
O(edits)."
  (let ((out (spare-records (batch-edit-count batch) spare)))
    (dotimes (k (length out) out)
      (multiple-value-call #'fill-edit (svref out k) (batch-edit-start batch k) (batch-edit-end batch k)
        (batch-edit-insert batch k)))))

(defun batch-octets (batch)
  "The octets of memory BATCH's edits hold: the record, its vectors of
numbers and the octets put in and taken away, and for edits kept as applied
too (BATCH-APPLIED) their records, octets and positions; for a change of the
whole text the record alone, its texts counted where they are kept. O(1), and
O(edits) for edits kept as applied."
  (flet ((size (object) (if object (sb-ext:primitive-object-size object) 0)))
    (let ((inserts (batch-inserts batch)) (applied (batch-applied batch)))
      (+ (size batch) (size (batch-shape batch)) (size (batch-insert-ends batch)) (size inserts)
         (size (batch-deleted batch))
         (if applied
             (+ (size applied) (size (batch-applied-positions batch)) (size (batch-deleted-starts batch))
                (size (batch-joins batch))
                (loop for e across applied
                      sum (+ (size e) (if (eq (edit-insert e) inserts) 0 (size (edit-insert e))))))
             0)))))

(defun finished-batch (shape inserts insert-ends deleted applied applied-positions deleted-starts rope)
  "The batch of edits of SHAPE that put in INSERTS (INSERT-ENDS as BATCH has
them) and took away DELETED, with APPLIED, the edits as APPLY-EDITS applied
them, their APPLIED-POSITIONS and DELETED-STARTS kept when they are not the
edits themselves (APPLIED NIL; DELETED is then theirs), and then the
characters they joined in ROPE, the text they made (EDITS-JOINS)."
  (if applied
      (%make-batch shape inserts insert-ends deleted applied applied-positions deleted-starts
                   (edits-joins rope shape))
      (%make-batch shape inserts insert-ends deleted)))

(defun columns-batch (edits deleted &key taken-back carried applied applied-positions deleted-starts rope)
  "The batch of EDITS, a simple-vector of EDIT just applied by APPLY-EDITS,
which took away DELETED (one edit's octets after another). The edits are
left to the caller. An empty insert counts as none, so that a change gives a
batch of the same shape however its edits held their inserts. TAKEN-BACK, a
batch not kept as applied, says EDITS are its BATCH-UNDO-EDITS: the octets
EDITS put in and took away are then its vectors of the octets it took away
and put in, and DELETED is not wanted. CARRIED, a batch, says EDITS put in
what its edits put in, in order: its vectors of them are kept. APPLIED,
APPLIED-POSITIONS, DELETED-STARTS and ROPE are as FINISHED-BATCH takes
them. Signals an error when EDITS took octets away and neither DELETED nor
TAKEN-BACK gives them. O(edits + the octets put in when they differ from
edit to edit)."
  (declare (type simple-vector edits))
  (let* ((n (length edits))
         (shape (make-array (* 3 n) :element-type 'fixnum))
         (first (and (plusp n) (plusp (edit-insert-length (svref edits 0))) (edit-insert (svref edits 0))))
         (shared t) (inserted 0) (taken 0) (delta 0))
    (declare (type fixnum inserted taken delta))
    (dotimes (k n)
      (let ((e (svref edits k)))
        (declare (type edit e))
        ;; an insert shared by every place is put in whole at each
        (unless (and (eq (and (plusp (edit-insert-length e)) (edit-insert e)) first)
                     (or (null first) (edit-insert-whole-p e)))
          (setf shared nil))
        (incf inserted (edit-insert-length e))
        (incf taken (edit-delete-length e))
        (incf delta (- (edit-insert-length e) (edit-delete-length e)))
        (setf (aref shape (* 3 k)) (edit-start e)
              (aref shape (+ (* 3 k) 1)) (edit-end e)
              (aref shape (+ (* 3 k) 2)) delta)))
    (let ((inserts first) (insert-ends nil))
      (cond (shared)
            (carried (setf inserts (batch-inserts carried) insert-ends (batch-insert-ends carried)))
            (t
             ;; edits that take TAKEN-BACK back put in all that it took away, in order
             (setf inserts (if taken-back (batch-deleted taken-back) (make-octets inserted))
                   insert-ends (make-array n :element-type 'fixnum))
             (let ((at 0))
               (declare (type fixnum at))
               (dotimes (k n)
                 (let ((e (svref edits k)))
                   (when (edit-insert e)
                     (unless taken-back
                       (replace inserts (edit-insert e) :start1 at :start2 (edit-insert-start e)
                                                        :end2 (edit-insert-end e)))
                     (incf at (edit-insert-length e)))
                   (setf (aref insert-ends k) at))))))
      (finished-batch shape inserts insert-ends
                      (cond ;; those of the edits as applied, which hold these and may hold more
                            (deleted-starts deleted)
                            ((zerop taken) nil)
                            (taken-back
                             ;; what each edit takes away is what TAKEN-BACK put in there
                             (let ((put (batch-inserts taken-back)))
                               (if (or (= n 1) (batch-insert-ends taken-back))
                                   put
                                   (let ((all (make-octets taken)))
                                     (dotimes (k n all) (replace all put :start1 (* k (length put))))))))
                            ((and deleted (= (length deleted) taken)) deleted)
                            (t (error "~:d octets taken away by ~:d edits are not given." taken n)))
                      applied applied-positions deleted-starts rope))))

(define-record (link (:constructor make-link (map &optional joins)) (:copier nil))
  "A version's place in its text's history, without its text: MAP takes a
position of the version before to this one (NIL for the first, otherwise the
EDIT-SHAPE of a batch of edits, or a function of a position and a bias for a
swap of the whole text); JOINS the characters that batch made by joining
octets across its edges, out of which a position mapped is moved
\(EDITS-JOINS, JOINED-POSITION); NEXT is the link of the version after, or NIL
while it is current."
  (map nil :type (or null fixvec function) :read-only t
       :documentation "How a LINK's version maps positions of the one before: an
edit shape, a function, or NIL.")
  (joins nil :type (or null fixvec) :read-only t
         :documentation "The characters the batch that made a LINK's version joined (EDITS-JOINS), or NIL.")
  (next nil :type (or null link) :documentation "The link of the version after, or NIL."))

(setf (documentation 'make-link 'function)
      "Return a link whose position map from the version before is MAP, with JOINS, the characters the batch
that made it joined (EDITS-JOINS) or NIL.")

(define-record (version (:constructor %make-version
                            (rope number batch
                             &aux (link (make-link (batch-link-map batch) (and batch (batch-joins batch))))))
                       (:copier nil))
  "One version of a text. ROPE is its content; NUMBER counts versions from 0;
BATCH is the batch that produced it from the previous version (NIL for the
first); LINK its place in the history without the text (anchors hold it),
which leads to the shapes of the batches made since but to no later text;
TRAIL a cons of the batch that made the version after (:WHOLE for a swap of
the whole text, NIL while VERSION is current) and the next version's trail
\(NIL after a swap), so that whoever holds VERSION is given every batch of
edits made since, up to a swap."
  (rope (make-rope) :type rope :read-only t :documentation "The rope holding VERSION's text.")
  (number 0 :type fixnum :read-only t :documentation "VERSION's sequence number, 0 for the first.")
  (batch nil :type (or null batch) :read-only t :documentation "The batch that produced VERSION, or NIL for the first.")
  (link nil :type link :read-only t :documentation "VERSION's place in the history, without its text (a LINK).")
  (trail (cons nil nil) :type cons :read-only t
         :documentation "The batches made after VERSION: a cons of the next one (or :WHOLE) and the next trail."))

(defun batch-link-map (batch)
  "What a link keeps of BATCH to map positions through it: the shape of its
edits, or for a swap of the whole text its function forward alone, which
holds no rope."
  (and batch (if (batch-swap batch) (swap-forward (batch-swap batch)) (batch-shape batch))))

(defun make-version (&optional (rope (make-rope)))
  "Return a first version holding ROPE."
  (%make-version rope 0 nil))

(defun version-current-p (version)
  "True when nothing has replaced VERSION yet."
  (null (link-next (version-link version))))

(defun taken-back-batch (source applied positions deleted rope)
  "The batch that took back SOURCE, a batch kept as applied (BATCH-APPLIED), and
so made ROPE: APPLIED are the edits that did it, whole characters each
\(BATCH-UNDO-EDITS), POSITIONS and DELETED what APPLY-EDITS gave for them. Its
own edits are SOURCE's the other way round, no wider, so that a position
beside them stays where it is. Complexity: O(edits + octets taken away)."
  (declare (type simple-vector applied))
  (let* ((n (batch-edit-count source))
         (own (make-array n)) (starts (make-array n :element-type 'fixnum))
         ;; the edit of APPLIED that holds edit K, and where what it took away begins in DELETED
         (j 0) (at 0))
    (declare (type fixnum j at))
    (dotimes (k n)
      (let ((start (+ (batch-edit-start source k) (batch-growth-before source k))))
        (loop while (> start (edit-end (svref applied j)))
              do (incf at (edit-delete-length (svref applied j)))
                 (incf j))
        (setf (aref starts k) (+ at (- start (edit-start (svref applied j))))
              (svref own k) (multiple-value-call #'make-edit start (+ start (batch-edit-insert-length source k))
                              (batch-edit-deleted source k)))))
    (columns-batch own deleted :applied applied :applied-positions positions :deleted-starts starts :rope rope)))

(defun edits-batch (rope edits &optional how source)
  "Apply EDITS (a sequence of EDIT, sorted and non-overlapping) to ROPE, which is
left unchanged: the new rope, the batch that made it, as an undo step takes
it back, and the positions vector APPLY-EDITS returned. Edits whose octets
join octets around them into characters are kept as applied too
\(BATCH-APPLIED). HOW says what EDITS are of SOURCE, a batch, so that the
new batch keeps SOURCE's vectors in place of copies: :TAKEN-BACK its
BATCH-UNDO-EDITS, :MADE-AGAIN its BATCH-REDO-EDITS, :CARRIED those moved to
another text; what edits taken back or made again take away is then known
from SOURCE, when it was not kept as applied, and not cut out again.
Complexity: that of APPLY-EDITS plus O(edits)."
  (let* ((edits (coerce edits 'simple-vector))
         (known (and (member how '(:taken-back :made-again)) (null (batch-applied source)))))
    (multiple-value-bind (new positions applied applied-positions deleted deleted-starts)
        (apply-edits rope edits :deleted (not known))
      (let ((widened (and (not (eq applied edits)) applied)))
        (values new
                (cond
                  ((eq how :made-again)
                   ;; what they take away is SOURCE's, or as cut out again when it was kept as applied
                   (finished-batch (batch-shape source) (batch-inserts source) (batch-insert-ends source)
                                   (if (and known (not widened)) (batch-deleted source) deleted)
                                   widened applied-positions (and widened deleted-starts) new))
                  ((and (eq how :taken-back) (batch-applied source))
                   (taken-back-batch source applied applied-positions deleted new))
                  (t (columns-batch edits deleted
                                    :taken-back (and known source) :carried (and (eq how :carried) source)
                                    :applied widened :applied-positions applied-positions
                                    :deleted-starts deleted-starts :rope new)))
                positions)))))

(defun text-before-batch (text batch &optional before)
  "Take BATCH, a batch of edits, back from TEXT, the text it made: a rope, or
the version it made while that is current. Returns the text before BATCH (a
new rope, or a new version linked after TEXT) and the batch that took it
back, which keeps BATCH's octets in place of copies. BEFORE, a function, is
called with the edits it applies (BATCH-UNDO-EDITS), records filled in again
by the next undo or redo, before they are applied; it may refuse them by
signalling an error, and keeps none of them. Complexity: that of APPLY-EDITS
plus O(edits)."
  (let* ((spare (take-spare-edits))
         (edits (batch-undo-edits batch spare)))
    (unwind-protect
         (progn
           (when before (funcall before edits))
           (multiple-value-bind (new made)
               (if (version-p text)
                   (version-commit text edits :taken-back batch)
                   (edits-batch text edits :taken-back batch))
             (values new made)))
      (give-back-edits spare (and (null (batch-applied batch)) edits)))))

(defun text-after-batch (text batch &key before map)
  "Make BATCH, a batch of edits, again on TEXT, the text it was made to: a
rope, or a current version. Returns the text after (a new rope, or a new
version linked after TEXT) and the batch that made it, which keeps BATCH's
vectors in place of copies. MAP, a function of a position and a bias,
carries BATCH's edits to their places in TEXT when it is another text: each
edit's start mapped with bias :BEFORE, its end with :AFTER, and the octets
it puts in kept. BEFORE is as TEXT-BEFORE-BATCH takes it, given the edits of
BATCH-REDO-EDITS. Complexity: that of APPLY-EDITS plus O(edits)."
  (let* ((spare (take-spare-edits))
         (edits (batch-redo-edits batch spare))
         (how (if map :carried :made-again)))
    (unwind-protect
         (progn
           (when map
             (loop for e across edits
                   do (setf (edit-start e) (funcall map (edit-start e) :before)
                            (edit-end e) (funcall map (edit-end e) :after))))
           (when before (funcall before edits))
           (multiple-value-bind (new made)
               (if (version-p text) (version-commit text edits how batch) (edits-batch text edits how batch))
             (values new made)))
      (give-back-edits spare edits))))

(defun edits-joins (rope shape)
  "The characters of ROPE, a text made by the edits of SHAPE (an EDIT-SHAPE),
that those edits made by joining octets across their edges, as raw bytes
around a deletion become one character: a fixnum vector of two offsets for
each, where it starts and ends in ROPE, in order; NIL when there is none. A
position mapped through the edits that lands inside one is moved out of it
\(JOINED-POSITION). Complexity: O(edits × log n)."
  (declare (type fixvec shape))
  (let ((joins '()))
    (loop for i of-type fixnum from 0 below (length shape) by 3
          do (let* ((before (if (zerop i) 0 (aref shape (1- i))))
                    (start (+ (aref shape i) before))
                    (end (+ start (- (aref shape (+ i 2)) before) (- (aref shape (+ i 1)) (aref shape i)))))
               ;; a character made by joining holds an edge of where the edit's text went
               (dolist (at (list start end))
                 (unless (char-boundary-p rope at)
                   (let ((from (rope-char-start rope at)))
                     (unless (and joins (= from (second joins)))
                       (push from joins)
                       (push (rope-next-boundary rope from) joins)))))))
    (and joins (coerce (nreverse joins) 'fixvec))))

(defun joined-position (position joins bias)
  "POSITION, mapped through a batch of edits, moved out of a character the
batch made by joining octets (JOINS, as EDITS-JOINS gives them) when it stands
inside one: to where that character starts with BIAS :BEFORE, else to where it
ends. Complexity: O(log joins)."
  (declare (type fixnum position) (type fixvec joins))
  (let ((k (1- (tuatara.runtime:bisect (mid 0 (floor (length joins) 2)) (< (aref joins (* 2 mid)) position)))))
    (declare (type fixnum k))
    (if (and (>= k 0) (< position (aref joins (1+ (* 2 k)))))
        (aref joins (if (eq bias :before) (* 2 k) (1+ (* 2 k))))
        position)))

(defun swap-batch (before after forward backward &optional shape)
  "The batch of a swap of the whole text BEFORE for AFTER, FORWARD mapping a
byte position and a bias from the one to the other and BACKWARD back, as an
undo step takes it back. SHAPE is the EDIT-SHAPE of the places it changes,
when they are known."
  (%make-swap-batch (make-swap before after forward backward shape)))

(defun advance-version (version rope batch what)
  "The version after VERSION, which must be current, holding ROPE, made by
BATCH and linked after VERSION; returned with BATCH. When VERSION is not
current, an error saying WHAT applies to the newest version only."
  (unless (version-current-p version)
    (error "Version ~a is not current; ~a applies to the newest version only." (version-number version) what))
  (let ((new (%make-version rope (1+ (version-number version)) batch))
        (trail (version-trail version)))
    ;; a swap ends the trail: what came before it is given :WHOLE, and keeps none of the texts after it
    (setf (link-next (version-link version)) (version-link new)
          (car trail) (if (batch-swap batch) :whole batch)
          (cdr trail) (if (batch-swap batch) nil (version-trail new)))
    (values new batch)))

(defun version-commit (version edits &optional how source)
  "Apply EDITS (a sequence of EDIT, sorted and non-overlapping) to VERSION, which
must be current, and return the new version, linked after VERSION. Also
returns the batch and the positions vector of APPLY-EDITS. HOW and SOURCE
are as EDITS-BATCH takes them. Complexity: that of APPLY-EDITS plus
O(edits)."
  (multiple-value-bind (rope batch positions) (edits-batch (version-rope version) edits how source)
    (values (advance-version version rope batch "an edit") batch positions)))

(defun version-swap (version rope forward backward)
  "Replace the whole text of VERSION, which must be current, with ROPE: return
the new version, linked after VERSION, and its batch, whose SWAP maps
positions with FORWARD and back with BACKWARD (functions of a byte position and
a bias). Complexity: O(1)."
  (advance-version version rope (swap-batch (version-rope version) rope forward backward) "a swap"))

(define-record (anchor (:constructor %make-anchor (link cached bias)) (:copier nil))
  "A byte position that follows the text through edits. CACHED is the position
in the version of LINK; ANCHOR-POSITION maps it forward on demand and caches
the result. BIAS is :BEFORE (stays before text inserted at it) or :AFTER
\(moves after it)."
  (link nil :type link :documentation "The link of the version ANCHOR's cached position is valid in.")
  (cached 0 :type fixnum :documentation "ANCHOR's position in the version of ANCHOR-LINK,
possibly stale; use ANCHOR-POSITION.")
  (bias :before :type (member :before :after) :documentation "ANCHOR's bias, :BEFORE or :AFTER."))

(defvar *anchors-noted* :none
  "While changes are made that may be taken back whole
\(CALL-WITH-ANCHORS-NOTED), a list of (ANCHOR LINK . POSITION), an entry for
each time an anchor was resolved or moved, saying where it stood before, the
latest first; :NONE else.")

(defun call-with-anchors-noted (function)
  "Call FUNCTION, of no arguments, noting where each anchor stands before it is
resolved or moved meanwhile, for REJOIN-VERSION, which sees the notes made since
the latest such call began; as it ends they are added to those of the call
around it. Returns what FUNCTION does."
  (let ((own '()))
    (unwind-protect (let ((*anchors-noted* '()))
                      (unwind-protect (funcall function)
                        (setf own *anchors-noted*)))
      (when (listp *anchors-noted*)
        (setf *anchors-noted* (nconc own *anchors-noted*))))))

(declaim (inline note-anchor))
(defun note-anchor (anchor)
  "Note where ANCHOR stands before it changes, when that is asked for
\(CALL-WITH-ANCHORS-NOTED)."
  (when (listp *anchors-noted*)
    (push (list* anchor (anchor-link anchor) (anchor-cached anchor)) *anchors-noted*)))

(defun rejoin-version (version later)
  "Have positions kept in VERSION pass at once to LATER, a version after it
holding the same text and made by VERSION-ADOPT, as they are, and not through
the changes made between and taken back, which moved them out of what went and
came back. An anchor resolved or moved in a version between is put back too,
when that was noted (CALL-WITH-ANCHORS-NOTED); one made there stays where the
changes since take it. Complexity: O(versions between + anchors noted)."
  (let ((between (make-hash-table :test 'eq)))
    (loop for link = (link-next (version-link version)) then (link-next link)
          until (eq link (version-link later))
          do (setf (gethash link between) t))
    (setf (link-next (version-link version)) (version-link later))
    (when (listp *anchors-noted*)
      ;; the first note of each is where it stood; an anchor of another text is in no version between
      (loop for (anchor link . position) in (reverse *anchors-noted*)
            when (and (gethash (anchor-link anchor) between) (not (gethash link between)))
              do (setf (anchor-link anchor) link
                       (anchor-cached anchor) position)))))

(defun version-adopt (version rope)
  "Make ROPE, the same octets as VERSION's text with more known of them (their
counts), the text of a new version linked after VERSION; VERSION must be
current. The new version's batch has no edits: every position stays where it
is. Returns the new version and its batch. Complexity: O(1)."
  (advance-version version rope (columns-batch #() nil) "adopting a text"))

(defun shape-position (position shape bias)
  "Map byte POSITION in the text before the edits of SHAPE, an EDIT-SHAPE, to
the text after them, with BIAS as MAP-POSITION takes it. Complexity:
O(log edits)."
  (declare (type fixnum position) (type fixvec shape))
  (let* ((n (floor (length shape) 3))
         (strict (eq bias :before))
         ;; k: the last edit whose start is < POSITION (bias :before) or <= POSITION
         ;; (bias :after); -1 when there is none.
         (k (1- (tuatara.runtime:bisect (mid 0 n)
                  (let ((start (aref shape (* 3 mid))))
                    (if strict (< start position) (<= start position)))))))
    (declare (type fixnum n k))
    (if (< k 0)
        position
        (let* ((i (* 3 k))
               (start (aref shape i))
               (end (aref shape (+ i 1)))
               (before (if (zerop k) 0 (aref shape (- i 1)))))
          (declare (type fixnum i start end before))
          (if (> position end)
              (+ position (aref shape (+ i 2)))
              (+ start before
                 (if (eq bias :after) (+ (- (aref shape (+ i 2)) before) (- end start)) 0)))))))

(declaim (inline position-through))
(defun position-through (position map joins bias)
  "Byte POSITION moved with BIAS through one change: MAP its EDIT-SHAPE, or a
function of a position and a bias; JOINS the characters it made by joining
octets (EDITS-JOINS), or NIL."
  (let ((moved (if (functionp map) (funcall map position bias) (shape-position position map bias))))
    (if joins (joined-position moved joins bias) moved)))

(defun map-position (position batch bias)
  "Map byte POSITION in the text before BATCH to the text after it. BIAS is
:BEFORE or :AFTER: a position at an insertion point, or inside deleted text,
lands before or after the inserted text respectively, and one that would land
inside a character the edits made by joining octets, before or after it
\(JOINED-POSITION). Complexity: O(log edits)."
  (declare (type fixnum position))
  (position-through position (batch-link-map batch) (batch-joins batch) bias))

(defun map-forward (position from to bias)
  "Map byte POSITION in version FROM to version TO, which must be FROM or one of
its successors, with BIAS as in MAP-POSITION; FROM and TO may be versions or
their links. Complexity: O(versions between × log edits)."
  (declare (type fixnum position))
  (let ((link (if (version-p from) (version-link from) from))
        (to (if (version-p to) (version-link to) to)))
    (loop until (eq link to)
          do (let ((next (link-next link)))
               (unless next
                 (error "A version is not a successor of the one a position was given in."))
               (setf position (position-through position (link-map next) (link-joins next) bias)
                     link next)))
    position))

;;; A splice, and the places a change is at

(defun inverse-shape (shape)
  "The EDIT-SHAPE of the edits that take those of SHAPE back, in the text SHAPE's
edits made. Complexity: O(edits)."
  (declare (type fixvec shape))
  (let ((out (make-array (length shape) :element-type 'fixnum)))
    (loop for i of-type fixnum from 0 below (length shape) by 3
          do (setf (aref out i) (+ (aref shape i) (if (zerop i) 0 (aref shape (1- i))))
                   (aref out (+ i 1)) (+ (aref shape (+ i 1)) (aref shape (+ i 2)))
                   (aref out (+ i 2)) (- (aref shape (+ i 2)))))
    out))

(defun splice-batch (before after spans inserted)
  "The batch of a splice, which made the rope AFTER of BEFORE by taking away
SPANS, a vector of (START . END) in order and apart, and putting INSERTED
octets in place of the first, as an undo step takes it back: a swap of the
whole text, both texts kept and nothing copied, that moves positions either
way as the same change made by edits does (MAP-POSITION). Complexity:
O(spans × log n)."
  (let ((shape (make-array (* 3 (length spans)) :element-type 'fixnum)) (growth inserted))
    (loop for (start . end) across spans
          for i from 0 by 3
          do (setf growth (- growth (- end start))
                   (aref shape i) start (aref shape (+ i 1)) end (aref shape (+ i 2)) growth))
    (flet ((through (shape joins)
             (lambda (position bias) (position-through position shape joins bias))))
      (let ((back (inverse-shape shape)))
        (swap-batch before after (through shape (edits-joins after shape)) (through back (edits-joins before back))
                    shape)))))

(defun batch-taken-back (batch before)
  "The batch that takes BATCH, a change of the whole text (its SWAP), back from
the rope BEFORE, the text it made. O(1), and O(edits) for a splice."
  (let* ((swap (batch-swap batch)) (shape (swap-shape swap)))
    (swap-batch before (swap-before swap) (swap-backward swap) (swap-forward swap) (and shape (inverse-shape shape)))))

(defun batch-first-place (batch)
  "Where the first change BATCH made begins in the text after it; NIL for a
change of the whole text whose places are not known. O(1)."
  (let ((shape (if (batch-swap batch) (swap-shape (batch-swap batch)) (batch-shape batch))))
    (and shape (plusp (length shape)) (aref shape 0))))

(defun batch-last-place (batch)
  "Where the last change BATCH made ends in the text after it; NIL for a change
of the whole text whose places are not known. Complexity: O(log edits)."
  (let* ((swap (batch-swap batch)) (shape (and swap (swap-shape swap))) (count (batch-edit-count batch)))
    (cond (shape (map-position (aref shape (- (length shape) 2)) batch :after))
          ((plusp count) (batch-edit-position batch (1- count))))))

;;; What changed between two versions

(defun stretches-through (stretches shape)
  "STRETCHES, as CHANGED-STRETCHES gives them up to the text before the edits
of SHAPE (an EDIT-SHAPE), carried through them: each edit joined to the
stretches it meets or touches, those after it moved. STRETCHES are taken
apart to make the result, which is made in them where it can be.
Complexity: O(edits + stretches)."
  (declare (type fixvec shape))
  (let* ((n (floor (length shape) 3))
         (k 0) (out '()) (spare '())
         ;; between stretches, the text before SHAPE less the first version's; after it less before
         (shift 0) (delta 0))
    (declare (type fixnum n k shift delta))
    (loop
      (let ((stretch (first stretches))
            (edit (< k n)))
        (unless (or stretch edit) (return))
        (let* ((start (min (if stretch (third stretch) most-positive-fixnum)
                           (if edit (aref shape (* 3 k)) most-positive-fixnum)))
               (end start) (old-start (- start shift)) (grown 0))
          (declare (type fixnum start end old-start grown))
          ;; everything that meets what is gathered so far, gathered
          (loop
            (let ((stretch (first stretches))
                  (edit (< k n)))
              (cond ((and stretch (<= (the fixnum (third stretch)) end))
                     (setf end (max end (the fixnum (fourth stretch)))
                           shift (- (the fixnum (fourth stretch)) (the fixnum (second stretch))))
                     (let ((cell stretches))
                       (setf stretches (cdr cell) (cdr cell) spare spare cell)))
                    ((and edit (<= (aref shape (* 3 k)) end))
                     (setf end (max end (aref shape (+ (* 3 k) 1))))
                     (incf grown (- (aref shape (+ (* 3 k) 2)) (if (zerop k) 0 (aref shape (- (* 3 k) 1)))))
                     (incf k))
                    (t (return)))))
          (if spare
              (let ((cell spare))
                (setf spare (cdr cell) (cdr cell) out out cell)
                (setf (first (car cell)) old-start (second (car cell)) (- end shift)
                      (third (car cell)) (+ start delta) (fourth (car cell)) (+ end delta grown)))
              (push (list old-start (- end shift) (+ start delta) (+ end delta grown)) out))
          (incf delta grown))))
    (nreverse out)))

(defun version-batches (from to)
  "The batches of edits that made each version after FROM up to TO, in order:
NIL when TO is FROM, :WHOLE when the whole text was swapped between them or TO
is not after FROM. Only the history between them is read, never a text.
Complexity: O(versions between)."
  (let ((batches '()) (at (version-trail from)) (end (version-trail to)))
    (loop until (eq at end)
          do (let ((batch (car at)))
               (unless (batch-p batch)
                 (return-from version-batches :whole))
               (push batch batches)
               (setf at (cdr at))))
    (nreverse batches)))

(defun version-shapes (from to)
  "The EDIT-SHAPEs of the batches that made each version after FROM up to TO,
in order, as VERSION-BATCHES gives the batches, but always known while the
text was edited and not swapped: NIL when TO is FROM, :WHOLE when the whole
text was swapped between them or TO is not after FROM. Complexity:
O(versions between)."
  (let ((shapes '()) (at (version-link from)) (end (version-link to)))
    (loop until (eq at end)
          do (let ((next (link-next at)))
               (unless (and next (typep (link-map next) 'fixvec))
                 (return-from version-shapes :whole))
               (push (link-map next) shapes)
               (setf at next)))
    (nreverse shapes)))

(defun batch-rope-before (batch after)
  "The text BATCH, a batch of edits, was made to, from AFTER, the text it
made: its edits undone, AFTER left as it is, and no batch made for them (as
TEXT-BEFORE-BATCH makes one). Complexity: that of APPLY-EDITS."
  (values (apply-edits after (batch-undo-edits batch))))

(defun unchanged-before (version now)
  "How far into the text the changes from VERSION, a version of a text, to
NOW, a later one, leave it as it was: the start of the first change (the
text's end when there is none, MOST-POSITIVE-FIXNUM); NIL when that is not
known, VERSION not before NOW or the text swapped whole. Two more values:
where in NOW's text the changes end, the text after that being VERSION's
from that place less the third value, how many octets longer the changes made
the text; NIL and 0 when there are none. Complexity: O(versions between, and
log edits for each)."
  (let ((batches (version-batches version now))
        (low most-positive-fixnum) (high nil) (growth 0))
    (unless (eq batches :whole)
      (dolist (batch batches (values low high growth))
        (when (batch-swap batch) (return nil))
        (let ((count (batch-edit-count batch)))
          (when (plusp count)
            (setf low (min low (batch-edit-start batch 0))
                  high (max (if high (map-position high batch :after) 0)
                            (map-position (batch-edit-end batch (1- count)) batch :after)))
            (incf growth (batch-growth batch))))))))

(defun changed-stretches (from to)
  "The stretches of a text that differ between its versions FROM and TO, TO
the later: a list in order of (OLD-START OLD-END NEW-START NEW-END), byte
offsets of each in FROM's text and in TO's, the text between them the same in
both; :WHOLE when that is not known, the whole text swapped between them or TO
not after FROM. The edits of every version between are taken in one pass.
Complexity: O(edits + stretches) for each version between."
  (let ((shapes (version-shapes from to)))
    (if (eq shapes :whole)
        :whole
        (let ((stretches '()))
          (dolist (shape shapes stretches)
            (setf stretches (stretches-through stretches shape)))))))

;;; A count of lines carried through the edits made since

(defvar *carried-count-octets* (* 1024 1024)
  "Octets of changed text, before and after, up to which a count of lines made
of one version of a text gives the line numbers of later versions
\(CARRY-TALLY); past it they wait for the text to be counted again.")

(define-record (change-window (:constructor make-change-window ()) (:copier nil))
  "A stretch of a text that differs between the version a count of its lines
was made of and a later one, with an octet more on each side: from OLD-START
below OLD-END in the text counted, from NEW-START below NEW-END in the later
one. BEFORE and AFTER are the line ends the text has gained before the window
and through it; FIRST-LINE the line at OLD-START once the count has passed
it, else -1; OLD-LINES and NEW-LINES the line ends in the window on each
side."
  (old-start 0 :type fixnum :documentation "Where a CHANGE-WINDOW begins in the text counted.")
  (old-end 0 :type fixnum :documentation "Where a CHANGE-WINDOW ends in the text counted.")
  (new-start 0 :type fixnum :documentation "Where a CHANGE-WINDOW begins in the text now.")
  (new-end 0 :type fixnum :documentation "Where a CHANGE-WINDOW ends in the text now.")
  (before 0 :type fixnum :documentation "The line ends the text has gained before a CHANGE-WINDOW.")
  (after 0 :type fixnum :documentation "The line ends the text has gained up to a CHANGE-WINDOW's end.")
  (first-line -1 :type fixnum
              :documentation "The line at a CHANGE-WINDOW's start in the text
counted, or -1 while the count has not passed it.")
  (old-lines 0 :type fixnum :documentation "The line ends in a CHANGE-WINDOW in the text counted.")
  (new-lines 0 :type fixnum :documentation "The line ends in a CHANGE-WINDOW in the text now."))

(setf (documentation 'make-change-window 'function) "Return a CHANGE-WINDOW, for CARRIED-WINDOWS to fill in.")

(define-record (carried-tally (:constructor %carry-tally (tally rope at)) (:copier nil))
  "TALLY, the count of the lines of ROPE, the text of one version, carried to
the versions after it: the line numbers of a text edited while it is counted,
known as soon as the count has passed them, as exact as the count. AT is the
link (VERSION-LINK) of the latest version it was carried to, which holds no
text; STRETCHES what differs between ROPE and that version's text
\(CHANGED-STRETCHES); WINDOWS those stretches as CHANGE-WINDOWs, in order, a
vector, for halving; SPARE the vector the next carry fills, and FREE the
windows it may fill them with, so that a carry makes nothing new once they
are large enough; TOUCHED, pairs of offsets, the stretches the edits reached
since the carry before, in the text now. LOST is :LOST once the edits cannot be carried (the
whole text swapped, a version not after the last, more changed than
*CARRIED-COUNT-OCTETS*), else NIL."
  (tally nil :type tally :read-only t :documentation "The count of lines a CARRIED-TALLY carries.")
  (rope nil :type rope :read-only t :documentation "The text a CARRIED-TALLY's count is of.")
  (at nil :type link :documentation "The link of the latest version a CARRIED-TALLY was carried to.")
  (stretches '()
             :documentation "What differs between a CARRIED-TALLY's text and the
latest it was carried to (CHANGED-STRETCHES).")
  (windows (make-array 0 :adjustable t :fill-pointer 0) :type vector
           :documentation "The CHANGE-WINDOWs of a CARRIED-TALLY, in order, a vector with a fill pointer.")
  (spare (make-array 0 :adjustable t :fill-pointer 0) :type vector
         :documentation "The vector a CARRIED-TALLY's next carry fills with its windows.")
  (free (make-array 0 :adjustable t :fill-pointer 0) :type vector
        :documentation "CHANGE-WINDOWs a CARRIED-TALLY's carries may fill in, in no order.")
  (touched (make-array 16 :element-type 'fixnum :adjustable t :fill-pointer 0) :read-only t
           :documentation "Pairs of offsets: the stretches the edits since a CARRIED-TALLY was last carried reached.")
  (lost nil :documentation "LOST once a CARRIED-TALLY cannot be carried, else NIL."))

(defun carry-tally (tally version)
  "Return TALLY, a count of the lines of VERSION's text, ready to be carried
to the versions after it (CARRIED-LINE-NUMBER and the others)."
  (%carry-tally tally (version-rope version) (version-link version)))

(defun note-touched (touched shape)
  "Carry TOUCHED, pairs of offsets, through the edits of SHAPE (an
EDIT-SHAPE), and add the stretches they wrote, as offsets in the text after
them."
  (declare (type fixvec shape))
  (loop for i from 0 below (fill-pointer touched) by 2
        do (setf (aref touched i) (shape-position (aref touched i) shape :before)
                 (aref touched (1+ i)) (shape-position (aref touched (1+ i)) shape :after)))
  (loop for i of-type fixnum from 0 below (length shape) by 3
        do (let* ((before (if (zerop i) 0 (aref shape (1- i))))
                  (start (+ (aref shape i) before))
                  (inserted (+ (- (aref shape (+ i 2)) before) (- (aref shape (+ i 1)) (aref shape i)))))
             (vector-push-extend start touched)
             (vector-push-extend (+ start inserted) touched))))

(defun order-touched (touched)
  "Put TOUCHED's stretches, pairs of offsets, in the order of their starts,
each end raised to the furthest any stretch up to it reaches: what TOUCHED-P
bisects. Complexity: O(n log n) in the stretches."
  (let ((n (floor (fill-pointer touched) 2)))
    (when (> n 1)
      (let ((pairs (sort (loop for i from 0 below (* 2 n) by 2
                               collect (cons (aref touched i) (aref touched (1+ i))))
                         #'< :key #'car))
            (furthest most-negative-fixnum))
        (loop for (start . end) in pairs
              for i from 0 by 2
              do (setf furthest (max furthest end)
                       (aref touched i) start
                       (aref touched (1+ i)) furthest))))))

(defun touched-p (touched start end)
  "True when one of TOUCHED's stretches, put in order by ORDER-TOUCHED,
reaches from START to END, both included. Complexity: O(log n)."
  (let ((count (tuatara.runtime:bisect (i 0 (floor (fill-pointer touched) 2)) (<= (aref touched (* 2 i)) end))))
    ;; of the COUNT stretches that start at END or before, the last reaches furthest
    (and (plusp count) (>= (aref touched (1+ (* 2 (1- count)))) start))))

(defun fill-change-windows (carried new stretches touched)
  "The CHANGE-WINDOWs of CARRIED for STRETCHES, what differs between its text
and NEW, the text now, in order in CARRIED's spare vector: those of before
that stand where they stood kept, their line ends counted again only where
TOUCHED (pairs of offsets in order, ORDER-TOUCHED) says the edits reached
them, the others filled in from CARRIED's free windows, those of before not
kept put among the free ones. NIL when the windows hold more than
*CARRIED-COUNT-OCTETS*. Complexity: O(w log t + the octets of the windows
counted), for w windows and t stretches touched."
  (let* ((old (carried-tally-rope carried))
         (before (carried-tally-windows carried)) (k 0) (count (length before))
         (windows (carried-tally-spare carried)) (free (carried-tally-free carried))
         (size 0) (from -1) (to 0) (new-from 0) (new-to 0))
    (declare (type fixnum k count size from to new-from new-to))
    (setf (fill-pointer windows) 0)
    (flet ((finish ()
             ;; the window from FROM below TO, as the one before it where it is the same
             (incf size (+ (- to from) (- new-to new-from)))
             (when (> size *carried-count-octets*) (return-from fill-change-windows nil))
             (loop while (and (< k count) (< (change-window-old-start (aref before k)) from))
                   do (vector-push-extend (aref before k) free)
                      (incf k))
             (let* ((same (and (< k count) (= (change-window-old-start (aref before k)) from)
                               (= (change-window-old-end (aref before k)) to)))
                    (window (cond (same (prog1 (aref before k) (incf k)))
                                  ((plusp (fill-pointer free)) (vector-pop free))
                                  (t (make-change-window)))))
               (if same
                   (when (or (/= (- new-to new-from)
                                 (- (change-window-new-end window) (change-window-new-start window)))
                             (touched-p touched new-from new-to))
                     (setf (change-window-new-lines window) -1))
                   (setf (change-window-old-start window) from (change-window-old-end window) to
                         (change-window-first-line window) -1
                         (change-window-old-lines window) (rope-count-newlines old from to)
                         (change-window-new-lines window) -1))
               (setf (change-window-new-start window) new-from (change-window-new-end window) new-to)
               (when (minusp (change-window-new-lines window))
                 (setf (change-window-new-lines window) (rope-count-newlines new new-from new-to)))
               (vector-push-extend window windows))))
      (dolist (stretch stretches)
        (destructuring-bind (old-start old-end new-start new-end) stretch
          (declare (type fixnum old-start old-end new-start new-end))
          (let ((start (max 0 (1- old-start))))
            (if (and (>= from 0) (< start to))
                (setf to (min (rope-octet-length old) (1+ old-end))
                      new-to (min (rope-octet-length new) (1+ new-end)))
                (progn (when (>= from 0) (finish))
                       (setf from start
                             to (min (rope-octet-length old) (1+ old-end))
                             new-from (max 0 (1- new-start))
                             new-to (min (rope-octet-length new) (1+ new-end))))))))
      (when (>= from 0) (finish)))
    (loop while (< k count)
          do (vector-push-extend (aref before k) free)
             (incf k))
    (let ((gained 0))
      (declare (type fixnum gained))
      (loop for window across windows
            do (setf (change-window-before window) gained)
               (incf gained (- (change-window-new-lines window) (change-window-old-lines window)))
               (setf (change-window-after window) gained)))
    windows))

(defun carried-windows (carried version)
  "Carry CARRIED to VERSION, the version it was last carried to or one after
it: its CHANGE-WINDOWs, in order in a vector with a fill pointer, :LOST when
the edits cannot be carried, from then on.
The line ends of a window are counted again only when the edits since reached
it, those of its old side only when it is new. Called on the editor's thread:
CARRIED is changed in place. Complexity: O(e log e + w log e + the octets of
the windows the edits reached), for e edits since it was last carried and w
windows."
  (let ((link (version-link version)))
    (cond ((carried-tally-lost carried) :lost)
          ((eq (carried-tally-at carried) link) (carried-tally-windows carried))
          (t (let ((at (carried-tally-at carried))
                   (stretches (carried-tally-stretches carried))
                   (touched (carried-tally-touched carried)))
               (setf (fill-pointer touched) 0)
               (flet ((lose ()
                        (setf (carried-tally-stretches carried) '()
                              (fill-pointer (carried-tally-windows carried)) 0
                              (fill-pointer (carried-tally-spare carried)) 0
                              (carried-tally-lost carried) :lost)
                        (return-from carried-windows :lost)))
                 (loop until (eq at link)
                       do (let* ((next (link-next at))
                                 (map (and next (link-map next))))
                            (unless (typep map 'fixvec) (lose))
                            (setf stretches (stretches-through stretches map))
                            (note-touched touched map)
                            (setf at next)))
                 (order-touched touched)
                 (let ((windows (fill-change-windows carried (version-rope version) stretches touched)))
                   (unless windows (lose))
                   (setf (carried-tally-at carried) at (carried-tally-stretches carried) stretches
                         (carried-tally-spare carried) (carried-tally-windows carried)
                         (carried-tally-windows carried) windows)
                   windows)))))))

(defun carried-lost-p (carried version)
  "True when CARRIED cannot be carried to VERSION (CARRIED-TALLY's LOST): its
line numbers are then those of a count made again."
  (eq :lost (carried-windows carried version)))

(defun last-window (windows offset &key old)
  "The last of WINDOWS (CHANGE-WINDOWs in order, a vector) beginning at
OFFSET or before, in the text now, or with OLD in the text counted; NIL when
none does. Complexity: O(log windows)."
  (declare (type vector windows))
  (let ((k (tuatara.runtime:bisect (mid 0 (length windows))
             (let ((window (aref windows mid)))
               (<= (if old (change-window-old-start window) (change-window-new-start window)) offset)))))
    (and (plusp k) (aref windows (1- k)))))

(defun window-first-line (carried window)
  "The line at WINDOW's start in CARRIED's text counted, kept once the count
has passed it; NIL before."
  (if (>= (change-window-first-line window) 0)
      (change-window-first-line window)
      (let ((line (tally-line-number (carried-tally-tally carried) (carried-tally-rope carried)
                                     (change-window-old-start window))))
        (when line (setf (change-window-first-line window) line))
        line)))

(defun carried-line-number (carried version byte)
  "The line, from 0, holding offset BYTE of VERSION's text, from CARRIED's
count once it has passed that place; NIL before, or when the edits since
cannot be carried. Reads at most a segment of the text and the part of a
changed window before BYTE."
  (let ((windows (carried-windows carried version))
        (tally (carried-tally-tally carried)) (old (carried-tally-rope carried)))
    (unless (eq windows :lost)
      (let ((window (last-window windows byte)))
        (cond ((null window) (tally-line-number tally old byte))
              ((< byte (change-window-new-end window))
               (let ((line (window-first-line carried window)))
                 (and line (+ line (change-window-before window)
                              (rope-count-newlines (version-rope version) (change-window-new-start window) byte)))))
              (t (let ((line (tally-line-number tally old (+ (change-window-old-end window)
                                                            (- byte (change-window-new-end window))))))
                   (and line (+ line (change-window-after window))))))))))

(defun carried-line-start (carried version line)
  "Where line LINE, from 0, of VERSION's text starts, from CARRIED's count once
it has passed that line; NIL before, or when the edits since cannot be
carried. Reads at most a segment of the text, or of a changed window, and
halves the windows: O(segment + log windows)."
  (let ((windows (carried-windows carried version))
        (tally (carried-tally-tally carried)) (old (carried-tally-rope carried)))
    (unless (eq windows :lost)
      ;; I: the last window that begins on a line before LINE, as far as the count has passed; the first
      ;; lines of those it has passed rise with the windows, and those it has not passed come last
      (let* ((i (1- (tuatara.runtime:bisect (k 0 (length windows))
                      (let* ((window (aref windows k))
                             (first (window-first-line carried window)))
                        (and first (< (+ first (change-window-before window)) line))))))
             (window (and (>= i 0) (aref windows i))))
        (if (and window (<= line (+ (window-first-line carried window) (change-window-before window)
                                    (change-window-new-lines window))))
            (let ((end (rope-nth-newline (version-rope version) (change-window-new-start window)
                                         (change-window-new-end window)
                                         (- line (window-first-line carried window) (change-window-before window)))))
              (and end (1+ end)))
            ;; in the stretch after WINDOW, the same in both texts: the count gives it, once it has passed it
            (let* ((shift (if window (- (change-window-new-end window) (change-window-old-end window)) 0))
                   (gained (if window (change-window-after window) 0))
                   (start (tally-line-start tally old (- line gained))))
              (and start (+ start shift))))))))

(defun carried-counted-lines (carried version)
  "Two values: the line ends CARRIED's count has passed in VERSION's text, from
its start, and the offset there; NIL when the edits since cannot be carried."
  (let ((windows (carried-windows carried version)))
    (unless (eq windows :lost)
      (multiple-value-bind (lines reached) (tally-counted-lines (carried-tally-tally carried))
        (let ((window (last-window windows reached :old t)))
          (cond ((null window) (values lines reached))
                ((< reached (change-window-old-end window))
                 ;; within the window, where the count stands at its start (which may be its end, when
                 ;; all of it went)
                 (let ((first (window-first-line carried window)))
                   (and first (values (+ first (change-window-before window)) (change-window-new-start window)))))
                (t (values (+ lines (change-window-after window))
                           (+ (change-window-new-end window) (- reached (change-window-old-end window)))))))))))

;;; Anchors

(defun check-anchor-position (version position)
  "Signal an error unless byte POSITION is within VERSION's text."
  (declare (type fixnum position))
  (let ((size (rope-octet-length (version-rope version))))
    (unless (<= 0 position size)
      (error "Anchor position ~a is outside the text (0..~a)." position size))))

(defun make-anchor (version position &key (bias :before))
  "Return an anchor at byte POSITION of VERSION with BIAS (:BEFORE by default)."
  (declare (type fixnum position))
  (check-anchor-position version position)
  (%make-anchor (version-link version) position bias))

(defun anchor-position (anchor version)
  "Return ANCHOR's byte position in VERSION, mapping it forward from the version
it was last resolved in and caching the result. VERSION must be that version or
a successor of it."
  (let ((link (version-link version)))
    (unless (eq (anchor-link anchor) link)
      (note-anchor anchor)
      (setf (anchor-cached anchor)
            (map-forward (anchor-cached anchor) (anchor-link anchor) link (anchor-bias anchor))
            (anchor-link anchor) link)))
  (anchor-cached anchor))

(defun anchor-move (anchor version position)
  "Set ANCHOR to byte POSITION of VERSION."
  (declare (type fixnum position))
  (check-anchor-position version position)
  (note-anchor anchor)
  (setf (anchor-cached anchor) position
        (anchor-link anchor) (version-link version))
  anchor)
