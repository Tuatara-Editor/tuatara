;;;; lisp/files/scratch-lists.lisp --- Octets and lists too long for memory, kept in scratch files with no name.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A SPOOL takes octets as they come and gives them back in order: the latest
;;;; in memory, the others in a scratch file with no name, which is gone with its
;;;; descriptor. On it stand the lists of WITH-SCRATCH-LISTS, for work that goes
;;;; through directories once, writing down what it meets, and then through what
;;;; it wrote down, however many files there are.

(in-package #:tuatara.defaults)

(defparameter *spool-held-octets* (* 256 1024)
  "How many octets a SPOOL holds in memory before writing them to its scratch file.")

(define-record (spool (:constructor make-spool ()) (:copier nil))
  "Octets added a few at a time (SPOOL-ADD) and read again later (SPOOL-PIECES),
the latest in memory, the others in a scratch file with no name."
  (held '() :documentation "The octets last added to SPOOL, a vector for each time, the latest first.")
  (held-octets 0 :documentation "How many octets those are.")
  (fd nil :documentation "The scratch file with the others, its descriptor (FD), or NIL.")
  (size 0 :documentation "How many octets SPOOL has in that file."))

(defun spool-add (spool octets)
  "Add OCTETS, a vector not changed later, to SPOOL. A FILE-SYSTEM-ERROR or REFUSAL
when the disk does not take what no longer fits in memory: what was held there is
then held still."
  (push octets (spool-held spool))
  (when (> (incf (spool-held-octets spool) (length octets)) *spool-held-octets*)
    (let ((octets (tuatara.text:join-octets (reverse (spool-held spool)))))
      (unless (spool-fd spool)
        (setf (spool-fd spool) (tuatara.io:open-scratch-file (tuatara.io:cache-directory))))
      (tuatara.io:write-octets (spool-fd spool) octets :at (spool-size spool) :path "a scratch file")
      (incf (spool-size spool) (length octets))
      (spool-let-go spool))))

(defun spool-let-go (spool)
  "Forget what SPOOL holds in memory."
  (setf (spool-held spool) '() (spool-held-octets spool) 0))

(defun spool-pieces (spool)
  "What was added to SPOOL, in order, as PIECES-SOURCE takes it."
  (nconc (and (spool-fd spool) (list (cons (spool-fd spool) (spool-size spool)))) (reverse (spool-held spool))))

(defun spool-close (spool)
  "Let go of all SPOOL has."
  (spool-let-go spool)
  (when (spool-fd spool)
    (tuatara.runtime:close-fd-quietly (shiftf (spool-fd spool) nil) "a scratch file")))

(defun pieces-source (pieces)
  "A source for SUM-SOURCE of the octets of PIECES one after another, each a vector
of octets or the descriptor (FD) of a file and how many it has, (FD . SIZE)."
  (let ((at 0))
    (lambda (buffer)
      (loop with filled = 0
            while (and buffer pieces (< filled (length buffer)))
            do (let* ((piece (first pieces)) (size (if (consp piece) (cdr piece) (length piece)))
                      (end (min (length buffer) (+ filled (- size at)))))
                 (if (consp piece)
                     (unless (= (- end filled) (tuatara.io:read-fd-at (car piece) buffer at :start filled :end end))
                       (refuse "a scratch file was cut short"))
                     (replace buffer piece :start1 filled :end1 end :start2 at))
                 (incf at (- end filled))
                 (setf filled end)
                 (when (= at size) (setf at 0) (pop pieces)))
            finally (return filled)))))

;;; Lists of records

(defmacro with-scratch-lists ((lists) &body body)
  "Run BODY with LISTS new lists that take little memory however long they grow,
each by a name of the caller's, and give what BODY gives. SCRATCH-LIST-ADD adds a
record to one of them, MAP-SCRATCH-LIST goes through one. For work that must know
all it has to do before it begins: it goes through the directories once, listing
what is there, and then through its list, so that a file gone meanwhile is still
told of.

What does not fit in memory is in scratch files with no name in the cache directory,
one for each long list. They are gone when BODY is left, however it is, and LISTS is
of no use after that. One thread at a time uses LISTS."
  `(let ((,lists (make-hash-table :test 'equal)))
     (unwind-protect (progn ,@body)
       (close-scratch-lists ,lists))))

(defun close-scratch-lists (lists)
  "Let go of all that LISTS, of WITH-SCRATCH-LISTS, hold."
  (loop for spool being the hash-values of lists do (spool-close spool))
  (clrhash lists))

(defun octets-counted (octets)
  "OCTETS after their number, in four octets, as COUNTED-OCTETS finds them again."
  (tuatara.text:join-octets
   (list (tuatara.text:octets-put-integer (make-array 4 :element-type '(unsigned-byte 8)) (length octets) 4 :at 0)
         octets)))

(defun counted-octets (octets start)
  "Where what OCTETS-COUNTED wrote at START in OCTETS begins and ends, two values; NIL
when it is not all there."
  (let ((size (tuatara.text:octets-integer octets start 4)))
    (and size (<= (+ start 4 size) (length octets))
         (values (+ start 4) (+ start 4 size)))))

(defun scratch-field-text (field)
  "FIELD, a field of SCRATCH-LIST-ADD, as text that SCRATCH-FIELD reads: a letter for
what it is, then what it holds."
  (etypecase field
    (null "n")
    (string (concatenate 'string "s" field))
    (integer (format nil "i~d" field))
    (keyword (concatenate 'string "k" (symbol-name field)))
    (tuatara.io:stamp
     (format nil "t~{~d~^ ~}"
             (list (tuatara.io:stamp-dev field) (tuatara.io:stamp-ino field) (tuatara.io:stamp-size field)
                   (tuatara.io:stamp-mtime field) (tuatara.io:stamp-nlink field) (tuatara.io:stamp-mode field)
                   (tuatara.io:stamp-uid field) (tuatara.io:stamp-gid field) (tuatara.io:stamp-ctime field))))))

(defun scratch-field (text)
  "The field that SCRATCH-FIELD-TEXT wrote as TEXT."
  (let ((rest (subseq text 1)))
    (ecase (char text 0)
      (#\n nil)
      (#\s rest)
      (#\i (parse-integer rest))
      (#\k (intern rest :keyword))
      (#\t (apply #'tuatara.io:make-stamp (mapcar #'parse-integer (uiop:split-string rest :separator " ")))))))

(defun scratch-list-add (lists name &rest fields)
  "Add a record of FIELDS at the end of the list called NAME, a string, a keyword or an
object of the caller's (EQUAL), of LISTS (WITH-SCRATCH-LISTS); its first record
makes the list. A field is a string, whatever it holds, an integer, a keyword, a
stamp (PATH-STAMP) or NIL. When the disk takes no more, a FILE-SYSTEM-ERROR or a
REFUSAL."
  (spool-add (or (gethash name lists) (setf (gethash name lists) (make-spool)))
             (octets-counted
              (tuatara.text:join-octets
               (loop for field in fields
                     collect (octets-counted (tuatara.text:string-octets (scratch-field-text field))))))))

(defun map-scratch-list (function lists name)
  "Call FUNCTION with the fields of each record of the list called NAME of LISTS
\(WITH-SCRATCH-LISTS), in the order they were added; never when nothing was added to
it. The list stays, to be gone through again. A job asked to stop ends between two
records (JOB-CHECK-STOP). Complexity: O(what the list holds), in memory of 64 KB
and a record."
  (let ((spool (gethash name lists)))
    (when spool
      (let ((source (pieces-source (spool-pieces spool))) (buffer (file-piece 65536))
            (rest (make-array 0 :element-type '(unsigned-byte 8))))
        (loop for n = (funcall source buffer)
              while (plusp n)
              do (let ((octets (tuatara.text:join-octets (list rest (subseq buffer 0 n)))) (start 0))
                   (loop
                     (multiple-value-bind (from to) (counted-octets octets start)
                       (unless from (return))
                       (tuatara.runtime:job-check-stop)
                       (apply function
                              (loop while (< from to)
                                    collect (multiple-value-bind (begin end) (counted-octets octets from)
                                              (setf from end)
                                              (scratch-field
                                               (tuatara.text:octets-string octets :start begin :end end)))))
                       (setf start to)))
                   (setf rest (subseq octets start))))))))
