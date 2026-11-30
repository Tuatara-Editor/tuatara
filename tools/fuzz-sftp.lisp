;;;; tools/fuzz-sftp.lisp --- Fuzz the reader of what an SFTP server answers.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Loaded by tools/fuzz-lisp.sh sftp, after tools/fuzz-common.lisp. Writes what a server
;;;; answers over a session (its version and extensions, handles, attributes
;;;; with every field, names, data, statuses with words, an extended reply),
;;;; spoils copies ROUNDS times from SEED (octets changed, cut, put in, lengths
;;;; and counts made huge, packets repeated and mixed) and reads each as the
;;;; client reads a server, packet by packet. A failure is an error other than
;;;; a malformed message, a stream read past the deadline, or the heap growing
;;;; past the cap; the octets that made it are written to build/fuzz/ and the
;;;; run ends with exit 1.

(defpackage #:tuatara.fuzz-sftp
  (:use #:cl #:tuatara.fuzz)
  (:documentation "The SFTP client's fuzzer, run by tools/fuzz-lisp.sh sftp."))

(in-package #:tuatara.fuzz-sftp)

(check-reaches)

(defun packets-octets (packets)
  "The octets a server sends as PACKETS, each (KIND . FIELDS) as the client's
SFTP-PUT writes fields."
  (let ((box (tuatara.frontend:make-outbox)))
    (dolist (packet packets)
      (let ((at (tuatara.frontend:outbox-fill box)))
        (tuatara.frontend:put-number box 0 4 :big-endian t)
        (tuatara.frontend:put-number box (second (assoc (first packet) tuatara.defaults::*sftp-types*)) 1)
        (dolist (field (rest packet)) (tuatara.defaults::sftp-put box field))
        (tuatara.text:octets-put-integer (tuatara.frontend:outbox-octets box)
                                         (- (tuatara.frontend:outbox-fill box) at 4) 4 :at at :big-endian t)))
    (subseq (tuatara.frontend:outbox-octets box) 0 (tuatara.frontend:outbox-fill box))))

(defun attributes-fields (size)
  "The fields of a file's attributes with every flag, SIZE its size, two attributes of the server's own."
  (list #x8000000F (list :u64 size) 1000 1000 #o100644 1793889089 1793889089 2 "a@x" "1" "b@x" "two"))

(defparameter *session*
  (packets-octets
   (list (list :version 3 "posix-rename@openssh.com" "1" "fsync@openssh.com" "1")
         (list* :attrs 1 (attributes-fields 12))
         (list :handle 2 "handle-one")
         (list :data 3 "hello there, world")
         (list :status 4 1 "End of file" "")
         (list* :name 5 3 (append (list* "a.txt" "-rw-r--r-- a.txt" (attributes-fields 1))
                                  (list "sub" "drwxr-xr-x sub" 4 #o40755)
                                  (list (format nil "odd~cname" #\Newline) "x" 0)))
         (list :status 6 2 "No such file" "en")
         (list :status 7 4)
         (list :extended-reply 8 (list :u64 4096))
         (list :status 9 0 "" "")))
  "What a server answers over a short session, the version first.")

(defun swapped (octets)
  "OCTETS with their two halves, cut at a place chosen at random, swapped."
  (let ((at (pick (length octets))))
    (concatenate 'tuatara.text:octets (subseq octets at) (subseq octets 0 at))))

(defun read-stream (octets)
  "Read OCTETS as the client reads what a server says, packet by packet, each
answer's number taken and its fields read; ends at their end or the first
malformed packet."
  (let ((inbox (tuatara.frontend:make-inbox nil :editor :octets (copy-seq octets) :end (length octets))))
    (handler-case
        (loop for kind = (tuatara.defaults::sftp-take-packet inbox)
              while kind
              do (if (eq kind :version)
                     (tuatara.defaults::sftp-take-version inbox)
                     (progn (tuatara.frontend:take-number inbox 4 :big-endian t)
                            (tuatara.defaults::sftp-take-answer inbox kind))))
      (tuatara.frontend:malformed-message () nil))))

(handler-case (read-stream *session*)
  (error (e) (failed 0 *session* "the session itself does not read: ~a" e)))

(run-rounds (lambda (round) (declare (ignore round)) (spoil-octets *session* :own (list #'swapped)))
            (lambda (octets how round) (declare (ignore how round)) (read-stream octets))
            :what "streams")
