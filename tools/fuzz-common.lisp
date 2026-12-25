;;;; tools/fuzz-common.lisp --- What the Lisp fuzzers share: the tree, the limits, the fence, and how a run fails.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Loaded first by tools/fuzz-lisp.sh, which sets the environment the limits are read from, and then the
;;;; fuzzer of the kind (tools/fuzz-pdf.lisp, fuzz-remote.lisp, fuzz-sftp.lisp,
;;;; fuzz-terminal.lisp).

(defpackage #:tuatara.fuzz
  (:use #:cl)
  (:export #:*root* #:*kind* #:*kept-type* #:*rounds* #:*seed* #:*deadline* #:*heap-cap* #:*random*
           #:environment-integer #:failed #:fuzz-failure #:checked #:check-reaches #:pick #:random-octets
           #:spoil-octets #:run-rounds)
  (:documentation "What the fuzzers of tools/ have in common."))

(in-package #:tuatara.fuzz)

(defvar *root* (pathname (concatenate 'string (string-right-trim "/" (sb-ext:posix-getenv "FUZZ_ROOT")) "/"))
  "The Tuatara source tree fuzzed, as tools/fuzz-lisp.sh gives it.")

(defvar *kind* (sb-ext:posix-getenv "FUZZ_KIND")
  "What is fuzzed (pdf, remote, sftp or terminal): the first word of the files a failure keeps.")

(defvar *kept-type* "bin"
  "The type of the file that keeps what made a run fail.")

(load (merge-pathnames "tools/quicklisp.lisp" *root*))
(push *root* asdf:*central-registry*)
(ql:quickload :tuatara/defaults :silent t)

;; nothing of the developer's own is read or written from here on, however the editor is started
(load (merge-pathnames "tools/fence.lisp" *root*))
(tuatara.fence:fence-person-data (sb-ext:posix-getenv "FUZZ_HOME"))

(defun environment-integer (name default)
  "The whole number the environment variable NAME holds, or DEFAULT when it is not set; an error when it holds
anything but a whole number."
  (let ((text (sb-ext:posix-getenv name)))
    (if (and text (plusp (length text)))
        (or (ignore-errors (parse-integer text))
            (error "~a holds ~s, which is no whole number" name text))
        default)))

(defparameter *rounds* (environment-integer "FUZZ_ROUNDS" 1000)
  "How many spoilt inputs are read.")

(defparameter *seed* (environment-integer "FUZZ_SEED" 1)
  "The seed of the run's random choices: the same seed spoils alike.")

(defparameter *deadline* (environment-integer "FUZZ_DEADLINE" 10)
  "The most seconds one input may take to be read before it counts as a hang.")

(defparameter *heap-cap* (* (environment-integer "FUZZ_HEAP_MB" 1024) 1024 1024)
  "The most octets of heap in use after an input is read, once collected.")

(defparameter *random* (sb-ext:seed-random-state *seed*)
  "The run's random state.")

(defun failed (round octets control &rest arguments)
  "Say the run FAILED at ROUND, as CONTROL and ARGUMENTS say, keep OCTETS under build/fuzz/ and end with exit 1."
  (let ((path (merge-pathnames (format nil "build/fuzz/~a-failed-~d-~d.~a" *kind* *seed* round *kept-type*) *root*)))
    (ensure-directories-exist path)
    (alexandria:write-byte-vector-into-file octets path :if-exists :supersede)
    (format t "~&FAILED at round ~:d: ~? (kept as ~a)~%" round control arguments path)
    (finish-output)
    (sb-ext:exit :code 1 :abort t)))

(defun check-reaches ()
  "Stop the run before its first round, saying which, when the fuzzer being
loaded names with two colons a name of the editor that is neither a function
nor a variable nor a class: one renamed or taken away since the fuzzer was
written, which would otherwise fail only in the round that reaches it."
  (let ((missing '()))
    (cl-ppcre:do-register-groups (package name)
        ("(?i)(?<![\\w.:-])(tuatara[a-z.-]*)::([^\\s()'`,\"]+)" (uiop:read-file-string *load-truename*))
      (let* ((found (find-package (string-upcase package)))
             (symbol (and found (find-symbol (string-upcase name) found))))
        (unless (and symbol (or (fboundp symbol) (boundp symbol) (find-class symbol nil)
                                (fboundp (list 'setf symbol))))
          (pushnew (format nil "~(~a::~a~)" package name) missing :test #'string=))))
    (when missing
      (format t "~&FAILED before round 0: ~{~a~^, ~} not defined in the editor~%" (reverse missing))
      (finish-output)
      (sb-ext:exit :code 1 :abort t))))

(defun pick (n)
  "A whole number from 0 below N (at least 1), from the run's random state."
  (random (max 1 n) *random*))

(defun random-octets (count)
  "COUNT octets chosen at random."
  (let ((octets (tuatara.text:make-octets count)))
    (dotimes (i count octets)
      (setf (aref octets i) (pick 256)))))

(defun spoil-octets (octets &key (most 4) own)
  "A copy of OCTETS spoilt from one to MOST times, each time in one way chosen
at random: an octet changed, cut short, a few random octets put in, a length
or count of four octets made all ones or zero, a piece repeated, or one of
OWN, the fuzzer's own ways, each a function given the octets so far that
returns them spoilt. Empty octets are left as they are."
  (let ((out (copy-seq octets))
        (ways (+ 5 (length own))))
    (dotimes (k (1+ (pick most)) out)
      (let ((n (length out)))
        (when (zerop n)
          (return out))
        (let ((at (pick n)) (way (pick ways)))
          (setf out
                (case way
                  (0 (setf (aref out at) (pick 256)) out)
                  (1 (subseq out 0 at))
                  (2 (concatenate 'tuatara.text:octets (subseq out 0 at) (random-octets (1+ (pick 16)))
                                  (subseq out at)))
                  (3 (let ((value (if (zerop (pick 2)) 255 0)))
                       (loop for i from at below (min n (+ at 4))
                             do (setf (aref out i) value))
                       out))
                  (4 (let ((end (min n (+ at 1 (pick 64)))))
                       (concatenate 'tuatara.text:octets (subseq out 0 end) (subseq out at))))
                  (t (funcall (nth (- way 5) own) out)))))))))

(define-condition fuzz-failure (error)
  ((words :initarg :words :reader fuzz-failure-words))
  (:report (lambda (condition stream) (write-string (fuzz-failure-words condition) stream)))
  (:documentation "What is read failed the fuzzer: an error, a hang, running out of stack or heap, or too much
memory left in use."))

(defun checked (label function &optional (deadline *deadline*))
  "Call FUNCTION, a reader called LABEL, and return what it returns; a
FUZZ-FAILURE that names LABEL when it signals an error, runs out of stack or
heap, runs past DEADLINE seconds (none when NIL), or leaves more than
*HEAP-CAP* octets in use once collected. A FUZZ-FAILURE from a reader it
calls is passed on as it is."
  (handler-case
      (multiple-value-prog1
          (if deadline (sb-ext:with-timeout deadline (funcall function)) (funcall function))
        (when (> (sb-kernel:dynamic-usage) *heap-cap*)
          (sb-ext:gc :full t)
          (when (> (sb-kernel:dynamic-usage) *heap-cap*)
            (error 'fuzz-failure :words (format nil "~a left ~:d octets in use" label (sb-kernel:dynamic-usage))))))
    (fuzz-failure (failure) (error failure))
    (sb-ext:timeout () (error 'fuzz-failure :words (format nil "~a ran past ~d seconds" label deadline)))
    (storage-condition () (error 'fuzz-failure :words (format nil "~a ran out of stack or heap" label)))
    (serious-condition (condition)
      (error 'fuzz-failure
             :words (format nil "~a: ~a" label (cl-ppcre:regex-replace-all "\\s+" (princ-to-string condition) " "))))))

(defun run-rounds (make read &key (what "inputs") (deadline *deadline*) before every summary)
  "Read *ROUNDS* spoilt inputs and end the run. Each round, BEFORE (when given)
is called with its number, then MAKE, which returns the input's octets and,
as a second value, how they are read (a word said with a failure, or NIL),
then READ with the octets, that word and the round's number. A round whose
READ fails as CHECKED says, labelled with that word, with DEADLINE seconds
(none when NIL; or a function of the round's number giving them, for rounds
that need more time than the rest), fails the run (FAILED), the octets kept.
Every 10,000 rounds the heap is collected: more than *HEAP-CAP* octets left in
use fail the run; then EVERY (when given) is called with the round's number, and the count of
rounds done is said. At the end one line says how many spoilt WHAT were read,
with which seed, in what time, the slowest round's, and the words SUMMARY (a
function) gives, and the run ends with exit 0."
  (let ((start (get-internal-real-time)) (slowest 0))
    (dotimes (round *rounds*)
      (when before
        (funcall before round))
      (multiple-value-bind (octets how) (funcall make round)
        (let ((began (get-internal-real-time))
              (deadline (if (functionp deadline) (funcall deadline round) deadline)))
          (flet ((taken ()
                   (/ (- (get-internal-real-time) began) internal-time-units-per-second)))
            (let ((label (if how (string-downcase (princ-to-string how)) "read")))
              (handler-case (checked label (lambda () (funcall read octets how round)) deadline)
                (fuzz-failure (failure) (failed round octets "~a" failure)))
              (when (and deadline (> (taken) deadline))
                (failed round octets "~a took ~,1f s" label (taken))))
            (setf slowest (max slowest (taken))))))
      (when (zerop (mod (1+ round) 10000))
        (sb-ext:gc :full t)
        (when (> (sb-kernel:dynamic-usage) *heap-cap*)
          (failed round (tuatara.text:make-octets 0) "~:d octets of heap in use" (sb-kernel:dynamic-usage)))
        (when every
          (funcall every round))
        (format t "~&~:d rounds~%" (1+ round))
        (finish-output)))
    (format t "~&~:d spoilt ~a read with seed ~d in ~,1f s, the slowest in ~,2f s~@[, ~a~]~%"
            *rounds* what *seed* (/ (- (get-internal-real-time) start) internal-time-units-per-second) slowest
            (and summary (funcall summary)))
    (finish-output)
    (sb-ext:exit :code 0)))
