;;;; test/core-edges/small-pieces.lisp --- Drawing that takes all memory in small pieces, in a process of its own.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Run by test/core-edges.lisp with sbcl --script: CASE OUT DIRECTORY, CASE
;;;; and OUT not used. Three letters are typed in a file in DIRECTORY, then
;;;; what draws its window takes memory in pieces of 30 kB until there is none.
;;;; SBCL ends the process then, as a rule with nothing signalled. The
;;;; auto-saved copies go to DIRECTORY/copies/.

(load (merge-pathnames "../../tools/quicklisp.lisp" *load-truename*))
(push (merge-pathnames "../../" (make-pathname :name nil :type nil :defaults *load-truename*)) asdf:*central-registry*)
(ql:quickload '(:tuatara/defaults :tuatara/frontend-fake) :silent t)
(load (merge-pathnames "../../tools/fence.lisp" *load-truename*))
(tuatara.fence:fence-person-data nil)
;; the file is in the temporary directory, whose files open read-only as standard
(setf tuatara-user:*untrusted-directories* '())

(defun take-all-memory (&rest arguments)
  "Take memory in small pieces, whatever the ARGUMENTS, for as long as there is any."
  (declare (ignore arguments))
  (let ((taken '()))
    (loop (push (make-array 30000 :element-type '(unsigned-byte 8)) taken))))

(let* ((directory (fourth sb-ext:*posix-argv*))
       (file (concatenate 'string directory "typed.txt"))
       (frontend (tuatara.frontend.fake:make-fake-frontend :width 100 :height 10)))
  (setf tuatara-user:*auto-save-directory* (concatenate 'string directory "copies/"))
  (with-open-file (out file :direction :output) (write-line "first" out))
  (let ((buffer (tuatara.io:visit-file file)))
    (tuatara.frontend.fake:fake-queue-keys frontend "i a b c")
    (tuatara.frontend.fake:fake-queue-event
     frontend (lambda () (setf (tuatara.buffer:buffer-local buffer :line-prefix-function) 'take-all-memory)))
    (tuatara.frontend.fake:fake-queue-keys frontend "x")
    (tuatara.frontend.fake:fake-queue-event frontend (lambda () (sb-ext:exit :code 0 :abort t)))
    (tuatara.command:run-editor frontend :setup #'tuatara.defaults:install-defaults :buffer buffer)))
