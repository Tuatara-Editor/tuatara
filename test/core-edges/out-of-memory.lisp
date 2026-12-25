;;;; test/core-edges/out-of-memory.lisp --- The editor used while drawing takes all memory, in a process of its own.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Run by test/core-edges.lisp, which gives it a small heap, with sbcl --script:
;;;; CASE OUT DIRECTORY. Runs the editor on a file in DIRECTORY and has, in the
;;;; case drawing, what draws its window, in the case command, a key's
;;;; command, take memory until it runs out, ten times. After each, four
;;;; threads take a few megabytes, as work in the background does. Then the
;;;; file is saved. Writes to OUT a property list: :failed how often memory ran
;;;; out, :held the most of the heap in use after it, per cent, :said the
;;;; screen's rows then, and :saved the text of the file. Nothing is written
;;;; when the process ends before.

(load (merge-pathnames "../../tools/quicklisp.lisp" *load-truename*))
(push (merge-pathnames "../../" (make-pathname :name nil :type nil :defaults *load-truename*)) asdf:*central-registry*)
(ql:quickload '(:tuatara/defaults :tuatara/frontend-fake) :silent t)
(load (merge-pathnames "../../tools/fence.lisp" *load-truename*))
(tuatara.fence:fence-person-data nil)
;; the file is in the temporary directory, whose files open read-only as standard
(setf tuatara-user:*untrusted-directories* '())

(defvar *failed* 0
  "How often memory has run out.")

(defvar *held* 0
  "The most of the heap in use after memory ran out, per cent.")

(defvar *said* '()
  "The rows of the screen when memory last ran out.")

(defun take-all-memory (&rest arguments)
  "Take memory, whatever the ARGUMENTS, until most of the heap is in use, then
ask for more than is left. Some is left, as SBCL ends the process instead of
saying that memory ran out when there is none at all."
  (declare (ignore arguments))
  (incf *failed*)
  (let ((taken '()))
    (loop while (< (sb-kernel:dynamic-usage) (* 85/100 (sb-ext:dynamic-space-size)))
          do (push (make-array 4000000 :element-type '(unsigned-byte 8)) taken))
    (push (make-array (floor (sb-ext:dynamic-space-size) 2) :element-type '(unsigned-byte 8)) taken)
    (length taken)))

(tuatara.command:define-command take-all-memory-now ()
  "Take memory until there is none."
  (take-all-memory))

(defun work-in-the-background ()
  "Have four threads take eight megabytes each, in small pieces, and wait for them."
  (mapc #'sb-thread:join-thread
        (loop repeat 4
              collect (sb-thread:make-thread
                       (lambda ()
                         (length (loop repeat 400 collect (make-array 20000 :element-type '(unsigned-byte 8)))))))))

(defun run-case (case directory)
  "Run the editor while CASE takes all memory; what it came to, as OUT takes it."
  (let* ((file (namestring (merge-pathnames "typed.txt" directory)))
         (frontend (tuatara.frontend.fake:make-fake-frontend :width 100 :height 10))
         (buffer (progn (with-open-file (out file :direction :output) (write-line "first" out))
                        (tuatara.io:visit-file file))))
    (flet ((keys (keys) (tuatara.frontend.fake:fake-queue-keys frontend keys))
           (look ()
             (setf *held* (max *held* (round (* 100 (sb-kernel:dynamic-usage)) (sb-ext:dynamic-space-size)))
                   *said* (coerce (tuatara.frontend.fake:fake-screen frontend) 'list))
             (work-in-the-background)))
      (when (string= case "drawing")
        (setf (tuatara.buffer:buffer-local buffer :line-prefix-function) 'take-all-memory))
      (keys "i")
      (loop repeat 10
            do (keys (if (string= case "drawing") "x" "x C-c q"))
               (tuatara.frontend.fake:fake-queue-event frontend #'look))
      (keys "ESC C-x C-s")
      (tuatara.command:run-editor frontend :buffer buffer
                                  :setup (lambda (editor)
                                           (tuatara.defaults:install-defaults editor)
                                           (tuatara.command:define-key (tuatara.command:editor-global-keymap editor)
                                                                       "C-c q"
                                                                       'take-all-memory-now)))
      (list :failed *failed* :held *held* :said *said* :saved (uiop:read-file-string file)))))

(destructuring-bind (case out directory) (rest sb-ext:*posix-argv*)
  (let ((result (run-case case (uiop:ensure-directory-pathname directory))))
    (with-open-file (o out :direction :output :if-exists :supersede)
      (with-standard-io-syntax (prin1 result o))))
  (sb-ext:exit :code 0 :abort t))
