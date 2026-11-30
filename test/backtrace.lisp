;;;; test/backtrace.lisp --- Errors shown with the calls under way: toggle-backtrace-on-error, *Backtrace*.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test backtrace
  :description "With *backtrace-on-error* on, an error in Lisp evaluated in the editor or in a command
shows the calls under way in *Backtrace*, innermost first, the signalling itself and the editor's
own frames below left out; RET goes to the definition of the function called on the line.")

(defmacro with-backtrace-on-error-restored (&body body)
  "Run BODY, then put *BACKTRACE-ON-ERROR* back as it was: sessions set it for every thread."
  (let ((old (gensym)))
    `(let ((,old tuatara-user:*backtrace-on-error*))
       (unwind-protect (progn ,@body)
         (setf tuatara-user:*backtrace-on-error* ,old)))))

(define-test (backtrace calls-read-through-sbcl-s-own-words)
  ;; the calls under way are read as SBCL exports them: a list of them, the one asking among them, and
  ;; with a secret at hand each call's function alone
  (flet ((lines (secret)
           (let ((tuatara.runtime:*secret-at-hand* secret))
             (tuatara.runtime::backtrace-lines :count 20))))
    (let ((open (lines nil)) (shut (lines t)))
      (true (find-if (lambda (line) (eql 0 (search "(TUATARA.RUNTIME:BACKTRACE-LINES " line))) open) "~s" open)
      (true (find "(TUATARA.RUNTIME:BACKTRACE-LINES)" shut :test #'string=) "~s" shut))))

(define-test (backtrace errors-in-evaluation)
  (with-backtrace-on-error-restored
    ;; switched on, an evaluation's error shows *Backtrace*, the message too
    (multiple-value-bind (f editor)
        (fresh-start (format nil
                             "M-x ~a RET o ~a C-g C-x C-e"
                             (key-string "toggle-backtrace-on-error")
                             (key-string "(buffer-count-words (current-buffer) 'x 0)"))
                     :width 160 :height 20)
      (true (showing f "Backtraces on errors: on"))
      (is string= "*Backtrace*" (current-name editor))
      (let ((text (session-text editor)))
        (true (search "An error: Octets X to 0 are outside" text))
        ;; the innermost call first, the function it was in after it
        (true (search "(BUFFER-COUNT-WORDS " text))
        ;; neither the signalling nor the editor's own evaluation
        (false (search "%SIGNAL" text))
        (false (search "EVALUATE-FORMS" text)))
      ;; its lines name the calls; the one of buffer-count-words leads to its definition
      (let* ((b (session-buffer editor))
             (text (tuatara.buffer:buffer-string b))
             (at (search "(BUFFER-COUNT-WORDS " text)))
        (is string= "BUFFER-COUNT-WORDS" (tuatara.defaults::backtrace-call-name b at))
        (false (tuatara.defaults::backtrace-call-name b 0))
        (true (search "simple.lisp"
                      (tuatara.defaults::definition-group
                       (first (tuatara.defaults::mode-find-definitions (tuatara.modes:buffer-major-mode b) b
                                                                       "BUFFER-COUNT-WORDS")))))))
    ;; switched off again: the message alone
    (setf tuatara-user:*backtrace-on-error* nil)
    (multiple-value-bind (f editor)
        (fresh-start (format nil "o ~a C-g C-x C-e" (key-string "(buffer-count-words (current-buffer) 'x 0)"))
                     :width 160)
      (true (showing f "Error: Octets X to 0 are outside"))
      (is string= "*lisp-scratch*" (current-name editor)))))

(define-test (backtrace errors-in-commands)
  (with-backtrace-on-error-restored
    (setf tuatara-user:*backtrace-on-error* t)
    ;; a command's error: its calls, down to the command, not the command loop's
    (unwind-protect
         (multiple-value-bind (f editor)
             (fresh-start (format nil "M-: ~a RET M-x ~a RET"
                                  (key-string "(tuatara.command:define-command backtrace-test-command () \"Fail.\" (error \"backtrace test\"))")
                                  (key-string "backtrace-test-command"))
                          :width 160 :height 20)
           (true (showing f "backtrace test"))
           (is string= "*Backtrace*" (current-name editor))
           (let ((text (session-text editor)))
             (true (search "(ERROR \"backtrace test\")" text))
             (true (search "(BACKTRACE-TEST-COMMAND)" text))
             (false (search "RUN-COMMAND" text))
             (false (search "COMMAND-LOOP" text))))
      (let ((symbol (find-symbol "BACKTRACE-TEST-COMMAND" :tuatara-user)))
        (when symbol
          (remhash symbol tuatara.command:*commands*)
          (fmakunbound symbol)
          (unintern symbol :tuatara-user))))
    ;; C-g is no error to show
    (multiple-value-bind (f editor) (fresh-start "C-x C-g" :width 160)
      (declare (ignore f))
      (is string= "*lisp-scratch*" (current-name editor)))))
