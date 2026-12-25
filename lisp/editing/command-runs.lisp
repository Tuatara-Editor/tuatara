;;;; lisp/editing/command-runs.lisp --- What a command keeps between one run of it and the next.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A command that goes on when its key is pressed again (the spaces around
;;;; point in turn, the next word that completes, the next pair of brackets
;;;; out) keeps what it needs with WITH-LAST-RUN. With several cursors each
;;;; keeps its own (lisp/selecting/cursors.lisp).

(in-package #:tuatara.defaults)

(define-record (command-run (:constructor make-command-run (command version undo value)) (:copier nil))
  "What COMMAND kept in a buffer for its next run (WITH-LAST-RUN): VALUE, good
while the number of the buffer's version is VERSION, and UNDO, the undo stack
before the first run when all of them undo as one, else :APART."
  (command nil :documentation "The command that kept RUN's value.")
  (version nil :documentation "The number of the buffer's version as RUN ended.")
  (undo nil :documentation "The buffer's undo stack before the first of the runs that undo as one with RUN, or :APART.")
  (value nil :documentation "What the command kept."))

(defvar *cursors-run-began* nil
  "While a command runs at every cursor in turn, the number of the buffer's
version and its undo stack as the first of them began, as a cons; else NIL.")

(defun run-in-force (run command version)
  "RUN, a COMMAND-RUN or NIL, when COMMAND, the last command run, kept it and
the buffer's version is still number VERSION; else NIL, the run being over."
  (and run (eq (command-run-command run) command) (eql (command-run-version run) version) run))

(defun last-run (buffer command)
  "The COMMAND-RUN of BUFFER that COMMAND goes on from: its own, the last
command run, with nothing changed in the text since but by the same command at
other cursors. NIL when it starts anew, what BUFFER had kept then let go of."
  (setf (tuatara.buffer:buffer-local buffer 'command-run)
        (and (eq (editor-last-command *editor*) command)
             (run-in-force (tuatara.buffer:buffer-local buffer 'command-run) command
                           (if *cursors-run-began*
                               (car *cursors-run-began*)
                               (tuatara.text:version-number (tuatara.buffer:buffer-version buffer)))))))

(defun call-with-last-run (function buffer command one-undo)
  "Call FUNCTION with what COMMAND kept in BUFFER, and keep what it returns
\(WITH-LAST-RUN, ONE-UNDO as it takes it)."
  (let* ((since (if *cursors-run-began* (cdr *cursors-run-began*) (tuatara.buffer:buffer-undo-stack buffer)))
         (last (last-run buffer command))
         (value (funcall function (and last (command-run-value last))))
         (undo (cond ((not one-undo) :apart) (last (command-run-undo last)) (t since))))
    (setf (tuatara.buffer:buffer-local buffer 'command-run)
          (and value
               (make-command-run command (tuatara.text:version-number (tuatara.buffer:buffer-version buffer))
                                 undo value)))
    ;; at several cursors, once every one has run (END-RUNS-AT-CURSORS)
    (when (and one-undo (not *cursors-run-began*))
      (tuatara.buffer:merge-undo-groups buffer undo))
    value))

(defmacro with-last-run ((value buffer command &key one-undo) &body body)
  "Run BODY, the work of COMMAND in BUFFER, with VALUE bound to what its last
run kept, or to NIL when it starts anew: another command came between, or the
text has changed. What BODY returns is kept for the next run, NIL for nothing.
With ONE-UNDO, the runs one after another are one step to undo. Each of
several cursors has a value of its own."
  `(call-with-last-run (lambda (,value) ,@body) ,buffer ,command ,one-undo))

(defun end-runs-at-cursors (buffer runs)
  "Once a command has run at every cursor in BUFFER, make RUNS, the
COMMAND-RUN it kept at each, or NIL, good for the next run there, and one step
to undo where it wants that. None may be another command's: its changes would
be undone with this one's. O(cursors)."
  (let ((version (tuatara.text:version-number (tuatara.buffer:buffer-version buffer))) (merged :apart))
    (dolist (run runs)
      (when run
        (setf (command-run-version run) version)
        (let ((undo (command-run-undo run)))
          (unless (or (eq undo :apart) (eq undo merged))
            (tuatara.buffer:merge-undo-groups buffer undo)
            (setf merged undo)))))))
