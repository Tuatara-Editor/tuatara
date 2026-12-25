;;;; src/runtime/descriptors.lisp --- File descriptors closed, kept from programs, and handed to them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Every descriptor the editor opens is kept from the programs it starts
;;;; unless it is handed to one; one that cannot be closed where another
;;;; error is being handled is let go, said in the debug log while debug mode
;;;; is on.

(in-package #:tuatara.runtime)

(defconstant +o-cloexec+ #o2000000 "open's O_CLOEXEC: the descriptor is not given to programs started.")

(defun duplicate-fd (fd &key (lowest 0))
  "A new file descriptor (FD) for what FD is open on, the lowest free one from
LOWEST, kept from the programs started (F_DUPFD_CLOEXEC)."
  (sb-posix:fcntl fd 1030 lowest))

(defun keep-from-programs (fd)
  "Have file descriptor (FD) FD closed in the programs started from now on, for
one made by a call that cannot be told to (FD_CLOEXEC). Returns FD."
  (sb-posix:fcntl fd sb-posix:f-setfd 1)
  fd)

(defun close-fd-quietly (fd &optional control &rest arguments)
  "Close the file descriptor (FD) FD, letting an error in closing it go, for use
where another error is already being handled or nothing is left to tell. With
CONTROL, a format control, and ARGUMENTS saying which file FD is, the error is
reported in the debug log while debug mode is on (REPORTING-ERRORS). An FD of
NIL is left alone. Returns NIL."
  (declare (dynamic-extent arguments))
  (when fd
    (handler-case
        (handler-bind ((error (lambda (condition)
                                (when (and control *debug-on*)
                                  (report-error "closing ~?" (list control (copy-list arguments)) condition)))))
          (sb-posix:close fd))
      (error () nil)))
  nil)

(defmacro with-fd-closed-on-error ((fd &optional control &rest arguments) &body body)
  "Run BODY and return what it returns; when BODY is left in any other way (an
error, a job's stop, a throw), the file descriptor FD, a form evaluated after
BODY has begun, is closed on the way out (CLOSE-FD-QUIETLY with CONTROL and
ARGUMENTS), and whatever left BODY goes on. For a descriptor that BODY hands
on when it returns."
  (let ((done (gensym "DONE")))
    `(let ((,done nil))
       (unwind-protect (multiple-value-prog1 (progn ,@body) (setf ,done t))
         (unless ,done
           (close-fd-quietly ,fd ,@(when control `(,control ,@arguments))))))))

(defun fd-for-program (fd)
  "File descriptor (FD) FD made ready to be handed to a program started
\(PRESERVE-FDS of START-PROGRAM): no longer closed as a program starts, or,
when it is 3, a new one for what it is open on, the lowest free one from 4, FD
closed, since SBCL's RUN-PROGRAM never hands a program descriptor 3, whatever
it is told to keep. Every descriptor a program is given goes through it. From
then until the editor's own is closed, a program that a C library starts on
another thread is given it too: call it just before the start. SBCL's
RUN-PROGRAM runs nothing of the editor's in the child, where it could be done
for the one program alone."
  (if (/= fd 3)
      (progn (sb-posix:fcntl fd sb-posix:f-setfd 0) fd)
      (prog1 (with-fd-closed-on-error (fd) (sb-posix:fcntl fd sb-posix:f-dupfd 4))
        (close-fd-quietly fd))))
