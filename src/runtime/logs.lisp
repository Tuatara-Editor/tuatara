;;;; src/runtime/logs.lisp --- Logs that sessions share.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A log several sessions write to is held with a shared lock (locks.lisp), so
;;;; that a session beginning a new one puts the old aside only when no other is
;;;; writing to it; the debug log is one (OPEN-DEBUG-LOG).

(in-package #:tuatara.runtime)

(defun rotated-log-names (native &optional (keep 3))
  "The names of the log at NATIVE and of the KEEP logs kept of the sessions
before, the latest first: NATIVE, then NATIVE.1 to NATIVE.KEEP."
  (cons native (loop for n from 1 to keep collect (format nil "~a.~d" native n))))

(define-condition log-not-plain-file (file-error) ()
  (:report (lambda (condition stream)
             (format stream "~a is not a plain file" (file-error-pathname condition))))
  (:documentation "A log to be opened is something other than a plain file, such as a named pipe."))

(defun open-rotated-log (native &key rotate)
  "A descriptor open for writing at the end of the log at NATIVE (and for
reading, without which a network file system gives no shared lock), made
readable and writable by you alone from the start, holding a shared lock on
it while it is open. With ROTATE (once a session), when no other session is
writing to it, a new one is begun, the logs of the sessions before kept as
NATIVE.1, the one just before, on (ROTATED-LOG-NAMES); while a session writes to the
log no other puts it aside: one beginning meanwhile writes after its lines.
The debug log and the log of standard error are kept so. A symbolic link at
NATIVE is not followed, nor anything but a plain file written to (a named pipe
there is put aside when rotating, else refused), and programs started are not
given the descriptor. Two sessions beginning at once rotate one after the
other, the directory held alone from the look to the lock taken
\(CALL-WITH-DIRECTORY-HELD). One you may not open, as a session of another
account left it, is put aside too. An error when it cannot be opened."
  (flet ((open-log ()
           (let ((fd (sb-posix:open native (logior sb-posix:o-rdwr sb-posix:o-creat sb-posix:o-append
                                                   sb-posix:o-nofollow sb-posix:o-nonblock +o-cloexec+)
                                    #o600)))
             (with-fd-closed-on-error (fd)
               (unless (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:fstat fd)))
                 (error 'log-not-plain-file :pathname native))
               (handler-case (sb-posix:fchmod fd #o600)
                 (sb-posix:syscall-error () nil))
               ;; the shared lock is kept from it only for the moment another session looks whether it is in use
               (unless (lock-fd fd :shared t :wait 1/10)
                 (debug-report :file "Writing to ~a without its lock: another session may put it aside" native))
               fd))))
    (if rotate
        (call-with-directory-held
         native
         (lambda ()
           (unless (and (lock-held-p native :shared t)
                        ;; one this account may not open, left by another, is written to by no session of its own
                        (multiple-value-bind (fd errno) (open-to-lock native)
                          (when fd (sb-posix:close fd))
                          (not (eql errno sb-posix:eacces))))
             (loop for (kept log) on (reverse (rotated-log-names native))
                   while log
                   do (handler-case (sb-posix:rename log kept)
                        (sb-posix:syscall-error () nil))))
           (open-log)))
        (open-log))))

(defun open-debug-log ()
  "Open the debug log for writing at its end (OPEN-ROTATED-LOG), for you
alone; the first time in a session, when no other session is writing to it,
beginning a new one, the logs of the sessions before kept as debug.log.1, the
one just before, to debug.log.3. NIL when there is no debug log to open, or it
cannot be opened."
  (when *debug-log-path*
    (handler-case
        (let* ((path (pathname *debug-log-path*))
               (native (sb-ext:native-namestring path)))
          (ensure-directories-exist path)
          (let ((fd (open-rotated-log native :rotate (not *debug-log-begun*))))
            (setf *debug-log-begun* t)
            (with-fd-closed-on-error (fd)
              (sb-sys:make-fd-stream fd :output t :external-format :utf-8 :buffering :full
                                        :auto-close t :file native))))
      ((or file-error sb-posix:syscall-error) () nil))))
