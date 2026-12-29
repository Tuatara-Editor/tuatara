;;;; src/runtime/locks.lisp --- Locks on open files, and logs that sessions share.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A lock on a file is taken on its descriptor (flock), shared or held
;;;; alone, and goes when the descriptor is closed. A log several sessions
;;;; write to is held with a shared lock, so that a session beginning a new
;;;; one puts the old aside only when no other is writing to it; the debug
;;;; log is one (OPEN-DEBUG-LOG). A lock on places in a file (fcntl's lock of an
;;;; open file description) is another kind: one file has as many as there are
;;;; numbers, and the two kinds do not see each other.

(in-package #:tuatara.runtime)

(defconstant +lock-shared+ 1 "flock's LOCK_SH: a lock others may share.")
(defconstant +lock-alone+ 2 "flock's LOCK_EX: a lock held alone.")
(defconstant +lock-no-wait+ 4 "flock's LOCK_NB: fail at once rather than wait for another holder.")
(defconstant +lock-let-go+ 8 "flock's LOCK_UN: let go of the lock.")

(defconstant +lock-description+ 37 "fcntl's F_OFD_SETLK: lock a place for an open file description, without waiting.")
(defconstant +place-shared+ 0 "fcntl's F_RDLCK: a lock on a place others may share.")
(defconstant +place-alone+ 1 "fcntl's F_WRLCK: a lock on a place held alone.")
(defconstant +place-let-go+ 2 "fcntl's F_UNLCK: let go of the locks on places.")

(defvar *no-locks-said* nil
  "True once the debug log has been told that a file system keeps no locks.")

(defun try-lock (fd call)
  "Try once to take a lock on the file open as FD by CALL, a function of none that makes
the system call and returns its result: true when it was had, NIL when another holds it,
:UNLOCKED and an error as LOCK-FD says."
  (loop
    (when (zerop (funcall call))
      (return t))
    (let ((errno (sb-alien:get-errno)))
      (cond ((member errno (list sb-posix:ewouldblock sb-posix:eacces)) (return nil))
            ((= errno sb-posix:eintr))
            ((member errno (list sb-posix:enolck sb-posix:einval sb-posix:eopnotsupp))
             (unless *no-locks-said*
               (setf *no-locks-said* t)
               (debug-report :file "A file system keeps no locks (~a): files are used unlocked"
                             (sb-int:strerror errno)))
             (return :unlocked))
            (t (error "Cannot lock file descriptor ~d: ~a" fd (sb-int:strerror errno)))))))

(defun try-place (fd kind start length)
  "Try once to take, or let go of, the lock of KIND (+PLACE-ALONE+ and those beside it) on
LENGTH places from START in the file open as FD, 0 for all from there on; as TRY-LOCK."
  ;; struct flock: the kind and from where START counts (0, the file's start), 16 bits each, padding, START, LENGTH, no
  ;; process
  (let ((lock (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
    (sb-sys:with-pinned-objects (lock)
      (let ((sap (sb-sys:vector-sap lock)))
        (setf (sb-sys:sap-ref-16 sap 0) kind
              (sb-sys:sap-ref-64 sap 8) start
              (sb-sys:sap-ref-64 sap 16) length)
        (try-lock fd (lambda () (%lock-place fd +lock-description+ sap)))))))

(defun lock-fd-places (fd places &key (wait 0))
  "Take locks on PLACES in the file open as file descriptor (FD), each (NUMBER . SHARED), a
number below 2^63, shared with others that take it shared, or with NIL held alone: all of
them or none, waiting at most WAIT seconds. What is returned, and when the locks go, is as
for LOCK-FD; the file need not be as long as the numbers."
  (wait-until (lambda ()
                (loop with had = t
                      for (number . shared) in places
                      do (setf had (try-place fd (if shared +place-shared+ +place-alone+) number 1))
                         (unless had
                           ;; none is kept while waiting, so that no two wait for each other
                           (try-place fd +place-let-go+ 0 0))
                      while (eq had t)
                      finally (return had)))
              wait :interval 1/200))

(defun lock-fd (fd &key shared (wait 0))
  "Take a lock on the file open as file descriptor (FD), shared with others
that take it SHARED, else held alone: true when it was had, waiting at most
WAIT seconds for another holder to let it go. The lock goes when FD is
closed or the process ends. On a file system that keeps no locks (flock
fails with ENOLCK, EINVAL or EOPNOTSUPP) the lock is taken as had, the debug
log told once, and :UNLOCKED returned; any other failure is an error."
  (wait-until (lambda ()
                ;; with LOCK_NB: never blocked in the call itself
                (try-lock fd (lambda ()
                               (%flock fd (logior (if shared +lock-shared+ +lock-alone+) +lock-no-wait+)))))
              wait :interval 1/200))

(defun unlock-fd (fd)
  "Let go of the lock LOCK-FD took on the file open as file descriptor (FD),
for every descriptor of it duplicated from FD too."
  (%flock fd +lock-let-go+)
  nil)

(defun open-to-lock (native)
  "A file descriptor (FD) of the file at NATIVE, a path as the system spells it,
open for taking a lock on it (LOCK-FD), or NIL and the system's error number when
it cannot be opened. A plain file is open for writing too where that is allowed,
though nothing is written: a network file system gives a lock held alone only to
such a descriptor. A link is not followed, and a named pipe or a device there is
never waited on."
  (flet ((open-as (access)
           (sb-posix:open native (logior access sb-posix:o-nonblock sb-posix:o-nofollow +o-cloexec+))))
    (handler-case
        (or (and (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:lstat native)))
                 (handler-case (open-as sb-posix:o-rdwr) (sb-posix:syscall-error () nil)))
            (open-as sb-posix:o-rdonly))
      (sb-posix:syscall-error (condition) (values nil (sb-posix:syscall-errno condition))))))

(defun lock-held-p (native &key shared)
  "True when a lock on the file at NATIVE, a path as the system spells it, is
held now, by another process or this one: one held alone, or with SHARED a
shared one as well; NIL when it is free or there is no such file. Only a plain
file counts: a link is not followed, and a named pipe or a device there is
never waited on. One whose lock cannot be asked about, as on a network file
system it may not be written on, or with no descriptor left to open it by,
counts as held. A log is in use while a
session writes to it (OPEN-ROTATED-LOG holds a shared lock on it), so
\(LOCK-HELD-P LOG :SHARED T) tells whether one does."
  (multiple-value-bind (fd errno) (open-to-lock native)
    (if (null fd)
        ;; none there, or no plain file; any other failure tells nothing of the lock
        (unless (member errno (list sb-posix:enoent sb-posix:enotdir sb-posix:eloop sb-posix:enxio sb-posix:enodev))
          (debug-report :file "Taking ~a as in use: ~a" native (sb-int:strerror errno))
          t)
        (unwind-protect (and (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:fstat fd)))
                             (not (handler-case (lock-fd fd :shared (not shared))
                                    (error (condition)
                                      (debug-report :file "Taking ~a as in use: ~a" native (failure-words condition))
                                      nil))))
          (sb-posix:close fd)))))

(defun call-with-directory-held (native function)
  "Call FUNCTION with the directory holding the file NATIVE, a path as the
system spells it, locked alone, so that what other sessions do to the files
in it under the same lock waits for FUNCTION; waited for at most two seconds,
then called anyway. Returns what FUNCTION returns."
  (let* ((slash (position #\/ native :from-end t))
         (directory (if slash (subseq native 0 (1+ slash)) "./"))
         (fd (handler-case (sb-posix:open directory (logior sb-posix:o-rdonly sb-posix:o-directory +o-cloexec+))
               (sb-posix:syscall-error () nil))))
    (unwind-protect
         (progn (unless (and fd (handler-case (lock-fd fd :wait 2)
                                    (error () nil)))
                  (debug-report :file "Using the files in ~a without holding it" directory))
                (funcall function))
      (when fd (sb-posix:close fd)))))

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
