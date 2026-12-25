;;;; lisp/files/mounts.lisp --- The drives mounted: their table read, and how each is handled.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The table of the drives mounted (/proc/self/mountinfo) is read as the
;;;; system writes it, names that are no UTF-8 kept as raw bytes, and watched
;;;; for changes without being read. PATH-MOUNT-CLASS tells at once whether a
;;;; path is on a remote drive, so that nothing waits on a server that does
;;;; not answer. Evidence directories, the trash and inline pictures use it.

(in-package #:tuatara.defaults)

(defparameter *mounts-info-file* "/proc/self/mountinfo"
  "Where the drives mounted, and the directory of each shown at each place, are
read from.")

(defun mount-table-lines (file)
  "The lines of FILE, a table of the drives mounted as the system writes it
\(/proc/self/mounts, /proc/self/mountinfo), each a string in which an octet
that is no UTF-8 stands as its raw byte's character, as in the names read
from a directory, so that a place mounted under such a name is read like
any other; NIL when there is no such file."
  (when (tuatara.io:path-stamp file)
    (tuatara.text:split-words (tuatara.text:octets-string (tuatara.io:file-octets file :limit (* 64 1024 1024)))
                              '(#\Newline))))

(defun mount-field (raw)
  "RAW, a field of a table of the drives mounted (MOUNT-TABLE-LINES), its \\NNN
\(a space, a tab, a line feed, a backslash, in octal) made the characters
again."
  (tuatara.text:escaped-codes-decoded raw "\\\\([0-7]{3})" 8))

(defun mounts-shown ()
  "The drives mounted, in the order they were mounted, each (DEVICE ROOT PLACE
TYPE): the device's numbers, the directory of it shown, where it is shown,
their escapes read (MOUNT-FIELD), and the type of its file system as the
system names it (ext4, nfs4, fuse.sshfs), or NIL when the line gives none."
  (loop for line in (mount-table-lines *mounts-info-file*)
        for fields = (uiop:split-string line :separator " ")
        for dash = (position "-" fields :start (min 6 (length fields)) :test #'string=)
        when (>= (length fields) 5)
          collect (list (third fields) (mount-field (fourth fields)) (mount-field (fifth fields))
                        (and dash (nth (1+ dash) fields)))))

(defvar *mount-classes* (cons 0 '())
  "The drives mounted as PATH-MOUNT-CLASS last read them, (READ MOUNTS
ANSWERED . ANSWERS): READ, the internal real time they were read at (0
before they are); MOUNTS, each (PLACE . CLASS), as
TUATARA.IO:PATH-CLASS-FROM-MOUNTS takes them; ANSWERS, a table of the class
told for each path since ANSWERED, an internal real time.")

(defvar *mounts-watch* nil
  "The file of the drives mounted kept open to be told when they change
\(MOUNTS-CHANGED-P), as (FD . NAME), NAME the file's, or NIL before it is
opened.")

(defparameter *mount-classes-kept* 5
  "How many seconds the class told for a path (PATH-MOUNT-CLASS) stands
before it is told again, the links on its way looked at anew.")

(defun mounts-changed-p ()
  "True when the drives mounted may have changed since this was last asked:
the system marks the file of them, kept open (*MOUNTS-WATCH*), when a drive
is mounted or taken away, and asking clears the mark; true as well when the
file is opened anew, or could not be opened (for *MOUNTS-INFO-FILE* naming
another file, as a test has it). Nothing is read."
  (let ((watch *mounts-watch*))
    (if (and watch (equal (cdr watch) *mounts-info-file*))
        (or (null (car watch))
            (logtest (logior +pollpri+ +pollerr+) (tuatara.io:poll-fd (car watch) +pollpri+ 0)))
        (progn
          (when (car watch)
            (tuatara.runtime:close-fd-quietly (car watch) "~a" (cdr watch)))
          (setf *mounts-watch*
                (cons (ignoring-errors-reported ("opening ~a" *mounts-info-file*)
                        (tuatara.io:open-for-reading *mounts-info-file* nil :accept '(:regular)))
                      *mounts-info-file*))
          t))))

(defun mount-place-classes ()
  "The drives mounted (*MOUNTS-INFO-FILE*), in the order they were mounted, as
TUATARA.IO:PATH-CLASS-FROM-MOUNTS takes them: each (PLACE . CLASS), CLASS
:PSEUDO, :REMOTE or :LOCAL by the type of its file system. Read anew at each
call, nothing kept, so that it may be called from any thread."
  (loop for (nil nil place type) in (ignoring-errors-reported ("reading the drives mounted") (mounts-shown))
        collect (cons (tuatara.io:without-end-slash place)
                      (if type (tuatara.io:mount-type-class type) :local))))

(defparameter *drive-answer-seconds* 5
  "The seconds DRIVE-ANSWERS-P gives a drive served by another machine to answer:
enough for one asleep or mounted only as it is asked for.")

(defun drive-answers-p (path)
  "True when the drive the file at PATH is on answers: at once for a drive of
this machine (PATH-MOUNT-CLASS); for one another machine or a program serves,
once a program of its own has read the first octet of PATH, or been told there
is none, NIL when that takes more than *DRIVE-ANSWER-SECONDS*. A thread of the
editor waiting on a drive that does not answer would stop at its next garbage
collection every other thread too, so none ever looks there first. For the
editor's thread, before it reads a file it cannot go on without."
  (or (not (eq (path-mount-class path) :remote))
      (let ((head (tuatara.io:system-program "head")))
        ;; the output is a text, though an empty one, once the program has ended, whether it found the file or not
        (or (null head)
            (and (tuatara.io:program-output (list head "-c" "1" "--" path) :seconds *drive-answer-seconds*) t)))))

(defun path-mount-class (path)
  "How files on the file system holding the file at PATH are handled,
:PSEUDO, :REMOTE or :LOCAL, as TUATARA.IO:FILE-SYSTEM-CLASS has it, links
followed: told at once, nothing on a remote file system looked at, so that a
drive whose server does not answer never holds the caller up
\(TUATARA.IO:PATH-CLASS-FROM-MOUNTS). The drives mounted (*MOUNTS-INFO-FILE*)
are read again only when they change (MOUNTS-CHANGED-P); a path's class
stands *MOUNT-CLASSES-KEPT* seconds. Called on the editor's thread alone: the
tables it keeps are not locked (MOUNT-PLACE-CLASSES may be called from any
thread).
Complexity: a look at each part of PATH, each against every mount, then
constant while the class stands."
  (let ((kept *mount-classes*)
        (now (get-internal-real-time)))
    (cond ((or (zerop (car kept)) (mounts-changed-p))
           (setf kept (setf *mount-classes*
                            (list* now (mount-place-classes) now (make-hash-table :test 'equal)))))
          ((> (- now (third kept)) (* *mount-classes-kept* internal-time-units-per-second))
           (setf (third kept) now
                 (cdddr kept) (make-hash-table :test 'equal))))
    (let ((answers (cdddr kept)))
      (or (gethash path answers)
          (setf (gethash path answers) (tuatara.io:path-class-from-mounts path (second kept)))))))
