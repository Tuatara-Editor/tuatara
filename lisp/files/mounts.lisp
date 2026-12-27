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

(defun mount-table-text (file)
  "The text of FILE, a table of the drives mounted as the system writes it
\(/proc/self/mounts, /proc/self/mountinfo), a string in which an octet that is no
UTF-8 stands as its raw byte's character, as in the names read from a
directory, so that a place mounted under such a name is read like any other;
NIL when there is no such file."
  (when (tuatara.io:path-stamp file)
    (tuatara.text:octets-string (tuatara.io:file-octets file :limit (* 64 1024 1024)))))

(defun mount-table-lines (file)
  "The lines of FILE, a table of the drives mounted (MOUNT-TABLE-TEXT), or NIL."
  (tuatara.text:split-words (or (mount-table-text file) "") '(#\Newline)))

(defun mount-field (raw)
  "RAW, a field of a table of the drives mounted (MOUNT-TABLE-LINES), its \\NNN
\(a space, a tab, a line feed, a backslash, in octal) made the characters
again."
  (tuatara.text:escaped-codes-decoded raw "\\\\([0-7]{3})" 8))

(defvar *mounts-shown* '("")
  "The table of the drives mounted as last read and what it says, (TEXT . MOUNTS), as
the system seldom changes it and reading its lines costs more than comparing it.")

(defun mounts-shown ()
  "The drives mounted, in the order they were mounted, each (DEVICE ROOT PLACE
TYPE ID PARENT): the device's numbers, the directory of it shown, where it is
shown, their escapes read (MOUNT-FIELD), the type of its file system as the
system names it (ext4, nfs4, fuse.sshfs), or NIL when the line gives none, and
the numbers of the mount and of the one it is mounted in, strings. The file is
read at each call; the same list is given, not to be changed, while it says the
same."
  (let ((text (or (mount-table-text *mounts-info-file*) "")) (kept *mounts-shown*))
    (if (string= text (car kept))
        (cdr kept)
        (cdr (setf *mounts-shown*
                   (cons text
                         (loop for line in (tuatara.text:split-words text '(#\Newline))
                               for fields = (uiop:split-string line :separator " ")
                               for dash = (position "-" fields :start (min 6 (length fields)) :test #'string=)
                               when (>= (length fields) 5)
                                 collect (list (third fields) (mount-field (fourth fields)) (mount-field (fifth fields))
                                               (and dash (nth (1+ dash) fields))
                                               (first fields) (second fields)))))))))

(defun mount-seen (directory mounts)
  "The one of MOUNTS (MOUNTS-SHOWN) that DIRECTORY (a real path) is seen in, or
NIL: found as the system finds it, from the root down, so that one hidden by a
later mount at its place or above it is not taken. Complexity: once through
MOUNTS, and once through those over DIRECTORY for each it is reached by."
  (let ((over (remove-if-not (lambda (mount) (tuatara.io:path-within-p directory (third mount))) mounts))
        (seen nil))
    (flet ((next-p (mount)
             (destructuring-bind (id parent) (nthcdr 4 mount)
               (cond (seen (and (string= parent (fifth seen)) (not (eq mount seen))))
                     ;; the topmost: in no other of them, itself at most
                     ((string= id parent))
                     (t (notany (lambda (other) (string= parent (fifth other))) over))))))
      (loop repeat (length over)
            for next = (let ((best nil))
                         ;; the first met on the way down; of two at one place the last
                         (dolist (mount over best)
                           (when (and (next-p mount)
                                      (or (null best) (<= (length (third mount)) (length (third best)))))
                             (setf best mount))))
            while next do (setf seen next)))
    seen))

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

(defun mounts-read-at ()
  "When the drives mounted were last read, in internal real time: another number
once one was mounted or taken away since this was asked. On the editor's thread.
Complexity: constant while none was."
  (path-mount-class "/")
  (car *mount-classes*))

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
  (or (not (eq (path-mount-class path) :remote)) (path-answers-p path)))

(defun path-answers-p (path)
  "True when what is at PATH can be asked after within *DRIVE-ANSWER-SECONDS*, by a
program of its own, whatever is there or not: no thread of the editor waits on
the drive itself. On any thread, waiting as long as that takes."
  (let ((head (tuatara.io:system-program "head")))
    ;; the output is a text, though an empty one, once the program has ended, whether it found the file or not
    (or (null head)
        (and (tuatara.io:program-output (list head "-c" "1" "--" path) :seconds *drive-answer-seconds*) t))))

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
