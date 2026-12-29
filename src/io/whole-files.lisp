;;;; src/io/whole-files.lisp --- Files written whole in one step, appended to, and held by lock files.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A file is replaced by writing a new one beside it and renaming it over,
;;;; so that it is never seen half written; a new file is made with its mode
;;;; from the start. Lock files keep two sessions from writing one state
;;;; file at once.

(in-package #:tuatara.io)

(defun open-new-entry (dirfd name mode &key (access sb-posix:o-wronly))
  "A descriptor of a new file NAME (a string) made in the directory open as
DIRFD with permissions MODE less the umask, open for ACCESS (O_WRONLY, or
O_RDWR), kept from programs started; made only when nothing is at NAME, a
link included, never through one. NIL and the errno when it cannot be made
\(EEXIST: the name is taken)."
  (openat-octets dirfd (tuatara.text:string-octets name)
                 (logior access sb-posix:o-creat sb-posix:o-excl +o-nofollow+ +o-cloexec+) mode))

(defun call-with-new-entry (dirfd name mode function &key (path name))
  "Make the file NAME (a string) in the directory open as DIRFD, new, with
permissions MODE less the umask, open it for writing and call FUNCTION with its
file descriptor (FD), returning what FUNCTION returns. The descriptor is closed
however FUNCTION ends; when FUNCTION does not return (an error, a job
stopped), the new file is taken away again. An error naming PATH, and nothing
made, when something is at NAME already, a link too."
  (multiple-value-bind (fd errno) (open-new-entry dirfd name mode)
    (unless fd (fail "write" path errno))
    (let ((returned nil))
      (unwind-protect (multiple-value-prog1 (unwind-protect (funcall function fd)
                                              (tuatara.runtime:close-fd-quietly fd "~a beside ~a" name path))
                        (setf returned t))
        (unless returned
          (tuatara.runtime:ignoring-errors-reported ("taking away ~a beside ~a" name path)
            (unlink-entry-at dirfd name)))))))

(defun resolve-links (path &key writing)
  "PATH with symbolic links followed to the file they name, even one not there
yet, so that saving writes that file and the link stays a link: for a file of
your own kept as a link, never for a name in a directory others fill. With
WRITING, a verb phrase (\"save\"), for a path about to be written: refused
\(WRITING-REFUSED) before a link is read, on the way or at the end, that is where
nothing may be written, wherever it leads, as reading a link changes its access
time."
  (let ((path (expand-path path)))
    (when writing (check-writing path writing :wait :way))
    (loop repeat 40
          do (let ((stamp (path-stamp path :follow nil :failure nil)))
               (unless (and stamp (eq (stamp-kind stamp) :symlink))
                 (return))
               (let ((target (or (symlink-target path) (return))))
                 ;; a link's target is taken literally: a ~ there is a directory's name
                 (setf path (expand-path target :directory (parent-path path) :tilde nil)))))
    path))

(defun replace-file (path contents &key (mode #o666) private follow-links naming)
  "Write CONTENTS, a string (in UTF-8) or octets, as the whole of the file at
PATH, its name as the system has it ([Content_Types].xml too); CONTENTS may
instead be a function of a file descriptor (FD) that writes them there, an
error from it leaving the file as it was. A symbolic link at PATH is replaced
by the file, and what it led to is left as it was, a link to a file not there
too: a link planted beside a document never leads the writing elsewhere. With
FOLLOW-LINKS, for a file of your own that you may keep as a link (a state
list in a repository of settings), the link is followed instead
\(RESOLVE-LINKS): the file it leads to is written and the link stays a link. A
file already there keeps its permissions; a new one is made with MODE less the
umask; with PRIVATE, the file is for you alone (600) either way. It is written
into a new file beside it, renamed over it once written and put on disk, so
that the file is always whole, the old contents or the new, after a power cut
too. The new file has no name until it is whole (OPEN-UNNAMED-AT), so that a
crash or a power cut leaves nothing of it; where the file system has no such
files, it is there as .tuatara-write-... (CUT-SHORT-WRITES). It is taken away
when it cannot be written whole (a full disk). NAMING, when given, is a function
called once it is whole, just before it takes PATH's place, with the name it has
until then and PATH: what has to be so of the file from the moment it is there.
Refused (WRITING-REFUSED) where nothing may be written, told by the directory
opened, in which the new file is made and renamed."
  (let* ((name (native path))
         (name (if (and follow-links
                        ;; before it is looked at, as a link on the way there may be where nothing is written
                        (progn (check-writing name "write" :wait :way)
                               (eq :symlink (path-kind name :follow nil))))
                   (native (resolve-links name :writing "write"))
                   name))
         (octets (if (stringp contents) (tuatara.text:string-octets contents) contents)))
    (when private (setf mode #o600))
    (call-with-parent
     name
     (lambda (dirfd own)
       (let ((temporary (native-file-name (scratch-name (parent-path name) "write")))
             ;; a link not followed is replaced as a new file is made, its target's permissions not taken
             (existing (let ((entry (statx-stamp dirfd own +at-symlink-nofollow+)))
                         (and entry (not (eq (stamp-kind entry) :symlink)) entry))))
         (labels ((write-whole (fd writing)
                    "The file at FD written by WRITING, a function of it, and on disk."
                    (cond (private (sb-posix:fchmod fd #o600))
                          (existing (sb-posix:fchmod fd (logand (stamp-mode existing) #o777))))
                    (funcall writing fd)
                    (flush-fd fd name))
                  (write-contents (fd)
                    (if (functionp octets) (funcall octets fd) (write-octets fd octets :path name)))
                  (rename ()
                    (when naming (funcall naming (path-join (parent-path name) temporary) name))
                    (with-octets-sap (old (terminated-octets (tuatara.text:string-octets temporary)))
                      (with-octets-sap (new (terminated-octets own))
                        (multiple-value-bind (result errno) (rename-entry dirfd old dirfd new 0)
                          (unless (zerop result) (fail "write" name errno))))))
                  (write-named (writing)
                    (call-with-new-entry dirfd temporary mode
                                         (lambda (fd) (write-whole fd writing) (rename))
                                         :path name)))
           (let ((unnamed (and (proc-fd-available-p) (open-unnamed-at dirfd mode))))
             (if (null unnamed)
                 (write-named #'write-contents)
                 (unwind-protect
                      (progn
                        (write-whole unnamed #'write-contents)
                        (if (link-unnamed-at unnamed dirfd temporary)
                            (let ((renamed nil))
                              (unwind-protect (progn (rename) (setf renamed t))
                                (unless renamed (unlink-entry-at dirfd temporary))))
                            ;; a system that will not name it: what it holds written again under a name
                            (write-named (lambda (fd)
                                           (sb-posix:lseek unnamed 0 sb-posix:seek-set)
                                           (copy-descriptor unnamed fd :path name :wipe t)))))
                   (tuatara.runtime:close-fd-quietly unnamed "the new file for ~a" name)))))
         (sync-directory (parent-path name))))
     :writing "write")
    path))

(defun cut-short-writes (directory &key (seconds 600))
  "The names in DIRECTORY of new files of REPLACE-FILE that never took the place
of theirs, as Tuatara or the system went down meanwhile: yours, holding
something, and not written to for SECONDS, as one still being written would be."
  (remove-if-not (lambda (name)
                   (let ((stamp (path-stamp (path-join directory name) :follow nil :failure nil)))
                     (and stamp (eq (stamp-kind stamp) :regular) (plusp (stamp-size stamp))
                          (= (stamp-uid stamp) (sb-posix:geteuid))
                          (> (- (now-nanoseconds) (stamp-mtime stamp)) (* seconds 1000000000)))))
                 (directory-names directory :keep (lambda (name) (tuatara.text:octets-at-p name ".tuatara-write-")))))

(defun write-private-file (path text &key follow-links)
  "Write TEXT, a string, as the whole of the file at PATH in UTF-8, readable
and writable by its owner only, whatever the permissions of a file there
before, in one step (REPLACE-FILE). A symbolic link at PATH is replaced, or
with FOLLOW-LINKS followed, as REPLACE-FILE says."
  (replace-file path text :private t :follow-links follow-links))

(defun write-new-file (path contents &key end (mode #o400) sync (links t))
  "Write CONTENTS, a string (in UTF-8) or octets (the first END of them, when
END is given), as a new file at PATH, made with MODE from the start: readable
by you alone and written by nothing again (0400) as standard. An error, and
nothing written, when something is at PATH already, a link too; the new file
taken away when it cannot be written whole (a full disk). With SYNC, it is
on the disk before this returns (fsync). With LINKS NIL, PATH is where the file
really is to be, a full name with no link on the way: when its directory is
reached by a link after all, or is moved while the file is written, as when
another program puts something in its place, that is an error too, and no file is
left where it leads. Returns PATH. Refused (WRITING-REFUSED) where nothing may
be written, told by the directory opened, in which the file is made."
  (let ((name (native path))
        (octets (if (stringp contents) (tuatara.text:string-octets contents) (coerce contents 'tuatara.text:octets))))
    (call-with-parent
     name
     (lambda (dirfd own)
       (declare (ignore own))
       (unless (or links (equal (fd-real-path dirfd) (string-right-trim "/" (parent-path name)))
                   (string= "/" (parent-path name)))
         (error 'file-system-error :operation "write" :path name :reason "its directory is reached by a link now"))
       (call-with-new-entry dirfd (native-file-name name) mode
                            (lambda (fd)
                              (write-octets fd octets :end (or end (length octets)) :path name)
                              (unless (or links (equal (fd-real-path fd) name))
                                (error 'file-system-error :operation "write" :path name
                                                          :reason "its directory was moved meanwhile"))
                              (when sync (sb-posix:fsync fd)))
                            :path name))
     :writing "write")
    path))

(defun open-or-make-lock-file (path)
  "A file descriptor (FD) of the lock file at PATH, made for you alone when it is not
there and never opened through a link; a FILE-SYSTEM-ERROR when it cannot be, and
WRITING-REFUSED where nothing may be written, told by the directory opened."
  (call-with-parent path
                    (lambda (dirfd name)
                      (open-entry dirfd name (logior sb-posix:o-rdwr sb-posix:o-creat) (native path) #o600))
                    :writing "lock"))

(defun open-lock-file (path &key (wait 0) shared strict places)
  "Open the lock file at PATH, made readable and writable by you alone when it
is not there, never through a link, and take its lock, held alone, or with
SHARED shared with others that take it shared: the open file descriptor (FD),
to close when the lock is to go, or NIL, nothing left open, when another holds
it against this one for more than WAIT seconds. What is written through FD once
a lock held alone is had is read by no one in the meantime who takes the lock.
On a file system that keeps no locks the lock is taken as had
\(TUATARA.RUNTIME:LOCK-FD), but with STRICT NIL and :UNLOCKED are returned,
nothing left open. Signals FILE-SYSTEM-ERROR when it cannot be opened, or nothing
may be written there (WRITING-REFUSED), told by the directory opened, and an
error, nothing left open, when its lock can be neither had nor waited for. With PLACES
only those places in it are locked (TUATARA.RUNTIME:LOCK-FD-PLACES), whatever SHARED."
  (let* ((fd (open-or-make-lock-file path))
         (had (tuatara.runtime:with-fd-closed-on-error (fd)
                (if places
                    (tuatara.runtime:lock-fd-places fd places :wait wait)
                    (tuatara.runtime:lock-fd fd :wait wait :shared shared)))))
    (cond ((and had (not (and strict (eq had :unlocked)))) fd)
          (t (sb-posix:close fd) (values nil had)))))

(defun open-for-writing (path)
  "A descriptor for reading and writing the file at PATH, a regular file there
already: a symbolic link at PATH is refused as no file, and anything else that
is not a regular file is refused without being opened (OPEN-EXAMINED), a
FILE-SYSTEM-ERROR, as it is where nothing may be written (WRITING-REFUSED).
Nothing is made, nor cut short."
  (check-writing path "open for writing" :follow nil)
  (open-examined +at-fdcwd+ (tuatara.text:string-octets (native path)) (logior sb-posix:o-rdwr +o-nofollow+)
                 path :accept '(:regular) :operation "open for writing"))

(defun lock-file-held-p (path &key shared)
  "True when the lock of the lock file at PATH (OPEN-LOCK-FILE) is held now,
by another process or this one, alone, or with SHARED shared as well; NIL when
it is free or there is no such file. Only a plain file counts: a link is not
followed, and a named pipe or a device there is never waited on."
  (tuatara.runtime:lock-held-p (native path) :shared shared))

(defun call-with-state-lock (path function &key (wait 0.1))
  "Call FUNCTION, of no arguments, holding the lock of the file at PATH, a
file the sessions side by side keep together (the files visited lately, the
places in files). The lock is a lock file beside it, its name with .lock after
it, so that one session at a time reads it, changes it and writes it back, and
none loses what another wrote meanwhile. Returns what FUNCTION returns. It
returns NIL, FUNCTION not called, when another holds the lock for more than
WAIT seconds or the lock file cannot be made, so that the editor is never held
up. It does so too in a place nothing may be written in (WRITING-REFUSAL),
told by the directory opened."
  (let ((fd (tuatara.runtime:ignoring-errors-reported ("making the lock file of ~a" path)
              (open-or-make-lock-file (concatenate 'string (native path) ".lock")))))
    (when fd
      (unwind-protect
           (when (tuatara.runtime:lock-fd fd :wait wait)
             (funcall function))
        (sb-posix:close fd)))))

(defun call-with-file-to-append (path function)
  "Call FUNCTION with a file descriptor (FD) open for adding to the end of the
file at PATH (O_APPEND), closed after, and return what it returns: the file
made readable and written by you alone when it is not there, never through a
link. Refused (WRITING-REFUSED) where nothing may be written."
  (call-with-parent (native path)
                    (lambda (dirfd own)
                      (multiple-value-bind (fd errno)
                          (openat-octets dirfd own (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-append
                                                           +o-nofollow+ +o-cloexec+)
                                         #o600)
                        (unless fd (fail "append to" path errno))
                        (unwind-protect (funcall function fd)
                          (sb-posix:close fd))))
                    :writing "append to"))

(defun call-appending-whole (path function)
  "Call FUNCTION with a file descriptor (FD) open for adding to the end of the
file at PATH, the file made readable and written by you alone when it is not
there, never through a link, and return what it returns: one change written
in many pieces. When FUNCTION does not return normally (an error, a full
disk), the file is cut back to the length it had, so that none of the change
is left there. Called holding the file's lock (CALL-WITH-STATE-LOCK), so that
nobody else adds to it meanwhile; a crash part way leaves what was written.
Refused (WRITING-REFUSED) where nothing may be written."
  (call-with-file-to-append
   path
   (lambda (fd)
     (let ((length (sb-posix:stat-size (sb-posix:fstat fd))) (done nil))
       (unwind-protect (multiple-value-prog1 (funcall function fd) (setf done t))
         (unless done
           (tuatara.runtime:ignoring-errors-reported ("cutting ~a back after a failed append" path)
             (sb-posix:ftruncate fd length))))))))

(defun append-to-file (path contents &key end)
  "Write CONTENTS, a string (in UTF-8) or octets (those below END when it is
given), at the end of the file at PATH in one write, the file made readable
and written by you alone when it is not there, never through a link: a line
added this way by several sessions at once is never cut into another's
\(O_APPEND). Refused (WRITING-REFUSED) where nothing may be written, told by
the directory opened."
  (let ((octets (if (stringp contents) (tuatara.text:string-octets contents) contents)))
    (call-with-file-to-append path (lambda (fd)
                                     (write-octets fd octets :end (or end (length octets)) :path (native path))))))
