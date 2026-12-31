;;;; src/io/operations.lisp --- Files and directories copied, moved, made, put in the trash or deleted.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; What a file manager does to files, on names given as the system knows
;;;; them, octet for octet (a name that is not UTF-8 is kept as it is). Nothing
;;;; is replaced unless asked for: a rename refuses a name that is there
;;;; (renameat2's RENAME_NOREPLACE), a new file is made only where none is
;;;; (O_EXCL). A copy keeps the mode, the modification time and the extended
;;;; attributes, makes a symbolic link again rather than copying where it
;;;; leads, and shares blocks or lets the kernel copy where it can
;;;; (COPY-FD-CONTENTS). The trash is the one the desktop's file managers use
;;;; (freedesktop.org's): a file goes to it by a rename, with a .trashinfo
;;;; beside it saying where it was and when, so that they can put it back; on
;;;; another drive, that drive's own trash, never a copy.

(in-package #:tuatara.io)

(defun path-octets (path)
  "The name of PATH, or any other name the system is given (a string taken as
it is), as the system is given it: its octets, a null (NUL) after them."
  (terminated-octets (tuatara.text:string-octets (native path))))

(defmacro with-path-sap ((sap path) &body body)
  "Run BODY with SAP pointing at PATH's name as the system is given it
\(WITH-C-STRING: no garbage made); BODY must not keep SAP."
  `(with-c-string (,sap (native ,path)) ,@body))

(defun real-path (path)
  "PATH with every symbolic link in it followed and . and .. taken out, as
the system finds it; NIL when it is not there."
  (with-path-sap (name path)
    (let ((found (%realpath name (sb-sys:int-sap 0))))
      (unless (null-pointer-p found)
        (unwind-protect (tuatara.text:octets-string (sap-octets found))
          (foreign-free found))))))

(defun real-path-so-far (path &optional (links 40))
  "PATH with every link in it followed and . and .. taken out as far as it is
there (REAL-PATH of the deepest directory of it that is), the rest after as
written; no / at its end. With /safe/link leading to /etc and no
/safe/link/new, /safe/link/new/file is /etc/new/file. A link that leads to
what is not there yet is followed all the same: with /safe/link leading to
/etc/new, /safe/link is /etc/new; at most LINKS such links, more taken for a
loop and left as written. A .. in the rest is taken out and what it leads back
into followed too: /safe/new/../link/file is /etc/file."
  (let ((path (string-right-trim "/" path)))
    (do ((end (length path) (position #\/ path :end end :from-end t)))
        ((null end) path)
      (let ((real (if (zerop end) "/" (real-path (subseq path 0 end)))))
        (when real
          (let* ((top (string-right-trim "/" real))
                 (left (string-left-trim "/" (subseq path end)))
                 (next (subseq left 0 (position #\/ left)))
                 (target (and (plusp (length next)) (plusp links) (symlink-target (concatenate 'string top "/" next)))))
            (return
              (cond (target
                     (real-path-so-far (concatenate 'string (if (uiop:string-prefix-p "/" target) "" top) "/" target
                                                    (subseq left (length next)))
                                       (1- links)))
                    ((member ".." (uiop:split-string left :separator "/") :test #'string=)
                     (real-path-so-far (clean-path (concatenate 'string top "/" left)) links))
                    (t (concatenate 'string top (subseq path end)))))))))))

(defun check-call (result operation path)
  "Signal a FILE-SYSTEM-ERROR for OPERATION on PATH when RESULT, a system call's, is negative."
  (when (minusp result) (fail operation path))
  result)

(defun rename-entry (from-dirfd old to-dirfd new flags)
  "Renameat2: the entry named at OLD (a pointer to a name ending in null
\(NUL)) of the directory open as FROM-DIRFD named NEW in TO-DIRFD's, with
FLAGS (1 never over one there already, 2 the two swapped). 0 when done, else
-1 and the errno."
  (if (zerop (%renameat2 from-dirfd old to-dirfd new flags))
      0
      (values -1 (sb-alien:get-errno))))

(defun rename-without-replacing (from-dirfd from to-dirfd to path)
  "Give the entry FROM (octets) of the directory open as FROM-DIRFD the name
TO (octets) in the directory open as TO-DIRFD, never over one there already.
It is done in one step where the file system can. Where it cannot (NFS, SMB
and many FUSE file systems), a file is given the second name, which is refused
when that is taken, and then its first is taken away. A directory, or a file
where there are no second names, is renamed once nothing has the name: a file,
or an empty directory for a directory, put there in that moment is replaced. A
FILE-SYSTEM-ERROR, PATH named, is signalled when it cannot be done: EXDEV when
TO is on another file system."
  (let ((old (terminated-octets from)) (new (terminated-octets to)))
    (with-octets-sap (old-sap old)
      (with-octets-sap (new-sap new)
        (multiple-value-bind (result errno) (rename-entry from-dirfd old-sap to-dirfd new-sap 1) ; RENAME_NOREPLACE
          (when (zerop result) (return-from rename-without-replacing))
          (unless (member errno (list sb-posix:einval sb-posix:enosys))
            (fail "rename" path errno)))
        (let ((stamp (or (values (statx-octets from-dirfd from +at-symlink-nofollow+)) (fail "rename" path))))
          (unless (eq (stamp-kind stamp) :directory)
            (if (zerop (%linkat from-dirfd old-sap to-dirfd new-sap 0))
                (return-from rename-without-replacing
                  (check-call (%unlinkat from-dirfd old-sap 0)
                              "rename" path))
                (let ((errno (sb-alien:get-errno)))
                  (unless (member errno (list sb-posix:eperm sb-posix:eopnotsupp sb-posix:emlink))
                    (fail "rename" path errno)))))
          ;; one there that cannot be examined is there all the same
          (let ((errno (nth-value 3 (statx-octets to-dirfd to +at-symlink-nofollow+))))
            (unless (and errno (errno-missing-p errno))
              (fail "rename" path (or errno sb-posix:eexist))))
          (multiple-value-bind (result errno) (rename-entry from-dirfd old-sap to-dirfd new-sap 0)
            (unless (zerop result) (fail "rename" path errno))))))))

(defun rename-path (from to &key replace)
  "Give the file or directory at FROM the name TO, which may be in another
directory of the same file system; a FILE-SYSTEM-ERROR when TO is there
already, unless REPLACE, or when it is on another file system. With REPLACE
:EXCHANGE, FROM and TO, both there, swap names in one step, so that nothing
looking finds neither; a FILE-SYSTEM-ERROR where the file system cannot. Refused
\(WRITING-REFUSED) where nothing may be written: FROM, anything within it,
or TO, and anything within TO when the two are swapped (CHECK-TREE-WRITING)."
  (with-places-looked-at-once ()
    (check-tree-writing from "rename" :follow nil)
    (if (eq replace :exchange)
        (check-tree-writing to "rename" :follow nil)
        (check-writing to "rename" :follow nil))
    (rename-checked from to :replace replace)))

(defun rename-checked (from to &key replace)
  "RENAME-PATH's work, once where it writes has been looked at: by the
directories of FROM and TO held open, each looked at again where it really is
\(CALL-WITH-PARENT :WRITING), so that a directory swapped for a link meanwhile
leads nothing elsewhere."
  (call-with-parent
   from
   (lambda (from-dirfd from-name)
     (call-with-parent
      to
      (lambda (to-dirfd to-name)
        (if replace
            (with-octets-sap (old (terminated-octets from-name))
              (with-octets-sap (new (terminated-octets to-name))
                (multiple-value-bind (result errno) (rename-entry from-dirfd old to-dirfd new
                                                                   (if (eq replace :exchange) 2 0)) ; RENAME_EXCHANGE
                  (unless (zerop result) (fail "rename" from errno)))))
            (rename-without-replacing from-dirfd from-name to-dirfd to-name from)))
      :writing "rename"))
   :writing "rename")
  (when (member (path-kind to :follow nil) '(:directory :symlink)) (forget-places-looked))
  to)

(defun make-directory-levels (name mode)
  "Make each directory of NAME, a native name, up to its last /, that is not there,
with MODE (MAKE-DIRECTORY), so that each is told where nothing may be written by
where it really is made; a FILE-SYSTEM-ERROR when one cannot be made."
  (loop for slash = (position #\/ name :start (min 1 (length name))) then (position #\/ name :start (1+ slash))
        while slash
        do (let ((level (subseq name 0 (1+ slash))))
             (unless (path-stamp level)
               (handler-case (make-directory level mode)
                 ;; made meanwhile by another session: what counts is that it is there now
                 (file-system-error (e) (unless (path-stamp level) (error e))))))))

(defun ensure-directories (path)
  "Make the directories PATH needs, the one it names when it ends in /, else
the one it is in, with your umask's mode; its name is taken as it is: a [ or *
in it is only a character. Refused (WRITING-REFUSED) where
nothing may be written, whether they are there or not: what they are made
for is written there next."
  (check-writing (if (uiop:string-suffix-p (native path) "/") (string-right-trim "/" (native path)) (parent-path path))
                 "make the directory")
  (let* ((name (native path)) (directory (subseq name 0 (1+ (or (position #\/ name :from-end t) -1)))))
    (make-directory-levels name #o777)
    (unless (or (string= directory "") (eq :directory (path-kind directory)))
      (error 'file-system-error :operation "make the directory" :path directory :reason "something else is there")))
  path)

(defun make-directory (path &optional (mode #o777))
  "Make the directory PATH, with MODE as your umask allows; a
FILE-SYSTEM-ERROR when it cannot be made, as when a file of that name is there;
WRITING-REFUSED where nothing may be written, told by the directory it is made
in, held open."
  (call-with-parent path (lambda (dirfd name) (make-directory-at dirfd name path mode)) :writing "make the directory")
  path)

(defun ensure-private-directory (path)
  "Make the directory PATH, and each directory above it that is not there,
for you alone (mode 700) from the moment it is made; those above it there
already are left as they are. PATH itself, when it is there already, is made
yours alone (700) when it is yours and others may use it, refused
\(WRITING-REFUSED) where nothing may be written; a symbolic link
there is followed, but what it leads to is left as it is. Returns PATH's
native name, ending in /. A FILE-SYSTEM-ERROR when one cannot be made, when
something not a directory is in the way, or when PATH is someone else's."
  (let ((name (slash-ended (native path))))
    (make-directory-levels name #o700)
    (let ((stamp (path-stamp name)))
      (unless (and stamp (eq (stamp-kind stamp) :directory))
        (error 'file-system-error :operation "make the directory" :path name :reason "something else is there"))
      (unless (= (stamp-uid stamp) (sb-posix:getuid))
        (error 'file-system-error :operation "keep files in" :path name :reason "the directory is someone else's")))
    ;; the mode of the directory itself, never of what a link there leads to
    (let* ((itself (string-right-trim "/" name))
           (own (path-stamp itself :follow nil)))
      (when (and own (eq (stamp-kind own) :directory) (logtest (stamp-mode own) #o077))
        (check-writing itself "make private" :follow nil)
        (set-path-mode itself (logand (stamp-mode own) #o700))))
    name))

(defun remove-file (path)
  "Take away the name PATH of a file or a symbolic link (not where it leads);
refused (WRITING-REFUSED) where nothing may be written, told by the directory it
is in, held open."
  (call-with-parent path (lambda (dirfd name) (remove-entry-at dirfd name (native path) nil)) :writing "delete"))

(defun remove-file-if-there (path)
  "Take away the name PATH of a file or a symbolic link as REMOVE-FILE does,
and return true; NIL, nothing done, when nothing is there. Other failures
signal as REMOVE-FILE's do."
  (handler-case (progn (remove-file path) t)
    (file-system-error (condition)
      (if (eql (file-system-error-errno condition) sb-posix:enoent) nil (error condition)))))

(defun touch-path (path)
  "Set the access and modification times of the file or directory at PATH to
now; a symbolic link's own times, not those of where it leads. Refused
\(WRITING-REFUSED) where nothing may be written, told by the directory it is in,
held open, and by the file's other names."
  (call-with-parent
   path
   (lambda (dirfd name)
     (with-octets-sap (sap (terminated-octets name))
       (check-call (%utimensat dirfd sap (sb-sys:int-sap 0) +at-symlink-nofollow+)
                   "touch" path)))
   :writing "touch"))

(defun make-symbolic-link (target path)
  "Make PATH a symbolic link leading to TARGET, a path as it is written in the
link; a FILE-SYSTEM-ERROR when PATH is taken, WRITING-REFUSED where nothing
may be written, told by the directory it is made in, held open."
  (call-with-parent
   path
   (lambda (dirfd name)
     (symbolic-link-at (tuatara.text:string-octets (native target)) dirfd name path)
     (forget-places-looked))
   :writing "make the link"))

(defun symbolic-link-at (target dirfd name path)
  "Make the entry NAME (octets) of the directory open as DIRFD a symbolic link
holding TARGET (octets), as it is written in the link; a FILE-SYSTEM-ERROR,
PATH named, when NAME is taken or it cannot be made."
  (with-octets-sap (to (terminated-octets target))
    (with-octets-sap (sap (terminated-octets name))
      (check-call (%symlinkat to dirfd sap) "make the link" path))))

(defun make-hard-link (from path)
  "Give the file at FROM the second name PATH, on the same drive: one file,
two names (a symbolic link at FROM gets a second name itself). A
FILE-SYSTEM-ERROR when PATH is taken, FROM is a directory or the two are on
different drives; WRITING-REFUSED where nothing may be written, at PATH, told
by the directory it is made in, held open, or at FROM, whose file a second name
changes (its count of names, its time of change)."
  (with-places-looked-at-once ()
    (check-writing from "give another name to" :follow nil)
    (call-with-parent
     path
     (lambda (dirfd name)
       (with-path-sap (old from)
         (with-octets-sap (sap (terminated-octets name))
           (check-call (%linkat +at-fdcwd+ old dirfd sap 0)
                       "make the link" path))))
     :writing "make the link")))

(defun slash-ended-p (name)
  "True when NAME, a string, ends in a /, as a directory's name written to put
another name after does, and as a path typed for a directory does."
  (and (plusp (length name)) (char= #\/ (char name (1- (length name))))))

(defun slash-ended (name)
  "NAME, a string, with a / at its end when it has none (SLASH-ENDED-P): a
directory's name as one to put another name after (\"/\" for an empty one)."
  (if (slash-ended-p name) name (concatenate 'string name "/")))

(defun directory-name (directory &key clean)
  "DIRECTORY (a string or pathname, ~ for the home directory) as an absolute
native name ending with a slash; with CLEAN, . and .. taken away as they
would lead (CLEAN-PATH)."
  (let ((name (native (expand-path directory))))
    (slash-ended (if clean (clean-path name) name))))

(defun path-join (directory name)
  "The path of NAME in DIRECTORY, one / between them."
  (concatenate 'string (slash-ended (native directory)) name))

;;; Copies, moves and deletes
;;;
;;; A tree is walked through descriptors of its directories, each entry named
;;; within the one above it and never followed when it is a symbolic link
;;; (O_NOFOLLOW), so that a directory put in the place of another, or swapped
;;; for a link while the walk goes on, never leads it out of the tree: what is
;;; deleted, read or made is always where the walk found it.

(defun entry-path (path name)
  "The path of the entry whose name is the octets NAME in the directory PATH, for messages."
  (path-join path (tuatara.text:octets-string name)))

(defun open-entry (dirfd name flags path &optional (mode 0))
  "A descriptor of the entry NAME (octets) of the directory open as DIRFD,
opened with FLAGS (made with MODE when they make it) and never through a
symbolic link; a FILE-SYSTEM-ERROR, PATH named, when it cannot be."
  (multiple-value-bind (fd errno) (openat-octets dirfd name (logior flags +o-nofollow+ +o-cloexec+) mode)
    (or fd (fail "open" path errno))))

(defun open-directory-entry (dirfd name path)
  "A descriptor of the directory NAME (octets) in the directory open as DIRFD,
for reading what is in it, its access time left alone where the system allows;
a FILE-SYSTEM-ERROR when it is not a directory now, a symbolic link included."
  (let ((flags (logior sb-posix:o-rdonly +o-directory+)))
    (multiple-value-bind (fd errno) (openat-octets dirfd name (logior flags +o-noatime+ +o-nofollow+ +o-cloexec+))
      (cond (fd fd)
            ((eql errno sb-posix:eperm) (open-entry dirfd name flags path))
            (t (fail "open" path errno))))))

(defun call-with-parent (path function &key writing)
  "Call FUNCTION with a descriptor of the directory PATH is in and PATH's own
name in it (octets), the descriptor closed after. With WRITING, a verb
phrase, refused (WRITING-REFUSED) when nothing may be written at PATH, told by
its name before a link on the way there is read, and by where the directory
opened really is."
  (multiple-value-bind (parent name) (path-directory-and-name (string-right-trim "/" (native path)))
    (let ((own (tuatara.text:string-octets name)))
      (when (or (zerop (length own)) (dot-entry-name-p own))
        (error 'file-system-error :operation "change" :path path :reason "it names no entry of a directory"))
      (let ((dirfd nil))
        (unwind-protect
             (progn
               (with-places-looked-at-once ()
                 (when writing (check-writing path writing :follow nil :wait :way))
                 ;; O_PATH: a directory you may write in but not list (-wx) is opened all the same
                 (setf dirfd (handler-case (sb-posix:open parent (logior +o-path+ +o-directory+ +o-cloexec+))
                               (sb-posix:syscall-error (e) (fail "open" parent (sb-posix:syscall-errno e)))))
                 (when writing (check-writing path writing :dirfd dirfd)))
               (funcall function dirfd own))
          (when dirfd (sb-posix:close dirfd)))))))

(defun call-with-directory-held (path function)
  "What FUNCTION gives, called with a descriptor that only holds the directory at
PATH, as the system finds it, nothing of it read (O_PATH); NIL when there is
none, or it cannot be reached."
  (let ((fd (handler-case (sb-posix:open (native path) (logior +o-path+ +o-directory+ +o-cloexec+))
              (sb-posix:syscall-error (e)
                (let ((errno (sb-posix:syscall-errno e)))
                  (unless (or (errno-missing-p errno) (eql errno sb-posix:eacces)) (fail "open" path errno)))))))
    (and fd (unwind-protect (funcall function fd) (sb-posix:close fd)))))

(defun fd-entry-names (fd path)
  "The names (octets) of what is in the directory open as file descriptor
\(FD), but . and .., sorted; FD stays open."
  (let ((names '()))
    (map-directory-fd (lambda (octets)
                        (unless (dot-entry-name-p octets)
                          (push octets names)))
                      fd path)
    (sort names (lambda (a b) (minusp (octets-compare a b))))))

(defun octets-compare (a b)
  "Negative, zero or positive as the octets A sort before, with or after B."
  (let ((n (min (length a) (length b))))
    (dotimes (i n (- (length a) (length b)))
      (let ((d (- (aref a i) (aref b i))))
        (unless (zerop d) (return d))))))

(defun entry-stamp (dirfd name path)
  "The STAMP of the entry NAME (octets) of the directory open as DIRFD, a
symbolic link not followed; a FILE-SYSTEM-ERROR when it is not there."
  (or (values (statx-octets dirfd name +at-symlink-nofollow+)) (fail "examine" path)))

(defun make-directory-at (dirfd name path mode)
  "Make the directory NAME (octets) in the directory open as DIRFD, with MODE
as the umask allows; a FILE-SYSTEM-ERROR, PATH named, when it cannot be made."
  (let ((held (terminated-octets name)))
    (with-octets-sap (sap held)
      (check-call (%mkdirat dirfd sap mode)
                  "make the directory" path))))

(defun remove-entry-at (dirfd name path directory)
  "Take away the entry NAME (octets) of the directory open as DIRFD: an empty
directory when DIRECTORY, else a file or a symbolic link; a FILE-SYSTEM-ERROR,
PATH named, when it cannot be."
  (multiple-value-bind (done errno) (unlink-entry-at dirfd name :directory directory)
    (unless done (fail "delete" path errno))))

(defun set-fd-modification-time (fd nanoseconds)
  "Give the file open as file descriptor (FD) the modification time
NANOSECONDS (as a stamp has it), or the time now for :NOW, its access time
left as it is: 0 when done, else -1 and the errno."
  (let ((times (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
        (now (eq nanoseconds :now)))
    (with-octets-sap (sap times)
      ;; UTIME_OMIT ((1 << 30) minus 2) for the access time, UTIME_NOW ((1 << 30) minus 1) for now
      (setf (sb-sys:sap-ref-64 sap 0) 0
            (sb-sys:sap-ref-64 sap 8) (- (ash 1 30) 2)
            (sb-sys:signed-sap-ref-64 sap 16) (if now 0 (floor nanoseconds 1000000000))
            (sb-sys:sap-ref-64 sap 24) (if now (- (ash 1 30) 1) (mod nanoseconds 1000000000)))
      (%futimens fd sap))))

(defun regular-fd-stamp (in path)
  "The stamp of the file open as IN, PATH's; a FILE-SYSTEM-ERROR when it is
no regular file now."
  (let ((stamp (fd-stamp in path)))
    (unless (eq (stamp-kind stamp) :regular)
      (error 'file-system-error :operation "copy" :path path
                                :reason (format nil "it is ~a now, not a file" (kind-words (stamp-kind stamp)))))
    stamp))

(defun copy-open-contents (in stamp out to-path &key cancel progress)
  "Copy the regular file open as IN, whose stamp is STAMP, into the new,
empty file open as OUT: its contents, its mode (but for setuid, setgid and
sticky), modification time and extended attributes; TO-PATH for messages.
True when all of it was copied; NIL when CANCEL, a cons, had a true car
first (OUT then holds part of it, or nothing when it was true before the copy
began, a clone too). PROGRESS, when given, is told the octets copied so far,
a clone's all at once."
  (when (and (not (and cancel (car cancel)))
             (or (and (clone-fd in out) (progn (when progress (funcall progress (stamp-size stamp))) t))
                 (copy-fd-contents in out (stamp-size stamp) :path to-path :cancel cancel :progress progress)))
    (copy-xattrs in out)
    (check-call (%fchmod out (logand (stamp-mode stamp) #o777)) "set the mode of" to-path)
    (check-call (set-fd-modification-time out (stamp-mtime stamp)) "set the time of" to-path)
    t))

(defun copy-open-file (in to-dirfd to-name path to-path &key cancel progress)
  "Copy the regular file open as IN to the new file TO-NAME (octets) of the
directory open as TO-DIRFD, not made through a symbolic link, as
COPY-OPEN-CONTENTS does; PATH and TO-PATH for messages. True when all of it
was copied; NIL when CANCEL, a cons, had a true car first (the new file then
holds part of it)."
  (let* ((stamp (regular-fd-stamp in path))
         (out (open-entry to-dirfd to-name (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl) to-path #o600)))
    (unwind-protect (copy-open-contents in stamp out to-path :cancel cancel :progress progress)
      (sb-posix:close out))))

(defun copy-file-at (from-dirfd from-name to-dirfd to-name path to-path &key cancel progress)
  "Copy the regular file FROM-NAME of the directory open as FROM-DIRFD to the
new file TO-NAME of the one open as TO-DIRFD (names octets, PATH and TO-PATH
for messages), as COPY-OPEN-FILE does. FROM-NAME is read without changing its
access time where the system allows. Neither name is followed when it is a
symbolic link. What is not a regular file is refused unopened (OPEN-EXAMINED)."
  (let ((in (open-examined from-dirfd from-name (logior sb-posix:o-rdonly sb-posix:o-nonblock +o-nofollow+) path
                           :safe t :operation "copy")))
    (unwind-protect (copy-open-file in to-dirfd to-name path to-path :cancel cancel :progress progress)
      (sb-posix:close in))))

(defun copy-regular-file (from to &key cancel progress same-as)
  "Copy the file FROM, or the one it leads to when it is a symbolic link, to
the new file TO, as COPY-OPEN-FILE does; FROM read without changing its
access time where the system allows, TO never made through a link. True when
all of it was copied; NIL when CANCEL, a cons, had a true car first (TO then
holds part of it). What is not a regular file is refused unopened, and with
SAME-AS, a stamp, so is a file other than the one it was taken of
\(CALL-WITH-FILE)."
  (call-with-file from (lambda (in name size)
                         (declare (ignore name size))
                         (copy-open-file-to in from to :cancel cancel :progress progress))
                  :operation "copy" :same-as same-as))

(defun copy-open-file-to (in from to &key cancel progress)
  "Copy the regular file open as IN, FROM's (for messages), to the new file
TO, as COPY-OPEN-FILE does, in the directory of TO held open and looked at
first where it really is (CALL-WITH-PARENT :WRITING); IN read at explicit
offsets, so that what was read of it before is copied whole. True when all
of it was copied; NIL when CANCEL, a cons, had a true car first."
  (call-with-parent to
    (lambda (to-dirfd to-name)
      (copy-open-file in to-dirfd to-name (native from) (native to) :cancel cancel :progress progress))
    :writing "copy"))

(defun copy-to-free-name (from directory name &key cancel)
  "Copy the file FROM, or the one it leads to when it is a symbolic link,
into DIRECTORY as COPY-REGULAR-FILE does, as a new file called NAME, or
where that is taken NAME with (2), (3) and so on before its ending
\(NUMBERED-NAME): never over anything there, the name taken in one step
\(CREATE-FREE-FILE). Returns the copy's path; NIL when CANCEL, a cons, had a
true car first. A copy stopped so, or by an error part way, is taken away
again, unless another file stands at its name by then; nothing that was
there before is ever touched. An empty file is copied as one."
  (call-with-file from (lambda (in path size)
                         (declare (ignore path size))
                         (let ((stamp (regular-fd-stamp in (native from))))
                           (call-with-free-file directory name
                                                (lambda (out path)
                                                  (or (and (copy-open-contents in stamp out path :cancel cancel)
                                                           path)
                                                      (progn (remove-own-partial-copy out path) nil))))))
                  :operation "copy"))

(defun remove-own-partial-copy (fd path)
  "Take away the file at PATH, part of a copy left unfinished, when it is still
the one open as file descriptor (FD), the copy's own. It is first moved to a
name of its own beside it and looked at there, so that a file another
program put at PATH meanwhile is only ever moved back, never removed. A
failure is reported in the debug log, not signalled, so that it never hides
why the copy stopped."
  (tuatara.runtime:ignoring-errors-reported ("taking away the unfinished copy ~a" path)
    (let ((own (fd-stamp fd path)))
      ;; nothing there, or another file, when the writer took its own away already
      (when (same-stamped-file-p own (path-stamp path :follow nil :failure nil))
        (let ((aside (path-join (parent-path path) (concatenate 'string ".unfinished-" (random-name)))))
          (rename-checked path aside)
          (if (same-stamped-file-p own (path-stamp aside :follow nil :failure nil))
              (remove-file aside)
              (rename-checked aside path)))))))

(defun name-with-type (name type)
  "NAME, a file's name, with .TYPE put after it when TYPE is given and NAME,
not empty, lacks it (ending in another or in none); else NAME."
  (if (and type (plusp (length name)) (not (string-equal (native-file-type name) type)))
      (concatenate 'string name "." type)
      name))

(defun new-file-target (path verb &key type)
  "Where a new file asked for as PATH, a native name, is to be written: two
values, its directory and its name, .TYPE put after a name that lacks it when
TYPE is given. NIL when it cannot be, and the words saying why nothing is VERB
\(\"written\", \"copied\"): no name given, no directory there, or one nothing
may be written in (WRITING-REFUSAL). Looks at the directory, so it is called
in the background for a path that may be slow to reach. The file is then made
by CALL-WITH-FREE-FILE, never over one there."
  (let* ((directory (and path (parent-path path)))
         (name (and path (name-with-type (native-file-name path) type))))
    (cond ((or (null path) (zerop (length name))) (values nil (format nil "No file named: nothing ~a" verb)))
          ((not (eq :directory (path-kind directory)))
           (values nil (format nil "~a is not a directory: nothing ~a" directory verb)))
          (t (let ((refusal (writing-refusal directory)))
               (if refusal
                   (values nil (format nil "~a: nothing ~a" refusal verb))
                   (values directory name)))))))

(defmacro with-first-free-name ((n path directory name) &body body)
  "Evaluate BODY for each N from 1 with PATH bound to the path of NAME, a form of N,
in DIRECTORY, until BODY takes one and leaves by RETURN with what it gives. A
FILE-SYSTEM-ERROR when 10,000 names were taken by others."
  `(loop for ,n from 1 to 10000
         for ,path = (path-join ,directory ,name)
         do (progn ,@body)
         finally (error 'file-system-error :operation "find a free name in" :path ,directory
                                           :reason "every name tried is taken")))

(defun call-with-free-file (directory name function &key (mode #o600) whole)
  "Make a new file in DIRECTORY called NAME, or where that is taken NAME with
\(2), (3) and so on before its ending, as COPY-TO-FREE-NAME names its copies
\(CREATE-FREE-FILE: never over anything there, with MODE, for you alone), and
call FUNCTION with a file descriptor (FD) writing it and its path, the
descriptor closed after however FUNCTION ends. When FUNCTION does not return,
stopped or failing, the file is taken away again (REMOVE-OWN-PARTIAL-COPY),
so that nothing cut short is left under the name. With WHOLE, neither does a
crash or a power cut leave one there: the file is written under another name
ending in .part (PART-NAME), the path FUNCTION is given, and takes its own once
FUNCTION has returned and what it wrote is on the disk. Returns what FUNCTION
returns and, as a second value, the file's path."
  (multiple-value-bind (out path)
      (create-free-file directory
                        (if whole
                            (let ((part (part-name name (random-name))))
                              (lambda (n) (numbered-name part n)))
                            (lambda (n) (numbered-name name n)))
                        :mode mode)
    (let ((done nil) (result nil) (named path))
      (unwind-protect
           (progn
             (setf result (funcall function out path))
             (when whole
               (flush-fd out path)
               (setf named (rename-to-free-name path directory name)))
             (setf done t))
        (unwind-protect (unless done (remove-own-partial-copy out path))
          (sb-posix:close out)))
      (values result named))))

(defun rename-to-free-name (path directory name)
  "Give the file at PATH the name NAME in DIRECTORY, or where that is taken NAME
with (2), (3) and so on before its ending, never over anything there
\(RENAME-PATH). Returns its new path."
  (with-first-free-name (n to directory (numbered-name name n))
    (handler-case (progn (rename-path path to) (return to))
      (file-system-error (e)
        (unless (eql (file-system-error-errno e) sb-posix:eexist) (error e))))))

(define-setting *directory-tree-depth-limit* 200
  "The most directories, one inside another, that copying, moving or deleting a
directory goes down through.
Each holds a descriptor open while what is in it is dealt with, so a tree
nested deeper, as a damaged file system or a hostile archive can hold, is
refused at that depth, before descriptors or the stack run out half-way.
- a whole number, 1 or more: the depth allowed; 200 as standard."
  :values (integer 1 *))

(defun stamp-file-key (stamp)
  "What tells the file STAMP is of from every other, whatever name it has: its device
and inode number."
  (cons (stamp-dev stamp) (stamp-ino stamp)))

(defun check-tree-depth (depth path)
  "Signal a FILE-SYSTEM-ERROR for PATH when DEPTH, the directories above it within
the tree being copied or deleted, passes *DIRECTORY-TREE-DEPTH-LIMIT*."
  (when (> depth *directory-tree-depth-limit*)
    (error 'file-system-error :operation "go into" :path path
                              :reason (format nil "it is nested more than ~d directories deep"
                                              *directory-tree-depth-limit*))))

(define-record (copied-entry (:constructor make-copied-entry (&optional name)) (:copier nil))
  "An entry copied so that it can be deleted, as it was just before its copy began
\(AS-COPIED-P)."
  (name nil :type (or null vector) :read-only t :documentation "The entry's name in its directory, octets, or NIL for
the top of what is copied.")
  (kind nil :type symbol :documentation "What it was, as STAMP-KIND names it, or NIL before its copy begins.")
  (size 0 :type integer :documentation "Its size in octets.")
  (mtime 0 :type integer :documentation "When its content last changed, in nanoseconds.")
  (ctime 0 :type integer :documentation "When anything of it last changed, in nanoseconds.")
  (ino nil :type (or null integer) :documentation "Its inode number when it was one of several names of a file, else
NIL: FAT, which has no second names, gives a file another number when it is read anew.")
  (entries '() :type list :documentation "For a directory, a COPIED-ENTRY for each entry of it copied, sorted as
FD-ENTRY-NAMES sorts them."))

(defun stamp-to-copy (dirfd name path copied)
  "The STAMP of the entry NAME (octets) of the directory open as DIRFD, PATH its
path, noted in COPIED, a COPIED-ENTRY, unless that is NIL. An entry to be noted
that changed within the last tenth of a second is looked at again after another:
a change within the same tick of its file system's clock would not show."
  (let ((stamp (entry-stamp dirfd name path)))
    (when copied
      ;; a clock far ahead, as a server's may be, is not waited for
      (when (< (abs (- (now-nanoseconds) (stamp-ctime stamp))) 100000000)
        (sleep 1/10)
        (setf stamp (entry-stamp dirfd name path)))
      (setf (copied-entry-kind copied) (stamp-kind stamp)
            (copied-entry-size copied) (stamp-size stamp)
            (copied-entry-mtime copied) (stamp-mtime stamp)
            (copied-entry-ctime copied) (stamp-ctime stamp)
            (copied-entry-ino copied) (and (< 1 (stamp-nlink stamp)) (stamp-ino stamp))))
    stamp))

(define-record (copied-deletion (:constructor make-copied-deletion
                                    (copied &optional (times (make-hash-table :test 'equal))))
                                (:copier nil))
  "The deletion of what was copied to be moved (DELETE-COPIED-TREE), and what it has
met so far."
  (copied nil :type copied-entry :read-only t :documentation "What was copied, the top of it.")
  (left '() :type list :documentation "The paths left where they were, as they are not as they were copied, the
latest first.")
  (times nil :type hash-table :read-only t :documentation "For a file one of whose names was deleted, known by
its device and inode number (STAMP-FILE-KEY), when that last changed it, in nanoseconds; one table for all that is
deleted together, as the names of one file may be anywhere in it."))

(defun as-copied-p (stamp copied deletion)
  "True when STAMP, an entry's now, is of what COPIED, a COPIED-ENTRY, was made of,
unchanged since as far as the system tells, but for the names of it DELETION, a
COPIED-DELETION, took away. For a directory its kind alone counts, as what is in
it is asked about one by one."
  (let ((ino (copied-entry-ino copied)))
    (and (eq (stamp-kind stamp) (copied-entry-kind copied))
         (or (eq (stamp-kind stamp) :directory)
             (and (= (stamp-size stamp) (copied-entry-size copied))
                  (= (stamp-mtime stamp) (copied-entry-mtime copied))
                  (or (null ino) (= ino (stamp-ino stamp)))
                  (= (stamp-ctime stamp)
                     (or (and ino (gethash (stamp-file-key stamp) (copied-deletion-times deletion)))
                         (copied-entry-ctime copied))))))))

(defun remove-copied-name (dirfd name path stamp deletion)
  "Take away the entry NAME (octets) of the directory open as DIRFD, PATH its path, no
directory, whose STAMP was found as it was copied. When its file has other names,
when this changed it is noted in DELETION, a COPIED-DELETION, so that they are
still found as they were copied; not when something else of it changed as well."
  (let ((fd (and (< 1 (stamp-nlink stamp))
                 (openat-octets dirfd name (logior +o-path+ +o-nofollow+ +o-cloexec+)))))
    (unwind-protect
         (progn
           (remove-entry-at dirfd name path nil)
           (when fd
             (let ((after (fd-stamp fd path)))
               (when (and (= (stamp-ino after) (stamp-ino stamp)) (= (stamp-size after) (stamp-size stamp))
                          (= (stamp-mtime after) (stamp-mtime stamp)))
                 (setf (gethash (stamp-file-key stamp) (copied-deletion-times deletion)) (stamp-ctime after))))))
      (when fd (sb-posix:close fd)))))

(defun copied-entries-of (names copied)
  "For each of NAMES, as FD-ENTRY-NAMES gives those of the directory COPIED, a
COPIED-ENTRY, was made of, its own COPIED-ENTRY, one that nothing is like
\(AS-COPIED-P) for a name not copied. Complexity: O(NAMES and those copied)."
  (let ((entries (copied-entry-entries copied)) (none (make-copied-entry)))
    (loop for name in names
          do (loop while (and entries (minusp (octets-compare (copied-entry-name (first entries)) name)))
                   do (pop entries))
          collect (if (and entries (equalp name (copied-entry-name (first entries)))) (pop entries) none))))

(defun copy-entry-at (from-dirfd from-name to-dirfd to-name path to-path cancel progress skipped
                      &key (depth 0) copied)
  "COPY-PATH-TREE for the entry FROM-NAME of the directory open as FROM-DIRFD,
copied to TO-NAME of the one open as TO-DIRFD (names octets; PATH and TO-PATH
their paths, for messages), DEPTH directories down the tree (CHECK-TREE-DEPTH).
COPIED, a COPIED-ENTRY or NIL, is told what the entry was (STAMP-TO-COPY)."
  (when (and cancel (car cancel)) (return-from copy-entry-at nil))
  (let* ((stamp (stamp-to-copy from-dirfd from-name path copied))
         (kind (stamp-kind stamp)))
    (case kind
      (:regular (copy-file-at from-dirfd from-name to-dirfd to-name path to-path
                              :cancel cancel
                              :progress (and progress (let ((last 0))
                                                        (lambda (done)
                                                          (funcall progress (- done last))
                                                          (setf last done))))))
      (:symlink
       (let ((target (or (link-octets from-dirfd from-name) (fail "read the link" path))))
         (symbolic-link-at target to-dirfd to-name to-path))
       t)
      (:directory
       (check-tree-depth depth path)
       (make-directory-at to-dirfd to-name to-path #o700)
       (let ((from-fd (open-directory-entry from-dirfd from-name path)))
         (unwind-protect
              (let ((to-fd (open-entry to-dirfd to-name (logior sb-posix:o-rdonly +o-directory+) to-path))
                    (whole t))
                (unwind-protect
                     (progn
                       (dolist (name (fd-entry-names from-fd path))
                         (let ((inside (and copied (make-copied-entry name))))
                           (when copied (push inside (copied-entry-entries copied)))
                           (unless (copy-entry-at from-fd name to-fd name (entry-path path name)
                                                  (entry-path to-path name) cancel progress skipped
                                                  :depth (1+ depth) :copied inside)
                             (setf whole nil))))
                       (when copied
                         (setf (copied-entry-entries copied) (nreverse (copied-entry-entries copied))))
                       (copy-xattrs from-fd to-fd)
                       (check-call (%fchmod to-fd (logand (stamp-mode stamp) #o777)) "set the mode of" to-path)
                       (check-call (set-fd-modification-time to-fd (stamp-mtime stamp)) "set the time of" to-path)
                       whole)
                  (sb-posix:close to-fd)))
           (sb-posix:close from-fd))))
      (t (when skipped (funcall skipped path (kind-words kind)))
         nil))))

(defun unfinished-copy-name-p (name)
  "True when NAME is one that CALL-MAKING-COPY gives a copy until all of it is there, a
renaming in two steps a file between them, or another file or directory being made has
till then (PART-NAME)."
  (or (uiop:string-prefix-p ".tuatara-copy-" name) (uiop:string-prefix-p ".tuatara-rename-" name)
      (part-name-p name)))

(defun call-making-copy (from to function &key naming)
  "Make the new file or directory TO, a copy of FROM, by FUNCTION, called with the
hidden name beside TO to make it under, which it has until FUNCTION returns true;
then it is given TO's name. So nothing is ever under TO with part of what it should
hold: a copy given up (FUNCTION returning NIL), failed or stopped is taken away, and
what a crash leaves is a hidden .tuatara-copy-... name. What another program puts at
TO meanwhile is left as it is: a FILE-SYSTEM-ERROR. NAMING, a function, is called
just before the copy takes its name, with the one it has until then and TO: what
must be so of whatever is at TO is done by it. Nothing waits for the disk: after a
power cut TO may be there empty or cut short, unless FUNCTION flushed what it wrote
\(FLUSH-FD) or it was put on the disk since (SYNC-FILE-SYSTEM). True when TO was made."
  (let ((scratch (scratch-name (parent-path to) "copy")) (named nil))
    (unwind-protect
         (when (funcall function scratch)
           (check-writing to "copy" :follow nil)
           (when naming (funcall naming scratch to))
           (handler-case (rename-checked scratch to)
             (file-system-error (e)
               (unless (eql (file-system-error-errno e) sb-posix:eexist) (error e))
               (error 'file-system-error
                      :operation "copy" :path (native from) :errno sb-posix:eexist
                      :reason (format nil "something else was put at ~a meanwhile, which is left as it is"
                                      (native to)))))
           (setf named t))
      (unless named
        (tuatara.runtime:ignoring-errors-reported ("taking away the unfinished copy ~a" scratch)
          (when (path-kind scratch :follow nil) (delete-tree scratch :locked-too t)))))))

(defun copy-path-tree (from to &key cancel progress skipped copied naming)
  "Copy FROM, a file, a symbolic link or a directory with all in it, to the new
name TO. A symbolic link is made again, holding what it holds; a named pipe, a
socket or a device is not copied, SKIPPED, when given, called with its path
and what it is. CANCEL, a cons, stops it between files when its car turns
true; PROGRESS is called with the octets of each piece copied. True when all
of it was copied; NIL when it was stopped or something in it was not copied.
Nothing in either tree is followed when it is a symbolic link, even one put
there while the copy goes on: all that is read is in FROM, all that is made
is in TO. The copy is made under a hidden name beside TO and given TO's name
once done, NAMING called just before; it is on the disk when the system puts it
there, not when this returns (CALL-MAKING-COPY). Refused at once when
FROM is a directory and TO would be in it, links followed (REALLY-WITHIN-P). COPIED, a
COPIED-ENTRY, is for a copy whose FROM is deleted after (MOVE-PATH): it is told
what each entry was, and the copy takes TO's name only when all of FROM is in
it."
  (with-places-looked-at-once ()
    (when (and cancel (car cancel)) (return-from copy-path-tree nil))
    (when (and (eq :directory (path-kind from :follow nil)) (really-within-p (native to) (native from)))
      (error 'file-system-error :operation "copy" :path (native from) :reason "it cannot be copied into itself"))
    (let ((whole nil))
      (and (call-making-copy from to
                             (lambda (scratch)
                               (setf whole (call-with-parent from
                                             (lambda (from-dirfd from-name)
                                               (call-with-parent scratch
                                                 (lambda (to-dirfd to-name)
                                                   (copy-entry-at from-dirfd from-name to-dirfd to-name (native from)
                                                                  scratch cancel progress skipped :copied copied))
                                                 :writing "copy"))))
                               (not (or (and cancel (car cancel)) (and copied (not whole)))))
                             :naming naming)
           whole))))

(defun fail-as-mounted (operation path)
  "Signal the FILE-SYSTEM-ERROR of OPERATION stopped at PATH, where something is
mounted."
  (error 'file-system-error :operation operation :path path
                            :reason "a drive or another directory is mounted there, which is left as it is"))

(defun check-nothing-mounted-within (directory operation &optional cancel)
  "Signal a FILE-SYSTEM-ERROR for OPERATION when a drive, a directory or a file
is mounted at DIRECTORY (a native name) or in it (MOUNT-ROOT-AT-P), or a
directory in it cannot be read; CANCEL, a cons, ends the look when its car
turns true. Complexity: one listing for each directory in it, and one
examination of each entry."
  (let* ((directory (string-right-trim "/" directory))
         (device (stamp-dev (path-stamp directory :follow nil))))
    (when (mount-root-at-p +at-fdcwd+ directory) (fail-as-mounted operation directory))
    (walk-directory (slash-ended directory)
                    (lambda (directory relative entry)
                      (declare (ignore relative))
                      (when entry
                        (destructuring-bind (name kind size own stamp) entry
                          (declare (ignore kind size))
                          (let ((path (concatenate 'string directory name)))
                            (when (or (and stamp (not (eq own :symlink)) (/= device (stamp-dev stamp)))
                                      (mount-root-at-p +at-fdcwd+ path))
                              (fail-as-mounted operation path)))))
                      t)
                    :list (lambda (directory)
                            (multiple-value-bind (entries why) (directory-entries directory :stamps t :links nil)
                              (when why
                                (error 'file-system-error :operation operation :path directory :reason why))
                              entries))
                    :cancel cancel)))

(defun open-locked-directory (dirfd name path)
  "OPEN-DIRECTORY-ENTRY, for a directory of a tree that is yours to clear: one whose
permissions keep you from reading it is given those it takes (700) first."
  (handler-case (open-directory-entry dirfd name path)
    (file-system-error ()
      (with-octets-sap (sap (terminated-octets name))
        (%fchmodat dirfd sap #o700 +at-symlink-nofollow+))
      (open-directory-entry dirfd name path))))

(defun open-to-its-owner (fd stamp path)
  "Give the directory open as FD, PATH its path and STAMP its stamp, the permissions
its owner needs to read, change and go through it, those it has kept."
  (unless (= #o700 (logand #o700 (stamp-mode stamp)))
    (check-call (%fchmod fd (logior #o700 (logand #o777 (stamp-mode stamp)))) "make deletable" path)))

(defun delete-entry-at (dirfd name path cancel &key device (depth 0) locked-too copied deletion)
  "DELETE-TREE for the entry NAME (octets) of the directory open as DIRFD, PATH
its path, DEPTH directories down the tree (CHECK-TREE-DEPTH), DEVICE the one
the tree's top is on (NIL for the top itself). True when the entry is gone;
NIL when CANCEL stopped it first. An empty directory that cannot be read is
removed all the same. A directory on another device, or where something is
mounted, the tree's top too (MOUNT-ROOT-AT-P), is not gone into: a
FILE-SYSTEM-ERROR, nothing in it touched, also when it was mounted, or another
directory put there, just before the directory was opened. With LOCKED-TOO, a directory
whose permissions keep you from deleting in it is given those it takes first.
With COPIED, a COPIED-ENTRY, only what was copied and is as it was then
\(AS-COPIED-P) is deleted: the path of each entry left is noted in DELETION, a
COPIED-DELETION, and NIL returned."
  (when (and cancel (car cancel)) (return-from delete-entry-at nil))
  (let ((stamp (entry-stamp dirfd name path)))
    (when (and (eq (stamp-kind stamp) :directory)
               (or (and device (/= (stamp-dev stamp) device)) (mount-root-at-p dirfd name)))
      (fail-as-mounted "delete" path))
    (when (and copied (not (as-copied-p stamp copied deletion)))
      (push path (copied-deletion-left deletion))
      (return-from delete-entry-at nil))
    (setf device (or device (stamp-dev stamp)))
    (if (eq (stamp-kind stamp) :directory)
        (let ((fd (handler-case
                      (if locked-too
                          (open-locked-directory dirfd name path)
                          (open-directory-entry dirfd name path))
                    (file-system-error (condition)
                      ;; a directory that cannot be read (one the kernel leaves with no
                      ;; permissions at all): gone when it is empty, else the reason it cannot be
                      (handler-case (progn (remove-entry-at dirfd name path t)
                                           (return-from delete-entry-at t))
                        (file-system-error () (error condition)))))))
          (and (unwind-protect
                    (progn
                      (let ((opened (fd-stamp fd path)))
                        (when (or (/= (stamp-dev opened) device) (mount-root-at-p fd))
                          (fail-as-mounted "delete" path))
                        (unless (= (stamp-ino opened) (stamp-ino stamp))
                          (error 'file-system-error :operation "delete" :path path
                                                    :reason "another directory was put there meanwhile")))
                      (check-tree-depth depth path)
                      (when locked-too (open-to-its-owner fd stamp path))
                      (let* ((names (fd-entry-names fd path)) (gone t))
                        (loop for entry in names
                              for inside in (if copied (copied-entries-of names copied) (mapcar (constantly nil) names))
                              do (unless (delete-entry-at fd entry (entry-path path entry) cancel
                                                          :device device :depth (1+ depth) :locked-too locked-too
                                                          :copied inside :deletion deletion)
                                   (setf gone nil)))
                        gone))
                 (sb-posix:close fd))
               (not (and cancel (car cancel)))
               (handler-case (progn (remove-entry-at dirfd name path t) t)
                 (file-system-error (condition)
                   ;; something was made in it since its entries were read
                   (unless (and copied (member (file-system-error-errno condition)
                                               (list sb-posix:enotempty sb-posix:eexist)))
                     (error condition))
                   (push path (copied-deletion-left deletion))
                   nil))))
        (progn (if copied
                   (remove-copied-name dirfd name path stamp deletion)
                   (remove-entry-at dirfd name path nil))
               t))))

(defun delete-tree (path &key cancel locked-too)
  "Delete PATH for good: a file or a symbolic link (not where it leads), or a
directory with all in it. CANCEL, a cons, stops it between files when its car
turns true. True when all of PATH is gone; NIL when it was stopped, part of it
perhaps left. Nothing in it is followed when it is a symbolic link, even one
put there while the deleting goes on: only what is in PATH is deleted. A drive
or another directory mounted at PATH or inside it is not gone into: the
deleting stops there with a FILE-SYSTEM-ERROR. It stops so too at a directory
in it that may be read but not written in, unless LOCKED-TOO, for a tree a
program made that is yours to clear, says to delete what such directories, and
those that may not be read, hold as well."
  (with-places-looked-at-once ()
    (when (and cancel (car cancel)) (return-from delete-tree nil))
    (check-tree-writing path "delete" :follow nil)
    (call-with-parent path
                      (lambda (dirfd name) (delete-entry-at dirfd name (native path) cancel :locked-too locked-too))
                      :writing "delete")))

(defun remove-special-entries (directory &key limit)
  "Take away from DIRECTORY, and from every directory under it, everything
that is neither a plain file nor a directory: a symbolic link (not where it
leads), a socket, a named pipe, a device. Plain files and directories stay,
however deep they lie. It is gone through by descriptors, one directory open
at a time, never by paths, so that a path longer than the system allows is no
hindrance; nothing in it may change meanwhile, as in a directory a program
shut in wrote before it ended. It is always gone through to its end, so that
nothing of the kind is left where it could be read. Two values: how many
entries were taken away, and true when all were looked at and were no more
than LIMIT; NIL when they were more, or a directory could not be read or an
entry taken away."
  (let ((removed 0) (seen 0) (sound t) (fd nil) (levels '()))
    (flet ((directories (fd)
             ;; what is special in the directory open as FD taken away, the names of the directories in it
             (let ((directories '()) (special '()))
               (handler-case
                   (progn
                     (map-directory-fd (lambda (octets)
                                         (unless (dot-entry-name-p octets)
                                           (incf seen)
                                           (case (stamp-kind (entry-stamp fd octets directory))
                                             (:regular)
                                             (:directory (push octets directories))
                                             (t (push octets special)))))
                                       fd directory)
                     (dolist (name special)
                       (handler-case (progn (remove-entry-at fd name directory nil)
                                            (incf removed))
                         (file-system-error () (setf sound nil)))))
                 (file-system-error () (setf sound nil)))
               directories))
           (opened (dirfd name)
             ;; one that could be listed but not gone through could not be left by its .. again
             (let ((next (open-locked-directory dirfd name directory)) (done nil))
               (unwind-protect (progn (open-to-its-owner next (fd-stamp next directory) directory)
                                      (setf done t))
                 (unless done (sb-posix:close next)))
               next))
           (enter (next)
             (sb-posix:close fd)
             (setf fd next)))
      (handler-case
          (unwind-protect
               (progn
                 (setf fd (call-with-parent directory #'opened))
                 (push (directories fd) levels)
                 (loop
                   (if (first levels)
                       (let ((name (pop (first levels))))
                         (when (handler-case (progn (enter (opened fd name)) t)
                                 (file-system-error () (setf sound nil)))
                           (push (directories fd) levels)))
                       (progn (pop levels)
                              (unless levels (return))
                              (enter (open-directory-entry fd (tuatara.text:string-octets "..") directory))))))
            (when fd (sb-posix:close fd)))
        (file-system-error () (setf sound nil))))
    (values removed (and sound (or (null limit) (<= seen limit))))))

(defun walk-directory (root function &key list breadth-first max-depth same-device no-pseudo follow-links cancel
                                           limit)
  "Go through the directory ROOT (a native name ending in /) and the directories under
it, ROOT first, calling FUNCTION with three arguments. On entering a directory,
they are the directory (a native name ending in /), its path from ROOT (\"\" for
ROOT, else ending in /) and NIL. Then, for each entry of it by name, they are
the directory, its path from ROOT and the entry, a list as
TUATARA.IO:DIRECTORY-ENTRIES gives it with stamps, as (NAME KIND SIZE OWN
STAMP). A directory among the entries is entered when FUNCTION returns true for
it: depth first, just after its entry, or with BREADTH-FIRST once every directory
nearer ROOT has been gone through. A link to a directory is entered only with
FOLLOW-LINKS, and never when it leads to a directory above it, which would be
entered round and round. With MAX-DEPTH, no directory more than MAX-DEPTH
below ROOT is entered. With SAME-DEVICE, no directory of another file system
than ROOT's is entered (a drive mounted below it, /proc), nor one that could
not be examined. With NO-PSEUDO, no directory of a pseudo file system (/proc,
/sys) is entered, while the drives mounted below ROOT are. LIST, a function
of a directory, gives its entries in place
of TUATARA.IO:DIRECTORY-ENTRIES (NIL for a directory that cannot be read); an
entry of only (NAME KIND) counts as no link. CANCEL, a cons, ends the walk
when its car turns true, looked at as each directory is entered; LIMIT ends it
once that many directories were entered. True when every directory wanted was
gone through, NIL when CANCEL or LIMIT ended it."
  (let* ((root-stamp (and (or same-device no-pseudo follow-links) (path-stamp root :failure nil)))
         (device (and root-stamp (stamp-dev root-stamp)))
         (entered 0)
         (waiting '()) (last nil)
         (*links-looked* (or *links-looked* (list nil))))
    (labels ((entries (directory)
               (if list
                   (funcall list directory)
                   (tuatara.runtime:ignoring-errors-reported ("listing ~a" directory)
                     (directory-entries directory :stamps t))))
             (key (stamp)
               (and stamp (stamp-file-key stamp)))
             (pseudo-p (path here stamp)
               ;; the file system is asked for only where the device changes
               (and no-pseudo stamp (not (eql here (stamp-dev stamp)))
                    (eq :pseudo (file-system-class (path-file-system path :follow nil)))))
             (enter (directory relative depth above here)
               (when (or (and cancel (car cancel)) (and limit (>= entered limit)))
                 (return-from walk-directory nil))
               (incf entered)
               (funcall function directory relative nil)
               (dolist (entry (entries directory))
                 (destructuring-bind (name kind &optional size (own kind) stamp) entry
                   (declare (ignore size))
                   (when (and (funcall function directory relative entry)
                              (eq kind :directory)
                              (or follow-links (eq own kind))
                              (or (null max-depth) (< depth max-depth))
                              (or (not same-device) (and stamp (eql device (stamp-dev stamp))))
                              ;; a link to a directory above it would be entered round and round
                              (not (and follow-links stamp (member (key stamp) above :test #'equal)))
                              (not (pseudo-p (concatenate 'string directory name) here stamp)))
                     (let ((dir (list (concatenate 'string directory name "/")
                                      (concatenate 'string relative name "/")
                                      (1+ depth)
                                      (and follow-links (cons (key stamp) above))
                                      (if stamp (stamp-dev stamp) here))))
                       (cond ((not breadth-first) (apply #'enter dir))
                             (last (setf (cdr last) (list dir) last (cdr last)))
                             (t (setf waiting (list dir) last waiting)))))))))
      (enter (directory-name root) "" 0 (and follow-links (list (key root-stamp))) device)
      (loop while waiting
            do (let ((dir (pop waiting)))
                 (unless waiting (setf last nil))
                 (apply #'enter dir))))
    t))

(defun tree-size (directory &key (seen (make-hash-table :test 'equal)) wanted)
  "The octets the files in DIRECTORY (a native name ending in /) and under it
take, hidden ones too: each file once however many names it has (SEEN, a
table of those counted), links not followed, and directories of another file
system (a drive mounted below it, /proc) left out. A directory that cannot be
read, or examined to tell its file system, adds nothing. The second value is
true when there was none such: every directory below was read, and the sum
leaves nothing out. WANTED, a function of no arguments, is asked every 64
directories whether the sum is still wanted: NIL is given when it says no."
  (let ((total 0) (dirs 0) (whole t))
    (walk-directory directory
                    (lambda (dir relative entry)
                      (declare (ignore dir relative))
                      (if (null entry)
                          (when (and wanted (zerop (mod (incf dirs) 64)) (not (funcall wanted)))
                            (return-from tree-size nil))
                          (destructuring-bind (name kind size own &optional stamp) entry
                            (declare (ignore name))
                            ;; a directory not examined is not entered
                            (when (and (eq kind :directory) (eq own kind) (null stamp))
                              (setf whole nil))
                            (when (and (eq kind :regular) (eq own kind))
                              ;; only a file with several names can be met twice
                              (let ((key (and stamp (> (stamp-nlink stamp) 1)
                                              (stamp-file-key stamp))))
                                (unless (and key (gethash key seen))
                                  (when key (setf (gethash key seen) t))
                                  (incf total (or size 0)))))
                            t)))
                    :list (lambda (dir)
                            ;; why it could not be read comes as the second value, either way
                            (multiple-value-bind (entries why)
                                (tuatara.runtime:ignoring-errors-reported ("listing ~a" dir)
                                  (directory-entries dir :stamps t :links nil))
                              (when why (setf whole nil))
                              entries))
                    :same-device t)
    (values total whole)))

(defun refused-place-within (directory)
  "Why nothing may be written in some directory within DIRECTORY (a native
name), or DIRECTORY itself (WRITING-REFUSAL, each told by where it really is),
in words, or NIL: found by opening every directory of the tree, links not
followed. One that cannot be opened, or an entry that cannot be examined, may
hold such a place, and is refused; one gone meanwhile is not."
  (labels ((refuse-unless-gone (path errno reason)
             (unless (errno-missing-p errno)
               (return-from refused-place-within
                 (format nil "~a cannot be looked through for places nothing is written in: ~a" path reason))))
           (walk (dirfd name path depth)
             (let ((fd (handler-case (open-directory-entry dirfd name path)
                         (file-system-error (condition)
                           (refuse-unless-gone path (file-system-error-errno condition)
                                               (file-system-error-reason condition))))))
               (when fd
                 (unwind-protect
                      (or (writing-refusal path :fd fd)
                          (progn
                            (check-tree-depth depth path)
                            (dolist (entry (fd-entry-names fd path))
                              (multiple-value-bind (stamp taken numbers errno)
                                  (statx-octets fd entry +at-symlink-nofollow+)
                                (declare (ignore taken numbers))
                                (unless stamp
                                  (refuse-unless-gone (entry-path path entry) errno (errno-reason errno)))
                                (when (and stamp (eq :directory (stamp-kind stamp)))
                                  (let ((why (walk fd entry (entry-path path entry) (1+ depth))))
                                    (when why (return why))))))))
                   (sb-posix:close fd))))))
    (call-with-parent directory (lambda (dirfd name) (walk dirfd name (string-right-trim "/" directory) 0)))))

(defgeneric host-tree-writing-refusal (host directory)
  (:documentation "Why a directory is not deleted, moved or renamed as a whole: why nothing may
be written in DIRECTORY (a native name) or in some directory within it, in
words, or NIL when nothing there is refused. Asked only while some place is
refused (WRITING-REFUSED-ANYWHERE-P). Unless the host knows from the places it
refuses, every directory of the tree is looked at (REFUSED-PLACE-WITHIN).")
  (:method ((host tuatara.runtime:host) directory)
    (refused-place-within directory)))

(defun check-tree-writing (path operation &key (follow t))
  "Signal WRITING-REFUSED for OPERATION on PATH when nothing may be written
there, or, PATH being a directory, in any directory within it
\(HOST-TREE-WRITING-REFUSAL): a directory holding such a place is not deleted,
moved or renamed as a whole. Links in it are not followed; a link at PATH is
judged by where it leads as well unless FOLLOW is NIL (CHECK-WRITING), as for
what takes it away or renames it."
  (check-writing path operation :follow follow)
  (when (and (writing-refused-anywhere-p) (eq :directory (path-kind path :follow nil)))
    (let ((why (host-tree-writing-refusal tuatara.runtime:*host* (native path))))
      (when why
        (error 'writing-refused :operation operation :path (native path) :reason why)))))

(defun delete-copied-tree (path deletion)
  "Delete PATH, a file or a directory with all in it, but for what is not as it was
when what DELETION, a COPIED-DELETION, has as copied was made of it by
COPY-PATH-TREE: that stays, with the directories it is in, and is noted in
DELETION, also when an error ends this half-way. Otherwise as DELETE-TREE."
  (with-places-looked-at-once ()
    (check-tree-writing path "delete" :follow nil)
    (call-with-parent path
                      (lambda (dirfd name)
                        (delete-entry-at dirfd name (native path) nil
                                         :copied (copied-deletion-copied deletion) :deletion deletion))
                      :writing "delete")))

(define-record (begun-move (:constructor make-begun-move (from to copied skipped)) (:copier nil))
  "A move to another drive (MOVE-PATH) whose copy has its name, what was copied not
deleted yet (FINISH-MOVES)."
  (from nil :type string :read-only t :documentation "The path of what is moved.")
  (to nil :type string :read-only t :documentation "Its new path, where the copy is.")
  (copied nil :type copied-entry :read-only t :documentation "What was copied.")
  (skipped nil :type (or null function) :read-only t :documentation "A function called with the path of each entry not
moved and why, or NIL."))

(defun fail-move (from control &rest arguments)
  "Signal the FILE-SYSTEM-ERROR of a move of FROM, CONTROL and ARGUMENTS its reason."
  (error 'file-system-error :operation "move" :path from :reason (apply #'format nil control arguments)))

(defun begin-move-to-another-drive (from to &key cancel progress skipped naming)
  "The first half of MOVE-PATH for a FROM and a TO on two file systems: all of FROM
copied to TO. A BEGUN-MOVE, for FINISH-MOVES."
  (when (eq :directory (path-kind from :follow nil))
    (check-nothing-mounted-within (native from) "move" cancel))
  (let ((copied (make-copied-entry)))
    (unless (copy-path-tree from to :cancel cancel :progress progress :skipped skipped :copied copied :naming naming)
      (fail-move (native from) "not all of it could be copied to ~a; it is left where it was" to))
    (make-begun-move (native from) (native to) copied skipped)))

(defun finish-move (move times)
  "Delete what MOVE, a BEGUN-MOVE whose copy is on the disk, copied, but for what was
changed or made since: a FILE-SYSTEM-ERROR says how much of that there is. TIMES
\(COPIED-DELETION-TIMES) tells of the names deleted for the moves ended before it."
  (let* ((from (begun-move-from move)) (to (begun-move-to move))
         (deletion (make-copied-deletion (begun-move-copied move) times))
         (failure (handler-case (progn (delete-copied-tree from deletion) nil)
                    (file-system-error (e) e)))
         (left (sort (copied-deletion-left deletion) #'string<))
         (skipped (begun-move-skipped move)))
    (when skipped (dolist (path left) (funcall skipped path "changed or added meanwhile")))
    (when (or failure left)
      (fail-move from "it was copied to ~a~@[, but not all deleted where it was: ~a~]~@[; what was changed or added ~
                       meanwhile, ~:d in all, is left where it was~]"
                 to failure (and left (length left))))))

(defun file-system-syncer ()
  "A function of a path that puts on its disk all that was written to the file system
of the directory the path is in (SYNC-FILE-SYSTEM), once for each file system however
often it is called, and returns the FILE-SYSTEM-ERROR that kept it from that, or NIL."
  (let ((synced (make-hash-table)))
    (lambda (path)
      (let* ((there (path-stamp (parent-path path) :failure nil)) (device (and there (stamp-dev there))))
        (multiple-value-bind (known asked) (gethash device synced)
          (if asked
              known
              (setf (gethash device synced)
                    (handler-case (progn (sync-file-system path) nil)
                      (file-system-error (e) e)))))))))

(defun finish-moves (moves finished)
  "End MOVES, each a BEGUN-MOVE as MOVE-PATH gave it with BEGIN: the copies are put on
their disks, by one call for each file system they are on (FILE-SYSTEM-SYNCER), and
what was copied is deleted, as MOVE-PATH says. FINISHED is called for each with
the move and the FILE-SYSTEM-ERROR that kept it from ending, or NIL. Where the
copies cannot be put on the disk, nothing is deleted. A file with several names, moved
by several of MOVES, is moved whole. Complexity: O(MOVES) besides."
  (let ((sync (file-system-syncer)) (times (make-hash-table :test 'equal)))
    (with-places-looked-at-once ()
      (dolist (move moves)
        (funcall finished move
                 (handler-case
                     (let* ((from (begun-move-from move)) (to (begun-move-to move))
                            (failure (funcall sync to)))
                       (when failure
                         (fail-move from "it was copied to ~a, but whether all of that is on the disk is not known ~
                                          \(~a); it is left where it was as well"
                                    to failure))
                       (finish-move move times)
                       nil)
                   (file-system-error (e) e)))))))

(defun move-path (from to &key cancel progress skipped naming begin)
  "Move FROM to the new name TO: a rename on one file system; on another, a
copy, FROM deleted once all of it is copied and the copy is on the disk
\(SYNC-FILE-SYSTEM). When the copy stopped or left something out (a named pipe, a
socket, a device), FROM is left as it was, nothing of it under TO, and a
FILE-SYSTEM-ERROR says so; SKIPPED as COPY-PATH-TREE has it. What another program
put at TO meanwhile is never touched. What was changed or made in FROM after it
was copied is not deleted: it stays where it was with the directories it is in,
the rest moved, SKIPPED is called for each such entry, and a FILE-SYSTEM-ERROR
says so. With a drive or another directory mounted in FROM, which could not be
deleted after, nothing is copied: a FILE-SYSTEM-ERROR.
NAMING, a function, is called with the name what is moved has and TO, just before
it is given TO: FROM where the two are in one file system, else the copy's own.
With BEGIN, a move to another file system ends with the copy at TO, and a
BEGUN-MOVE is returned, which FINISH-MOVES ends, many at once; else TO is."
  (flet ((device (path) (let ((stamp (path-stamp (parent-path path) :failure nil))) (and stamp (stamp-dev stamp)))))
    (with-places-looked-at-once ()
      (check-tree-writing from "move" :follow nil)
      (check-writing to "move" :follow nil)
      ;; a rename sure to be refused is not told of as one
      (let ((naming-now (and naming (eql (device from) (device to)))))
        (handler-case (progn (when naming-now (funcall naming (native from) to))
                             (rename-checked from to)
                             (when (and naming (not naming-now)) (funcall naming to to))
                             to)
          (file-system-error (e)
            (unless (and (path-stamp from :follow nil)
                         (not (path-stamp to :follow nil))
                         (eql (file-system-error-errno e) sb-posix:exdev))  ; another file system
              (error e))
            (let ((move (begin-move-to-another-drive from to :cancel cancel :progress progress :skipped skipped
                                                             :naming naming)))
              (cond (begin move)
                    (t (finish-moves (list move) (lambda (move failure)
                                                   (declare (ignore move))
                                                   (when failure (error failure))))
                       to)))))))))

;;; The trash (freedesktop.org's Trash specification)

(defun home-trash ()
  "Your own trash directory: Trash/ in the data home."
  (native (merge-pathnames "Trash/" (data-home))))

(defun parent-path (path)
  "The directory PATH is in, ending in /, a / at the end of PATH not counted:
/ for / itself, ./ for a name with no / in it (PATH-DIRECTORY-AND-NAME)."
  (let ((name (string-right-trim "/" (native path))))
    (if (and (zerop (length name)) (plusp (length (native path))))
        "/"
        (values (path-directory-and-name name)))))

(defun top-path-p (path)
  "True when no directory is above PATH to climb to (PARENT-PATH): / for a
name from the root, ./ or . for one taken from the current directory."
  (string= (parent-path path) (slash-ended (native path))))

(defun mount-top (directory)
  "The top directory of the file system DIRECTORY is on: the last going up
from it that is on the same device."
  (let ((device (stamp-dev (path-stamp directory))))
    (loop for here = (native directory) then up
          for up = (parent-path here)
          when (or (top-path-p here) (not (eql device (let ((stamp (path-stamp up))) (and stamp (stamp-dev stamp))))))
            return (slash-ended here))))

(defun ensure-trash (trash)
  "Make TRASH, a trash directory, with its files/ and info/, for you alone
where they are made; TRASH as it is."
  (dolist (path (list (path-join trash "files/") (path-join trash "info/")))
    (tuatara.runtime:ignoring-errors-reported ("making ~a" path) (ensure-private-directory path)))
  (unless (and (path-stamp (path-join trash "files/")) (path-stamp (path-join trash "info/")))
    (error 'file-system-error :operation "make the trash" :path trash :reason "it cannot be made there"))
  trash)

(defun real-directory-p (path &key (owner nil owner-p))
  "True when PATH is a directory itself, not a symbolic link to one, owned by
OWNER (a user id) when given."
  ;; without its last slash: a path ending in one leads through a link to where it goes
  (let ((stamp (path-stamp (string-right-trim "/" path) :follow nil :failure nil)))
    (and stamp (eq (stamp-kind stamp) :directory)
         (or (not owner-p) (= (stamp-uid stamp) owner)))))

(defun shared-trash-sound-p (top)
  "True when the drive whose top is TOP has a shared .Trash as the trash's
rules ask: a directory itself, no symbolic link to one, with the sticky bit."
  (let ((stamp (path-stamp (path-join top ".Trash") :follow nil :failure nil)))
    (and stamp (eq (stamp-kind stamp) :directory)
         (logtest #o1000 (stamp-mode stamp)))))

(defun drive-trash-sound-p (trash top)
  "True when the trash TRASH on the drive whose top is TOP may be used: it, its
files/ and info/ directories themselves and yours, none a symbolic link leading
elsewhere; a shared .Trash above it sound (SHARED-TRASH-SOUND-P). A trash put
there by someone else, or with links in it, is left alone: deleting, putting
back or putting in it could reach files outside it."
  (let ((uid (sb-posix:getuid)))
    (and (real-directory-p trash :owner uid)
         (real-directory-p (path-join trash "files/") :owner uid)
         (real-directory-p (path-join trash "info/") :owner uid)
         (or (not (uiop:string-prefix-p (slash-ended (path-join top ".Trash")) trash))
             (shared-trash-sound-p top)))))

(defun trash-for (path)
  "The trash directory a file at PATH goes to, as two values: the directory,
and the top it counts names from (NIL for your own trash, where names
are whole). Your own trash when it is on the same file system; else, on
that file system's top, .Trash/UID, with your user id (UID), when an
administrator made .Trash (sticky, not a link), else .Trash-UID; on another
drive, only a trash that is sound (DRIVE-TRASH-SOUND-P), a FILE-SYSTEM-ERROR
when neither is."
  (let* ((device (stamp-dev (or (path-stamp (parent-path path)) (fail "examine" path))))
         (home (home-trash)))
    (ensure-private-directory home)
    (if (eql device (let ((stamp (path-stamp home))) (and stamp (stamp-dev stamp))))
        (values (ensure-trash home) nil)
        (let ((top (mount-top (parent-path path))))
          (values (drive-trash path top) top)))))

(defun drive-trash (path top)
  "The trash on the drive whose top is TOP that a file at PATH goes to, as
TRASH-FOR says: .Trash/UID under a shared .Trash an administrator made, else
.Trash-UID, the first that is sound (DRIVE-TRASH-SOUND-P), made where it is
not there yet. One already there that is not a directory of yours itself (a
symbolic link put there), or whose files/ or info/ is not, is left alone,
nothing made or changed where it leads. A FILE-SYSTEM-ERROR when neither will
do."
  (let ((uid (sb-posix:getuid)))
    (dolist (trash (append (and (shared-trash-sound-p top)
                                (list (path-join (path-join top ".Trash") (format nil "~d/" uid))))
                           (list (path-join top (format nil ".Trash-~d/" uid))))
                   (error 'file-system-error :operation "put in the trash" :path path
                                             :reason "the trash on its drive has links in it or is not yours"))
      (when (and (every (lambda (path)
                          (or (null (path-stamp (string-right-trim "/" path) :follow nil :failure nil))
                              (real-directory-p path :owner uid)))
                        (list trash (path-join trash "files/") (path-join trash "info/")))
                 (tuatara.runtime:ignoring-errors-reported ("making the trash ~a" trash) (ensure-trash trash))
                 (drive-trash-sound-p trash top))
        (return trash)))))

(defun clean-path (path &key strict relative)
  "PATH, a native name taken from the root, with . and .. taken away as they
would lead and every / doubled or at its end left out: /a/b/../c/./ is /a/c,
and the root is /. A .. at the root stays there, as the system has it; with
STRICT, NIL then instead. With RELATIVE, PATH is taken from a directory it
does not name: no / goes before it, a .. climbing above that directory is
kept (a/../../b is ../b), and \"\" is the directory itself."
  (let ((parts '()))
    (dolist (part (uiop:split-string path :separator "/"))
      (cond ((or (string= part "") (string= part ".")))
            ((string= part "..")
             (cond ((and parts (string/= (first parts) "..")) (pop parts))
                   (relative (push part parts))
                   (strict (return-from clean-path nil))))
            (t (push part parts))))
    (format nil "~:[/~;~]~{~a~^/~}" relative (reverse parts))))

(defun dot-entry-name-p (name)
  "True when NAME, a string or the octets of a name, is . or .., the entries
of every directory that name it and the one above, no file of its own."
  (if (stringp name)
      (or (string= name ".") (string= name ".."))
      (or (equalp name #(46)) (equalp name #(46 46)))))

(defun entry-name-p (name &key controls)
  "True when NAME, a string, can be the name of one entry of a directory: not
empty, not . nor .., with no / nor NUL in it, so that joined to its directory
it never leads out of it nor ends early; with CONTROLS, with no control
character in it either."
  (and (plusp (length name))
       (not (dot-entry-name-p name))
       (notany (lambda (c)
                 (or (char= c #\/) (char= c (code-char 0))
                     (and controls (or (< (char-code c) 32) (= (char-code c) 127)))))
               name)))

(defun fit-name (name &key (most 255))
  "NAME, a file name, cut to take at most MOST octets in UTF-8 (255, the most
a name may take on Linux file systems), never within a character: what comes
before its ending is shortened, the ending (from its last full stop, when that
is among its last 16 characters and leaves room for more) kept. NAME itself
when it fits."
  (if (<= (tuatara.text:string-octet-length name) most)
      name
      (let* ((dot (position #\. name :from-end t))
             (ending (if (and dot (plusp dot) (> dot (- (length name) 17))) (subseq name dot) ""))
             (ending (if (< (tuatara.text:string-octet-length ending) most) ending ""))
             (room (- most (tuatara.text:string-octet-length ending)))
             (end (loop with used = 0
                        for i from 0 below (- (length name) (length ending))
                        do (incf used (tuatara.text:char-octet-length (char name i)))
                        when (> used room) return i
                        finally (return i))))
        (concatenate 'string (subseq name 0 end) ending))))

(defun part-name (name tag)
  "The name of a file or directory being made, to be called NAME once it is
whole, or that serves only to make NAME: hidden, with TAG, which tells it
from others, and ending in .part. NAME is cut where the whole would be longer
than a name may be (FIT-NAME)."
  (let ((rest (format nil ".~a.part" tag)))
    (format nil ".~a~a" (fit-name name :most (- 254 (tuatara.text:string-octet-length rest))) rest)))

(defun part-name-p (name)
  "True when NAME has the form PART-NAME gives with a number or a RANDOM-NAME as tag."
  (let* ((end (- (length name) (length ".part")))
         (dot (and (plusp end) (uiop:string-suffix-p name ".part") (char= #\. (char name 0))
                   (position #\. name :end end :from-end t))))
    (and dot (plusp dot) (<= 1 (- end dot 1) 13)
         (loop for i from (1+ dot) below end always (find (char name i) "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ")))))

(defun path-within-p (path top)
  "True when PATH, its . and .. taken as written, is the directory TOP or
within it: /data/case/x is within /data/case, /data/cases/x is not."
  (let ((clean (clean-path path :strict t))
        (top (string-right-trim "/" top)))
    (and clean
         (or (string= clean top)
             (uiop:string-prefix-p (concatenate 'string top "/") clean)))))

(defun real-path-or-parent (path)
  "Where the file at PATH (native) really is, every link followed and . and ..
taken out (REAL-PATH); for a file not there, where its directory really is with
its name after; NIL when neither is there."
  (or (tuatara.runtime:ignoring-errors-reported ("finding where ~a really is" path) (real-path path))
      (let ((directory (tuatara.runtime:ignoring-errors-reported ("finding where the directory of ~a really is" path)
                      (real-path (parent-path path))))
            (name (native-file-name path)))
        (and directory name (not (dot-entry-name-p name))
             (path-join directory name)))))

(defun really-within-p (path directory)
  "True when the file at PATH (native) is DIRECTORY or in it, both where they
really are (REAL-PATH-SO-FAR), so that no link leads it out, however much of
PATH is not there yet: what a file or a program may have the editor read or
write is checked so."
  (let ((top (clean-path (real-path-so-far directory) :strict t)))
    (and top (path-within-p (real-path-so-far path) top))))

(defun path-in-directories-p (path directories)
  "True when the file at PATH (native) is in one of DIRECTORIES or under it,
links followed (REALLY-WITHIN-P); DIRECTORIES are directory names, ~ standing
for your home directory."
  (some (lambda (directory)
          (let ((directory (native (expand-path directory))))
            (and directory (really-within-p path directory))))
        directories))

(defun percent-encoded (text &key (safe ""))
  "TEXT's octets in UTF-8, those other than ASCII letters, digits and the
characters of SAFE written %XX, as an address or a file name made of
another name is written."
  (with-output-to-string (out)
    (loop for octet across (tuatara.text:string-octets text)
          do (if (or (<= 48 octet 57) (<= 65 octet 90) (<= 97 octet 122) (find (code-char octet) safe))
                 (write-char (code-char octet) out)
                 (format out "%~2,'0X" octet)))))

(defun path-file-name (path)
  "PATH, a native name, written as one file name that names it alone: each
octet of it in UTF-8 but ASCII letters, digits, . _ and - written as %XX
\(PERCENT-ENCODED); for a name over 240 characters, its first 200 then ~ and
a number made from all of PATH (TUATARA.TEXT:STRING-HASH) in base 36, so that
it always fits in a directory. True as a second value when it was shortened."
  (let ((encoded (percent-encoded path :safe "._-")))
    (if (<= (length encoded) 240)
        (values encoded nil)
        (values (format nil "~a~~~36r" (subseq encoded 0 200) (tuatara.text:string-hash path)) t))))

(defun percent-decoded-octets (text)
  "The octets TEXT stands for, each %XX the octet XX, the rest of it as UTF-8."
  (let ((octets (make-array (length text) :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop with i = 0
          while (< i (length text))
          do (let ((c (char text i)))
               (if (and (char= c #\%)
                        (< (+ i 2) (length text))
                        (tuatara.text:ascii-digit-p (char text (1+ i)) 16)
                        (tuatara.text:ascii-digit-p (char text (+ i 2)) 16))
                   (progn
                     (vector-push-extend (parse-integer text :start (1+ i) :end (+ i 3) :radix 16) octets)
                     (incf i 3))
                   (progn
                     (loop for o across (tuatara.text:string-octets (string c)) do (vector-push-extend o octets))
                     (incf i)))))
    (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun percent-decoded (text)
  "TEXT with each %XX made the octet it stands for again, the octets read as
UTF-8; what PERCENT-ENCODED wrote, as a file: address or a .trashinfo has a
path."
  (tuatara.text:octets-string (percent-decoded-octets text)))

(defun url-path (path)
  "PATH as the path of an address has it, a file: address's and a
.trashinfo's Path=: its octets, those other than letters, digits, / and -._~
written %XX."
  (percent-encoded path :safe "/-._~"))

(defun trash-info-path (path top)
  "Where the file PATH was, as its .trashinfo says it: whole in your own
trash (TOP NIL); in a trash on another drive, counted from TOP, that drive's
top (ending in /), with no slash before it."
  (if top (subseq path (length top)) path))

(defun trash-name (base n)
  "The name in the trash of a thing named BASE at the Nth try: BASE, then
BASE.2, BASE.3 and so on, its BASE cut short where the name of its .trashinfo
would be longer than a file's name may be (255 octets)."
  (let ((suffix (if (= n 1) "" (format nil ".~d" n))))
    (concatenate 'string (fit-name base :most (- 255 (length ".trashinfo") (length suffix))) suffix)))

(defun trash-names (path)
  "What the file or directory at PATH is called in the trash for it (TRASH-FOR) at the
Nth try, N from 1: two functions of N, for the name of what goes there and that of its
.trashinfo. The third value is the directory the trash's paths are taken from."
  (let ((base (native-file-name path)))
    (multiple-value-bind (trash top) (trash-for path)
      (values (lambda (n) (path-join trash (format nil "files/~a" (trash-name base n))))
              (lambda (n) (path-join trash (format nil "info/~a.trashinfo" (trash-name base n))))
              top))))

(defun trash-place (path &key (usable (constantly t)) (from 1))
  "Where TRASH-PATH would put the file or directory PATH as things are now, USABLE as it
takes it: nothing but the trash itself is made, and another may take the name first. A
FILE-SYSTEM-ERROR when there is no trash for it. The second value is the number of the
name's try; the tries begin at FROM, for one who knows those before it to be taken."
  (multiple-value-bind (target info) (trash-names (string-right-trim "/" (native path)))
    (loop for n from from
          for to = (funcall target n)
          unless (or (path-stamp to :follow nil) (path-stamp (funcall info n) :follow nil) (not (funcall usable to)))
            return (values to n))))

(defun trash-path (path &key (time (get-universal-time)) naming (usable (constantly t)))
  "Move the file or directory PATH to the trash (TRASH-FOR), by a rename, with
a .trashinfo saying where it was and when, so that the desktop's file managers
can put it back. Returns where it went; a FILE-SYSTEM-ERROR when there is no
trash for it or it cannot be moved there, no .trashinfo then left behind.
NAMING, a function, is called with PATH and where it goes just before. A name for
which USABLE, a function of where it would go, is NIL is passed over."
  (with-places-looked-at-once ()
    (let ((path (string-right-trim "/" (native path))))
      (check-tree-writing path "put in the trash" :follow nil)
      (multiple-value-bind (target info-name top) (trash-names path)
        (flet ((target (n) (funcall target n)))
          ;; the .trashinfo made first keeps the name for this file alone; a name taken
          ;; in files/ with no .trashinfo of its own (left by another program) passed over too
          (multiple-value-bind (fd info n)
              (create-free-file (parent-path (funcall info-name 1))
                                (lambda (n) (native-file-name (funcall info-name n)))
                                :usable (lambda (n)
                                          (and (null (path-stamp (target n) :follow nil))
                                               (funcall usable (target n)))))
            (let ((moved nil))
              (unwind-protect
                   (progn
                     (unwind-protect
                          (write-octets fd (tuatara.text:string-octets
                                            (format nil "[Trash Info]~%Path=~a~%DeletionDate=~a~%"
                                                    (url-path (trash-info-path path top))
                                                    (local-time-stamp time)))
                                        :path info)
                       (sb-posix:close fd))
                     (when naming (funcall naming path (target n)))
                     (rename-checked path (target n))
                     (setf moved t)
                     (target n))
                ;; no .trashinfo is left for a file that did not come
                (unless moved
                  (tuatara.runtime:ignoring-errors-reported ("taking away ~a" info) (remove-file info)))))))))))

(defun put-back-from-trash (trashed path)
  "Give what was put in the trash from PATH and is now TRASHED, as TRASH-PATH
returned it, its name back, and take its .trashinfo away. A FILE-SYSTEM-ERROR,
all of it left in the trash, when it cannot be: a name taken meanwhile is never
replaced."
  (with-places-looked-at-once ()
    (rename-path trashed (string-right-trim "/" (native path)))
    (let ((info (path-join (parent-path (parent-path trashed))
                           (format nil "info/~a.trashinfo" (native-file-name trashed)))))
      (tuatara.runtime:ignoring-errors-reported ("taking away ~a" info) (remove-file info)))
    path))

;;; New names

(defun numbered-name (name n &optional (style :brackets))
  "NAME for the Nth try at a name not taken: NAME itself, then NAME with
\(2), (3) and so on before its ending, as report (2).pdf; with STYLE
:DASH, -2, -3 and so on, as report-2.pdf, for a name with no space. What
comes before the number is shortened where the whole would take more than
the 255 octets a name may (FIT-NAME), and the ending too where it leaves no
room for that."
  (if (= n 1)
      name
      (let* ((number (format nil (if (eq style :dash) "-~d" " (~d)") n))
             (type (native-file-type name))
             ;; four octets left for the name itself: a character of any kind
             (ending (if type (fit-name (format nil ".~a" type) :most (- 255 4 (length number))) ""))
             (tail (concatenate 'string number ending)))
        (concatenate 'string
                     (fit-name (native-file-stem name) :most (- 255 (tuatara.text:string-octet-length tail)))
                     tail))))

(defun create-free-file (directory name-of &key (mode #o600) (usable (constantly t)))
  "A new, empty file in DIRECTORY, made with MODE under the first name that
NAME-OF, a function of N, gives for N from 1 where nothing is yet and USABLE,
a function of N, is true. Each name is taken in one step, only when nothing
has it, never through a link, so that no other program is given it
meanwhile. Returns three values: a descriptor writing the file, its path and
N. A FILE-SYSTEM-ERROR when it cannot be made for another reason than its
name being taken, or 10,000 names are; WRITING-REFUSED where nothing may be
written, told by DIRECTORY, held open."
  (call-with-parent
   (path-join directory (funcall name-of 1))
   (lambda (dirfd first)
     (declare (ignore first))
     (with-first-free-name (n path directory (funcall name-of n))
       (when (funcall usable n)
         (multiple-value-bind (fd errno) (open-new-entry dirfd (native-file-name path) mode)
           (cond (fd (return (values fd path n)))
                 ((/= errno sb-posix:eexist) (fail "make" path errno)))))))
   :writing "make"))

;;; Wiping a file

(defparameter *copy-on-write-file-systems*
  (list +btrfs-magic+ +zfs-magic+ +bcachefs-magic+ +f2fs-magic+)
  "The magic numbers of the file systems that write a file's new contents
elsewhere than its old ones: btrfs, ZFS, bcachefs and F2FS (written as a log).
Overwriting a file there leaves the old blocks as they were, until the file
system uses them again.")

(defun copy-on-write-p (path)
  "True when the file at PATH is on a file system that writes changes
elsewhere (*COPY-ON-WRITE-FILE-SYSTEMS*), where overwriting it leaves its old contents on disk."
  (and (member (path-file-system path :follow nil) *copy-on-write-file-systems*) t))

(defparameter *wipe-growing-most* 20
  "How many times a file still being added to once its passes are done has what
was added overwritten, before wiping it is given up (OVERWRITE-AND-EMPTY).")

(defun overwrite-and-empty (fd path passes &key cancel progress)
  "Overwrite the contents of the file open to write as file descriptor (FD),
PATH's, PASSES times with random octets, each pass put on disk, then empty it: T
once it is empty, or :STOPPED when CANCEL's car turned true first. Its size is
looked at before every piece written. What another program adds meanwhile is
overwritten too, as many times. A FILE-SYSTEM-ERROR says why, the file left
there, when not every octet it held was overwritten: it goes on being added to
\(*WIPE-GROWING-MOST*), or it was cut short before what was cut off was
overwritten and on disk, where its old blocks can no longer be reached. What
another program writes over octets already overwritten is not seen. PROGRESS is
called with the octets overwritten so far. Complexity: O(PASSES times the size),
in pieces of 64 KB."
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8)))
        (random (sb-posix:open "/dev/urandom" (logior sb-posix:o-rdonly +o-cloexec+)))
        (largest 0)                     ; the size last seen
        (covered 0)                     ; the octets from the start that are overwritten and on disk
        (written 0))
    (labels ((give-up (reason) (error 'file-system-error :operation "wipe" :path path :reason reason))
             (size-now ()
               (let ((size (stamp-size (fd-stamp fd path))))
                 (when (< size largest)
                   (when (< covered largest)
                     (give-up "another program cut it short meanwhile: what was cut off may still be on the disk"))
                   (setf covered (min covered size)))
                 (setf largest size)))
             (overwrite (start end)
               (sb-posix:lseek fd start sb-posix:seek-set)
               (let ((at start))
                 (loop for to = (min end (size-now))
                       while (< at to)
                       do (when (and cancel (car cancel)) (return-from overwrite-and-empty :stopped))
                          (let ((n (min (length buffer) (- to at))))
                            (read-fd-at random buffer 0 :end n :path "/dev/urandom")
                            (write-octets fd buffer :end n :path path)
                            (incf at n)
                            (incf written n)
                            (when progress (funcall progress written))))
                 (sb-posix:fsync fd)
                 (setf covered (max covered (min at largest))))))
      (unwind-protect
           (progn
             (loop repeat passes do (overwrite 0 (size-now)))
             (loop for more from 0
                   for size = (size-now)
                   while (< covered size)
                   do (when (= more *wipe-growing-most*)
                        (give-up "another program goes on adding to it: what was added last is not overwritten"))
                      (let ((from covered))
                        (loop repeat passes do (overwrite from size))))
             (sb-posix:ftruncate fd 0)
             (sb-posix:fsync fd)
             (unless (zerop (stamp-size (fd-stamp fd path)))
               (give-up "another program goes on writing to it: what it wrote last is not overwritten"))
             t)
        (sb-posix:close random)
        (fill buffer 0)))))

(defun wipe-file (path &key cancel progress (passes 1) check)
  "Wipe the file at PATH: its contents overwritten PASSES times with random
octets, each pass put on disk, then the file emptied (OVERWRITE-AND-EMPTY),
renamed to a random name, deleted, and its directory's change put on disk; so
that its contents and name are not found again where the disk writes in place. A
link, what is no regular file, and a file with other names too (whose contents
they keep) are refused with a FILE-SYSTEM-ERROR, and so is one that another
program goes on adding to, or cuts short, so that not all it held is
overwritten: that is left there. The renaming and deleting go by its directory,
held open, and only while the name still leads to the very file overwritten;
another file put there meanwhile keeps its name, or is named in the error.
CANCEL, a cons, stops it between pieces when its car turns true (:STOPPED
returned, the file then partly overwritten); PROGRESS is called with the
octets overwritten so far, all passes counted. CHECK, a function of the file
descriptor (FD) it is open as, for reading and writing, and its stamp, says
before anything is written why the very file opened is not to be wiped, in
words, or NIL: :REFUSED and the words are returned then. Returns T once it is
gone."
  (let ((native (native path)))
    (call-with-parent
     native
     (lambda (dirfd own)
       (let ((fd (open-examined dirfd own (logior (if check sb-posix:o-rdwr sb-posix:o-wronly) +o-nofollow+) native
                                :operation "wipe" :wanted "a file")))
         (unwind-protect
              (let ((stamp (fd-stamp fd native)))
                (when (> (stamp-nlink stamp) 1)
                  (error 'file-system-error :operation "wipe" :path native
                                            :reason (format nil
                                                            "it has ~d names: the others keep its contents"
                                                            (stamp-nlink stamp))))
                (let ((words (and check (funcall check fd stamp))))
                  (when words (return-from wipe-file (values :refused words))))
                (when (eq :stopped (overwrite-and-empty fd native passes :cancel cancel :progress progress))
                  (return-from wipe-file :stopped))
                ;; its name too: renamed to one that says nothing, then gone, the file still the one overwritten
                (let ((hidden (tuatara.text:string-octets (concatenate 'string "." (random-name)))))
                  (flet ((same-file-p (name) (same-stamped-file-p (entry-stamp dirfd name native) stamp))
                         (taken (&optional where)
                           (error 'file-system-error
                                  :operation "wipe" :path native
                                  :reason (format nil "its name was given to another file meanwhile~
                                                          ~@[, which is now ~a~]"
                                                  where))))
                    (unless (same-file-p own) (taken))
                    (rename-without-replacing dirfd own dirfd hidden native)
                    (unless (same-file-p hidden)
                      ;; another program's file, by its own name again
                      (handler-case (rename-without-replacing dirfd hidden dirfd own native)
                        (file-system-error () (taken (entry-path (parent-path native) hidden))))
                      (taken))
                    (remove-entry-at dirfd hidden native nil)))
                (sync-directory (parent-path native)))
           (sb-posix:close fd))))
     :writing "wipe")
    t))
