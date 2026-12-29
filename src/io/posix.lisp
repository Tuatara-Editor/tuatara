;;;; src/io/posix.lisp --- The system calls files need that sb-posix does not wrap.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; statx for exact times, statfs to tell file systems apart, statvfs for free
;;;; space, the FICLONE ioctl that clones a file in no time where the file system
;;;; shares blocks (btrfs, XFS, bcachefs, ZFS), copy_file_range for copies the
;;;; kernel makes, and extended attributes (SELinux labels, ACLs). Every one has a
;;;; plain fallback in files.lisp, so all Linux file systems are served. Here
;;;; too are poll, inotify and local sockets, terminals' sizes, named pipes,
;;;; holes in files, and the places nothing may be written in. The cache and
;;;; state directories are in directories.lisp, files written whole in
;;;; whole-files.lisp.

(in-package #:tuatara.io)

(define-condition file-system-error (error)
  ((operation :initarg :operation :reader file-system-error-operation
              :documentation "What was being done, as a verb phrase: \"open\", \"rename\".")
   (path :initarg :path :reader file-system-error-path :documentation "The file concerned.")
   (reason :initarg :reason :reader file-system-error-reason :documentation "Why, in the system's words.")
   (errno :initarg :errno :initform nil :reader file-system-error-errno
          :documentation "The system's number for the reason, or NIL when the refusal is the editor's own."))
  (:report (lambda (c stream)
             (format stream "Could not ~a ~a: ~a"
                     (file-system-error-operation c) (file-system-error-path c) (file-system-error-reason c))))
  (:documentation "A file operation the system refused, with its reason."))

(setf (documentation 'file-system-error-operation 'function) "What a FILE-SYSTEM-ERROR was doing, as a verb phrase."
      (documentation 'file-system-error-path 'function) "The file a FILE-SYSTEM-ERROR concerns."
      (documentation 'file-system-error-reason 'function) "Why the system refused, in its words."
      (documentation 'file-system-error-errno 'function) "The system's number for why a
FILE-SYSTEM-ERROR happened, or NIL.")

;;; Names as the system has them

(defun refuse-null-in-name (name)
  "Signal a FILE-SYSTEM-ERROR for NAME, a string or octets to be given to the
system as a file's name, which holds a null (NUL): the system would take the
name as ending there, and so act on another file."
  (error 'file-system-error :operation "use" :path (if (stringp name) name (tuatara.text:lenient-string name))
                            :reason "the name holds a null (NUL) character" :errno sb-posix:einval))

(defun terminated-octets (octets)
  "OCTETS, a name, with a null (NUL) octet after them, for the system;
refused when they hold one already (REFUSE-NULL-IN-NAME)."
  (when (find 0 octets) (refuse-null-in-name octets))
  (let ((name (make-array (1+ (length octets)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace name octets)
    name))

(defun keep-raw-bytes-in-names ()
  "Have every string handed to the system (a path to open, examine, rename)
keep its raw bytes' characters (U+DC80..U+DCFF, what a name that is not UTF-8
is read as) as the octets they stand for, so that such a name reaches the
system exactly as it was read; any other string is written as UTF-8, as
before. A string holding a null (NUL) is refused (REFUSE-NULL-IN-NAME), so
that it never reaches the system as a shorter one; a single NUL at its very
end is the end of a name the system made (SBCL hands back the name mkstemp
made so) and is left off. Done once, as the program loads: Steel Bank Common
Lisp (SBCL)'s writer of UTF-8 for the system is wrapped, as its TRACE wraps a
function."
  (let ((name 'sb-impl::output-to-c-string/utf-8/lf))
    (unless (sb-int:encapsulated-p name 'raw-bytes)
      (sb-int:encapsulate name 'raw-bytes
                          (lambda (original string)
                            (let ((null (position #\Nul string)))
                              (when null
                                (if (= null (1- (length string)))
                                    (setf string (subseq string 0 null))
                                    (refuse-null-in-name string))))
                            (if (find-if (lambda (c) (tuatara.text:raw-byte-code-p (char-code c))) string)
                                (terminated-octets (tuatara.text:string-octets string))
                                (funcall original string)))))))

(keep-raw-bytes-in-names)

(defun errno-reason (&optional (errno (sb-alien:get-errno)))
  "The system's words for ERRNO, the last error by default."
  (sb-int:strerror errno))

(defun errno-missing-p (errno)
  "True when ERRNO says there is no such file, rather than that it could not be
examined."
  (and (member errno (list sb-posix:enoent sb-posix:enotdir)) t))

(defun drive-refuses-p (condition)
  "True when CONDITION, a FILE-SYSTEM-ERROR of writing a file, says that its drive
takes nothing more, or no longer answers: it is full, over your quota, read-only,
failing or gone. The next file written there would meet the same, while any
other reason is the file's or its directory's own."
  (and (member (file-system-error-errno condition)
               (list sb-posix:enospc sb-posix:edquot sb-posix:erofs sb-posix:eio sb-posix:enodev sb-posix:enxio
                     sb-posix:estale sb-posix:enotconn))
       t))

(defun native (path)
  "The name the system knows PATH by: a pathname's native namestring, in which
[, *, ? and \\ are only characters; a string is taken as it is. A name holding
a null (NUL) is refused (REFUSE-NULL-IN-NAME): the system would read a
shorter one."
  (let ((name (if (pathnamep path) (sb-ext:native-namestring path) path)))
    (when (find #\Nul name) (refuse-null-in-name name))
    name))

(defun native-file-name (path)
  "The last part of PATH's name, as the system knows it: \"report [final].csv\"."
  (let ((name (string-right-trim "/" (native path))))
    (subseq name (1+ (or (position #\/ name :from-end t) -1)))))

(defun path-directory-and-name (path)
  "PATH's name parted at its last /, as two values: the directory, ending in /
\(./ when there is no /), and the name after it, empty for a name ending in
/. For /data/case/notes [old].org they are \"/data/case/\" and \"notes [old].org\"."
  (let* ((name (native path)) (slash (position #\/ name :from-end t)))
    (if slash
        (values (subseq name 0 (1+ slash)) (subseq name (1+ slash)))
        (values "./" name))))

(defun native-file-stem (path)
  "The last part of PATH's name without its ending: \"report [final]\" for
report [final].tex; a name beginning with a dot alone (.bashrc) kept whole."
  (let* ((name (native-file-name path)) (dot (position #\. name :from-end t)))
    (if (and dot (plusp dot)) (subseq name 0 dot) name)))

(defun native-file-type (path)
  "The ending of PATH's name, without its dot (tex); NIL for none."
  (let* ((name (native-file-name path)) (dot (position #\. name :from-end t)))
    (and dot (plusp dot) (< (1+ dot) (length name)) (subseq name (1+ dot)))))

(defun directory-pathname (directory)
  "DIRECTORY, a pathname or a string taken literally (a [ or * in it is only a
character), as the pathname of a directory, whether or not its name ends with
a slash."
  (sb-ext:parse-native-namestring (native directory) nil *default-pathname-defaults* :as-directory t))

(defun own-directory (name)
  "The directory the environment variable NAME names for the editor itself
\(OWN-VARIABLE), as a pathname ending in /; NIL when it is not set, is empty or
does not start at the root."
  (let ((value (own-variable name)))
    (and value (plusp (length value))
         (let ((directory (directory-pathname value)))
           (and (uiop:absolute-pathname-p directory) directory)))))

(defvar *home-names* nil
  "The home directory's names, as HOME gives it and as the file system has it
\(where HOME leads there through a link, as /home to /var/home), each ending in
/, kept with the HOME they were found for: (HOME . NAMES).")

(defun home-directory-names ()
  "The names of the home directory, HOME's first, then the file system's own
when it differs (*HOME-NAMES*), found once for each HOME."
  (let ((home (sb-ext:native-namestring (user-homedir-pathname))))
    (unless (equal (car *home-names*) home)
      (let ((true (tuatara.runtime:ignoring-errors-reported ("finding the home directory ~a" home)
                    (probe-file (user-homedir-pathname)))))
        (setf *home-names* (cons home (remove-duplicates (list home (if true (sb-ext:native-namestring true) home))
                                                         :test #'string= :from-end t)))))
    (cdr *home-names*)))

(defun home-directory ()
  "The home directory as the file system names it, ending in /: where ~ leads,
so that a file reached by ~ has the name it has when reached any other way."
  (car (last (home-directory-names))))

(define-setting *no-file-directory* "~/"
  "The directory of a buffer with no file (*scratch*, the lists).
A file name typed there is taken from it, and \\[search-in-files] searches
it. A buffer with a file has its file's directory.
- \"~/\": your home directory (the standard); ~ is your home directory in any
  name.
- a directory's name: that directory.
- nil: the directory Tuatara was started in."
  :values (or (member nil) directory))

(defun without-dot-components (pathname)
  "PATHNAME without the . in its directory: /a/./b is /a/b, whatever links
are in it (a . leads nowhere else). A .. is left, which a link may make lead
elsewhere than the lexical way back."
  (let ((directory (pathname-directory pathname)))
    (if (member "." directory :test #'equal)
        (make-pathname :directory (remove "." directory :test #'equal) :defaults pathname)
        pathname)))

(defun expand-path (path &key directory (tilde t))
  "PATH as an absolute pathname: a string is taken literally, so that [, *, ?
and \\ in a file's name are only characters, and with TILDE a leading ~ or ~/
means your home directory (HOME-DIRECTORY); a relative one is taken from
DIRECTORY, a pathname or a string taken literally too, by default the
DEFAULT-DIRECTORY, asked for only then: an absolute path asks the file
system nothing. Its . components are taken out (WITHOUT-DOT-COMPONENTS)."
  (let ((pathname (if (pathnamep path)
                      path
                      (sb-ext:parse-native-namestring
                       (cond ((and tilde (string= path "~")) (home-directory))
                             ((and tilde (> (length path) 1) (string= "~/" path :end2 2))
                              (concatenate 'string (home-directory) (subseq path 2)))
                             (t path))))))
    (without-dot-components
     (if (uiop:absolute-pathname-p pathname)
         pathname
         (merge-pathnames pathname (directory-pathname (or directory (default-directory))))))))

(defvar *default-directory-kept* (tuatara.runtime:make-kept-answer)
  "The directory DEFAULT-DIRECTORY last found, for the value *NO-FILE-DIRECTORY*
had (TUATARA.RUNTIME:KEPT-ANSWER).")

(defun find-default-directory (setting)
  "The directory SETTING, a value of *NO-FILE-DIRECTORY*, names, as an absolute
pathname; the directory Tuatara was started in when it is NIL or names no
directory. Asks the file system."
  (let ((named (and setting
                    (tuatara.runtime:ignoring-errors-reported ("finding the directory ~a" setting)
                      (directory-pathname (expand-path setting :directory (uiop:getcwd)))))))
    (if (and named (eq :directory (path-kind named))) named (uiop:getcwd))))

(defun default-directory ()
  "The directory *NO-FILE-DIRECTORY* names, as an absolute pathname; the
directory Tuatara was started in when it is NIL or names no directory. It is
found once while the setting stays: after a second it is looked for again on
a thread of its own, the one found before given meanwhile, so that drawing
every frame never waits on the file system. A new setting is looked for at
once."
  (tuatara.runtime:kept-answer *default-directory-kept* *no-file-directory* 1 #'find-default-directory))

(defun fail (operation path &optional (errno (sb-alien:get-errno)))
  "Signal a FILE-SYSTEM-ERROR for OPERATION on PATH with ERRNO's reason."
  (error 'file-system-error :operation operation :path path :reason (errno-reason errno) :errno errno))

(defmacro with-octets-sap ((sap octets) &body body)
  "Run BODY with SAP pointing at the pinned vector OCTETS."
  `(sb-sys:with-pinned-objects (,octets)
     (let ((,sap (sb-sys:vector-sap ,octets)))
       ,@body)))

;;; Memory outside Lisp

(defmacro with-foreign-memory ((sap size &key zero) &body body)
  "Run BODY with SAP pointing at SIZE octets of foreign memory of its own, all
zero to begin with when ZERO is true, freed when BODY is left, however it is
left."
  (let ((alien (gensym "ALIEN")) (octets (gensym "SIZE")))
    `(let* ((,octets ,size)
            (,alien (sb-alien:make-alien (sb-alien:unsigned 8) ,octets)))
       (unwind-protect
            (let ((,sap (sb-alien:alien-sap ,alien)))
              ,@(when zero
                  `((%memset ,sap 0 ,octets)))
              ,@body)
         (sb-alien:free-alien ,alien)))))

(defmacro with-c-string ((sap string &key (start 0) end length) &body body)
  "Run BODY with SAP pointing at STRING from START below END as C is given
text: UTF-8, a raw byte's character as the octet it stands for (as names are
given to the system), a null (NUL) after it, a string holding one refused
\(REFUSE-NULL-IN-NAME); LENGTH, when given a name, is bound to the octets
before the NUL. They are written into a scratch vector (WITH-SCRATCH-VECTORS),
or for a long string into octets kept for reuse (TUATARA.TEXT:WITH-OCTET-BLOCK),
so no garbage is made for them; BODY must not keep SAP."
  (let ((s (gensym "STRING")) (from (gensym "START")) (to (gensym "END")) (room (gensym "ROOM"))
        (block (gensym "BLOCK")) (used (gensym "LENGTH")) (call (gensym "CALL")))
    `(let* ((,s ,string) (,from ,start) (,to (or ,end (length ,s)))
            ;; the most octets the characters can take, which PUT-STRING-OCTETS asks room for
            (,room (1+ (* 4 (- ,to ,from)))))
       (when (find #\Nul ,s :start ,from :end ,to) (refuse-null-in-name ,s))
       (flet ((,call (,block)
                (multiple-value-bind (,block ,used) (tuatara.text:put-string-octets ,s ,block 0 :start ,from :end ,to)
                  (setf (aref ,block ,used) 0)
                  (with-octets-sap (,sap ,block)
                    (let (,@(when length `((,length ,used))))
                      ,@body)))))
         (declare (dynamic-extent #',call))
         (if (<= ,room 4096)
             (with-scratch-vectors ((,block ,room))
               (,call ,block))
             (tuatara.text:with-octet-block (,block ,room) (,call ,block)))))))

;;; The system's C functions the editor calls itself

(declaim (inline foreign-free %accept4 %bind %closedir %connect %copy-file-range %execv %execve %fchmodat %fcntl
                 %fdopendir %fgetxattr %getxattr %flistxattr %fsetxattr %fstatfs %fstatvfs %futimens %getgroups
                 %getsockopt %inotify-add-watch %inotify-init1 %inotify-rm-watch %ioctl %ioctl-with-int %lgetxattr
                 %linkat %linkat-named %listen %lremovexattr %lsetxattr %memfd-create %memset %mkdirat %openat
                 %pidfd-open %pidfd-send-signal %pipe2 %poll %pread %pwrite %read %readlinkat %realpath %realloc
                 %recvmsg %renameat2 %send %sendmsg %shutdown %socket %socketpair %statvfs %statx %strlen %symlinkat
                 %sync-file-range %unlinkat %utimensat %write))

(define-c-function ("memset" %memset) :pointer (sap :pointer) (octet :int) (count :size))
(define-c-function ("strlen" %strlen) :size (sap :pointer))
(define-c-function ("free" foreign-free) :void (sap :pointer))
(define-c-function ("realloc" %realloc) :pointer (sap :pointer) (size :size))
(define-c-function ("realpath" %realpath) :pointer (path :pointer) (resolved :pointer))
(define-c-function ("statx" %statx) :int (dirfd :int) (path :pointer) (flags :int) (mask :uint) (buffer :pointer))
(define-c-function ("openat" %openat) :int (dirfd :int) (path :pointer) (flags :int) (mode :int))
(define-c-function ("fdopendir" %fdopendir) :pointer (fd :int))
(define-c-function ("readdir" %readdir) :pointer (directory :pointer))
(define-c-function ("closedir" %closedir) :int (directory :pointer))
(define-c-function ("readlinkat" %readlinkat) :long (dirfd :int) (path :pointer) (buffer :pointer) (size :size))
(define-c-function ("mkdirat" %mkdirat) :int (dirfd :int) (path :pointer) (mode :uint))
(define-c-function ("linkat" %linkat) :int (from-dirfd :int) (from :pointer) (to-dirfd :int) (to :pointer) (flags :int))
(define-c-function ("linkat" %linkat-named) :int
  (from-dirfd :int) (from :string) (to-dirfd :int) (to :string) (flags :int))
(define-c-function ("symlinkat" %symlinkat) :int (target :pointer) (dirfd :int) (path :pointer))
(define-c-function ("unlinkat" %unlinkat) :int (dirfd :int) (path :pointer) (flags :int))
(define-c-function ("renameat2" %renameat2) :int
  (from-dirfd :int) (from :pointer) (to-dirfd :int) (to :pointer) (flags :uint))
(define-c-function ("fchmod" %fchmod) :int (fd :int) (mode :uint))
(define-c-function ("fchmodat" %fchmodat) :int (dirfd :int) (path :pointer) (mode :uint) (flags :int))
(define-c-function ("utimensat" %utimensat) :int (dirfd :int) (path :pointer) (times :pointer) (flags :int))
(define-c-function ("futimens" %futimens) :int (fd :int) (times :pointer))
(define-c-function ("lgetxattr" %lgetxattr) :long (path :pointer) (name :pointer) (value :pointer) (size :size))
(define-c-function ("getxattr" %getxattr) :long (path :pointer) (name :pointer) (value :pointer) (size :size))
(define-c-function ("lsetxattr" %lsetxattr) :int (path :pointer) (name :pointer) (value :pointer) (size :size)
  (flags :int))
(define-c-function ("lremovexattr" %lremovexattr) :int (path :pointer) (name :pointer))
(define-c-function ("flistxattr" %flistxattr) :long (fd :int) (names :pointer) (size :size))
(define-c-function ("fgetxattr" %fgetxattr) :long (fd :int) (name :pointer) (value :pointer) (size :size))
(define-c-function ("fsetxattr" %fsetxattr) :int (fd :int) (name :pointer) (value :pointer) (size :size) (flags :int))
(define-c-function ("fstatfs" %fstatfs) :int (fd :int) (buffer :pointer))
(define-c-function ("fstatvfs" %fstatvfs) :int (fd :int) (buffer :pointer))
(define-c-function ("statvfs" %statvfs) :int (path :string) (buffer :pointer))
(define-c-function ("fcntl" %fcntl) :int (fd :int) (command :int) (argument :long))
(define-c-function ("ioctl" %ioctl) :int (fd :int) (request :ulong) (argument :pointer))
(define-c-function ("ioctl" %ioctl-with-int) :int (fd :int) (request :ulong) (argument :int))
(define-c-function ("copy_file_range" %copy-file-range) :long
  (in :int) (in-offset :pointer) (out :int) (out-offset :pointer) (length :size) (flags :uint))
(define-c-function ("syncfs" %syncfs) :int (fd :int))
(define-c-function ("sync_file_range" %sync-file-range) :int (fd :int) (offset :long) (length :long) (flags :uint))
(define-c-function ("read" %read) :long (fd :int) (sap :pointer) (count :size))
(define-c-function ("send" %send) :long (fd :int) (sap :pointer) (count :size) (flags :int))
(define-c-function ("pread" %pread) :long (fd :int) (sap :pointer) (count :size) (offset :long))
(define-c-function ("write" %write) :long (fd :int) (sap :pointer) (count :size))
(define-c-function ("pwrite" %pwrite) :long (fd :int) (sap :pointer) (count :size) (offset :long))
(define-c-function ("poll" %poll) :int (fds :pointer) (count :ulong) (milliseconds :int))
(define-c-function ("pipe2" %pipe2) :int (fds :pointer) (flags :int))
(define-c-function ("memfd_create" %memfd-create) :int (name :string) (flags :uint))
(define-c-function ("inotify_init1" %inotify-init1) :int (flags :int))
(define-c-function ("inotify_add_watch" %inotify-add-watch) :int (fd :int) (path :string) (mask :uint))
(define-c-function ("inotify_rm_watch" %inotify-rm-watch) :int (fd :int) (wd :int))
(define-c-function ("socket" %socket) :int (domain :int) (type :int) (protocol :int))
(define-c-function ("socketpair" %socketpair) :int (domain :int) (type :int) (protocol :int) (fds :pointer))
(define-c-function ("bind" %bind) :int (fd :int) (address :pointer) (length :int))
(define-c-function ("listen" %listen) :int (fd :int) (backlog :int))
(define-c-function ("accept4" %accept4) :int (fd :int) (address :pointer) (length :pointer) (flags :int))
(define-c-function ("connect" %connect) :int (fd :int) (address :pointer) (length :int))
(define-c-function ("getsockopt" %getsockopt) :int
  (fd :int) (level :int) (option :int) (value :pointer) (length :pointer))
(define-c-function ("shutdown" %shutdown) :int (fd :int) (how :int))
(define-c-function ("sendmsg" %sendmsg) :long (fd :int) (message :pointer) (flags :int))
(define-c-function ("recvmsg" %recvmsg) :long (fd :int) (message :pointer) (flags :int))
(define-c-function ("getgroups" %getgroups) :int (count :int) (groups :pointer))
(define-c-function ("execv" %execv) :int (path :string) (argv :pointer))
(define-c-function ("execve" %execve) :int (path :string) (argv :pointer) (environment :pointer))
(define-c-function ("syscall" %pidfd-open) :long (number :long) (pid :int) (flags :uint))
(define-c-function ("syscall" %pidfd-send-signal) :long
  (number :long) (pidfd :int) (signal :int) (info :pointer) (flags :uint))

(define-c-function ("strlen" %c-string-length) :size
  "The octets STRING takes as SB-POSIX and SB-ALIEN give a name to the system."
  (string sb-alien:c-string))

;; a name read with a raw byte in it reaches the system as it was read, or the build stops here
(unless (= 1 (%c-string-length (string (code-char #xDCFF))))
  (error "A name that is not UTF-8 would not reach the system as it was read: ~
          KEEP-RAW-BYTES-IN-NAMES no longer wraps what gives names to the system."))

;;; Memory outside Lisp, read

(defun sap-octets (sap &optional length)
  "The LENGTH octets at the foreign pointer SAP, copied into a new octet
vector; without LENGTH, the octets up to the first zero octet, the end of a
C string, that zero left out. Complexity: O(LENGTH), one block copy."
  (let* ((length (or length (%strlen sap)))
         (octets (make-array length :element-type '(unsigned-byte 8))))
    (with-octets-sap (to octets)
      (sb-kernel:system-area-ub8-copy sap 0 to 0 length))
    octets))

(defun sap-string (sap &optional length)
  "The text of the LENGTH octets at the foreign pointer SAP, or of the C
string there without LENGTH, read as the editor reads a file's text: UTF-8,
an octet that is not UTF-8 kept as a raw byte."
  (tuatara.text:octets-string (sap-octets sap length)))

;;; statx: what a file is, exactly

(define-record (stamp (:constructor make-stamp (dev ino size mtime nlink mode uid gid &optional (ctime 0)))
                      (:copier nil))
  "What the system reports about a file: DEV and INO name it; SIZE and MTIME (in
nanoseconds) change when its content does; NLINK, the names it has; MODE,
with its kind; user id (UID) and group id (GID), its owners; CTIME (in
nanoseconds), when it, its owners or its permissions last changed, which no
program can set back."
  (dev 0 :type integer :read-only t :documentation "The device of the file system holding the file.")
  (ino 0 :type integer :read-only t :documentation "The file's inode number on that device.")
  (size 0 :type integer :read-only t :documentation "The file's size in octets.")
  (mtime 0 :type integer :read-only t :documentation "When the file's content last changed, in nanoseconds.")
  (nlink 1 :type integer :read-only t :documentation "How many names (hard links) the file has.")
  (mode 0 :type integer :read-only t :documentation "The file's mode: its kind and permissions.")
  (uid 0 :type integer :read-only t :documentation "The file's owner.")
  (gid 0 :type integer :read-only t :documentation "The file's group.")
  (ctime 0 :type integer :read-only t :documentation "When the file, its owners or its permissions last
changed, in nanoseconds."))

(setf (documentation 'make-stamp 'function) "Return a stamp with the given fields.")

(defun mode-kind (mode)
  "The kind of file the mode bits MODE tell: :REGULAR, :DIRECTORY, :FIFO,
:CHARACTER-DEVICE, :BLOCK-DEVICE, :SOCKET, :SYMLINK or :OTHER."
  (case (logand mode #o170000)
    (#o100000 :regular) (#o040000 :directory) (#o010000 :fifo) (#o020000 :character-device)
    (#o060000 :block-device) (#o140000 :socket) (#o120000 :symlink) (t :other)))

(defun stamp-kind (stamp)
  "The kind of file STAMP describes: :REGULAR, :DIRECTORY, :FIFO, :CHARACTER-DEVICE,
:BLOCK-DEVICE, :SOCKET, :SYMLINK or :OTHER."
  (mode-kind (stamp-mode stamp)))

(defun now-nanoseconds ()
  "The time now, in nanoseconds since 1970, as a stamp has it."
  (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
    (+ (* seconds 1000000000) (* microseconds 1000))))

(defun same-stamped-file-p (stamp other)
  "True when the STAMP OTHER, a file's, names the same file as STAMP: the same device and inode."
  (and stamp other (= (stamp-dev stamp) (stamp-dev other)) (= (stamp-ino stamp) (stamp-ino other))))

(defun check-same-as (same-as stamp path operation)
  "Signal a FILE-SYSTEM-ERROR that OPERATION could not be done on PATH when STAMP, of
what was opened there, is of another file or directory than SAME-AS, a stamp taken
before (SAME-STAMPED-FILE-P). Nothing is checked when SAME-AS is NIL."
  (when (and same-as (not (same-stamped-file-p same-as stamp)))
    (error 'file-system-error :operation operation :path path
                              :reason (format nil "it is another ~:[file~;directory~] now than the one looked at ~
                                                   when it was opened"
                                              (eq :directory (stamp-kind stamp))))))

(defun same-content-p (a b)
  "True when stamps A and B name the same file with the same content as far as
the system tells: device, inode, size and modification time."
  (and (same-stamped-file-p a b)
       (= (stamp-size a) (stamp-size b)) (= (stamp-mtime a) (stamp-mtime b))))

(defun same-state-p (a b)
  "True when stamps A and B name the same file, unchanged as far as the system
tells: device, inode, size, modification time and change time (ctime) alike
\(SAME-CONTENT-P and the ctime). A program can set a file's modification time
back, but not its ctime, so a file written again at its old size and given its
old time is told apart."
  (and (same-content-p a b) (= (stamp-ctime a) (stamp-ctime b))))

(defconstant +at-fdcwd+ -100 "The directory a relative name is taken from: the current one.")
(defconstant +o-directory+ sb-posix:o-directory
  "open's O_DIRECTORY, as this machine numbers it: only a directory is opened.")
(defconstant +o-nofollow+ sb-posix:o-nofollow
  "open's O_NOFOLLOW, as this machine numbers it: a symbolic link is not
followed, and not opened.")
(defconstant +o-path+ #o10000000
  "Linux's O_PATH, which sb-posix does not name: a descriptor that only names a
file, so that it can be examined, nothing in it opened; a device or a named
pipe named so is not woken.")
(defconstant +at-symlink-nofollow+ #x100
  "The AT_SYMLINK_NOFOLLOW flag of statx, utimensat and fchmodat: a symbolic
link is examined or changed itself, never what it leads to.")
(defconstant +at-symlink-follow+ #x400
  "linkat's AT_SYMLINK_FOLLOW: a link is made to what a symbolic link leads
to, not to the symbolic link.")
(defconstant +at-empty-path+ #x1000
  "The AT_EMPTY_PATH flag of statx: with an empty name, the file open as the
descriptor given is examined itself.")
(defconstant +at-no-automount+ #x800
  "statx's AT_NO_AUTOMOUNT: a directory where a file system would be mounted
on reaching it (an automount point, as under /net) is examined as it stands,
nothing mounted.")

(defun statx-time (buffer offset)
  "The time in BUFFER, the octets statx filled, at OFFSET, in nanoseconds since 1970."
  (+ (* (octets-signed (octets-integer buffer offset 8) 64) 1000000000)
     (octets-integer buffer (+ offset 8) 4)))

(defun statx-buffer-stamp (buffer)
  "The STAMP in BUFFER, the octets statx filled."
  (make-stamp (+ (ash (octets-integer buffer 136 4) 32) (octets-integer buffer 140 4)) ; dev major, minor
              (octets-integer buffer 32 8) (octets-integer buffer 40 8)
              (statx-time buffer 112)
              (octets-integer buffer 16 4) (octets-integer buffer 28 2)
              (octets-integer buffer 20 4) (octets-integer buffer 24 4)
              (statx-time buffer 96)))

(defun statx-flags (flags mount)
  "The flags statx is called with for FLAGS: AT_NO_AUTOMOUNT added, so that
nothing is mounted by examining a file, unless MOUNT is true."
  (if mount flags (logior flags +at-no-automount+)))

(defun statx-fields (dirfd name flags &key (mask #x7ff) mount end)
  "The 256 octets statx fills for NAME (a string, or octets) relative to the
directory open as DIRFD, a string's first END characters alone when END is
given. FLAGS is +AT-SYMLINK-NOFOLLOW+ for not following a symbolic link,
+AT-EMPTY-PATH+ for DIRFD itself and an empty NAME. MASK is the fields asked for:
those of a STAMP as standard, #xfff for the birth time too. An automount point
is examined as it stands, never mounted, unless MOUNT is true. Returns NIL and
the errno when it cannot be examined. A string's name is written where no
garbage is made (WITH-C-STRING), so the cost does not grow with its length."
  (let ((buffer (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
    (flet ((ask (path)
             (with-octets-sap (sap buffer)
               (if (zerop (%statx dirfd path (statx-flags flags mount) mask sap))
                   buffer
                   (values nil (sb-alien:get-errno))))))
      (declare (dynamic-extent #'ask))
      (if (stringp name)
          (with-c-string (path name :end end) (ask path))
          (let ((held (terminated-octets name)))
            (with-octets-sap (path held) (ask path)))))))

(defun statx-stamp (dirfd path flags)
  "The STAMP statx reports for PATH relative to DIRFD with FLAGS, or NIL with the errno (STATX-FIELDS)."
  (multiple-value-bind (buffer errno) (statx-fields dirfd path flags)
    (if buffer (statx-buffer-stamp buffer) (values nil errno))))

(defun mount-root-at-p (dirfd &optional name)
  "True when NAME (a string, or octets) in the directory open as DIRFD, or that
directory itself with no NAME, is where something is mounted: a drive, or a
directory shown there a second time (mount --bind), which has the device number
of the drive around it. NIL when it is not, or the system does not say (Linux
before 5.8)."
  (let ((buffer (statx-fields dirfd (or name "") (if name +at-symlink-nofollow+ +at-empty-path+))))
    ;; STATX_ATTR_MOUNT_ROOT, among the attributes set and among those the system tells
    (and buffer
         (logtest #x2000 (logand (octets-integer buffer 8 8) (octets-integer buffer 56 8))))))

(defun map-directories-up (function fd)
  "Call FUNCTION with the STAMP and the birth time (NIL where none is kept) of the
directory open as file descriptor (FD), then of each one above it up to the
root, as the system goes up by .. whatever they are called; its first true value
is returned. A FILE-SYSTEM-ERROR when one of them cannot be examined.
Complexity: one examination of each."
  (loop with below = nil
        for name = "" then (if (string= name "") ".." (concatenate 'string name "/.."))
        do (multiple-value-bind (buffer errno)
               (statx-fields fd name (if (string= name "") +at-empty-path+ 0) :mask #xfff)
             (unless buffer (fail "examine what is above" (or (fd-real-path fd) "a directory") errno))
             (let* ((stamp (statx-buffer-stamp buffer)) (key (cons (stamp-dev stamp) (stamp-ino stamp))))
               ;; the root is above itself
               (when (equal key below) (return nil))
               (setf below key)
               (let ((found (funcall function stamp (statx-birth-time buffer))))
                 (when found (return found)))))))

(defun path-times (path)
  "When the file at PATH (a link followed) was last modified, changed (its
contents, name, owner or permissions), accessed and born, as a plist of
:MODIFIED :CHANGED :ACCESSED :BORN, each in nanoseconds since 1970, :BORN NIL
where the file system keeps no birth time; NIL when it cannot be examined.
Asking changes none of them."
  (let ((buffer (statx-fields +at-fdcwd+ (native path) 0 :mask #xfff)))
    (when buffer
      (list :modified (statx-time buffer 112) :changed (statx-time buffer 96) :accessed (statx-time buffer 64)
            :born (statx-birth-time buffer)))))

(defun statx-birth-time (buffer)
  "The birth time in BUFFER, the octets statx filled, in nanoseconds since
1970; NIL where the file system keeps none."
  ;; STATX_BTIME in the mask the system filled
  (and (logtest (octets-integer buffer 0 4) #x800) (statx-time buffer 80)))

(defun fd-birth-time (fd)
  "When the file open as file descriptor (FD) was made, in nanoseconds since
1970; NIL where the file system keeps no birth time, or it cannot be examined."
  (let ((buffer (statx-fields fd "" +at-empty-path+ :mask #x800))) ; STATX_BTIME
    (and buffer (statx-birth-time buffer))))

(defun statx-octets (dirfd octets flags)
  "The STAMP statx reports for the entry whose name is OCTETS in the directory
open as DIRFD, with FLAGS (+AT-SYMLINK-NOFOLLOW+ not following a symbolic link), and as more
values the octets it takes on the disk and the device numbers it stands for,
\(MAJOR . MINOR), which mean something for a device only; when it cannot be
examined NIL three times and the errno."
  (multiple-value-bind (buffer errno) (statx-fields dirfd octets flags)
    (if buffer
        (values (statx-buffer-stamp buffer) (* 512 (octets-integer buffer 48 8))
                (cons (octets-integer buffer 128 4) (octets-integer buffer 132 4)))
        (values nil nil nil errno))))

(defun openat-octets (dirfd octets flags &optional (mode 0))
  "A descriptor for the entry whose name is OCTETS in the directory open as
DIRFD, opened with FLAGS (made with MODE when they make it); NIL and the errno
when it cannot be opened."
  (let ((name (terminated-octets octets)))
    (with-octets-sap (path name)
      (let ((fd (%openat dirfd path flags mode)))
        (if (minusp fd) (values nil (sb-alien:get-errno)) fd)))))

(defun map-directory-fd (function fd path)
  "Call FUNCTION with the name, as octets, of each entry of the directory open
as file descriptor (FD), . and .. among them, in the order the system gives
them, read from its start; FD stays open. A FILE-SYSTEM-ERROR, PATH named,
when it cannot be read."
  (let* ((copy (duplicate-fd fd))
         (dir (%fdopendir copy)))
    (when (null-pointer-p dir)
      (let ((errno (sb-alien:get-errno)))
        (sb-posix:close copy)
        (fail "read" path errno)))
    (unwind-protect
         (progn
           (sb-posix:lseek copy 0 sb-posix:seek-set)
           ;; the end of the directory and a failure both give a null pointer: only a failure sets errno
           (loop for entry = (progn (sb-alien:set-errno 0) (%readdir dir))
                 until (null-pointer-p entry)
                 ;; the name stands at octet 19 of the record, after its inode, offset, length and type
                 do (funcall function (sap-octets (sb-sys:sap+ entry 19)))
                 finally (let ((errno (sb-alien:get-errno)))
                           (unless (zerop errno) (fail "read" path errno)))))
      ;; closes COPY too
      (%closedir dir))))

(defun link-octets (dirfd octets)
  "What the symbolic link whose name is OCTETS in the directory open as DIRFD
holds, as octets; NIL when it cannot be read."
  (let ((name (terminated-octets octets))
        (out (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)))
    (with-octets-sap (path name)
      (with-octets-sap (sap out)
        (let ((n (%readlinkat dirfd path sap 4096)))
          (and (>= n 0) (subseq out 0 n)))))))

(defun entry-label (dirfd octets)
  "What ls -l marks after the permissions of the entry whose name is OCTETS in
the directory open as DIRFD, a symbolic link not followed: #\\+ when it has an
access control list beyond its permissions, #\\. when it has a security
context (SELinux) and no such list, NIL for neither."
  (let ((path (concatenate '(vector (unsigned-byte 8))
                           (sb-ext:string-to-octets (format nil "/proc/self/fd/~d/" dirfd) :external-format :latin-1)
                           octets #(0))))
    (flet ((has-p (attribute)
             (let ((name (sb-ext:string-to-octets attribute :external-format :latin-1 :null-terminate t)))
               (with-octets-sap (sap path)
                 (with-octets-sap (key name)
                   (>= (%lgetxattr sap key (sb-sys:int-sap 0) 0)
                       0))))))
      (cond ((or (has-p "system.posix_acl_access") (has-p "system.posix_acl_default")) #\+)
            ((has-p "security.selinux") #\.)))))

(defun path-stamp (path &key (follow t) (failure :signal))
  "The STAMP of the file at PATH, following a symlink unless FOLLOW is NIL (a
slash at its end, which leads through a link, then disregarded); NIL when
there is no such file. Other failures, as no leave to look there or an error
reading the disk, signal a FILE-SYSTEM-ERROR; with FAILURE NIL they give NIL
as well, for a caller to whom a file it cannot examine is as good as none,
and are noted in the debug log while debug mode (\\[debug-mode]) is on."
  (if failure
      (examined-stamp path follow)
      (values (tuatara.runtime:ignoring-errors-reported ("examining ~a" path)
                (examined-stamp path follow)))))

(defun examined-stamp (path follow)
  "The STAMP of the file at PATH, as PATH-STAMP gives it with FOLLOW: NIL when
there is no such file, a FILE-SYSTEM-ERROR for any other failure."
  (multiple-value-bind (buffer errno)
      (let* ((name (native path))
             ;; not following, the slashes at the end are passed over, the name not copied
             (end (if (or follow (<= (length name) 1))
                      (length name)
                      (max 1 (1+ (or (position-if-not (lambda (c) (char= c #\/)) name :from-end t) -1))))))
        (statx-fields +at-fdcwd+ name (if follow 0 +at-symlink-nofollow+) :end end))
    (cond (buffer (statx-buffer-stamp buffer))
          ((errno-missing-p errno) nil)
          (t (fail "examine" path errno)))))

(defun stamp-stands-p (path stamp &key change)
  "True when what STAMP was taken of is still at PATH, a link there not followed: the
same file, of the same kind; with CHANGE, nothing about it changed either, a
directory's entries included, as far as its change time (ctime) tells. With STAMP
NIL, true when nothing is at PATH. NIL when that cannot be told."
  (let ((now (handler-case (path-stamp path :follow nil) (file-system-error () :failed))))
    (cond ((eq now :failed) nil)
          ((or (null now) (null stamp)) (eq now stamp))
          (t (and (same-stamped-file-p now stamp)
                  (eq (stamp-kind now) (stamp-kind stamp))
                  (or (not change) (= (stamp-ctime now) (stamp-ctime stamp))))))))

(defun path-kind (path &key (follow t))
  "What is at PATH, as STAMP-KIND names it (:REGULAR, :DIRECTORY and the
rest), a symbolic link followed unless FOLLOW is NIL; NIL when nothing is
there or it cannot be examined."
  (let ((stamp (path-stamp path :follow follow :failure nil)))
    (and stamp (stamp-kind stamp))))

(defun path-size (path &optional (default 0))
  "The size in octets of the file at PATH, or DEFAULT when there is no such
file or it cannot be examined."
  (let ((stamp (path-stamp path :failure nil)))
    (if stamp (stamp-size stamp) default)))

(defun fd-stamp (fd path)
  "The STAMP of the file open as file descriptor (FD) (PATH for messages)."
  (multiple-value-bind (stamp errno) (statx-stamp fd "" +at-empty-path+)
    (or stamp (fail "examine" path errno))))

(defun fd-on-path-p (fd path)
  "True when the file descriptor (FD) is open on the file at PATH, however
the names that lead to each run (links followed, as from a home directory
reached through one); NIL when either cannot be examined."
  (let ((open (statx-stamp fd "" +at-empty-path+))
        (named (path-stamp path :failure nil)))
    (and open named (same-stamped-file-p open named))))

(defun fd-size (fd &optional default)
  "The size in octets of the file open as file descriptor (FD), or DEFAULT
when it cannot be examined."
  (let ((stamp (statx-stamp fd "" +at-empty-path+)))
    (if stamp (stamp-size stamp) default)))

(defun fd-kind (fd)
  "What the file open as file descriptor (FD) is, as STAMP-KIND names it
\(:REGULAR, :DIRECTORY and the rest), and its STAMP as a second value; NIL
when it cannot be examined."
  (let ((stamp (statx-stamp fd "" +at-empty-path+)))
    (and stamp (values (stamp-kind stamp) stamp))))

;;; statfs and statvfs: which file system, and how much room

(defconstant +btrfs-magic+ #x9123683e "The magic number of btrfs.")
(defconstant +xfs-magic+ #x58465342 "The magic number of XFS.")
(defconstant +bcachefs-magic+ #xca451a4e "The magic number of bcachefs.")
(defconstant +zfs-magic+ #x2fc12fc1 "The magic number of ZFS.")
(defconstant +f2fs-magic+ #xf2f52010 "The magic number of F2FS.")

(defparameter *pseudo-file-systems*
  '((#x9fa0 "proc") (#x62656572 "sysfs") (#x64626720 "debugfs") (#x74726163 "tracefs") (#x73636673 "securityfs")
    (#x27e0eb "cgroup") (#x63677270 "cgroup2") (#x62656570 "configfs") (#xde5e81e4 "efivarfs") (#x1cd1 "devpts")
    (#xcafe4a11 "bpf") (#x6165676c "pstore") (#x42494e4d "binfmt_misc") (#x19800202 "mqueue") (#x6e736673 "nsfs"))
  "File systems whose files the kernel makes up as they are read, each (MAGIC
NAME ...), its magic number and the names the mount table gives it: proc,
sysfs, debugfs, tracefs, securityfs, cgroup, cgroup2, configfs, efivarfs,
devpts, bpf, pstore, binfmt_misc, mqueue, nsfs. Their sizes are not to be
trusted, they cannot be mapped, and they are written in place.")

(defparameter *remote-file-systems*
  '((#x6969 "nfs" "nfs4") (#xfe534d42 "smb3") (#xff534d42 "cifs") (#x517b "smbfs") (#x01021997 "9p")
    (#x00c36400 "ceph") (#x5346414f "afs") (#x73757245 "coda") (#x65735546 "fuse" "fuseblk") (#x01161970 "gfs2")
    (#x7461636f "ocfs2") (#x47504653 "gpfs") (#x0bd00bd0 "lustre") (#x19830326 "fhgfs" "beegfs")
    (#x6b414653 "afs") (#x0187 "autofs"))
  "File systems where another machine or a user-space process serves the
files, each (MAGIC NAME ...), its magic number and the names the mount table
gives it: NFS, SMB2, CIFS, SMB, 9p, Ceph, AFS, Coda, FUSE (sshfs, rclone and
the rest), GFS2, OCFS2, GPFS, Lustre, fhgfs, kAFS, and autofs, which mounts
one of them when a path in it is first looked at. A mapping of their files
is only as dependable as the server, so a large one is copied to the cache
directory in the background, and its snapshots never go beside it.")

(defparameter *block-sharing-file-systems*
  (list +btrfs-magic+ +xfs-magic+ +bcachefs-magic+ +zfs-magic+)
  "Magic numbers of file systems that can share blocks between files: btrfs,
XFS, bcachefs and ZFS. Where one really does (SHARES-BLOCKS-P), a copy can
take no time and no space, so scratch files go beside the file they serve,
for a save to share their blocks.")

(defun fd-file-system (fd)
  "The magic number of the file system holding the file open as file
descriptor (FD), or NIL."
  (let ((buffer (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)))
    (with-octets-sap (sap buffer)
      (when (zerop (%fstatfs fd sap))
        (octets-integer buffer 0 8)))))

(defun path-file-system (path &key (follow t))
  "The magic number of the file system holding PATH, a symbolic link followed
unless FOLLOW is NIL, or NIL when it cannot be examined. Only a name for it is
opened (O_PATH): a named pipe or a device there is not woken."
  (let ((fd (tuatara.runtime:ignoring-errors-reported ("examining the file system of ~a" path)
              (handler-case (sb-posix:open (native path) (logior +o-path+ +o-cloexec+ (if follow 0 +o-nofollow+)))
                (sb-posix:syscall-error () nil)))))
    (and fd (unwind-protect (fd-file-system fd) (sb-posix:close fd)))))

(defun file-system-class (magic)
  "How files on the file system with MAGIC are handled: :PSEUDO, :REMOTE or :LOCAL."
  (cond ((null magic) :local)
        ((assoc magic *pseudo-file-systems*) :pseudo)
        ((assoc magic *remote-file-systems*) :remote)
        (t :local)))

(defun mount-type-class (type)
  "How files on a file system of TYPE are handled, TYPE as the mount table
names it (ext4, nfs4, fuse.sshfs, the part after a dot left out): :PSEUDO,
:REMOTE or :LOCAL, as FILE-SYSTEM-CLASS says for its magic number."
  (let ((name (subseq type 0 (or (position #\. type) (length type)))))
    (flet ((named-p (systems)
             (some (lambda (system) (member name (rest system) :test #'string=)) systems)))
      (cond ((named-p *pseudo-file-systems*) :pseudo)
            ((named-p *remote-file-systems*) :remote)
            (t :local)))))

(defun mount-class-at (path mounts)
  "The class of the file system holding PATH, a native name from the root
with no . or .. in it, among MOUNTS, each (PLACE . CLASS) in the order they
were mounted: that of the last mounted at the longest PLACE PATH is at or
within; :LOCAL when there is none. Nothing on disk is looked at."
  (let ((best :local) (longest -1) (end (length path)))
    (loop for (place . class) in mounts
          for n = (length place)
          when (and (>= n longest)
                    (or (string= place "/")
                        (and (<= n end) (string= place path :end2 n)
                             (or (= n end) (char= (char path n) #\/)))))
            do (setf best class longest n))
    best))

(defun path-class-from-mounts (path mounts)
  "The class of the file system holding the file at PATH, :PSEUDO, :REMOTE
or :LOCAL as FILE-SYSTEM-CLASS has it, every symbolic link on the way
followed, told from MOUNTS, the drives mounted, each (PLACE . CLASS) in the
order they were mounted (MOUNT-CLASS-AT), without waiting on a remote file
system: each part of PATH is looked at only when it lies on a local one, and
a path reaching a remote one is :REMOTE without anything there looked at. A
part not there ends the walk with the class of where it would be.
Complexity: a look at each part of PATH and of the links it leads through,
each against every mount."
  (let* ((name (native path))
         (rest (uiop:split-string name :separator "/"))
         (resolved "")
         (links 0))
    (unless (uiop:string-prefix-p "/" name)
      (setf rest (append (uiop:split-string (sb-posix:getcwd) :separator "/") rest)))
    (loop
      (when (null rest)
        (return (mount-class-at (if (string= resolved "") "/" resolved) mounts)))
      (let ((part (pop rest)))
        (cond ((or (string= part "") (string= part ".")))
              ((string= part "..")
               (setf resolved (subseq resolved 0 (or (position #\/ resolved :from-end t) 0))))
              (t
               (let* ((candidate (concatenate 'string resolved "/" part))
                      (class (mount-class-at candidate mounts))
                      (stamp (and (not (eq class :remote)) (path-stamp candidate :follow nil :failure nil))))
                 (cond ((null stamp) (return class))
                       ((eq (stamp-kind stamp) :symlink)
                        (let ((target (and (< (incf links) 40) (symlink-target candidate))))
                          (unless target (return class))
                          (when (uiop:string-prefix-p "/" target) (setf resolved ""))
                          (setf rest (append (uiop:split-string target :separator "/") rest))))
                       (t (setf resolved candidate))))))))))

(defun statvfs-fields (place &rest offsets)
  "The fields of what statvfs says of the file system holding PLACE, a path or
the file descriptor (FD) of an open file, each of 8 octets at one of OFFSETS
into its structure, as a list; NIL when the system does not say."
  (let ((buffer (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0)))
    (with-octets-sap (sap buffer)
      (when (zerop (if (integerp place) (%fstatvfs place sap) (%statvfs (native place) sap)))
        (mapcar (lambda (offset) (octets-integer buffer offset 8)) offsets)))))

(defun read-only-mount-p (fd)
  "True when the file open as file descriptor (FD) is on a file system mounted
read-only (a CD, a squashfs image, a read-only mount), where its content
cannot change through that mount."
  (let ((flags (first (statvfs-fields fd 72))))          ; f_flag
    (and flags (logbitp 0 flags))))                      ; ST_RDONLY

(defconstant +f-setlease+ 1024 "fcntl's F_SETLEASE.")
(defconstant +f-getlease+ 1025 "fcntl's F_GETLEASE.")

(defvar *lease-break-pipe* nil
  "A wake pipe (MAKE-WAKE-PIPE) woken whenever the system says a program waits
on a lease, so that a thread can wait on it rather than ask again and again;
made with the first lease taken.")

(defvar *lease-break-pipe-lock* (sb-thread:make-mutex :name "tuatara lease break pipe")
  "Held while *LEASE-BREAK-PIPE* is made, so that threads taking their first
leases at once make one pipe between them.")

(defun take-read-lease (fd)
  "Ask for a read lease on the file open as file descriptor (FD): then a
program that opens the file for writing, or truncates it, waits until the
lease is given up (or the system's lease-break time runs out), and
*LEASE-BREAK-PIPE* is woken. True when granted; not granted for files
another user owns, files open for writing now, and file systems without
leases."
  (unless *lease-break-pipe*
    (sb-thread:with-mutex (*lease-break-pipe-lock*)
      (unless *lease-break-pipe*
        (let ((pipe (make-wake-pipe)))
          ;; the signal the system sends a lease holder would end the process unhandled: handled before any
          ;; thread sees the pipe and takes a lease, by waking the pipe in place then
          (sb-sys:enable-interrupt sb-unix:sigio (lambda (signal info context)
                                                   (declare (ignore signal info context))
                                                   (let ((pipe *lease-break-pipe*))
                                                     (when pipe (wake pipe)))))
          (setf *lease-break-pipe* pipe)))))
  (zerop (%fcntl fd +f-setlease+ 0)))                ; F_RDLCK

(defun lease-breaking-p (fd)
  "True when a program waits to write the file open as file descriptor (FD),
on which a read lease was taken, or when FD holds no lease any more (it was
broken and its time ran out)."
  (= (%fcntl fd +f-getlease+ 0) 2))                  ; F_UNLCK: the lease is to go

(defun release-lease (fd)
  "Give up the lease on the file open as file descriptor (FD), letting a
waiting writer go on."
  (%fcntl fd +f-setlease+ 2)
  nil)

(defun free-octets (path)
  "Octets an unprivileged user may still write on the file system holding PATH,
or NIL when the system does not say."
  (let ((fields (statvfs-fields path 32 8)))            ; f_bavail, f_frsize
    (and fields (* (first fields) (second fields)))))

(defun available-memory (&optional (meminfo "/proc/meminfo"))
  "The octets of memory the system says can be had now without swapping
\(MemAvailable in MEMINFO, /proc/meminfo unless given), or NIL when it does
not say, or says it without a number."
  (with-open-file (in meminfo :if-does-not-exist nil)
    (and in (loop for line = (read-line in nil)
                  while line
                  when (uiop:string-prefix-p "MemAvailable:" line)
                    return (let ((kibibytes (parse-integer line :start 13 :junk-allowed t)))
                             (and kibibytes (* 1024 kibibytes)))))))

(defun free-inodes (path)
  "How many more files an unprivileged user may make on the file system
holding PATH, and as a second value how many it holds in all; NIL when the
system does not say, or the file system keeps no such count (btrfs)."
  (destructuring-bind (&optional free total) (statvfs-fields path 56 40)   ; f_favail, f_files
    (and total (plusp total) (values free total))))

;;; Copies the file system or the kernel makes

(defun clone-fd (source dest)
  "Make the open file DEST share every block of the open file SOURCE (the
FICLONE ioctl): a copy that takes no time and no space until either changes.
True on success; NIL where the file system cannot (most cannot), for the
caller to copy instead."
  (zerop (%ioctl-with-int dest #x40049409 source)))

(defun copy-fd-range (source offset dest length &key (path "a file"))
  "Copy LENGTH octets of the open file SOURCE from OFFSET to the current offset
of the open file DEST with copy_file_range, which lets the kernel, or a network
file server, copy without passing the octets through the editor, and share
blocks where it can. Returns how many it copied: LENGTH, or fewer when the
kernel cannot copy these files (the caller then copies the rest itself, DEST's
offset being after what was copied). Other failures signal, naming PATH."
  (let ((cell (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)) (done 0))
    (with-octets-sap (sap cell)
      (setf (sb-sys:sap-ref-64 sap 0) offset)
      (loop while (< done length)
            do (let ((copied (%copy-file-range source sap dest (sb-sys:int-sap 0) (- length done) 0)))
                 (cond ((plusp copied) (incf done copied))
                       ((zerop copied) (error 'file-system-error :operation "copy from" :path path
                                                                 :reason
                                                                 "it ended early; it changed while being copied"))
                       ((= (sb-alien:get-errno) sb-posix:eintr))
                       ((member (sb-alien:get-errno)
                                (list sb-posix:exdev sb-posix:einval sb-posix:enosys sb-posix:eopnotsupp
                                      sb-posix:ebadf sb-posix:eperm))
                        (return))
                       (t (fail "copy" path))))))
    done))

(defvar *stoppable-writing* nil
  "While what is written goes to a program (CALL-WITH-STOPPABLE-WRITING), the
file descriptor (FD) it is written to and a function of no arguments, true
once no more of it is to be written, as (FD . STOPPED-P); else NIL.")

(defun call-with-stoppable-writing (fd stopped-p function)
  "Call FUNCTION, which writes to the file descriptor (FD) FD, the writing end
of a pipe, with WRITE-OCTETS and the like, and return what it returns. Once
STOPPED-P, a function of no arguments, returns true, its next write, or one
waiting for the pipe to take more, signals FILE-SYSTEM-ERROR within a tenth of
a second, though a program still holds the pipe and reads nothing. What
FUNCTION writes elsewhere, to a file say, is not stopped. FD never waits from
then on (O_NONBLOCK)."
  (sb-posix:fcntl fd sb-posix:f-setfl (logior (sb-posix:fcntl fd sb-posix:f-getfl) sb-posix:o-nonblock))
  (let ((*stoppable-writing* (cons fd stopped-p)))
    (funcall function)))

(defun write-sap (fd sap length &key (path "a file") at)
  "Write LENGTH octets at SAP to the file open as file descriptor (FD) at its
current offset, or at offset AT when given (pwrite(2), the descriptor's own
offset left alone), all of them, again where the system wrote fewer or was
interrupted. A FILE-SYSTEM-ERROR once the writing is to stop
\(CALL-WITH-STOPPABLE-WRITING)."
  (let ((done 0)
        (stopped-p (and (eql fd (car *stoppable-writing*)) (cdr *stoppable-writing*))))
    (loop while (< done length)
          do (when (and stopped-p (funcall stopped-p))
               (error 'file-system-error :operation "write" :path path :reason "it was stopped"))
             (let ((written (if at
                                (%pwrite fd (sb-sys:sap+ sap done) (- length done) (+ at done))
                                (%write fd (sb-sys:sap+ sap done) (- length done)))))
               (cond ((plusp written) (incf done written))
                     ((= (sb-alien:get-errno) sb-posix:eintr))
                     ((and stopped-p (= (sb-alien:get-errno) sb-posix:eagain))
                      (wait-to-write fd))
                     (t (fail "write" path)))))))

(defun write-octets (fd octets &key (start 0) (end (length octets)) (path "a file") at)
  "Write OCTETS from START below END to the file open as file descriptor (FD)
at its current offset, or, with AT, at that offset with pwrite(2), which
leaves the descriptor's own offset alone. All of them are written, again where
the system wrote fewer or was interrupted. Signals FILE-SYSTEM-ERROR, naming
PATH, when the system refuses, as when a program reading from a pipe has
ended."
  (with-octets-sap (sap octets)
    (write-sap fd (sb-sys:sap+ sap start) (- end start) :path path :at at)))

(defun truncate-fd (fd length &key (path "a file"))
  "Cut the file open as file descriptor (FD) to its first LENGTH octets
\(ftruncate(2)) and move the descriptor's offset there, so that the next
WRITE-OCTETS without AT goes on from LENGTH: to take back what was written
past a point. A LENGTH past the file's end makes it that long, the octets
added reading as zeros. Signals FILE-SYSTEM-ERROR, naming PATH, when the
system refuses. Complexity: two system calls."
  (handler-case (progn (sb-posix:ftruncate fd length)
                       (sb-posix:lseek fd length sb-posix:seek-set))
    (sb-posix:syscall-error (condition)
      (fail "truncate" path (sb-posix:syscall-errno condition))))
  length)

;;; Terminals' sizes

(defun window-size-ioctl (fd request sap)
  "Ask the terminal open as file descriptor (FD) for its size, or tell it, by
REQUEST (TIOCGWINSZ or TIOCSWINSZ) with the four 16-bit numbers at SAP:
rows, columns, width and height in pixels. True when it worked."
  (zerop (%ioctl fd request sap)))

(defun terminal-window-size (fd)
  "The size of the terminal open as file descriptor (FD), as four values: its
rows and columns, and its width and height in pixels, 0 when it does not
say; NIL when FD is not a terminal."
  (with-foreign-memory (sap 8 :zero t)
    (when (window-size-ioctl fd #x5413 sap)
      (values (sb-sys:sap-ref-16 sap 0)
              (sb-sys:sap-ref-16 sap 2)
              (sb-sys:sap-ref-16 sap 4)
              (sb-sys:sap-ref-16 sap 6)))))

(defun set-terminal-window-size (fd rows columns width height)
  "Tell the terminal open as file descriptor (FD) its size, which the program
on it reads: ROWS and COLUMNS, and WIDTH and HEIGHT in pixels (0 when not
known), each at most 65535."
  (with-foreign-memory (sap 8)
    (setf (sb-sys:sap-ref-16 sap 0) (min 65535 rows) (sb-sys:sap-ref-16 sap 2) (min 65535 columns)
          (sb-sys:sap-ref-16 sap 4) (min 65535 width) (sb-sys:sap-ref-16 sap 6) (min 65535 height))
    (window-size-ioctl fd #x5414 sap)))

;;; Writing a file through a buffer

(define-record (writer (:constructor make-writer
                            (fd &optional (size 1048576)
                             &aux (buffer (make-array size :element-type '(unsigned-byte 8)))))
                          (:copier nil))
  "Octets written to the file open as file descriptor (FD) a megabyte at a
time, or as many as its BUFFER was made to hold: FILL of them held in BUFFER,
WRITTEN already in the file."
  (fd -1 :type fixnum :documentation "The open file a WRITER writes to, a descriptor.")
  (buffer (make-array 1048576 :element-type '(unsigned-byte 8)) :type tuatara.text:octets
          :documentation "The octets of a WRITER held until they are written, a vector of a megabyte unless made
smaller.")
  (fill 0 :type fixnum :documentation "How many octets of a WRITER's buffer are held.")
  (written 0 :type fixnum :documentation "How many octets of a WRITER are already in the file."))

(setf (documentation 'make-writer 'function) "A writer to the open file FD, holding SIZE octets, a megabyte unless
given, before it writes them.")

(defun writer-flush (writer)
  "Write what WRITER holds to its file."
  (when (plusp (writer-fill writer))
    (write-octets (writer-fd writer) (writer-buffer writer) :end (writer-fill writer) :path "a scratch file")
    (incf (writer-written writer) (writer-fill writer))
    (setf (writer-fill writer) 0)))

(defun writer-length (writer)
  "How many octets have gone through WRITER, held or written."
  (+ (writer-written writer) (writer-fill writer)))

(declaim (inline writer-room))
(defun writer-room (writer wanted)
  "Take room for up to WANTED more octets in WRITER's buffer, written out first
when it is full: return where in the buffer they go and how many fit."
  (declare (type fixnum wanted))
  (when (= (writer-fill writer) (length (writer-buffer writer))) (writer-flush writer))
  (let* ((at (writer-fill writer))
         (n (min wanted (- (length (writer-buffer writer)) at))))
    (setf (writer-fill writer) (+ at n))
    (values at n)))

(defun writer-octets (writer octets &optional (start 0) (end (length octets)))
  "Write OCTETS from START below END through WRITER."
  (declare (type tuatara.text:octets octets) (type fixnum start end))
  (loop while (< start end)
        do (multiple-value-bind (at n) (writer-room writer (- end start))
             (replace (writer-buffer writer) octets :start1 at :start2 start :end2 (+ start n))
             (incf start n))))

(defun writer-sap (writer sap start end)
  "Write the memory at SAP from START below END through WRITER."
  (declare (type sb-sys:system-area-pointer sap) (type fixnum start end))
  (loop while (< start end)
        do (multiple-value-bind (at n) (writer-room writer (- end start))
             (with-octets-sap (to (writer-buffer writer))
               (sb-kernel:system-area-ub8-copy sap start to at n))
             (incf start n))))

(defun writer-rope (writer rope start end)
  "Write the text of ROPE from START below END through WRITER."
  (declare (type fixnum start end))
  (loop while (< start end)
        do (multiple-value-bind (at n) (writer-room writer (- end start))
             (tuatara.text:rope-copy-into rope start (+ start n) (writer-buffer writer) at)
             (incf start n))))

(defun writer-spaces (writer count)
  "Write COUNT spaces through WRITER."
  (declare (type fixnum count))
  (loop while (plusp count)
        do (multiple-value-bind (at n) (writer-room writer count)
             (fill (writer-buffer writer) 32 :start at :end (+ at n))
             (decf count n))))

(defun read-fd-into (fd octets &key (start 0) (end (length octets)) (path "a file"))
  "Read what the file or pipe open as file descriptor (FD) has, as much as
fits, into OCTETS from START below END, read again when a signal broke in:
how many octets came, 0 at its end. A FILE-SYSTEM-ERROR, naming PATH, when
it cannot be read."
  (loop (let ((got (with-octets-sap (sap octets)
                     (%read fd (sb-sys:sap+ sap start) (- end start)))))
          (cond ((>= got 0) (return got))
                ((/= (sb-alien:get-errno) sb-posix:eintr) (fail "read" path))))))

(defconstant +cancel-read-piece+ (* 1024 1024)
  "The most octets READ-FD-OCTETS reads at a time when it may be stopped.")

(defun read-fd-octets (fd &key (path "a file") (size-hint 65536) most cancel offset)
  "Every octet the file open as file descriptor (FD) gives until its end, as
an octet vector: for files whose size the system does not know or report
truly (/proc, /sys), and for files read into memory. With MOST, reading
stops once more than MOST octets have come, so that a file that never ends
cannot fill memory: a vector longer than MOST then says it was larger.
SIZE-HINT, the octets expected, sizes the vector read into, one more than
it so that the end is seen without growing it, and never more than MOST and
one; the vector returned is that one, cut to what came. With CANCEL, a cons
\(TUATARA.RUNTIME:CURRENT-JOB-CANCEL), it is read a mebibyte at a time, and
reading ends with TUATARA.RUNTIME:JOB-STOPPED once CANCEL's car has turned
true; a read that waits, as on a pipe nothing is written to, is not ended by
it. With OFFSET, reading begins at that octet of the file, the descriptor
moved there first; without it, where the descriptor is. Complexity: O(n) in
the octets read."
  (when offset (sb-posix:lseek fd offset sb-posix:seek-set))
  (let ((buffer (make-array (max 4096 (1+ (if most (min size-hint (1+ most)) size-hint)))
                            :element-type '(unsigned-byte 8)))
        (filled 0))
    (loop
      (when (and most (> filled most)) (return))
      (when (and cancel (car cancel)) (error 'tuatara.runtime:job-stopped))
      (when (= filled (length buffer))
        (let ((bigger (make-array (* 2 (length buffer)) :element-type '(unsigned-byte 8))))
          (replace bigger buffer)
          (setf buffer bigger)))
      (let ((got (read-fd-into fd buffer :start filled :path path
                                         :end (if cancel
                                                  (min (length buffer) (+ filled +cancel-read-piece+))
                                                  (length buffer)))))
        (if (zerop got) (return) (incf filled got))))
    (if (= filled (length buffer)) buffer (sb-kernel:%shrink-vector buffer filled))))

(define-record (octet-pieces (:constructor make-octet-pieces ()) (:copier nil))
  "Octets gathered a piece at a time (ADD-OCTET-PIECE, GATHER-OCTETS), joined
into one vector once all have come (JOINED-OCTETS): SIZE octets in all, PIECES
each (VECTOR . N), the first N octets of VECTOR, the latest first, and ROOM,
how many more the latest vector takes."
  (size 0 :type fixnum :documentation "How many octets an OCTET-PIECES holds in all.")
  (pieces '() :type list :documentation "The pieces of an OCTET-PIECES, each (VECTOR . N), the latest first.")
  (room 0 :type fixnum :documentation "How many more octets the latest vector of an OCTET-PIECES takes."))

(setf (documentation 'make-octet-pieces 'function) "A new OCTET-PIECES, holding no octets yet.")

(defun add-octet-piece (pieces octets &optional (n (length octets)))
  "Add the first N octets of OCTETS to PIECES (OCTET-PIECES), OCTETS itself
kept, not copied: it is not to be changed after. Returns PIECES."
  (push (cons octets n) (octet-pieces-pieces pieces))
  (incf (octet-pieces-size pieces) n)
  (setf (octet-pieces-room pieces) 0)
  pieces)

(defconstant +gathered-block+ 65536
  "The octets a vector GATHER-OCTETS makes holds, once that many have come.")

(defun gather-octets (pieces octets n)
  "Copy the first N octets of OCTETS to the end of PIECES (OCTET-PIECES), so
that OCTETS may be filled again. They fill what room the latest vector has
before another is made, as large as all before it up to +GATHERED-BLOCK+, so
that octets that come a few at a time take at most about twice their number.
Returns PIECES. Complexity: O(N)."
  (let ((into (min n (octet-pieces-room pieces))))
    (when (plusp into)
      (let ((latest (first (octet-pieces-pieces pieces))))
        (replace (car latest) octets :start1 (cdr latest) :end2 into)
        (incf (cdr latest) into)
        (incf (octet-pieces-size pieces) into)
        (decf (octet-pieces-room pieces) into)))
    (when (< into n)
      (let* ((rest (- n into))
             (block (make-array (max rest (min +gathered-block+ (octet-pieces-size pieces)))
                                :element-type '(unsigned-byte 8))))
        (replace block octets :start2 into :end2 n)
        (add-octet-piece pieces block rest)
        (setf (octet-pieces-room pieces) (- (length block) rest)))))
  pieces)

(defun joined-octets (pieces)
  "Every octet of PIECES (OCTET-PIECES), in the order they were added, as one
new vector."
  (let* ((size (octet-pieces-size pieces))
         (all (make-array size :element-type '(unsigned-byte 8)))
         (at size))
    (loop for (piece . n) in (octet-pieces-pieces pieces)
          do (decf at n)
             (replace all piece :start1 at :end2 n))
    all))

(defun wipe-octet-pieces (pieces)
  "Fill every vector of PIECES (OCTET-PIECES) with zeros, so that what they
held is left only where it was joined."
  (loop for (piece) in (octet-pieces-pieces pieces) do (fill piece 0))
  pieces)

(defun read-fd-at (fd octets offset &key (start 0) (end (length octets)) (path "a file"))
  "Read into OCTETS from START below END the octets of the file open as file
descriptor (FD) from OFFSET, with pread, which leaves the descriptor's own
offset alone; return how many were read, fewer only where the file ends."
  (let ((filled 0) (wanted (- end start)))
    (with-octets-sap (sap octets)
      (loop while (< filled wanted)
            do (let ((got (%pread fd (sb-sys:sap+ sap (+ start filled)) (- wanted filled) (+ offset filled))))
                 (cond ((plusp got) (incf filled got))
                       ((zerop got) (return))
                       ((= (sb-alien:get-errno) sb-posix:eintr))
                       (t (fail "read" path))))))
    filled))

(defun read-fd-exactly (fd count offset)
  "COUNT octets of the file open as file descriptor (FD) from OFFSET, read
with pread (READ-FD-AT); NIL when the file ends before them or cannot be
read."
  (let ((octets (make-array count :element-type '(unsigned-byte 8))))
    (and (= count (or (tuatara.runtime:ignoring-errors-reported ("reading ~d octets at ~d" count offset)
                        (read-fd-at fd octets offset))
                      0))
         octets)))

(defun advise-will-need (fd offset length)
  "Tell the system that LENGTH octets of the file open as file descriptor (FD)
from OFFSET will be read soon, so that it starts reading them from the disk
while the octets before are worked on. Changes nothing; a system that takes
no advice is fine."
  (tuatara.text:file-advise fd offset length 3))  ; POSIX_FADV_WILLNEED

(defvar *write-out-window* (* 256 1024 1024)
  "Octets a save or a copy hands the system before it has them written out to
the device and waits for the ones before: at most twice this is left in
memory not yet on disk, and so its progress can be that far ahead of the
device. Smaller windows write slower: a file system that compresses what it
writes (btrfs with compress) writes 32 MB windows at about half the speed of
256 MB ones.")

(defvar *copy-piece* (* 16 1024 1024)
  "Octets a save or a copy hands the kernel to copy at once: small enough that
a stop, and how far it has got, are looked at often on a slow disk.")

(define-record (write-out (:constructor make-write-out (fd start &key (wait t) &aux (written start) (going start)))
                         (:copier nil))
  "The octets written to the file open as file descriptor (FD) from START on,
sent out to the device a window at a time (WRITE-OUT-STEP): below WRITTEN
on the device and out of memory, below GOING on their way there; CAN-SEND
false on a file system that cannot be asked. With WAIT false, nothing waits
for the device: what has gone out is let go of from memory as it is there,
the rest sent out."
  (fd -1 :type fixnum :read-only t :documentation "The descriptor a WRITE-OUT writes.")
  (wait t :read-only t :documentation "True when a WRITE-OUT waits for the device.")
  (written 0 :type fixnum :documentation "Below this offset a WRITE-OUT's octets are on the device.")
  (going 0 :type fixnum :documentation "Below this offset a WRITE-OUT's octets are on their way out.")
  (can-send t :documentation "False once a WRITE-OUT's file system cannot be asked to write out."))

(defun write-out-step (out done)
  "With the file of OUT written below offset DONE: once a window
\(*WRITE-OUT-WINDOW*) more than went out last is written, send it out to the
device, wait for the window before it to be there, and have the system let
go of that from memory. So a slow device holds a long write back as it goes
and memory does not fill with what waits for it. Returns the offset below
which the octets are on the device, or DONE on a file system that cannot be
asked (its flush at the end then does it all)."
  (let ((fd (write-out-fd out)) (going (write-out-going out)) (written (write-out-written out)))
    (when (and (write-out-can-send out) (>= (- done going) *write-out-window*))
      (if (sync-range fd going (- done going))
          (progn
            (if (write-out-wait out)
                (when (sync-range fd written (- going written) :wait t)
                  (drop-cached fd written (- going written))
                  (setf (write-out-written out) going))
                ;; what is on the device leaves memory now, the rest as it gets there
                (progn (drop-cached fd written (- going written))
                       (setf (write-out-written out) going)))
            (setf (write-out-going out) done))
          (setf (write-out-can-send out) nil)))
    (if (write-out-can-send out) (write-out-written out) done)))

(defun copy-fd-contents (source dest length &key (path "a file") cancel progress (from 0) (wait t))
  "Copy LENGTH octets of the open file SOURCE, its first or those from FROM
on, to the open file DEST at its current offset: by the kernel
\(COPY-FD-RANGE) where it can, else read and written here in pieces, read at
explicit offsets so that a descriptor shared with others is not moved. A
large file is read through once (TUATARA.TEXT:BEGIN-FILE-READ-PASS) and its
copy written out as it goes (WRITE-OUT-STEP), so that the copy leaves in
memory what was there; with WAIT false, without waiting for the device as it
goes (MAKE-WRITE-OUT). CANCEL, a cons, stops it when its car turns true
\(returning NIL); PROGRESS, when given, is called with the octets done so
far. True when done."
  (let ((pass (tuatara.text:begin-file-read-pass source (+ from length) path)))
    (unwind-protect (copy-fd-pieces source dest length path cancel progress from pass wait)
      (tuatara.text:end-file-read-pass pass))))

(defun copy-fd-pieces (source dest length path cancel progress from pass wait)
  "Copy as COPY-FD-CONTENTS does, the stretches read noted in PASS, a
TUATARA.TEXT:FILE-READ-PASS or NIL, and written out as they go when PASS is
one, waiting for the device when WAIT is true."
  (let ((piece *copy-piece*) (done 0) (buffer nil)
        (out (and pass (make-write-out dest (sb-posix:lseek dest 0 sb-posix:seek-cur) :wait wait))))
    (loop while (< done length)
          do (when (and cancel (car cancel)) (return-from copy-fd-pieces nil))
             (tuatara.text:file-read-pass-note pass (+ from done) (+ from done (min piece (- length done))))
             (let* ((n (min piece (- length done)))
                    (at (+ done (copy-fd-range source (+ from done) dest n :path path))))
               (loop while (< at (+ done n))
                     do (unless buffer
                          (setf buffer (make-array (min n (* 4 1024 1024)) :element-type '(unsigned-byte 8))))
                        (let* ((want (min (length buffer) (- (+ done n) at)))
                               (got (read-fd-at source buffer (+ from at) :end want :path path)))
                          (when (< got want)
                            (error 'file-system-error :operation "copy" :path path
                                                      :reason "it ended early; it changed while being copied"))
                          (write-octets dest buffer :end got :path path)
                          (incf at got)
                          (when (and cancel (car cancel)) (return-from copy-fd-pieces nil))
                          (when progress (funcall progress at))))
               (incf done n)
               (when out (write-out-step out (sb-posix:lseek dest 0 sb-posix:seek-cur)))
               (when progress (funcall progress done))))
    t))

;;; Waiting: poll, wake pipes and inotify

(defconstant +pollin+ 1
  "The event poll gives a file descriptor (FD) with something to read.")

(defconstant +pollpri+ 2
  "The event poll gives a file descriptor (FD) with something out of the
ordinary to read: a file of the drives mounted when they change.")

(defconstant +pollout+ 4
  "The event poll gives a file descriptor (FD) that takes a write.")

(defconstant +pollerr+ 8
  "The event poll gives a file descriptor (FD) that failed, whatever was
asked: a file of the drives mounted that changed, with +POLLPRI+.")

(defun wait-for-fds (fds seconds)
  "Wait until one of the open files FDS (a list) has something to read, or
SECONDS pass (NIL: as long as it takes). Returns those that have, NIL when the
time ran out, or :INTERRUPTED when a signal came first (a terminal resized)."
  (let* ((count (length fds))
         (cells (make-array (* 8 (max 1 count)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (with-octets-sap (sap cells)
      ;; struct pollfd: int fd; short events; short revents
      (loop for fd in fds for at from 0 by 8
            do (setf (sb-sys:signed-sap-ref-32 sap at) fd
                     (sb-sys:sap-ref-16 sap (+ at 4)) +pollin+))
      (let ((ready (%poll sap count (if seconds (max 0 (min 2000000000 (ceiling (* seconds 1000)))) -1))))
        (cond ((plusp ready)
               (loop for fd in fds for at from 0 by 8
                     unless (zerop (sb-sys:sap-ref-16 sap (+ at 6))) collect fd))
              ((zerop ready) nil)
              ((= (sb-alien:get-errno) sb-posix:eintr) :interrupted)
              (t (fail "wait on" "open files")))))))

(defun new-pipe (flags)
  "Make a pipe with pipe2 and FLAGS (O_CLOEXEC to close both ends in programs
started, O_NONBLOCK for neither end to wait). Returns its reading and its
writing descriptor."
  (sb-alien:with-alien ((ends (array sb-alien:int 2)))
    (unless (zerop (%pipe2 (sb-alien:alien-sap ends) flags))
      (fail "make" "a pipe"))
    (values (sb-alien:deref ends 0) (sb-alien:deref ends 1))))

(defun make-wake-pipe ()
  "A pipe that wakes a thread waiting on it with WAIT-FOR-FDS from any other
thread (WAKE): a cons of its read end and its write end, neither blocking,
both closed in programs the editor starts."
  (multiple-value-call #'cons (new-pipe (logior sb-posix:o-nonblock +o-cloexec+))))

(defun wake (pipe)
  "Wake the thread waiting on PIPE (MAKE-WAKE-PIPE). Any thread may call it;
a pipe already full is awake enough. Nothing is made on the heap."
  (with-scratch-vectors ((octet 1 :initial-element 1))
    (with-octets-sap (sap octet)
      (%write (cdr pipe) sap 1)))
  nil)

(defun drain-wake-pipe (pipe)
  "Empty PIPE (MAKE-WAKE-PIPE) of the wakes written to it. Nothing is made on
the heap."
  (with-scratch-vectors ((octets 64))
    (with-octets-sap (sap octets)
      (loop while (plusp (%read (car pipe) sap 64)))))
  nil)

(defun close-wake-pipe (pipe)
  "Close both ends of PIPE (MAKE-WAKE-PIPE)."
  (tuatara.runtime:close-fd-quietly (car pipe) "a wake pipe")
  (tuatara.runtime:close-fd-quietly (cdr pipe) "a wake pipe")
  nil)

(defun poll-fd (fd events milliseconds)
  "Wait up to MILLISECONDS (a second at most) for file descriptor (FD) to have
any of EVENTS, a LOGIOR of +POLLIN+, +POLLPRI+ and +POLLOUT+; the events it
has (+POLLERR+ among them), 0 when none came.
With MILLISECONDS NIL, wait until FD has one of them or is shut
\(SHUT-SOCKET), however long that is."
  (declare (type (or null fixnum) milliseconds))
  (sb-alien:with-alien ((poll (array (sb-alien:unsigned 8) 8)))
    (let ((sap (sb-alien:alien-sap poll)))
      (setf (sb-sys:signed-sap-ref-32 sap 0) fd
            (sb-sys:sap-ref-16 sap 4) events
            (sb-sys:sap-ref-16 sap 6) 0)
      (if (plusp (%poll sap 1 (if milliseconds (max 0 (min 1000 milliseconds)) -1)))
          (sb-sys:sap-ref-16 sap 6)
          0))))

(defun wait-to-write (fd)
  "Wait up to a tenth of a second for file descriptor (FD) to take a write."
  (poll-fd fd +pollout+ 100))

(defun foreign-grow (sap room wanted)
  "Foreign memory of at least WANTED octets holding what SAP's ROOM octets
held (SAP freed; a null pointer for none), and its room, as two values; let go
of with FOREIGN-FREE. A STORAGE-CONDITION when there is not enough."
  (let* ((new (max wanted (* 2 room) 4096))
         (got (%realloc sap new)))
    (when (null-pointer-p got)
      (error 'storage-condition))
    (values got new)))

(defun foreign-transfer (fd sap size direction deadline)
  "Read (DIRECTION :READ) or write (:WRITE) SIZE octets at SAP over file
descriptor (FD) by DEADLINE, an internal real time (NIL for none): T when
done, :ENDED when FD ended or failed first, :LATE when the deadline came
first, with the octets moved by then as a second value. FD may be one that
does not wait (O_NONBLOCK)."
  (let ((done 0))
    (loop while (< done size)
          do (let ((moved (if (eq direction :read)
                              (%read fd (sb-sys:sap+ sap done) (- size done))
                              (%send fd (sb-sys:sap+ sap done) (- size done) 16384)))) ; MSG_NOSIGNAL
               (cond ((plusp moved) (incf done moved))
                     ((zerop moved) (return-from foreign-transfer :ended))
                     (t (let ((errno (sb-alien:get-errno)))
                          (cond ((= errno sb-posix:eintr))
                                ((= errno sb-posix:eagain)
                                 (when (and deadline (tuatara.runtime:deadline-passed-p deadline))
                                   (return-from foreign-transfer (values :late done)))
                                 (poll-fd fd (if (eq direction :read) +pollin+ +pollout+)
                                          (if deadline (tuatara.runtime:milliseconds-left deadline) 1000)))
                                (t (return-from foreign-transfer :ended))))))))
    t))

;;; Local sockets at a path: listening and connecting

(defconstant +most-socket-path+ 107
  "The most octets of the path of a local socket, its terminating NUL aside.")

(defun call-with-socket-address (path function)
  "Call FUNCTION with a local socket's address naming PATH (a struct
sockaddr_un in foreign memory) and its length; an error when PATH is longer
than +MOST-SOCKET-PATH+ octets or holds a NUL."
  (let ((octets (tuatara.text:string-octets (native path))))
    (when (or (> (length octets) +most-socket-path+) (find 0 octets))
      (fail "name a local socket" path sb-posix:enametoolong))
    (with-foreign-memory (sap 110 :zero t)
      (setf (sb-sys:sap-ref-16 sap 0) 1)                     ; AF_UNIX
      (dotimes (i (length octets))
        (setf (sb-sys:sap-ref-8 sap (+ 2 i)) (aref octets i)))
      (funcall function sap (+ 2 (length octets) 1)))))

(defun new-local-socket ()
  "A new local stream socket, closed in programs started; its descriptor."
  (let ((fd (%socket 1 (logior 1 #x80000) 0)))  ; AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC
    (when (minusp fd) (fail "make" "a local socket"))
    fd))

(sb-ext:defglobal **umask** nil
  "Your umask as UMASK-BITS read it, or NIL before it is first needed.")

(defun umask-bits ()
  "The permission bits your umask takes away from what is made, as the system
says (the Umask line of /proc/self/status), read once and kept, never set;
#o022 where the system does not say."
  (or **umask**
      (setf **umask**
            (or (let* ((text (proc-text "/proc/self/status"))
                       (at (and text (search (format nil "~%Umask:") text))))
                  (and at (parse-integer text :start (+ at 7) :radix 8 :junk-allowed t)))
                #o022))))

(defun set-path-mode (path mode)
  "Give the entry at PATH the permissions MODE, never what a link there leads
to: a link is left as it is. A FILE-SYSTEM-ERROR when it cannot be done (a link,
no entry there, a file system without permissions). Refused (WRITING-REFUSED)
where nothing may be written. Returns PATH."
  (check-writing path "change the permissions of" :follow nil)
  (with-c-string (name (native path))
    (unless (zerop (%fchmodat +at-fdcwd+ name mode +at-symlink-nofollow+))
      (fail "change the permissions of" path)))
  path)

(defun listen-at (path &key (backlog 16))
  "A local socket bound at PATH, listening, as a descriptor that ACCEPT-ON
takes connections from, BACKLOG of them waiting at most; PATH must not be
there. The socket file is made for you alone (0600). Refused (WRITING-REFUSED)
where nothing may be written."
  (check-writing path "listen at" :follow nil)
  (let ((fd (new-local-socket)) (done nil))
    (unwind-protect
         (progn
           (call-with-socket-address
            path (lambda (sap length)
                   (unless (zerop (%bind fd sap length))
                     (fail "listen at" path))))
           ;; the socket itself, never what a link put in its place points at
           (set-path-mode path #o600)
           (unless (zerop (%listen fd backlog))
             (fail "listen at" path))
           (setf done t)
           fd)
      (unless done (sb-posix:close fd)))))

(defun accept-on (fd)
  "Wait for a connection to the listening socket FD (LISTEN-AT) and return
its descriptor, closed in programs started; NIL when FD is shut (SHUT-SOCKET)
or fails, with errno as a second value. A connection given up on by its
other end before it is taken is waited past."
  (loop
    (let ((new (%accept4 fd (null-pointer) (null-pointer) #x80000)))  ; SOCK_CLOEXEC
      (if (>= new 0)
          (return new)
          (let ((errno (sb-alien:get-errno)))
            ;; interrupted, or a connection gone before it was taken: wait for the next
            (unless (member errno (list sb-posix:eintr sb-posix:econnaborted sb-posix:eagain))
              (return (values nil errno))))))))

(defun connect-to (path)
  "A connection to the local socket listening at PATH, as a descriptor closed
in programs started; NIL when there is none to connect to, with errno as a
second value (ENOENT: no socket there; ECONNREFUSED: no one listens)."
  (let ((fd (new-local-socket)) (done nil))
    (unwind-protect
         (call-with-socket-address
          path (lambda (sap length)
                 (setf done t)
                 (if (zerop (%connect fd sap length))
                     fd
                     (let ((errno (sb-alien:get-errno)))
                       (sb-posix:close fd)
                       (values nil errno)))))
      ;; a path refused before it was tried: the socket goes
      (unless done (sb-posix:close fd)))))

(defun peer-credentials (fd)
  "Who is at the other end of the local socket FD, as the system vouches
for it (SO_PEERCRED): three values, its process id (PID), user id (UID)
and group id (GID); NIL when the system cannot say."
  (sb-alien:with-alien ((credentials (array (sb-alien:unsigned 32) 3))
                        (length sb-alien:unsigned-int 12))
    (if (zerop (%getsockopt fd 1 17 (sb-alien:alien-sap credentials)  ; SOL_SOCKET, SO_PEERCRED
                            (sb-alien:alien-sap (sb-alien:addr length))))
        (values (sb-alien:deref credentials 0) (sb-alien:deref credentials 1) (sb-alien:deref credentials 2))
        nil)))

(defun peer-process (fd)
  "A pidfd of the process at the other end of the local socket FD as it
connected (SO_PEERPIDFD), and its process id (PID) as the system gives it
now, two values: the pidfd names that process however long it lives, never
another given its number after it. NIL when the system cannot say, and
then :UNSUPPORTED as a second value when this kernel has no such question
\(before Linux 6.5); the pidfd is the caller's to close."
  (sb-alien:with-alien ((pidfd sb-alien:int -1) (length sb-alien:unsigned-int 4))
    (if (zerop (%getsockopt fd 1 77 (sb-alien:alien-sap (sb-alien:addr pidfd))  ; SOL_SOCKET, SO_PEERPIDFD
                            (sb-alien:alien-sap (sb-alien:addr length))))
        (let ((pid (pidfd-process pidfd)))
          (if pid
              (values pidfd pid)
              (progn (sb-posix:close pidfd) nil)))
        (values nil (and (= (sb-alien:get-errno) 92) :unsupported)))))   ; ENOPROTOOPT

(defun pidfd-process (pidfd)
  "The process id the pidfd PIDFD names while that process runs, as
/proc/self/fdinfo says it; NIL once it has ended or when it cannot be read."
  (let ((text (handler-case
                  (tuatara.text:lenient-string (file-octets (format nil "/proc/self/fdinfo/~d" pidfd) :limit 4096))
                (file-system-error () nil))))
    (when text
      (let ((at (search (format nil "~%Pid:") text)))
        (when at
          (let ((pid (parse-integer text :start (+ at 5) :junk-allowed t)))
            (and pid (plusp pid) pid)))))))

(defun mount-namespace (pid)
  "The mount namespace the process PID runs in, as (DEVICE . INODE) of its
/proc/PID/ns/mnt: two processes see the same files at the same paths when
these are EQUAL. NIL when it cannot be read, as the system keeps that of a
program such as sshd to itself."
  (let ((stamp (handler-case (path-stamp (format nil "/proc/~d/ns/mnt" pid))
                 (file-system-error () nil))))
    (and stamp (cons (stamp-dev stamp) (stamp-ino stamp)))))

;;; Local sockets, and descriptors passed over them

(defun socket-pair ()
  "Two ends of a new local socket, as two descriptors, neither left open in
programs started (a program is given its end as its input); the first does
not wait when it cannot be read or written at once."
  (sb-alien:with-alien ((fds (array sb-alien:int 2)))
    (unless (zerop (%socketpair 1 (logior 1 #x80000) 0 (sb-alien:alien-sap fds)))  ; AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC
      (fail "make" "a local socket"))
    (let ((mine (sb-alien:deref fds 0)))
      (%fcntl mine 4 #x800)                                     ; F_SETFL O_NONBLOCK
      (values mine (sb-alien:deref fds 1)))))

(defun shut-socket (fd)
  "Shut the socket open as file descriptor (FD) both ways, so that a thread
waiting to read or write it stops waiting and the other end sees it end; the
descriptor stays open until closed."
  (%shutdown fd 2)  ; SHUT_RDWR
  nil)

(defconstant +most-descriptors+ 4
  "The most descriptors passed with one piece of what a local socket sends.")

(defun send-with-descriptors (fd sap length &optional descriptors)
  "Send up to LENGTH octets at SAP over the local socket open as file
descriptor (FD), without waiting. DESCRIPTORS (a list of at most
+MOST-DESCRIPTORS+ open descriptors) are passed with them to the other end,
where RECEIVE-WITH-DESCRIPTORS takes them. Returns how many octets were sent,
or -1 when none could be, with the reason, errno, as a second value (EAGAIN:
the socket is full for now). A socket whose other end has gone gives -1, never
a signal."
  (let ((count (length descriptors)))
    (assert (<= count +most-descriptors+))
    (sb-alien:with-alien ((part (array (sb-alien:unsigned 64) 2))
                          (control (array (sb-alien:unsigned 8) 32))
                          (message (array (sb-alien:unsigned 8) 56)))
      (let ((p (sb-alien:alien-sap part)) (c (sb-alien:alien-sap control)) (m (sb-alien:alien-sap message))
            (control-length (if descriptors (+ 16 (* 8 (ceiling (* 4 count) 8))) 0)))
        ;; struct iovec, a struct cmsghdr of SCM_RIGHTS, struct msghdr (x86-64 and arm64 lay them out alike)
        (setf (sb-sys:sap-ref-64 p 0) (sb-sys:sap-int sap) (sb-sys:sap-ref-64 p 8) length)
        (dotimes (i 32) (setf (sb-sys:sap-ref-8 c i) 0))
        (setf (sb-sys:sap-ref-64 c 0) (+ 16 (* 4 count)) (sb-sys:sap-ref-32 c 8) 1 (sb-sys:sap-ref-32 c 12) 1)
        (loop for descriptor in descriptors for at from 16 by 4
              do (setf (sb-sys:signed-sap-ref-32 c at) descriptor))
        (dotimes (i 56) (setf (sb-sys:sap-ref-8 m i) 0))
        (setf (sb-sys:sap-ref-64 m 16) (sb-sys:sap-int p) (sb-sys:sap-ref-64 m 24) 1
              (sb-sys:sap-ref-64 m 32) (if descriptors (sb-sys:sap-int c) 0) (sb-sys:sap-ref-64 m 40) control-length)
        (let ((sent (%sendmsg fd m (logior #x4000 #x40))))  ; MSG_NOSIGNAL, MSG_DONTWAIT
          ;; the reason read at once, before anything else can change it
          (values sent (if (minusp sent) (sb-alien:get-errno) 0)))))))

(defun receive-with-descriptors (fd sap length)
  "Receive up to LENGTH octets into SAP from the local socket open as file
descriptor (FD), without waiting, and the descriptors passed with them
\(SEND-WITH-DESCRIPTORS), each closed in programs started. Four values: how
many octets came, 0 when the other end has gone, -1 when none are there now
or the socket failed; the descriptors, a list, which the caller closes; true
when more were passed than +MOST-DESCRIPTORS+, those beyond it closed
unseen; and for -1 the reason, errno (EAGAIN for none now)."
  (sb-alien:with-alien ((part (array (sb-alien:unsigned 64) 2))
                        (control (array (sb-alien:unsigned 8) 32))
                        (message (array (sb-alien:unsigned 8) 56)))
    (let ((p (sb-alien:alien-sap part)) (c (sb-alien:alien-sap control)) (m (sb-alien:alien-sap message)))
      (setf (sb-sys:sap-ref-64 p 0) (sb-sys:sap-int sap) (sb-sys:sap-ref-64 p 8) length)
      (dotimes (i 32) (setf (sb-sys:sap-ref-8 c i) 0))
      (dotimes (i 56) (setf (sb-sys:sap-ref-8 m i) 0))
      (setf (sb-sys:sap-ref-64 m 16) (sb-sys:sap-int p) (sb-sys:sap-ref-64 m 24) 1
            (sb-sys:sap-ref-64 m 32) (sb-sys:sap-int c) (sb-sys:sap-ref-64 m 40) 32)
      (let ((got (%recvmsg fd m (logior #x40000000 #x40)))  ; MSG_CMSG_CLOEXEC, MSG_DONTWAIT
            (errno (sb-alien:get-errno))
            (descriptors '()))
        (when (>= got 0)
          ;; each struct cmsghdr in turn, 8-aligned: its length, level and type, then its data
          (loop with filled = (min 32 (sb-sys:sap-ref-64 m 40))
                for at = 0 then (+ at (* 8 (ceiling size 8)))
                for size = (if (<= (+ at 16) filled) (sb-sys:sap-ref-64 c at) 0)
                while (and (>= size 16) (<= (+ at size) filled))
                when (and (= 1 (sb-sys:sap-ref-32 c (+ at 8))) (= 1 (sb-sys:sap-ref-32 c (+ at 12))))
                  do (loop for k from (+ at 16) below (+ at size) by 4
                           do (push (sb-sys:signed-sap-ref-32 c k) descriptors))))
        (values got (nreverse descriptors) (logtest 8 (sb-sys:sap-ref-32 m 48))  ; MSG_CTRUNC
                (if (minusp got) errno 0))))))

(defconstant +in-modify+ #x2 "The inotify event of a file written to, IN_MODIFY.")

(defconstant +in-made+ (logior #x100 #x80)
  "The inotify events of an entry made or moved into a directory, IN_CREATE and IN_MOVED_TO.")

(defconstant +in-directory-itself+ (logior #x400 #x800)
  "The inotify events of the watched directory deleted or moved itself,
IN_DELETE_SELF and IN_MOVE_SELF.")

(defconstant +in-only-directory+ #x1000000 "The inotify flag to watch a directory only, IN_ONLYDIR.")

(defconstant +watch-events+
  (logior +in-modify+ #x4 #x8 #x40 #x200 +in-made+ +in-directory-itself+ +in-only-directory+)
  "The inotify events a watched directory reports: a file in it written
\(IN_MODIFY), its times or permissions changed (IN_ATTRIB), closed after writing
\(IN_CLOSE_WRITE), renamed away or in (IN_MOVED_FROM, IN_MOVED_TO), made
\(IN_CREATE) or deleted (IN_DELETE); the directory itself deleted or renamed
\(IN_DELETE_SELF, IN_MOVE_SELF); watched only if it is a directory (IN_ONLYDIR).")

(defconstant +in-directory-gone+ (logior +in-directory-itself+ #x8000)
  "The inotify events saying a watch ended: its directory deleted or renamed
\(IN_DELETE_SELF, IN_MOVE_SELF), or the watch removed (IN_IGNORED).")

(defconstant +in-queue-overflow+ #x4000 "The inotify event saying events were lost, IN_Q_OVERFLOW.")

(defun inotify-open ()
  "A new inotify descriptor, not blocking and closed in programs the editor
starts; NIL where the system gives none (too many in use)."
  (let ((fd (%inotify-init1 (logior #o4000 #o2000000)))) ; IN_NONBLOCK, IN_CLOEXEC
    (and (>= fd 0) fd)))

(defun inotify-watch (fd directory &optional (events +watch-events+))
  "Have the inotify file descriptor (FD) report EVENTS, as standard
+WATCH-EVENTS+, in DIRECTORY (a native name). Returns the watch descriptor, or
NIL when none can be had (no permission, the system's limit on watches
reached)."
  (let ((wd (%inotify-add-watch fd directory events)))
    (and (>= wd 0) wd)))

(defun inotify-unwatch (fd wd)
  "End the watch WD of the inotify file descriptor (FD); nothing when it ended
already."
  (%inotify-rm-watch fd wd)
  nil)

(defun inotify-events (fd octets)
  "The events waiting on the inotify file descriptor (FD), read through OCTETS
\(64 KB holds hundreds), in order: lists of the watch descriptor (-1 for the
queue's overflow), the event mask and the name of the file in the directory
as octets (NIL for the directory itself). NIL when none wait."
  (let ((events '()))
    (loop
      (let ((got (with-octets-sap (sap octets)
                   (%read fd sap (length octets)))))
        (cond ((plusp got)
               (let ((at 0))
                 (loop while (< at got)
                       do (let* ((wd (octets-integer octets at 4))
                                 (mask (octets-integer octets (+ at 4) 4))
                                 (length (octets-integer octets (+ at 12) 4))
                                 (start (+ at 16))
                                 (end (or (position 0 octets :start start :end (+ start length)) (+ start length))))
                            (push (list (if (= wd #xffffffff) -1 wd) mask (and (> end start) (subseq octets start end)))
                                  events)
                            (setf at (+ start length))))))
              ((and (minusp got) (= (sb-alien:get-errno) sb-posix:eintr)))
              (t (return)))))
    (nreverse events)))

;;; Extended attributes

(defun fd-xattr-names (fd)
  "The names of the extended attributes of the file open as file descriptor
\(FD), or NIL."
  (let ((size (%flistxattr fd (sb-sys:int-sap 0) 0)))
    (when (plusp size)
      (let ((buffer (make-array size :element-type '(unsigned-byte 8))))
        (let ((got (with-octets-sap (sap buffer)
                     (%flistxattr fd sap size))))
          (when (plusp got)
            (loop with start = 0
                  for end = (position 0 buffer :start start :end got)
                  while end
                  when (> end start)
                    collect (tuatara.text:octets-string buffer :start start :end end)
                  do (setf start (1+ end)))))))))

(defun fd-xattr-value (fd name)
  "The value of the extended attribute NAME of the file open as file
descriptor (FD), as octets, or NIL when it has none or it cannot be read."
  (let ((key (path-octets name)))
    (flet ((get-value (value size)
             (with-octets-sap (key-sap key)
               (%fgetxattr fd key-sap value size))))
      (let ((size (get-value (sb-sys:int-sap 0) 0)))
        (when (and (>= size 0) (<= size (* 64 1024)))
          (let* ((value (make-array size :element-type '(unsigned-byte 8)))
                 (got (with-octets-sap (sap value) (get-value sap size))))
            (and (>= got 0) (subseq value 0 got))))))))

(defun copy-xattrs (from to)
  "Give the open file TO every extended attribute of the open file FROM that the
file systems and your rights allow (SELinux label, ACLs, user attributes);
those that cannot be set are left out, as on file systems without them."
  (dolist (name (fd-xattr-names from))
    (tuatara.runtime:ignoring-errors-reported ("copying the extended attribute ~a" name)
      (let ((value (fd-xattr-value from name)))
        (when value
          ;; an empty value set from a buffer of one octet, none of it given
          (let ((buffer (if (plusp (length value)) value (make-array 1 :element-type '(unsigned-byte 8))))
                (key (path-octets name)))
            (with-octets-sap (sap buffer)
              (with-octets-sap (key-sap key)
                (%fsetxattr to key-sap sap (length value) 0)))))))))

(defun path-xattr-p (path name &key follow)
  "True when the file at PATH, a link itself and not what it leads to unless
FOLLOW, has the extended attribute NAME. Reading it changes no time of the
file."
  (let ((key (sb-ext:string-to-octets name :external-format :latin-1 :null-terminate t)))
    (with-c-string (sap (native path))
      (with-octets-sap (key-sap key)
        (>= (if follow
                (%getxattr sap key-sap (sb-sys:int-sap 0) 0)
                (%lgetxattr sap key-sap (sb-sys:int-sap 0) 0))
            0)))))

(defun path-xattr-value (path name)
  "The value of the extended attribute NAME of the file at PATH, a link itself
and not what it leads to, as a string read as UTF-8; NIL when it has none, it
is longer than 4096 octets or it cannot be read. Reading it changes no time
of the file."
  (let ((key (sb-ext:string-to-octets name :external-format :latin-1 :null-terminate t))
        (value (make-array 4096 :element-type '(unsigned-byte 8))))
    (with-c-string (sap (native path))
      (with-octets-sap (key-sap key)
        (let ((got (with-octets-sap (value-sap value) (%lgetxattr sap key-sap value-sap (length value)))))
          (and (>= got 0) (tuatara.text:octets-string value :end got)))))))

(defun set-path-xattr (path name value)
  "Give the file or directory at PATH, a link itself and not what it leads to,
the extended attribute NAME with VALUE, a string written as UTF-8, in place of
any it had. True when it is set; NIL when the file system, the kind of file
or your rights do not allow it. Refused (WRITING-REFUSED) where nothing may be
written."
  (check-writing path "mark" :follow nil)
  (let ((key (sb-ext:string-to-octets name :external-format :latin-1 :null-terminate t))
        (octets (tuatara.text:string-octets value)))
    (with-c-string (sap (native path))
      (with-octets-sap (key-sap key)
        ;; an empty value set from a buffer of one octet, none of it given
        (with-octets-sap (value-sap (if (plusp (length octets)) octets (make-array 1 :element-type '(unsigned-byte 8))))
          (zerop (%lsetxattr sap key-sap value-sap (length octets) 0)))))))

(defun remove-path-xattr (path name)
  "Take the extended attribute NAME off the file or directory at PATH, a link itself
and not what it leads to. True when it was there and is gone. Refused
\(WRITING-REFUSED) where nothing may be written."
  (check-writing path "mark" :follow nil)
  (let ((key (sb-ext:string-to-octets name :external-format :latin-1 :null-terminate t)))
    (with-c-string (sap (native path))
      (with-octets-sap (key-sap key)
        (zerop (%lremovexattr sap key-sap))))))

;;; Directories and unnamed files

(defun sync-directory (directory)
  "Ask the system to put a rename in DIRECTORY on disk, where it can: a file
renamed over another is then there after a power cut too."
  (let ((fd (tuatara.runtime:ignoring-errors-reported ("opening ~a to sync it" directory)
              (sb-posix:open (native directory) (logior sb-posix:o-rdonly sb-posix:o-directory +o-cloexec+)))))
    (when fd
      (tuatara.runtime:ignoring-errors-reported ("syncing ~a" directory) (sb-posix:fsync fd))
      (sb-posix:close fd))))

(defun sync-file-system (path)
  "Put on its disk all that was written to the file system of the directory PATH
is in, by any program, and wait for it (syncfs): one call for a tree of any
number of files. A FILE-SYSTEM-ERROR when that fails, as when what was written
does not fit after all. File systems that cannot are let be. Complexity: the
octets not on the disk yet."
  (let ((fd (handler-case (sb-posix:open (parent-path path)
                                         (logior sb-posix:o-rdonly +o-directory+ +o-cloexec+))
              (sb-posix:syscall-error (e) (fail "open" (parent-path path) (sb-posix:syscall-errno e))))))
    (unwind-protect
         (unless (zerop (%syncfs fd))
           (let ((errno (sb-alien:get-errno)))
             (unless (member errno (list sb-posix:einval sb-posix:erofs sb-posix:enosys))
               (fail "put on the disk" path errno))))
      (sb-posix:close fd))))

(defconstant +o-noatime+ #o1000000
  "Linux's O_NOATIME, which sb-posix does not name: reading does not change the
file's access time. Allowed only on your own files.")

(defconstant +o-tmpfile+ (logior #o20000000 +o-directory+)
  "Linux's O_TMPFILE, which sb-posix does not name, as this machine numbers it:
open a directory this way to get a new file with no name, freed when closed and
unmapped, even after a crash.")

(define-c-function ("getrandom" %getrandom) :long (sap :pointer) (count :size) (flags :uint))

(defun random-name ()
  "A name no one can guess: 64 random bits from the system written in base 36,
at most 13 letters and digits. Never an error: where the system will not give
them at once, they are drawn as a new random state draws them."
  (with-scratch-vectors ((octets 8))
    (format nil "~36r" (if (with-octets-sap (sap octets) (= 8 (%getrandom sap 8 0)))
                           (octets-integer octets 0 8)
                           (random (expt 2 64) (make-random-state t))))))

(defun without-end-slash (name)
  "NAME, a directory's path, without the / at its end (SLASH-ENDED), as a path
is compared with others: \"/\" for the root, and for an empty one."
  (let ((bare (string-right-trim "/" name)))
    (if (string= bare "") "/" bare)))

(defun hidden-beside (path tag)
  "The name of the hidden file beside the one at PATH that TAG tells what it is
to it: .NAME.TAG in PATH's directory, the same each time."
  (format nil "~a/.~a.~a" (string-right-trim "/" (native (parent-path path))) (native-file-name path) tag))

(defun scratch-name (directory tag)
  "A name for a scratch file in DIRECTORY that nothing else uses: hidden, with
TAG and a part no one can guess (RANDOM-NAME), short whatever the file it
serves is called, and never one a session ended early left behind."
  (format nil "~a/.tuatara-~a-~a" (string-right-trim "/" (native directory)) tag (random-name)))

(defun call-with-directory (directory function operation)
  "Call FUNCTION with a descriptor of the directory DIRECTORY, open for making
entries in it and closed after; refused (WRITING-REFUSED, OPERATION said)
when nothing may be written there, told by where the directory opened really
is, so that nothing swapped for it meanwhile is written in."
  (let ((fd (handler-case (sb-posix:open (without-end-slash (native directory))
                                         ;; O_PATH: a directory you may write in but not list (-wx) too
                                         (logior +o-path+ +o-directory+ +o-cloexec+))
              (sb-posix:syscall-error (e) (fail "open" directory (sb-posix:syscall-errno e))))))
    (unwind-protect (progn (check-writing (without-end-slash (native directory)) operation :fd fd)
                           (funcall function fd))
      (sb-posix:close fd))))

(defun unlink-entry-at (dirfd name &key directory)
  "Take away the entry NAME (a string, or octets) of the directory open as
DIRFD: an empty directory when DIRECTORY, else a file or a symbolic link.
True when it went; NIL, with the errno, when not."
  (with-octets-sap (sap (terminated-octets (if (stringp name) (tuatara.text:string-octets name) name)))
    (if (zerop (%unlinkat dirfd sap (if directory #x200 0)))  ; AT_REMOVEDIR
        t
        (values nil (sb-alien:get-errno)))))

(defun open-unnamed-at (dirfd mode &key never-named)
  "A descriptor, open for reading and writing, for a new file with no name in
the directory open as DIRFD, with permissions MODE (less the umask), gone when
it is closed; NIL, and the errno, where the file system has no unnamed files or
the directory may not be written. With NEVER-NAMED (O_EXCL) it can never be
given a name, by anyone."
  (openat-octets dirfd (tuatara.text:string-octets ".")
                 (logior +o-tmpfile+ sb-posix:o-rdwr +o-cloexec+ (if never-named sb-posix:o-excl 0)) mode))

(defun open-scratch-file (directory)
  "A descriptor for a new file with no name in DIRECTORY, open for reading and
writing. Where the file system has no unnamed files (NFS, FUSE, SMB and others),
a named one removed at once, which comes to the same. Refused
\(WRITING-REFUSED) where nothing may be written, told by the directory opened."
  (unless directory
    (refuse "This text is not written to a scratch file on disk (the text of an encrypted file): too large to work on ~
             in memory"))
  (call-with-directory
   directory
   (lambda (dirfd)
     (or (open-unnamed-at dirfd #o600)
         (let ((name (native-file-name (scratch-name directory "scratch"))))
           (multiple-value-bind (fd errno) (open-new-entry dirfd name #o600 :access sb-posix:o-rdwr)
             (unless fd (fail "create a file in" directory errno))
             (unlink-entry-at dirfd name)
             fd))))
   "make a scratch file in"))

(defvar *proc-fd-available* :unknown
  "Whether /proc/self/fd is there to give unnamed files a name; looked at once.")

(defun proc-fd-available-p ()
  "True when /proc/self/fd is there, through which an open file is opened
again and an unnamed file named: looked at the first time it is asked."
  (when (eq *proc-fd-available* :unknown)
    (setf *proc-fd-available* (and (probe-file "/proc/self/fd/") t)))
  *proc-fd-available*)

(defun open-unnamed-file (directory mode)
  "A descriptor, open for reading and writing, for a new file with no name yet
in DIRECTORY with permissions MODE (less the umask), which NAME-UNNAMED-FILE
can name once it is complete; NIL where the file system or the system cannot,
for the caller to use a named file. A crash before it is named leaves nothing
behind. Refused (WRITING-REFUSED) where nothing may be written, told by the
directory opened."
  (when (proc-fd-available-p)
    (call-with-directory directory
                      (lambda (dirfd) (open-unnamed-at dirfd mode))
                      "create a file in")))

(defun link-unnamed-at (fd dirfd name)
  "Give the file open as file descriptor (FD), one with no name (OPEN-UNNAMED-AT),
the name NAME (a string) in the directory open as DIRFD, the directory it was
made in. True when done; NIL when the system will not, or NAME is taken."
  (zerop (%linkat-named +at-fdcwd+ (format nil "/proc/self/fd/~d" fd) dirfd name +at-symlink-follow+)))

(defun name-unnamed-file (fd directory tag)
  "Give file descriptor (FD), from OPEN-UNNAMED-FILE, a hidden name with TAG
in DIRECTORY (the same directory it was made in) and return the name; NIL
when the system will not. Refused (WRITING-REFUSED) where nothing may be
written, told by the directory opened."
  (let ((name (scratch-name directory tag)))
    (call-with-directory directory
                         (lambda (dirfd) (and (link-unnamed-at fd dirfd (native-file-name name)) name))
                         "name a file in")))

;;; The names of accounts and groups

(defvar *owner-names-lock* (sb-thread:make-mutex :name "owner names")
  "Held while the names of accounts and groups are looked up, which the system
does in one place for every thread.")

(defvar *owner-names* (make-hash-table :test 'equal :synchronized t)
  "The names of accounts and groups looked up so far, by (:USER . user id
\(UID)) and (:GROUP . group id (GID)); NIL for a number with no name.")

(defun system-owner-name (kind number)
  "The name the system gives the account (KIND :USER) or group (KIND :GROUP)
whose number is NUMBER, or NIL; true as a second value when that is its
answer, NIL when the lookup failed."
  (sb-alien:set-errno 0)
  (let ((name (if (eq kind :user)
                  (let ((entry (sb-posix:getpwuid number))) (and entry (sb-posix:passwd-name entry)))
                  (let ((entry (sb-posix:getgrgid number))) (and entry (sb-posix:group-name entry))))))
    ;; none found: errno 0, or one of those the system gives for a number with no name
    (values name (or name (and (member (sb-alien:get-errno)
                                       (list 0 sb-posix:enoent sb-posix:esrch sb-posix:ebadf sb-posix:eperm))
                               t)))))

(defun looked-up-name (kind number)
  "The name of the account (KIND :USER) or group (KIND :GROUP) whose number is
NUMBER, looked up once and kept (*OWNER-NAMES*); NIL when it has none, or
when it could not be looked up this time. One kept is given at once, also
while another is being looked up."
  (let ((key (cons kind number)))
    (flet ((kept ()
             (multiple-value-bind (name found) (gethash key *owner-names*)
               (when found (return-from looked-up-name name)))))
      (kept)
      (sb-thread:with-mutex (*owner-names-lock*)
        ;; looked up by another thread, maybe, while the lock was waited for
        (kept)
        ;; a lookup that failed (the directory service away) is not kept: it is made again next time
        (multiple-value-bind (name kept)
            (tuatara.runtime:handling-errors-reported ("looking up the name of ~(~a~) ~d" kind number)
                (system-owner-name kind number)
              (error () (values nil nil)))
          (when kept (setf (gethash key *owner-names*) name))
          name)))))

(defun owner-name (uid)
  "The name of the account whose number is user id (UID) (a file's owner:
STAMP-UID), or NIL when it has none."
  (looked-up-name :user uid))

(defun owner-group-name (gid)
  "The name of the group whose number is group id (GID) (a file's group:
STAMP-GID), or NIL when it has none."
  (looked-up-name :group gid))

(defun process-groups ()
  "The supplementary groups of this process, as numbers."
  (let ((n (%getgroups 0 (sb-sys:int-sap 0))))
    (when (plusp n)
      (let ((buffer (make-array (* 4 n) :element-type '(unsigned-byte 8) :initial-element 0)))
        (with-octets-sap (sap buffer)
          (let ((got (%getgroups n sap)))
            (loop for i below (max 0 got) collect (sb-sys:sap-ref-32 sap (* 4 i)))))))))

(defun can-give-owner-p (stamp)
  "True when a new file this process makes can be given the owner and group in
STAMP: the process runs as root, or as that owner and a member of that group."
  (let ((euid (sb-posix:geteuid)))
    (or (zerop euid)
        (and (= euid (stamp-uid stamp))
             (or (= (sb-posix:getegid) (stamp-gid stamp))
                 (and (member (stamp-gid stamp) (process-groups)) t))))))

;;; Places nothing is written in

(defvar *places-looked* nil
  "A cons whose car is what the host saw when it last looked at the places nothing
is written in, for the steps of the operation under way to share, or NIL outside
one (WITH-PLACES-LOOKED-AT-ONCE).")

(defmacro with-places-looked-at-once (() &body body)
  "Run BODY, one operation of many steps, what each step may write asked of one
look at the disk (HOST-WRITING-REFUSAL), which the host takes anew when it is no
longer fresh. Within another such operation, that one's look is shared. On this
thread only."
  `(let ((*places-looked* (or *places-looked* (list nil)))) ,@body))

(defun forget-places-looked ()
  "Have the next step of the operation under way look at the disk anew
\(WITH-PLACES-LOOKED-AT-ONCE): this one put a link, or a directory that may hold
one, where it may lead to a place nothing is written in."
  (when *places-looked* (setf (car *places-looked*) nil)))

(define-condition writing-refused (file-system-error) ()
  (:documentation "A file operation refused by the editor itself for where it
would write, make, change or delete something (WRITING-REFUSAL)."))

(defvar *file-at-once* nil
  "The one file written whether or not every drive answers (WITH-FILE-AT-ONCE), a
native name, or NIL.")

(defmacro with-file-at-once ((path) &body body)
  "Run BODY, which writes the one file at PATH and nothing else, a copy of
changes not saved, whether or not every drive that may lead to a place nothing
is written in answers (HOST-WRITING-REFUSAL): for that file and, while BODY
makes them, the directories it is in. A place known to be one is refused as
ever, and every other place BODY writes in is asked of as ever. On this thread
only."
  `(let ((*file-at-once* (native ,path))) ,@body))

(defun writing-wait (path wait)
  "What is done about a drive that does not answer before PATH, a native name, is
written (HOST-WRITING-REFUSAL): WAIT, or :KNOWN for the file written at once and
the directories it is in, made for it where they are not there
\(WITH-FILE-AT-ONCE)."
  (if (and *file-at-once* (path-within-p *file-at-once* path)) :known wait))

(defgeneric host-writing-refusal (host path &key dirfd fd follow wait)
  (:documentation "Where the editor writes nothing: why nothing may be written at PATH (a native
name) where something is about to be written, made, renamed, changed or
deleted, in words, or NIL when it may; DIRFD, a descriptor of the directory it is
in, and file descriptor (FD), one of the thing itself, tell where that really
is. Told by PATH alone, a link at its end is judged by where it leads as well
when FOLLOW is true, else by its own place only. With NIL for PATH, true when
any place at all is refused. The evidence directories (*EVIDENCE-DIRECTORIES*)
are refused so. Where a drive that may lead to one does not answer, WAIT says
what is done. With T it is given some seconds, and then you are asked, where
you can be. With :BRIEFLY PATH is refused at once. With NIL it counts as one
that may be written, for what only asks and writes nothing, and with :KNOWN so
too, for the writer of a copy of changes not saved, the other names of a file and
a link counting though. With :WAY, for a first look at a path before it is gone
by, those of a link on the way count, and those of the file itself do not, as the
write itself asks of them.")
  (:method ((host tuatara.runtime:host) path &key dirfd fd follow wait)
    (declare (ignore path dirfd fd follow wait))
    nil))

(defun writing-refusal (path &key dirfd fd (follow t))
  "Why nothing may be written at PATH (a native name, or a pathname), in
words, or NIL when it may: as HOST-WRITING-REFUSAL says, by where PATH
really leads, every link followed; with FOLLOW NIL, a link at the end of PATH
judged by its own place, as when it is taken away or renamed, which writes
nothing where it leads. With DIRFD, an open descriptor of the directory PATH
is in, or file descriptor (FD), one of PATH itself, by where that really is
now, whatever names lead there."
  (and path (refusal-words (native path) :dirfd dirfd :fd fd :follow follow :wait t)))

(defvar *own-directories-held-back* nil
  "True while nothing is written, made or deleted in the state and cache
directories (OWN-DIRECTORY-HELD-BACK-P): from the program's start until its init
file, which may name evidence directories anywhere, has been read to its end
\(FREE-OWN-DIRECTORIES). The thread reading it, once that is known.")

(defvar *once-own-directories-free* '()
  "What waits until the state and cache directories may be written in
\(WHEN-OWN-DIRECTORIES-FREE), each (KEY . FUNCTION), the latest first.")

(sb-ext:defglobal **own-directories-lock** (sb-thread:make-mutex :name "tuatara state and cache held back")
  "The lock of *ONCE-OWN-DIRECTORIES-FREE*, held too as they are freed.")

(defparameter *own-directories-wait* 60
  "The most seconds a thread in the background waits, before it writes in the state
or cache directory, for the init file to have been read to its end.")

(defun when-own-directories-free (key function)
  "Call FUNCTION, of no arguments, now, or, while nothing is written in the state
and cache directories (*OWN-DIRECTORIES-HELD-BACK*), once the init file has been
read, on the thread that reads it: once for each KEY (by EQUAL), the first
FUNCTION given for it."
  (unless (and *own-directories-held-back*
               (sb-thread:with-mutex (**own-directories-lock**)
                 (when *own-directories-held-back*
                   (unless (assoc key *once-own-directories-free* :test #'equal)
                     (push (cons key function) *once-own-directories-free*))
                   t)))
    (funcall function)))

(defun free-own-directories ()
  "From now on the state and cache directories may be written in, the init file
having been read to its end: what waited for that (WHEN-OWN-DIRECTORIES-FREE) is
done first, in its order, then the threads waiting to write there go on. A failure
of one is said in the debug log, and the others done."
  (flet ((waiting ()
           ;; none waits: from here on nothing is held back
           (sb-thread:with-mutex (**own-directories-lock**)
             (or (reverse (shiftf *once-own-directories-free* '()))
                 (setf *own-directories-held-back* nil)))))
    (loop for waiting = (and *own-directories-held-back* (waiting))
          while waiting
          do (let ((*own-directories-held-back* nil))
               (loop for (key . function) in waiting
                     do (tuatara.runtime:ignoring-errors-reported ("doing what waited for the init file, ~a" key)
                          (funcall function)))))))

(defun own-directories-still-held-p ()
  "True when nothing may be written in the state and cache directories now. A
thread that is not the one reading the init file waits until something may,
*OWN-DIRECTORIES-WAIT* at most."
  (let ((reading *own-directories-held-back*))
    (and reading
         (or (eq reading t) (eq reading sb-thread:*current-thread*)
             (not (tuatara.runtime:wait-until (lambda () (null *own-directories-held-back*))
                                              *own-directories-wait*))))))

(defun refusal-words (path &key dirfd fd (follow t) (wait t))
  "Why nothing may be written at PATH, a native name, or NIL when it may, as
HOST-WRITING-REFUSAL says; WAIT as it has it, but for a file written at once
\(WITH-FILE-AT-ONCE). Nothing may in the state and cache directories before the
init file has been read (OWN-DIRECTORIES-STILL-HELD-P)."
  (if (and *own-directories-held-back* (own-directory-held-back-p path) (own-directories-still-held-p))
      "the init file is still being read, and may yet say that it is evidence (*evidence-directories*)"
      (host-writing-refusal tuatara.runtime:*host* path :dirfd dirfd :fd fd :follow follow
                                                        :wait (writing-wait path wait))))

(defun writing-refused-anywhere-p ()
  "True when the editor refuses to write in some place
\(HOST-WRITING-REFUSAL), so that what may reach one is looked at."
  (and (host-writing-refusal tuatara.runtime:*host* nil) t))

(defun check-writing (path operation &key dirfd fd (follow t) (wait t))
  "Signal WRITING-REFUSED for OPERATION (a verb phrase, \"save\") on PATH when
nothing may be written there (WRITING-REFUSAL, DIRFD, file descriptor (FD) and
FOLLOW as it has them); WAIT as HOST-WRITING-REFUSAL has it."
  (let ((why (refusal-words (native path) :dirfd dirfd :fd fd :follow follow :wait wait)))
    (when why
      (error 'writing-refused :operation operation :path (native path) :reason why))))

(defgeneric host-ask-before-writing (host path)
  (:documentation "Put the question a write at PATH (a native name) may need, on the editor's
thread, before a job is given the writing, as a job asks nothing
\(HOST-WRITING-REFUSAL): why nothing is written there, in words, or NIL.")
  (:method ((host tuatara.runtime:host) path)
    (declare (ignore path))
    nil))

(defun ask-before-writing (path operation)
  "Signal WRITING-REFUSED for OPERATION (a verb phrase, \"save\") on PATH when it
needs a yes that is not given (HOST-ASK-BEFORE-WRITING). A command calls it before
it has a job write there; whether anything may be written there at all is looked
at by the job."
  (let ((why (host-ask-before-writing tuatara.runtime:*host* (native path))))
    (when why
      (error 'writing-refused :operation operation :path (native path) :reason why))))

(defgeneric host-say-writing (host words)
  (:documentation "Say WORDS, something done in writing a file that you should know of (a
file's other names left as they were); called from any thread (TELL-WRITING).")
  (:method ((host tuatara.runtime:host) words)
    (declare (ignore words))
    nil))

(defun tell-writing (words)
  "Say WORDS of a file written (HOST-SAY-WRITING)."
  (tuatara.runtime:ignoring-errors-reported ("telling of a file written")
    (host-say-writing tuatara.runtime:*host* words)))

(defun symlink-target (path)
  "What the symbolic link at PATH holds, as a native name, the link itself read
and nothing it leads to; NIL when PATH is no link or it cannot be read."
  (let ((octets (link-octets +at-fdcwd+ (tuatara.text:string-octets (native path)))))
    (and octets (tuatara.text:octets-string octets))))

(defun proc-link-path (link)
  "Where LINK, a link the system keeps under /proc for an open file or a
program's directory (/proc/self/fd/3, /proc/1234/cwd), leads: a native name,
its octets taken as they are, whatever their encoding; NIL when it does not
say, or the file or directory has no name any more. The system then puts
\" (deleted)\" after the name it had, so NIL too for one whose own name ends so
\(FD-REAL-PATH tells them apart): nothing but LINK is looked at."
  (let ((name (proc-link-words link)))
    (and name (not (uiop:string-suffix-p name " (deleted)")) name)))

(defun proc-link-words (link)
  "What LINK, a link the system keeps under /proc (PROC-LINK-PATH), says it
leads to when that is a path, \" (deleted)\" after it for one gone; else NIL."
  (let ((octets (link-octets +at-fdcwd+ (tuatara.text:string-octets link))))
    (and octets (plusp (length octets)) (= (aref octets 0) 47) (tuatara.text:octets-string octets))))

(defun fd-real-path (fd)
  "Where the file or directory open as file descriptor (FD) really is, as a
native name with every link followed (as the system names it in
/proc/self/fd); NIL when it does not say, or the file has no name any more."
  (let* ((link (format nil "/proc/self/fd/~d" fd)) (name (proc-link-words link)))
    (or (proc-link-path link)
        ;; it says \"(deleted)\": gone, unless the file there is the one open
        (and name (fd-on-path-p fd name) name))))

(defun writable-p (path &key (wait t) making)
  "True when this process may write PATH: the file's contents, or for a
directory, files made and taken away in it; never a place the editor writes
nothing in, WAIT as HOST-WRITING-REFUSAL has it: NIL for what only shows
whether PATH may be written, the write itself asking again. With MAKING, a file
to make in the directory PATH, it is asked of that file whether it may be written."
  (and (tuatara.runtime:ignoring-errors-reported ("examining whether ~a may be written" path)
         (handler-case (progn (sb-posix:access (native path) sb-posix:w-ok) t) (sb-posix:syscall-error () nil)))
       (not (refusal-words (native (or making path)) :wait wait))))

(defun sync-range (fd offset length &key wait)
  "Start writing the octets of the file open as file descriptor (FD) from
OFFSET, LENGTH of them, out to the device; with WAIT, also wait until they
are there. True when the system did so; NIL on a file system that cannot
\(the caller's flush at the end then does it all)."
  (and (plusp length)
       (zerop (%sync-file-range fd offset length (if wait 7 2)))))  ; WAIT_BEFORE | WRITE | WAIT_AFTER, or WRITE

(defun open-named-pipe (path)
  "Make a named pipe at PATH, for its owner alone, and open it both ways
without waiting, kept from programs started: the file descriptor (FD). Opened
both ways, it never makes another side wait to open it, and ends for the other
side when this one is closed. A FILE-SYSTEM-ERROR, and no pipe left at PATH,
when it cannot be made or opened, or nothing may be written there
\(WRITING-REFUSED)."
  (check-writing path "make a pipe" :follow nil)
  (handler-case
      (let ((fd nil))
        (sb-posix:mkfifo path #o600)
        (unwind-protect (setf fd (sb-posix:open path (logior sb-posix:o-rdwr sb-posix:o-nonblock +o-cloexec+)))
          (unless fd (ignore-errors (sb-posix:unlink path)))))
    (sb-posix:syscall-error (condition) (fail "make a pipe" path (sb-posix:syscall-errno condition)))))

(defun open-named-pipe-to-write (path)
  "The named pipe at PATH opened to write without waiting, kept from programs
started: the file descriptor (FD); NIL while nothing has it open to read, or
when it cannot be opened."
  (handler-case (sb-posix:open path (logior sb-posix:o-wronly sb-posix:o-nonblock +o-cloexec+))
    (sb-posix:syscall-error () nil)))

(defun close-named-pipe (fd path)
  "Take away the named pipe at PATH, opened as the file descriptor (FD) by
OPEN-NAMED-PIPE, and close it: nothing can open it from then on."
  (handler-case (sb-posix:unlink path)
    (sb-posix:syscall-error () nil))
  (sb-posix:close fd))

(defun fd-holes-p (fd stamp)
  "True when the regular file open as file descriptor (FD), whose STAMP was
just taken (FD-STAMP), has holes: parts of it that hold no data on the disk,
read as zeros (lseek's SEEK_HOLE finds one before its end). NIL when it is no
regular file or the system cannot tell. The offset of FD is moved: read it
from where you mean to."
  (and (eq (stamp-kind stamp) :regular)
       (plusp (stamp-size stamp))
       ;; SEEK_HOLE is 4: the first hole at or after 0, the file's end when it has none
       (let ((hole (handler-case (sb-posix:lseek fd 0 4) (sb-posix:syscall-error () nil))))
         (and hole (< hole (stamp-size stamp))))))
