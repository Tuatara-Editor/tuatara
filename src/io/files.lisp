;;;; src/io/files.lisp --- Visiting and reverting files, safely on every file system.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Visiting: the text shown must not change because another program
;;;; changes the file. Small files, and the files of pseudo file systems, are
;;;; read into memory. A large file on a local file system is mapped itself,
;;;; so that what the system already has in memory of it serves at once, under
;;;; a read lease: a program that opens it for writing waits until a keeper
;;;; thread has cloned it (btrfs, XFS, bcachefs, ZFS; elsewhere copied) and
;;;; moved the mapping onto the clone. Where no lease is granted (another
;;;; user's file, one open for writing already), the file is cloned at once
;;;; where the file system shares blocks, which leaves the clone to be read from
;;;; disk; else it is mapped and copied in the background, and the mapping
;;;; moves onto the copy when it is done. Copies, and the scratch files of work
;;;; on a buffer's text, go beside the file only where its file system shares
;;;; blocks; elsewhere to the cache directory when it has room (COPIES-DIRECTORY):
;;;; a copy written back to the same drive, a USB stick with exFAT, is slower,
;;;; and gone with the drive when it is unplugged. Until then
;;;; a rewrite in place by another program is caught (CHECK-FILE notes :STALE)
;;;; and the buffer made read-only. A file on a read-only mount is not copied:
;;;; nothing can change it there. Where a file cannot be mapped at all, it is
;;;; copied first. Copies have no name and vanish when closed, even after a
;;;; crash. How the text is kept so is in isolation.lisp; saving is in
;;;; save.lisp, and watching files for changes on disk in watch.lisp.

(in-package #:tuatara.io)

(defvar *memory-read-limit* (* 64 1024 1024)
  "Files up to this many octets are read into memory when visited, where no other
program can change them, their lines counted as they open; larger ones are
mapped (see this file's header) and open at once, their lines counted in the
background (START-INDEXING), so that a file of many gigabytes shows before the
whole of it has been read.")

(defun kind-words (kind)
  "KIND of file (as STAMP-KIND gives it) in words."
  (ecase kind
    (:directory "a directory") (:fifo "a named pipe") ((:character-device :block-device) "a device")
    (:socket "a socket") (:symlink "a symbolic link") (:other "not a regular file") (:regular "a file")))

(defun file-isolation (buffer)
  "How BUFFER's text is kept from other programs' changes to its file. :MEMORY
is read into memory. :LEASED is the file itself, which a writer must wait to
change until it is cloned. :CLONE is a clone sharing blocks. :SNAPSHOT is a
copy, or the old file after a save. :PENDING is mapped while a copy is made.
:DIRECT is mapped with no copy; changes are caught but not kept out."
  (tuatara.buffer:buffer-local buffer :file-isolation :memory))

(defun file-disk-state (buffer)
  "What has become of BUFFER's file on disk, as CHECK-FILE last saw it. NIL
means it is as the buffer read or saved it. :CHANGED means another program
changed or replaced it, the buffer's text being safe. :DELETED means it is
gone. :STALE means it was rewritten in place while the buffer still read its
octets from it, so that the text can no longer be trusted (the buffer is
read-only until reverted)."
  (tuatara.buffer:buffer-local buffer :disk-state))

(defun open-examined (dirfd octets flags path &key (accept '(:regular)) safe (operation "open") (wanted "a file"))
  "A descriptor for the entry whose name is OCTETS in the directory open as
DIRFD (+AT-FDCWD+ for a name from the current directory, or a whole path),
opened with FLAGS, never as a terminal that would take this program as its
own. A symbolic link is followed unless FLAGS hold O_NOFOLLOW.
The entry is first only named (O_PATH), which opens nothing, and examined.
When it is not of a kind ACCEPT lists (as STAMP-KIND gives them) it is refused
unopened, a FILE-SYSTEM-ERROR saying for OPERATION it is not WANTED. So a named
pipe is never waited on and a device never woken (a serial line's control
lines, a tape's position, stay as they were). Then that very file is opened,
through /proc/self/fd, so that what is opened is what was examined even when
the name is changed meanwhile. With SAFE, its access time is left alone where
the system allows (your own files). PATH names it in messages."
  (multiple-value-bind (handle errno)
      (openat-octets dirfd octets (logior +o-path+ +o-cloexec+ (logand flags +o-nofollow+)))
    (unless handle (fail operation path errno))
    (unwind-protect
         (let* ((stamp (fd-stamp handle path))
                (kind (stamp-kind stamp))
                (nofollow (logand flags +o-nofollow+))
                (flags (logior (logandc2 flags +o-nofollow+) +o-cloexec+ sb-posix:o-noctty)))
           (unless (member kind accept)
             (error 'file-system-error :operation operation :path path
                                       :reason (format nil "it is ~a, not ~a" (kind-words kind) wanted)))
           (flet ((try (flags)
                    (if (proc-fd-available-p)
                        (handler-case (sb-posix:open (format nil "/proc/self/fd/~d" handle) flags)
                          (sb-posix:syscall-error (e) (values nil (sb-posix:syscall-errno e))))
                        ;; no /proc: the name opened again, and what it opens checked to be what was examined
                        (multiple-value-bind (fd errno) (openat-octets dirfd octets (logior flags nofollow))
                          (cond ((null fd) (values nil errno))
                                ((let ((now (tuatara.runtime:ignoring-errors-reported ("examining ~a" path)
                                              (fd-stamp fd path))))
                                   (same-stamped-file-p now stamp))
                                 fd)
                                (t (sb-posix:close fd)
                                   (error 'file-system-error :operation operation :path path
                                                             :reason "it was replaced while it was opened")))))))
             (multiple-value-bind (fd errno) (try (if safe (logior flags +o-noatime+) flags))
               ;; another's file: its access time cannot be kept, it is read all the same, but with :KEEP-TIMES
               ;; only where its drive keeps no access times
               (when (and (null fd) safe (eql errno sb-posix:eperm))
                 (when (and (eq safe :keep-times) (not (times-kept-p handle (eq kind :directory))))
                   (error 'file-system-error :operation operation :path path
                                             :reason "it is another's, and reading it would change its access time"))
                 (multiple-value-setq (fd errno) (try flags)))
               (or fd (fail operation path errno)))))
      (sb-posix:close handle))))

(defun times-kept-p (fd directory)
  "True when reading the file open as file descriptor (FD), a DIRECTORY when
that is true, changes no access time whoever owns it: its drive is mounted
read-only or keeps no access times (noatime, or nodiratime for a directory)."
  (let ((flags (first (statvfs-fields fd 72))))
    (and flags (or (logtest flags 1) (logtest flags 1024) (and directory (logtest flags 2048))))))

(defun open-for-reading (path safe &key (accept '(:regular :directory)) (operation "open") (wanted "a file")
                                        (follow t) arriving)
  "A descriptor for reading the file at PATH, a symbolic link followed (but
for one at PATH itself without FOLLOW, which is then refused as no file),
when it is of a kind ACCEPT lists (a file or a directory as standard):
anything else, a named pipe or a device, is refused without being opened, a
FILE-SYSTEM-ERROR saying for OPERATION it is not WANTED (OPEN-EXAMINED).
With SAFE, its access time is left alone where the system allows (your
own files); with SAFE :KEEP-TIMES, another's is refused as well, unless its
drive keeps no access times (TIMES-KEPT-P). Refused for a file still arriving
\(REFUSE-ARRIVING-FILE), unless ARRIVING, for a caller that reads only the
parts that have come."
  (unless arriving
    (refuse-arriving-file path))
  (open-examined +at-fdcwd+ (tuatara.text:string-octets (native path))
                 (logior sb-posix:o-rdonly sb-posix:o-nonblock (if follow 0 +o-nofollow+))
                 path :accept accept :safe safe :operation operation :wanted wanted))

(defun let-reading-be-seen (fd stamp)
  "Let reading from the file open as file descriptor (FD) change its access
time again, as any program's reading does, FD opened with access times left
alone (OPEN-FOR-READING :SAFE) and STAMP its stamp; not for a file with
another name, which may be evidence under it."
  (when (<= (stamp-nlink stamp) 1)
    (let ((flags (sb-posix:fcntl fd sb-posix:f-getfl)))
      (when (logtest flags +o-noatime+)
        (sb-posix:fcntl fd sb-posix:f-setfl (logandc2 flags +o-noatime+))))))

(defgeneric host-visit-safely-reason (host path &optional stamp usual)
  (:documentation "Why the file at PATH, about to be visited and not asked to be visited safely,
is to be all the same, a phrase, or NIL, and as a second value the kind of
reason it is, a keyword (SAFE-VISIT-KIND), or NIL; STAMP, when given, is its
stamp, by which another name it has may be told. USUAL is true when the file
is read again for a buffer taken out of its safe visit (END-SAFE-VISIT): only
a reason that would have kept it in counts then.")
  (:method ((host tuatara.runtime:host) path &optional stamp usual)
    (declare (ignore path stamp usual))
    nil))

(defgeneric host-check-visiting (host path)
  (:documentation "Signal an error saying why when the file at PATH is not to be visited at all,
safely or not, before anything on the way there is looked at but by its name.")
  (:method ((host tuatara.runtime:host) path)
    (declare (ignore path))
    nil))

(defun decision-on-file (fd path stamp usual)
  "Why the file open as file descriptor (FD) is to open safely, by where it
really is and its STAMP (HOST-VISIT-SAFELY-REASON, USUAL as there), else by
PATH as written, as (KIND . WORDS), or NIL; a check that fails is answered by
a phrase saying so, of the kind :CHECK-FAILED, so that the file opens safely,
and is told in the debug log."
  (flet ((reason (path)
           (multiple-value-bind (words kind) (host-visit-safely-reason tuatara.runtime:*host* path stamp usual)
             (and words (cons kind words)))))
    (handler-case (let ((real (fd-real-path fd)))
                    (or (reason (or real path))
                        (and real (string/= real (native path)) (reason path))))
      (error (condition)
        (tuatara.runtime:debug-report :file "whether ~a opens safely could not be told, so it does: ~a"
                                      (native path) (tuatara.runtime:failure-words condition))
        (cons :check-failed (format nil "the check whether it opens safely failed (~a)"
                                    (tuatara.runtime:condition-words condition)))))))

(define-record (opened-file (:constructor make-opened-file (rope mapping stamp isolation keeper class why))
                           (:copier nil))
  "A file's text as OPEN-FILE-TEXT opened it. ROPE is the text, MAPPING the
mapping it reads or NIL, and STAMP the file's stamp. ISOLATION says how the
text is kept from other programs' changes (see FILE-ISOLATION), and KEEPER
what keeps it so: the lease for :LEASED, the snapshot being made for
:PENDING (ATTEND tells it the buffer), else NIL. CLASS is the class of its
file system (FILE-SYSTEM-CLASS). WHY is the reason the file opened safely
though it was not asked to, as (KIND . WORDS) (SAFE-VISIT-KIND), or NIL."
  (rope nil :read-only t :documentation "The text of OPENED-FILE, a rope.")
  (mapping nil :read-only t :documentation "The mapping OPENED-FILE's rope reads, or NIL.")
  (stamp nil :read-only t :documentation "The stamp of the file OPENED-FILE was read from.")
  (isolation nil :read-only t
             :documentation "How OPENED-FILE's text is kept from other programs' changes (see FILE-ISOLATION).")
  (keeper nil :read-only t
          :documentation "What keeps OPENED-FILE's text so: the lease for :LEASED, the snapshot being made for :PENDING,
else NIL.")
  (class nil :read-only t :documentation "The class of the file system OPENED-FILE's file is on (FILE-SYSTEM-CLASS).")
  (why nil :read-only t
       :documentation "Why OPENED-FILE opened safely though it was not asked to, as (KIND . WORDS), or NIL."))

(defun leased-mapping (fd path stamp size place taken)
  "A lease held on the file at PATH, open as file descriptor (FD), of SIZE
octets at STAMP, with the mapping that reads it; a copy, if one is needed,
goes into the directory PLACE. NIL when no lease is granted or the file
cannot be mapped, FD left as it was. Once mapped, the mapping owns FD and
TAKEN, a function of no arguments, is called; should the lease not be kept
after that (no thread to watch it), the lease is given back, the mapping
closed with FD, and the error signalled."
  (when (take-read-lease fd)
    (let ((mapping (tuatara.runtime:ignoring-errors-reported ("mapping ~a" path)
                     (tuatara.text:map-fd fd size path)))
          (held nil))
      (if (null mapping)
          (release-lease fd)
          (progn
            (funcall taken)
            (unwind-protect (prog1 (hold-lease mapping fd path stamp place) (setf held t))
              (unless held
                (release-lease fd)
                (tuatara.text:close-mapping mapping))))))))

(defun memory-read-text (fd path size class)
  "The text of the file at PATH, open as FD, SIZE octets, read into memory, as a
rope. A file of a pseudo file system (CLASS :PSEUDO), whose size is not to be
trusted, is read to its end, but never past *MEMORY-READ-LIMIT*, an error; any
other only to SIZE, so that what a writer adds meanwhile is followed after."
  (let ((octets (if (eq class :pseudo)
                    (read-fd-octets fd :path path :size-hint (max 4096 (min size *memory-read-limit*))
                                       :most *memory-read-limit*)
                    (read-fd-start fd path size size))))
    (when (> (length octets) *memory-read-limit*)
      (error 'file-system-error :operation "read" :path path
                                :reason (format nil "it gives more than ~:d octets, the most read into memory"
                                                *memory-read-limit*)))
    (tuatara.text:octets->rope octets)))

(defun mapped-text (fd path stamp class safe keep)
  "The text of the large file at PATH, open as FD, with STAMP on a file system of
CLASS, mapped into memory and kept safe from what is written to the file as this
file's header says, SAFE as OPEN-FILE-TEXT has it. Four values: its rope, the
mapping, how it is kept (FILE-ISOLATION), and the lease or the copy being made
that keeps it, or NIL. KEEP is called once FD belongs to what is returned."
  (let ((size (stamp-size stamp)))
    (flet ((copies-directory () (if safe (cache-directory) (snapshot-directory path class :room size)))
           (mapped (copy control isolation)
             ;; the whole file read from COPY, a descriptor of its own
             (let ((mapping (tuatara.runtime:with-fd-closed-on-error (copy control path)
                              (tuatara.text:map-fd copy size path))))
               (values (tuatara.text:mapping-rope mapping) mapping isolation nil))))
      (let* ((lease (and *lease-large-files* (eq class :local)
                         (leased-mapping fd path stamp size (copies-directory) keep)))
             (clone (and (null lease) (not safe) (eq class :local) (try-clone fd path)))
             (mapping (and (null lease) (null clone)
                           (tuatara.runtime:ignoring-errors-reported ("mapping ~a" path)
                             (tuatara.text:map-fd fd size path)))))
        (cond (lease (values (tuatara.text:mapping-rope (lease-mapping lease)) (lease-mapping lease) :leased lease))
              (clone (mapped clone "the clone of ~a" :clone))
              (mapping
               (funcall keep)
               (let ((snapshot (and *snapshot-large-files* (not (read-only-mount-p fd))
                                    ;; no snapshot is no reason not to show the file
                                    (tuatara.runtime:ignoring-errors-reported ("starting a copy of ~a" path)
                                      (start-snapshot mapping fd path stamp (copies-directory))))))
                 (values (tuatara.text:mapping-rope mapping) mapping (if snapshot :pending :direct) snapshot)))
              ;; a file system that cannot map this file: map a copy instead, when copies are wanted
              (*snapshot-large-files* (mapped (copy-to-cache fd size path) "the copy of ~a" :snapshot))
              (t (error 'file-system-error :operation "map" :path path
                                           :reason "it could not be mapped into memory")))))))

(defun open-file-text (path &key safe usual)
  "The text of the file at PATH, as an OPENED-FILE. Refuses what is not a
regular file without opening it, so that a named pipe or a device is never
waited on or woken. See this file's header for which file gets which.
SAFE keeps the file system the file is on exactly as it was: no clone and
no copy is made beside the file (copies go to the cache directory), and its
access time is left alone where the system allows. Unless SAFE, whether the
file is to open safely all the same is asked (HOST-VISIT-SAFELY-REASON, USUAL
as there) with where it really is (links followed) and its stamp, and a
phrase answered makes the file opened SAFE, its access time never changed:
that phrase is the OPENED-FILE's WHY. What is opened is what is decided on,
however a link is changed meanwhile."
  (let ((fd (open-for-reading path t :accept '(:regular) :wanted "a file of text"))
        (keep-fd nil))
    (unwind-protect
         (let* ((first-stamp (fd-stamp fd path))
                (why (and (not safe) (decision-on-file fd path first-stamp usual)))
                (safe (or safe (and why t)))
                ;; a save in place cut short is put right before anything reads the file
                (stamp (if (recover-cut-short-save fd path :safe safe) (fd-stamp fd path) first-stamp))
                (class (file-system-class (fd-file-system fd)))
                (size (stamp-size stamp)))
           (unless safe (let-reading-be-seen fd stamp))
           (multiple-value-bind (rope mapping isolation keeper)
               (if (or (eq class :pseudo) (<= size *memory-read-limit*))
                   (values (memory-read-text fd path size class) nil :memory nil)
                   (mapped-text fd path stamp class safe (lambda () (setf keep-fd t))))
             (make-opened-file rope mapping stamp isolation keeper class why)))
      (unless keep-fd (sb-posix:close fd)))))

(defun take-opened-file (buffer opened)
  "Give BUFFER, whose text is now that of OPENED, an OPENED-FILE, what OPENED
says of its file: the mapping its text reads, its stamp, how its text is kept
\(FILE-ISOLATION), the class of its file system, its line ending, and its last
octets, to tell later whether it only grew (NOTE-FILE-TAIL)."
  (let ((rope (opened-file-rope opened)))
    (setf (tuatara.buffer:buffer-mapping buffer) (opened-file-mapping opened)
          (buffer-file-stamp buffer) (opened-file-stamp opened)
          (tuatara.buffer:buffer-local buffer :file-isolation) (opened-file-isolation opened)
          (tuatara.buffer:buffer-local buffer :file-class) (opened-file-class opened)
          (tuatara.buffer:buffer-line-ending buffer) (tuatara.buffer:detect-line-ending rope))
    (note-file-tail buffer rope)))

(defun discard-opened-file (opened)
  "Let go of OPENED, a file read but not taken (OPEN-FILE-TEXT): the copy of
it being made stopped, its lease and its mapping let go of once nothing reads
them."
  (let ((keeper (opened-file-keeper opened)))
    (typecase keeper
      (snapshot (tuatara.runtime:job-stop keeper))
      (lease (sb-thread:with-mutex (*lease-lock*)
               (lend-lease keeper)))))
  nil)

(defun settle-opened-file (opened buffer)
  "Have what keeps the text of OPENED, an OPENED-FILE, safe serve BUFFER when
BUFFER's text is read from it, what served its text before serving only that
text from then on (LEND-FILE-GUARDS); when BUFFER is NIL or its text is
another, OPENED is let go of (DISCARD-OPENED-FILE)."
  (cond ((and buffer
              (or (eq (tuatara.buffer:buffer-text buffer) (opened-file-rope opened))
                  (and (opened-file-mapping opened)
                       (eq (tuatara.buffer:buffer-mapping buffer) (opened-file-mapping opened)))))
         (lend-file-guards buffer)
         (attend (opened-file-keeper opened) buffer))
        (t (discard-opened-file opened))))

(defmacro taking-opened-file ((opened buffer) &body body)
  "Run BODY, which gives BUFFER, a place holding a buffer or NIL, the text of
OPENED, an OPENED-FILE, and what else is known of it (TAKE-OPENED-FILE), and
return what it returns. However BODY is left (an error, a refusal, C-g),
OPENED serves BUFFER from then on when BUFFER's text is OPENED's by then, and
is let go of when it is not (SETTLE-OPENED-FILE)."
  (let ((file (gensym "OPENED")))
    `(let ((,file ,opened))
       (unwind-protect (progn ,@body)
         (settle-opened-file ,file ,buffer)))))

(defconstant +binary-sample+ 65536
  "The octets at the start of a file looked at to tell whether it is binary.")

(defun binary-head-p (octets &optional (end (length octets)))
  "True when OCTETS below END, the first octets of a file (FILE-HEAD), say it
is binary: a null (NUL) octet among the first 64 KB of them (+BINARY-SAMPLE+),
as executables, archives and disk images have and text has not; NIL for no
octets. Opening a file, previewing it, searching files and keeping
directories read tell binary files alike by it."
  (and octets (find 0 octets :end (min end +binary-sample+)) t))

(defvar *file-heads* nil
  "While a file is visited (CALL-WITH-FILE-HEADS), the first octets of the
files read so far, each (PATH LIMIT SIZE OCTETS), in the car, so that each is
read once; NIL otherwise.")

(defun read-fd-start (fd path size limit &key past-size)
  "The first LIMIT octets, or all when there are fewer, of the file open as
file descriptor (FD) (PATH for messages) of SIZE octets, as the system
says; with PAST-SIZE, SIZE and one more, at least 8 KB, at most LIMIT, so
that a file larger than the system says (one in /proc) is seen to be."
  (let* ((octets (make-array (min limit (if past-size (max 8192 (1+ size)) size)) :element-type '(unsigned-byte 8)))
         (got (read-fd-at fd octets 0 :path path)))
    (if (= got (length octets)) octets (subseq octets 0 got))))

(defun read-file-head (path limit)
  "The first octets of the regular file at PATH, at most LIMIT (READ-FD-START),
and its size as a second value; opened as CALL-WITH-FILE opens it. NIL when it
is no regular file or cannot be read."
  (tuatara.runtime:ignoring-errors-reported ("reading the start of ~a" path)
    (handler-case (call-with-file path (lambda (fd path size)
                                         (values (read-fd-start fd path size limit :past-size t) size)))
      (file-system-error () nil))))

(defun file-head (path &optional (limit +binary-sample+))
  "The first octets of the regular file at PATH, at most LIMIT (64 KB as
standard, +BINARY-SAMPLE+), and its size as a second value: read without
changing its access time where the system allows, never from a named pipe
or a device (NIL for what is no regular file, or cannot be read). While a
file is visited (CALL-WITH-FILE-HEADS), a file's head is read once, however
many look at it: whether it is binary (BINARY-HEAD-P), its kind (OCTETS-KIND),
whether it is a PDF or a picture to show as such."
  (let* ((heads *file-heads*)
         (native (native path))
         (kept (and heads (find native (car heads) :key #'first :test #'string=))))
    (if (and kept (or (>= (second kept) limit) (< (length (fourth kept)) (second kept))))
        (let ((octets (fourth kept)))
          (values (if (> (length octets) limit) (subseq octets 0 limit) octets) (third kept)))
        (multiple-value-bind (octets size) (read-file-head native limit)
          (when (and heads octets)
            (push (list native limit size octets) (car heads)))
          (values octets size)))))

(defun call-with-file-heads (function)
  "Call FUNCTION, of no arguments, each file's first octets read once
meanwhile (FILE-HEAD), and return what it returns: around a visit, whose
views, binary test and kind all look at the same octets."
  (if *file-heads*
      (funcall function)
      (let ((*file-heads* (list '())))
        (funcall function))))

(define-record (listed (:constructor make-listed (name octets stamp used device target target-stamp
                                                &optional label target-failure unread))
                      (:copier nil))
  "An entry of a directory as LIST-DIRECTORY reads it."
  (name "" :read-only t
        :documentation "The entry's name, decoded as the display decodes text: an
octet that is no UTF-8 as its raw byte's character.")
  (octets nil :read-only t :documentation "The entry's name as the system has it, its octets.")
  (stamp nil :read-only t
         :documentation "The entry's STAMP, a symbolic link not followed; NIL when it could not be examined.")
  (used 0 :read-only t :documentation "The octets the entry takes on the disk.")
  (device nil :read-only t :documentation "For a device, the numbers it stands for, (MAJOR . MINOR); else NIL.")
  (target nil :read-only t :documentation "For a symbolic link, what it holds, decoded as the name is; else NIL.")
  (target-stamp nil :read-only t
                :documentation "For a symbolic link, the STAMP of what it leads
to, NIL when that is nowhere or could not be examined; else NIL.")
  (label nil :read-only t
         :documentation "What ls -l marks after the entry's permissions (ENTRY-LABEL):
#\\+, #\\. or NIL; NIL as well when not asked for.")
  (target-failure nil :read-only t
                  :documentation "For a symbolic link, why what it leads to could not be
examined, words; NIL when it was, or leads nowhere.")
  (unread nil :read-only t
          :documentation "For a symbolic link that was not followed, why, words
\(LINKS-UNREAD-REASON); else NIL."))

(setf (documentation 'make-listed 'function) "Return a LISTED entry with the given fields."
      (documentation 'listed-p 'function) "True when OBJECT is a LISTED entry.")

(defgeneric host-links-unread-reason (host directory)
  (:documentation "Why the symbolic links in DIRECTORY, a native name, are not to be read when
their names are listed or completed, in words, or NIL when they may be: to read
or follow a link changes its access time, which evidence must keep. When they may
be, a second value: a function that says in words why one link is not to be read
or followed, or returns NIL, as it may lead to a link that must be left alone, or
be another name of one; NIL when none can. It is called with the path of the link
and NIL, or with that of a link on its way and true.")
  (:method ((host tuatara.runtime:host) directory)
    (declare (ignore directory))
    nil))

(defvar *links-looked* nil
  "A cons whose car is what the host saw when LINKS-UNREAD-REASON last asked, shared
by the listings of one walk (WALK-DIRECTORY), or NIL outside one. What is written
in a walk is never told by it (*PLACES-LOOKED*).")

(defun links-unread-reason (directory)
  "Why the symbolic links in DIRECTORY, a native name, are not read where they are
only listed, in words, or NIL when they are; then, as a second value, the function
to ask of each before it is followed, or NIL when none need be
\(HOST-LINKS-UNREAD-REASON)."
  (let ((looked (or *links-looked* *places-looked* (list nil))))
    (multiple-value-bind (reason ask) (let ((*places-looked* looked))
                                        (host-links-unread-reason tuatara.runtime:*host* directory))
      (values reason (and ask (lambda (path led) (let ((*places-looked* looked)) (funcall ask path led))))))))

(defun links-followed-asker (directory ask)
  "A function called with the name of a link in DIRECTORY, a real path, and what the
link holds, both octets (the latter NIL when it cannot be read, or not before this
was asked): why the link is not to be followed, or NIL, as ASK says of a path
\(LINKS-UNREAD-REASON). It follows none: the names on the way are examined from the
first, each once for all the links of a listing, and at one that is a link too it
is left to ASK.
Complexity: O(1), and a look at the disk for each name on the way not met before."
  (let ((met (make-hash-table :test 'equal)))
    (labels ((way (path)
               (multiple-value-bind (reason found) (gethash path met)
                 (if found reason (setf (gethash path met) (look path)))))
             (look (path)
               (let* ((slash (position #\/ path :from-end t))
                      (name (subseq path (1+ (or slash -1)))))
                 (cond ((member name '("" ".") :test #'string=) (and slash (plusp slash) (way (subseq path 0 slash))))
                       ((and slash (plusp slash) (way (subseq path 0 slash))))
                       (t (let ((stamp (path-stamp path :follow nil :failure nil)))
                            (and stamp (eq :symlink (stamp-kind stamp)) (funcall ask path t))))))))
      (lambda (name target)
        (let ((words (and target (tuatara.text:octets-string target))) (from directory))
          (loop while (and words (uiop:string-prefix-p "../" words))
                do (setf words (subseq words 3) from (parent-path from)))
          (if (or (null words) (search "/../" (concatenate 'string "/" words "/")))
              ;; a .. after a name leads where that name does
              (funcall ask (entry-path directory name) nil)
              (way (if (uiop:string-prefix-p "/" words) words (path-join from words)))))))))

(defun stamp-when-settled (stamp)
  "STAMP, a directory's just taken or NIL, when it can tell later whether
anything in the directory was made, taken away or renamed since; NIL when it
changed within the last tenth of a second: a change within the same tick of
its file system's clock would not show."
  (and stamp (< (stamp-ctime stamp) (- (now-nanoseconds) 100000000)) stamp))

(defun list-directory (directory &key labels (links t) keep-times same-as)
  "The entries of DIRECTORY, those whose names start with a dot among them and
. and .. too, as LISTED entries in the order the system gives them, with
LABELS what ls -l marks after their permissions (LISTED-LABEL). Only the
directory is opened, without changing its access time where the system allows
\(your own directories); what is in it is examined, never opened, so that named
pipes and devices are safe to list, and nothing is mounted where an entry or a
link leads to an automount point (as under /net). With LINKS NIL no link is
read or followed, which would change its access time: its entry has no target.
Nor is one in a directory whose links are to be left alone, as those of evidence
\(LINKS-UNREAD-REASON, asked once, when a link is met), and one elsewhere that
leads to such a link is not followed: LISTED-UNREAD says why.
With KEEP-TIMES a directory that would have its access time changed is not
read at all (OPEN-FOR-READING). With SAME-AS, a stamp, the directory opened is
read only when it is the one that stamp was taken of (CHECK-SAME-AS). NIL, and
the reason as a second value, when it cannot be read. The third value is
DIRECTORY's own STAMP as its entries began to be read, to tell later by whether
one was made, deleted or renamed since (SAME-STATE-P); NIL when it changed only
just before (STAMP-WHEN-SETTLED)."
  (handler-case
      (let* ((fd (open-for-reading directory (if keep-times :keep-times t) :accept '(:directory)
                                   :wanted "a directory"))
             (entries '())
             (unread :unasked)
             (asker nil)
             (own (tuatara.runtime:with-fd-closed-on-error (fd "~a" directory)
                    (let ((stamp (fd-stamp fd directory)))
                      (check-same-as same-as stamp directory "list")
                      (stamp-when-settled stamp)))))
        (unwind-protect
             (map-directory-fd
              (lambda (octets)
                (push (multiple-value-bind (stamp used device) (statx-octets fd octets +at-symlink-nofollow+)
                        (let* ((kind (and stamp (stamp-kind stamp)))
                               (left (and links (eq kind :symlink)
                                          (if (eq unread :unasked)
                                              (let ((real (or (fd-real-path fd) directory)))
                                                (multiple-value-bind (reason ask) (links-unread-reason real)
                                                  (setf asker (and ask (links-followed-asker real ask))
                                                        unread reason)))
                                              unread)))
                               ;; one of several names may have one that is not to be read: asked before it is
                               (several (and asker (eq kind :symlink) (> (stamp-nlink stamp) 1)))
                               (left (or left (and several (funcall asker octets nil))))
                               (held (and links (eq kind :symlink) (null left) (link-octets fd octets)))
                               (why (or left (and asker (eq kind :symlink) (not several) (funcall asker octets held))))
                               (link (and links (eq kind :symlink) (null why)))
                               (target (and link held)))
                          (multiple-value-bind (target-stamp target-used target-device errno)
                              (and link (statx-octets fd octets 0))
                            (declare (ignore target-used target-device))
                            (make-listed (tuatara.text:octets-string octets) octets stamp (or used 0)
                                         (and (member kind '(:character-device :block-device)) device)
                                         (and target (tuatara.text:octets-string target))
                                         target-stamp
                                         (and labels stamp (entry-label fd octets))
                                         (and errno (not (errno-missing-p errno)) (errno-reason errno))
                                         why))))
                      entries))
              fd directory)
          (sb-posix:close fd))
        (values (nreverse entries) nil own))
    (file-system-error (e) (values nil (file-system-error-reason e)))))

(defun directory-names (directory &key (keep (constantly t)) limit)
  "The names of the entries of DIRECTORY, hidden ones included but not . and
.., in the order the system gives them, each a string (an octet that is no
UTF-8 as its raw byte's character); only those whose octets KEEP, a
predicate, takes, and with LIMIT the first LIMIT of those, nothing read after
them. Nothing in it is examined, so that a large directory, or one on a slow
drive, is read in one pass over its names. NIL, and the reason and the errno as
a second and third value, when it cannot be read."
  (handler-case
      (let ((fd (open-for-reading directory t :accept '(:directory) :wanted "a directory"))
            (names '()) (count 0))
        (unwind-protect
             (block reading
               (map-directory-fd (lambda (octets)
                                   (when (and limit (>= count limit)) (return-from reading))
                                   (unless (or (dot-entry-name-p octets) (not (funcall keep octets)))
                                     (incf count)
                                     (push (tuatara.text:octets-string octets) names)))
                                 fd directory))
          (sb-posix:close fd))
        (nreverse names))
    (file-system-error (e) (values nil (file-system-error-reason e) (file-system-error-errno e)))))

(defun directory-entries (directory &key stamps (order #'string<) (links t) keep-times same-as)
  "The entries of DIRECTORY, hidden ones included, sorted by name with ORDER (a
predicate of two names, STRING< as standard). They are lists of the name (an
octet that is no UTF-8 as its raw byte's character), the kind (as STAMP-KIND
gives it, following symbolic links; :SYMLINK for one that leads nowhere or was
not read, as in evidence), the size in octets and the entry's own kind
\(:SYMLINK for a link, whatever it leads to; :OTHER when it could not be
examined). With STAMPS they hold the STAMP of what it leads to (NIL when it
could not be examined). Read as LIST-DIRECTORY reads it: only the directory is
opened, so named pipes and devices in it are safe to list, and nothing is
examined twice. With LINKS NIL no link is read or followed, and its kind and
stamp are its own. With KEEP-TIMES and SAME-AS, as LIST-DIRECTORY has them.
NIL, and the reason as a second value, when it cannot be read; the third value
is DIRECTORY's own STAMP, as LIST-DIRECTORY gives it."
  (multiple-value-bind (listed reason read-at)
      (list-directory (native (directory-pathname directory)) :links links :keep-times keep-times
                                                                        :same-as same-as)
    (values (sort (loop for entry in listed
                        for octets = (listed-octets entry)
                        unless (dot-entry-name-p octets)
                          collect (let* ((own (listed-stamp entry))
                                         (stamp (if (and own (eq (stamp-kind own) :symlink))
                                                    (or (listed-target-stamp entry) own)
                                                    own))
                                         (fields (list (listed-name entry) (if stamp (stamp-kind stamp) :other)
                                                       (and stamp (stamp-size stamp))
                                                       (if own (stamp-kind own) :other))))
                                    (if stamps (append fields (list stamp)) fields)))
                  order :key #'first)
            reason
            read-at)))

(defun call-with-entry (directory octets function)
  "Call FUNCTION with a descriptor open on the file whose name is OCTETS in
DIRECTORY, a symbolic link followed, the file's name as text and its size;
closed after, whatever FUNCTION returns. Its access time is left alone where
the system allows (your own files). What is not a regular file is refused
without being opened (OPEN-EXAMINED), so that a named pipe or a device is
never read: a FILE-SYSTEM-ERROR, as for a file that cannot be read."
  (let* ((path (path-join directory (tuatara.text:octets-string octets)))
         (dirfd (open-for-reading directory t :accept '(:directory) :wanted "a directory")))
    (unwind-protect
         (let ((fd (open-examined dirfd octets (logior sb-posix:o-rdonly sb-posix:o-nonblock) path
                                  :safe t :wanted "a file of text")))
           (unwind-protect (funcall function fd path (stamp-size (fd-stamp fd path)))
             (sb-posix:close fd)))
      (sb-posix:close dirfd))))

(defun call-with-file (path function &key (operation "open") (follow t) same-as)
  "Call FUNCTION with a descriptor open on the file at PATH, its name and its
size, as CALL-WITH-ENTRY does: its access time left alone where the system
allows, and what is not a regular file refused unopened (a FILE-SYSTEM-ERROR
saying OPERATION, \"copy\" say, could not be done). With FOLLOW NIL a symbolic
link at PATH itself is refused too, never followed: for a file a program shut
in the sandbox wrote, which could have made it a link to any file of yours.
With SAME-AS, a stamp, the file opened is refused unless it is the file that
stamp was taken of (SAME-STAMPED-FILE-P): one put in its place meanwhile is
not read."
  (let ((fd (open-for-reading path t :accept '(:regular) :operation operation :follow follow)))
    (unwind-protect
         (let ((stamp (fd-stamp fd path)))
           (check-same-as same-as stamp path operation)
           (funcall function fd path (stamp-size stamp)))
      (sb-posix:close fd))))

(defun fd-octets (fd path size &optional limit too-large)
  "The octets of the file open as file descriptor (FD), PATH's, of SIZE
octets, read whole from its start. With LIMIT, a FILE-SYSTEM-ERROR when it
has more than LIMIT octets, as SIZE says or as it turns out when read, no
more than that read; with TOO-LARGE, a function of that size, what it
returns instead."
  (flet ((too-large (size)
           (return-from fd-octets
             (if too-large
                 (funcall too-large size)
                 (error 'file-system-error :operation "read" :path path
                                           :reason (format nil "it is larger than ~:d octets" limit))))))
    (when (and limit (> size limit)) (too-large size))
    (sb-posix:lseek fd 0 sb-posix:seek-set)
    (let ((octets (read-fd-octets fd :path path :size-hint size :most limit)))
      (when (and limit (> (length octets) limit)) (too-large (length octets)))
      octets)))

(defun file-octets (path &key limit (follow t) same-as)
  "The octets of the file at PATH, read whole (CALL-WITH-FILE, which takes
FOLLOW and SAME-AS): its name taken as it is, a [ or * in it only a character. With
LIMIT, a FILE-SYSTEM-ERROR for a file of more octets than that (FD-OCTETS)."
  (call-with-file path (lambda (fd name size) (fd-octets fd name size limit)) :follow follow :same-as same-as))

(defun file-text (path &key limit too-large (missing nil missing-p) (replacement #\?) (follow t))
  "The text of the file at PATH, read whole as UTF-8 (CALL-WITH-FILE), its
name taken as it is, each octet that is not UTF-8 read as the character
REPLACEMENT (? as standard). With LIMIT, a file of more octets than that is
not read: what TOO-LARGE, a function of the file's name and its size, returns
is returned instead, or without TOO-LARGE a FILE-SYSTEM-ERROR says so. With
MISSING, that is returned when there is no file at PATH, rather than an
error. With FOLLOW NIL, a symbolic link at PATH is refused, never followed,
however it came there (CALL-WITH-FILE)."
  (let ((opened nil))
    (handler-bind ((file-system-error
                     (lambda (condition)
                       (when (and missing-p (not opened)
                                  (errno-missing-p (file-system-error-errno condition)))
                         (return-from file-text missing)))))
      (call-with-file path
                      (lambda (fd name size)
                        (setf opened t)
                        (tuatara.text:lenient-string
                         (fd-octets fd name size limit
                                    (and too-large
                                         (lambda (size) (return-from file-text (funcall too-large name size)))))
                         :replacement replacement))
                      :follow follow))))

(defun map-file-lines (function path &key longest too-long missing replacement base (piece (* 256 1024)))
  "Call FUNCTION with each line of the file at PATH, in order: the line as a
string, without its line end (a newline), and true when a line end follows it,
which only the last may lack. An octet that is not UTF-8 is read as its raw
byte's character, so that a file name among the lines is told exactly, or as
REPLACEMENT, a character; with BASE, a line all ASCII is a base string, which
takes a quarter of the memory (OCTETS-STRING). The file is read PIECE octets at
a time, its access time left alone where the system allows, so that a file of
any size takes the memory of a piece and the line at hand: FUNCTION may keep
what it needs of each line and let the rest go. With LONGEST, a line of more
octets than that is an error before it is held whole; or, with TOO-LONG, a
function of no arguments, it is called for that line, which is passed over, and
the reading goes on. True once read; with
MISSING true, NIL and FUNCTION never called when there is no such file, else an
error. Only what the file held when it was opened is read. Complexity: O(the
file's size)."
  (let ((opened nil))
    (handler-bind ((file-system-error
                     (lambda (condition)
                       (when (and missing (not opened)
                                  (errno-missing-p (file-system-error-errno condition)))
                         (return-from map-file-lines nil)))))
      (call-with-file
       path
       (lambda (fd name size)
         (setf opened t)
         (let ((piece (make-array piece :element-type '(unsigned-byte 8)))
               (filled 0) (offset 0)
               ;; true while in a line passed over, what was read of it let go
               (passing nil))
           (flet ((give (start end ended)
                    (cond ((shiftf passing nil))
                          ((not (and longest (> (- end start) longest)))
                           (funcall function
                                    (tuatara.text:octets-string piece :start start :end end :replacement replacement
                                                                      :base base)
                                    ended))
                          (too-long (funcall too-long))
                          (t (error 'file-system-error
                                    :operation "read" :path name
                                    :reason (format nil "a line of it is longer than ~:d octets" longest))))))
             (loop
               (when (= filled (length piece))
                 (cond ((or passing (and longest (> filled longest)))
                        (unless passing (give 0 filled nil))
                        (setf passing t filled 0))
                       ;; a line longer than a piece: room for it
                       (t (setf piece (replace (make-array (* 2 (length piece)) :element-type '(unsigned-byte 8))
                                               piece)))))
               (let ((got (read-fd-at fd piece offset :start filled :path name
                                      :end (min (length piece) (+ filled (- size offset))))))
                 (incf offset got)
                 (let ((end (+ filled got)) (start 0))
                   (loop for newline = (position 10 piece :start filled :end end)
                         while newline
                         do (give start newline t)
                            (setf start (1+ newline) filled (1+ newline)))
                   (when (zerop got)
                     (when (or passing (< start end)) (give start end nil))
                     (return t))
                   (replace piece piece :start2 start :end2 end)
                   (setf filled (- end start))))))))))))

(defun read-entry-start (directory octets limit)
  "The first LIMIT octets, or all when there are fewer, of the file whose name is
OCTETS in DIRECTORY, a symbolic link followed; the file's size as a second
value. Opened as CALL-WITH-ENTRY opens it: its access time left alone where the
system allows, and what is not a regular file refused unread."
  (call-with-entry directory octets
                   (lambda (fd path size) (values (read-fd-start fd path size limit) size))))

(defun read-line-bounded (stream most)
  "The next line of STREAM without its line end, or NIL at its end: its first
MOST characters, and true as a second value when it was longer, the rest of
it read and let go."
  (let ((out (make-string-output-stream)) (count 0))
    (loop (let ((c (read-char stream nil)))
            (cond ((and (null c) (zerop count)) (return nil))
                  ((or (null c) (char= c #\Newline))
                   (return (values (get-output-stream-string out) (> count most))))
                  (t (when (< count most) (write-char c out))
                     (incf count)))))))

(defun read-stream-octets (stream &key limit cancel wipe drain seconds)
  "Everything STREAM gives, a stream on a pipe or a file nothing has been read
from yet (a program's output), as one vector of octets (READ-OUTPUTS). With
LIMIT, reading stops once more than LIMIT octets came: NIL, and true as a
second value; with DRAIN too, it goes on to the end of STREAM, what comes
past LIMIT let go, and the first LIMIT octets are given, true as a second
value (what a program says of itself, never left unread for it to wait on).
CANCEL, a cons, stops reading when its car turns true, while it waits too:
what was read so far, and true as a third value. SECONDS, when given, is how
long it reads at most: what was read by then, and true as a fourth value. With
WIPE, every piece read is filled with zeros once the vector holds it, or once
it is let go, so that what was read is left only in the vector given."
  (multiple-value-bind (outputs over late cancelled)
      (read-outputs (list (sb-sys:fd-stream-fd stream)) (list limit) (list drain)
                    :cancel cancel :wipe wipe :deadline (and seconds (tuatara.runtime:deadline-in seconds)))
    (values (first outputs) (first over) cancelled (and late (not cancelled)))))

(defun copy-descriptor (input output &key (path "standard input") limit cancel wipe)
  "Copy everything the open descriptor INPUT gives, to its end, to the open
descriptor OUTPUT a block at a time, never more than a block in memory.
Returns how many octets were copied; with LIMIT, the copy stops once more
than LIMIT came, true then as a second value; CANCEL, a cons, stops it when
its car turns true, while it waits too, true then as a third value. With
WIPE, the block is filled with zeros however the copy ends, so that nothing
copied is left in memory (decrypted text). Waits: call it from a thread
doing work in the background; in a job, asking it to stop ends the copy,
whether INPUT waits to give more or always has more (a pipe that never
ends)."
  (let ((block (make-array (* 1024 1024) :element-type '(unsigned-byte 8)))
        (size 0))
    (unwind-protect
         ;; asked before every block, as an input that always has more is never waited for
         (loop (tuatara.runtime:job-check-stop)
               (when (and cancel (car cancel)) (return (values size nil t)))
               (when (plusp (poll-fd input +pollin+ 1000))
                 (let ((got (read-fd-into input block :path path)))
                   (when (zerop got) (return size))
                   (when (and limit (> (+ size got) limit)) (return (values size t nil)))
                   (write-octets output block :end got :path path)
                   (incf size got))))
      (when wipe (fill block 0)))))

(defun copy-descriptor-to-scratch (input &key (path "standard input"))
  "Copy everything the open descriptor INPUT gives, to its end, into a new file
with no name in the cache directory (OPEN-SCRATCH-FILE), so that its size is
bounded by the disk and not by memory (COPY-DESCRIPTOR). Returns the
descriptor of that file and the octets it holds, as two values. Waits: call
it from a thread doing work in the background; in a job, asking it to stop
ends the copy, whether INPUT waits to give more or always has more (a pipe
that never ends)."
  (let ((fd (open-scratch-file (cache-directory)))
        (done nil))
    (unwind-protect
         (let ((size (copy-descriptor input fd :path path)))
           (setf done t)
           (values fd size))
      (unless done (tuatara.runtime:close-fd-quietly fd "the copy of ~a" path)))))

(defun scratch-file-text (fd size path)
  "The text of the file open as file descriptor (FD) of SIZE octets
\(COPY-DESCRIPTOR-TO-SCRATCH), as two values: a rope, and the mapping it
reads, or NIL. One of at most *MEMORY-READ-LIMIT* octets is read into
memory and FD closed; a larger one is mapped, as a large file is, and the
mapping owns FD from then on. FD is closed when it cannot be read or mapped."
  (if (<= size *memory-read-limit*)
      (unwind-protect
           (progn (sb-posix:lseek fd 0 sb-posix:seek-set)
                  (values (tuatara.text:octets->rope (read-fd-octets fd :path path :size-hint size)) nil))
        (tuatara.runtime:close-fd-quietly fd "the copy of ~a" path))
      (let ((mapping nil))
        (unwind-protect (setf mapping (tuatara.text:map-fd fd size path))
          (unless mapping
            (tuatara.runtime:close-fd-quietly fd "the copy of ~a" path)))
        (values (tuatara.text:mapping-rope mapping) mapping))))

(defun buffer-file-stamp (buffer)
  "The stamp (PATH-STAMP) BUFFER's file had when it was last read or saved, by
which a change on disk and the same file under another name are known; NIL
for a buffer whose file was not there."
  (tuatara.buffer:buffer-local buffer :file-stamp))

(defun (setf buffer-file-stamp) (stamp buffer)
  "Note STAMP as that of BUFFER's file as just read or saved (BUFFER-FILE-STAMP)."
  (setf (tuatara.buffer:buffer-local buffer :file-stamp) stamp))

(defun note-file-renamed (buffer)
  "Note the stamp of BUFFER's file again once it has been renamed, its
contents untouched: a rename moves the file's change time (ctime), which
alone would make a buffer that reads the file's own octets stale
\(DISK-STATUS). Nothing is noted when the file is another one, or its size or
modification time changed too."
  (let* ((recorded (buffer-file-stamp buffer))
         (path (tuatara.buffer:buffer-file buffer))
         (now (and recorded path (path-stamp path :failure nil))))
    (when (and now (same-content-p recorded now))
      (setf (buffer-file-stamp buffer) now))))

(defun buffer-for-file (path &key except safe)
  "The buffer visiting the file at PATH, other than EXCEPT, found by the file
itself and not by the name: x, ./x and a/../x are one file and have one
buffer. NIL when there is none. A buffer visiting PATH under that very name
is the one, whatever SAFE says: kill it to open the file safely. A file with
two names (a link) shares a buffer between them only as far as that is safe.
A buffer opened safely (evidence, a safe directory, or asked) is the one for
both names. One that is not is never given to the other name when it is
asked SAFE, or when HOST-VISIT-SAFELY-REASON says it is to be visited safely;
that name gets a buffer of its own. One stat of PATH, none of the buffers
\(their STAMP is kept)."
  (let ((path (visited-path path)))
    (or (find-if (lambda (buffer) (and (not (eq buffer except)) (equal (tuatara.buffer:buffer-file buffer) path)))
                 tuatara.buffer:*buffers*)
        (let ((stamp (path-stamp path :failure nil)))
          (when stamp
            (let ((same (remove-if-not
                         (lambda (buffer)
                           (and (not (eq buffer except)) (tuatara.buffer:buffer-file buffer)
                                (same-stamped-file-p stamp (buffer-file-stamp buffer))))
                         tuatara.buffer:*buffers*)))
              (or (find-if #'safe-visit-p same)
                  (and same
                       (not (or safe
                                (tuatara.runtime:ignoring-errors-reported ("asking whether to visit ~a safely" path)
                                  (host-visit-safely-reason tuatara.runtime:*host* path))))
                       (first same)))))))))

(defun visited-path (path)
  "PATH as a file is visited under: expanded, and, when it has a .. in it, as
the file system leads (REAL-PATH-SO-FAR), so that it is named as the file
is, not as a link made the way back look."
  (let ((path (expand-path path)))
    (if (find-if (lambda (part) (member part '(:up :back))) (pathname-directory path))
        (expand-path (real-path-so-far (native path)))
        path)))

(defun file-writable-p (path)
  "True when this user may write the file at PATH: the file itself when it is
there, else a new file made in the nearest directory above it that is there
\(NEAREST-DIRECTORY). Told by what is known now, nothing waited for: what
writes it asks again."
  (if (path-stamp path)
      (writable-p path :wait nil)
      (writable-p (nearest-directory path) :wait nil)))

(defun nearest-directory (path &key including-self)
  "The nearest directory above PATH that is there, a native name ending in /;
with INCLUDING-SELF, PATH itself when it is a directory that is there."
  (if (and including-self (eq (path-kind path) :directory))
      (concatenate 'string (string-right-trim "/" (native path)) "/")
      (loop for directory = (parent-path path) then (parent-path directory)
            until (or (top-path-p directory) (path-stamp directory))
            finally (return directory))))

(defun forget-visit (buffer)
  "Take away BUFFER, made for a visit that did not come to its end and seen by
nobody: killed as a buffer of no file, so that nothing kept for the file (its
auto-saved copy, the place in it) is taken for left or done with."
  (setf (tuatara.buffer:buffer-file buffer) nil)
  (tuatara.runtime:ignoring-errors-and-stops ("taking away ~a" (tuatara.buffer:buffer-name buffer))
    (tuatara.buffer:kill-buffer buffer)))

(defmacro forgetting-visit-unless-done ((buffer &key (when t)) &body body)
  "Run BODY, a part of a visit, and return what it returns. When BODY is left
before its end (an error, a refusal, C-g), the buffer in the place BUFFER, if
there is one, is taken away (FORGET-VISIT), so that the next visit of its file
makes its own; not when WHEN is false, as for a buffer that was there already."
  (let ((done (gensym "DONE")))
    `(let ((,done nil))
       (unwind-protect (multiple-value-prog1 (progn ,@body) (setf ,done t))
         (when (and (not ,done) ,buffer ,when) (forget-visit ,buffer))))))

(defun visit-file (path &key safe)
  "The buffer visiting the file at PATH, made if no live buffer does: its text
kept safe from other programs (OPEN-FILE-TEXT); for a file not there yet, an
empty buffer that saving will create. A new buffer is passed to
TUATARA.BUFFER:*FIND-FILE-FUNCTIONS*, which give it its major mode, unless SAFE:
then the buffer is read-only, no mode and no hook sees it, and the file
system the file is on is left as it was. The buffer is read-only too when you
may not write the file, or, for a file not there yet, make it and the
directories it needs in the nearest directory that is there
\(\\[read-only-mode] makes it editable). A file not asked to be visited SAFE
is all the same when HOST-VISIT-SAFELY-REASON gives one, kept for
SAFE-VISIT-REASON. Returns the buffer, and true as a second value when a
buffer visited the file already (it comes as it is). When the visit fails or
is stopped, no buffer of it is left."
  (host-check-visiting tuatara.runtime:*host* path)
  (let* ((path (visited-path path))
         (existing (buffer-for-file path :safe safe)))
    (if existing
        (values existing t)
        (with-places-looked-at-once ()
          (let* ((name (tuatara.buffer:unique-buffer-name (native-file-name path)))
                 (buffer nil)
                 (why nil)
                 (there (path-stamp path)))
            (when (and safe (null there))
              (error 'file-system-error :operation "open" :path path :reason "there is no such file"))
            (forgetting-visit-unless-done (buffer)
              (flet ((make (&rest text)
                       ;; read-only and safe from the moment it can be found, before anything else is done with it
                       (sb-sys:without-interrupts
                         (setf buffer (apply #'tuatara.buffer:make-buffer name :file path text))
                         (when safe
                           (setf (tuatara.buffer:buffer-read-only-p buffer) t
                                 (safe-visit-p buffer) (or why t))))))
                (if there
                    (let ((opened (open-file-text path :safe safe)))
                      (setf why (opened-file-why opened)
                            safe (or safe (and why t)))
                      (taking-opened-file (opened buffer)
                        (make :text (opened-file-rope opened))
                        (take-opened-file buffer opened)))
                    (make)))
              (unless safe
                (unless (file-writable-p path)
                  (setf (tuatara.buffer:buffer-read-only-p buffer) t))
                (tuatara.runtime:run-hook tuatara.buffer:*find-file-functions* buffer)))
            (values buffer nil))))))

(defconstant +tail-sample+ 4096
  "Octets of the end of a file kept when it is read or saved, to recognise it
later as the same file grown by appending (APPEND-FROM-DISK).")

(defun note-file-tail (buffer rope)
  "Keep the last octets of ROPE, the text of BUFFER's file as read or saved, for APPEND-FROM-DISK."
  (let ((size (tuatara.text:rope-octet-length rope)))
    (setf (tuatara.buffer:buffer-local buffer :file-tail)
          (tuatara.text:rope-octets rope :start (max 0 (- size +tail-sample+)) :end size))))

(defun safe-visit-p (buffer)
  "True when BUFFER visits its file safely (VISIT-FILE's SAFE)."
  (and (tuatara.buffer:buffer-local buffer :safe-visit) t))

(defun (setf safe-visit-p) (value buffer)
  "Have BUFFER visit its file safely (SAFE-VISIT-P) when VALUE is true: T, or
why when that was not asked for, a phrase (SAFE-VISIT-REASON) or (KIND . WORDS)
with its kind too (SAFE-VISIT-KIND); as usual when it is NIL."
  (setf (tuatara.buffer:buffer-local buffer :safe-visit) value))

(defun safe-visit-reason (buffer)
  "Why BUFFER visits its file safely although that was not asked for, a phrase
\(HOST-VISIT-SAFELY-REASON), or NIL."
  (let ((safe (tuatara.buffer:buffer-local buffer :safe-visit)))
    (cond ((stringp safe) safe)
          ((consp safe) (cdr safe)))))

(defun safe-visit-kind (buffer)
  "The kind of reason BUFFER visits its file safely for although that was not
asked for, a keyword the host gave with it (HOST-VISIT-SAFELY-REASON): the
defaults give :EVIDENCE for a file in an evidence directory, :SECOND-NAME for
one with another name that may be in one, :HELD for one that cannot be told to be
in none, :UNTRUSTED and :BINARY; and
:CHECK-FAILED when the check could not be made. NIL when there is none, or
none was given."
  (let ((safe (tuatara.buffer:buffer-local buffer :safe-visit)))
    (and (consp safe) (car safe))))

(defun end-safe-visit (buffer)
  "Make BUFFER, visiting its file safely, visit it as usual from now on
\(VISIT-FILE): read-only only when this user may not write the file, or, for a
file not there, make it in its directory. One whose text is stale
\(NOTE-DISK-STATUS) stays read-only until it is read again. Its text stays as
it was read, kept from other programs' changes as before, and each time its
file is read again it stays as usual, unless the file is to open safely for a
reason that would have kept it so (HOST-VISIT-SAFELY-REASON). Returns BUFFER."
  (let* ((path (tuatara.buffer:buffer-file buffer))
         (read-only (and path (not (file-writable-p path)))))
    (setf (safe-visit-p buffer) nil
          (tuatara.buffer:buffer-local buffer :safe-visit-ended) t)
    (if (eq (file-disk-state buffer) :stale)
        (setf (tuatara.buffer:buffer-local buffer :read-only-before-stale) read-only)
        (setf (tuatara.buffer:buffer-read-only-p buffer) read-only))
    buffer))

;;; Noticing changes on disk

(defun disk-status (buffer recorded now)
  "How BUFFER's file on disk, now at stamp NOW (NIL when there is none),
compares with RECORDED, the stamp of what the buffer read or saved. :SAME
means no change. :CHANGED means another program replaced or rewrote it, the
buffer's text being safe. :STALE means it was rewritten in place while the
buffer still reads its octets from it, so that the text shown can no longer
be trusted. :DELETED means it is gone.
For a buffer that reads its file's own octets, the file's change time (ctime)
counts too: a program can write the file in place at its size and set its
modification time back, but not its ctime, so that is :STALE as well; a
change of permissions alone is then :STALE too, until the file is read again.
The files of pseudo file systems (/proc, /sys) change as they are read, and
count as :SAME."
  (let ((own (reads-own-file-p buffer)))
    (cond ((eq (tuatara.buffer:buffer-local buffer :file-class) :pseudo) :same)
          ((and (null recorded) (null now)) :same)
          ((null now) :deleted)
          ((null recorded) :changed)
          ((if own (same-state-p recorded now) (same-content-p recorded now)) :same)
          ((and own (same-stamped-file-p recorded now)) :stale)
          (t :changed))))

(defun reads-own-file-p (buffer)
  "True when BUFFER's text still reads its file's own octets with nothing to
keep a change out: mapped directly, or waiting on a snapshot, or leased with
the lease lost."
  (case (file-isolation buffer)
    ((:direct :pending) t)
    (:leased (let ((lease (buffer-lease buffer)))
               (not (and lease (eq (lease-status lease) :moved)))))
    (t nil)))

(defun file-status (buffer)
  "How BUFFER's file on disk compares, now, with what the buffer last read or
saved (see DISK-STATUS); :UNKNOWN when the system will not say (a directory
made unreadable); NIL for a buffer without a file."
  (let ((path (tuatara.buffer:buffer-file buffer)))
    (when path
      (disk-status buffer (buffer-file-stamp buffer)
                   (tuatara.runtime:handling-errors-reported ("examining ~a" path)
                       (path-stamp path)
                     (error () (return-from file-status :unknown)))))))

(defun note-disk-status (buffer status)
  "Note STATUS, as FILE-STATUS gives it, in BUFFER's FILE-DISK-STATE. A stale
buffer stays stale until reverted, and becomes read-only when it turns stale.
Returns the state, and as a second value true when it changed."
  (let* ((old (file-disk-state buffer))
         (new (cond ((eq old :stale) :stale)
                    ((member status '(nil :unknown)) old)
                    ((eq status :same) nil)
                    (t status))))
    (unless (eq new old)
      (setf (tuatara.buffer:buffer-local buffer :disk-state) new)
      (when (eq new :stale)
        (setf (tuatara.buffer:buffer-local buffer :read-only-before-stale)
              (tuatara.buffer:buffer-read-only-p buffer)
              (tuatara.buffer:buffer-read-only-p buffer) t)))
    (values new (not (eq new old)))))

(defun check-file (buffer)
  "Look at BUFFER's file on disk now and note what has become of it (see
NOTE-DISK-STATUS); returns the state and whether it changed. The editor has
the watcher look instead (WATCH-FILES, TAKE-FILE-LOOKS), which never holds it
up."
  (note-disk-status buffer (file-status buffer)))

;;; Reverting

(defun revert-buffer-file (buffer &key map)
  "Read BUFFER's file again and make it the buffer's text: one undoable step,
unless the text was stale (then the history goes too, being no longer
trustworthy). The buffer is then unmodified and as its file. MAP, when given,
is a function of the old text and the new (ropes) returning the functions
BUFFER-SWAP-TEXT maps positions with, forward and back; by default a position
stays, cut to the new text's size. *BEFORE-EDIT-FUNCTIONS* see the whole text
changed before the file is read, and may refuse it. A buffer whose text is
not its file's octets (an encrypted file's, decrypted) is read again by its
own :REREAD function instead. A narrowed buffer is widened first. Returns
BUFFER. The file can be read elsewhere instead, as READ-FILE-AGAIN reads it,
and taken by TAKE-FILE-READ-AGAIN."
  ;; the file's text comes back whole, shown whole
  (tuatara.buffer:widen-buffer buffer)
  (let ((reread (tuatara.buffer:buffer-local buffer :reread)))
    (when reread
      (funcall reread buffer)
      (return-from revert-buffer-file buffer)))
  (begin-taking-file-again buffer)
  (take-file-read-again buffer (read-file-again buffer) :map map :begun t))

(defun read-file-again (buffer)
  "The file BUFFER visits read again as it was visited, safely or not, an
OPENED-FILE (OPEN-FILE-TEXT), and its text, a rope, two values: on any
thread, BUFFER left as it is. A buffer taken out of its safe visit
\(END-SAFE-VISIT) has it read as usual."
  (let* ((safe (safe-visit-p buffer))
         (opened (open-file-text (tuatara.buffer:buffer-file buffer)
                                 :safe safe
                                 :usual (and (not safe) (tuatara.buffer:buffer-local buffer :safe-visit-ended) t))))
    (values opened (opened-file-rope opened))))

(defun begin-taking-file-again (buffer)
  "Before BUFFER takes its file's text again: refused when it visits no file
or while it is being saved, *BEFORE-EDIT-FUNCTIONS* asked about the whole text
changed, which they may refuse, and the copies of its old text being made
stopped."
  (unless (tuatara.buffer:buffer-file buffer)
    (refuse "Buffer ~a visits no file" (tuatara.buffer:buffer-name buffer)))
  (when (save-of buffer)
    (refuse "Buffer ~a is being saved; revert it once the save is done" (tuatara.buffer:buffer-name buffer)))
  (tuatara.buffer:run-before-edit buffer :all)
  (stop-snapshots-of buffer))

(defun take-file-read-again (buffer opened &key map begun)
  "Make OPENED, BUFFER's file read again (READ-FILE-AGAIN), BUFFER's text, as
REVERT-BUFFER-FILE does, MAP as there; BEGUN true when
BEGIN-TAKING-FILE-AGAIN was called for it already. The buffer is widened
first. Returns BUFFER. When this fails or is refused before BUFFER has the
text of OPENED, OPENED is let go of (DISCARD-OPENED-FILE)."
  (taking-opened-file (opened buffer)
    (%take-file-read-again buffer opened map begun)))

(defun %take-file-read-again (buffer opened map begun)
  "The work of TAKE-FILE-READ-AGAIN."
  (tuatara.buffer:widen-buffer buffer)
  (unless begun
    (begin-taking-file-again buffer))
  (let* ((stale (eq (file-disk-state buffer) :stale))
         (safe (safe-visit-p buffer))
         (read-only (if stale
                        (tuatara.buffer:buffer-local buffer :read-only-before-stale)
                        (tuatara.buffer:buffer-read-only-p buffer)))
         (old-size (tuatara.buffer:buffer-size buffer))
         (rope (opened-file-rope opened)))
    (when (opened-file-why opened)
      (setf safe t
            (safe-visit-p buffer) (opened-file-why opened)))
    (let ((new-size (tuatara.text:rope-octet-length rope)) (done nil))
      ;; the file's own text coming back: a read-only buffer takes it too
      (tuatara.buffer:with-read-only-lifted (buffer :after (if done (or safe read-only) (or stale read-only)))
        (multiple-value-bind (forward backward)
            (if map
                (funcall map (tuatara.buffer:buffer-text buffer) rope)
                (values (lambda (position bias) (declare (ignore bias)) (min position new-size))
                        (lambda (position bias) (declare (ignore bias)) (min position old-size))))
          (let ((tuatara.buffer:*hex-view-resizing* t))
            (tuatara.buffer:buffer-swap-text buffer rope forward backward :asked t))
          (setf done t)))
      (when stale
        (tuatara.buffer:forget-history buffer))
      (setf (tuatara.buffer:buffer-local buffer :disk-state) nil)
      (take-opened-file buffer opened)
      (tuatara.buffer:buffer-mark-saved buffer)
      buffer)))

;;; A file read again and again

(defun call-as-unasked-reading (buffer function)
  "Call FUNCTION, which reads BUFFER's file again because another program
changed it, and return what it returns. A file rewritten all the time would else
have every version of itself kept for undo: when only such readings, and what the
file grew by (ADD-APPENDED), changed BUFFER since one before this, the texts
between the one before the first of them and the one now are let go of first
\(TUATARA.BUFFER:FORGET-TEXTS-BETWEEN). Undo then goes to the text before the
last reading, and from there to the one before them all. However FUNCTION ends,
no other text is let go of, now or by a later reading."
  ;; kept as (CONTENT . UNDER): what the buffer held after the last such reading, and the undo stack under the first
  ;; of them, weakly, so that history let go of is. No count is kept, which a reading that fails would leave wrong.
  (destructuring-bind (&optional content . under) (tuatara.buffer:buffer-local buffer :unasked-readings)
    (let ((stack (tuatara.buffer:buffer-undo-stack buffer)))
      (multiple-value-bind (since there) (if under (sb-ext:weak-pointer-value under) (values '() nil))
        (if (and there (eql content (tuatara.buffer:buffer-content-number buffer)) (tailp since stack))
            (tuatara.buffer:forget-texts-between buffer since)
            (setf under (sb-ext:make-weak-pointer stack)))))
    (multiple-value-prog1 (funcall function)
      (setf (tuatara.buffer:buffer-local buffer :unasked-readings)
            (cons (tuatara.buffer:buffer-content-number buffer) under)))))

;;; A file that grew

(defun add-appended (buffer added stamp tail)
  "Add ADDED, the octets BUFFER's file grew by, to the end of BUFFER's text for
APPEND-FROM-DISK, the file being now at STAMP, its end before TAIL. Appends
one after another with nothing done between undo together."
  (let* ((size (tuatara.buffer:buffer-size buffer))
         (at-end (= (tuatara.buffer:buffer-point buffer) size))
         (unmodified (not (tuatara.buffer:buffer-modified-p buffer)))
         (stale (eq (file-disk-state buffer) :stale))
         (read-only (if stale
                        (tuatara.buffer:buffer-local buffer :read-only-before-stale)
                        (tuatara.buffer:buffer-read-only-p buffer)))
         (content (tuatara.buffer:buffer-content-number buffer))
         (group (eql content (tuatara.buffer:buffer-local buffer :appended)))
         (readings (tuatara.buffer:buffer-local buffer :unasked-readings)))
    (tuatara.buffer:with-read-only-lifted (buffer :after read-only)
      (tuatara.buffer:buffer-insert buffer size added :group group))
    (when at-end
      (setf (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-size buffer)))
    (when unmodified (tuatara.buffer:buffer-mark-saved buffer))
    ;; between two readings of the whole file, growth is one of them
    (when (and readings (eql content (first readings)))
      (setf (tuatara.buffer:buffer-local buffer :unasked-readings)
            (cons (tuatara.buffer:buffer-content-number buffer) (rest readings))))
    (setf (tuatara.buffer:buffer-local buffer :appended) (tuatara.buffer:buffer-content-number buffer)
          (buffer-file-stamp buffer) stamp
          (tuatara.buffer:buffer-local buffer :disk-state) nil
          (tuatara.buffer:buffer-local buffer :file-tail)
          (if (>= (length added) +tail-sample+)
              (subseq added (- (length added) +tail-sample+))
              (let ((end (concatenate 'tuatara.text:octets tail added)))
                (subseq end (max 0 (- (length end) +tail-sample+))))))))

(defvar *append-at-once-most* (* 1024 1024)
  "The most octets a file grew by that APPEND-FROM-DISK reads at once, on the
editor's thread; more are read in the background (APPEND-JOB) and added when
read, so that a burst written to a followed log, or a slow network drive,
holds no keys up.")

(define-record (append-job (:include tuatara.runtime:job) (:constructor %make-append-job) (:copier nil))
  "Reading in the background what the file of the job's buffer grew by: FD, a
descriptor of the file, from offset FROM, GROWN octets, read into ADDED; the
file was STAMP then, the buffer's recorded stamp RECORDED and its file's last
octets TAIL, which must all still hold for what was read to be added."
  (fd nil :documentation "The descriptor of the file APPEND-JOB reads from.")
  (from 0 :documentation "The offset in the file where APPEND-JOB starts reading.")
  (grown 0 :documentation "How many octets APPEND-JOB reads.")
  (added nil :documentation "The octets APPEND-JOB read.")
  (stamp nil :documentation "The stamp the file had when APPEND-JOB read it.")
  (recorded nil
            :documentation "The stamp the buffer recorded for its file, which must still hold for APPEND-JOB's octets to
be added.")
  (tail nil
        :documentation "The last octets of the buffer's file, which must still hold for APPEND-JOB's octets to be
added."))

(setf (documentation '%make-append-job 'function) "A new APPEND-JOB.")

(tuatara.runtime:define-job-words append-job
  :doing "Reading what the file grew by"
  :left-words "nothing was added")

(defmethod tuatara.runtime:job-take-in ((job append-job))
  "What was read is added to the end of the buffer, when the buffer still
stands where the file was when the reading began."
  (let ((buffer (tuatara.runtime:job-buffer job)))
    (when (tuatara.buffer:live-buffer-p buffer)
      (setf (tuatara.buffer:buffer-local buffer :appending) nil)
      (when (and (eq (tuatara.runtime:published (append-job-status job)) :done)
                 (eq (buffer-file-stamp buffer) (append-job-recorded job))
                 (equalp (tuatara.buffer:buffer-local buffer :file-tail) (append-job-tail job))
                 (not (saving-p buffer)))
        (add-appended buffer (append-job-added job) (append-job-stamp job) (append-job-tail job))))))

(defun start-append-job (buffer fd from grown stamp recorded tail)
  "Read GROWN octets of the file open as FD from offset FROM in the background
for BUFFER, an APPEND-JOB taking FD over once its thread runs, and add them
when read. Returns the job; one with no thread (none to be had) has not taken
FD."
  (let ((job (%make-append-job :buffer buffer :fd fd :from from :grown grown :stamp stamp :recorded recorded
                               :tail tail)))
    (setf (tuatara.buffer:buffer-local buffer :appending) job)
    (tuatara.runtime:start-job-thread
     job (lambda (job)
           (let ((path (tuatara.buffer:buffer-file buffer))
                 (added (make-array grown :element-type '(unsigned-byte 8))))
             (unwind-protect
                  (unless (= (read-fd-at fd added from :path path) grown)
                    (error 'file-system-error :operation "read" :path path :reason "it is shorter than it was"))
               (tuatara.runtime:close-fd-quietly fd "~a" path))
             (setf (append-job-added job) added)))
     :name "tuatara append")
    job))

(defun append-from-disk (buffer)
  "Add what a file grew by to the end of BUFFER's text, when BUFFER's file on
disk has only grown since the buffer read or saved it (the same file, larger,
still holding the octets it ended with). This is one undoable step, done even
when the buffer has changes of its own. The file is noted as read to its new
end. Point at the end stays at the end, following the file as it grows. An
unmodified buffer stays unmodified, and a buffer the growth made stale is
itself again. Growth of more than *APPEND-AT-ONCE-MOST* octets is read in
the background and added once read (APPEND-JOB). Returns how many octets
were added, or are being read; NIL, nothing done, when the file changed
otherwise or grew by more than *MEMORY-READ-LIMIT* octets."
  (let ((path (tuatara.buffer:buffer-file buffer))
        (recorded (buffer-file-stamp buffer))
        (tail (tuatara.buffer:buffer-local buffer :file-tail))
        (appending (tuatara.buffer:buffer-local buffer :appending)))
    (cond ((and appending (tuatara.runtime:job-running-p appending)) (append-job-grown appending))
          ((and path recorded tail (not (saving-p buffer)) (not (tuatara.buffer:buffer-local buffer :reread)))
           (let ((fd (handler-case (open-for-reading path t :accept '(:regular))
                       (file-system-error () nil)))
                 (handed nil))
             (when fd
               (unwind-protect
                    (let* ((now (fd-stamp fd path))
                           (old (stamp-size recorded))
                           (grown (- (stamp-size now) old)))
                      (unless (safe-visit-p buffer) (let-reading-be-seen fd now))
                      (when (and (eq (stamp-kind now) :regular)
                                 (same-stamped-file-p now recorded)
                                 (< 0 grown) (<= grown *memory-read-limit*) (<= (length tail) old))
                        (let ((check (make-array (length tail) :element-type '(unsigned-byte 8))))
                          (when (and (= (read-fd-at fd check (- old (length tail)) :path path) (length tail))
                                     (equalp check tail))
                            (if (> grown *append-at-once-most*)
                                ;; FD is the job's once its thread runs; with none to be had, it is closed here
                                (when (tuatara.runtime:job-thread
                                       (start-append-job buffer fd old grown now recorded tail))
                                  (setf handed t)
                                  grown)
                                (let ((added (make-array grown :element-type '(unsigned-byte 8))))
                                  (when (= (read-fd-at fd added old :path path) grown)
                                    (add-appended buffer added now tail)
                                    grown)))))))
                 (unless handed (sb-posix:close fd)))))))))
