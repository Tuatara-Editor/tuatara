;;;; src/io/sealed-copies.lisp --- Copies of a file that nothing can change, for programs shut in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A program shut in (sandbox.lisp) reads a copy of a file, never the file. The
;;;; copy of a small file is in memory and sealed. That of a large one is a file
;;;; with no name in the cache directory, which no other program can open by a
;;;; name and which is gone once closed, even after a crash: it is read only to
;;;; all, the program given a descriptor that only reads, and its stamp is looked
;;;; at again before each program is given it and after each is done, so that a
;;;; change by a program that wrote it all the same is found and the copy not used
;;;; again.

(in-package #:tuatara.io)

(defconstant +unchanging-seals+ 14
  "The seals that keep a file in memory as it is: nothing may write it, make it
shorter or make it longer (F_SEAL_SHRINK, F_SEAL_GROW, F_SEAL_WRITE).")

(defconstant +all-seals+ 15
  "The seals SEALED-MEMORY-FILE gives: +UNCHANGING-SEALS+, and no seal may be
added or taken away (F_SEAL_SEAL).")

(defun sealed-memory-file (name fill &key kept)
  "A descriptor of a new file in memory called NAME, FILL (a function of its
descriptor) having written it, at its start, sealed so that nothing, not even
a program given it, can change it: not written, not made shorter or longer;
with KEPT kept open in programs started (for bwrap to read). Closed, and an
error signalled, when it cannot be made, filled or sealed."
  ;; MFD_ALLOW_SEALING, and MFD_CLOEXEC when not kept
  (let ((fd (%memfd-create name (if kept 2 3))))
    (when (minusp fd) (fail "make a file in memory called" name))
    (tuatara.runtime:with-fd-closed-on-error (fd "the file in memory ~a" name)
      (funcall fill fd)
      (when (minusp (%fcntl fd 1033 +all-seals+))  ; F_ADD_SEALS
        (fail "seal" "a file in memory"))
      (sb-posix:lseek fd 0 sb-posix:seek-set)
      (if kept (fd-for-program fd) fd))))

(defun memory-file (name octets &key (kept t))
  "A descriptor of a new file in memory holding OCTETS, at its start, sealed
so that nothing can change it (SEALED-MEMORY-FILE), and with KEPT kept open
in programs started (for bwrap to read)."
  (sealed-memory-file name (lambda (fd) (write-octets fd octets :path name)) :kept kept))

(defun call-with-memory-file (name octets function &key kept)
  "Call FUNCTION with the descriptor of a new file in memory called NAME
holding OCTETS, at its start and sealed so that nothing can change it (as
MEMORY-FILE makes it, KEPT, NIL unless given, as it has it), and close the
descriptor when FUNCTION is done, whether it returns or leaves with an error.
Returns what FUNCTION returns. The file is gone once nothing holds it open."
  (let ((fd (memory-file name octets :kept kept)))
    (unwind-protect (funcall function fd)
      (tuatara.runtime:close-fd-quietly fd "the file in memory ~a" name))))

(defun sealed-p (fd &optional (seals +all-seals+))
  "True when file descriptor (FD) has every seal of SEALS (F_GET_SEALS): as
standard, sealed as SEALED-MEMORY-FILE seals a copy."
  (let ((have (%fcntl fd 1034 0)))  ; F_GET_SEALS
    (and (>= have 0) (= seals (logand have seals)))))

(defun sealed-file-size (fd)
  "The size in octets of the file open as file descriptor (FD) when it is
sealed so that nothing can write it, make it shorter or make it longer
\(+UNCHANGING-SEALS+); NIL when it is not."
  (and (sealed-p fd +unchanging-seals+) (fd-size fd)))

(define-setting *sandbox-memory-copy-limit* (* 256 1024 1024)
  "The largest file whose copy for a program decoding it is kept in memory.
A larger file is copied into the cache directory (*CACHE-DIRECTORY*) instead,
so that a mailbox or PDF of many gigabytes needs room on the drive, not
memory: a file with no name only the editor can reach, read only, gone once
the programs are done with it, even after a crash. Set *CACHE-DIRECTORY* to
a directory encrypted by the kernel (LUKS, fscrypt) to keep such copies
there. Its file system must be ext4 (or ext2, ext3), XFS, btrfs, F2FS or
bcachefs, which hold files with no name (O_TMPFILE): elsewhere (tmpfs, FUSE,
SMB, NFS and the rest) a large file is not decoded, and that is said.
- a size, 0 octets or more: the largest kept in memory, as a whole number of
  octets or in words (\"512M\"); 256 MB as standard; 0 copies every file to
  the drive.
- nil: every copy in memory, whatever its size."
  :values (or (member nil) (octets 0 *)))

(defun memory-copy-p (size)
  "True when the copy of a file of SIZE octets for a program decoding it is
kept in memory (*SANDBOX-MEMORY-COPY-LIMIT*), not in the cache directory."
  (or (null *sandbox-memory-copy-limit*) (<= size *sandbox-memory-copy-limit*)))

(sb-ext:defglobal **copies-pending** (list 0)
  "A cons whose car is the octets of copies being made in the cache directory
now (DISK-COPY), counted against its free room so that copies made at the same
time do not each count the same room. Changed under **COPIES-PENDING-LOCK**.")

(sb-ext:defglobal **copies-pending-lock** (sb-thread:make-mutex :name "copies pending")
  "Held while the room for a copy is looked at and **COPIES-PENDING** changed.")

(defun reserve-copy-room (size directory)
  "Count SIZE octets as being copied into DIRECTORY, the cache directory, when
it has room for them (COPY-ROOM-REFUSAL), the copies being made counted;
signal a FILE-SYSTEM-ERROR saying why when it has not. RELEASE-COPY-ROOM
gives the room back."
  (sb-thread:with-mutex (**copies-pending-lock**)
    (let ((refusal (copy-room-refusal size directory)))
      (when refusal
        (error 'file-system-error :operation "decode" :path "a file" :reason refusal))
      (incf (car **copies-pending**) size))))

(defun release-copy-room (size)
  "Give back the room RESERVE-COPY-ROOM counted for a copy of SIZE octets."
  (sb-thread:with-mutex (**copies-pending-lock**)
    (decf (car **copies-pending**) size)))

(defun copy-room-refusal (size directory)
  "Why a copy of SIZE octets cannot be made in DIRECTORY, the cache directory,
in words saying how much is needed, where, and the setting that moves it, or
NIL when the drive has room for it, the copies being made
\(**COPIES-PENDING**) and *SNAPSHOT-FREE-MARGIN* more, or does not say.
While the directory *CACHE-DIRECTORY* names is not there and one in memory
stands in for it (DIRECTORY-IN-MEMORY-P), no copy is made there: that is
said, naming the directory missing."
  (let* ((pending (car **copies-pending**))
         (free (let ((free (free-octets directory))) (and free (max 0 (- free pending))))))
    (cond
      ((directory-in-memory-p '*cache-directory*)
       (format nil "its copy for the decoder goes to ~a (*cache-directory*), which is not there, and is not put in ~
                    memory in its place: mount its drive, or set *cache-directory* to a directory that is there"
               (second (assoc '*cache-directory* *directories-in-memory*))))
      ((and free (< free (+ size *snapshot-free-margin*)))
       (format nil "its copy for the decoder needs ~a free in ~a (~a, and ~a to spare), which has ~a~a: make ~
                    room there, or set *cache-directory* to a directory on a drive with room"
               (octets-words (+ size *snapshot-free-margin*) :binary t) (native directory)
               (octets-words size :binary t) (octets-words *snapshot-free-margin* :binary t)
               (octets-words free :binary t)
               (if (plusp pending) (format nil " besides ~a being copied" (octets-words pending :binary t)) ""))))))

(sb-ext:defglobal **disk-copies** (make-hash-table :synchronized t)
  "The copies for decoders made in the cache directory (DISK-COPY): for each
descriptor, a cons of the stamp the copy had once it was made read only, by
which it is known again and checked (CHECK-DISK-COPY), and whether it was
found changed since, never to be given again.")

(defun copy-for-decoder (fd copy size)
  "Copy the first SIZE octets of the file open as file descriptor (FD) into the
file open as COPY, stopped when the job doing it is asked to stop."
  (unless (copy-fd-contents fd copy size :path "a file"
                            :cancel (tuatara.runtime:current-job-cancel))
    (tuatara.runtime:job-check-stop)
    (error 'file-system-error :operation "copy" :path "a file" :reason "it was stopped")))

(defparameter *copy-file-systems*
  (list (cons #xef53 "ext4") (cons +xfs-magic+ "XFS") (cons +btrfs-magic+ "btrfs") (cons +f2fs-magic+ "F2FS")
        (cons +bcachefs-magic+ "bcachefs"))
  "The file systems, by magic number with a name, a copy for decoders is made
on (DISK-COPY): local ones that hold files with no name and keep them only
while open. ext2 and ext3 share ext4's number. Not tmpfs, which is memory, nor
one another machine or a program serves.")

(defparameter *file-system-names*
  (list (cons #x01021994 "tmpfs") (cons #x858458f6 "ramfs") (cons #x6969 "NFS") (cons #x65735546 "FUSE")
        (cons #xfe534d42 "SMB2") (cons #xff534d42 "CIFS") (cons +zfs-magic+ "ZFS") (cons #x4d44 "FAT")
        (cons #x2011bab0 "exFAT") (cons #x5346544e "NTFS") (cons #x794c7630 "overlayfs"))
  "Names of file systems a copy for decoders is not made on, by magic number,
for saying which one the cache directory is on.")

(defun unnamed-copy-refusal (directory why)
  "Why no copy for decoders is made in DIRECTORY, the cache directory, WHY
saying what its file system is or did, in words naming what to set."
  (format nil "the file system of the cache directory, ~a, cannot hold a copy with no name (~a), as FUSE, SMB and ~
               NFS cannot: set *cache-directory* to a local directory, or one encrypted by the kernel (LUKS, fscrypt)"
          (native directory) why))

(defun copy-file-system-refusal (magic directory)
  "NIL when a copy for decoders may be made on the file system with MAGIC, the
number statfs gives (f_type), one of *COPY-FILE-SYSTEMS*; else why not, in
words (UNNAMED-COPY-REFUSAL) naming it, DIRECTORY being the cache directory."
  (unless (and magic (assoc magic *copy-file-systems*))
    (unnamed-copy-refusal directory
                          (let ((name (and magic (cdr (assoc magic *file-system-names*)))))
                            (cond (name (format nil "it is ~a" name))
                                  (magic (format nil "it is of the kind numbered #x~(~x~)" magic))
                                  (t "its kind cannot be told"))))))

(defun disk-copy (fd size kept)
  "A copy in the cache directory of the first SIZE octets of the file open as
file descriptor (FD), as a new descriptor at its start that only reads, with
KEPT kept open in programs started. The copy is a file with no name that can
never be given one (OPEN-UNNAMED-AT, NEVER-NAMED), read only to all, gone once
every descriptor of it is closed; the one it was written through is closed
here. Refused with a FILE-SYSTEM-ERROR when the drive has no room for it
\(RESERVE-COPY-ROOM), when its file system is not one of *COPY-FILE-SYSTEMS*
\(COPY-FILE-SYSTEM-REFUSAL) or cannot hold a file with no name (there is no
other way), or when the copy cannot be made read only."
  (let ((directory (cache-directory)))
    (reserve-copy-room size directory)
    (unwind-protect
         (multiple-value-bind (writer errno)
             (call-with-directory directory
                                  (lambda (dirfd)
                                    (let ((refusal (copy-file-system-refusal (fd-file-system dirfd) directory)))
                                      (when refusal
                                        (error 'file-system-error :operation "decode" :path "a file" :reason refusal)))
                                    (open-unnamed-at dirfd #o600 :never-named t))
                                  "make a copy in")
           (unless writer
             (error 'file-system-error :operation "decode" :path "a file" :errno errno
                                       :reason (unnamed-copy-refusal directory (errno-reason errno))))
           (unwind-protect
                (progn
                  (copy-for-decoder fd writer size)
                  (sb-posix:fchmod writer #o400)
                  (let ((reader (handler-case (let ((fd (sb-posix:open (format nil "/proc/self/fd/~d" writer)
                                                                       (logior sb-posix:o-rdonly
                                                                               (if kept 0 +o-cloexec+)))))
                                                (if kept (fd-for-program fd) fd))
                                  (sb-posix:syscall-error (e)
                                    (fail "open again" "a copy in the cache directory" (sb-posix:syscall-errno e))))))
                    (tuatara.runtime:with-fd-closed-on-error (reader "a copy in the cache directory")
                      (let ((stamp (fd-stamp reader "a copy in the cache directory")))
                        (unless (= #o400 (logand #o7777 (stamp-mode stamp)))
                          (error 'file-system-error :operation "decode" :path "a file"
                                                    :reason (format nil "its copy in ~a could not be made read only"
                                                                    (native directory))))
                        (setf (gethash reader **disk-copies**) (list stamp))))
                    reader))
             (sb-posix:close writer)))
      (release-copy-room size))))

(defun disk-copy-p (fd)
  "True when file descriptor (FD) is a copy for decoders in the cache
directory (DISK-COPY): one noted when made, the same file, open only to
read."
  (let ((made (car (gethash fd **disk-copies**))))
    (when made
      (let ((now (ignore-errors (fd-stamp fd "a copy in the cache directory"))))
        (if (and now (same-stamped-file-p made now) (zerop (stamp-nlink now))
                 (= sb-posix:o-rdonly (logand (%fcntl fd 3 0) 3)))      ; F_GETFL, O_ACCMODE
            t
            (progn (remhash fd **disk-copies**) nil))))))

(defun check-disk-copy (fd)
  "Signal a FILE-SYSTEM-ERROR when the copy in the cache directory open as file
descriptor (FD) is not one made there (DISK-COPY-P), or not as it was made:
written, made shorter or longer, or its permissions changed since, as by a
program given it that found a way to write it. It is then marked, so that it
is refused each time it is given again, never copied anew."
  (let* ((entry (gethash fd **disk-copies**))
         (made (car entry))
         (now (and entry (fd-stamp fd "a copy in the cache directory"))))
    (unless (and made (not (cdr entry))
                 (= (stamp-size made) (stamp-size now)) (= (stamp-mtime made) (stamp-mtime now))
                 (= (stamp-ctime made) (stamp-ctime now)) (= (stamp-mode made) (stamp-mode now)))
      (when entry (setf (cdr entry) t))
      (error 'file-system-error :operation "decode" :path "a file"
                                :reason (if entry
                                            (format nil "its copy in the cache directory was changed after it was ~
                                                         made, by a program given it it may be: it is not used again")
                                            "its copy in the cache directory is not the one given")))))

(defun sealed-copy-intact-p (fd)
  "True when the copy for decoders open as file descriptor (FD) may be given
again: sealed in memory, or on the drive and as it was made (CHECK-DISK-COPY).
NIL for one found changed, to be made again from the file, and for any other
file."
  (cond ((sealed-p fd) t)
        ((disk-copy-p fd) (handler-case (progn (check-disk-copy fd) t) (file-system-error () nil)))))

(defun sealed-copy (fd &key kept in-memory)
  "A copy of the file open as file descriptor (FD) that nothing, not even a
program given it, can change, as a new descriptor at its start, with KEPT
kept open in programs started (for bwrap to read). FD's own offset is left
alone. A file up to *SANDBOX-MEMORY-COPY-LIMIT*, or any with IN-MEMORY, is
copied into memory and sealed: not written, not made shorter or longer. A
larger one is copied into the cache directory (DISK-COPY), read only. The
file must not change while it is copied. Refused with a FILE-SYSTEM-ERROR
when the file is larger than a decoder is given or there is no room for its
copy (SANDBOX-INPUT-REFUSAL), or it changed while it was copied. Takes as
long as copying the file: call it from a thread working in the background,
whose job's stop request (TUATARA.RUNTIME:*JOB*) stops it."
  (let* ((stamp (fd-stamp fd "a file"))
         (size (stamp-size stamp))
         (refusal (sandbox-input-refusal size :in-memory in-memory)))
    (when refusal
      (error 'file-system-error :operation "decode" :path "a file" :reason refusal))
    (let ((copy (if (or in-memory (memory-copy-p size))
                    (sealed-memory-file "tuatara-decode" (lambda (copy) (copy-for-decoder fd copy size)) :kept kept)
                    (disk-copy fd size kept))))
      (let ((done nil))
        (unwind-protect
             (progn
               (unless (and (same-content-p stamp (fd-stamp fd "a file")) (= size (fd-size copy -1)))
                 (error 'file-system-error :operation "decode" :path "a file"
                                           :reason "it changed while it was copied for the decoder"))
               (setf done t))
          (unless done
            (tuatara.runtime:ignoring-errors-reported ("closing the copy of a file")
              (close-sealed-copy copy)))))
      copy)))

(defun reopen-sealed (fd)
  "A descriptor of its own on the sealed copy open as file descriptor (FD), at
its start, read only: programs reading it at once each read from their own
place."
  (handler-case (fd-for-program (sb-posix:open (format nil "/proc/self/fd/~d" fd) sb-posix:o-rdonly))
    (sb-posix:syscall-error (e) (fail "open again" "a copy in memory" (sb-posix:syscall-errno e)))))

(defun sealed-for-program (fd &key in-memory)
  "A descriptor of a sealed copy of the file open as file descriptor (FD), at
its start, kept open in programs started: a new copy (SEALED-COPY, IN-MEMORY
as it has it), or, FD being such a copy already, a descriptor of its own on
it (REOPEN-SEALED), so that one copy serves many programs. A copy in the
cache directory is checked first (CHECK-DISK-COPY). A second value is that
copy in the cache directory, FD or the new one, which the caller checks again
once the program is done; NIL for a copy in memory."
  (cond ((sealed-p fd) (values (reopen-sealed fd) nil))
        ((and (not in-memory) (disk-copy-p fd)) (check-disk-copy fd) (values (reopen-sealed fd) fd))
        (t (let ((copy (sealed-copy fd :kept t :in-memory in-memory)))
             (values copy (and (disk-copy-p copy) copy))))))

(defun close-sealed-copy (fd)
  "Close file descriptor (FD), a copy SEALED-COPY made, and forget it as a copy
in the cache directory: the one way such a copy is closed."
  (remhash fd **disk-copies**)
  (sb-posix:close fd))
