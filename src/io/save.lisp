;;;; src/io/save.lisp --- Saving files: by rename, in place, or in the background.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A new file with no name is written beside the old one, flushed to
;;;; disk, given the old one's owner, permissions and extended attributes
;;;; (SELinux label, ACLs), named, renamed over it, and the directory flushed;
;;;; the file on disk is always the old one or the new one, even after a power
;;;; cut, and a crash while writing leaves nothing behind. Where the file system
;;;; has no unnamed files, a hidden named one serves. A symlink is followed and
;;;; kept. A file with several names (hard links), one whose owner or group this
;;;; user cannot give a new file, a directory where no file can be made, a
;;;; rename the file system refuses, and the pseudo file systems are written in
;;;; place instead, after a backup copy that is kept if the write fails. A save
;;;; never overwrites a file changed since it was read without being told to.
;;;; Large buffers are saved in the background. With *EXT4-SAVE-IN-PLACE*, on a
;;;; file system that cannot share blocks, a large file the buffer reads where
;;;; it is has only its changes written, in place, after a journal of what they
;;;; overwrite, when that writes less (in-place.lisp).
;;;;
;;;; Copying octets that come from the file (the unchanged parts of a large
;;;; buffer) is left to the kernel (copy_file_range), which shares blocks
;;;; instead where the file system can and the offsets allow; the rest is
;;;; written.

(in-package #:tuatara.io)

(define-condition file-changed-on-disk (error)
  ((path :initarg :path :reader file-changed-on-disk-path :documentation "The file."))
  (:report (lambda (c stream)
             (format stream "~a changed on disk since it was read or saved" (native (file-changed-on-disk-path c)))))
  (:documentation "A save found the file changed by someone else since the buffer read or saved it."))

(setf (documentation 'file-changed-on-disk-path 'function) "The file a FILE-CHANGED-ON-DISK concerns.")

(defun failure-reason (condition)
  "Why a save failed with CONDITION, in words that leave out the file it was of, for
where that may not be named; what the error says of another file may be in them."
  (typecase condition
    (file-system-error (file-system-error-reason condition))
    (file-changed-on-disk "it changed on disk since it was read or saved")
    (t (tuatara.runtime:failure-words condition :said t))))

(defun check-unchanged (target existing)
  "Signal FILE-CHANGED-ON-DISK when the file at TARGET, a link there not
followed, is no longer the one EXISTING (a STAMP) describes, or, EXISTING
being NIL, when a file has come there since: called just before a save
writes, so that a program changing the file while the save was under way
does not have its change replaced. A file deleted since is written again."
  (let ((now (path-stamp target :follow nil :failure nil)))
    (when (and now (not (and existing (same-content-p existing now))))
      (error 'file-changed-on-disk :path target))))

(defun directory-class (directory)
  "FILE-SYSTEM-CLASS of the file system holding DIRECTORY."
  (file-system-class (path-file-system directory)))

(defconstant +block-size+ 4096
  "The block size file systems share blocks in: copies of whole blocks at the
same place within a block in both files can share them.")

(defun write-rope (fd rope &key (path "a file") cancel progress kept)
  "Write ROPE's octets to the file open as file descriptor (FD), from offset 0
on. What comes from mapped files is copied by the kernel where it can, the
rest written. Where a stretch from a file sits at the same place within a
block as where it goes (after edits that kept the length, or none), it is
copied up to the next block boundary first, so that file systems that share
blocks share all the whole ones after it.
The octets go out to the device as they are written, *WRITE-OUT-WINDOW* at a
time, and leave memory once there. So a slow device (a USB drive) holds a
large save back as it goes rather than all at the end, and memory does not
fill with what waits for it. PROGRESS is called with the octets on the device
and the total.
KEPT, for a file that holds much of ROPE already, is a function of a stretch
from a mapped file (its MAPPING, the OFFSET in it, its LENGTH and the POSITION
it goes to). It gives whether the file holds its first octets already where
they go, and how many from there are alike. Those it holds are passed over,
not written. Returns true, or NIL when CANCEL's car turned true first."
  (let ((done 0) (total (tuatara.text:rope-octet-length rope))
        (out (make-write-out fd 0)))
    (flet ((move-on ()
             (let ((there (write-out-step out done)))
               (when progress (funcall progress there total)))))
      (block write
        (tuatara.text:map-rope-sources
         (lambda (kind a b c)
           (when (and cancel (car cancel)) (return-from write nil))
           (ecase kind
             (:memory (write-octets fd a :start b :end c :path path) (incf done (- c b)))
             (:file (let ((mapping a) (offset b) (length c))
                      (loop while (plusp length)
                            do (when (and cancel (car cancel)) (return-from write nil))
                               (multiple-value-bind (in-place alike)
                                   (if kept (funcall kept mapping offset length done) (values nil length))
                                 (if in-place
                                     (progn (incf offset alike) (decf length alike) (incf done alike)
                                            (sb-posix:lseek fd done sb-posix:seek-set))
                                     (multiple-value-bind (source at end) (tuatara.text:mapping-source mapping offset)
                                       (let* ((misaligned (mod at +block-size+))
                                              (n (min (- end offset) alike
                                                      (if (and (plusp misaligned)
                                                               (= misaligned (mod done +block-size+)))
                                                          (min length (- +block-size+ misaligned))
                                                          (min length *copy-piece*))))
                                              (copied (progn (tuatara.text:note-read mapping offset (+ offset n))
                                                             (copy-fd-range source at fd n :path path))))
                                         (when (< copied n)
                                           (write-sap fd
                                                      (sb-sys:sap+ (tuatara.text:mapping-sap mapping) (+ offset copied))
                                                      (- n copied) :path path))
                                         (incf offset n) (decf length n) (incf done n)))))
                               (move-on)))))
           (move-on))
         rope)
        t))))

(defun flush-fd (fd path)
  "Ask the system to put the file open as file descriptor (FD) on disk; file
systems that cannot are let be."
  (handler-case (sb-posix:fsync fd)
    (sb-posix:syscall-error (e)
      (unless (member (sb-posix:syscall-errno e) (list sb-posix:einval sb-posix:erofs sb-posix:enosys))
        (fail "flush" path (sb-posix:syscall-errno e))))))

(defun take-over-file (fd target existing nofollow)
  "Give the new file open as file descriptor (FD), to be saved as TARGET, the
owner, group, permissions and extended attributes of TARGET as EXISTING
describes it, where they can be given; with NOFOLLOW, never read through a
symbolic link at TARGET. A file whose owner or group cannot be given signals
FILE-SYSTEM-ERROR: someone else's file is never taken over without a word."
  ;; the owner first: changing it may clear set-id bits the mode then restores
  (handler-case (sb-posix:fchown fd (stamp-uid existing) (stamp-gid existing))
    (sb-posix:syscall-error () nil))
  (let ((now (fd-stamp fd target)))
    (unless (and (= (stamp-uid now) (stamp-uid existing)) (= (stamp-gid now) (stamp-gid existing)))
      (error 'file-system-error
             :operation "save" :path target
             :reason (format nil "it belongs to user ~d and group ~d, and the file of its own it would be ~
                                  saved as could not be given to them"
                             (stamp-uid existing) (stamp-gid existing)))))
  (handler-case (sb-posix:fchmod fd (logand (stamp-mode existing) #o7777)) (sb-posix:syscall-error () nil))
  (let ((source (tuatara.runtime:ignoring-errors-reported ("opening ~a to copy its extended attributes" target)
                  (open-examined +at-fdcwd+ (tuatara.text:string-octets (native target))
                                 (logior sb-posix:o-rdonly sb-posix:o-nonblock (if nofollow +o-nofollow+ 0))
                                 target))))
    (when source
      (unwind-protect (copy-xattrs source fd) (sb-posix:close source)))))

(defun give-mode (fd mode target)
  "Give the file open as file descriptor (FD), saved as TARGET, the
permissions MODE makes of those it has (a function of a number, as #o644).
Signals FILE-SYSTEM-ERROR when the system refuses, as a file system that
keeps no permissions may."
  (handler-case (sb-posix:fchmod fd (funcall mode (logand (stamp-mode (fd-stamp fd target)) #o7777)))
    (sb-posix:syscall-error (e) (fail "set the permissions of" target (sb-posix:syscall-errno e)))))

(defun close-written-fd (fd path)
  "Close the file open as file descriptor (FD), written as PATH. A failure (a
write the disk refused, which some file systems tell only now) signals
FILE-SYSTEM-ERROR; FD is let go either way, never to be closed again."
  (handler-case (sb-posix:close fd)
    (sb-posix:syscall-error (e) (fail "close" path (sb-posix:syscall-errno e)))))

(defun rename-new-copy (dirfd temp own target)
  "Rename TEMP, the file holding the new text of TARGET beside it, over TARGET, whose name
is OWN (octets) in the directory open as DIRFD. True when done; NIL when the file system
refuses it."
  (with-octets-sap (old (terminated-octets (tuatara.text:string-octets (native-file-name temp))))
    (with-octets-sap (new (terminated-octets own))
      (multiple-value-bind (result errno) (rename-entry dirfd old dirfd new 0)
        (cond ((zerop result) t)
              ((member errno (list sb-posix:exdev sb-posix:eperm sb-posix:eacces sb-posix:ebusy
                                   sb-posix:eopnotsupp sb-posix:etxtbsy))
               nil)
              (t (fail "rename a new copy over" target errno)))))))

(defun take-away-new-copy (temp)
  "Take away TEMP, a file holding a new text that is not to take its file's place."
  (tuatara.runtime:ignoring-errors-reported ("taking away ~a" temp) (sb-posix:unlink temp)))

(defun write-new-copy (rope target existing &key cancel progress nofollow mode)
  "Write ROPE, the new text of TARGET, to a new file beside it, on disk whole and with
the owner, group, permissions and extended attributes of EXISTING, TARGET's STAMP, where
they can be given; MODE and NOFOLLOW as WRITE-BY-RENAME has them. Returns the hidden name
of the new file; or, nothing left behind, :STOPPED when cancelled, or :REFUSED when the
file system lets it have no name."
  (let* ((directory (parent-path target))
         (made-mode (if existing #o600 #o666))
         (fd (open-unnamed-file directory made-mode))
         (temp nil)
         (written nil))
    (unless fd
      (setf temp (scratch-name directory "save")
            fd (call-with-directory directory
                                    (lambda (dirfd)
                                      (multiple-value-bind (fd errno)
                                          (open-new-entry dirfd (native-file-name temp) made-mode)
                                        (or fd (fail "create a file in" directory errno))))
                                    "save in")))
    ;; the new file let go of however this ends short of its end, even by no error
    (unwind-protect
         (progn
           (unless (write-rope fd rope :path target :cancel cancel :progress progress)
             (return-from write-new-copy :stopped))
           (flush-fd fd target)
           (when progress
             (funcall progress (tuatara.text:rope-octet-length rope) (tuatara.text:rope-octet-length rope)))
           (when existing
             (take-over-file fd target existing nofollow))
           (when mode
             (give-mode fd mode target))
           (unless (or temp (setf temp (name-unnamed-file fd directory "save")))
             (return-from write-new-copy :refused))
           ;; FD is gone once close is asked, whatever it says: never closed again
           (close-written-fd (shiftf fd nil) target)
           (setf written t)
           temp)
      (unless written
        (when fd (tuatara.runtime:close-fd-quietly fd "the new file for ~a" target))
        (when temp (take-away-new-copy temp))))))

(defun write-by-rename (rope target existing &key cancel progress nofollow mode naming)
  "Save ROPE as TARGET by writing a new file beside it and renaming it over
TARGET, so that the file is whole, the old text or the new, at any moment;
the new file keeps TARGET's owner, group, permissions and extended
attributes where they can be given. With NOFOLLOW, a symbolic link or anything but a
file found at TARGET just before the rename is refused. MODE, a function of
the permissions the new file has, gives those it gets instead. NAMING, when
given, is called with the new file and TARGET just before the rename. Returns
:DONE, :STOPPED when cancelled (TARGET untouched), or :REFUSED when the file system
refuses the rename or the naming, for the caller to write in place."
  (let ((temp (write-new-copy rope target existing :cancel cancel :progress progress :nofollow nofollow :mode mode))
        (renamed nil))
    (if (keywordp temp)
        temp
        (unwind-protect
             (progn
               (when nofollow
                 (let ((now (path-stamp target :follow nil)))
                   (when (and now (not (eq (stamp-kind now) :regular)))
                     (error 'file-system-error :operation "save to" :path target
                                               :reason (format nil "it is ~a now" (kind-words (stamp-kind now)))))))
               (when naming (funcall naming (native temp) (native target)))
               (check-unchanged target existing)
               ;; within the directory held open, looked at again where it really is
               (setf renamed (call-with-parent target (lambda (dirfd own) (rename-new-copy dirfd temp own target))
                                               :writing "save"))
               (cond (renamed (sync-directory (parent-path target)) :done)
                     (t :refused)))
          (unless renamed (take-away-new-copy temp))))))

(defun backup-tag (target)
  "What the name of a backup of the file TARGET says it is (SCRATCH-NAME): backup- and
TARGET's name, cut when it is long."
  (concatenate 'string "backup-" (fit-name (native-file-name target) :most 200)))

(defun saving-name-p (path target)
  "True when PATH has the name of the file TARGET or one that saving TARGET gives a file
beside it: of its new text (NEW-TEXT-PATH), of its journal (JOURNAL-PATH) or of a
backup (BACKUP-PATH), each matched whole. Told by the names alone, not by the
directories."
  (let* ((name (native-file-name path)) (backup (native-file-name (scratch-name "/" (backup-tag target))))
         ;; the part no one can guess is the last, after the last -
         (fixed (1+ (position #\- backup :from-end t))))
    (or (string= name (native-file-name target))
        (string= name (native-file-name (new-text-path target)))
        (string= name (native-file-name (journal-path target)))
        (and (< fixed (length name) (+ fixed 14))
             (string= name backup :end1 fixed :end2 fixed)
             (every (lambda (c) (digit-char-p c 36)) (subseq name fixed))))))

(defun backup-path (target)
  "A name for a backup of the file TARGET, one no other save uses: beside it, where that
very file may be made, as beside your init file one may be where others may not; else
in the cache directory. Refused (WRITING-REFUSED) when it may not be made there either."
  (let* ((directory (parent-path target))
         ;; a random part: two saves at once, of files of one name, have a backup each
         (tag (backup-tag target))
         (beside (scratch-name directory tag)))
    (if (writable-p directory :making beside)
        beside
        (let ((path (scratch-name (cache-directory) tag)))
          (check-writing path "make a backup at" :follow nil)
          path))))

(defun backup-copy (target existing &key cancel nofollow)
  "Copy TARGET, described by EXISTING, to a backup beside it (or in the cache
directory when none may be made there), flushed to disk; with NOFOLLOW,
never read through a symbolic link at TARGET. A file opened there that is not
the one EXISTING describes signals FILE-CHANGED-ON-DISK. Returns the backup's
descriptor and path, or NIL when CANCEL's car turned true first."
  (let* ((path (backup-path target))
         ;; made anew, never through a link put there: one left by a crash taken away first
         (fd (flet ((make ()
                      (sb-posix:open path (logior sb-posix:o-rdwr sb-posix:o-creat sb-posix:o-excl +o-nofollow+
                                                  +o-cloexec+)
                                     #o600)))
               (handler-case (make)
                 (sb-posix:syscall-error (e)
                   (if (= (sb-posix:syscall-errno e) sb-posix:eexist)
                       (handler-case (progn (sb-posix:unlink path) (make))
                         (sb-posix:syscall-error (e) (fail "create a backup of" target (sb-posix:syscall-errno e))))
                       (fail "create a backup of" target (sb-posix:syscall-errno e)))))))
         (done nil))
    (unwind-protect
         (let ((source (handler-case (sb-posix:open (native target)
                                                    ;; never held up opening a named pipe put in its place
                                                    (logior sb-posix:o-rdonly sb-posix:o-nonblock +o-cloexec+
                                                            (if nofollow +o-nofollow+ 0)))
                         (sb-posix:syscall-error (e) (fail "read" target (sb-posix:syscall-errno e))))))
           (unwind-protect
                (progn
                  ;; another file swapped in at the path since it was examined is not copied
                  (unless (same-content-p existing (fd-stamp source target))
                    (error 'file-changed-on-disk :path target))
                  (when (or (clone-fd source fd)
                            (copy-fd-contents source fd (stamp-size existing) :path target :cancel cancel))
                    (flush-fd fd path)
                    (setf done t)))
             (sb-posix:close source)))
      (unless done
        (tuatara.runtime:close-fd-quietly fd "the backup of ~a" target)
        (tuatara.runtime:ignoring-errors-reported ("taking away the backup ~a" path) (sb-posix:unlink path))))
    (and done (values fd path))))

(defun take-away-part-written (fd path)
  "Take away the file at PATH, which a write that failed made, open as file
descriptor (FD), when PATH still names that very file. NIL when no part of the
text is left anywhere, else that there is one, as words."
  (let ((made (tuatara.runtime:ignoring-errors-reported ("examining ~a" path) (fd-stamp fd path))))
    (unless (and made
                 (or (zerop (stamp-nlink made))
                     (and (same-stamped-file-p made (path-stamp path :follow nil :failure nil))
                          (= 1 (stamp-nlink made))
                          (tuatara.runtime:ignoring-errors-reported ("taking away ~a" path)
                            (sb-posix:unlink (native path))
                            t))))
      "the file made for it could not be taken away and may hold a part of the text")))

(defun write-in-place (rope target existing &key mappings (backup t) (sync t) whole cancel progress nofollow mode
                                                (guard t))
  "Overwrite TARGET with ROPE where it is, for a file that must keep its inode
or its owner; with NOFOLLOW, never through a symbolic link at TARGET. MODE, a
function of the file's permissions, gives those it gets instead. With GUARD, a
file no longer the one EXISTING describes is refused just before it is opened
\(CHECK-UNCHANGED). With BACKUP, a copy of the old content is made first and
MAPPINGS still reading TARGET's octets move onto it, so that nothing reads the
file while it is rewritten; the copy is removed once the new content is on
disk, and kept, with its name in the error, when the write fails. A file that
was not there is taken away again when the write fails, that very file alone, or
the error says that a part of the text may be left in it. WHOLE writes
the text with one call, as the files of pseudo file systems want. CANCEL is
heeded until the file itself is touched. Returns :DONE, or :STOPPED."
  (when existing
    ;; before any backup is made: a file this user cannot write is refused at once
    (handler-case (sb-posix:access (native target) sb-posix:w-ok)
      (sb-posix:syscall-error (e) (fail "write" target (sb-posix:syscall-errno e)))))
  (when (and cancel (car cancel))
    (return-from write-in-place :stopped))
  (multiple-value-bind (backup-fd backup-path)
      (if (and backup existing) (backup-copy target existing :cancel cancel :nofollow nofollow) (values nil nil))
    (when (and backup existing (null backup-fd))
      (return-from write-in-place :stopped))
    (flet ((drop-backup ()
             (when backup-fd
               (tuatara.runtime:close-fd-quietly backup-fd "the backup of ~a" target)
               (tuatara.runtime:ignoring-errors-reported ("taking away the backup ~a" backup-path)
                 (sb-posix:unlink backup-path))
               (setf backup-fd nil))))
      ;; the last moment a stop leaves the file as it was
      (when (and cancel (car cancel))
        (drop-backup)
        (return-from write-in-place :stopped))
      (when backup-fd
        (dolist (mapping mappings)
          (let ((fd (duplicate-fd backup-fd)))
            (unless (tuatara.text:retarget-mapping mapping fd)
              (sb-posix:close fd))))
        ;; they read the backup now: a lease on the file would only hold up this write
        (give-up-leases (lambda (lease) (member (lease-target lease) mappings))))
      (when guard
        (handler-bind ((file-changed-on-disk (lambda (e) (declare (ignore e)) (drop-backup))))
          (check-unchanged target existing)))
      (let* ((fd (handler-case (sb-posix:open (native target)
                                             (logior (cond ((not existing)
                                                            (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl))
                                                           (backup sb-posix:o-wronly)
                                                           (t (logior sb-posix:o-wronly sb-posix:o-trunc)))
                                                     sb-posix:o-noctty +o-cloexec+ (if nofollow +o-nofollow+ 0))
                                             #o666)
                  (sb-posix:syscall-error (e)
                    ;; nothing was written: the backup is not needed
                    (drop-backup)
                    (fail "open for writing" target (sb-posix:syscall-errno e)))))
             (written nil) (left nil))
        (tuatara.runtime:handling-errors-reported ("writing ~a" target)
            (unwind-protect
                 (progn
                   ;; where the file opened really is, whatever names led to it meanwhile
                   (check-writing target "write" :fd fd)
                   (if whole
                       (write-octets fd (tuatara.text:rope-octets rope) :path target)
                       (write-rope fd rope :path target :progress progress))
                   (when (and existing backup)
                     (handler-case (sb-posix:ftruncate fd (tuatara.text:rope-octet-length rope))
                       (sb-posix:syscall-error (e) (fail "shorten" target (sb-posix:syscall-errno e)))))
                   (when mode
                     (give-mode fd mode target))
                   (when sync (flush-fd fd target))
                   (when progress
                     (funcall progress (tuatara.text:rope-octet-length rope) (tuatara.text:rope-octet-length rope)))
                   (setf written t))
              (unless (or existing written)
                (setf left (take-away-part-written fd target)))
              (sb-posix:close fd))
          (writing-refused (e)
            (drop-backup)
            (error e))
          (error (e)
            (when backup-fd (tuatara.runtime:close-fd-quietly backup-fd "the backup of ~a" target))
            (error 'file-system-error :operation "write" :path target
                   :reason (format nil "~a~@[; the old content is kept in ~a~]~@[; ~a~]"
                                   (if (typep e 'file-system-error)
                                       (file-system-error-reason e)
                                       (tuatara.runtime:failure-words e :said t))
                                   backup-path left)))))
      (drop-backup)
      :done)))

(defun check-save-target (target existing expected directory class)
  "Signal why TARGET, in DIRECTORY on a file system of CLASS, cannot be saved to, when it
cannot: EXISTING, its STAMP, is not the one EXPECTED (WRITE-TEXT-FILE) or no regular file's,
or its directory is not there."
  ;; a pseudo file changes as it is read: there is nothing to guard
  (unless (or (eq expected :any) (eq class :pseudo) (null existing)
              (and expected (same-content-p expected existing)))
    (error 'file-changed-on-disk :path target))
  (when (and existing (not (eq (stamp-kind existing) :regular)))
    (error 'file-system-error :operation "save to" :path target
                              :reason (format nil "it is ~a" (kind-words (stamp-kind existing)))))
  (unless (path-stamp directory)
    (error 'file-system-error :operation "save" :path target :reason "its directory does not exist")))

(defun save-target-found (path expected follow-links)
  "The file a save as PATH writes, links followed with FOLLOW-LINKS, its STAMP, or NIL
when it is not there, and its FILE-SYSTEM-CLASS, once it is seen that it can be saved to
\(CHECK-SAVE-TARGET, EXPECTED as WRITE-TEXT-FILE has it). A save in place of it cut short
is put right first, so that it is the file last read. Refused (WRITING-REFUSED) where
nothing may be written."
  (let ((target (if follow-links (resolve-links path :writing "save") (expand-path path))))
    (check-writing target "save")
    (let* ((stamp (path-stamp target :follow follow-links))
           (existing (or (recover-before-saving target stamp) stamp))
           (class (directory-class (parent-path target))))
      (check-save-target target existing expected (parent-path target) class)
      (values target existing class))))

(defun write-text-file (rope path &key (expected :any) mappings cancel progress (follow-links t) mode naming)
  "Save ROPE as the file at PATH, renamed over it (WRITE-BY-RENAME) or in
place. EXPECTED is the STAMP the buffer last read or wrote, NIL for a file that
was not there, or :ANY to skip the check; a file changed since signals
FILE-CHANGED-ON-DISK (one deleted since is simply written again), after a save
in place of it cut short is put right (RECOVER-BEFORE-SAVING). MAPPINGS are
those still reading PATH's octets, moved to a copy before any write in place.
With FOLLOW-LINKS NIL, PATH itself is written: a symbolic link there, found
first or put there while the file is written, is refused, never followed. MODE,
a function of the permissions the file would have (a number, as #o644), gives
those it gets instead. NAMING, when given, is called just before the file has
the text at PATH, with the new file, or NIL when it is written in place, and the
file it becomes. Returns the new stamp, the file written (a symlink's
target), and true when only the changes were written, in place
\(WRITE-CHANGES-IN-PLACE), MAPPINGS still reading the file where it is
unchanged; or :STOPPED when CANCEL stopped it with the file untouched. Refused
\(WRITING-REFUSED) where nothing may be written, looked at again on the file
opened when it is written in place, and for a file another name of which is in
such a place."
  (with-places-looked-at-once ()
    (multiple-value-bind (target existing class) (save-target-found path expected follow-links)
      (let* ((directory (parent-path target))
             (in-place nil)
             (names (and existing (stamp-nlink existing)))
             (result
               (cond ((eq class :pseudo)
                      (write-in-place rope target existing :backup nil :sync nil :whole t :guard nil
                                                           :nofollow (not follow-links) :mode mode))
                     ((or (and names (> names 1))
                          (and existing (not (can-give-owner-p existing)))
                          (not (writable-p directory)))
                      (when naming (funcall naming nil (native target)))
                      (write-in-place rope target existing :mappings mappings :cancel cancel :progress progress
                                                           :nofollow (not follow-links) :mode mode))
                     (t (let* ((plan (and *ext4-save-in-place* mappings existing (not mode)
                                          (eq class :local)
                                          (not naming)
                                          (not (shares-blocks-p directory))
                                          (in-place-plan rope existing mappings)))
                               (r (or (and plan
                                           (setf in-place (write-changes-in-place rope target existing plan
                                                                                  :mappings mappings :cancel cancel
                                                                                  :progress progress)))
                                      (write-by-rename rope target existing :cancel cancel :progress progress
                                                                            :nofollow (not follow-links) :mode mode
                                                                            :naming naming))))
                          (when (and naming (eq r :refused)) (funcall naming nil (native target)))
                          (if (eq r :refused)
                              (write-in-place rope target existing :mappings mappings :cancel cancel :progress progress
                                                                   :nofollow (not follow-links) :mode mode)
                              r))))))
        (if (eq result :stopped)
            :stopped
            (values (path-stamp target :follow follow-links) target (eq in-place :done)))))))

;;; Files written together

(defun new-copy-refusal (path)
  "Why no new file can be written beside the file a save as PATH writes and take its place,
in words, or NIL when one can."
  (let* ((target (resolve-links path :writing "save")) (existing (path-stamp target)) (directory (parent-path target)))
    (cond ((eq (directory-class directory) :pseudo) "it is one of the system's own files")
          ((null existing) (and (not (writable-p directory)) "nothing can be made in its directory"))
          ((> (stamp-nlink existing) 1) "the file has a second name (a hard link)")
          ((not (can-give-owner-p existing)) "a new file cannot be given its owner and group")
          ((not (writable-p directory)) "nothing can be made in its directory"))))

(defun new-text-path (target)
  "Where the new text of the file TARGET is until it takes the file's place, when several
are saved together (WRITE-TEXT-FILES): beside it, named .NAME.tuatara-new."
  (hidden-beside target "tuatara-new"))

(defun new-text-left (path)
  "The file beside the one at PATH holding a new text of it that a save cut short, or
failed, never put in its place (NEW-TEXT-PATH), or NIL."
  (let ((left (new-text-path (resolve-links path))))
    (and (path-stamp left :follow nil :failure nil) left)))

(define-record (new-copy (:constructor make-new-copy (target existing)) (:copier nil))
  "The new text of TARGET, a file EXISTING describes (its STAMP, or NIL), being written
beside it together with others (WRITE-TEXT-FILES)."
  (target nil :read-only t :documentation "The file NEW-COPY is to take the place of.")
  (existing nil :read-only t :documentation "The STAMP of the file NEW-COPY is to take the place of, or NIL.")
  (text nil :documentation "The text of NEW-COPY, a rope, once it is worked out.")
  (temp nil :documentation "The file NEW-COPY is in, beside its target, or NIL.")
  (placed nil :documentation "True from just before NEW-COPY takes its target's place.")
  (result nil :documentation "What came of NEW-COPY: a list of the stamp and the name of the file written; or of NIL,
why it could not take its place, in words, the file its text is in, and why without the files named."))

(defun write-beside (copy cancel progress)
  "Write COPY, a NEW-COPY, beside its target, on disk under the name that says what it is
\(NEW-TEXT-PATH), or one of its own when that is taken. True when done; NIL when cancelled."
  (let* ((target (new-copy-target copy)) (directory (parent-path target)) (name (new-text-path target))
         (temp (write-new-copy (new-copy-text copy) target (new-copy-existing copy)
                               :cancel cancel :progress progress)))
    (case temp
      (:stopped nil)
      (:refused (error 'file-system-error :operation "save" :path target
                                          :reason "the file system lets no new file have a name"))
      (t (setf (new-copy-temp copy) temp)
         (when (tuatara.runtime:ignoring-errors-reported ("naming the new text of ~a" target)
                 (call-with-directory
                  directory
                  (lambda (dirfd)
                    (rename-without-replacing dirfd (tuatara.text:string-octets (native-file-name temp))
                                              dirfd (tuatara.text:string-octets (native-file-name name)) name)
                    t)
                  "save in"))
           (setf (new-copy-temp copy) name))
         (sync-directory directory)
         t))))

(defun put-copies-in-place (copies stopped-p)
  "Rename each of COPIES, NEW-COPYs on disk beside their targets, over its target, the
directories all held open and looked at first and no target changed since. True once the
first has its place: what comes of each is its result, and one that cannot take its place
stays where it is, named there. NIL, none renamed, when STOPPED-P, a function, is true
just before."
  (labels ((failed (copy condition)
             (let ((temp (new-copy-temp copy)))
               (list nil (format nil "~a~@[; its new text is in ~a~]" condition (and temp (native temp))) temp
                     (format nil "~a~:[~;; its new text is kept beside it~]" (failure-reason condition) temp))))
           (put (held)
             (when (funcall stopped-p) (return-from put-copies-in-place nil))
             (dolist (copy copies) (check-unchanged (new-copy-target copy) (new-copy-existing copy)))
             (loop with begun = nil
                   for (copy dirfd own) in held
                   for target = (new-copy-target copy)
                   do (setf (new-copy-placed copy) t)
                      (handler-case
                          (cond ((rename-new-copy dirfd (new-copy-temp copy) own target)
                                 (setf begun t (new-copy-temp copy) nil)
                                 (sync-directory (parent-path target))
                                 (setf (new-copy-result copy) (list (path-stamp target) target)))
                                (t (error 'file-system-error :operation "save" :path target
                                                             :reason "the file system lets no new file take its name")))
                        ;; also one asked to stop: the first has its place, and what holds the others' text is said
                        (serious-condition (e)
                          ;; nothing has changed yet: all stay as they were
                          (unless begun
                            (setf (new-copy-placed copy) nil)
                            (error e))
                          (setf (new-copy-result copy) (failed copy e)))))
             t)
           (hold (left held)
             (if (null left)
                 (put (reverse held))
                 (call-with-parent (new-copy-target (first left))
                                   (lambda (dirfd own) (hold (rest left) (cons (list (first left) dirfd own) held)))
                                   :writing "save"))))
    (hold copies '())))

(defun write-text-files (files &key cancel progress)
  "Save several FILES together, all of them or none, so that what went from one to another
is on disk in one of them at every moment, a crash included. Each of FILES is a list of its
path, the stamp it is expected to have (as WRITE-TEXT-FILE has it) and a function giving
its text, a rope. All are looked at first, then every text is worked out, then each written
whole beside its file, on disk, and only then does the first take its file's place. Returns
a list, for each a list of its new stamp and the file written, or, when one could not take
its place after others had, of NIL, why, in words, the file its new text is in, and why without
the files named (FAILURE-REASON). Returns :STOPPED when CANCEL
stopped it, and signals what went wrong, with every file as it was. PROGRESS is called with
the path, the octets written and their total."
  (with-places-looked-at-once ()
    (let ((copies (loop for (path expected) in files
                        collect (multiple-value-bind (target existing) (save-target-found path expected t)
                                  (let ((why (new-copy-refusal target)))
                                    (when why (error 'file-system-error :operation "save" :path target :reason why)))
                                  (make-new-copy target existing))))
          (placed nil))
      (unless (= (length copies) (length (remove-duplicates copies :key #'new-copy-target :test #'equal)))
        (refuse "Two of the texts to save together are of one file"))
      (flet ((stopped-p () (and cancel (car cancel))))
        (unwind-protect
             (progn
               (loop for copy in copies
                     for (nil nil text) in files
                     do (when (stopped-p) (return-from write-text-files :stopped))
                        (setf (new-copy-text copy) (funcall text)))
               (loop for copy in copies
                     for (path) in files
                     do (unless (write-beside copy cancel
                                              (let ((path path))
                                                (and progress
                                                     (lambda (done total) (funcall progress path done total)))))
                          (return-from write-text-files :stopped)))
               (setf placed (put-copies-in-place copies #'stopped-p))
               (if placed (mapcar #'new-copy-result copies) :stopped))
          ;; once one has taken its place, the others' new texts may be all there is of what went from it
          (unless (or placed (some #'new-copy-placed copies))
            (dolist (copy copies)
              (when (new-copy-temp copy) (take-away-new-copy (new-copy-temp copy))))))))))

(defun protected-mappings (buffer)
  "The mappings of BUFFER that read its file's own octets, which a write in place must move first."
  (let ((mapping (tuatara.buffer:buffer-mapping buffer)))
    (and mapping (member (file-isolation buffer) '(:direct :pending :leased)) (list mapping))))

(defun record-save (buffer path stamp content rope &optional in-place)
  "Note that BUFFER's text of content number CONTENT, ROPE, is saved as PATH,
now at STAMP. A buffer that read its old file directly no longer does (the old
file has no name now, or the buffer reads the backup), so it counts as a
snapshot; unless only the changes were written, IN-PLACE: it then reads the
file where nothing changed, kept as before."
  (setf (tuatara.buffer:buffer-file buffer) path
        (buffer-file-stamp buffer) stamp
        (tuatara.buffer:buffer-local buffer :disk-state) nil)
  (note-file-tail buffer rope)
  (forget-new-text-left buffer)
  (tuatara.buffer:buffer-mark-saved buffer content)
  (when (and (not in-place) (member (file-isolation buffer) '(:direct :pending :leased)))
    (stop-snapshots-of buffer)
    (give-up-leases (lambda (lease) (eq (lease-buffer lease) buffer)))
    (setf (tuatara.buffer:buffer-local buffer :file-isolation) :snapshot)))

(defun check-savable (buffer path)
  "Signal an error unless BUFFER can be saved as PATH: it has a file or PATH,
and its text is still what was read (not stale)."
  (unless path (refuse "Buffer ~a has no file to save to" (tuatara.buffer:buffer-name buffer)))
  (when (eq (file-disk-state buffer) :stale)
    (refuse "Buffer ~a cannot be saved: its file was rewritten on disk while the buffer was shown from it, ~
so its text is no longer what was read. Revert it to read the file again."
           (tuatara.buffer:buffer-name buffer))))

(defun save-expected (buffer path force)
  "What a save of BUFFER as PATH checks the file on disk against: the stamp the
buffer read or wrote; FORCE when that is a stamp, the file as it may be written
over; :ANY when FORCE is T or when PATH is another file."
  (cond ((or (eq force t) (not (equal path (tuatara.buffer:buffer-file buffer)))) :any)
        (t (or force (buffer-file-stamp buffer)))))

(defgeneric host-save-transform (host buffer path)
  (:documentation "The transform of BUFFER's text for its save as PATH, asked on the editor's
thread as the save begins: NIL to write its text as it is, or a function of its
text (a rope) returning what is written instead (octets or a rope), called on
the thread that writes; an encrypted file's text encrypted before anything
touches the disk. The function given the text lets go of what it holds (a
passphrase wiped) itself, whether it returns or signals; a save that stops
before it gives the text, or that gets no thread to write on, calls it once
with NIL instead, for it to let go. It may signal an error to refuse the
save.")
  (:method ((host tuatara.runtime:host) buffer path)
    (declare (ignore buffer path))
    nil))

(defun transformed-text (transform rope)
  "ROPE as TRANSFORM has it written, a rope; ROPE itself without TRANSFORM."
  (if transform
      (let ((data (funcall transform rope)))
        (if (tuatara.text:rope-p data) data (tuatara.text:octets->rope (coerce data 'tuatara.text:octets))))
      rope))

;;; Saving in the background

;; a save of the buffer is a job in the background (TUATARA.RUNTIME:JOB)
(define-record (save-job (:include tuatara.runtime:job) (:constructor %make-save-job) (:copier nil))
  "A save of BUFFER's text at VERSION (of content number CONTENT) as PATH
running in the background, a job (TUATARA.RUNTIME:JOB): DONE of TOTAL octets
written; STAMP and TARGET, the file written, once done, and IN-PLACE when
only the changes were written."
  (path nil :documentation "The file a save job writes.")
  (version nil :documentation "The version of the buffer's text a save job writes.")
  (content nil :documentation "The content number of the buffer a save job writes.")
  (done 0 :documentation "How many octets a save job has written so far.")
  (total 0 :documentation "The octets a save job writes.")
  (stamp nil :documentation "The stamp of the file a finished save job wrote.")
  (target nil :documentation "The file a finished save job wrote: a symlink's target.")
  (written nil :documentation "The text a save job writes, as transformed for the file, or NIL until it is worked out.")
  (in-place nil :documentation "True when a finished save job wrote only the changes, in place.")
  (mates '() :documentation "The save jobs whose files are written together with a save job's, it among them; NIL for
one saved alone.")
  (left nil :documentation "The file a failed save job left its new text in, written whole, or NIL.")
  (reason nil :documentation "Why a save job of several files failed, in words without the files named, or NIL."))

(setf (documentation 'save-job-buffer 'function) "The buffer a save job saves."
      (documentation 'save-job-status 'function) "A save job's status: :RUNNING, :DONE, :STOPPED or :FAILED."
      (documentation 'save-job-error 'function) "Why a save job failed, in words."
      (documentation 'save-job-started 'function) "The internal real time a save job began."
      (documentation 'save-job-thread 'function) "The thread a save job runs on.")

(defun saves ()
  "The saves in the background, the oldest first: running, or ended and not yet
taken in."
  (remove-if-not #'save-job-p tuatara.runtime:*jobs*))

(defun saves-running ()
  "The saves running in the background, the oldest first."
  (remove-if-not (lambda (job) (eq (save-job-status job) :running)) (saves)))

(defun save-of (buffer)
  "The save of BUFFER running in the background, or NIL."
  (find buffer (saves-running) :key #'save-job-buffer))

(defun changes-unsaved-p (buffer)
  "True when BUFFER has changes neither saved nor being saved: its text is not
the one last saved, nor the one a save running in the background writes."
  (and (tuatara.buffer:buffer-modified-p buffer)
       (let ((save (save-of buffer)))
         (not (and save (= (save-job-content save) (tuatara.buffer:buffer-content-number buffer)))))))

(defun saving-p (buffer)
  "True while a save of BUFFER runs or has ended without being taken in: the
file on disk is then the editor's own doing."
  (and (find buffer (saves) :key #'save-job-buffer) t))

(defun save-progress (job)
  "How much of JOB is done, from 0 to 100."
  (if (zerop (save-job-total job)) 100 (min 100 (floor (* 100 (save-job-done job)) (save-job-total job)))))

(defmethod tuatara.runtime:job-percent ((job save-job)) (min 99 (save-progress job)))
(tuatara.runtime:define-job-words save-job
  :doing "Saving"
  :description (format nil
                       "Saving ~a to ~a"
                       (tuatara.buffer:buffer-name (save-job-buffer job))
                       (native (save-job-path job)))
  :verb (format nil "save ~a" (tuatara.buffer:buffer-name (save-job-buffer job)))
  :left-words "the file is as it was"
  :at-exit :wait)
(defmethod tuatara.runtime:job-consequence ((job save-job)) "The file stays as it was")
(defmethod tuatara.runtime:job-holds-queue-p ((job save-job)) nil)
(defmethod tuatara.runtime:job-shows-processing-p ((job save-job)) nil)

(defmethod tuatara.runtime:job-take-in ((job save-job))
  "A save done marks its buffer saved as of the text it wrote; one that failed with its new text written beside its
file has that noted with the buffer."
  (when (eq (tuatara.runtime:published (save-job-status job)) :done)
    (record-save (save-job-buffer job) (save-job-path job) (save-job-stamp job) (save-job-content job)
                 (or (save-job-written job) (tuatara.text:version-rope (save-job-version job)))
                 (save-job-in-place job)))
  (when (save-job-left job)
    (setf (tuatara.buffer:buffer-local (save-job-buffer job) :new-text-left)
          (cons (save-job-left job) (path-stamp (save-job-left job) :follow nil :failure nil)))))

(defun forget-new-text-left (buffer)
  "Take away the file a failed save of BUFFER left its new text in, unless another has
taken its place: BUFFER is saved now."
  (destructuring-bind (&optional left . stamp) (shiftf (tuatara.buffer:buffer-local buffer :new-text-left) nil)
    (when (and left stamp (same-content-p stamp (path-stamp left :follow nil :failure nil)))
      (take-away-new-copy left))))

(defun changed-under-save (buffer path &optional (expected (save-expected buffer (expand-path path) nil)))
  "The stamp of the file at PATH when it is not as BUFFER last read or saved it, so that a
save there is refused with FILE-CHANGED-ON-DISK, NIL when it may be written; EXPECTED is
what a save expects there (SAVE-EXPECTED)."
  (unless (or (eq expected :any) (eq (tuatara.buffer:buffer-local buffer :file-class) :pseudo))
    (let* ((target (resolve-links path :writing "save"))
           (existing (tuatara.runtime:ignoring-errors-reported ("examining ~a" path)
                       (path-stamp target))))
      (unless (or (null existing) (and expected (same-content-p expected existing)) (journal-there-p target))
        existing))))

(defun begin-save (buffer path force)
  "Begin a save of BUFFER as PATH, on the editor's thread, as every save begins:
refused when BUFFER cannot be saved there (CHECK-SAVABLE) or is being saved
already (SAVING-P), and with FILE-CHANGED-ON-DISK when the file there is not as the buffer
last read or saved it, unless FORCE (SAVE-EXPECTED); a file with the journal of a save in place
cut short beside it is put right first and checked then, as it is written
\(WRITE-TEXT-FILE). A question may be asked first, of a drive not answering
\(ASK-BEFORE-WRITING) or by the transform, BUFFER's text changing while the
answer is waited for: what is saved is the text as it is once it was answered.
It is refused when the buffer's file has another name by then, renamed or saved
elsewhere meanwhile. Six values: PATH in full, the stamp the file is expected to
have (SAVE-EXPECTED), BUFFER's version and its content number, the transform of
its text (HOST-SAVE-TRANSFORM) and the mappings the writing must leave whole."
  (flet ((check (listed)
           ;; one never listed, as a program may save, counts as there
           (when (and listed (not (tuatara.buffer:live-buffer-p buffer)))
             (refuse "Buffer ~a was killed meanwhile: nothing saved" (tuatara.buffer:buffer-name buffer)))
           (check-savable buffer path)
           (when (saving-p buffer)
             (refuse "Buffer ~a is already being saved" (tuatara.buffer:buffer-name buffer)))))
    (check nil)
    (let* ((path (expand-path path))
           (own (equal path (tuatara.buffer:buffer-file buffer)))
           (expected (save-expected buffer path force)))
      (when (changed-under-save buffer path expected)
        (error 'file-changed-on-disk :path path))
      (ask-before-writing path "save")
      (let* ((listed (tuatara.buffer:live-buffer-p buffer)) (begun nil)
             (transform (host-save-transform tuatara.runtime:*host* buffer path)))
        ;; looked at again, for another save, a revert or a kill may have come while a question waited
        (unwind-protect
             (progn (check listed)
                    ;; what is at the old name now is not the buffer's file, nor what the question was about
                    (when (and own (not (equal path (tuatara.buffer:buffer-file buffer))))
                      (refuse "The file of buffer ~a was given another name meanwhile: nothing saved"
                              (tuatara.buffer:buffer-name buffer)))
                    (multiple-value-prog1
                        (values path (save-expected buffer path force) (tuatara.buffer:buffer-version buffer)
                                (tuatara.buffer:buffer-content-number buffer) transform (protected-mappings buffer))
                      (setf begun t)))
          (when (and transform (not begun)) (ignore-errors (funcall transform nil))))))))

(defun let-transform-go (transform)
  "Have TRANSFORM (HOST-SAVE-TRANSFORM), or NIL, which is never given the text, let go of what it holds."
  (when transform (ignore-errors (funcall transform nil))))

(defun make-save-of (buffer path version content &rest more)
  "The job that saves BUFFER's text at VERSION, whose content number is CONTENT, as PATH, with MORE of its slots."
  (apply #'%make-save-job :buffer buffer :path path :version version :content content
                          :total (tuatara.text:rope-octet-length (tuatara.text:version-rope version))
                          more))

(defun start-save (buffer &key (path (tuatara.buffer:buffer-file buffer)) force around)
  "Save BUFFER as PATH in the background: its text as it is now is written while
the buffer stays usable, edits included. Checked first as every save is
\(BEGIN-SAVE): with FORCE T it is written over whatever is there, with a stamp
over the file as that says it is and no other. AROUND, when given,
a function, is called on the thread that writes with the function that writes
the file, and calls it: with nothing, or with a NAMING as WRITE-TEXT-FILE takes
it. Returns the job; FINISH-SAVES takes it in."
  (multiple-value-bind (path expected version content transform mappings) (begin-save buffer path force)
    (let ((job (make-save-of buffer path version content)))
      (flet ((let-go () (let-transform-go (shiftf transform nil))))
        (tuatara.runtime:start-job-thread
         job (lambda (job)
               (unwind-protect
                    (progn
                      (setf (save-job-written job)
                            (transformed-text (shiftf transform nil) (tuatara.text:version-rope version)))
                      (multiple-value-bind (stamp target in-place)
                          (funcall (or around #'funcall)
                                   (lambda (&optional naming)
                                     (write-text-file (save-job-written job) path
                                                      :expected expected :mappings mappings
                                                      :cancel (save-job-cancel job) :naming naming
                                                      :progress (lambda (done total) (declare (ignore total))
                                                                  (setf (save-job-done job) done)))))
                        (if (eq stamp :stopped)
                            (tuatara.runtime:publish (save-job-status job) :stopped)
                            (progn (setf (save-job-stamp job) stamp (save-job-target job) target
                                         (save-job-in-place job) in-place)
                                   (tuatara.runtime:publish (save-job-status job) :done)))))
                 (let-go)))
         :name "tuatara save")
        ;; no thread to write on: the job has failed, and its work never runs
        (unless (tuatara.runtime:job-thread job) (let-go)))
      job)))

(defun start-saves (buffers &key force)
  "Save each of BUFFERS as its file in the background, all of them or none
\(WRITE-TEXT-FILES), their texts as they all are now. Each is checked first as every save
is (BEGIN-SAVE). FORCE is a list of (BUFFER . STAMP), each buffer's file to be written over
while it is as STAMP, the first there for a buffer, says. One thread does
the work, and the jobs, one for each of BUFFERS and in their order, end together
\(SAVE-JOB-MATES). Returns the jobs."
  (let ((files '()) (jobs '()) (begun nil))
    (flet ((let-go () (dolist (file files) (let-transform-go (shiftf (third file) nil)))))
      (unwind-protect
           (progn
             (dolist (buffer buffers)
               (multiple-value-bind (path expected version content transform)
                   (begin-save buffer (tuatara.buffer:buffer-file buffer) (cdr (assoc buffer force)))
                 (declare (ignore version content))
                 (push (list path expected transform) files)))
             (setf files (nreverse files))
             ;; a question about one may have waited while another was killed, or its file given another name
             (loop for buffer in buffers
                   for (path) in files
                   do (unless (and (tuatara.buffer:live-buffer-p buffer)
                                   (equal path (expand-path (tuatara.buffer:buffer-file buffer))))
                        (refuse "Buffer ~a was killed, or its file given another name, meanwhile: nothing saved"
                                (tuatara.buffer:buffer-name buffer)))
                      (check-savable buffer path))
             ;; every text taken at one moment, so that what went from one to another is in one of them
             (setf jobs (loop with cancel = (list nil)
                              for buffer in buffers
                              for (path) in files
                              collect (make-save-of buffer path (tuatara.buffer:buffer-version buffer)
                                                    (tuatara.buffer:buffer-content-number buffer) :cancel cancel)))
             (dolist (job jobs) (setf (save-job-mates job) jobs))
             (tuatara.runtime:start-job-thread
              (first jobs)
              (lambda (first)
                (declare (ignore first))
                (unwind-protect (write-saves-together jobs files)
                  (let-go)))
              :with (rest jobs) :name "tuatara save")
             (setf begun (tuatara.runtime:job-thread (first jobs))))
        (unless begun (let-go))))
    jobs))

(defun write-saves-together (jobs files)
  "The work of START-SAVES: write the texts of JOBS to FILES, each a list of the path, the
stamp expected there and the transform of the text, taken out as it is given the text."
  (let ((results (handler-bind ((error (lambda (e)
                                         (let ((reason (failure-reason e)))
                                           (dolist (job jobs) (setf (save-job-reason job) reason))))))
                   (write-text-files
                    (loop for job in jobs
                          for file in files
                          collect (let ((job job) (file file))
                                    (list (first file) (second file)
                                          (lambda ()
                                            (setf (save-job-written job)
                                                  (transformed-text (shiftf (third file) nil)
                                                                    (tuatara.text:version-rope
                                                                     (save-job-version job))))))))
                    :cancel (save-job-cancel (first jobs))
                    :progress (lambda (path done total)
                                (declare (ignore total))
                                (setf (save-job-done (find path jobs :key #'save-job-path :test #'equal))
                                      done))))))
    ;; the first, whose thread this is, last: once it is seen to have ended they all have
    (loop for (job . result) in (reverse (mapcar #'cons jobs (if (listp results) results (mapcar (constantly results)
                                                                                                 jobs))))
          do (cond ((eq result :stopped) (tuatara.runtime:publish (save-job-status job) :stopped))
                   ((null (first result))
                    (setf (save-job-error job) (second result) (save-job-left job) (third result)
                          (save-job-reason job) (fourth result))
                    (tuatara.runtime:publish (save-job-status job) :failed))
                   (t (setf (save-job-stamp job) (first result) (save-job-target job) (second result))
                      (tuatara.runtime:publish (save-job-status job) :done))))))

(defun await-save (job)
  "In the thread of another job, wait until JOB, a save, has ended, looking now and then
whether that other was asked to stop: a drive may never answer. True when JOB wrote its
file."
  (loop with thread = (save-job-thread job)
        while (and thread (sb-thread:thread-alive-p thread))
        do (tuatara.runtime:job-check-stop)
           (sb-thread:join-thread thread :timeout 1/5 :default nil))
  (eq :done (save-job-status job)))

(defun finish-saves ()
  "Take in the saves that have ended, on the editor's thread: a finished one
marks its buffer saved as of the text it wrote. Returns the jobs taken in."
  (tuatara.runtime:take-in-jobs #'save-job-p))

(defun settle-file-work (buffer)
  "Kill-buffer function: stop the counting of BUFFER's lines and the snapshot
serving it, give up its leases, and wait for a save of it running in the
background to end, so that nothing reads BUFFER's mapping once it is closed.
When text of BUFFER is kept elsewhere (TUATARA.BUFFER:BUFFER-LENT-P), its
snapshots and leases serve that text instead (LEND-FILE-GUARDS); so too when
its file is being copied for a program about to write it, a large file on a
slow drive taking long: the copy goes on and the mapping is kept until nothing
reads it, the buffer killed at once."
  (stop-indexing buffer)
  (cond ((tuatara.buffer:buffer-lent-p buffer) (lend-file-guards buffer))
        (t (stop-snapshots-of buffer)
           (give-up-leases (lambda (lease) (eq (lease-buffer lease) buffer)))
           (when (sb-thread:with-mutex (*lease-lock*)
                   (some (lambda (lease)
                           (and (eq (lease-buffer lease) buffer) (eq (lease-status lease) :moving))) *leases*))
             (setf (tuatara.buffer:buffer-lent-p buffer) t)
             (lend-file-guards buffer))))
  (let ((job (save-of buffer)))
    (when job
      ;; a save that does not end in time (a write stuck on a hung mount) is left to end on its own, the
      ;; file's mapping kept for it
      (unless (tuatara.runtime:join-within (save-job-thread job))
        (setf (tuatara.buffer:buffer-lent-p buffer) t)
        (lend-file-guards buffer)
        (tuatara.runtime:left-running (save-job-thread job)
                                      (format nil "Saving ~a" (tuatara.buffer:buffer-name buffer)))))))

(defun lend-file-guards (buffer)
  "Let the snapshots and leases of BUFFER, which is being killed, go on without
it, for its text kept elsewhere: a snapshot finishes its copy, and a lease
holds its mapping weakly and is given up once nothing reads the mapping."
  (dolist (snapshot (snapshots))
    (when (eq (snapshot-served snapshot) buffer)
      (setf (snapshot-served snapshot) nil)))
  (sb-thread:with-mutex (*lease-lock*)
    (dolist (lease *leases*)
      (when (eq (lease-buffer lease) buffer)
        (lend-lease lease)))))

(defun lend-lease (lease)
  "Let LEASE serve no buffer, holding its mapping weakly: it is given up once
nothing reads the mapping. Called with *LEASE-LOCK* held."
  (setf (lease-buffer lease) nil)
  (unless (sb-ext:weak-pointer-p (lease-mapping lease))
    (setf (lease-mapping lease) (sb-ext:make-weak-pointer (lease-mapping lease)))))

(pushnew 'forget-arriving-file tuatara.buffer:*kill-buffer-functions*)
(pushnew 'settle-file-work tuatara.buffer:*kill-buffer-functions*)
