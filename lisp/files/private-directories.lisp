;;;; lisp/files/private-directories.lisp --- Directories for one session alone, swept when abandoned.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Copies made for programs outside, exports and views live in directories
;;;; of the cache and state directories made for you alone. Those a session
;;;; holds are kept fresh while it runs; those left by sessions long gone are
;;;; deleted, the old ones by the rule of the cache (cache.lisp).

(in-package #:tuatara.defaults)

(defun directory-identity (path)
  "What tells the directory at PATH from every other, one made later in its place
too: its inode and when it was born, as a string. NIL when there is no
directory there, or a link, or its file system keeps no birth time: an inode's
number alone is given again to the next directory made."
  (let ((bare (string-right-trim "/" (tuatara.io:native path))))
    (let* ((stamp (tuatara.io:path-stamp bare :follow nil :failure nil))
           (born (and stamp (eq (tuatara.io:stamp-kind stamp) :directory)
                      (getf (tuatara.io:path-times bare) :born))))
      (and born (format nil "~d ~d" (tuatara.io:stamp-ino stamp) born)))))

(defun note-cache-top-made (base top)
  "Note that TOP (ending in /), a directory just made in the directory BASE, is
Tuatara's, when BASE is the cache directory *CACHE-DIRECTORY* names, which may
hold other things of yours: a line of its identity (DIRECTORY-IDENTITY) and name
in made-directories there (CACHE-TOPS-MADE)."
  (let* ((base (tuatara.io:slash-ended (tuatara.io:native base)))
         (identity (and (string= base (tuatara.io:slash-ended (tuatara.io:native (tuatara.io:cache-directory))))
                        (directory-identity (concatenate 'string base top)))))
    (when identity
      (tuatara.io:append-to-file (concatenate 'string base "made-directories")
                                 (format nil "~a ~a~%" identity (escape-path top))))))

(defun cache-tops-made ()
  "The directories in the cache directory *CACHE-DIRECTORY* names that Tuatara
made (NOTE-CACHE-TOP-MADE), names ending in /: those noted whose identity is
still the one noted (DIRECTORY-IDENTITY), so that one of yours made later under
the same name is not among them; none when the note of them cannot be read, and
a line of it that makes no sense is passed over.
Reads the disk: for a thread of its own."
  (let* ((root (tuatara.io:slash-ended (tuatara.io:native (tuatara.io:cache-directory))))
         (file (concatenate 'string root "made-directories")))
    (when (eq :regular (tuatara.io:path-kind file :follow nil))
      (loop for line in (ignoring-errors-reported ("reading ~a" file)
                          (tuatara.text:text-lines (tuatara.text:octets-string (tuatara.io:file-octets file))))
            for inode-end = (position #\Space line)
            for end = (and inode-end (position #\Space line :start (1+ inode-end)))
            for top = (and end (ignoring-errors-reported ("reading a line of ~a" file)
                                 (let ((top (unescape-path (subseq line (1+ end)))))
                                   (and (equal (subseq line 0 end) (directory-identity (concatenate 'string root top)))
                                        top))))
            when top
              collect top))))

(defun cache-directory-chosen-p ()
  "True when the cache is in the directory *CACHE-DIRECTORY* names, which may
hold other things of yours; false in the standard one, which is Tuatara's alone,
and while the one named is away and the cache kept in memory."
  (and *cache-directory* (not (tuatara.io:directory-in-memory-p '*cache-directory*))))

(defun cache-top-known-made-p (place)
  "True when what PLACE, a name within the cache directory (latex/, latex/a/), is
in or is may be cleared of what is old: any in the standard cache directory, but
in one of your choosing only where its first directory is one Tuatara is known
to have made (CACHE-TOPS-MADE). Reads the disk: for a thread of its own."
  (or (not (cache-directory-chosen-p))
      (and (member (subseq place 0 (1+ (position #\/ place))) (cache-tops-made) :test #'string=) t)))

(defun private-directory-in (base name)
  "The directory NAME (ending in /, latex/pictures/ for one within another)
in the directory BASE, for you alone, made with those above it when it is
not there (ENSURE-PRIVATE-DIRECTORY); its native name, ending in /. The first
directory of NAME, made in a cache directory of your choosing, is noted as
Tuatara's (NOTE-CACHE-TOP-MADE)."
  (let* ((path (tuatara.io:path-join (tuatara.io:native base) name))
         (top (subseq name 0 (1+ (position #\/ name))))
         (bare (string-right-trim "/" (tuatara.io:path-join (tuatara.io:native base) top)))
         (new (and *cache-directory* (null (tuatara.io:path-kind bare :follow nil)))))
    (prog1 (tuatara.io:ensure-private-directory path)
      (when new
        (ignoring-errors-reported ("noting ~a" path) (note-cache-top-made base top))))))

(defvar *cache-directories-made* (make-hash-table :test 'equal :synchronized t)
  "The native name of each directory PRIVATE-CACHE-DIRECTORY made or found,
by the NAME it was asked for.")

(defun private-cache-directory (name)
  "The directory NAME (ending in /) in the cache directory, for you alone, made
when it is not there; its native name, ending in /."
  (setf (gethash name *cache-directories-made*) (private-directory-in (tuatara.io:cache-directory) name)))

(defun remote-copy-p (path)
  "True when PATH, a pathname or a native name, is in the directory of the
copies of files read from another machine, kept in the cache only to save
reading them again: a name not worth remembering. Told by name alone, the disk
not asked."
  (let ((copies (gethash "remote/" *cache-directories-made*)))
    (and copies (uiop:string-prefix-p copies (tuatara.io:native path)))))

(defun private-state-directory (name)
  "The directory NAME (ending in /) in the state directory, which keeps what
lasts from one session to the next, for you alone, made when it is not
there; its native name, ending in /."
  (private-directory-in (tuatara.io:state-directory) name))

(defvar *private-directories-held* (make-hash-table :test 'equal :synchronized t)
  "The private directories this session made and still uses (NEW-PRIVATE-DIRECTORY),
by native name ending in /: FORGET-OLD-COPIES leaves them be, however old,
and KEEP-PRIVATE-DIRECTORIES-FRESH keeps them from looking old to other sessions.")

(defvar *private-directories-touched* 0
  "When KEEP-PRIVATE-DIRECTORIES-FRESH last marked the private directories held as
used, in universal time.")

(defvar *session-notes* '()
  "Where this session notes the private directories it makes in the cache
directory (NOTE-PRIVATE-DIRECTORY), each (ROOT . FILE): ROOT the cache directory
of then, FILE in a directory of the session's own there, locked while it runs.")

(defvar *session-notes-lock* (sb-thread:make-mutex :name "session notes")
  "Held while *SESSION-NOTES* is looked up or added to.")

(defun note-private-directory (place)
  "Note PLACE, a private directory about to be made, as this session's, when it
is in the cache directory: other sessions are told by it that PLACE is of a
session still running (RUNNING-PRIVATE-DIRECTORIES)."
  (let ((root (tuatara.io:slash-ended (tuatara.io:native (tuatara.io:cache-directory)))))
    (when (uiop:string-prefix-p root place)
      (let ((file (sb-thread:with-mutex (*session-notes-lock*)
                    (or (let ((file (cdr (assoc root *session-notes* :test #'string=))))
                          ;; the cache may have been deleted by hand since
                          (and file (tuatara.io:path-kind (tuatara.io:parent-path file)) file))
                        (let ((file (tuatara.io:path-join (make-owned-directory "running/") "made")))
                          (push (cons root file) *session-notes*)
                          file)))))
        (tuatara.io:append-to-file file (format nil "~a~%" (escape-path (subseq place (length root)))))))))

(defun running-private-directories ()
  "The private directories in the cache directory that sessions still running
made, this one among them, and that are still there; native names ending in /.
Reads the disk: for a thread of its own."
  (let* ((root (tuatara.io:slash-ended (tuatara.io:native (tuatara.io:cache-directory))))
         (notes (concatenate 'string root "running/")))
    (when (tuatara.io:path-kind notes)
      (loop for (session) in (tuatara.io:directory-entries notes)
            for own = (tuatara.io:path-join notes session)
            for made = (tuatara.io:path-join own "made")
            when (and (tuatara.io:lock-file-held-p (tuatara.io:path-join own "owner.lock"))
                      (eq :regular (tuatara.io:path-kind made :follow nil)))
              append (loop for line in (tuatara.text:text-lines
                                        (tuatara.text:octets-string (tuatara.io:file-octets made)))
                           for place = (concatenate 'string root (unescape-path line))
                           when (and (plusp (length line)) (eq :directory (tuatara.io:path-kind place :follow nil)))
                             collect place)))))

(defun new-private-directory (directory &key (hold t) (noted t))
  "A new directory of its own in DIRECTORY, its name random, for you alone,
made; what DIRECTORY holds that was last used more than *CACHE-KEEP* ago is
deleted meanwhile in the background, when it is in the cache directory
\(SWEEP-OLD-COPIES). With HOLD (as standard), the directory is kept, however
old, until DELETE-PRIVATE-DIRECTORY deletes it or the session ends; with HOLD
NIL, it goes *CACHE-KEEP* after it was last changed, as the copies opened in
other programs do, unless it is an entry of the cache in use or pinned
\(\\[cache-manager]). It is noted as this session's (NOTE-PRIVATE-DIRECTORY)
unless NOTED is NIL, for one with a lock of its own."
  (sweep-old-copies directory)
  (let ((place (tuatara.io:path-join directory (tuatara.io:slash-ended (tuatara.io:random-name)))))
    (when noted
      (ignoring-errors-reported ("noting ~a" place) (note-private-directory place)))
    (tuatara.io:make-directory place #o700)
    (when hold
      (setf (gethash place *private-directories-held*) t))
    place))

(defun make-owned-directory (name &key (base (tuatara.io:cache-directory)))
  "A new directory of its own in NAME (ending in /, in the directory BASE, by
default the cache directory), its file owner.lock locked from the moment it
is made while the session runs, and then naming this machine, so that no
other session, whatever process numbers it sees, takes it for one left
behind (FORGET-ABANDONED-DIRECTORIES). Returns the directory, a native name ending
in /, and the descriptor of the lock, to close when the directory is deleted."
  (let* ((directory (new-private-directory (private-directory-in base name) :noted nil))
         (lock (tuatara.io:path-join directory "owner.lock"))
         (fd (tuatara.io:open-lock-file lock)))
    (tuatara.io:write-octets fd (tuatara.text:string-octets (machine-instance)) :path lock)
    (values directory fd)))

(defun forget-abandoned-directories (name &key own base before)
  "Delete the directories in NAME (in the directory BASE, by default the cache
directory) that sessions on this machine no longer running made with
MAKE-OWNED-DIRECTORY and left (they crashed): each whose owner.lock names this
machine and no session holds, BEFORE, a function of the directory, called
first, when given; and one with no owner.lock, made more than an hour ago, but
in a cache directory of your choosing only where Tuatara is known to have made
NAME (CACHE-TOP-KNOWN-MADE-P).
OWN, a directory of this session, stays. Another machine's, sharing the
directory, are its own to judge."
  (let* ((*cache-directory* *cache-directory*) ; the same all through, whatever is set meanwhile
         (cache (tuatara.io:cache-directory))
         (base (or base cache))
         (all (private-directory-in base name))
         (hour-ago (- (get-universal-time) 3600))
         (known (or (string/= (tuatara.io:slash-ended (tuatara.io:native base))
                              (tuatara.io:slash-ended (tuatara.io:native cache)))
                    (cache-top-known-made-p name))))
    (dolist (entry (ignoring-errors-reported ("listing ~a" all) (tuatara.io:directory-entries all)))
      (let* ((directory (tuatara.io:slash-ended (tuatara.io:path-join all (first entry))))
             (lock (tuatara.io:path-join directory "owner.lock")))
        (unless (equal directory own)
          (if (eq (tuatara.io:path-kind lock :follow nil) :regular)
              (let* ((host (ignoring-errors-reported ("reading ~a" lock)
                             (tuatara.text:lenient-string (tuatara.io:file-octets lock :limit 1024))))
                     ;; never through a link, never inherited by a program started meanwhile; NIL when held,
                     ;; or when the file system keeps no locks to tell by
                     (fd (and (equal host (machine-instance))
                              (ignoring-errors-reported ("opening ~a" lock)
                                (tuatara.io:open-lock-file lock :strict t)))))
                (when fd
                  (when before
                    (ignoring-errors-reported ("ending what ~a held" directory) (funcall before directory)))
                  (ignoring-errors-reported ("deleting ~a" directory) (tuatara.io:delete-tree directory)))
                (when fd (sb-posix:close fd)))
              (let ((stamp (tuatara.io:path-stamp directory :follow nil :failure nil)))
                (when (and stamp known (< (mtime-universal-time (tuatara.io:stamp-mtime stamp)) hour-ago))
                  (ignoring-errors-reported ("deleting ~a" directory) (tuatara.io:delete-tree directory))))))))))

(defun delete-private-directory (directory)
  "Delete DIRECTORY, a private directory NEW-PRIVATE-DIRECTORY made, and all in it; it
is held no longer."
  (ignoring-errors-reported ("deleting ~a" directory) (tuatara.io:delete-tree directory))
  (remhash directory *private-directories-held*))
