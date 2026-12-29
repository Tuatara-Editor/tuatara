;;;; lisp/files/private-directories.lisp --- Directories for one session alone, swept when abandoned.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Copies made for programs outside, exports and views live in directories
;;;; of the cache and state directories made for you alone. Those a session
;;;; holds are kept fresh while it runs; those left by sessions long gone are
;;;; deleted, the old ones by the rule of the cache (cache.lisp).

(in-package #:tuatara.defaults)

(alexandria:define-constant +gone-prefix+ ".gone-" :test #'string=
  :documentation "How the name of a directory of the cache begins once it is moved aside to be deleted.")

(alexandria:define-constant +new-prefix+ ".new-" :test #'string=
  :documentation "How the name of a directory being made in the cache begins until it is whole and given its own.")

(alexandria:define-constant +made-mark+ ".tuatara-made" :test #'string=
  :documentation "The name of the file marking a directory Tuatara made where the file system keeps no birth times.")

(alexandria:define-constant +writing-lock+ "writing.lock" :test #'string=
  :documentation "The name of the lock beside a copy in the cache that a session is still writing.")

(defparameter *own-entry-names* (list "in-use.lock" +writing-lock+ +made-mark+)
  "The names of the files Tuatara keeps for itself in a directory of the cache,
beside what the directory is for.")

(defun made-mark (directory)
  "The word in the file marking DIRECTORY, a native name without its last /, as
made by Tuatara (+MADE-MARK+), or NIL when there is none that makes sense."
  (let ((path (concatenate 'string directory "/" +made-mark+)))
    (when (eq :regular (tuatara.io:path-kind path :follow nil))
      (let ((word (ignoring-errors-reported ("reading ~a" path)
                    (tuatara.text:lenient-string (tuatara.io:file-octets path :limit 64)))))
        (and word (cl-ppcre:scan "^made-[0-9A-Z]+$" word) word)))))

(defun directory-identity (path)
  "What tells the directory at PATH from every other, one made later in its place
too: its inode, and when it was born or, where its file system keeps no birth
times, the word marking it (MADE-MARK), as a string. NIL when there is no
directory there, or a link, or neither is known: an inode's number alone is
given again to the next directory made."
  (let* ((bare (string-right-trim "/" (tuatara.io:native path)))
         (stamp (tuatara.io:path-stamp bare :follow nil :failure nil))
         (own (and stamp (eq (tuatara.io:stamp-kind stamp) :directory)
                   (or (getf (tuatara.io:path-times bare) :born) (made-mark bare)))))
    (and own (format nil "~d ~a" (tuatara.io:stamp-ino stamp) own))))

(defun note-made-directory (base directory name)
  "Note in made-directories in the cache directory BASE that Tuatara made, or
moved aside to delete, DIRECTORY, a native name, which is or will be called NAME
\(ending in /) there: a line of its identity (DIRECTORY-IDENTITY) and NAME
\(MADE-DIRECTORY-NOTES). Nothing is noted of one without an identity."
  (let ((identity (directory-identity directory)))
    (when identity
      (tuatara.io:append-to-file (concatenate 'string base "made-directories")
                                 (format nil "~a ~a~%" identity (escape-path name))))))

(defun cache-directory-start ()
  "The cache directory's name, native and ending in /, as the names of all in it
begin: for comparing and reading, nothing made there or asked of it."
  (tuatara.io:slash-ended (tuatara.io:native (tuatara.io:cache-directory :name-only t))))

(defun make-cache-top (base top)
  "Make TOP (ending in /), a directory in the cache directory BASE, of your
choosing, which may hold other things of yours, and note it as Tuatara's
\(NOTE-MADE-DIRECTORY). It is made under another name and given its own once it
is noted, so that TOP is never there without being known as Tuatara's; what a
session ended after noting it leaves is cleared later (CLEAR-LEFTOVERS). Nothing
is done when TOP is there by then."
  (let ((new (concatenate 'string base +new-prefix+ (tuatara.io:random-name))) (named nil))
    (tuatara.io:make-directory new #o700)
    (unwind-protect
         (progn
           (unless (directory-identity new)
             (tuatara.io:write-new-file (concatenate 'string new "/" +made-mark+)
                                        (format nil "made-~a" (tuatara.io:random-name))))
           (note-made-directory base new top)
           (tuatara.io:rename-path new (concatenate 'string base (string-right-trim "/" top)))
           (setf named t))
      (unless named
        (ignoring-errors-reported ("deleting ~a" new) (tuatara.io:delete-tree new))))))

(defun made-directory-notes ()
  "What made-directories in the cache directory notes (NOTE-MADE-DIRECTORY), each
\(IDENTITY . TOP): a directory's identity when it was made (DIRECTORY-IDENTITY)
and its name, ending in /; none when it cannot be read, and a line of it that
makes no sense is passed over. Reads the disk: for a thread of its own."
  (let ((file (concatenate 'string (cache-directory-start) "made-directories")))
    (when (eq :regular (tuatara.io:path-kind file :follow nil))
      (loop for line in (ignoring-errors-reported ("reading ~a" file)
                          (tuatara.text:text-lines (tuatara.text:octets-string (tuatara.io:file-octets file))))
            for inode-end = (position #\Space line)
            for end = (and inode-end (position #\Space line :start (1+ inode-end)))
            for top = (and end (ignoring-errors-reported ("reading a line of ~a" file)
                                 (unescape-path (subseq line (1+ end)))))
            when top
              collect (cons (subseq line 0 end) top)))))

(defun cache-tops-made ()
  "The directories in the cache directory *CACHE-DIRECTORY* names that Tuatara
made (MAKE-CACHE-TOP), names ending in /: those noted whose identity is
still the one noted (DIRECTORY-IDENTITY), so that one of yours made later under
the same name is not among them; none when the note of them cannot be read, and
a line of it that makes no sense is passed over.
Reads the disk: for a thread of its own."
  (loop with root = (cache-directory-start)
        for (identity . top) in (made-directory-notes)
        when (equal identity (ignoring-errors-reported ("looking at ~a" top)
                               (directory-identity (concatenate 'string root top))))
          collect top))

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
not there (ENSURE-PRIVATE-DIRECTORY), or, asked for by the init file, once that
is read (TUATARA.IO:WHEN-OWN-DIRECTORIES-FREE); its native name, ending in /. The first
directory of NAME, made in a cache directory of your choosing, is noted as
Tuatara's (MAKE-CACHE-TOP)."
  (let* ((base (tuatara.io:slash-ended (tuatara.io:native base)))
         (place (tuatara.io:path-join base name)))
    (cond ((and tuatara.io:*own-directories-held-back* (tuatara.io:own-directory-held-back-p place)
                (tuatara.io:own-directories-still-held-p))
           (tuatara.io:when-own-directories-free place (lambda () (make-private-directory-in base name)))
           place)
          (t (make-private-directory-in base name)))))

(defun make-private-directory-in (base name)
  "Make the directory NAME in BASE, native names ending in /, as
PRIVATE-DIRECTORY-IN has it; its native name."
  (let ((top (subseq name 0 (1+ (position #\/ name)))))
    (when *cache-directory*
      (ignoring-errors-reported ("making ~a" top)
        (when (and (string= base (cache-directory-start))
                   (null (tuatara.io:path-kind (concatenate 'string base (string-right-trim "/" top)) :follow nil)))
          (unless (tuatara.io:path-kind base) (tuatara.io:ensure-private-directory base))
          (make-cache-top base top))))
    (tuatara.io:ensure-private-directory (tuatara.io:path-join base name))))

(defvar *cache-real-starts* (make-hash-table :test 'equal :synchronized t)
  "The name each cache directory reached through a link has where it really is, by the
name it is given by, both as CACHE-DIRECTORY-START has them, noted as a directory in it
is made or found (PRIVATE-CACHE-DIRECTORY).")

(defun private-cache-directory (name)
  "The directory NAME (ending in /) in the cache directory, for you alone, made
when it is not there; its native name, ending in /."
  (let* ((cache (tuatara.io:cache-directory))
         (start (cache-directory-start))
         ;; only the cache directory's own links are followed: one put in the place of NAME leads to no copies
         (real (ignoring-errors-reported ("finding where ~a really is" cache) (tuatara.io:real-path cache)))
         (there (and real (tuatara.io:slash-ended real))))
    (if (and there (string/= there start))
        (setf (gethash start *cache-real-starts*) there)
        (remhash start *cache-real-starts*))
    (private-directory-in cache name)))

(defun remote-copy-p (path)
  "True when PATH, a pathname or a native name, is in the directory of the
copies of files read from another machine, kept in the cache only to save
reading them again: a name not worth remembering. Told by name alone, as given
or with the links to the cache followed, the disk not asked."
  (let* ((native (tuatara.io:native path)) (start (cache-directory-start))
         (real (gethash start *cache-real-starts*)))
    (flet ((in-p (cache) (uiop:string-prefix-p (concatenate 'string cache "remote/") native)))
      (or (in-p start) (and real (in-p real))))))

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
  (let ((root (cache-directory-start)))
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
  (let* ((root (cache-directory-start))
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

(defun make-held-directory (place)
  "Make the directory PLACE, a native name ending in /, for you alone, and hold it
\(*PRIVATE-DIRECTORIES-HELD*); PLACE."
  (tuatara.io:make-directory place #o700)
  ;; known again by what it is, not by its name alone, where that can be told
  (setf (gethash place *private-directories-held*) (or (directory-identity place) t))
  place)

(defun new-private-directory (directory &key (hold t) (noted t))
  "A new directory of its own in DIRECTORY, its name random, for you alone,
made; what DIRECTORY holds that was last used more than *CACHE-KEEP* ago is
deleted meanwhile in the background, when it is in the cache directory
\(SWEEP-OLD-COPIES). With HOLD (as standard), the directory is kept, however
old, until DELETE-PRIVATE-DIRECTORY deletes it or the session ends; with HOLD
NIL, it goes *CACHE-KEEP* after it was last changed, as the copies opened in
other programs do, unless it is an entry of the cache in use or pinned
\(\\[cache-manager]). It is noted as this session's (NOTE-PRIVATE-DIRECTORY)
unless NOTED is NIL, for one with a lock of its own. Asked for by the init file,
before anything may be written in the cache directory, it is one in memory
\(NEW-MEMORY-DIRECTORY), deleted as the session ends."
  (when (and tuatara.io:*own-directories-held-back* (tuatara.io:own-directory-held-back-p directory)
             (tuatara.io:own-directories-still-held-p))
    (return-from new-private-directory (new-memory-directory)))
  (sweep-old-copies directory)
  (let ((place (tuatara.io:path-join directory (tuatara.io:slash-ended (tuatara.io:random-name)))))
    (when noted
      (ignoring-errors-reported ("noting ~a" place) (note-private-directory place)))
    (if hold (make-held-directory place) (tuatara.io:make-directory place #o700))))

(defvar *memory-directories* (make-hash-table :test 'equal :synchronized t)
  "The directories in memory this session made (NEW-MEMORY-DIRECTORY) and has not
deleted, native names ending in /, each with the descriptor of its lock.")

(defun lock-owned-directory (directory)
  "Make the file owner.lock in DIRECTORY, a private directory just made, locked
while the session runs and naming this machine, so that no other session,
whatever process numbers it sees, takes DIRECTORY for one left behind
\(FORGET-ABANDONED-DIRECTORIES). Returns the descriptor of the lock, to close when
DIRECTORY is deleted, which it is here when no lock can be made."
  (let ((lock (tuatara.io:path-join directory "owner.lock"))
        (fd nil) (made nil))
    (unwind-protect
         (progn (setf fd (tuatara.io:open-lock-file lock))
                (tuatara.io:write-octets fd (tuatara.text:string-octets (machine-instance)) :path lock)
                (setf made t)
                fd)
      (unless made
        (when fd (tuatara.runtime:close-fd-quietly fd "~a" lock))
        (delete-private-directory directory)))))

(defun make-owned-directory (name &key base in-memory)
  "A new directory of its own in NAME (ending in /, in the directory BASE, by
default the cache directory), locked while the session runs
\(LOCK-OWNED-DIRECTORY). Returns the directory, a native name ending in /, and the
descriptor of the lock, to close when the directory is deleted. IN-MEMORY, it is
one in memory (NEW-MEMORY-DIRECTORY), where NAME and BASE say nothing."
  (let* ((directory (if in-memory
                        (new-memory-directory)
                        (new-private-directory (private-directory-in (or base (tuatara.io:cache-directory)) name)
                                               :noted nil)))
         ;; one in memory (NEW-MEMORY-DIRECTORY) is locked already: its lock is the caller's from here on
         (lock (gethash directory *memory-directories*)))
    (remhash directory *memory-directories*)
    (values directory (or lock (lock-owned-directory directory)))))

(defun memory-bases ()
  "The directories in memory that are asked for a new one (NEW-MEMORY-DIRECTORY),
the first first: tuatara/ in $XDG_RUNTIME_DIR, when that is set, and one of your
own in /dev/shm/; native names ending in /. Nothing is made or looked at."
  (let ((runtime (tuatara.io:own-directory "XDG_RUNTIME_DIR")))
    (append (and runtime (list (tuatara.io:native (merge-pathnames "tuatara/" runtime))))
            (list (format nil "/dev/shm/tuatara-~d/" (sb-posix:getuid))))))

(defun memory-base-yours-p (base)
  "True when BASE, one of MEMORY-BASES, is there, a directory of yours and no link:
anyone may put something under its name in /dev/shm/."
  (let ((stamp (tuatara.io:path-stamp (string-right-trim "/" base) :follow nil :failure nil)))
    (and stamp (eq :directory (tuatara.io:stamp-kind stamp)) (= (tuatara.io:stamp-uid stamp) (sb-posix:getuid)))))

(defun new-memory-directory (&optional base)
  "A new directory in memory for you alone, its native name ending in /, for what
the init file has written before anything may be in the state and cache
directories (TUATARA.IO:*OWN-DIRECTORIES-HELD-BACK*): in start/ in BASE, one of
MEMORY-BASES, or in the first of them where it can be made. It is held
\(*PRIVATE-DIRECTORIES-HELD*) and locked (LOCK-OWNED-DIRECTORY) until
DELETE-PRIVATE-DIRECTORY deletes it or the session ends
\(DELETE-MEMORY-DIRECTORIES)."
  (if (null base)
      (loop for (base . others) on (memory-bases)
            thereis (if others
                        (ignoring-errors-reported ("making a directory in ~a" base) (new-memory-directory base))
                        (new-memory-directory base)))
      (progn
        (tuatara.io:ensure-private-directory base)
        (unless (memory-base-yours-p base)
          (error 'tuatara.io:file-system-error :operation "keep files in" :path base
                                               :reason "it is a link, or someone else's"))
        (let ((directory (make-held-directory
                          (format nil "~a~a/" (tuatara.io:ensure-private-directory (concatenate 'string base "start/"))
                                  (tuatara.io:random-name)))))
          (setf (gethash directory *memory-directories*) (lock-owned-directory directory))
          ;; last, as an exit function of a package may use one yet
          (unless (member 'delete-memory-directories *exit-functions*)
            (setf *exit-functions* (append *exit-functions* (list 'delete-memory-directories))))
          directory))))

(defun delete-memory-directories (editor)
  "Exit function (*EXIT-FUNCTIONS*): delete the directories in memory this session
made and still holds (NEW-MEMORY-DIRECTORY)."
  (declare (ignore editor))
  (dolist (directory (alexandria:hash-table-keys *memory-directories*))
    (ignoring-errors-reported ("deleting ~a" directory) (delete-private-directory directory))))

(defun forget-memory-directories ()
  "Delete the directories in memory that sessions no longer running left
\(NEW-MEMORY-DIRECTORY, FORGET-ABANDONED-DIRECTORIES), as the editor starts, on a
thread of its own."
  (tuatara.runtime:make-guarded-thread
   (lambda ()
     (dolist (base (memory-bases))
       (when (and (memory-base-yours-p base) (tuatara.io:path-kind (concatenate 'string base "start")))
         (ignoring-errors-reported ("looking for what was left in ~a" base)
           (forget-abandoned-directories "start/" :base base)))))
   :name "tuatara old directories in memory"))

(defun forget-abandoned-directories (name &key own base before)
  "Delete the directories in NAME (in the directory BASE, by default the cache
directory) that sessions on this machine no longer running made with
MAKE-OWNED-DIRECTORY and left (they crashed): each whose owner.lock names this
machine and no session holds, BEFORE, a function of the directory, called
first, when given; and one with no owner.lock, or an empty one no session holds,
as a session ended before it wrote there leaves, made more than an hour ago, but
in a cache directory of your choosing only where Tuatara is known to have made
NAME (CACHE-TOP-KNOWN-MADE-P).
OWN, a directory of this session, stays. Another machine's, sharing the
directory, are its own to judge."
  (let* ((*cache-directory* *cache-directory*) ; the same all through, whatever is set meanwhile
         (cache (tuatara.io:cache-directory :name-only (and base t)))
         (base (or base cache))
         (all (private-directory-in base name))
         (hour-ago (- (get-universal-time) 3600))
         (known (or (string/= (tuatara.io:slash-ended (tuatara.io:native base))
                              (tuatara.io:slash-ended (tuatara.io:native cache)))
                    (cache-top-known-made-p name))))
    (dolist (entry (ignoring-errors-reported ("listing ~a" all) (tuatara.io:directory-entries all)))
      (let* ((directory (tuatara.io:slash-ended (tuatara.io:path-join all (first entry))))
             (stamp (tuatara.io:path-stamp directory :follow nil :failure nil))
             (old (and stamp known (< (stamp-modified-time stamp) hour-ago)))
             (lock (tuatara.io:path-join directory "owner.lock")))
        (unless (equal directory own)
          (if (eq (tuatara.io:path-kind lock :follow nil) :regular)
              (let* ((host (ignoring-errors-reported ("reading ~a" lock)
                             (tuatara.text:lenient-string (tuatara.io:file-octets lock :limit 1024))))
                     ;; never through a link, never inherited by a program started meanwhile; NIL when held,
                     ;; or when the file system keeps no locks to tell by
                     (fd (and (or (equal host (machine-instance)) (and old (equal host "")))
                              (ignoring-errors-reported ("opening ~a" lock)
                                (tuatara.io:open-lock-file lock :strict t)))))
                (when fd
                  (when before
                    (ignoring-errors-reported ("ending what ~a held" directory) (funcall before directory)))
                  ;; aside, so that its lock can be let go first: a network file system keeps a file deleted while
                  ;; it is open, and the directory with it; one left so is judged as any other here
                  (let ((gone (concatenate 'string all +gone-prefix+ (tuatara.io:random-name))))
                    (unwind-protect
                         (ignoring-errors-reported ("moving ~a aside" directory)
                           (tuatara.io:rename-path (string-right-trim "/" directory) gone))
                      (sb-posix:close fd))
                    (ignoring-errors-reported ("deleting ~a" directory) (tuatara.io:delete-tree gone)))))
              (when old
                (ignoring-errors-reported ("deleting ~a" directory) (tuatara.io:delete-tree directory)))))))))

(defun delete-private-directory (directory)
  "Delete DIRECTORY, a private directory NEW-PRIVATE-DIRECTORY made in this
session and holds, and all in it, what a program shut in locked there too; it
is held no longer once it is gone, so that one that could not be deleted may
be tried again. Any other directory is refused, nothing in it touched, one put
in the place of a held one too; one that is not there, as it was deleted
already, is no error."
  (let* ((directory (tuatara.io:slash-ended (tuatara.io:native directory)))
         (bare (string-right-trim "/" directory))
         (held (gethash directory *private-directories-held*)))
    (cond ((and held (or (eq held t) (equal held (directory-identity directory))))
           (ignoring-errors-reported ("deleting ~a" directory) (tuatara.io:delete-tree directory :locked-too t)))
          ((tuatara.io:path-kind bare :follow nil)
           (refuse "~a is not deleted: it is no private directory this session holds" (escape-controls directory))))
    (unless (tuatara.io:path-kind bare :follow nil)
      (remhash directory *private-directories-held*)
      (let ((lock (gethash directory *memory-directories*)))
        (when lock
          (remhash directory *memory-directories*)
          (tuatara.runtime:close-fd-quietly lock "the lock of ~a" directory)))))
  nil)
