;;;; lisp/files/cache.lisp --- What the cache directory keeps to save time: kept, pinned, cleared once unused, listed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Copies of files read from other machines, mailboxes read by a package and
;;;; the other work kept in the cache directory stay there after the buffer
;;;; showing them is closed, to be used again rather than made again. Each is
;;;; an entry: a directory of its own, made for you alone. One made by a kind
;;;; (DEFINE-CACHE-KIND) is found again by its key: a file's name on its
;;;; server, a mailbox's sum. While a session uses an entry it holds a shared
;;;; lock on the file in-use.lock in it, which every session sees; an entry in
;;;; use is never deleted. One neither in use nor pinned is cleared
;;;; *CACHE-KEEP* after its last use, the moment it stopped being in use. The
;;;; entries of the kinds, the pins and the times of last use are kept between
;;;; sessions in the state directory, in the list "cache", each with the cache
;;;; directory it belongs to, as another may be named later or by another
;;;; session; nothing outside the cache directory is ever named there or cleared
;;;; from it. M-x cache-manager lists what the cache holds.

(in-package #:tuatara.defaults)

(define-setting *cache-keep* (* 24 60 60)
  "How long after it was last used an entry of the cache is cleared: a copy of a
file read from another machine, a mailbox a package read, the index of a
directory kept read, or other work kept in the cache directory
\(\\[cache-manager]). It is last used when it stops being in use, its buffer or
list closed, its search or reading over, or the session ended; while in use it
is never cleared, and one pinned in \\[cache-manager] is never cleared by
itself. A file on another machine whose copy was cleared is read from there
again when next visited.
- a time, \"12h\", \"3d\", or a number of seconds: cleared that long after its
  last use. 1 day (86400) as standard.
- 0: cleared as soon as it is no longer in use, looked at once a minute; the
  index of a directory kept read is then written again after each search
  that finds it cleared, which for a large directory is much writing."
  :values (seconds 0 *))

;;; The entries kept between sessions

(define-record (cache-entry (:type list)
                            (:constructor make-cache-entry-record (place kind key name made used pinned facts))
                            (:copier nil))
  "An entry of the cache as the list kept between sessions holds it, compared
whole by EQUAL: (PLACE KIND KEY NAME MADE USED PINNED FACTS), then the cache
directory it is in when known (CACHE-ENTRY-ROOT)."
  (place nil :documentation "The path of CACHE-ENTRY's directory within the cache directory, ending in /
\(remote/x8Fq2/).")
  (kind nil :documentation "The kind that made CACHE-ENTRY (DEFINE-CACHE-KIND), \"\" for a directory only pinned.")
  (key nil :documentation "What finds CACHE-ENTRY again among those of its kind (FIND-CACHE-ENTRY), or \"\".")
  (name nil :documentation "What CACHE-ENTRY is, in words.")
  (made 0 :documentation "When CACHE-ENTRY was made, in universal time, 0 when not known.")
  (used 0 :documentation "When CACHE-ENTRY was last used, in universal time, 0 when not known.")
  (pinned nil :documentation "T when CACHE-ENTRY is never cleared by itself, else NIL.")
  (facts nil :documentation "What CACHE-ENTRY's kind noted of it (NOTE-CACHE-ENTRY), or \"\"."))

(defun cache-entry-root (entry)
  "The cache directory ENTRY of the cache is in, where it really is
\(CACHE-REAL-ROOT); NIL when not known."
  (nth 8 entry))

(defparameter *cache-entries-kept* 10000
  "The most entries of the cache the list kept between sessions holds, those
last put there first; one past them is still cleared by the age of its
directory.")

(defun cache-place-p (place)
  "True when PLACE is a path within the cache directory as an entry's PLACE is
written: relative, ending in /, with no empty, . or .. part, so that it can
name nothing outside the cache directory."
  (and (stringp place) (> (length place) 1) (char/= #\/ (char place 0)) (uiop:string-suffix-p place "/")
       (every (lambda (part) (and (plusp (length part)) (not (member part '("." "..") :test #'string=))))
              (butlast (uiop:split-string place :separator "/")))))

(defun parse-cache-entry-line (line)
  "The entry of the cache LINE of the list \"cache\" writes (CACHE-ENTRY-LINE), or NIL
for a line that is none: one whose place could name something outside the
cache directory (CACHE-PLACE-P) is none."
  (let ((fields (mapcar #'unescape-path (state-line-fields line))))
    (when (>= (length fields) 8)
      (destructuring-bind (place kind key name made used pinned facts &rest later) fields
        (and (cache-place-p place) (digits-word-p made) (digits-word-p used)
             (list* place kind key name (parse-integer made) (parse-integer used) (string= pinned "pinned") facts
                    (and (plusp (length (first later))) (list (first later)))))))))

(defun cache-entry-line (entry)
  "The line of the list \"cache\" writing ENTRY: its place, kind, key, name,
when made and last used, pinned or not, its facts and the cache directory it is
in when known, parted by tabs."
  (state-fields-line
   (mapcar #'escape-path
           (list* (cache-entry-place entry) (cache-entry-kind entry) (cache-entry-key entry)
                  (cache-entry-name entry) (princ-to-string (cache-entry-made entry))
                  (princ-to-string (cache-entry-used entry)) (if (cache-entry-pinned entry) "pinned" "")
                  (cache-entry-facts entry)
                  (and (cache-entry-root entry) (list (cache-entry-root entry)))))))

(defun cache-entry-path (entry)
  "What ENTRY is known by in the list \"cache\": its directory's whole path, or
its place alone when the cache directory it is in is not known."
  (concatenate 'string (cache-entry-root entry) (cache-entry-place entry)))

(defun cache-line-path (line)
  "What the entry LINE of the list \"cache\" writes is known by (CACHE-ENTRY-PATH),
or NIL when it writes none."
  (let ((entry (parse-cache-entry-line line)))
    (and entry (cache-entry-path entry))))

(define-state-list *cache-entries* "cache" 'parse-cache-entry-line 'cache-entry-line '*cache-entries-kept*
  :header (format nil "# What the cache directory keeps to be used again, a line each. A tab ends~%~
                       # each field: its directory there, its kind, key and name, when it was made~%~
                       # and last used, pinned or not, what its kind noted of it, and the cache~%~
                       # directory it is in (\\\\, \\n and \\r stand for \\, a newline and a return).~%")
  :path-of #'cache-entry-path :fields 9 :line-key #'cache-line-path)

(defvar *cache-root-seen* nil
  "The cache directory as CACHE-ROOT last worked it out: (KEY ROOT . REAL), KEY
what it was worked out from, so that it is worked out again only when that
changes, and REAL where ROOT really is, or NIL until it is asked for.")

(defun cache-root ()
  "The cache directory, a native name ending in /; worked out again only when
*CACHE-DIRECTORY*, $XDG_CACHE_HOME, $HOME or $XDG_RUNTIME_DIR changes, the
directory stops or starts being kept in memory for want of its drive (looked
at as the cache is looked through, CLEAR-OLD-CACHE), or something may first be
written there, so that asking costs next to nothing."
  (let ((key (list tuatara-user:*cache-directory* (tuatara.runtime:own-variable "XDG_CACHE_HOME")
                   (tuatara.runtime:own-variable "HOME") (tuatara.runtime:own-variable "XDG_RUNTIME_DIR")
                   (tuatara.io:directory-in-memory-p 'tuatara-user:*cache-directory*)
                   tuatara.io:*own-directories-held-back*))
        (seen *cache-root-seen*))
    (if (equal key (car seen))
        (cadr seen)
        (let ((root (tuatara.io:slash-ended (tuatara.io:native (tuatara.io:cache-directory)))))
          (setf *cache-root-seen* (list* key root nil))
          root))))

(defun cache-real-root ()
  "Where the cache directory (CACHE-ROOT) really is, links followed, a native
name ending in /: what an entry keeps of it, the same however it is written."
  (let* ((root (cache-root)) (seen *cache-root-seen*))
    (flet ((real () (tuatara.io:slash-ended (or (tuatara.io:real-path-or-parent root) root))))
      (cond ((not (equal root (cadr seen))) (real))
            ((cddr seen))
            (t (setf (cddr seen) (real)))))))

(defun cache-place (path)
  "The place within the cache directory of PATH, a directory there (ending in
/ or not), as an entry writes it (CACHE-PLACE-P), PATH taken as written or,
when the cache directory is reached through a link, as where it really is;
NIL for anything else."
  (flet ((place-in (root directory)
           (and root directory (uiop:string-prefix-p root directory)
                (let ((place (subseq directory (length root))))
                  (and (cache-place-p place) place)))))
    (let ((root (cache-root)) (directory (tuatara.io:slash-ended (tuatara.io:native path))))
      (or (place-in root directory)
          (let ((real-root (tuatara.io:real-path-or-parent root))
                (real (tuatara.io:real-path-or-parent directory)))
            (and real-root real (string/= real-root root)
                 (place-in (tuatara.io:slash-ended real-root) (tuatara.io:slash-ended real))))))))

(defun cache-place-directory (place)
  "The directory PLACE names within the cache directory, a native name ending
in /; NIL when PLACE could name something outside it."
  (and (cache-place-p place) (concatenate 'string (cache-root) place)))

(defun cache-entry-of (place)
  "The entry of the cache kept for PLACE in the cache directory (CACHE-PLACE), or
NIL: one known to be of this cache directory before one that is not known of
which it is."
  (or (state-list-find *cache-entries* (concatenate 'string (cache-real-root) place))
      (state-list-find *cache-entries* place)))

(defun cache-entry-at (directory)
  "The entry of the cache kept for DIRECTORY, a directory in the cache directory, or NIL."
  (let ((place (cache-place directory)))
    (and place (cache-entry-of place))))

(defun cache-entries-here ()
  "The entries of the cache that are of the cache directory in force, or may be:
those of another one, as *CACHE-DIRECTORY* named before or names in another
session, left out."
  (let ((root (cache-real-root)))
    (remove-if-not (lambda (entry)
                     (if (cache-entry-root entry)
                         (string= root (cache-entry-root entry))
                         ;; one of the same place known to be here stands for it
                         (null (cache-entry-root (cache-entry-of (cache-entry-place entry))))))
                   (state-list-entries *cache-entries*))))

(defun standard-cache-p ()
  "True when the cache directory in force is the standard one, which the entries
written before they named their cache directory count as being of. While
*CACHE-DIRECTORY* names another, such an entry is found there too, but stays as
it is, for the standard one."
  (null *cache-directory*))

(defun drop-cache-entry (place)
  "Forget the entry of the cache kept for PLACE in the cache directory; one not
known of which cache directory it is only in the standard one
\(STANDARD-CACHE-P)."
  (state-list-drop *cache-entries* (cons (concatenate 'string (cache-real-root) place)
                                         (and (standard-cache-p) (list place)))))

(defun changed-cache-entry (entry &key (kind (cache-entry-kind entry)) (key (cache-entry-key entry))
                                       (name (cache-entry-name entry)) (used (cache-entry-used entry))
                                       (pinned (cache-entry-pinned entry)) (facts (cache-entry-facts entry)))
  "ENTRY, an entry of the cache, with KIND, KEY, NAME, USED, PINNED or FACTS changed, a new list."
  (append (make-cache-entry-record (cache-entry-place entry) kind key name (cache-entry-made entry) used (and pinned t)
                                   facts)
          (nthcdr 8 entry)))

(defun put-cache-entry (entry)
  "Keep ENTRY in the list kept between sessions, in place of the one of its
place. One not known of which cache directory it is is kept as of the one in
force, in its place only in the standard one (STANDARD-CACHE-P)."
  (if (cache-entry-root entry)
      (state-list-put *cache-entries* (list entry))
      (let ((place (cache-entry-place entry)))
        (state-list-put *cache-entries* (list (append entry (list (cache-real-root)))))
        (when (standard-cache-p) (state-list-drop *cache-entries* (list place))))))

;;; Kinds

(define-record (cache-kind (:constructor make-cache-kind (name directory title open untrusted)) (:copier nil))
  "A kind of entry of the cache (DEFINE-CACHE-KIND): NAME, a string; DIRECTORY,
where in the cache directory its entries are made; TITLE, what \\[cache-manager]
calls them; OPEN, a function of an entry's directory, key and facts opening it,
or NIL; UNTRUSTED, true when its files came from outside."
  (name "" :type string :read-only t :documentation "The name of KIND.")
  (directory "" :type string :read-only t :documentation "Where in the cache directory KIND's entries are made.")
  (title "" :type string :read-only t :documentation "What the list of the cache calls KIND's entries.")
  (open nil :read-only t :documentation "The function opening an entry of KIND, or NIL.")
  (untrusted t :read-only t :documentation "True when the files of KIND's entries came from outside."))

(defvar *cache-kinds* (make-hash-table :test 'equal :synchronized t)
  "The kinds of entry of the cache (DEFINE-CACHE-KIND), by name.")

(defun define-cache-kind (kind directory title &key open (untrusted t))
  "Make KIND, a string (\"mailbox\"), a kind of entry of the cache: its entries
are made in DIRECTORY of the cache directory (\"mailboxes/\", ending in /), are
listed by \\[cache-manager] under TITLE (\"Mailboxes read\"), and are
opened from there by OPEN, a function of the entry's directory, its key and
the facts noted of it (NOTE-CACHE-ENTRY), when given. With UNTRUSTED, true as
standard, what its entries hold came from outside, read or written by a
program taking an outside file apart, and is untrusted (UNTRUSTED-PATH-P):
it opens safely and its project runs nothing of its own. UNTRUSTED NIL is for
a kind holding only what Tuatara made itself of trusted files. A package
defines its kinds as it loads; defining a kind again replaces it."
  (unless (cache-place-p directory)
    (error "~s is no directory within the cache directory" directory))
  (setf (gethash kind *cache-kinds*) (make-cache-kind kind directory title open (and untrusted t)))
  kind)

(defun untrusted-cache-kind-directories ()
  "The directories within the cache directory (\"mailboxes/\") of the kinds of
entry of the cache defined untrusted (DEFINE-CACHE-KIND)."
  (let ((directories '()))
    (loop for (nil . kind) in (locked-table-entries *cache-kinds*)
          when (cache-kind-untrusted kind)
            do (pushnew (cache-kind-directory kind) directories :test #'string=))
    directories))

;;; In use

(defvar *cache-uses* (make-hash-table :test 'equal :synchronized t)
  "The entries of the cache this session uses, by directory: each (FD . USERS),
FD the descriptor holding a shared lock on the entry's in-use.lock, USERS what
uses it, buffers as a rule.")

(defun lock-still-named-p (fd path)
  "True when the file open as file descriptor (FD) is still the one at PATH,
not a link: the same inode on the same device, and not taken away."
  (let ((open (sb-posix:fstat fd))
        (named (handler-case (sb-posix:lstat path) (sb-posix:syscall-error () nil))))
    (and named (plusp (sb-posix:stat-nlink open))
         (= (sb-posix:stat-ino open) (sb-posix:stat-ino named))
         (= (sb-posix:stat-dev open) (sb-posix:stat-dev named)))))

(defun use-cache-directory (directory user)
  "Note that USER, a buffer as a rule, uses DIRECTORY, an entry of the cache:
not cleared, by any session, until USER is done with it
\(STOP-USING-CACHE-DIRECTORY, called when a buffer is killed). True when it
may be used; NIL when it is not there, is no longer kept, or another session is
clearing it (CLEAR-CACHE-PATH): the lock it took is then let go."
  (flet ((take-up (fd)
           ;; USER joins those using DIRECTORY already: :JOINED; else with FD, its lock, the first: :TAKEN
           (sb-ext:with-locked-hash-table (*cache-uses*)
             (let ((use (gethash directory *cache-uses*)))
               (cond (use (pushnew user (cdr use)) :joined)
                     (fd (setf (gethash directory *cache-uses*) (list fd user)) :taken))))))
    (cond ((take-up nil) t)
          ((not (eq :directory (tuatara.io:path-kind directory :follow nil))) nil)
          (t
           ;; the disk and the list of the cache read with the table free, so that no other thread waits on them
           (let* ((lock (tuatara.io:path-join directory "in-use.lock"))
                  (fd (ignoring-errors-reported ("using ~a" directory)
                        (tuatara.io:open-lock-file lock :shared t))))
             (cond ((null fd) nil)
                   ;; a clearer moves the entry aside under its lock before deleting it
                   ((and (lock-still-named-p fd lock) (cache-entry-at directory))
                    ;; another thread took it up meanwhile: its lock serves, this one goes
                    (when (eq (take-up fd) :joined)
                      (tuatara.runtime:close-fd-quietly fd "~a" directory))
                    t)
                   (t (tuatara.runtime:close-fd-quietly fd "~a" directory)
                      nil)))))))

(defun note-cache-use (directory now &optional (quiet 0))
  "Note NOW, a universal time, as when DIRECTORY, an entry of the cache, was
last used; left as it is when the last use kept is less than QUIET seconds
before NOW."
  (let ((entry (cache-entry-at directory)))
    (when (and entry (or (zerop quiet) (>= (- now (cache-entry-used entry)) quiet)))
      (put-cache-entry (changed-cache-entry entry :used now)))))

(defun stop-using-cache-directory (directory user &key (now (get-universal-time)) (quiet 0))
  "USER no longer uses DIRECTORY, an entry of the cache: once nothing of this
session uses it, its lock is let go and NOW, a universal time, noted as its
last use, from which *CACHE-KEEP* counts, unless the last use kept is less
than QUIET seconds before NOW."
  (let ((fd nil))
    (sb-ext:with-locked-hash-table (*cache-uses*)
      (let ((use (gethash directory *cache-uses*)))
        (when (and use (member user (cdr use)))
          (setf (cdr use) (remove user (cdr use)))
          (unless (cdr use)
            (setf fd (car use))
            (remhash directory *cache-uses*)))))
    (when fd
      (tuatara.runtime:close-fd-quietly fd "~a" directory)
      (note-cache-use directory now quiet))))

(defun call-with-cache-directory-used (directory function)
  "Call FUNCTION, from any thread, with or without a buffer, while DIRECTORY,
an entry of the cache, is held in use for it: no session clears it meanwhile
\(CLEAR-CACHE-PATH). FUNCTION is given T then, or NIL when DIRECTORY could not
be held (it is gone, no longer kept, or another session is clearing it), and
must then not read it. Once FUNCTION returns, DIRECTORY is let go when nothing
else of this session uses it, and noted as last used now, unless it was so
noted less than a minute before, so that frequent use does not write the list
of the cache each time. Returns what FUNCTION returns."
  (let ((user (list :thread)) (used nil))
    ;; no interrupt between taking the use and the cleanup that lets it go
    (sb-sys:without-interrupts
      (unwind-protect
           (progn (setf used (use-cache-directory directory user))
                  (sb-sys:with-local-interrupts (funcall function used)))
        (when used
          (stop-using-cache-directory directory user :quiet 60))))))

(defun cache-item-directory (path)
  "The directory two levels down in the cache directory that PATH is or is in,
latex/NAME/ for a file under it: one line of the list of the cache, cleared
whole (CLEAR-CACHE-PATH). A native name ending in /, or NIL for a PATH not so
deep in the cache directory."
  (let* ((place (cache-place path))
         (first (and place (position #\/ place)))
         (second (and first (position #\/ place :start (1+ first)))))
    (and second (concatenate 'string (cache-root) (subseq place 0 (1+ second))))))

(defun hold-cache-directory (directory &key cancel)
  "Hold DIRECTORY, one of the cache, made when it is not there, in use, its
in-use.lock shared, so that no session clears it (CLEAR-CACHE-PATH): the lock's
file descriptor (FD), to close when it is to go. CANCEL, a cons, a job's, is
heeded while another session is clearing it. Refused when that does not end."
  (loop with lock = (tuatara.io:path-join directory "in-use.lock")
        repeat 50
        for fd = (progn (tuatara.io:ensure-private-directory directory)
                        (handler-case (tuatara.io:open-lock-file lock :shared t :wait 1)
                          ;; DIRECTORY gone since it was made sure of, and perhaps made again by now: once more
                          (tuatara.io:file-system-error (condition)
                            (unless (eql (tuatara.io:file-system-error-errno condition) sb-posix:enoent)
                              (error condition)))))
        ;; one clearing the directory moves it aside under its lock first
        when (and fd (lock-still-named-p fd lock)) return fd
        when fd do (tuatara.runtime:close-fd-quietly fd "~a" lock)
        do (when (car cancel) (tuatara.runtime:job-check-stop))
        finally (refuse "~a is being cleared from the cache: try again" (abbreviated-path directory))))

(defun call-with-work-held (paths function &key cancel)
  "Call FUNCTION, of no arguments, and return what it returns, each directory of
the cache that PATHS, native names, are in (CACHE-ITEM-DIRECTORY), made when it
is not there, held in use meanwhile (HOLD-CACHE-DIRECTORY, CANCEL heeded), so
that no session clears it from under a program at work there. A path outside the
cache is passed over."
  (let ((held '()))
    (unwind-protect
         (dolist (directory (remove-duplicates (remove nil (mapcar #'cache-item-directory paths)) :test #'string=)
                            (funcall function))
           (push (hold-cache-directory directory :cancel cancel) held))
      (dolist (fd held) (tuatara.runtime:close-fd-quietly fd "work held")))))

(defun cache-directories-used-by (user)
  "The entries of the cache USER uses, their directories."
  (loop for (directory . use) in (locked-table-entries *cache-uses*)
        when (member user (cdr use)) collect directory))

(defun cache-entry-heir (user directory)
  "Another live buffer than USER visiting a file in DIRECTORY, an entry of the
cache, by the path given or by where it really is, should the cache directory
be reached through a link; NIL when there is none."
  (or (buffer-visiting-within directory :except user)
      (let ((real (tuatara.io:real-path-or-parent directory)))
        (and real (not (tuatara.io:path-within-p real directory))
             (buffer-visiting-within real :except user)))))

(defun stop-using-cache (user)
  "Kill-buffer function: USER, a buffer killed, uses no entry of the cache any
more, each noted as last used now; one in which another buffer visits a file
\(CACHE-ENTRY-HEIR) is that buffer's from then on."
  (dolist (directory (cache-directories-used-by user))
    (let ((heir (cache-entry-heir user directory)))
      (when heir
        (use-cache-directory directory heir)))
    (stop-using-cache-directory directory user)))

(defun pass-cache-uses (old new)
  "Have NEW use the entries of the cache OLD uses, in its place: a buffer
taking another's place before it is killed."
  (dolist (directory (cache-directories-used-by old))
    (use-cache-directory directory new)
    (stop-using-cache-directory directory old)))

(defun touch-cache-uses ()
  "Note every entry of the cache this session uses as last used now, so that
one a session that ended badly used is cleared *CACHE-KEEP* after it last
used it, not after it began."
  (let ((now (get-universal-time)))
    (loop for (directory) in (locked-table-entries *cache-uses*)
          do (note-cache-use directory now))))

(defun private-directories-touch-seconds ()
  "How many seconds apart the private directories this session holds are
marked as used (KEEP-PRIVATE-DIRECTORIES-FRESH): a third of *CACHE-KEEP*, at
least a minute and at most six hours."
  (max 60 (min (* 6 3600) (floor *cache-keep* 3))))

(defvar *private-directories-touching* nil
  "The thread marking the private directories this session holds as used
\(KEEP-PRIVATE-DIRECTORIES-FRESH), or NIL.")

(defun keep-private-directories-fresh (editor)
  "Tick function: every PRIVATE-DIRECTORIES-TOUCH-SECONDS, mark the private
directories this session holds (*PRIVATE-DIRECTORIES-HELD*) as used now, so
that another session's sweep of old copies (FORGET-OLD-COPIES) leaves them be,
and the entries of the cache it uses as last used now (TOUCH-CACHE-USES), and the
auto-saved copies of its buffers (MARK-COPIES-USED); on a thread of its own, for a
drive that does not answer never holds the editor up.
Returns the seconds until it is next wanted."
  (declare (ignore editor))
  (let* ((every (private-directories-touch-seconds))
         (due (+ *private-directories-touched* every))
         (now (get-universal-time)))
    (when (and (>= now due)
               (not (and *private-directories-touching* (sb-thread:thread-alive-p *private-directories-touching*))))
      (setf *private-directories-touched* now
            *private-directories-touching*
            (tuatara.runtime:make-guarded-thread
             (tuatara.runtime:carry-settings
              '(*cache-directory*)
              (lambda ()
                (touch-cache-uses)
                (mark-copies-used)
                (loop for (directory) in (locked-table-entries *private-directories-held*)
                      do (ignoring-errors-reported ("marking ~a as used" directory)
                           (tuatara.io:touch-path directory)))))
             :name "tuatara private directories marked")))
    (max 60 (- (+ *private-directories-touched* every) now))))

(defun cache-at-exit (editor)
  "As the editor stops: every entry of the cache it uses is used no longer, each
noted as last used now. No buffer is killed then, so none takes an entry
over from another (CACHE-ENTRY-HEIR)."
  (declare (ignore editor))
  (loop for (directory . use) in (locked-table-entries *cache-uses*)
        do (dolist (user (cdr use))
             (stop-using-cache-directory directory user))))

(defun cache-directory-in-use-p (directory)
  "True when DIRECTORY, a directory of private work (ending in /), is in use:
by an entry's user in any session (its in-use.lock held), by this session's
private directories (*PRIVATE-DIRECTORIES-HELD*), by a buffer visiting a file
in it, or by a session holding it as its own (MAKE-OWNED-DIRECTORY)."
  (or (and (gethash directory *cache-uses*) t)
      (and (gethash directory *private-directories-held*) t)
      (and (buffer-visiting-within directory) t)
      (tuatara.io:lock-file-held-p (tuatara.io:path-join directory "owner.lock"))
      (tuatara.io:lock-file-held-p (tuatara.io:path-join directory "in-use.lock") :shared t)))

;;; Finding, making and noting entries

(defun find-cache-entry (kind key &key user)
  "The directory of the entry of the cache of KIND that KEY finds, kept from
an earlier use in this session or another, and the facts noted of it
\(NOTE-CACHE-ENTRY), two values; NIL when there is none or its directory is
gone. With USER, a buffer as a rule, the entry is used by USER from then on,
not cleared until USER is killed, its last use then; NIL when it cannot be
\(another session is clearing it)."
  (let ((entry (find-if (lambda (entry) (and (string= kind (cache-entry-kind entry))
                                             (string= key (cache-entry-key entry))))
                        (cache-entries-here))))
    (when entry
      (let ((directory (cache-place-directory (cache-entry-place entry)))
            (known (gethash kind *cache-kinds*)))
        (when known
          ;; the kind's directory known by name from now on (REMOTE-COPY-P)
          (private-cache-directory (cache-kind-directory known)))
        (when (and directory (eq :directory (tuatara.io:path-kind directory :follow nil))
                   (or (null user) (use-cache-directory directory user)))
          (values directory (cache-entry-facts entry)))))))

(defun forget-cache-key (kind key)
  "Clear the entries of the cache of KIND that KEY finds: each deleted when not
in use, else left to be cleared by its age, no longer found by KEY."
  (dolist (entry (cache-entries-here))
    (when (and (string= kind (cache-entry-kind entry)) (string= key (cache-entry-key entry)))
      (let ((directory (cache-place-directory (cache-entry-place entry))))
        (unless (and directory (clear-cache-path directory))
          (put-cache-entry (changed-cache-entry entry :key "")))))))

(defun make-cache-entry (kind key name &key user)
  "A new entry of the cache of KIND, found again by KEY (FIND-CACHE-ENTRY) and
called NAME in \\[cache-manager]: its directory, new, empty, for you alone, made
in the directory of KIND (DEFINE-CACHE-KIND), a native name ending in /. An
entry KEY found before is cleared, or, while in use, found by KEY no more.
With USER, a buffer as a rule, the entry is used by USER from then on, not
cleared until USER is killed, its last use then."
  (let* ((known (or (gethash kind *cache-kinds*) (error "~s is no kind of entry of the cache" kind)))
         (directory (new-private-directory (private-cache-directory (cache-kind-directory known)) :hold nil :noted nil))
         (now (get-universal-time)))
    (forget-cache-key kind key)
    (put-cache-entry (make-cache-entry-record (cache-place directory) kind key name now now nil ""))
    (when user
      (use-cache-directory directory user))
    directory))

(defun keep-cache-directory (directory kind key name)
  "Keep DIRECTORY, a directory of the cache directory made under a name of
its own rather than by MAKE-CACHE-ENTRY, as an entry of KIND found by KEY and
called NAME in \\[cache-manager], when it is not one already: from then on it
can be held in use (USE-CACHE-DIRECTORY) and is cleared by the rule of the
cache, *CACHE-KEEP* after its last use. True when it is an entry; NIL, nothing
kept, for a directory outside the cache directory."
  (let ((place (cache-place directory)))
    (when place
      (unless (cache-entry-of place)
        (let ((now (get-universal-time)))
          (put-cache-entry (make-cache-entry-record place kind key name now now nil ""))))
      t)))

(defun note-cache-entry (directory &key facts name)
  "Note of DIRECTORY, an entry of the cache made by MAKE-CACHE-ENTRY, FACTS, a
string its kind reads back from FIND-CACHE-ENTRY (\"listed\", the sizes of what
was read), and NAME, what \\[cache-manager] calls it, those given; kept between
sessions."
  (let ((entry (cache-entry-at directory)))
    (when entry
      (put-cache-entry (changed-cache-entry entry :facts (or facts (cache-entry-facts entry))
                                                  :name (or name (cache-entry-name entry)))))))

(defun pin-cache-directory (directory pinned)
  "Pin DIRECTORY, a directory in the cache directory, so that it is never
cleared by itself, or with PINNED NIL let it be cleared again once unused for
*CACHE-KEEP*; kept between sessions. NIL, nothing done, for a directory not in
the cache directory."
  (let ((place (cache-place directory)))
    (when place
      (let ((entry (cache-entry-of place)))
        (cond (entry
               (if (and (not pinned) (string= "" (cache-entry-kind entry))
                        ;; one left for the standard cache directory would be found again, pinned
                        (or (standard-cache-p) (null (state-list-find *cache-entries* place))))
                   (drop-cache-entry place)
                   (put-cache-entry (changed-cache-entry entry :pinned pinned))))
              (pinned
               (put-cache-entry (make-cache-entry-record place "" "" "" 0 (get-universal-time) t ""))))
        t))))

;;; Clearing

(defun cache-clears-at (entry stamp)
  "When the directory whose STAMP is given, kept as ENTRY (or NIL when not
kept), is cleared once it is not in use: *CACHE-KEEP* after its last use, the
later of ENTRY's and its STAMP's time; NIL when ENTRY is pinned."
  (unless (and entry (cache-entry-pinned entry))
    (+ (max (if entry (cache-entry-used entry) 0)
            (if stamp (stamp-modified-time stamp) 0))
       *cache-keep*)))

(defun clear-cache-path (path)
  "Delete PATH, a directory (ending in /) or a file in the cache directory, and
all in it, and forget the entry it was: true when it is gone, else NIL and why,
in words. Nothing is deleted outside the cache directory, nor through a link: a
link there is taken away itself. A directory in use (CACHE-DIRECTORY-IN-USE-P)
is not deleted, nor one whose in-use.lock another session takes first, nor any
on a file system that keeps no locks, where no one can tell whether another
session uses it; a file a buffer visits is not deleted."
  (let* ((native (tuatara.io:native path))
         (directory-p (uiop:string-suffix-p native "/"))
         (bare (string-right-trim "/" native))
         (name (tuatara.io:native-file-name bare))
         (place (if directory-p
                    (cache-place native)
                    (let ((parent (cache-place (tuatara.io:parent-path bare))))
                      (and parent (not (member name '("" "." "..") :test #'string=))
                           (concatenate 'string parent name)))))
         (kind (and place (tuatara.io:path-kind bare :follow nil))))
    (cond ((null place) (values nil "it is not in the cache directory"))
          ((null kind) (when directory-p (drop-cache-entry place)) t)
          ((not (tuatara.io:really-within-p (tuatara.io:parent-path bare) (cache-root)))
           (values nil "it leads out of the cache directory"))
          ((not (eq kind :directory))
           (if (buffer-visiting-within bare)
               (values nil "a buffer visits it")
               (progn (tuatara.io:delete-tree bare) t)))
          ((not directory-p) (values nil "it is a directory"))
          ((cache-directory-in-use-p native) (values nil "it is in use"))
          (t
           (multiple-value-bind (fd why)
               (ignoring-errors-reported ("clearing ~a" native)
                 (tuatara.io:open-lock-file (tuatara.io:path-join native "in-use.lock") :strict t))
             (unwind-protect
                  (cond ((and fd (lock-still-named-p fd (tuatara.io:path-join native "in-use.lock")))
                         ;; moved aside first, so that no session finds it half deleted, to where what is left
                         ;; of it is found when the deleting does not end (CLEAR-LEFTOVERS)
                         (let* ((item (string-right-trim "/" (or (cache-item-directory native) bare)))
                                (made (cache-top-known-made-p place))
                                (gone (concatenate 'string (tuatara.io:parent-path item) +gone-prefix+
                                                   (tuatara.io:random-name))))
                           (unless made
                             (ignoring-errors-reported ("noting ~a" gone)
                               (note-made-directory (cache-root) bare (cache-place gone))))
                           (tuatara.io:rename-path bare gone)
                           ;; closed first: a network file system keeps a file deleted while it is open, and its
                           ;; directory
                           (tuatara.runtime:close-fd-quietly (shiftf fd nil) "~a" native)
                           (drop-cache-entry place)
                           (tuatara.io:delete-tree gone :locked-too made)
                           t))
                        ((eq why :unlocked)
                         (values nil "its file system keeps no locks to tell whether it is in use"))
                        ;; held, or cleared by another session before the lock was had and made again since
                        ((tuatara.io:path-kind bare :follow nil) (values nil "it is in use"))
                        (t))
               (when fd (tuatara.runtime:close-fd-quietly fd "~a" native))))))))

(defun leftover-name-p (name)
  "True when NAME, a directory's in the cache, is one CLEAR-CACHE-PATH moves
aside to delete, or one being made has until it is whole: +GONE-PREFIX+ or
+NEW-PREFIX+ and a RANDOM-NAME."
  (let ((prefix (find-if (lambda (prefix) (uiop:string-prefix-p prefix name)) (list +gone-prefix+ +new-prefix+))))
    (and prefix (cl-ppcre:scan "^[0-9A-Z]{1,13}$" name :start (length prefix)) t)))

(defun clear-leftovers (&key (now (get-universal-time)))
  "Delete what a deleting or a making that did not end left in the cache: the
directories named as LEFTOVER-NAME-P says, not in use, that have not changed for
an hour before NOW, in the cache directory and straight in its directories. In
one of your choosing, only those in a directory Tuatara made (CACHE-TOPS-MADE)
or themselves noted (MADE-DIRECTORY-NOTES): a name alone never tells. One in a
directory not known as Tuatara's keeps what is closed to writing in it, as
CLEAR-CACHE-PATH does. Reads the disk: for a thread of its own."
  (let* ((root (cache-root)) (chosen (cache-directory-chosen-p))
         (tops (and chosen (cache-tops-made)))
         (identities (mapcar #'car (made-directory-notes))))
    (flet ((entries (directory)
             (ignoring-errors-reported ("listing ~a" directory) (tuatara.io:directory-entries directory)))
           (clear (path made)
             (let ((changed (and (eq :directory (tuatara.io:path-kind path :follow nil))
                                 (getf (tuatara.io:path-times path) :changed))))
               (when (and changed (< (+ 3600 (mtime-universal-time changed)) now)
                          (not (cache-directory-in-use-p (concatenate 'string path "/"))))
                 (ignoring-errors-reported ("deleting ~a" path) (tuatara.io:delete-tree path :locked-too made)))))
           (noted-p (path)
             (and (member (directory-identity path) identities :test #'equal) t)))
      (dolist (top (entries root))
        (let* ((name (first top)) (path (concatenate 'string root name)))
          (cond ((not (eq (fourth top) :directory)))
                ((leftover-name-p name)
                 (when (noted-p path) (clear path t)))
                (t
                 (let ((made (or (not chosen) (and (member (concatenate 'string name "/") tops :test #'string=) t))))
                   (dolist (entry (entries (concatenate 'string path "/")))
                     (let ((left (concatenate 'string path "/" (first entry))))
                       (when (and (leftover-name-p (first entry)) (or made (noted-p left)))
                         (clear left made))))))))))))

(defun forget-old-copies (directory &key (now (get-universal-time)))
  "Delete what DIRECTORY holds that was last used more than *CACHE-KEEP*
before NOW: each directory and file in it not pinned (\\[cache-manager]), of the
directories one not in use (CACHE-DIRECTORY-IN-USE-P), its last use the later
of its time and the one kept for it as an entry of the cache. Cleared as
CLEAR-CACHE-PATH clears. Nothing goes from a DIRECTORY not in the cache
directory, which may be of the one before *CACHE-DIRECTORY* was changed, nor, in
one of your choosing, from a directory Tuatara is not known to have made
\(CACHE-TOP-KNOWN-MADE-P)."
  (let ((in-cache (cache-place directory)))
    (dolist (entry (and in-cache (cache-top-known-made-p in-cache)
                        (ignoring-errors-reported ("listing ~a" directory) (tuatara.io:directory-entries directory))))
      (let* ((path (tuatara.io:path-join directory (first entry)))
             (stamp (tuatara.io:path-stamp path :follow nil :failure nil))
             (directory-p (and stamp (eq (tuatara.io:stamp-kind stamp) :directory)))
             (whole (if directory-p (tuatara.io:slash-ended path) path))
             (clears (and stamp (cache-clears-at (and directory-p (cache-entry-at whole)) stamp))))
        (when (and clears (< clears now) (string/= +made-mark+ (first entry)))
          (ignoring-errors-reported ("clearing ~a" whole) (clear-cache-path whole)))))))

(defvar *old-copies-swept* (make-hash-table :test 'equal :synchronized t)
  "The directories of private directories this session made some in
\(SWEEP-OLD-COPIES), each swept of what is old as the cache is looked through
\(CLEAR-OLD-CACHE), by name; the value, when its first sweep ended, in
universal time, or :SWEEPING while that sweep goes on.")

(defvar *old-copies-roots* (make-hash-table :test 'equal :synchronized t)
  "The cache directory each of *OLD-COPIES-SWEPT* was in when it was put there,
by name; NIL for one outside it, from which nothing goes. One of another cache
directory than now is left alone: whose it is was asked of that one.")

(defun sweep-old-copies (directory)
  "Delete what DIRECTORY holds that was last used more than *CACHE-KEEP* ago
\(FORGET-OLD-COPIES) on a thread of its own, the first time it is asked in a
session, so that making a directory in it never waits on the sweep; from then
on whenever the cache is looked through (CLEAR-OLD-CACHE)."
  (unless (gethash directory *old-copies-swept*)
    (setf (gethash directory *old-copies-roots*) (and (cache-place directory) (cache-root))
          (gethash directory *old-copies-swept*) :sweeping)
    (tuatara.runtime:make-guarded-thread
     (tuatara.runtime:carry-settings '(*cache-keep* *cache-directory*)
                                     (lambda ()
                                       (unwind-protect (forget-old-copies directory)
                                         (setf (gethash directory *old-copies-swept*) (get-universal-time)))))
     :name "tuatara old copies")))

(defun clear-old-cache (&key (now (get-universal-time)))
  "Clear from the cache what was last used more than *CACHE-KEEP* before NOW:
in the directories of private directories this session made some in
\(FORGET-OLD-COPIES), and every entry kept between sessions that is neither
pinned nor in use; an entry whose directory is gone is forgotten, and what a
deleting that did not end left goes (CLEAR-LEFTOVERS). The cache
directory is looked for first, so that a drive lost or found meanwhile is
noticed (CACHE-ROOT); the directories of another one, before *CACHE-DIRECTORY*
was changed, are left alone (*OLD-COPIES-ROOTS*), and so are their entries
\(CACHE-ENTRIES-HERE). An entry not known of which cache directory it is stays
when its directory is not in this one, and is of the standard one once found
there (STANDARD-CACHE-P). While the directory *CACHE-DIRECTORY*
names is away and the cache kept in memory meanwhile, the entries kept between
sessions are left as they are: their directories are on the drive."
  (ignoring-errors-reported ("looking for the cache directory") (tuatara.io:cache-directory))
  (clear-leftovers :now now)
  ;; a directory whose first sweep goes on is left to it
  (loop for (directory . swept) in (locked-table-entries *old-copies-swept*)
        for root = (gethash directory *old-copies-roots*)
        unless (or (eq swept :sweeping) (and root (not (equal root (cache-root)))))
          do (forget-old-copies directory :now now))
  (dolist (entry (and (not (tuatara.io:directory-in-memory-p 'tuatara-user:*cache-directory*))
                      (cache-entries-here)))
    (let* ((directory (cache-place-directory (cache-entry-place entry)))
           (stamp (and directory (tuatara.io:path-stamp directory :follow nil :failure nil))))
      (cond ((null stamp)
             (when (cache-entry-root entry) (state-list-drop *cache-entries* (list (cache-entry-path entry)))))
            ((eq (tuatara.io:stamp-kind stamp) :directory)
             (unless (or (cache-entry-root entry) (not (standard-cache-p))) (put-cache-entry entry))
             (let ((clears (cache-clears-at entry stamp)))
               (when (and clears (< clears now))
                 (ignoring-errors-reported ("clearing ~a" directory) (clear-cache-path directory)))))))))

(defvar *cache-looked-through* nil
  "When the cache was last looked through for what to clear (CLEAR-OLD-CACHE),
in universal time; NIL before the session's first look.")

(defvar *cache-clearing* nil
  "The thread looking through the cache for what to clear, or NIL.")

(defun cache-look-seconds ()
  "How many seconds apart the cache is looked through for what to clear: a
quarter of *CACHE-KEEP*, at least a minute and at most an hour."
  (max 60 (min 3600 (floor *cache-keep* 4))))

(defun clear-old-cache-tick (editor)
  "Tick function: look through the cache for what to clear (CLEAR-OLD-CACHE)
on a thread of its own every CACHE-LOOK-SECONDS, the first a minute after the
session began. Returns the seconds until it is next wanted."
  (declare (ignore editor))
  (let ((now (get-universal-time)) (every (cache-look-seconds)))
    (unless *cache-looked-through*
      (setf *cache-looked-through* (- (+ now 60) every)))
    (when (and (>= now (+ *cache-looked-through* every))
               (not (and *cache-clearing* (sb-thread:thread-alive-p *cache-clearing*))))
      (setf *cache-looked-through* now
            *cache-clearing* (tuatara.runtime:make-guarded-thread
                              (tuatara.runtime:carry-settings '(*cache-keep* *cache-directory*)
                                                              (lambda () (clear-old-cache)))
                              :name "tuatara cache cleared")))
    (max 1 (- (+ *cache-looked-through* every) now))))

;;; The list of the cache

(defparameter *cache-directory-titles*
  '(("indexes/" . "Search indexes") ("formulas/" . "Pictures of formulas") ("latex/" . "LaTeX exports")
    ("opened/" . "Copies opened in other programs") ("git/" . "Commits shown from git")
    ("git-shadow/" . "Working copies of repositories looked at only")
    ("sandbox-copies/" . "Copies for programs shut in") ("latex-texmf-var/" . "TeX's own fonts and formats")
    ("bare-state/" . "State of sessions started bare") ("mail-pages/" . "Pages of mail drawn")
    ("export/" . "Files being exported") ("appimages/" . "AppImages unpacked"))
  "What the list of the cache calls the directories of the cache directory that
no kind of entry names (DEFINE-CACHE-KIND), by name ending in /; another is
called by its name.")

(defparameter *cache-left-out* '("packages/" "running/")
  "The directories of the cache directory the list of the cache leaves out:
the packages compiled, which loading them keeps, and what the sessions running
note of themselves (NOTE-PRIVATE-DIRECTORY).")

(defun cache-kind-of-directory (top)
  "The kind of entry of the cache whose entries are made in TOP, or NIL."
  (loop for (nil . kind) in (locked-table-entries *cache-kinds*)
        when (string= top (cache-kind-directory kind)) return kind))

(defun cache-group-title (top)
  "What the list of the cache calls the directory TOP (ending in /) of the cache directory."
  (let ((kind (cache-kind-of-directory top)))
    (cond (kind (cache-kind-title kind))
          ((cdr (assoc top *cache-directory-titles* :test #'string=)))
          (t (string-right-trim "/" top)))))

(defun cache-item (path group entry stamp &key swept wanted)
  "A line of the list of the cache, a plist, for PATH, a directory (ending in
/) or a file of the directory GROUP's title, kept as ENTRY or not, whose STAMP
is given: its size summed (TUATARA.IO:TREE-SIZE) while WANTED says so, when it
is cleared (SWEPT, true when its directory is looked through for what is old;
:NEVER otherwise, NIL when pinned), and whether it is in use."
  (let ((directory-p (uiop:string-suffix-p path "/")))
    (list :path path :group group :entry entry
          :name (if (and entry (plusp (length (cache-entry-name entry))))
                    (cache-entry-name entry)
                    (tuatara.io:native-file-name (string-right-trim "/" path)))
          :size (if directory-p (tuatara.io:tree-size path :wanted wanted) (tuatara.io:stamp-size stamp))
          :made (if (and entry (plusp (cache-entry-made entry))) (cache-entry-made entry) nil)
          :used (max (if entry (cache-entry-used entry) 0) (stamp-modified-time stamp))
          :clears (cond ((and entry (cache-entry-pinned entry)) nil)
                        ((or swept (and entry (plusp (length (cache-entry-kind entry))))) (cache-clears-at entry stamp))
                        (t :never))
          :in-use (and directory-p (cache-directory-in-use-p path)))))

(defun cache-listing (&key wanted)
  "What the list of the cache shows, in sections, each (TITLE . ITEMS) as
CACHE-ITEM makes them: the entries of each kind (DEFINE-CACHE-KIND) first,
then what each other directory of the cache directory holds but those of
*CACHE-LEFT-OUT*; the files directly in the cache directory (the logs) are
left out. A directory where a kind's entries are made that is no entry, the
list of them lost, is shown under the kind by its own name, once it is a minute
old: a younger one may be an entry being made. WANTED, a function of none, is
asked as sizes are summed whether they are still wanted. Reads the disk: for a
thread of its own."
  (let* ((root (cache-root))
         (kept (make-hash-table :test 'equal))
         (swept (loop for (directory) in (locked-table-entries *old-copies-swept*)
                      for place = (cache-place directory)
                      when place collect place))
         (sections '()))
    ;; one known to be of this directory last, over one not known of which
    (dolist (entry (stable-sort (copy-list (cache-entries-here)) (lambda (a b) (and (null a) b))
                                :key #'cache-entry-root))
      (setf (gethash (cache-entry-place entry) kept) entry))
    (dolist (top (ignoring-errors-reported ("listing ~a" root) (tuatara.io:directory-entries root)))
      (let ((name (concatenate 'string (first top) "/")))
        (when (and (eq (fourth top) :directory) (not (member name *cache-left-out* :test #'string=)))
          (let* ((kind (cache-kind-of-directory name))
                 (title (cache-group-title name))
                 (items '()))
            (dolist (child (ignoring-errors-reported ("listing ~a" name)
                             (tuatara.io:directory-entries (concatenate 'string root name) :stamps t)))
              (let* ((stamp (fifth child))
                     (directory-p (eq (fourth child) :directory))
                     (place (concatenate 'string name (first child) (if directory-p "/" "")))
                     (entry (and directory-p (gethash place kept))))
                (when (and stamp (member (fourth child) '(:directory :regular))
                           (not (member (first child) *own-entry-names* :test #'string=))
                           (not (leftover-name-p (first child)))
                           (or (null kind) entry
                               (and directory-p
                                    (< (+ 60 (stamp-modified-time stamp))
                                       (get-universal-time)))))
                  (push (cache-item (concatenate 'string root place) title entry stamp
                                    :swept (or (and kind entry)
                                               (some (lambda (s) (uiop:string-prefix-p s place)) swept))
                                    :wanted wanted)
                        items))))
            (when items
              (push (list* (if kind 0 1) title (sort items #'> :key (lambda (item) (getf item :used)))) sections))))))
    (mapcar #'cdr (stable-sort (sort sections #'string< :key #'second) #'< :key #'first))))

(define-major-mode cache-list-mode sectioned-list-mode
  "What the cache directory keeps to save time (\\[cache-manager]), in sections by
kind: copies of files read from other machines, mailboxes read by a package,
search indexes and the rest. Each has a line saying what it is, its size,
when it was made and last used, whether it is pinned or when it is cleared
\(*CACHE-KEEP* after its last use), and whether it is in use.
\\<cache-list-mode>\\[list-visit] opens the entry on the line: a remote file
visited as it would be, its kept copy used when the file there is unchanged; a
mailbox listed again. \\[cache-toggle-pin] pins the marked entries, or the one
on the line, or unpins them. \\[list-mark-for-deletion] marks an entry for
deletion, \\[list-execute] deletes those marked, after asking, never one in
use; \\[list-delete-marked] deletes the marked ones or the one on the line.
\\[revert-buffer] lists it again, \\[quit-window] closes."
  :lighter "Cache" :interactive nil)

(defparameter *cache-columns*
  '((" " :width 1) ("Name" :width 44 :elide :middle) ("Size" :width 9 :right t :elide nil) ("Made" :width 16)
    ("Last used" :width 16) ("Kept" :width 22) ("Use"))
  "The columns of the list of the cache, as TABLE-HEADING-PIECES takes them: the
mark, what an entry is, its size, when it was made and last used, pinned or when
it is cleared, and whether it is in use.")

(defun cache-kept-words (item)
  "What the list of the cache says of how long ITEM is kept: pinned, the time
it is cleared once unused, or that it is not cleared by itself."
  (let ((clears (getf item :clears)))
    (cond ((null clears) "pinned")
          ((eq clears :never) "not cleared by itself")
          ((getf item :in-use) "while in use")
          (t (format nil "until ~a" (short-time-words clears))))))

(defun cache-list-show (buffer &optional (point :first-entry))
  "Fill BUFFER, the list of the cache, point on the first entry, or with
POINT :keep on the line it was on, marks kept on the entries still there.
What the cache holds and the sizes are read on a thread of their own
\(CACHE-LISTING, SHOW-LIST-FROM-THREAD), and BUFFER filled once they are; a
listing overlapped by a later one stops summing sizes."
  (show-list-from-thread buffer "Reading what the cache holds..."
                         (lambda (wanted) (cache-listing :wanted wanted))
                         (lambda (sections) (cache-list-fill buffer sections point))
                         :settings '(*cache-keep* *cache-directory*)))

(defun cache-list-fill (buffer sections point)
  "Fill BUFFER, the list of the cache, with SECTIONS (CACHE-LISTING), point as
CACHE-LIST-SHOW says."
  (let ((items (make-hash-table :test 'equal)) (total 0))
    (loop for (nil . members) in sections
          do (dolist (item members)
               (setf (gethash (getf item :path) items) item)
               (incf total (or (getf item :size) 0))))
    (setf (tuatara.buffer:buffer-local buffer 'cache-items) items)
    (render-table-list
     buffer *cache-columns* sections
     (lambda (item mark section)
       (declare (ignore section))
       (list (list-mark-sign mark)
             (cons (getf item :name) (list-mark-face mark))
             (cons (if (getf item :size) (octets-words (getf item :size)) "") :list-size)
             (cons (or (short-time-words (getf item :made)) "") :list-date)
             (cons (or (short-time-words (getf item :used)) "") :list-date)
             (cons (cache-kept-words item) (and (null (getf item :clears)) :list-marked))
             (cons (if (getf item :in-use) "in use" "") :list-note)))
     :sections t :section-title #'identity
     :marked-by (lambda (item section) (declare (ignore section)) (getf item :path))
     :before (list (cons (format nil "The cache, ~a: ~a~%" (abbreviated-path (cache-root)) (octets-words total))
                         :heading)
                   (format nil "Unused entries are cleared ~a after their last use (*cache-keep*); ~
                                pinned ones are kept.~%~%"
                           (duration-words *cache-keep*)))
     :point point
     :refill (lambda (buffer) (cache-list-show buffer :keep)))))

(define-command cache-manager (:cursors :once)
  "List what the cache directory keeps to save time, by kind: copies of files
read from other machines, mailboxes read by a package, search indexes, pictures
of formulas and the rest (the logs and the compiled packages left out), with
their sizes, when they were made and last used, whether they are pinned or when
they are cleared (*CACHE-KEEP*), and whether they are in use. There
\\<cache-list-mode>\\[list-visit] opens an entry, \\[cache-toggle-pin] pins or
unpins it, \\[list-mark-for-deletion] and \\[list-execute] delete."
  (let ((buffer (buffer-in-mode "*Cache*" 'cache-list-mode)))
    (show-buffer buffer)
    (cache-list-show buffer)))

(defun cache-items-of (list keys)
  "The items of LIST, the list of the cache, known by KEYS, their paths."
  (let ((items (tuatara.buffer:buffer-local list 'cache-items)))
    (remove nil (mapcar (lambda (key) (and items (gethash key items))) keys))))

(defmethod list-entry-noun ((mode cache-list-mode))
  "An entry of the cache."
  "entry")

(defmethod visit-entry ((mode cache-list-mode) list item other)
  "Open ITEM of the cache as its kind opens it (DEFINE-CACHE-KIND): a copy of a
remote file by visiting that file, a mailbox by listing it again; other
directories in rimu, a file safely; with OTHER in another window."
  (declare (ignore list))
  (let* ((entry (getf item :entry))
         (kind (and entry (gethash (cache-entry-kind entry) *cache-kinds*)))
         (path (getf item :path))
         (show (if other (lambda (buffer) (pop-to-buffer buffer :other t)) (lambda (buffer) (show-buffer buffer)))))
    (cond ((and kind (cache-kind-open kind))
           (keeping-list-selected other (lambda () (funcall (cache-kind-open kind) path (cache-entry-key entry)
                                                            (cache-entry-facts entry)))))
          ((uiop:string-suffix-p path "/") (rimu-show-directory path :show show :safe t))
          (t (visit-path path :safe t :show show)))))

(defmethod delete-entries ((mode cache-list-mode) list keys mark)
  "Delete the entries of the cache KEYS name, after asking, in the background:
those in use are not deleted, and said."
  (declare (ignore mark))
  (let* ((items (cache-items-of list keys))
         (busy (remove-if-not (lambda (item) (getf item :in-use)) items))
         (free (set-difference items busy)))
    (cond ((null free) (message "~:[Nothing to delete~;Not deleted: in use~]" busy))
          ((ask-list-question (yes-or-no-p*)
             (list-question "Delete" "entry" free :name-of (lambda (item) (getf item :name)) :after "from the cache"
                                                  :details (and busy (format nil "~d in use ~:*~[~;stays~:;stay~]."
                                                                             (length busy)))))
           (unmark-list list)
           (tuatara.runtime:make-guarded-thread
            (tuatara.runtime:carry-settings
             '(*cache-keep* *cache-directory*)
             (lambda ()
               (let ((refused 0))
                 (dolist (item free)
                   (unless (ignoring-errors-reported ("deleting ~a" (getf item :path))
                             (clear-cache-path (getf item :path)))
                     (incf refused)))
                 (defer-action (lambda ()
                                 (message "Deleted ~d entr~:@p of the cache~[~:;; ~:*~d in use or not deletable~]"
                                          (- (length free) refused) refused)
                                 (when (live-buffer-p list) (refill-list list)))))))
            :name "tuatara cache deleted"))
          (t (message "Kept")))))

(define-command cache-toggle-pin (:cursors :once)
  "Pin the marked entries of the list of the cache, or the one on the line, so
that they are never cleared by themselves (*CACHE-KEEP*); entries all pinned
already are unpinned. A pin keeps only a directory in the cache directory."
  (let ((list (current-buffer)))
    (act-on-list list
                 (lambda (list keys)
                   (let* ((items (remove-if-not (lambda (item) (uiop:string-suffix-p (getf item :path) "/"))
                                                (cache-items-of list keys)))
                          (pin (notevery (lambda (item) (null (getf item :clears))) items)))
                     (if (null items)
                         (message "Only directories are pinned")
                         (progn (dolist (item items) (pin-cache-directory (getf item :path) pin))
                                (message "~:[Unpinned~;Pinned~] ~d entr~:@p" pin (length items))
                                (refill-list list)))))
                 "entry")))

(defun install-cache ()
  "Keep the entries of the cache as their buffers are killed and the editor
stops, clear what is old now and then, and give the list of the cache its keys."
  (pushnew 'stop-using-cache tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'cache-at-exit *exit-functions*)
  (pushnew 'clear-old-cache-tick *tick-functions*)
  (entry-list-keys 'cache-list-mode "the list of the cache (\\[cache-manager])")
  (define-key (mode-keymap 'cache-list-mode) "C-c p" 'cache-toggle-pin)
  (commands-for-mode 'cache-list-mode "the list of the cache (\\[cache-manager])" 'cache-toggle-pin))
