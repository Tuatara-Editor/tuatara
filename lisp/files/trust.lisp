;;;; lisp/files/trust.lisp --- Files from outside, and projects trusted to run their own programs or looked at only.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A file is untrusted when it is in an evidence directory or in one of
;;;; *UNTRUSTED-DIRECTORIES* (your downloads, as standard): it opens safely,
;;;; the desktop's programs get a copy of it after asking, its export takes
;;;; files from its own directory only, and its project runs nothing of its
;;;; own until trusted when asked. UNTRUSTED-PATH-P alone decides it. What
;;;; Tuatara copies, moves or unpacks from an untrusted file is marked as come
;;;; from outside (MARK-FROM-OUTSIDE), and stays untrusted wherever it goes.
;;;;
;;;; A project's language servers run its code (a build script, a plugin, a
;;;; macro), git runs the programs a repository names for itself (hooks,
;;;; filters), and a build (M-x compile) runs its own code. That happens by
;;;; itself for a project that is trusted (UNTRUSTED-PATH-P), and for an
;;;; untrusted one you trusted when asked, kept between sessions. One question,
;;;; the same words whatever asks, says all a yes allows, and offers a third
;;;; answer, look only: git reads the project, nothing of it runs, and it is not
;;;; asked again. A project that is, or holds, an evidence directory is looked
;;;; at only, never asked of. A project is known by where it really is, every
;;;; link followed, so that a link from a trusted directory to another lends it
;;;; no trust.

(in-package #:tuatara.defaults)

;;; Files from outside

(define-setting *untrusted-directories* '(:downloads :removable-media :temporary)
  "The directories whose files came from outside and are not trusted, besides
the evidence directories (*EVIDENCE-DIRECTORIES*), whose files never are, and
the copies of outside files Tuatara keeps in its cache (*UNTRUSTED-CACHE*). A
file marked as come from outside (the extended attribute user.xdg.origin.url,
which web browsers leave on what they download, and Tuatara on what it
copies, moves or unpacks from an untrusted file, or from another machine not
trusted), or in a directory so marked, is untrusted wherever it is, and so is
a project holding one at its top. A file is in a directory
when where it really is, links followed, is that directory or below it. An
untrusted file:
  opens safely however it is opened, as \\[find-file-safely] opens a file:
  read-only, with no major mode, hooks or version control, nothing written
  beside it (\\[end-safe-visit] opens one as usual after all); a PDF, a
  picture, an Office document or a mailbox is still shown as such, read in
  the sandbox (*SANDBOXED-FILE-VIEWS*), unless it is evidence;
  is opened in the desktop's program (\\[open-externally]) only after asking,
  from a copy (*OPEN-EXTERNALLY-KINDS*), or itself, answered e;
  as a note, has its export take setup files, pictures and templates only from
  its own directory and the directories in it, and your templates' directories;
  in a project, runs none of the project's own programs (language servers,
  git's hooks and filters, build commands) until it is trusted when asked
  \(\\[trust-project]).
Every other file is trusted: it opens as usual, is opened in the desktop's
program where it is, its export takes files from anywhere, and its project
runs its own programs by itself. Clone or download what others made into one
of these directories.
- (:downloads :removable-media :temporary), as standard: your download
  directory (the one XDG_DOWNLOAD_DIR names in user-dirs.dirs, else
  ~/Downloads/), the places drives and disk images are mounted (/run/media/,
  /media/, /mnt/), and the temporary directories (/tmp/, /var/tmp/), where
  browsers and mail programs put what they open.
- a list of directories, ~ standing for your home directory, and those
  keywords: '(:downloads :removable-media :temporary \"~/Clones/\").
- '(\"/\"): every file untrusted.
- nil: only the files in evidence directories, the cache's copies and those
  marked as come from outside untrusted."
  :values (list-of (or (member :downloads :removable-media :temporary) directory)))

(defparameter *untrusted-places*
  '((:removable-media "/run/media/" "/media/" "/mnt/") (:temporary "/tmp/" "/var/tmp/"))
  "The directories each keyword of *UNTRUSTED-DIRECTORIES* but :downloads stands for.")

(defparameter *untrusted-cache* '("opened/" "remote/" "sandbox-copies/")
  "The directories of Tuatara's cache that hold copies of files from outside:
those opened in the desktop's programs, read from other machines, and given
to programs shut in. Their files are always untrusted (UNTRUSTED-PATH-P), as
are those of the kinds of entry of the cache defined untrusted
\(DEFINE-CACHE-KIND).")

(defun untrusted-directory-names ()
  "The directories of *UNTRUSTED-DIRECTORIES* as native names, ~ expanded and
each keyword standing for its directories (*UNTRUSTED-PLACES*, :downloads for
TUATARA.IO:DOWNLOAD-DIRECTORY), as written, links not followed."
  (loop for directory in *untrusted-directories*
        append (cond ((eq directory :downloads) (list (tuatara.io:download-directory)))
                     ((keywordp directory) (rest (assoc directory *untrusted-places*)))
                     (t (list (tuatara.io:native (tuatara.io:expand-path directory)))))))

(defvar *untrusted-tops* '()
  "Where each directory of *UNTRUSTED-DIRECTORIES* really is, as last worked
out (UNTRUSTED-DIRECTORY-TOP): a list of (NAME KEY . TOP), NAME the directory
as written, KEY its device and inode then, TOP where it really is.")

(defun untrusted-directory-top (directory)
  "Where DIRECTORY, one of *UNTRUSTED-DIRECTORIES* as a native name, really is,
its links followed (REAL-PATH-SO-FAR), or NIL. Worked out again only when the
directory found at that name is another than when it was last worked out:
one examination of it when it is the same."
  (let* ((stamp (tuatara.io:path-stamp directory :failure nil))
         (key (and stamp (cons (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp))))
         (kept (assoc directory *untrusted-tops* :test #'string=)))
    (if (and kept key (equal key (cadr kept)))
        (cddr kept)
        (let ((top (ignoring-errors-reported ("following the links of ~a" directory)
                     (tuatara.io:clean-path (tuatara.io:real-path-so-far directory) :strict t))))
          ;; a new list each time, so that a thread reading the old one meanwhile reads it whole
          (setf *untrusted-tops* (acons directory (cons key top)
                                        (remove directory *untrusted-tops* :key #'car :test #'string=)))
          top))))

(defun untrusted-directory-of (path)
  "The directory of *UNTRUSTED-DIRECTORIES* that the file or directory at PATH
is, or is in or below, by the names as given, by the file a link leads to, or
by where their links lead (PATH-WITHIN-P, UNTRUSTED-DIRECTORY-TOP), as a
native name, or NIL; T when *UNTRUSTED-DIRECTORIES* cannot be read, every file
then counting as in one. Where a link leads is looked for only when there are
directories, and never for evidence (EVIDENCE-PATH-P, its last link followed
with care), whose links are not read."
  (handling-errors-reported ("looking for ~a in the untrusted directories" path)
      (let ((directories (untrusted-directory-names)))
        (when directories
          (let* ((path (or (ignoring-errors-reported ("expanding ~a" path)
                             (tuatara.io:native (tuatara.io:expand-path path)))
                           path))
                 (follow (not (evidence-path-p path :follow t)))
                 (leads-to (or (and follow
                                    (ignoring-errors-reported ("following the links of ~a" path)
                                      (tuatara.io:real-path-so-far path)))
                               path)))
            (find-if (lambda (directory)
                       (or (tuatara.io:path-within-p path directory)
                           (and follow
                                (or (tuatara.io:path-within-p leads-to directory)
                                    (let ((top (untrusted-directory-top directory)))
                                      (and top (tuatara.io:path-within-p leads-to top)))))))
                     directories))))
    (error () t)))

(defun untrusted-cache-p (path)
  "True when the file at PATH, links followed, is in one of the directories of
Tuatara's cache that hold copies of files from outside (*UNTRUSTED-CACHE*) or
in those of a kind of entry defined untrusted (DEFINE-CACHE-KIND), told by
its name as given before any link is read."
  (let ((directories (let ((cache (tuatara.io:native (tuatara.io:cache-directory :name-only t))))
                       (mapcar (lambda (name) (tuatara.io:path-join cache name))
                               (append *untrusted-cache* (untrusted-cache-kind-directories))))))
    ;; by the names as given first: the links on the way are read only when those do not tell
    (or (some (lambda (directory) (tuatara.io:path-within-p path directory)) directories)
        (some (lambda (directory) (tuatara.io:really-within-p path directory)) directories))))

(defparameter *origin-mark* "user.xdg.origin.url"
  "The extended attribute that marks a file or directory as come from outside:
web browsers leave it on what they download, and Tuatara on what it makes
from an untrusted file (MARK-FROM-OUTSIDE). Its value says where it came from.")

(define-state-list *from-outside* "from-outside" 'parse-absolute-path-line 'escape-path nil :class :kept
  :header (format nil "# Files and directories made from untrusted ones where no mark could be~%~
                       # written on them: they, and all they hold, stay untrusted. One a line,~%~
                       # where it really is (\\\\, \\n and \\r stand for \\, a newline and a return).~%")
  :line-key 'parse-absolute-path-line)

(defvar *marks-made* (list 0)
  "How many times something was marked as come from outside this session
\(MARK-FROM-OUTSIDE), in a cons: what keeps an answer of whether a project is
trusted asks again once it changes.")

(defvar *outside-table* '(())
  "The entries of *FROM-OUTSIDE* last put in a table (OUTSIDE-TABLE) and that table.")

(defvar *outside-directories* '(())
  "The entries of *FROM-OUTSIDE* whose directories were last put in a table
\(OUTSIDE-DIRECTORIES) and that table.")

(defun outside-table ()
  "The entries of *FROM-OUTSIDE*, no / at their ends, as the keys of a table; NIL when
there are none. Made again only when they have changed."
  (let ((entries (state-list-entries *from-outside*)) (known *outside-table*))
    (when entries
      (if (eq entries (car known))
          (cdr known)
          (let ((table (make-hash-table :test 'equal :size (length entries))))
            (dolist (entry entries) (setf (gethash (string-right-trim "/" entry) table) t))
            (setf *outside-table* (cons entries table))
            table)))))

(defun outside-directories ()
  "The directories holding the entries of *FROM-OUTSIDE*, no / at their ends, as the keys of
a table, made again only when the entries have changed."
  (let ((entries (state-list-entries *from-outside*)) (known *outside-directories*))
    (if (eq entries (car known))
        (cdr known)
        (let ((table (make-hash-table :test 'equal)))
          (dolist (entry entries)
            (call-with-each-above (tuatara.io:without-end-slash (tuatara.io:parent-path (string-right-trim "/" entry)))
                                  (lambda (above rest)
                                    (declare (ignore rest))
                                    (shiftf (gethash above table) t))))
          (setf *outside-directories* (cons entries table))
          table))))

(defun kept-from-outside-p (place kept)
  "True when PLACE, a native name with no / at its end, is itself in KEPT (OUTSIDE-TABLE).
What the operation under way on this thread has put there of things it has not made yet
does not count: what stands there is what stood there before (OUTSIDE-PLACE-AWAITED-P)."
  (and (gethash place kept) (not (outside-place-awaited-p place))))

(defun unfinished-place (path)
  "The file or directory at PATH, or the directory holding it, nearest first, whose name
is one Tuatara gives only what it is still making: a copy, an archive or another file
\(TUATARA.IO:UNFINISHED-COPY-NAME-P), or the directory an archive is unpacked into (UNPACKING-NAME-P). NIL when none is.
Nobody has seen to what an end in the midst of it left there."
  (call-with-each-above path (lambda (above rest)
                               (declare (ignore rest))
                               (let ((name (tuatara.io:native-file-name above)))
                                 (and (or (tuatara.io:unfinished-copy-name-p name) (unpacking-name-p name))
                                      above)))))

(defun origin-marked-place (path)
  "The file or directory at PATH, or the directory holding it nearest to it,
that is marked as come from outside, as named from PATH: it carries
*ORIGIN-MARK*, or it, or where it really is, was made from an untrusted file
where no mark could be written (*FROM-OUTSIDE*). NIL when none is. The second
value is :KEPT when it is in *FROM-OUTSIDE*, :MARKED when it carries the mark.
Each mark is read from what a name leads to, links followed by the system, so
that no link is read here unless something is in *FROM-OUTSIDE*; reading the
marks changes no time of a file."
  (let ((path (string-right-trim "/" path))
        (kept (outside-table)))
    (labels ((within-p (place)
               (let ((clean (tuatara.io:clean-path place :strict t)))
                 (and clean (call-with-each-above clean (lambda (above rest)
                                                          (declare (ignore rest))
                                                          (kept-from-outside-p above kept))))))
             (kept-p (place)
               (or (within-p place)
                   (let ((real (ignoring-errors-reported ("finding where ~a is" place)
                                 (tuatara.io:real-path-so-far place))))
                     (and real (within-p real))))))
      (if (and kept (kept-p (tuatara.io:without-end-slash path)))
          (values path :kept)
          (loop for place = path then (string-right-trim "/" (tuatara.io:parent-path place))
                for named = (tuatara.io:without-end-slash place)
                when (ignoring-errors-reported ("reading the marks of ~a" named)
                       (tuatara.io:path-xattr-p named *origin-mark* :follow t))
                  return (values named :marked)
                until (or (string= place "") (tuatara.io:top-path-p place)))))))

(defparameter *origin-marked-entries-looked-at* 2000
  "How many entries at the top of a project ORIGIN-MARKED-ENTRY asks the marks
of, one system call each, before it takes the project as holding a mark.")

(defun origin-marked-entry (directory)
  "The first thing at the top of DIRECTORY, by name, that is marked as come
from outside (*ORIGIN-MARK*, links not followed), or NIL: a project unpacked or
copied, piece by piece, into a directory of your own. DIRECTORY itself when it
holds more than *ORIGIN-MARKED-ENTRIES-LOOKED-AT* entries: a flat directory
that large is not looked through on the editor's thread, and is not trusted.
Complexity: O(the entries asked, at most that many)."
  ;; the names alone, one more than are looked at telling that there are more
  (let ((names (tuatara.io:directory-names directory :limit (1+ *origin-marked-entries-looked-at*))))
    (if (> (length names) *origin-marked-entries-looked-at*)
        directory
        (loop for name in (sort names #'string<)
              for path = (tuatara.io:path-join directory name)
              when (ignoring-errors-reported ("reading the marks of ~a" path)
                     (tuatara.io:path-xattr-p path *origin-mark*))
                return path))))

(defun source-untrusted-p (from)
  "True when what is made from FROM, a file or directory here or on another
machine (/ssh:HOST:PATH), is untrusted: FROM is untrusted here
\(UNTRUSTED-PATH-P), or is on a machine not trusted (\\[server-manager]) or in
evidence there."
  (if (remote-name-p from)
      (multiple-value-bind (host path) (remote-name-parts from)
        (or (not (remote-trusted-p host))
            (and (remote-evidence-words host path) t)))
      (untrusted-path-p from)))

(defun write-origin-mark (path origin)
  "Have PATH, a native name with no / at its end, carry *ORIGIN-MARK* with ORIGIN,
as MARK-FROM-OUTSIDE says. True when it does; NIL, nothing written, where that
remembers PATH instead."
  (let ((stamp (tuatara.io:path-stamp path :follow nil)))
    (and (not (evidence-path-p path :follow t))
         (not (and stamp (several-names-p stamp) (kept-places-now)))
         (ignoring-errors-reported ("marking ~a as come from outside" path)
           (tuatara.io:set-path-xattr path *origin-mark* (if (remote-name-p origin) origin (path-uri origin)))))))

(defun mark-from-outside (path origin &key evidence)
  "Mark PATH, a file or directory here just made from ORIGIN, an untrusted file
or directory here or on another machine, as come from outside. It carries
*ORIGIN-MARK* with ORIGIN as a file: address (as written for another
machine's), so that it, all it holds and every copy of it Tuatara makes stay
untrusted (UNTRUSTED-PATH-P) wherever they are moved. PATH is remembered in
*FROM-OUTSIDE* in place of the mark, every one kept, where the file system
keeps no extended attributes, where PATH is a link, and where PATH is evidence
\(EVIDENCE-PATH-P) or EVIDENCE is true (PATH is the evidence file ORIGIN
itself, moved). While evidence directories are set that is so for every file
with more than one name too, whatever is known of its other names: evidence is
never written on, its times left as they are. Nothing is done for PATH on
another machine or not there. True when PATH carries the mark."
  (unless (or (remote-name-p path) (null (tuatara.io:path-kind path :follow nil)))
    (let* ((path (string-right-trim "/" (tuatara.io:native path)))
           (carried (and (not evidence) (write-origin-mark path origin))))
      (if carried
          (sb-ext:atomic-incf (car *marks-made*))
          (remember-from-outside (list (place-kept-from-outside path)) :made t))
      carried)))

(defun place-kept-from-outside (path)
  "Where PATH, a native name, really is, as kept in *FROM-OUTSIDE* but for the / at
the end there: a link by its own place, its directory's real path and its name, never
by where it leads, so that a link to a directory of your own leaves that directory as
it was."
  (let* ((path (string-right-trim "/" path)) (name (tuatara.io:native-file-name path)))
    (string-right-trim
     "/" (or (ignoring-errors-reported ("finding where ~a is" path)
               (if (member name '("" "." "..") :test #'string=)
                   (tuatara.io:real-path-so-far path)
                   (tuatara.io:path-join (tuatara.io:real-path-so-far (tuatara.io:parent-path path)) name)))
             path))))

(defun places-remembered-for (pairs)
  "The places to remember so that what *FROM-OUTSIDE* has at the FROM of PAIRS, each
\(FROM . TO) of native names, or within it, is remembered at TO too. A FROM may have
several. Complexity: O(1) while nothing is remembered, else O(PAIRS and what is)."
  (let ((kept (state-list-entries *from-outside*)))
    (when kept
      (let ((moved (make-hash-table :test 'equal)) (places '()))
        (loop for (from . to) in pairs
              unless (or (null to) (remote-name-p from) (remote-name-p to))
                do (push (place-kept-from-outside to) (gethash (place-kept-from-outside from) moved)))
        (dolist (entry kept places)
          (let ((awaited (outside-place-awaited-p (string-right-trim "/" entry))))
            (call-with-each-above entry (lambda (above rest)
                                          (unless awaited
                                            (dolist (to (gethash above moved))
                                              (push (string-right-trim "/" (concatenate 'string to rest)) places)))
                                          nil))))))))

;;; What is made from untrusted files is untrusted from the moment it has its name. The mark is put on it before that;
;;; where it takes none, its place is remembered before that, on the disk. Things made together are remembered by one
;;; write, all of them once the first is found to take no mark.
;;;
;;; Several operations, of this session and of others, may be at the same places. Each holds the list's lock of use,
;;; shared, from before it looks at anything until it has made what it makes; one that cannot have it at once goes on,
;;; and waits for it only when it has something to remember. SETTLE-OUTSIDE-PLACES alone takes anything out, holding
;;; that lock alone, so that no operation counts on an entry meanwhile.
;;;
;;; A file could be put at a name by one while another, having seen a file of your own there, moves it away. So each
;;; holds locks on the two names, alone, and on the directories they are in, shared, from the last look at what it is
;;; about to give a name until that name is given. One that is stopped then, or on a drive that does not answer, is in
;;; the way of those names alone.

(define-record (outside-place (:constructor make-outside-place (name before above there)) (:copier nil))
  "A place an operation put in *FROM-OUTSIDE*, and what was there then (NOTED-OUTSIDE-PLACE);
or one it put a file of your own at (NOTE-OWN-FILE)."
  (name "" :type string :read-only t :documentation "The place, as PLACE-KEPT-FROM-OUTSIDE gives it.")
  (before nil :read-only t :documentation "The stamp of what stood there, a link itself; NIL for nothing. It is no
file from outside that the list alone tells of.")
  (above "" :type string :read-only t :documentation "The directory nearest above it that was there.")
  (there nil :read-only t :documentation "The stamp of that directory."))

(define-record (outside-names (:constructor make-outside-names (pairs origin-of)) (:copier nil))
  "What is remembered in *FROM-OUTSIDE* for things made together (CALL-WITH-OUTSIDE-NAMES)."
  (pairs '() :type list :documentation "What is to be made, each (FROM . TO); TO is NIL for what goes to the trash.")
  (origin-of nil :type function :read-only t :documentation "A function of a FROM giving the untrusted file or directory
what is made from it comes from, or NIL.")
  (planned nil :documentation "The PAIRS each with its TO, the name it is to have in the trash too, once worked out, and
a table of those TOs: (PAIRS . TABLE).")
  (seen '() :type list :documentation "What *FROM-OUTSIDE* had when what is remembered of the FROMs, and within them,
was last remembered of all the TOs.")
  (all-p nil :documentation "True once every TO that is untrusted is remembered.")
  (needed (make-hash-table :test 'equal) :type hash-table :read-only t :documentation "The places that must be in the
list, each with its OUTSIDE-PLACE when this put it there, else T.")
  (made (make-hash-table :test 'equal) :type hash-table :read-only t :documentation "The places of the TOs made, or
about to have their name, while there was anything to remember.")
  (given (make-hash-table :test 'equal) :type hash-table :read-only t :documentation "The TOs that were given their
name, or about to be, all seen to: what comes to their FROMs later is not theirs.")
  (above (make-hash-table :test 'equal) :type hash-table :read-only t :documentation "The directories holding the
places in NEEDED, each with T.")
  (use nil :documentation "The file descriptor of the lock that says the list is in use, or NIL.")
  (whole nil :documentation "True when the list was in use so from before anything was looked at.")
  (own '() :type list :documentation "The OUTSIDE-PLACEs in the list where this put a file of your own.")
  (holding nil :documentation "True while the locks of names are held.")
  (waited nil :documentation "True once a lock was waited for in vain: none is again.")
  (late nil :documentation "True while what is remembered was not on the disk in the time it is waited for."))

(defvar *outside-names* nil
  "The OUTSIDE-NAMES of the things being made together on this thread, or NIL.")

(defvar *outside-places-unsettled* (list '())
  "In a cons, the OUTSIDE-PLACEs this session put in *FROM-OUTSIDE* and may have to take
out, left until no operation uses the list (SETTLE-OUTSIDE-PLACES).")

(defun outside-place-awaited (place)
  "The OUTSIDE-PLACE of PLACE when the operation under way on this thread put it in
*FROM-OUTSIDE*, and has not made it, nor what holds it, yet; else NIL."
  (let* ((names *outside-names*) (noted (and names (gethash place (outside-names-needed names)))))
    (and (outside-place-p noted)
         (not (call-with-each-above place (lambda (above rest)
                                            (declare (ignore rest))
                                            (gethash above (outside-names-made names)))))
         noted)))

(defun outside-place-awaited-p (place)
  "True when PLACE is in *FROM-OUTSIDE* only for what the operation under way on this
thread is still to make there (OUTSIDE-PLACE-AWAITED): nothing stands there yet, or
what stood there before, unchanged. Something else is another operation's, which
found PLACE in the list and put it there from outside for all that is known."
  (let ((noted (outside-place-awaited place)))
    (and noted
         (handling-errors-reported ("looking at ~a" place)
             (let ((now (tuatara.io:path-stamp place :follow nil)) (before (outside-place-before noted)))
               (or (null now) (and before (tuatara.io:same-state-p before now))))
           (error () nil)))))

(defvar *outside-lock-said* nil
  "True once *Messages* has said that a lock file of *FROM-OUTSIDE* cannot be opened.")

(defun open-outside-lock (kind &key shared strict places (wait 12))
  "Take the lock of KIND, use or names, that the sessions have beside the file of
*FROM-OUTSIDE*, SHARED, STRICT, PLACES and WAIT as TUATARA.IO:OPEN-LOCK-FILE takes them; the
editor's own thread waits a tenth of a second at most for that of use, and not at all for
that of names. Its file descriptor, to close when done; NIL when it could not be had, and
then :HELD when another has it, as long as the list takes to be written perhaps
\(FINISH-STATE-LIST), or :UNUSABLE when its file cannot be opened, said in *Messages* once."
  (let ((path (format nil "~a.~a.lock" (state-list-path *from-outside*) kind)))
    (handling-errors-reported ("locking the list of files from outside")
        (let ((lock (tuatara.io:open-lock-file
                     path :shared shared :strict strict :places places
                          :wait (cond ((not (tuatara.runtime:host-waits-briefly-p tuatara.runtime:*host*)) wait)
                                      ((string= kind "use") (min wait 1/10))
                                      (t 0)))))
          (values lock (if lock nil :held)))
      (error (e)
        (unless (shiftf *outside-lock-said* t)
          (log-message (format nil "~a: files you copy or move may stay untrusted until it can be opened"
                               (tuatara.runtime:failure-words e :said t))))
        (values nil :unusable)))))

(defun open-waited-lock (names kind &rest arguments &key (wait 12) &allow-other-keys)
  "OPEN-OUTSIDE-LOCK of KIND with ARGUMENTS for NAMES, an OUTSIDE-NAMES, waiting at most WAIT
seconds, and not again once that was in vain; its values."
  (multiple-value-bind (lock why)
      (apply #'open-outside-lock kind :wait (if (outside-names-waited names) 0 wait) arguments)
    (when (and why (plusp wait)) (setf (outside-names-waited names) t))
    (values lock why)))

(defun use-outside-list (names &key (wait 12))
  "Say that NAMES, an OUTSIDE-NAMES, uses *FROM-OUTSIDE*, until END-OUTSIDE-NAMES. NIL when
that cannot be had in WAIT seconds, and then why, as OPEN-OUTSIDE-LOCK says it."
  (or (outside-names-use names)
      (multiple-value-bind (lock why) (open-waited-lock names "use" :wait wait :shared t)
        (setf (outside-names-use names) lock)
        (values lock why))))

(defun refuse-outside-name (to why)
  "Signal the FILE-SYSTEM-ERROR that a file from outside is not given the name TO now, for WHY."
  (error 'tuatara.io:file-system-error :operation "give a file from outside the name" :path to
                                       :reason (format nil "~a; try again" why)))

(defun use-outside-list-for (names to)
  "USE-OUTSIDE-LIST of NAMES before what must be is remembered for TO, still to be made. On the
editor's own thread, which waits too briefly for another session to be done, a
FILE-SYSTEM-ERROR when that one has the list: it may be taking out the very entry this
would count on."
  (multiple-value-bind (use why) (use-outside-list names)
    (when (and (null use) (eq why :held) (tuatara.runtime:host-waits-briefly-p tuatara.runtime:*host*))
      ;; the next of the things made together is to be looked through as the first
      (setf (outside-names-seen names) (list nil))
      (refuse-outside-name to "another session is at the list of such files"))))

(defun name-lock-places (places)
  "The places in the lock file of names (TUATARA.RUNTIME:LOCK-FD-PLACES) for PLACES, native
names as PLACE-KEPT-FROM-OUTSIDE gives them: one for each, held alone, and one for each
directory above them, shared. All sessions reckon them alike, by a hash of the name."
  (let ((numbers (make-hash-table)))
    (dolist (place places)
      (let ((octets (tuatara.text:string-octets place)) (hash +fnv-offset+) (start 0))
        (loop for slash = (position 47 octets :start (min (1+ start) (length octets)))
              for end = (or slash (length octets))
              do (setf hash (tuatara.text:octets-hash octets :start start :end end :hash hash))
                 (let ((number (ldb (byte 62 0) hash)))
                   (setf (gethash number numbers) (and slash (gethash number numbers t))))
              while slash
              do (setf start slash))))
    (alexandria:hash-table-alist numbers)))

(defun noted-outside-place (place made)
  "The OUTSIDE-PLACE of PLACE as it is now, to be asked for before *FROM-OUTSIDE* is
looked at. With MADE what stands there comes from outside itself, and is not noted."
  (flet ((noted (above)
           (let ((there (tuatara.io:path-stamp above :failure nil)))
             (and there (make-outside-place
                         place (and (not made) (tuatara.io:path-stamp place :follow nil :failure nil)) above there)))))
    (or (call-with-each-above (tuatara.io:without-end-slash (tuatara.io:parent-path place))
                              (lambda (above rest)
                                (declare (ignore rest))
                                (noted above)))
        (noted "/"))))

(defun remember-from-outside (places &key made to)
  "Have PLACES, native names as PLACE-KEPT-FROM-OUTSIDE gives them, in *FROM-OUTSIDE*,
by one write, and wait until they are on the disk (FINISH-STATE-LIST): what is
remembered before a file has its name is so after a crash too. An operation under way
on this thread (*OUTSIDE-NAMES*) is told which were not there before. MADE is true
when what they are the places of is there already. With TO, the name such an
operation is about to give, a FILE-SYSTEM-ERROR is signalled when they cannot be
known to be there in the time that is waited for, once in the operation: no file
from outside has a name that an end just then would leave trusted."
  (let ((names *outside-names*))
    (when (or places (and names (outside-names-late names)))
      (when names
        (if to (use-outside-list-for names to) (use-outside-list names)))
      ;; what is there is looked at before the list: another may put a place in it, and a file there, in between
      (let* ((places (mapcar (lambda (place) (noted-outside-place place made))
                             (remove-duplicates places :test #'string=)))
             (kept (outside-table))
             (new (if kept (remove-if (lambda (place) (gethash (outside-place-name place) kept)) places) places)))
        (when names
          (dolist (place places)
            (let ((name (outside-place-name place)))
              (unless (gethash name (outside-names-needed names))
                (setf (gethash name (outside-names-needed names)) t)
                (call-with-each-above (tuatara.io:without-end-slash (tuatara.io:parent-path name))
                                      (lambda (above rest)
                                        (declare (ignore rest))
                                        (shiftf (gethash above (outside-names-above names)) t))))
              (when made (setf (gethash name (outside-names-made names)) t))))
          (dolist (place new)
            (setf (gethash (outside-place-name place) (outside-names-needed names)) place)))
        (when new
          (state-list-put *from-outside* (outside-place-entries new))
          (sb-ext:atomic-incf (car *marks-made*)))
        ;; one that was in the list may still be on its way to the disk
        (let* ((waited (and names (outside-names-late names)))
               (late (eq :late (nth-value 1 (finish-state-list *from-outside* :within (if waited 0 10))))))
          (when names
            ;; what is made together with this and asks for nothing more is told so too
            (setf (outside-names-late names) late)
            (when (and to late) (refuse-outside-name to "the list of such files is still to be written"))))))))

(defun nothing-from-outside-there-p (place)
  "True when it is known that nothing from outside stands at PLACE, an OUTSIDE-PLACE, that
the list alone tells of: nothing is there, in the same directory as when it was noted
\(a drive pulled out is another); or what stood there before still is, unchanged; or
what is there carries the mark itself. NIL in doubt."
  (handling-errors-reported ("looking at ~a" (outside-place-name place))
      (let* ((name (outside-place-name place)) (now (tuatara.io:path-stamp name :follow nil))
             (before (outside-place-before place)))
        (cond ((null now)
               (tuatara.io:same-stamped-file-p (outside-place-there place)
                                               (tuatara.io:path-stamp (outside-place-above place))))
              ((and before (tuatara.io:same-state-p before now)))
              (t (and (tuatara.io:path-xattr-p name *origin-mark*) t))))
    (error () nil)))

(defun outside-place-entries (places)
  "The entries *FROM-OUTSIDE* has for PLACES, OUTSIDE-PLACEs."
  (mapcar (lambda (place) (tuatara.io:slash-ended (outside-place-name place))) places))

(defun settle-outside-places (places &key later)
  "Take PLACES out of *FROM-OUTSIDE* again: the OUTSIDE-PLACEs an operation put in it and
has not made, and those where it put a file of your own. No other function takes an entry
out, and this is its rule.

A session takes out only what it put in itself, or what stands for a file it has itself
put one of your own in the place of (NOTE-OWN-FILE, CALL-MAKING-OWN), and only when it is known that no
file from outside stands there (NOTHING-FROM-OUTSIDE-THERE-P). In doubt an entry stays:
a file untrusted for too long does little harm, one trusted wrongly does much.

It is done only while no operation of any session uses the list (USE-OUTSIDE-LIST), as
one may be about to make a file at a place it found there. While one does, or with LATER,
PLACES wait for the next call. An end of the session before that leaves them in the list. One that
could not have the list may still have made a file there meanwhile, so each place is
looked at again once its entry is gone, and has it again when that is so."
  (sb-ext:atomic-update (car *outside-places-unsettled*) (lambda (others) (append places others)))
  (when (and (not later) (car *outside-places-unsettled*))
    (let ((use (open-outside-lock "use" :strict t :wait 0)))
      (when use
        (unwind-protect
             (let* ((places (loop for all = (car *outside-places-unsettled*)
                                  until (eq all (sb-ext:compare-and-swap (car *outside-places-unsettled*) all '()))
                                  finally (return all)))
                    (gone (remove-if-not #'nothing-from-outside-there-p places))
                    (entries (outside-place-entries gone)))
               (when entries
                 (state-list-drop *from-outside* entries)
                 (cond ((finish-state-list *from-outside*)
                        (let ((back (remove-if #'nothing-from-outside-there-p gone)))
                          (when back
                            (state-list-put *from-outside* (outside-place-entries back))
                            (sb-ext:atomic-incf (car *marks-made*))
                            (finish-state-list *from-outside*))))
                       ;; not written while the lock is held: put back, before another may count on one still on
                       ;; the disk
                       (t (state-list-put *from-outside* entries)
                          (sb-ext:atomic-update (car *outside-places-unsettled*)
                                                (lambda (others) (append gone others)))))))
          (tuatara.runtime:close-fd-quietly use))))))

(defun planned-trash-name (from planned tries)
  "The name FROM is to have in the trash, none of the keys of PLANNED, given to others; NIL
when it is not there. TRIES, a table, keeps for each drive and name how many tries are
known to be taken, so that many of one name are not each tried from the first."
  (let ((stamp (and (not (remote-name-p from)) (tuatara.io:path-stamp from :follow nil))))
    (when stamp
      (let ((key (cons (tuatara.io:stamp-dev stamp) (tuatara.io:native-file-name (string-right-trim "/" from)))))
        (multiple-value-bind (to try)
            (tuatara.io:trash-place from :from (gethash key tries 1)
                                         :usable (lambda (to)
                                                   (and (not (gethash to planned)) (trash-name-free-p to))))
          (setf (gethash key tries) try)
          to)))))

(defun planned-outside-names (names first name)
  "The PAIRS of NAMES, an OUTSIDE-NAMES, each with its TO: for what goes to the trash the
name it is to have there (TRASH-NAME-FREE-P), left out when there is no trash for it or
it is not there. The one made from FIRST is about to have NAME. The second value is a
table of those TOs."
  (let ((planned (outside-names-planned names)))
    (unless planned
      (let* ((table (make-hash-table :test 'equal))
             (tries (make-hash-table :test 'equal))
             (pairs (loop for (from . to) in (outside-names-pairs names)
                          for place = (or to
                                         (and (equal from first) name)
                                         (ignoring-errors-reported ("finding the trash of ~a" from)
                                           (planned-trash-name from table tries)))
                          when place
                            do (setf (gethash place table) t)
                            and collect (cons from place))))
        (setf planned (cons pairs table)
              (outside-names-planned names) planned)))
    (values (car planned) (cdr planned))))

(defun trash-name-free-p (to)
  "True when nothing is remembered as come from outside at TO, a name in the trash, or in
it: what is was of another thing that had the name, and one of your own that took it
would be untrusted. One this operation put there itself is no such thing."
  (let ((kept (outside-table)))
    (or (null kept)
        (let* ((place (place-kept-from-outside to)) (within (tuatara.io:slash-ended place)))
          (and (not (kept-from-outside-p place kept))
               (or (not (gethash place (outside-directories)))
                   (notany (lambda (entry)
                             (and (alexandria:starts-with-subseq within entry)
                                  (not (outside-place-awaited-p (string-right-trim "/" entry)))))
                           (state-list-entries *from-outside*))))))))

(defun remember-outside-names (names from to place)
  "Remember what NAMES, an OUTSIDE-NAMES, has to before TO, made from FROM, has its name:
what is remembered within FROM, and with PLACE, TO's place, which takes no mark, that
as well. The first time, that is done for all its pairs; and what is remembered of
what they are made from again whenever the list has changed."
  (multiple-value-bind (pairs known) (planned-outside-names names from to)
    (let ((places (append (let ((entries (state-list-entries *from-outside*)))
                            (unless (eq entries (shiftf (outside-names-seen names) entries))
                              (places-remembered-for
                               (remove-if (lambda (pair) (gethash (cdr pair) (outside-names-given names))) pairs))))
                          (unless (gethash to known) (places-remembered-for (list (cons from to)))))))
      (when place
        (push place places)
        (unless (shiftf (outside-names-all-p names) t)
          (loop for (from . to) in pairs
                unless (or (remote-name-p to) (gethash to (outside-names-given names)))
                  do (when (funcall (outside-names-origin-of names) from)
                       (push (place-kept-from-outside to) places)))))
      (remember-from-outside (remove-if (lambda (place) (gethash place (outside-names-needed names))) places)
                             :to to))))

(defun end-outside-names (names)
  "Let go of *FROM-OUTSIDE* for NAMES, an OUTSIDE-NAMES, whose things are made or are not
to be: what it put there and did not make, that is gone again or that carries the mark is
taken out again (SETTLE-OUTSIDE-PLACES). When the list was not written in time that
waits for the next that ends, so that what was refused for it finds its entry there
when it is tried again, and nothing more is to be written."
  (let ((use (outside-names-use names)) (made (outside-names-made names)))
    (if use
        (tuatara.runtime:close-fd-quietly use)
        ;; without the lock, another may have taken out what this counted on
        (remember-from-outside (loop for place being the hash-keys of (outside-names-needed names)
                                     when (tuatara.io:path-stamp place :follow nil :failure nil) collect place)
                               :made t))
    (settle-outside-places
     (append
      (outside-names-own names)
      (loop for noted being the hash-values of (outside-names-needed names) using (hash-key place)
            when (and (outside-place-p noted)
                      (not (call-with-each-above
                            place (lambda (above rest)
                                    (declare (ignore rest))
                                    (and (gethash above made)
                                         (tuatara.io:path-stamp above :follow nil :failure nil))))))
              collect noted))
     :later (outside-names-late names))))

(defun untrusted-source (from)
  "FROM, a file or directory here or on another machine, when what is made from it is
untrusted (SOURCE-UNTRUSTED-P), else NIL."
  (and (source-untrusted-p from) from))

(defun call-with-outside-names (pairs function &key (origin-of #'untrusted-source))
  "Call FUNCTION, which makes what PAIRS, each (FROM . TO), name, each by
CALL-KEEPING-UNTRUSTED, so that all that must be remembered of them (*FROM-OUTSIDE*)
is written once, and return what it returns. TO is NIL for what goes to the trash.
ORIGIN-OF gives for a FROM the untrusted file or directory it comes from, or NIL.
What is made within a FUNCTION called so already is with that; its PAIRS are those of
the outer call when that was given none."
  (let ((names *outside-names*))
    (cond ((null names)
           (let ((*outside-names* (make-outside-names pairs origin-of)))
             (setf (outside-names-whole *outside-names*) (use-outside-list *outside-names* :wait 0))
             (unwind-protect (funcall function)
               (let ((names *outside-names*) (*outside-names* nil))
                 (end-outside-names names)))))
          (t (unless (outside-names-pairs names)
               (setf (outside-names-pairs names) pairs
                     (outside-names-planned names) nil
                     (outside-names-seen names) '()
                     (outside-names-all-p names) nil))
             (funcall function)))))

(defun places-put-since (names from to looked-at)
  "The places to remember at TO, or in it, for what another operation may have put from
outside at FROM, or in it, since NAMES, an OUTSIDE-NAMES, was last looked through: the
list is another now, or had the place already for NAMES itself; or FROM is not the file
LOOKED-AT, its stamp when it was found to be your own. The untrusted file or directory
that one comes from is a second value: FROM itself when the list was not kept from being
taken from meanwhile, as one from outside may have stood there while it was copied."
  (let* ((place (and (not (remote-name-p from)) (place-kept-from-outside from)))
         (now (and looked-at (tuatara.io:path-stamp from :follow nil :failure nil)))
         (origin (and looked-at (not (and now (tuatara.io:same-state-p looked-at now)))
                      (if (outside-names-whole names) (funcall (outside-names-origin-of names) from) from))))
    (values
     (append (when (or origin (and (outside-place-awaited place) (not (outside-place-awaited-p place))))
               (list (place-kept-from-outside to)))
             (when (or (not (eq (outside-names-seen names) (state-list-entries *from-outside*)))
                       (gethash place (outside-names-above names)))
               (places-remembered-for (list (cons from to)))))
     origin)))

(defun call-holding-outside-names (names function)
  "Call FUNCTION with a function of what is given a name and that name, which takes the
locks of both for NAMES, an OUTSIDE-NAMES, until FUNCTION is over: NIL when another has
had them for too long, which is waited for once in all of NAMES. What FUNCTION returns."
  (let ((lock nil) (held (outside-names-holding names)))
    (unwind-protect
         (funcall function
                  (lambda (from to)
                    (or (outside-names-holding names)
                        (multiple-value-bind (had another-has-it)
                            (open-waited-lock names "names"
                                              :places (name-lock-places
                                                       (loop for path in (list from to)
                                                             unless (remote-name-p path)
                                                               collect (place-kept-from-outside path))))
                          (setf lock had
                                (outside-names-holding names) (not another-has-it))))))
      (setf (outside-names-holding names) held)
      (when lock (tuatara.runtime:close-fd-quietly lock)))))

(defun note-made (names to yes)
  "Note in NAMES, an OUTSIDE-NAMES, that TO was made, or is about to be, or with YES false
that it was not."
  (let ((place (place-kept-from-outside to)))
    (if yes
        (setf (gethash place (outside-names-made names)) t)
        (remhash place (outside-names-made names)))))

(defun last-look (names from to origin looked-at hold thing)
  "Look at FROM once more just before what is made from it is named TO, for NAMES, an
OUTSIDE-NAMES, no other putting anything there from then on (HOLD, a function
CALL-HOLDING-OUTSIDE-NAMES gives), and remember at TO what must be (PLACES-PUT-SINCE).
ORIGIN is the untrusted file FROM comes from, or NIL, and LOOKED-AT the stamp FROM had when
that was asked. When the names cannot be held, TO is remembered until it is there and has
been looked at. ORIGIN is returned, or what it is now; and as a second value the stamp
of THING, the file about to be named TO, when it is one of your own for all that is known."
  (let* ((place (place-kept-from-outside to)) (wanted (gethash place (outside-names-needed names)))
         (looked-at (and (null origin) looked-at)) (held (funcall hold from to)))
    (multiple-value-bind (places put) (if held (places-put-since names from to looked-at) (list place))
      (when places
        (remember-from-outside (remove-if (lambda (place) (gethash place (outside-names-needed names))) places)
                               :to to)
        (note-made names to t))
      (values (or origin put)
              (and looked-at (null put) (not wanted) (or (not held) (null places))
                   (tuatara.io:path-stamp thing :follow nil :failure nil))))))

(defun note-own-file (names from to looked-at after own)
  "Have the entry of TO in *FROM-OUTSIDE* taken out at the end of NAMES, an OUTSIDE-NAMES, when
what now stands there, its stamp AFTER, is a file of your own made from FROM: what stood
there before is gone. OWN is what LAST-LOOK told, the stamp of the very file given that
name: another's, put there since or found there, is not it. LOOKED-AT is the stamp FROM had
then; when the names could not be held, the file moved must be that one, or FROM be so
still after a copy. The entry stays when FROM is in the list itself, as the name a file
has between two renames is, and that of a directory, in which another may put what it
finds the entry to stand for."
  (let* ((kept (and own (outside-table))) (place (and kept (place-kept-from-outside to))))
    (when (and kept (gethash place kept) (tuatara.io:same-content-p own after)
               (not (eq :directory (tuatara.io:stamp-kind after)))
               (or (remote-name-p from)
                   (not (call-with-each-above (place-kept-from-outside from)
                                              (lambda (above rest)
                                                (declare (ignore rest))
                                                (kept-from-outside-p above kept)))))
               (or (outside-names-holding names)
                   (and (or (tuatara.io:same-content-p looked-at after)
                            (let ((now (tuatara.io:path-stamp from :follow nil :failure nil)))
                              (and now (tuatara.io:same-state-p looked-at now))))
                        (let ((places (places-remembered-for (list (cons from to)))))
                          (remember-from-outside places :made t)
                          (not (member place places :test #'string=))))))
      (let* ((noted (noted-outside-place place nil)) (now (and noted (outside-place-before noted))))
        (when (and now (tuatara.io:same-state-p after now))
          (push noted (outside-names-own names)))))))

(defun call-keeping-untrusted (from to function &key (origin nil origin-p))
  "Call FUNCTION, which makes TO, a file or directory, from FROM, and return what it
returns, keeping TO untrusted. FUNCTION is given a function to call just before TO
has its name, and again for another name when that one was taken, with what is
renamed or linked to TO (NIL when TO is made in its place) and with TO, when TO was
not known before; and, when what was read is found only now to be from outside,
with the file it is, taken for ORIGIN from then on. That marks what is to be TO as
come from outside when ORIGIN, the untrusted file or directory it is made from, or
NIL (as standard what the ORIGIN-OF of the CALL-WITH-OUTSIDE-NAMES says of FROM), or
remembers TO, and remembers at TO what is remembered of what FROM holds (*FROM-OUTSIDE*), on the disk. FROM is looked
at again then, no other operation putting anything from outside there until FUNCTION
is over (LAST-LOOK). What was done is undone when TO was not made, or what is there
was there before, and what is remembered of TO when a file of your own took its place
\(SETTLE-OUTSIDE-PLACES). Many made one after another go in a CALL-WITH-OUTSIDE-NAMES."
  (call-with-outside-names
   (list (cons from to))
   (lambda ()
     (call-holding-outside-names
      *outside-names*
      (lambda (hold)
        (let* ((names *outside-names*) (named nil)
               (looked-at (and (not origin-p) (not (remote-name-p from))
                               (tuatara.io:path-stamp from :follow nil :failure nil)))
               (origin (if origin-p origin (funcall (outside-names-origin-of names) from)))
               (evidence (and origin (not (remote-name-p origin)) (evidence-path-p origin :follow t)
                              (tuatara.io:path-stamp origin :follow nil)))
               (marked nil) (carried nil) (own nil) (before nil) (done nil))
          (labels ((there () (and to (not (remote-name-p to)) (tuatara.io:path-stamp to :follow nil :failure nil)))
                   (remember (now)
                     (when origin
                       (let ((own (and now (tuatara.io:path-xattr-p now *origin-mark*))))
                         (setf carried (and now (or own (write-origin-mark now origin))))
                         (when (and carried (not own)) (setf marked now))))
                     ;; most often nothing is remembered, and nothing need be
                     (when (or (and origin (not carried)) (outside-table))
                       (remember-outside-names names from to
                                               (and origin (not carried) (place-kept-from-outside to)))
                       (note-made names to t)))
                   (naming (now name &optional outside)
                     (setf to name named t)
                     (when outside (setf origin outside))
                     (unless (remote-name-p to)
                       (let ((now (and now (string-right-trim "/" now))))
                         (remember now)
                         ;; what carries the mark is untrusted with all it holds; and the lock is not held for what is
                         ;; long in the making, which is not renamed
                         (setf (values origin own)
                               (if (and now (not carried))
                                   (last-look names from to origin looked-at hold now)
                                   (values origin nil)))
                         (setf (gethash to (outside-names-given names)) t))))
                   (carries-mark-p (after)
                     (cond ((or carried (null origin)) carried)
                           ((null named) (mark-from-outside to origin))
                           ((and evidence (tuatara.io:same-stamped-file-p evidence after)) nil)
                           (t (write-origin-mark (string-right-trim "/" to) origin)))))
            (setf before (there))
            (unwind-protect (multiple-value-prog1 (funcall function #'naming) (setf done t))
              (let ((after (there)))
                (cond
                  ;; what was at TO before and is still there was not made from FROM
                  ((and after (or done (null before) (not (tuatara.io:same-stamped-file-p before after))))
                   (when origin (sb-ext:atomic-incf (car *marks-made*)))
                   (let ((carries (carries-mark-p after)))
                     (when (plusp (hash-table-count (outside-names-needed names)))
                       (note-made names to (not carries))))
                   ;; not done, what stands there is another's, also where a drive tells no two files apart
                   (when done (note-own-file names from to looked-at after own)))
                  (t (when (and named (not (remote-name-p to)) (plusp (hash-table-count (outside-names-made names))))
                       (note-made names to nil))
                     (when marked
                       (ignoring-errors-reported ("taking the mark off ~a" marked)
                         (tuatara.io:remove-path-xattr marked *origin-mark*))))))))))))))

(defun call-with-source-open (path function)
  "Open the file at PATH, call FUNCTION with a name to read what was opened by, and
return what it returns. By that name it is the same file every time, though another
is put at PATH or it is moved or deleted meanwhile; where the system has no such
names (/proc) it is PATH itself. FUNCTION is given PATH as a second argument when
the file opened is untrusted, by PATH, by where it really is or by the mark it
carries, or when it has no name any more to tell by; else NIL. Its third argument is a
function giving PATH when what is open is untrusted by then, as when it was
written over in place, else NIL. An error reading it names PATH."
  (tuatara.io:call-with-file
   path
   (lambda (fd path size)
     (declare (ignore size))
     (let* ((name (format nil "/proc/self/fd/~d" fd))
            (stamp (tuatara.io:path-stamp name :failure nil))
            (held (and stamp (tuatara.io:same-stamped-file-p stamp (tuatara.io:fd-stamp fd path))))
            (real (tuatara.io:fd-real-path fd)))
       (flet ((outside-p (real)
                (or (tuatara.io:fd-xattr-value fd *origin-mark*) (and real (untrusted-path-p real)))))
         (handler-bind ((tuatara.io:file-system-error
                          (lambda (e)
                            (when (equal name (tuatara.io:file-system-error-path e))
                              (error 'tuatara.io:file-system-error
                                     :operation (tuatara.io:file-system-error-operation e) :path path
                                     :reason (tuatara.io:file-system-error-reason e)
                                     :errno (tuatara.io:file-system-error-errno e))))))
           (funcall function (if held name path)
                    (and (or (untrusted-path-p path) (outside-p real) (and held (null real))) path)
                    (lambda () (and (outside-p (tuatara.io:fd-real-path fd)) path)))))))
   :operation "read"))

(defun call-making-own (to function)
  "Call FUNCTION, which makes the file TO of nothing from outside, and return what it
returns. FUNCTION is given a function to call just before TO has its name, as
CALL-KEEPING-UNTRUSTED gives one. What *FROM-OUTSIDE* has for a file that stood
there before is taken out, when what stands there after is the very file made
\(SETTLE-OUTSIDE-PLACES)."
  (let ((made nil))
    (multiple-value-prog1
        (funcall function (lambda (now name)
                            (declare (ignore name))
                            (setf made (tuatara.io:path-stamp now :follow nil :failure nil))))
      (let ((kept (and made (outside-table))) (place (place-kept-from-outside to)))
        (when (and kept (gethash place kept))
          (let* ((noted (noted-outside-place place nil)) (there (and noted (outside-place-before noted))))
            (when (and there (tuatara.io:same-content-p made there))
              (settle-outside-places (list noted)))))))))

(defmacro keeping-untrusted ((from to &optional (naming (gensym "NAMING") naming-p)) &body body)
  "Run BODY, which makes TO, a file or directory, from FROM, by a copy, a move
or another way; when FROM was untrusted before it ran (SOURCE-UNTRUSTED-P), TO
is marked as come from outside (MARK-FROM-OUTSIDE), and what is remembered as come
from outside in FROM is remembered in TO, before TO is there, so that nothing that
goes wrong meanwhile leaves it trusted (CALL-KEEPING-UNTRUSTED). It stays so when
BODY failed but TO is there and not what was there before. When FROM was evidence
and TO is the same file (a hard link, a move within one drive), nothing is written
on it: it is remembered instead. NAMING, when given, is a variable bound to the
function BODY gives what names TO (TUATARA.IO:MOVE-PATH, COPY-PATH-TREE), or calls
itself, just before; without it TO is remembered until BODY is over. BODY's values."
  (let ((to-name (gensym "TO")))
    `(let ((,to-name ,to))
       (call-keeping-untrusted ,from ,to-name
                               (lambda (,naming)
                                 ,@(unless naming-p `((funcall ,naming nil ,to-name)))
                                 ,@body)))))

(defun trash-path-untrusted (path)
  "Put PATH in the trash (TUATARA.IO:TRASH-PATH), untrusted there when it or what it
holds is so here. Where it went, under a name of which nothing is remembered
\(TRASH-NAME-FREE-P)."
  (call-keeping-untrusted path nil
                          (lambda (naming)
                            (tuatara.io:trash-path path :naming naming :usable #'trash-name-free-p))))

(defun from-outside-renamed (pairs)
  "Keep what is remembered as come from outside (*FROM-OUTSIDE*) untrusted where
PAIRS, each (FROM . TO) of native names, renamed it or a directory it is in. The
place it had stays remembered too."
  (remember-from-outside (places-remembered-for pairs)))

(pushnew 'from-outside-renamed *files-renamed-functions*)

(defun untrusted-reason (path &optional stamp)
  "Why the file or directory at PATH came from outside and is not trusted, a
phrase, or NIL when it is trusted: it is or may be evidence (EVIDENCE-REASON,
links followed), or has another name that may be, told by its STAMP, which is
looked at when not given; it is in one of *UNTRUSTED-DIRECTORIES*
\(UNTRUSTED-DIRECTORY-OF), in the cache's copies of outside files
\(UNTRUSTED-CACHE-P), in what a copy or an unpacking cut short left
\(UNFINISHED-PLACE), or it or a directory holding it is marked as come from
outside (ORIGIN-MARKED-PLACE). When *UNTRUSTED-DIRECTORIES* cannot be read,
every file is untrusted, and the reason says so. The kind of reason is a
second value (TUATARA.IO:SAFE-VISIT-KIND): EVIDENCE-REASON's for evidence,
else :UNTRUSTED."
  (let* ((path (or (ignoring-errors-reported ("expanding ~a" path) (tuatara.io:native (tuatara.io:expand-path path)))
                   path))
         (directory nil)
         (marked nil)
         (how nil)
         (local (not (remote-name-p path)))
         (kind :untrusted)
         (words
           ;; evidence first: what follows reads the links on the way, which would change their access times
           (cond ((multiple-value-bind (words evidence) (evidence-reason path stamp local)
                    (and words (setf kind evidence) words)))
                 ((eq (setf directory (untrusted-directory-of path)) t) "*untrusted-directories* could not be read")
                 (directory (format nil "it is in ~a (*untrusted-directories*)" directory))
                 ((and local (untrusted-cache-p path)) "it is a copy of a file from outside, in Tuatara's cache")
                 ((and local (setf directory (unfinished-place path)))
                  (format nil "~:[it is in ~a,~;it is~*~] what a copy or an unpacking cut short left"
                          (string= directory (string-right-trim "/" path)) directory))
                 ((and local (progn (setf (values marked how) (origin-marked-place path)) marked))
                  (let ((words
                          (if (eq how :kept)
                              "kept as come from outside (made from an untrusted file where no mark could be written)"
                              "marked as come from outside (user.xdg.origin.url)")))
                    (if (string= (string-right-trim "/" path) marked)
                        (format nil "it is ~a" words)
                        (format nil "~a, holding it, is ~a" marked words)))))))
    (values words (and words kind))))

(defun untrusted-path-p (path)
  "True when the file or directory at PATH came from outside and is not
trusted (UNTRUSTED-REASON gives why). What opens safely, what the desktop's
programs get a copy of, where a note's export takes files from and which
projects run their own programs are all told by it alone."
  (and (untrusted-reason path) t))

(defun read-here-reason (path &optional buffer)
  "Why Tuatara may not read the file at PATH with its own readers in the
editor, outside the sandbox (a zip's or an XML reader, a package's reader of
mail, the pictures inside a picture), a phrase, or NIL when it may: it is
being visited safely or shown as a file from outside (*VISITING-SAFELY*),
BUFFER, the list or view it is read from, is opened safely (SAFE-VISIT-P), it
came from outside (UNTRUSTED-REASON), or it is or may be evidence
\(MAY-BE-EVIDENCE-P)."
  (cond (*visiting-safely* "it is being visited safely")
        ((and buffer (tuatara.io:safe-visit-p buffer))
         (format nil "~a is opened safely" (tuatara.buffer:buffer-name buffer)))
        ((untrusted-reason path))
        ((may-be-evidence-p path) "it is or may be evidence (*evidence-directories*)")))

(defun read-here-p (path &optional buffer)
  "True when Tuatara may read the file at PATH with its own readers in the
editor, outside the sandbox (READ-HERE-REASON gives why not): not while it is
visited safely, nor when BUFFER, the list or view it is read from, is opened
safely, it came from outside or it is or may be evidence."
  (not (read-here-reason path buffer)))

(defun mode-for-shown-text (path octets)
  "The major mode for OCTETS, the text of the file at PATH, shown in a buffer
that is not the file's own (an older version of it, its preview): the mode
its name and first line call for (MODE-FOR-OCTETS), but plain text when the
file opens safely (VISIT-SAFELY-REASON), as it would in a buffer of its own."
  (if (visit-safely-reason (tuatara.io:native path))
      'fundamental-mode
      (mode-for-octets path octets)))

;;; Projects

(defvar *trusted-kept* 500
  "How many projects trusted when asked are remembered, and how many looked
at only.")

(define-state-list *trusted* "trusted" 'parse-absolute-path-line 'escape-path '*trusted-kept* :trust t
  :line-key 'parse-absolute-path-line :formerly "lsp-trusted")

(define-state-list *look-only* "look-only" 'parse-absolute-path-line 'escape-path '*trusted-kept*
  :header (format nil "# Projects looked at only, never trusted to run their own programs: git~%~
                       # reads them and runs nothing they name. One directory a line, where it~%~
                       # really is (\\\\, \\n and \\r stand for \\, a newline and a return).~%")
  ;; not a list of trust: a later line naming a directory, whatever fields follow, is read, and keeps it looked at only
  :line-key 'parse-absolute-path-line)

(defvar *trust-changed-functions* '()
  "Functions of a project's directory, called when whether it is trusted, or
looked at only, is answered anew (\\[trust-project]): what shows it says so
again.")

(defun real-directory (path)
  "Where the directory PATH really is, every link followed and . and .. taken out,
ending in /; NIL when it is not there."
  (let ((real (ignoring-errors-reported ("finding where ~a is" path)
                (tuatara.io:real-path (tuatara.io:native (tuatara.io:expand-path path))))))
    (and real (tuatara.io:slash-ended real))))

(defun project-trusted-p (root &key anew)
  "True when the project at ROOT may run its own programs. That holds when it,
where it really is, is trusted (UNTRUSTED-PATH-P: in no evidence directory and
none of *UNTRUSTED-DIRECTORIES*, and neither it nor a directory holding it nor a
thing at its top marked as come from outside), or was trusted when asked (kept
by where it really was then). It never holds for one that is, is in or holds an
evidence directory (DIRECTORY-HOLDS-EVIDENCE-P), whose programs could write
there, nor for one within a directory answered look only (PROJECT-LOOK-ONLY-P).
The answer that runs less wins. With ANEW, as when one of its programs is about
to start, whether it holds an evidence directory is asked as the tree stands now
\(DIRECTORY-HOLDS-EVIDENCE-P). While the project is still being looked through
for evidence directories it is not trusted, with :PENDING as a second value: the
answer is to be asked again."
  (let ((real (real-directory root)))
    (and real
         (or (member real (state-list-entries *trusted*) :test #'equal)
             (not (or (untrusted-path-p real) (origin-marked-entry real))))
         (not (real-directory-look-only-p real))
         ;; asked only of a project trusted, and told from the setting, not by reading the project
         (not (evidence-path-p real))
         (multiple-value-bind (holds looking) (directory-holds-evidence-p real :anew anew)
           (if looking (values nil :pending) (not holds))))))

(defun trusted-project-key (file)
  "What an answer of BUFFER-IN-TRUSTED-PROJECT-P about FILE depends on, as it
stands now: a vector of FILE, the generations of the projects trusted and of
those looked at only (STATE-LIST-GENERATION), *UNTRUSTED-DIRECTORIES*, the
generation of *EVIDENCE-DIRECTORIES*, the download directory as last read and
how many marks of files come from outside were made (*MARKS-MADE*)."
  (vector file (state-list-generation *trusted*) (state-list-generation *look-only*) *untrusted-directories*
          (evidence-generation) (tuatara.io:download-directory) (car *marks-made*)))

(defun trusted-project-key-current-p (key file)
  "True when KEY, made by TRUSTED-PROJECT-KEY, is what it would be now for
FILE, which allocates nothing."
  (and (equal (svref key 0) file)
       (eql (svref key 1) (state-list-generation *trusted*))
       (eql (svref key 2) (state-list-generation *look-only*))
       (equal (svref key 3) *untrusted-directories*)
       (eql (svref key 4) (evidence-generation))
       (eq (svref key 5) (tuatara.io:known-download-directory))
       (eql (svref key 6) (car *marks-made*))))

(defun buffer-in-trusted-project-p (buffer)
  "True when BUFFER visits a file of a project you trust (PROJECT-TRUSTED-P):
its text is then parsed by the program shared by such files, not one of its
own. Looked up again only when the file, the projects trusted or looked at
only when asked, *UNTRUSTED-DIRECTORIES* or *EVIDENCE-DIRECTORIES* change, a
file is marked as come from outside, or
while the project is still being looked through for evidence directories."
  (let* ((file (tuatara.buffer:buffer-file buffer))
         (seen (and file (tuatara.buffer:buffer-local buffer :trusted-project-seen))))
    (cond ((null file) nil)
          ((and seen (trusted-project-key-current-p (car seen) file)) (cdr seen))
          (t
           ;; where the file really is, every link followed: a link in a trusted
           ;; project to a file elsewhere lends it no trust
           (let* ((real (ignoring-errors-reported ("finding where ~a is" file)
                          (tuatara.io:real-path (tuatara.io:native (tuatara.io:expand-path file)))))
                  (root (and real (project-root (tuatara.io:parent-path real)))))
             (multiple-value-bind (answer pending) (and root (project-trusted-p root))
               (unless pending
                 (setf (tuatara.buffer:buffer-local buffer :trusted-project-seen)
                       (cons (trusted-project-key file) (and answer t))))
               (and answer t)))))))

(defmethod tuatara.syntax:host-trusted-text-p ((host defaults-host) buffer)
  "True when BUFFER visits a file of a project you trust (BUFFER-IN-TRUSTED-PROJECT-P),
or a copy of a file on a trusted server (\\[server-manager])."
  (or (buffer-in-trusted-project-p buffer) (remote-text-trusted-p buffer)))

(defun project-look-only-p (root)
  "True when the project at ROOT, where it really is, is or is within a
directory answered look only: git reads it and runs nothing of it, and
nothing else of it runs, whatever trusts it or a directory holding it."
  (let ((real (real-directory root)))
    (and real (real-directory-look-only-p real))))

(defun real-directory-look-only-p (real)
  "True when REAL, a directory where it really is, is or is within a directory
answered look only."
  (and (some (lambda (directory) (tuatara.io:path-within-p real directory))
             (state-list-entries *look-only*))
       t))

(defun project-evidence-words (root &key anew)
  "Why the project at ROOT can never be trusted, a phrase, or NIL: it is in
an evidence directory (EVIDENCE-MARK), or is or holds one
\(DIRECTORY-HOLDS-EVIDENCE-P, asked as the tree stands now with ANEW), whose
programs could write there. :PENDING as a second value while it is still being
looked through for one."
  (let ((mark (evidence-mark root)))
    (if mark
        (place-mark-words mark)
        (multiple-value-bind (words looking) (directory-holds-evidence-p root :anew anew)
          (values words (and looking :pending))))))

(defun project-look-only-reason (root)
  "Why the project at ROOT is only looked at, never run, a phrase; NIL when
it is trusted, or not yet answered. It is, is in or holds an evidence directory
\(PROJECT-EVIDENCE-WORDS), which no trust lifts; or it was answered look
only (PROJECT-LOOK-ONLY-P). :PENDING as a second value while it is still
being looked through for evidence directories: the answer is to be asked again."
  (multiple-value-bind (words pending) (project-evidence-words root)
    (cond (words (values words pending))
          ((project-look-only-p root) "it is not trusted")
          (t (values nil pending)))))

(defun trust-question (real)
  "The question asked of the project at REAL, the same words whatever asks, as
two values: the short prompt it is answered at, and its choices as
READ-KEY-CHOICE takes them, each key's words shown beside it. They say all a
yes allows, what look only does, and that no leaves it to be asked again."
  (values (format nil "Trust ~a?" (abbreviated-path real))
          (list (cons "y" (format nil "its language servers start by themselves and run its code, git runs the ~
                                       programs it names (hooks, filters), and its build commands run (M-x compile)."))
                '("l" . "look only; git reads it, and nothing of it runs.")
                '("n" . "not now; you are asked again next time."))))

(defun forget-project-trust (root)
  "Forget what was answered of the project at ROOT, trusted or looked at only,
so that it is asked about again, and tell those who keep answers of it
\(*TRUST-CHANGED-FUNCTIONS*): its language servers, git and M-x compile run
nothing of it until it is trusted again. A project outside the untrusted
directories (UNTRUSTED-PATH-P) stays trusted."
  (let ((real (or (real-directory root) root)))
    (state-list-drop *trusted* (list real))
    (state-list-drop *look-only* (list real))
    (run-hook *trust-changed-functions* root)))

(defun ask-project-trust (root &key again anew)
  "Whether the project at ROOT may run its own programs: :TRUSTED,
:LOOK-ONLY, or NIL when not, and as a second value why it can never be
trusted when it is evidence (PROJECT-EVIDENCE-WORDS). It is either trusted
already, answered look only already, or asked now (with AGAIN, asked whatever
was answered before). The keys are these: y, then yes typed (trusting cannot
be taken back once its programs ran), trusts it, unless a directory holding
it is looked at only. l keeps it to looking only, each remembered. n leaves
it to be asked again, and with AGAIN forgets what was answered
\(FORGET-PROJECT-TRUST). The question (TRUST-QUESTION) says all a yes allows,
whatever asks it, and only a key pressed once it is shown answers it. A
project that is, is in or holds an evidence directory, or is within a
directory answered look only, is looked at only, never asked of (asked again
with AGAIN, it stays so). With ANEW, whether it holds an evidence directory is
asked as the tree stands now."
  (let ((real (real-directory root))
        (evidence (project-evidence-words root :anew anew)))
    (cond (evidence (values :look-only evidence))
          ((and (not again) (project-trusted-p root)) :trusted)
          ((and (not again) (project-look-only-p root)) :look-only)
          ((null real) nil)
          (t (case (multiple-value-bind (prompt choices) (trust-question real)
                     (char (read-key-choice prompt choices :fresh t :fold-case t) 0))
               (#\y (when (yes-or-no-p* (format nil "Trust ~a to run its own programs?" (abbreviated-path real)))
                      (state-list-drop *look-only* (list real))
                      (state-list-put *trusted* (list real))
                      (if (project-look-only-p real) :look-only :trusted)))
               (#\l (state-list-drop *trusted* (list real))
                (state-list-put *look-only* (list real))
                :look-only)
               (t (when again (forget-project-trust real))
                  nil))))))

(defun trusted-when-asked-p (root)
  "True when the project at ROOT may run its own programs, about to start one:
trusted already, or asked now and trusted (ASK-PROJECT-TRUST), its tree asked
as it stands now for evidence directories; why not is said when it is
evidence."
  (multiple-value-bind (answer evidence) (ask-project-trust root :anew t)
    (when evidence
      (message "~a is not trusted: ~a" (abbreviated-path root) evidence))
    (eq answer :trusted)))

(define-command trust-project (:cursors :once)
  "Ask again whether you trust the project of the current buffer (the git
repository its file or directory is in, else its project, or the repository a
git buffer shows), whatever was answered before. The key y trusts it to run
its own programs (its language servers, the programs git runs for it, its
build commands). The key l keeps it to looking only, git reading it and
running nothing of it. The key n forgets the answer, to be asked again. A
project in or holding an evidence directory cannot be trusted, and a project
outside the untrusted directories (*UNTRUSTED-DIRECTORIES*) stays trusted unless
answered l."
  (let* ((buffer (current-buffer))
         (root (or (tuatara.buffer:buffer-local buffer :git-top)
                   (let ((directory (buffer-directory buffer)))
                     (and directory (or (ignoring-errors-reported ("finding the repository of ~a" directory)
                                          (tuatara.git:repository-top directory))
                                         (project-root directory) directory))))))
    (if (null root)
        (message "~a is in no project" (tuatara.buffer:buffer-name buffer))
        (multiple-value-bind (answer evidence) (ask-project-trust root :again t)
          ;; an answer forgotten has told them already
          (when answer (run-hook *trust-changed-functions* root))
          ;; what stands now, whichever answer was given: a yes not confirmed keeps the answer before
          (let ((real (real-directory root)))
            (message "~a ~a" (abbreviated-path root)
                     (cond (evidence (format nil "cannot be trusted: ~a" evidence))
                           ((and (project-look-only-p root)
                                 (not (member real (state-list-entries *look-only*) :test #'equal)))
                            "is looked at only all the same: a directory holding it is")
                           ((project-look-only-p root) "is looked at only")
                           ((member real (state-list-entries *trusted*) :test #'equal) "is trusted")
                           ((project-trusted-p root) "is trusted all the same: it is outside *untrusted-directories*")
                           (t "will be asked about again"))))))))
