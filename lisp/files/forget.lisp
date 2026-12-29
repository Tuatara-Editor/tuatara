;;;; lisp/files/forget.lisp --- The commands that empty what Tuatara and its packages keep, after asking.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Each forget- command empties one kind of thing kept between sessions:
;;;; places and the session, answers of trust, recent files, auto-saved
;;;; changes, bookmarks, the cache. What there is of it is looked at in the
;;;; background, shown beside one question with its size, and deleted in the
;;;; background after a yes. What is in use stays. A package gets its command
;;;; the same way by naming its state journals and its directories of the cache
;;;; (FORGET-KEPT-FILES). Your configuration, the patterns you named, the
;;;; scratch texts, the packages, and what keeps a file or project from being
;;;; trusted (the record of files from outside, the projects looked at only) are
;;;; never touched.

(in-package #:tuatara.defaults)

(define-record (kept-thing (:constructor make-kept-thing (section name octets &key count stays pinned forget journals))
                           (:copier nil) (:predicate nil))
  "One thing kept that a forget- command deletes: a list, a copy, an entry of
the cache or the journals of one file."
  (section nil
           :documentation "What KEPT-THING is shown under in the question's details: a key of *KEPT-SECTIONS*, or
the words themselves.")
  (name nil :documentation "What the question's details call KEPT-THING.")
  (octets 0 :documentation "How many octets KEPT-THING takes on the disk.")
  (count nil :documentation "How many entries KEPT-THING, a list, has; NIL for anything else.")
  (stays nil
         :documentation "Why KEPT-THING stays: :IN-USE, :UNREADABLE (a list whose file cannot be read) or :UNKNOWN (a
directory not known as Tuatara's); NIL when it goes.")
  (pinned nil :documentation "True when KEPT-THING is an entry of the cache you pinned.")
  (forget nil
          :documentation "The function deleting KEPT-THING, called on a thread of its own: true when it is gone, or
words to say of it then. NIL when it has JOURNALS.")
  (journals '()
            :documentation "The state journals of KEPT-THING, native names, deleted in this order, none after one
that could not be."))

;;; What core keeps

(defparameter *kept-sections*
  '((:places "Places and the session"
     ("places" . "places in files") ("pdf-places" . "pages shown of PDFs")
     ("chosen-paths" . "files and directories chosen"))
    ;; the projects looked at only are left out: one outside *untrusted-directories* would be trusted, unasked,
    ;; with its answer gone (project-trusted-p). So are the sums of the grammars added: without its sum, one
    ;; *grammars-on* names would be taken as it is now, however changed (user-grammar-allowed-p)
    (:trust "Answers of trust"
     ("trusted" . "projects trusted") ("package-trust" . "signers of packages") ("ssh-servers" . "servers trusted")
     ("grammars" . "grammars turned on or off"))
    (:recent "Recent files" ("recent-files" . "files visited lately"))
    (:bookmarks "Bookmarks" ("bookmarks" . "bookmarks"))
    (:auto-saves "Auto-saved changes"))
  "What core keeps between sessions besides the cache, a section each: (KEY TITLE
. LISTS), TITLE what the question's details show it under, LISTS its lists, each
\(FILE . WORDS), FILE its file's name in the state directory.")

(defun kept-section-title (section)
  "The words SECTION, a KEPT-THING's, is shown under: those *KEPT-SECTIONS* gives
its key, or itself."
  (if (keywordp section) (second (assoc section *kept-sections*)) section))

(defun kept-file-octets (path)
  "How many octets the file at PATH takes, 0 when it is not there."
  (let ((stamp (tuatara.io:path-stamp path :failure nil)))
    (if stamp (tuatara.io:stamp-size stamp) 0)))

(defun kept-lists (section)
  "The lists of SECTION, a key of *KEPT-SECTIONS*, as KEPT-THINGs, those holding
nothing left out. One whose file cannot be read stays. Reads the lists: for a
thread of its own."
  (loop for (file . words) in (cddr (assoc section *kept-sections*))
        for list = (find file *state-lists* :key #'state-list-name :test #'string=)
        for path = (state-list-path list)
        for contents = (read-state-contents list path)
        for count = (max (length (state-list-entries list))
                         (if contents
                             (+ (length (state-contents-entries contents)) (length (state-contents-unread contents)))
                             0))
        when (or (plusp count) (null contents))
          collect (let ((list list) (path path))
                    (make-kept-thing section words (kept-file-octets path)
                                     :count count :stays (and (null contents) :unreadable)
                                     :forget (lambda () (state-list-clear list path))))))

(defun kept-sessions ()
  "The sessions kept (*KEEP-SESSION*), yours and each daemon's, as KEPT-THINGs.
One whose file is a link has the link taken away, and says where the file it
leads to is kept: that may be a file of your own."
  (let ((directory (tuatara.io:native (tuatara.io:state-directory))))
    (loop for (name kind nil own) in (tuatara.io:directory-entries directory)
          for path = (tuatara.io:path-join directory name)
          for octets = (kept-file-octets path)
          when (and (eq kind :regular)
                    (or (string= name "session")
                        (and (uiop:string-prefix-p "session-daemon-" name) (not (uiop:string-suffix-p name ".lock")))))
            collect (let ((path path) (link-p (eq own :symlink)))
                      (make-kept-thing :places (format nil "the windows and files of ~a" name) octets
                                       :forget (lambda ()
                                                 (let ((target (and link-p (tuatara.io:real-path path))))
                                                   (tuatara.io:remove-file-if-there path)
                                                   (if target
                                                       (format nil "~a was a link: the file it led to is kept, ~a"
                                                               name (abbreviated-path target))
                                                       t))))))))

(defun auto-saves-in-use ()
  "The auto-saved copies of the changes not saved in this session's buffers, native
names, the text on its way to another machine among them (TEXT-ONLY-HERE-P): of each
the one it wrote (OWN-COPY), or, with none written yet, the first of its file."
  (loop for buffer in (copy-list tuatara.buffer:*buffers*)
        for file = (or (tuatara.buffer:buffer-local buffer 'auto-save-file) (buffer-visited-name buffer))
        when (and file (text-only-here-p buffer))
          collect (let ((own (own-copy buffer)))
                    (if own (written-copy-path own) (auto-save-path file)))))

(defun kept-auto-saves ()
  "The auto-saved copies of changes, as KEPT-THINGs: those of this session's
buffers with changes not saved are in use, asked again as each is deleted, and
one written again since it was looked at stays."
  (let ((mine (auto-saves-in-use)))
    (loop for copy in (auto-save-copies)
          collect (let* ((path (getf copy :copy))
                         (stamp (tuatara.io:path-stamp path :failure nil))
                         (time (and stamp (tuatara.io:stamp-mtime stamp))))
                    (make-kept-thing
                     :auto-saves (abbreviated-path (getf copy :file)) (getf copy :size)
                     :stays (and (member path mine :test #'string=) :in-use)
                     :forget (lambda ()
                               (let ((now (tuatara.io:path-stamp path :failure nil)))
                                 (cond ((null now) t)
                                       ((member path (auto-saves-in-use) :test #'string=) nil)
                                       ((eql time (tuatara.io:stamp-mtime now))
                                        (prog1 (delete-copy-not-in-use path)
                                          (defer-action (lambda () (forget-copy-written path)))))))))))))

(defun delete-copy-not-in-use (path)
  "Delete the auto-saved copy at PATH as DELETE-AUTO-SAVE-FILES does, unless by
then it is that of changes not saved in this session (AUTO-SAVES-IN-USE), never
while it is being written; true when it is gone."
  (sb-thread:with-mutex ((kept-copy-lock (kept-copy path)))
    (and (not (member path (auto-saves-in-use) :test #'string=)) (delete-auto-save-files path))))

(defun known-cache-tops ()
  "What tells whether a directory of the cache directory, a name ending in /, is
Tuatara's, for what is in it kept as ENTRY, or as no entry: a function of the
name and ENTRY. In the standard cache directory each is. One *CACHE-DIRECTORY*
names may hold other things of yours: there only one noted as Tuatara made it
\(CACHE-TOPS-MADE), and the entries themselves of a kind of entry
\(DEFINE-CACHE-KIND), which are kept by name."
  (if (cache-directory-chosen-p)
      (let ((made (cache-tops-made)))
        (lambda (top entry)
          (and (or (and entry (cache-kind-of-directory top)) (member top made :test #'string=)) t)))
      (constantly t)))

(defun running-now ()
  "A function of none giving RUNNING-PRIVATE-DIRECTORIES, read again only when
last read more than a second ago, for asking of each of many entries."
  (let ((read nil) (directories '()))
    (lambda ()
      (let ((now (get-internal-real-time)))
        (when (or (null read) (> (- now read) internal-time-units-per-second))
          (setf directories (running-private-directories)
                read now))
        directories))))

(defun of-running-session-p (path running)
  "True when PATH, of the cache, is one of RUNNING, the private directories of
sessions still running (RUNNING-PRIVATE-DIRECTORIES), or holds one."
  (some (lambda (directory) (tuatara.io:path-within-p directory path)) running))

(defun kept-cache (&optional tops)
  "What the cache holds (CACHE-LISTING), as KEPT-THINGs; with TOPS, names of
directories of the cache ending in /, what those hold alone. What a session
still running made for its work stays, and a directory not known as Tuatara's
\(KNOWN-CACHE-TOPS) is one thing that stays; so does all in a directory that is
another by the time it is to be deleted (DIRECTORY-IDENTITY), or, in the one
*CACHE-DIRECTORY* names, that cannot be told from another. The logs and the
compiled packages are left out, as \\[cache-manager] leaves them out."
  (let* ((root (cache-root)) (start (length root)) (running (running-now)) (known-p (known-cache-tops))
         (chosen (cache-directory-chosen-p)) (unknown '()))
    (append
     (loop for (title . items) in (cache-listing)
           append (loop for item in items
                        for path = (getf item :path)
                        for top = (subseq path start (1+ (position #\/ path :start start)))
                        for wanted = (or (null tops) (member top tops :test #'string=))
                        for place = (concatenate 'string root top)
                        for identity = (and wanted (directory-identity place))
                        when (and wanted (funcall known-p top (getf item :entry)))
                          collect (let ((path path) (place place) (identity identity))
                                    (make-kept-thing
                                     (format nil "Cache: ~a" title) (getf item :name) (or (getf item :size) 0)
                                     :stays (and (or (getf item :in-use) (of-running-session-p path (funcall running)))
                                                 :in-use)
                                     :pinned (null (getf item :clears))
                                     :forget (lambda ()
                                               (and (not (of-running-session-p path (funcall running)))
                                                    (or identity (not chosen))
                                                    (equal identity (directory-identity place))
                                                    (values (clear-cache-path path))))))
                        else when wanted
                          do (pushnew top unknown :test #'string=)))
     (mapcar (lambda (top) (make-kept-thing "Cache" top 0 :stays :unknown)) (nreverse unknown)))))

;;; Asking, and deleting

(defun staying-words (things)
  "The lines saying which of THINGS, KEPT-THINGs, stay and why; empty when none does."
  (flet ((named (why)
           (mapcar (lambda (thing) (tuatara.text:one-line (kept-thing-name thing)))
                   (remove-if-not (lambda (stays) (eq stays why)) things :key #'kept-thing-stays))))
    (let ((busy (length (named :in-use))) (unreadable (named :unreadable)) (unknown (named :unknown)))
      (format nil "~@[~:d in use ~:*~[~;stays~:;stay~].~%~]~@[Stays, as its file cannot be read: ~{~a~^, ~}.~%~]~
                   ~@[Stays, as Tuatara may not have made it: ~{~a~^, ~}.~%~]"
              (and (plusp busy) busy) unreadable unknown))))

(defun kept-things-details (things)
  "The lines shown beside the question whether to forget THINGS: for each
section its size and the names of its first things, then what stays and why,
how many were pinned, what deleting auto-saved changes may lose, and that it
cannot be undone.
Complexity: O(THINGS x sections)."
  (let* ((free (remove-if #'kept-thing-stays things))
         (pinned (count-if #'kept-thing-pinned free))
         (sections (remove-duplicates (mapcar #'kept-thing-section free) :test #'equal :from-end t))
         (most (if (rest sections) 6 20)))
    (details-lines
     (with-output-to-string (out)
       (dolist (section sections)
         (let ((in (remove-if-not (lambda (in) (equal in section)) free :key #'kept-thing-section)))
           (format out "~a, ~a~%~a~%~%" (kept-section-title section)
                   (tuatara.text:octets-words (reduce #'+ in :key #'kept-thing-octets))
                   (names-shown in :most most
                                   :name-of (lambda (thing)
                                              (format nil "  ~a~@[: ~:d~]"
                                                      (tuatara.text:one-line (kept-thing-name thing))
                                                      (kept-thing-count thing)))))))
       (write-string (staying-words things) out)
       (when (plusp pinned) (format out "~:d you pinned ~:*~[~;goes~:;go~] too.~%" pinned))
       (write-string "Your own files are not touched." out))
     (and (member :auto-saves sections)
          '(("The copies may be all there is of changes not saved: after a crash, or in another Tuatara now open."
             . :warning)
            "Save there first."))
     '(("This cannot be undone." . :warning)))))

(defun forget-things (things then)
  "Delete THINGS, KEPT-THINGs, in the background: their files on one thread, the
state journals one thing after another as jobs (FORGET-STATE-JOURNAL). THEN is
called on the editor's thread once all are done with, with how many are gone,
how many are not, those not reached among them, and the words of those that said
something. Called on the editor's thread; returns at once."
  (let ((files (remove-if #'kept-thing-journals things))
        (journals (remove-if-not #'kept-thing-journals things))
        (gone 0) (said '()) (all (length things)))
    (labels ((next ()
               (if journals
                   (delete-journals (kept-thing-journals (pop journals)))
                   (funcall then gone (- all gone) (nreverse said))))
             (delete-journals (paths)
               (forget-state-journal (first paths) nil
                                     (lambda (deleted)
                                       (cond ((not deleted) (next))
                                             ((rest paths) (delete-journals (rest paths)))
                                             (t (incf gone) (next)))))))
      (if (null files)
          (next)
          (tuatara.runtime:make-guarded-thread
           (tuatara.runtime:carry-settings
            '(*cache-keep* *cache-directory* *state-directory* *auto-save-directory*)
            (lambda ()
              (unwind-protect
                   (dolist (thing files)
                     (let ((done (ignoring-errors-reported ("forgetting ~a" (kept-thing-name thing))
                                   (funcall (kept-thing-forget thing)))))
                       (when done (incf gone))
                       (when (stringp done) (push done said))))
                (defer-action #'next))))
           :name "tuatara forgetting")))))

(defun forget-kept (what gather &key before after)
  "Look in the background at what GATHER, a function of none, gives, a list of
KEPT-THINGs; ask once whether to forget WHAT, words (\"the bookmarks\"), its
size and what it is beside the question; and after a yes delete all of it that
does not stay in the background, and say how it went. BEFORE is called on the
editor's thread after the yes, with the KEPT-THINGs to be deleted: nothing is
deleted when it returns NIL. AFTER is called once all are done with, with
nothing."
  (message "Looking at ~a..." what)
  (tuatara.runtime:make-guarded-thread
   (tuatara.runtime:carry-settings
    '(*cache-keep* *cache-directory* *state-directory* *auto-save-directory*)
    (lambda ()
      (let* ((failed t)
             (things (ignoring-errors-reported ("looking at ~a" what)
                       (prog1 (funcall gather) (setf failed nil)))))
        (defer-action
            (lambda ()
              (if failed
                  (message "Could not look at ~a: nothing is forgotten" what)
                  (ask-to-forget what things before after)))))))
   :name "tuatara kept things listed"))

(defun ask-to-forget (what things before after)
  "Ask whether to forget WHAT, words, which is THINGS, and do it after a yes, as
FORGET-KEPT says of BEFORE and AFTER."
  (let ((free (remove-if #'kept-thing-stays things)))
    (cond ((null free)
           (message "Nothing to forget of ~a~@[: ~a~]" what
                    (and things (tuatara.text:one-line (string-right-trim '(#\Newline) (staying-words things))))))
          ((yes-or-no-p* (format nil "Forget ~a, ~a?" what
                                 (tuatara.text:octets-words (reduce #'+ free :key #'kept-thing-octets)))
                         :details (kept-things-details things) :fresh t)
           (when (or (null before) (funcall before free))
             (forget-things free (lambda (gone left said)
                                   (when after (funcall after))
                                   (if (zerop left)
                                       (message "Forgot ~a~@[. ~{~a~^. ~}~]" what said)
                                       (message "Not all of ~a is forgotten: ~:d of ~:d could not be deleted~@[. ~
                                                 ~{~a~^. ~}~]"
                                                what left (+ gone left) said))))))
          (t (message "Kept")))))

(defun forget-kept-files (what &key journals cache before after)
  "Forget, after asking, what a package keeps: for its forget- command. WHAT is
words for it (\"the colours rowpaint keeps\"), put into the question. JOURNALS
is a function of none, called in the background, giving the state journals
\(KEEP-STATE-JOURNAL-LINES), a list for each thing they are about: its name,
then the path of each journal, deleted in that order, none after one that
another session holds; one with no path is passed over. CACHE is a list of
directories of the cache directory, ending in / (\"mail-pages/\"): what they
hold goes, but for what is in use. What there is is shown with its size beside
one question, and deleted in the background. BEFORE is called after a yes, with
the paths of the journals to be deleted: when it returns NIL nothing is deleted,
and it says why. AFTER is called once all is done with. Both are called on the
editor's thread. Returns at once."
  (forget-kept what
               (lambda ()
                 (append (loop for (name . paths) in (and journals (funcall journals))
                               when paths
                                 collect (make-kept-thing "Kept in the state directory" name
                                                          (reduce #'+ paths :key #'kept-file-octets)
                                                          :journals paths))
                         (and cache (kept-cache cache))))
               :before (and before (lambda (things) (funcall before (mapcan (lambda (thing)
                                                                              (copy-list (kept-thing-journals thing)))
                                                                            things))))
               :after after))

;;; The commands

(defun trust-forgotten (roots)
  "Have the grammars asked about again, and tell those who keep an answer of
trust for each of ROOTS, projects, that it is gone (*TRUST-CHANGED-FUNCTIONS*)."
  (setf *grammar-answers-read* nil)
  (dolist (root roots)
    (run-hook *trust-changed-functions* root)))

(defun forget-core (what gather)
  "Forget WHAT, core's things GATHER gives (FORGET-KEPT), then have the open
lists of the auto-saved copies and of the cache shown again."
  (let ((roots '()) (trust nil))
    (forget-kept what gather
                 :before (lambda (things)
                           (when (find :trust things :key #'kept-thing-section)
                             (setf roots (copy-list (state-list-entries *trusted*)) trust t))
                           t)
                 :after (lambda ()
                          (when trust (trust-forgotten roots))
                          (refill-open-list "*Auto-saves*" 'auto-saves-mode)
                          (refill-open-list "*Cache*" 'cache-list-mode)))))

(define-command forget-core-state (:cursors :once)
  "Forget where point was in the files you visited, the pages shown of PDFs, the
files and directories chosen in questions, and the sessions kept
\(*KEEP-SESSION*), after asking. Tuatara begins to remember anew at once; while
*KEEP-SESSION* is on, this session is kept again as it ends."
  (forget-core "the places and the session" (lambda () (append (kept-lists :places) (kept-sessions)))))

(define-command forget-core-trust (:cursors :once)
  "Forget your answers of trust, after asking: the projects trusted, who signs
the packages fetched, the servers trusted and the grammars turned on or off.
Each is asked about again when it is next met. What keeps a file or a project
from being trusted stays: the record of files that came from outside, the
projects you answered are looked at only (\\[trust-project] forgets one), and the
sums that tell whether a grammar you added has changed."
  (forget-core "the answers of trust" (lambda () (kept-lists :trust))))

(define-command forget-core-recent (:cursors :once)
  "Forget the list of recent files (\\[find-recent-file]), after asking. The
files are not touched."
  (forget-core "the recent files" (lambda () (kept-lists :recent))))

(define-command forget-core-autosave (:cursors :once)
  "Delete the auto-saved copies of changes not saved (\\[auto-saves-manager]),
after asking. After a crash they hold the only copy of what you had not
saved. Those of this session's buffers with changes not saved stay; save or
close what another Tuatara has open first, as its copies go too."
  (forget-core "the auto-saved changes" 'kept-auto-saves))

(define-command forget-core-bookmarks (:cursors :once)
  "Forget every bookmark, after asking. \\[bookmark-export] writes them to a file
first, when they may be wanted again."
  (forget-core "the bookmarks" (lambda () (kept-lists :bookmarks))))

(define-command forget-core-cache (:cursors :once)
  "Delete all the cache holds that is not in use, after asking, what packages
keep there and what you pinned too: copies of files from other machines,
search indexes, pages drawn and the rest \\[cache-manager] lists. It is made
again when it is needed. The logs and the compiled packages stay, as does what
a Tuatara still running made for its work, copies opened in other programs
among them. In a directory *CACHE-DIRECTORY* names, a directory not known as
Tuatara's stays too, and the question names it."
  (forget-core "the cache" 'kept-cache))

(define-command forget-core-all (:cursors :once)
  "Forget all that \\[forget-core-state], \\[forget-core-trust],
\\[forget-core-recent], \\[forget-core-autosave], \\[forget-core-bookmarks] and
\\[forget-core-cache] forget, bookmarks and auto-saved changes too, after one
question that shows it all. Your configuration, the patterns you named, the
scratch texts, the packages and what packages keep in the state directory
stay, as do the record of files that came from outside and the projects looked
at only."
  (forget-core "everything core keeps"
               (lambda ()
                 (append (kept-lists :bookmarks) (kept-auto-saves) (kept-lists :places) (kept-sessions)
                         (kept-lists :trust) (kept-lists :recent) (kept-cache)))))
