;;;; src/io/changes.lisp --- Telling whether directories looked through have changed since.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A look through directories (for links, for directories of a name, for the
;;;; files they hold) stands until something is made or moved in one of them.
;;;; DIRECTORY-CHANGES tells which by inotify, read when asked: the kernel
;;;; queues an event before the call that made the change returns, so that a
;;;; question asked after it always sees it, at the cost of one read. Where no
;;;; inotify watch can be had (a network file system, whose other machines raise
;;;; no event here, or past *DIRECTORY-CHANGES-MOST*), the directory's stamp is
;;;; compared instead.

(in-package #:tuatara.io)

(defparameter *directory-changes-most* 100000
  "The most directories one DIRECTORY-CHANGES watches by inotify; those past
it are told by their stamps.")

(defconstant +changes-watched-events+ (logior +in-made+ +in-directory-itself+ +in-only-directory+)
  "The inotify events DIRECTORY-CHANGES asks for: an entry made (IN_CREATE) or
moved in (IN_MOVED_TO), the directory itself deleted or moved (IN_DELETE_SELF,
IN_MOVE_SELF); directories only (IN_ONLYDIR).")

(define-record (directory-changes (:constructor make-directory-changes ()) (:copier nil))
  "The directories some looks went through, each look an owner (any object),
and what has changed in them since: see DIRECTORY-CHANGES-NOTE. Any thread may
use it; each call holds its lock for the time it takes."
  (lock (sb-thread:make-mutex :name "tuatara directory changes") :documentation "Held while it is used.")
  (fd nil :documentation "The inotify file descriptor (FD), NIL before the first watch or where none can be had.")
  (opened nil :documentation "True once an inotify descriptor was asked for.")
  (closed nil :documentation "True once closed: every owner then counts as changed.")
  (octets (make-array 16384 :element-type '(unsigned-byte 8)) :documentation "What events are read through.")
  (wds (make-hash-table) :documentation "Each watch descriptor's directories, each (DIRECTORY OWNER WHAT).")
  (owners (make-hash-table :test 'eq)
          :documentation "Each owner's directories, a table of each to its watch descriptor or (:POLLED . STAMP).")
  (changed (make-hash-table :test 'eq)
           :documentation "Each owner's directories changed since they were noted, or :ALL.")
  (polled (make-hash-table :test 'eq)
          :documentation "How many of each owner's directories are told by their stamps.")
  (marks 0 :documentation "How many times a directory was marked changed, for DIRECTORY-CHANGES-COUNT.")
  (round '() :documentation "The directories told by their stamps still to be examined in this round of
DIRECTORY-CHANGES-SWEEP, each (OWNER DIRECTORY HOW) as %CHANGES-POLLED-NOTES gives them.")
  (swept 0 :documentation "How many rounds of DIRECTORY-CHANGES-SWEEP have been completed."))

(setf (documentation 'make-directory-changes 'function) "A new DIRECTORY-CHANGES, watching nothing yet.")

(defmacro with-changes-lock ((changes &optional busy) &body body)
  "Run BODY holding the lock of CHANGES. Where the host asks for short waits
\(TUATARA.RUNTIME:HOST-WAITS-BRIEFLY-P: the editor's thread), a tenth of a
second at most is waited for it, and BUSY is the value when that is not
enough."
  (let ((lock (gensym "LOCK")))
    `(let ((,lock (directory-changes-lock ,changes)))
       (if (tuatara.runtime:host-waits-briefly-p tuatara.runtime:*host*)
           (if (sb-thread:grab-mutex ,lock :timeout 1/10)
               (unwind-protect (progn ,@body) (sb-thread:release-mutex ,lock))
               ,busy)
           (sb-thread:with-mutex (,lock) ,@body)))))

(defun stamp-when-settled (stamp)
  "STAMP, a directory's just taken or NIL, when it can tell later whether
anything in the directory was made, taken away or renamed since; NIL when it
changed within the last tenth of a second: a change within the same tick of
its file system's clock would not show."
  (and stamp (< (stamp-ctime stamp) (- (now-nanoseconds) 100000000)) stamp))

(defun settled-stamp (directory)
  "The stamp of DIRECTORY to tell later by whether anything in it was made, taken
away or renamed since (UNCHANGED-SINCE-P), taken before it is read; NIL when it
is not there, or changed only just before (STAMP-WHEN-SETTLED)."
  (stamp-when-settled (path-stamp directory :failure nil)))

(defun unchanged-since-p (directory stamp)
  "True when DIRECTORY is as it was when STAMP, its SETTLED-STAMP then or NIL,
was taken: one examination of it."
  (let ((now (and stamp (path-stamp directory :failure nil))))
    (and now (same-state-p stamp now))))

(defun %changes-mark (changes owner directory)
  "Note in CHANGES that DIRECTORY of OWNER has changed."
  (incf (directory-changes-marks changes))
  (let ((now (gethash owner (directory-changes-changed changes))))
    (unless (eq now :all)
      (setf (gethash owner (directory-changes-changed changes)) (adjoin directory now :test #'string=)))))

(defun %changes-forget-wd (changes wd)
  "End the watch WD of CHANGES, its directories marked changed for their owners.
The system ends the watch of a directory deleted, but keeps that of one moved:
it is ended here."
  (dolist (noted (gethash wd (directory-changes-wds changes)))
    (destructuring-bind (directory owner what) noted
      (declare (ignore what))
      (%changes-mark changes owner directory)
      (let ((table (gethash owner (directory-changes-owners changes))))
        (when table (remhash directory table)))))
  (when (remhash wd (directory-changes-wds changes))
    (inotify-unwatch (directory-changes-fd changes) wd)))

(defun %changes-release (changes wd directory owner)
  "Forget that OWNER noted DIRECTORY under the watch WD of CHANGES, the watch
ended when nothing else is noted under it. Nothing is marked changed."
  (let* ((wds (directory-changes-wds changes))
         (left (remove-if (lambda (one) (and (eq (second one) owner) (string= (first one) directory)))
                          (gethash wd wds))))
    (cond (left (setf (gethash wd wds) left))
          ((and (remhash wd wds) (directory-changes-fd changes))
           (inotify-unwatch (directory-changes-fd changes) wd)))))

(defun %changes-drain (changes)
  "Read the events waiting for CHANGES, marking the directories they show changed
for their owners. An entry made or moved in counts for an owner that noted the
directory :PLACES only when it is a directory or a link, or cannot be told."
  (let ((fd (directory-changes-fd changes)))
    (when fd
      (dolist (event (inotify-events fd (directory-changes-octets changes)))
        (destructuring-bind (wd mask name) event
          (cond ((or (= wd -1) (logtest mask +in-queue-overflow+))
                 ;; events lost: every owner's look is to be made again
                 (incf (directory-changes-marks changes))
                 (loop for owner being the hash-keys of (directory-changes-owners changes)
                       do (setf (gethash owner (directory-changes-changed changes)) :all)))
                ((logtest mask +in-directory-gone+) (%changes-forget-wd changes wd))
                ((logtest mask +in-made+)
                 (let ((place :unknown))
                   (dolist (noted (gethash wd (directory-changes-wds changes)))
                     (destructuring-bind (directory owner what) noted
                       (when (or (eq what :any)
                                 (logtest mask +in-is-directory+)
                                 (progn
                                   (when (eq place :unknown)
                                     (setf place (and name
                                                      (ignore-errors
                                                       ;; a name that is not UTF-8 is asked of by its own octets
                                                       (path-kind (concatenate 'string (slash-ended directory)
                                                                              (tuatara.text:octets-string name))
                                                                 :follow nil)))))
                                   (member place '(nil :symlink :directory))))
                         (%changes-mark changes owner directory))))))))))))

(defun directory-changes-note (changes directory owner &key (what :places))
  "Have CHANGES tell OWNER, any object, of what is made or moved into DIRECTORY
(a native name) from now on: called before DIRECTORY is read, so that nothing
made after it was read goes untold. WHAT says which entries count: :PLACES,
directories and links; :ANY, every one. Noting a directory again for the same
owner, as when it is read again, keeps one watch, and :ANY asked once stands.
The directory's own deletion or move counts too. Watched by inotify where it can
be, else told by its stamp (SETTLED-STAMP).
Complexity: constant, and a look at its file system the first time."
  (let* ((directory (without-end-slash directory))
         ;; what may wait on a drive of another machine is asked before the lock is taken
         (remote (eq :remote (file-system-class (path-file-system directory))))
         (stamp (and (or remote (>= (hash-table-count (directory-changes-wds changes)) *directory-changes-most*))
                     (list (settled-stamp directory)))))
    (sb-thread:with-mutex ((directory-changes-lock changes))
      (let ((table (or (gethash owner (directory-changes-owners changes))
                       (setf (gethash owner (directory-changes-owners changes)) (make-hash-table :test 'equal))))
            (wds (directory-changes-wds changes)))
        (unless (or (directory-changes-closed changes) (directory-changes-opened changes))
          (setf (directory-changes-opened changes) t
                (directory-changes-fd changes) (inotify-open)))
        (let* ((fd (directory-changes-fd changes))
               (before (gethash directory table))
               (wd (and fd
                        ;; one watched already takes no more room
                        (or (integerp before) (< (hash-table-count wds) *directory-changes-most*))
                        (not remote)
                        (inotify-watch fd directory +changes-watched-events+))))
          (cond ((consp before) (decf (gethash owner (directory-changes-polled changes))))
                ;; another directory of its name now, or no watch to be had: the one before is let go of
                ((and before (not (eql before wd))) (%changes-release changes before directory owner)))
          (if wd
              (let ((noted (find-if (lambda (one) (and (eq (second one) owner) (string= (first one) directory)))
                                    (gethash wd wds))))
                (cond ((null noted) (push (list directory owner what) (gethash wd wds)))
                      ((eq what :any) (setf (third noted) :any)))
                (setf (gethash directory table) wd))
              (progn (incf (gethash owner (directory-changes-polled changes) 0))
                     (setf (gethash directory table)
                           (cons :polled (if stamp (first stamp) (settled-stamp directory)))))))))))

(defun %changes-examine (changes notes)
  "Examine NOTES, each (OWNER DIRECTORY HOW) as noted in CHANGES and told by
its stamp, without holding the lock of CHANGES, so that a directory slow to
answer holds up no other thread; then mark those changed for their owners, their
notes dropped, where they are still as they were. The directories changed."
  (let ((changed (remove-if (lambda (note) (unchanged-since-p (second note) (cdr (third note)))) notes)))
    (when changed
      (sb-thread:with-mutex ((directory-changes-lock changes))
        (dolist (note changed)
          (destructuring-bind (owner directory how) note
            (let ((table (gethash owner (directory-changes-owners changes))))
              (when (and table (eq how (gethash directory table)))
                (remhash directory table)
                (decf (gethash owner (directory-changes-polled changes) 0))
                (%changes-mark changes owner directory)))))))
    (mapcar #'second changed)))

(defun %changes-polled-notes (changes owner)
  "The notes of OWNER in CHANGES told by their stamps, each (OWNER DIRECTORY
HOW), taken while the lock is held."
  (let ((table (gethash owner (directory-changes-owners changes))))
    (and table
         (loop for directory being the hash-keys of table using (hash-value how)
               when (consp how) collect (list owner directory how)))))

(defun directory-changes-sweep (changes &key (seconds 1/100))
  "Examine, for SECONDS at most, the directories noted in CHANGES that are told
by their stamps, going on where the last call stopped: each changed is marked
for its owner, its note dropped, as DIRECTORY-CHANGES-TAKE would, once round
all of them at most. They are examined without holding the lock of CHANGES
\(%CHANGES-EXAMINE). Return how many rounds through all of them have been
completed so far.
Complexity: at most SECONDS, but for a directory slow to answer, and one walk
through the notes at the start of each round."
  (let ((end (+ (get-internal-real-time) (ceiling (* seconds internal-time-units-per-second)))) (done nil))
    (loop
      (let ((batch '()))
        (sb-thread:with-mutex ((directory-changes-lock changes))
          (when (directory-changes-closed changes)
            (return (directory-changes-swept changes)))
          (when (null (directory-changes-round changes))
            (let ((round '()))
              (loop for owner being the hash-keys of (directory-changes-owners changes)
                    when (plusp (gethash owner (directory-changes-polled changes) 0))
                      do (setf round (nconc (%changes-polled-notes changes owner) round)))
              (when (null round)
                (return (directory-changes-swept changes)))
              (setf (directory-changes-round changes) round)))
          (loop repeat 32
                while (directory-changes-round changes)
                do (push (pop (directory-changes-round changes)) batch))
          (when (null (directory-changes-round changes))
            (incf (directory-changes-swept changes))
            (setf done t)))
        (%changes-examine changes batch))
      ;; once round them all, the next round waits for the next call
      (when (or done (>= (get-internal-real-time) end))
        (return (directory-changes-swept changes))))))

(defun directory-changes-polled-p (changes owner)
  "True when some directory OWNER noted in CHANGES is told by its stamp, not by
inotify, so that asking whether it changed examines it. True too when that
cannot be told at once (WITH-CHANGES-LOCK).
Complexity: constant."
  (with-changes-lock (changes t)
    (plusp (gethash owner (directory-changes-polled changes) 0))))

(defun directory-changes-count (changes)
  "How many times a directory noted in CHANGES has been seen to change so far, a
number that grows: what has been made since is read first.
NIL when that cannot be told at once (WITH-CHANGES-LOCK): what was kept is then
to be worked out again.
Complexity: what was made since; one read when nothing was."
  (with-changes-lock (changes nil)
    (%changes-drain changes)
    (directory-changes-marks changes)))

(defun directory-changes-take (changes owner &key (poll t))
  "The directories OWNER noted in CHANGES that changed since, by their native
names with no / at their end, or :ALL when that cannot be told (events lost,
CHANGES closed, or its lock not had at once: WITH-CHANGES-LOCK): the whole look
is then to be made again. Those told are forgotten as changed, to be noted
again as they are read again. With POLL, those told by their stamps are
examined too, without holding the lock (%CHANGES-EXAMINE).
Complexity: what was made since, and with POLL a look at each of OWNER's
directories told by its stamp."
  (let ((notes '()))
    (let ((changed
            (with-changes-lock (changes :all)
              (if (directory-changes-closed changes)
                  :all
                  (progn
                    (%changes-drain changes)
                    (let ((changed (gethash owner (directory-changes-changed changes))))
                      (remhash owner (directory-changes-changed changes))
                      (when (and poll (not (eq changed :all)))
                        (setf notes (%changes-polled-notes changes owner)))
                      changed))))))
      (if (eq changed :all)
          :all
          (union changed (%changes-examine changes notes) :test #'string=)))))

(defun directory-changes-pending-p (changes owners)
  "True when a directory one of OWNERS, a list, noted in CHANGES changed since
by what inotify tells, or that cannot be told: what is told is kept for
DIRECTORY-CHANGES-TAKE. Those told by their stamps are not examined.
True too when that cannot be told at once (WITH-CHANGES-LOCK).
Complexity: what was made since, then one look for each owner; one read when
nothing was."
  (with-changes-lock (changes t)
    (or (directory-changes-closed changes)
        (progn (%changes-drain changes)
               (let ((changed (directory-changes-changed changes)))
                 (and (plusp (hash-table-count changed))
                      (some (lambda (owner) (gethash owner changed)) owners)))))))

(defun directory-changes-drop (changes owner)
  "Forget OWNER's directories in CHANGES; a watch no other owner needs is ended.
Complexity: one step for each directory OWNER noted."
  (sb-thread:with-mutex ((directory-changes-lock changes))
    (let ((table (gethash owner (directory-changes-owners changes))))
      (when table
        (loop for directory being the hash-keys of table using (hash-value how)
              when (integerp how) do (%changes-release changes how directory owner)))
      (remhash owner (directory-changes-owners changes))
      (remhash owner (directory-changes-polled changes))
      (remhash owner (directory-changes-changed changes)))))

(defun directory-changes-close (changes)
  "End every watch of CHANGES; from then on every owner counts as changed."
  (sb-thread:with-mutex ((directory-changes-lock changes))
    (setf (directory-changes-closed changes) t)
    (let ((fd (shiftf (directory-changes-fd changes) nil)))
      (when fd (ignore-errors (sb-posix:close fd))))
    (clrhash (directory-changes-wds changes))
    (clrhash (directory-changes-owners changes))
    (clrhash (directory-changes-polled changes))
    (clrhash (directory-changes-changed changes))))
