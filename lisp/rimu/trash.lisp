;;;; lisp/rimu/trash.lisp --- The trash listed: what is in it put back, or deleted for good.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The trash rimu puts files in is the desktop's (freedesktop.org's): your
;;;; own, and that of each drive mounted that has one for you. Its list shows
;;;; each thing in it, when it went there and where it was, as its .trashinfo
;;;; says; one whose .trashinfo is missing or cannot be read is shown too, by its
;;;; name in the trash, and putting it back asks where to. It is read in the
;;;; background, when the list is made, on r, and when rimu has changed the trash
;;;; while a window shows it. One put back goes where it was (another name asked
;;;; for when that is taken, the directories above it made again when gone), one
;;;; deleted goes for good, in the background, and the whole trash can be emptied,
;;;; asked twice.

(in-package #:tuatara.defaults)

(define-major-mode rimu-trash-mode sectioned-list-mode
  "What is in the trash (\\[trash-manager]), as the buffer list
\(\\[buffer-manager]) has its buffers, a section for your own trash and one
for each drive's, a line each thing: its mark, name, when it went there and
where it was.
\\<support>\\[next-line] and \\[previous-line] move.
\\<rimu-trash-mode>\\[list-visit] or \\`RET' opens the thing on the line
safely, to look at \(on a heading, folds or unfolds its section),
\\[list-visit-other] in another window. \\[quit-window] returns. \\`h' folds the section of a heading.
\\[list-toggle-fold] folds or unfolds the section, \\[list-toggle-all-folds]
all of them. \\[list-mark-entry] marks a thing (>), \\[list-mark-for-deletion]
marks it for deletion (D), \\[list-unmark-entry] unmarks it,
\\[list-unmark-all] unmarks them all, \\[list-toggle-marks] swaps marked and
unmarked. \\[rimu-trash-restore] puts the marked things (the one on the line
when none is) back where they were, after asking, \\[list-delete-marked]
deletes them for good, after asking, \\[list-execute] those marked for
deletion. \\[rimu-trash-empty] empties the trash (asked twice).
A thing whose record of where it was (its .trashinfo) is missing or cannot be
read is shown by its name in the trash; putting it back asks where to.
\\[revert-buffer] lists it again, marks kept."
  :lighter "Trash" :interactive nil)

(defvar *rimu-trash-keymap* (mode-keymap 'rimu-trash-mode)
  "Keys of the list of the trash (rimu-trash-mode's keymap).")

(define-record (trashed (:constructor make-trashed (trash name top path date directory)) (:copier nil))
  "A thing in the trash: TRASH, the trash directory it is in; NAME, its name
there; TOP, the top of the drive TRASH is on (NIL for your own trash); PATH,
where it was, whole, NIL when its .trashinfo cannot be read; DATE, when it went
there, as its .trashinfo has it;
DIRECTORY, true when it is a directory."
  (trash nil :documentation "The trash directory TRASHED is in.")
  (name nil :documentation "The name of TRASHED in its trash directory.")
  (top nil :documentation "The top of the drive the trash of TRASHED is on, NIL for your own trash.")
  (path nil :documentation "Where TRASHED was before, the whole path; NIL when its .trashinfo cannot be read.")
  (date nil :documentation "When TRASHED went into the trash, as its .trashinfo has it.")
  (directory nil :documentation "True when TRASHED is a directory."))

(defun trashed-files-path (thing)
  "Where THING, in the trash, is."
  (tuatara.io:path-join (trashed-trash thing) (format nil "files/~a" (trashed-name thing))))

(defun trashed-info-path (thing)
  "THING's .trashinfo."
  (tuatara.io:path-join (trashed-trash thing) (format nil "info/~a.trashinfo" (trashed-name thing))))

(defun trashed-shown-name (thing)
  "The name THING, in the trash, had where it was, or when its .trashinfo cannot
be read the one it has in the trash."
  (if (trashed-path thing) (tuatara.io:native-file-name (trashed-path thing)) (trashed-name thing)))

(defun trash-unread-words (things)
  "How many of THINGS have a .trashinfo that cannot be read, as a line for the
details of a question, or NIL when none has."
  (let ((count (count nil things :key #'trashed-path)))
    (and (plusp count)
         (format nil "The record of ~:d of them cannot be read: where ~:*~[~;it was~:;they were~] is not known."
                 count))))

(defparameter +trash-unsound-words+ "the trash on that drive has links in it or is not yours"
  "Why a thing in a drive's trash is left alone there (TRASH-SOUND-THINGS).")

(defun trash-sound-things (things)
  "Those of THINGS whose trash may still be used (TUATARA.IO:DRIVE-TRASH-SOUND-P),
looked at again just before they are changed, each trash once."
  (let ((sound (make-hash-table :test 'equal)))
    (remove-if-not (lambda (thing)
                     (or (null (trashed-top thing))
                         (multiple-value-bind (known found) (gethash (trashed-trash thing) sound)
                           (if found
                               known
                               (setf (gethash (trashed-trash thing) sound)
                                     (tuatara.io:drive-trash-sound-p (trashed-trash thing) (trashed-top thing)))))))
                   things)))

(defparameter *mounts-file* "/proc/self/mounts"
  "The list of the drives mounted, as the system gives it, where the trashes of
the drives are found (TRASH-DIRECTORIES).")

(defun trash-directories ()
  "The trash directories there are: your own, and those for you on the
drives mounted (.Trash/UID or .Trash-UID, with your user id (UID), at their
tops), each with the top the paths in it are counted from (NIL for your own),
as a list of \(DIRECTORY . TOP)."
  (let ((uid (sb-posix:getuid))
        (found (list (cons (tuatara.io:home-trash) nil))))
    (dolist (line (mount-table-lines *mounts-file*))
      (let* ((fields (uiop:split-string line :separator " "))
             (top (and (second fields)
                       (concatenate 'string (string-right-trim "/" (mount-field (second fields))) "/"))))
        (when top
          (dolist (trash (list (format nil "~a.Trash/~d/" top uid) (format nil "~a.Trash-~d/" top uid)))
            (when (and (not (string= trash (tuatara.io:home-trash)))
                       (tuatara.io:path-stamp (tuatara.io:path-join trash "info/") :failure nil)
                       (tuatara.io:drive-trash-sound-p trash top))
              (pushnew (cons trash top) found :key #'car :test #'string=))))))
    ;; one trash seen through two mounts (a bind mount) listed once
    (let ((seen '()))
      (remove-if (lambda (entry)
                   (let* ((stamp (tuatara.io:path-stamp (tuatara.io:path-join (car entry) "info/") :failure nil))
                          (key (and stamp (cons (tuatara.io:stamp-dev stamp) (tuatara.io:stamp-ino stamp)))))
                     (cond ((null key) nil)
                           ((member key seen :test #'equal) t)
                           (t (push key seen) nil))))
                 (nreverse found)))))

(defparameter *trash-info-limit* 65536
  "The most octets of a .trashinfo read; a larger one counts as one that cannot
be read.")

(defun trash-contents ()
  "What is in the trashes (TRASH-DIRECTORIES), a list of TRASHED, the last to
go there first; those whose .trashinfo is missing, cannot be read or says no
place, at the end, with no path (TRASHED-PATH). It reads the disk, so it is a
job's work (RIMU-TRASH-READ). A .trashinfo is read as any file is read safely
\(TUATARA.IO:FILE-TEXT): only a regular file, a link followed, never a named
pipe or a device, at most *TRASH-INFO-LIMIT* octets, its access time kept where
the system allows."
  (let ((things '()))
    (loop for (trash . top) in (trash-directories)
          for noted = (make-hash-table :test 'equal)
          do (dolist (entry (ignoring-errors-reported ("reading the trash ~a" trash)
                              (tuatara.io:directory-entries (tuatara.io:path-join trash "info/"))))
               (let ((info (first entry)))
                 (when (and (> (length info) 10) (string= ".trashinfo" info :start2 (- (length info) 10))
                            (tuatara.io:entry-name-p (subseq info 0 (- (length info) 10))))
                   (setf (gethash (subseq info 0 (- (length info) 10)) noted) t)
                   (let* ((at (tuatara.io:path-join trash (format nil "info/~a" info)))
                          (text (ignoring-errors-reported ("reading ~a in the trash ~a" info trash)
                                  (tuatara.io:file-text at :limit *trash-info-limit* :too-large (constantly nil))))
                          (lines (and text (uiop:split-string text :separator '(#\Newline))))
                          (path (loop for line in lines
                                      when (and (uiop:string-prefix-p "Path=" line) (> (length line) 5))
                                      return (tuatara.io:percent-decoded (subseq line 5))))
                          (date (loop for line in lines
                                      when (uiop:string-prefix-p "DeletionDate=" line) return (subseq line 13))))
                     ;; one gone since the names were read is no longer in the trash
                     (when (or path (tuatara.io:path-stamp at :follow nil :failure nil))
                       (let ((name (subseq info 0 (- (length info) 10))))
                         (push (make-trashed trash name top
                                             (if (and path top (not (uiop:string-prefix-p "/" path)))
                                                 (tuatara.io:path-join top path)
                                                 path)
                                             (or (and path date) "")
                                             (eq :directory (tuatara.io:path-kind
                                                             (tuatara.io:path-join trash
                                                                                   (format nil "files/~a" name)))))
                               things)))))))
             ;; a .trashinfo is made before its thing comes and goes after it: one with none now never had one
             (dolist (entry (ignoring-errors-reported ("reading the trash ~a" trash)
                              (tuatara.io:directory-entries (tuatara.io:path-join trash "files/"))))
               (let ((name (first entry)))
                 (unless (gethash name noted)
                   (let ((thing (make-trashed trash name top nil "" (eq :directory (second entry)))))
                     (when (and (null (tuatara.io:path-stamp (trashed-info-path thing) :follow nil :failure nil))
                                (tuatara.io:path-stamp (trashed-files-path thing) :follow nil :failure nil))
                       (push thing things)))))))
    (sort things #'string> :key #'trashed-date)))

(defparameter *trash-columns* '((" M" :width 2) ("Name" :width 28) ("Deleted" :width 19) ("Where it was"))
  "The columns of the list of the trash, as TABLE-HEADING-PIECES takes them:
the mark (> or D), the thing's name, when it went there and the directory it was
in, or that its record cannot be read.")

(defun trashed-key (thing)
  "What a mark on THING in the list of the trash is kept by: its trash and its
name there."
  (cons (trashed-trash thing) (trashed-name thing)))

(defun trash-sections (things)
  "THINGS in sections, each (SECTION . THINGS): your own trash first (SECTION
:HOME), then each drive's in the order of their names, SECTION the drive's
top directory (GROUP-SECTIONS)."
  (group-sections things (lambda (thing) (or (trashed-top thing) :home)) :first :home :order #'string<))

(defun trash-section-title (section)
  "What the list of the trash calls SECTION: your trash, or a drive's."
  (if (eq section :home) "Your trash" (format nil "The trash on ~a" (abbreviated-path section))))

(defun trash-cells (thing mark)
  "The cells of THING's line, marked MARK, in the list of the trash."
  (let ((directory (trashed-directory thing)))
    (list (list-mark-sign mark)
          (cons (format nil "~a~:[~;/~]" (trashed-shown-name thing) directory)
                (or (list-mark-face mark) (and directory :list-directory)))
          (substitute #\Space #\T (trashed-date thing))
          (if (trashed-path thing)
              (abbreviated-path (tuatara.io:parent-path (trashed-path thing)))
              "record cannot be read"))))

;;; Read in the background, drawn from what was read

(defvar *trash-changes* 0
  "How many times rimu has changed what is in the trash (TRASH-CHANGED): a
list of the trash read at another count is read again when a window shows it.")

(defun trash-changed ()
  "Note that what is in the trash has changed: the list of the trash is read
again when a window shows it."
  (incf *trash-changes*))

(define-record (trash-read (:include tuatara.runtime:job) (:constructor make-trash-read (buffer changes)) (:copier nil))
  "What is in the trash read in the background for BUFFER, the list of the
trash, a job (TUATARA.RUNTIME:JOB): CHANGES, *TRASH-CHANGES* as it began;
THINGS, once done, what it found (TRASH-CONTENTS)."
  (changes nil :documentation "The value of *TRASH-CHANGES* when TRASH-READ began.")
  (things nil :documentation "What TRASH-READ found in the trash, once it is done (TRASH-CONTENTS)."))

(tuatara.runtime:define-job-words trash-read
  :doing "Reading the trash"
  :verb "read the trash"
  :left-words "the list of the trash is as it was"
  :at-exit :quiet)

(defmethod tuatara.runtime:job-holds-queue-p ((job trash-read))
  "False: other work on the trash's list need not wait for the trash to be read."
  nil)

(defun rimu-trash-show (buffer &optional (point :keep))
  "Draw BUFFER, the list of the trash, from what was last read of the trash
\(RIMU-TRASH-READ), in its sections (TRASH-SECTIONS), its marks and folds as
they are, point as RENDER-PIECES puts it; while nothing has been read yet,
saying that the trash is being read."
  (let* ((read (tuatara.buffer:buffer-local buffer 'trash-read-at))
         (things (tuatara.buffer:buffer-local buffer 'trash-things)))
    (render-table-list
     buffer *trash-columns* (trash-sections things)
     (lambda (thing mark section) (declare (ignore section)) (trash-cells thing mark))
     :sections t :section-title #'trash-section-title
     :marked-by (lambda (thing section) (declare (ignore section)) (trashed-key thing))
     :keep-marks nil
     :after (list (if read
                      (format nil "~%   ~[Nothing in the trash~;1 thing in the trash~:;~:*~d things in the trash~]~%"
                              (length things))
                      (format nil "~%   Reading the trash...~%")))
     :point point :key (or read *trash-changes*)
     :refill (lambda (buffer) (rimu-trash-read buffer :wait t))
     :redraw 'rimu-trash-show)))

(defun trash-point-on-thing (list)
  "Put point of LIST, the list of the trash, on the first thing in it, unless
it is on one."
  (unless (list-member-at list)
    (let ((first (find :member (tuatara.buffer:buffer-local list 'list-entries) :key #'first)))
      (when first (list-goto-entry list first)))))

(defun rimu-trash-read (list &key wait)
  "Read what is in the trash for LIST, the list of the trash, in the
background (TRASH-READ), unless that is under way, and draw it there once it
is read, marks kept on the things still there. With WAIT, wait up to
*RIMU-READ-WAIT* seconds for it, so that a trash read quickly shows at once."
  (let ((under-way (tuatara.buffer:buffer-local list 'trash-read)))
    ;; one read at a time: the one asked for until it is taken in, unless it was dropped
    (unless (and under-way (member under-way tuatara.runtime:*jobs*))
      (let ((job (make-trash-read list *trash-changes*)))
        (setf (tuatara.buffer:buffer-local list 'trash-read) job)
        (tuatara.runtime:start-job-thread job (tuatara.runtime:carry-settings
                                               '(*mounts-file* *trash-info-limit*)
                                               (lambda (job) (setf (trash-read-things job) (trash-contents))))
                                          :name "tuatara trash")
        (when (and wait (plusp *rimu-read-wait*))
          (sb-thread:join-thread (tuatara.runtime:job-thread job) :timeout *rimu-read-wait* :default nil)
          (unless (tuatara.runtime:job-running-p job)
            (tuatara.runtime:take-in-jobs (lambda (other) (eq other job)))))))))

(defmethod tuatara.runtime:job-take-in ((job trash-read))
  "Draw in its list what JOB found in the trash, marks kept on the things
still there, point on the first thing the first time; say why when the trash
could not be read."
  (let ((list (trash-read-buffer job)))
    (when (and (live-buffer-p list) (eq (tuatara.buffer:buffer-local list 'trash-read) job))
      (setf (tuatara.buffer:buffer-local list 'trash-read) nil)
      (if (eq (trash-read-status job) :done)
          (let ((first (null (tuatara.buffer:buffer-local list 'trash-read-at)))
                (things (trash-read-things job)))
            (keep-list-marks list (mapcar #'trashed-key things))
            (setf (tuatara.buffer:buffer-local list 'trash-things) things
                  (tuatara.buffer:buffer-local list 'trash-read-at) (trash-read-changes job))
            (rimu-trash-show list)
            (when first (trash-point-on-thing list)))
          (message "~a" (tuatara.runtime:job-ending-words job))))))

(defun rimu-await-trash (list)
  "While recorded keys play, wait until LIST, when it is the list of the trash, shows
what is being read of the trash (FINISH-IN-PLAY)."
  (let ((job (and (live-buffer-p list) (tuatara.buffer:buffer-local list 'trash-read))))
    (when (and job (member job tuatara.runtime:*jobs*))
      (finish-in-play job)
      (unless (eq (trash-read-status job) :done) (note-command-failed)))))

(defmethod rimu-entry-file ((mode rimu-trash-mode) list entry)
  "The thing's file, where it lies in the trash."
  (declare (ignore list))
  (let ((thing (entry-member entry)))
    (and thing (trashed-files-path thing))))

(keep-shown-current 'rimu-trash-mode
                    (lambda (list) (declare (ignore list)) *trash-changes*)
                    (lambda (list window) (declare (ignore window)) (rimu-trash-read list)))

(define-command trash-manager (:cursors :once)
  "List what is in the trash, as the buffer list (\\[buffer-manager]) lists buffers: a
section for your own trash and one for each drive's, the last to go there
first, each thing's name, when it went and where it was. There
\\<rimu-trash-mode>\\[list-visit] opens one safely, \\[list-mark-entry] and
\\[list-mark-for-deletion] mark, \\[rimu-trash-restore] puts the marked ones
back, \\[list-delete-marked] deletes them for good, \\[rimu-trash-empty]
empties the trash."
  (let ((buffer (buffer-in-mode "*Trash*" 'rimu-trash-mode)))
    (show-buffer buffer)
    (unless (tuatara.buffer:buffer-local buffer 'trash-read-at)
      (rimu-trash-show buffer :line))
    (rimu-trash-read buffer :wait t)
    (trash-point-on-thing buffer)))

;;; Put back, deleted for good

(defun trash-things-of (list keys)
  "The things in the trash the marks KEYS of LIST stand for, as LIST last read them."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (thing (tuatara.buffer:buffer-local list 'trash-things))
      (setf (gethash (trashed-key thing) table) thing))
    (remove nil (mapcar (lambda (key) (gethash key table)) keys))))

(defmethod mode-chosen-files ((mode rimu-trash-mode) list)
  "The things marked in the list of the trash, or the one on the line, where they lie
in it."
  (or (mapcar #'trashed-files-path (trash-things-of list (list-acted-on list)))
      (refuse "Nothing in the trash on this line")))

(defun trash-restore-refusal (thing)
  "Why THING is not put back where its .trashinfo says it was, in a few words,
or NIL when it may be, or when that cannot be read, so that where to is asked for:
that place must be a whole path in your own trash, and
within its drive in a drive's (the directories on the way as they really are,
links followed); it may not climb with .. anywhere, nor hold a control
character (a null (NUL) among them)."
  (let ((path (trashed-path thing))
        (top (trashed-top thing)))
    (cond ((null path) nil)
          ((find-if (lambda (c) (or (char< c #\Space) (char= c #\Rubout))) path)
           "its .trashinfo's path holds a control character")
          ((member ".." (uiop:split-string path :separator "/") :test #'string=)
           "its .trashinfo's path climbs with ..")
          ((not (uiop:string-prefix-p "/" path))
           "its .trashinfo gives no whole path")
          ((and top (not (and (tuatara.io:path-within-p path top)
                              ;; the nearest directory there, links followed
                              (tuatara.io:really-within-p (tuatara.io:nearest-directory path) top))))
           "its .trashinfo's path leads out of its drive"))))

(defun trash-restore-target (thing)
  "Where THING is to be put back: where it was, or, that name being taken,
another name asked for, as it is when its .trashinfo cannot be read, a directory
given then standing for its name there; NIL when none is given."
  (let ((target (trashed-path thing)))
    (cond ((null target)
           (let ((given (read-native-path
                         (format nil "Put ~a back as: " (escape-controls (trashed-name thing)))
                         :writing t
                         :details "Its record in the trash cannot be read, so where it was is not known.")))
             (if (and given (eq :directory (tuatara.io:path-kind given)))
                 (tuatara.io:path-join (tuatara.io:slash-ended given) (trashed-name thing))
                 given)))
          ((tuatara.io:path-stamp target :follow nil)
           (read-native-path (format nil "~a is taken; put it back as: " (abbreviated-path target))
                             :initial (abbreviated-path target) :writing t))
          (t target))))

(defun trash-ask-restore (things refused)
  "Ask whether to put THINGS back, answered by one key (Y-OR-N-P*), true for
yes. Its details say where they go and REFUSED, each (THING . WHY), those
left in the trash (TRASH-RESTORE-REFUSAL), their paths' control and invisible
characters written out (ESCAPE-CONTROLS)."
  (let ((directories (remove-duplicates (mapcar (lambda (thing)
                                              (if (trashed-path thing)
                                                  (escape-controls
                                                   (abbreviated-path (tuatara.io:parent-path (trashed-path thing))))
                                                  "a place asked for next, as its record cannot be read"))
                                            things)
                                    :test #'string= :from-end t)))
    (ask-list-question (y-or-n-p*)
      (list-question "Put back" "thing" things
                     :name-of (lambda (thing)
                                (if (trashed-path thing)
                                    (abbreviated-path (trashed-path thing))
                                    (trashed-name thing)))
                     :details (format nil "Put back to:~%~{  ~a~%~}~@[~%Left in the trash:~%~{  ~a~%~}~]"
                                      directories (and refused (trash-refused-words refused)))))))

(defun trash-refused-words (refused)
  "Each of REFUSED, (THING . WHY), as its name and why, or NIL for none."
  (mapcar (lambda (pair)
            (format nil "~a: ~a" (escape-controls (trashed-shown-name (car pair))) (cdr pair)))
          refused))

(defun trash-restore-marked (list keys)
  "Put the things KEYS mark in LIST back where they were, after asking, another
name asked for each whose name is taken or not known (TRASH-RESTORE-TARGET), in the
background (RIMU-START-OPERATION), each with its .trashinfo taken away; those
whose .trashinfo names no place they may go (TRASH-RESTORE-REFUSAL) left in
the trash, and why said; LIST read again after."
  (let* ((things (trash-things-of list keys))
         (refused (loop for thing in things
                        for why = (trash-restore-refusal thing)
                        when why collect (cons thing why)))
         (things (remove-if (lambda (thing) (assoc thing refused)) things)))
    (cond ((/= (length things) (length (trash-sound-things things)))
           (refuse "Not put back: ~a" +trash-unsound-words+))
          ((null things)
           (refuse "Not put back: ~{~a~^; ~}" (trash-refused-words refused)))
          ((trash-ask-restore things refused)
           (let* ((infos (make-hash-table :test 'equal))
                  (pairs (loop for thing in things
                               for target = (trash-restore-target thing)
                               when target
                                 collect (cons (trashed-files-path thing) target)
                                 and do (setf (gethash (trashed-files-path thing) infos) (trashed-info-path thing)))))
             (when pairs
               (rimu-start-operation :restore pairs list
                                     :left (trash-refused-words refused)
                                     :along (lambda (path) (gethash path infos))
                                     :then (lambda (operation)
                                             (declare (ignore operation))
                                             (when (live-buffer-p list)
                                               (unmark-list list)
                                               (rimu-trash-read list))))))))))

(defun trash-delete-things (things list)
  "Delete THINGS, in the trash, for good, each with its .trashinfo, in the
background (RIMU-START-OPERATION); the marks of LIST, the list of the trash,
taken away and the list read again once that is done."
  (let ((infos (make-hash-table :test 'equal)))
    (dolist (thing things)
      (setf (gethash (trashed-files-path thing) infos) (trashed-info-path thing)))
    (rimu-start-operation :delete (mapcar (lambda (thing) (list (trashed-files-path thing))) things) list
                          :along (lambda (path) (gethash path infos))
                          :then (lambda (operation)
                                  (declare (ignore operation))
                                  (when (live-buffer-p list)
                                    (unmark-list list)
                                    (rimu-trash-read list))))))

(defun trash-delete-marked (list keys)
  "Delete the things KEYS mark in LIST for good, after asking, in the
background (TRASH-DELETE-THINGS); they cannot be put back."
  (let ((things (trash-things-of list keys)))
    (cond ((/= (length things) (length (trash-sound-things things)))
           (refuse "Not deleted: ~a" +trash-unsound-words+))
          ((ask-list-question (yes-or-no-p* :end " for good?")
             (list-question "Delete" "thing" things
                            :name-of #'trashed-shown-name
                            :details (details-lines (trash-unread-words things) +cannot-be-put-back+)))
           (trash-delete-things things list)))))

(define-command rimu-trash-restore (:cursors :once)
  "Put the marked things (>), or with none marked the one on the current line,
back where they were, after asking, where they go said; another name asked for
when one's is taken, or when its .trashinfo cannot be read, the directories
above it made again when they are gone. One whose .trashinfo gives no whole
path, climbs with .., or, in a drive's trash, leads out of the drive, is left
in the trash, and why said. Lists of their directories show them."
  (act-on-list (current-buffer) #'trash-restore-marked "thing"))

(defmethod list-entry-noun ((mode rimu-trash-mode))
  "A thing in the trash."
  "thing")

(defmethod delete-entries ((mode rimu-trash-mode) list keys mark)
  "Delete the things for good, after asking, in the background
\(TRASH-DELETE-MARKED); they cannot be put back."
  (declare (ignore mark))
  (trash-delete-marked list keys))

(defmethod visit-entry ((mode rimu-trash-mode) list thing other)
  "Open THING safely, to look at, in another window with OTHER, the list staying
selected."
  (declare (ignore list))
  (visit-path (trashed-files-path thing) :safe t
              :show (if other
                        (lambda (b) (display-buffer b :other t))
                        (lambda (b) (show-buffer b)))))

(define-command rimu-trash-empty (:cursors :once)
  "Empty the trash: everything the list of the trash shows deleted for good,
after asking twice, in the background. What is in a drive's trash found since
to have links in it, or not to be yours, stays, and that is said."
  (let* ((list (current-buffer))
         (shown (tuatara.buffer:buffer-local list 'trash-things))
         (things (trash-sound-things shown))
         (left (- (length shown) (length things))))
    (cond ((null (tuatara.buffer:buffer-local list 'trash-read-at)) (refuse "The trash is still being read"))
          ((null shown) (refuse "The trash is empty"))
          ((null things) (refuse "Not deleted: ~a" +trash-unsound-words+))
          ((and (yes-or-no-p* (format nil "Empty the trash, ~d thing~:p, for good?" (length things))
                              :details (and (plusp left)
                                            (format nil "~d thing~:p left as ~:*~[~;it is~:;they are~]: ~a"
                                                    left +trash-unsound-words+)))
                (yes-or-no-p* "Really empty the trash for good?"
                              :details (details-lines (trash-unread-words things) +cannot-be-put-back+)))
           (trash-delete-things things list)))))

(defun install-rimu-trash ()
  "Bind the keys of the list of the trash."
  (declare-list-kind 'rimu-trash-mode :manager)
  (define-keys *rimu-trash-keymap* '(("R" rimu-trash-restore) ("X" rimu-trash-empty))))

(commands-for-mode 'rimu-trash-mode "the list of the trash (\\[trash-manager])"
                   'list-visit 'list-visit-other 'rimu-trash-restore 'rimu-trash-empty)
