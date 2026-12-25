;;;; lisp/files/auto-save.lisp --- Changes not saved kept in a copy of their own, and taken back with M-x recover-file.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A buffer visiting a file, with changes not saved, is written now and then
;;;; to a copy of its own in *AUTO-SAVE-DIRECTORY* (a directory only you can read,
;;;; in Tuatara's state directory as standard): after *AUTO-SAVE-IDLE* seconds
;;;; without a change, and at least every *AUTO-SAVE-INTERVAL* seconds while
;;;; the changes go on. The file itself is never written but by a save. The
;;;; copy is written on a thread of its own from the text as it was, so that
;;;; typing never waits. A save, or killing the buffer with nothing to save,
;;;; deletes the copy; quitting without saving keeps it, and visiting the file
;;;; again says that it holds changes newer than the file, which
;;;; M-x recover-file takes into the buffer as one edit.
;;;;
;;;; Nothing opened safely is copied (a file from evidence, or in
;;;; *UNTRUSTED-DIRECTORIES*), nor a buffer that cannot change, nor one larger than
;;;; *AUTO-SAVE-SIZE-LIMIT*, nor the made-up files of /proc. The copies belong to
;;;; the files, not to windows or frames.

(in-package #:tuatara.defaults)

(define-setting *auto-save* t
  "Whether buffers visiting files have their changes not saved written now and
then to a copy of their own in *AUTO-SAVE-DIRECTORY*.
The copy is never the file itself; M-x recover-file takes such a copy back.
- t: the changes are auto-saved.
- nil: none are written."
  :values boolean)

(define-setting *auto-save-directory* nil
  "The directory auto-saved copies are kept in.
It is made for you alone when it is not there.
- nil: auto-save/ in Tuatara's state directory ($XDG_STATE_HOME/tuatara/, or
  ~/.local/state/tuatara/).
- a directory's name: that directory, \"~/backups/tuatara/\" for example."
  :values (or (member nil) directory))

(define-setting *auto-save-idle* 5
  "Seconds without a change after which a buffer's changes not saved are
auto-saved (*AUTO-SAVE*).
A shorter wait loses less when the editor or the machine stops, and writes more
often; a longer one writes less while you type in bursts. Each auto-save writes
the buffer whole, so a large buffer saved often costs disk time.
- a time: seconds, or words such as \"90s\" or \"2m\"; 5 as standard."
  :values (seconds 0 *))

(define-setting *auto-save-interval* 60
  "The most seconds changes not saved go without an auto-save while they go on
without a pause (*AUTO-SAVE*).
Without it, typing with no pause as long as the idle wait (*AUTO-SAVE-IDLE*)
would never be saved. Lower it to lose less in a crash, at the cost of writing
the buffer whole more often.
- a time: seconds, or words such as \"90s\" or \"2m\"; 60 as standard."
  :values (seconds 0 *))

(define-setting *auto-save-size-limit* (* 256 1024 1024)
  "The largest buffer auto-saved, in octets.
A larger one is not copied (each copy would be written whole), so a crash loses
its changes not saved. Raise it to protect a larger file, at the cost of
writing it whole at each auto-save; lower it where the disk is slow or has
little room.
- a size: a whole number of octets, or words such as \"1G\"; 256 MB as standard."
  :values (octets 0 *))

(defun chosen-auto-save-directory ()
  "The directory *AUTO-SAVE-DIRECTORY* names, a native name, or NIL when it names
none."
  (and *auto-save-directory*
       (tuatara.io:native (tuatara.io:expand-path (string-right-trim "/" *auto-save-directory*)))))

(defun auto-save-directory ()
  "The directory auto-saved copies go in, as *AUTO-SAVE-DIRECTORY* says; a native
name ending in /. It is made, for you alone, as the editor starts, when a
setting names another, and when a copy is written while it is not there.
Nothing is waited for to tell it. Where the state directory is one nothing may
be written in, as in evidence, it is told all the same: writing a copy there is
what is refused."
  (flet ((in-state (&rest options)
           (tuatara.io:path-join (tuatara.io:native (apply #'tuatara.io:state-directory options)) "auto-save")))
    (tuatara.io:slash-ended
     (or (chosen-auto-save-directory)
         (handler-case (in-state :wait :known)
           (tuatara.io:writing-refused () (in-state :name-only t)))))))

(defun auto-save-memory-directory ()
  "Where the auto-saved copies go while the drive of *STATE-DIRECTORY* is not
there (TUATARA.IO:MEMORY-DIRECTORY), a native name ending in /; NIL when the
system has no such place, or *STATE-DIRECTORY* names none."
  (let ((memory (and *state-directory* (tuatara.io:memory-directory '*state-directory*))))
    (and memory (concatenate 'string memory "auto-save/"))))

(defun copy-in-memory-p (copy)
  "True when the auto-saved COPY, a native name, is in memory for want of the
drive of *STATE-DIRECTORY* (AUTO-SAVE-MEMORY-DIRECTORY): gone once you log out,
it keeps nothing."
  (let ((memory (auto-save-memory-directory)))
    (and memory (uiop:string-prefix-p memory copy))))

(defun auto-save-path (file &optional (directory (auto-save-directory)))
  "The auto-saved copy of FILE, a native name: its whole name written as one
name in DIRECTORY (AUTO-SAVE-DIRECTORY, TUATARA.IO:PATH-FILE-NAME), or, for
a name too long for that, its start and a number made from all of it, its
own name then kept beside it in NAME.path."
  (concatenate 'string directory (tuatara.io:path-file-name file)))

(defun auto-save-wanted-p (buffer)
  "True when BUFFER's changes not saved may be auto-saved: it visits a file,
was not opened safely, is not an encrypted file's text, can change, is no
larger than *AUTO-SAVE-SIZE-LIMIT*, and is not one of the system's made-up
files."
  (and *auto-save*
       (tuatara.buffer:buffer-file buffer)
       (not (tuatara.io:safe-visit-p buffer))
       (not (tuatara.io:buffer-plaintext-p buffer))
       (not (buffer-read-only-p buffer))
       (not (eq (tuatara.buffer:buffer-local buffer :file-class) :pseudo))
       (<= (tuatara.buffer:buffer-size buffer) *auto-save-size-limit*)))

(defun shortened-copy-p (name)
  "True when NAME, an entry of the auto-save directory, was shortened from the
name of the file it is of (AUTO-SAVE-PATH): it holds the ~ only a shortened
name has. Only such a copy has the file's name kept beside it, in NAME.path."
  (and (find #\~ name) t))

(defun delete-auto-save-files (copy)
  "Delete the auto-saved copy at COPY, and its file's name kept beside it in
COPY.path when its name is shortened: true when they are gone. For any thread."
  (ignoring-errors-reported ("deleting ~a" copy)
    (tuatara.io:remove-file-if-there copy)
    (when (shortened-copy-p (tuatara.io:native-file-name copy))
      (tuatara.io:remove-file-if-there (concatenate 'string copy ".path")))
    t))

(defun auto-save-files-of (file)
  "The files keeping the auto-saved changes of the native FILE that are there: its
copy, and its name kept beside it."
  (let ((copy (auto-save-path file)))
    (remove-if-not (lambda (path) (tuatara.io:path-stamp path :follow nil :failure nil))
                   (list copy (concatenate 'string copy ".path")))))

(defun forget-copy-written (copy)
  "Have the changes not saved of the buffer whose auto-saved copy was COPY,
deleted now, count as not copied, so that they are written again. On the
editor's thread."
  (dolist (buffer tuatara.buffer:*buffers*)
    (let ((file (tuatara.buffer:buffer-local buffer 'auto-save-file)))
      (when (and file
                 (tuatara.buffer:buffer-local buffer 'auto-save-written)
                 (string= copy (auto-save-path file)))
        (setf (tuatara.buffer:buffer-local buffer 'auto-save-written) nil
              (tuatara.buffer:buffer-local buffer 'auto-save-seen) nil)))))

(defun text-copied-p (buffer)
  "True when BUFFER's text as it is now was written to its auto-saved copy; the
disk is not looked at."
  (and (tuatara.buffer:buffer-local buffer 'auto-save-file)
       (eql (tuatara.buffer:buffer-local buffer 'auto-save-written) (tuatara.buffer:buffer-content-number buffer))))

(defun copies-kept (buffers seconds &key asking)
  "Those of BUFFERS whose text as it is now is in their auto-saved copies
\(TEXT-COPIED-P), and the copies there: looked for on a thread of its own, for
SECONDS at most, as their drive may not answer; those it has not told of by then
count as not kept, and so does a copy in memory (COPY-IN-MEMORY-P). With ASKING
the editor reads keys meanwhile."
  (let* ((directory (and (some #'text-copied-p buffers) (auto-save-directory)))
         (copied (and directory (not (copy-in-memory-p directory)) (remove-if-not #'text-copied-p buffers)))
         (copies (loop for buffer in copied
                       collect (auto-save-path (tuatara.buffer:buffer-local buffer 'auto-save-file) directory))))
    (when copied
      (let ((look (tuatara.runtime:make-guarded-thread
                   (lambda ()
                     (loop for copy in copies collect (and (tuatara.io:path-stamp copy :failure nil) t)))
                   :name "tuatara auto-saves looked for")))
        (when asking
          (wait-interruptibly look :message "Looking for the auto-saved copies" :seconds seconds))
        (loop for there in (tuatara.runtime:thread-result look (if asking 0 seconds))
              for buffer in copied
              when there collect buffer)))))

(defun once-copies-answer (look then)
  "Call THEN, on the editor's thread, with what LOOK gives: a function of none
that looks at or changes the auto-saved copies, called on a thread of its own as
their drive may not answer. It is called at once when LOOK is over within a
tenth of a second; later, between two commands, when it is over later; and
never when it never is."
  (let* ((state (list nil))
         (thread (tuatara.runtime:make-guarded-thread
                  (lambda ()
                    (let ((answer (funcall look)))
                      (when (eq :late (sb-ext:compare-and-swap (car state) nil :over))
                        (defer-action (lambda () (funcall then answer)) :without-screen t))
                      answer))
                  :name "tuatara auto-saved copies")))
    (when (or (nth-value 1 (tuatara.runtime:thread-result thread 1/10))
              (sb-ext:compare-and-swap (car state) nil :late))
      (when (eq (car state) :over)
        (funcall then (tuatara.runtime:thread-result thread 1))))))

(define-record (kept-copy (:constructor make-kept-copy (path)) (:copier nil))
  "One auto-saved copy, and what is to become of it: written, or deleted,
whichever was asked last."
  (path nil :read-only t :documentation "The native name of the copy KEPT-COPY is of.")
  (lock (sb-thread:make-mutex :name "an auto-saved copy") :read-only t
        :documentation "Held while the copy of KEPT-COPY is written or deleted; never waited for on the
editor's thread.")
  (newest nil :documentation "The AUTO-SAVE-JOB whose text is to be in the copy of KEPT-COPY; NIL when the
copy is to be gone.")
  (deletion nil :documentation "How far the deletion of the copy of KEPT-COPY is: :WAITING while a thread is
yet to look whether it is still to be gone, :DELETING while it is deleted, or
NIL."))

(defvar *kept-copies* (make-hash-table :test 'equal :synchronized t)
  "The KEPT-COPY of each auto-saved copy written or deleted in this session, by
its native name.")

(defun kept-copy (path)
  "The KEPT-COPY of the auto-saved copy at PATH, the same one for all who ask."
  (sb-ext:with-locked-hash-table (*kept-copies*)
    (or (gethash path *kept-copies*) (setf (gethash path *kept-copies*) (make-kept-copy path)))))

(defun copies-going-p ()
  "True while an auto-saved copy is being deleted in the background."
  (loop for kept being the hash-values of *kept-copies* thereis (kept-copy-deletion kept)))

(defun delete-unwanted-copy (kept)
  "Delete the copy of KEPT, a KEPT-COPY, unless a new one is to be written there,
told last thing: true when it was there and is gone. What is to be looked at
before anything is deleted is waited for while a new copy may still be
written. On a thread of its own."
  (let ((path (kept-copy-path kept)))
    (flet ((attempt ()
             ;; :KEPT, :NONE, :DELETED, or :REFUSED when it may not be deleted, or there is something to look at first
             (sb-thread:with-mutex ((kept-copy-lock kept))
               (sb-ext:compare-and-swap (kept-copy-deletion kept) :waiting :deleting)
               (let* ((*evidence-writing-wait* 1/10)
                      (outcome (cond ((kept-copy-newest kept) :kept)
                                     ((not (tuatara.io:path-stamp path :follow nil :failure nil)) :none)
                                     ((tuatara.io:writing-refusal path :follow nil) :refused)
                                     ((delete-auto-save-files path) :deleted)
                                     (t :refused))))
                 (sb-ext:compare-and-swap (kept-copy-deletion kept) :deleting (and (eq outcome :refused) :waiting))
                 outcome))))
      (loop repeat 5
            for outcome = (attempt)
            while (and (eq outcome :refused) (not (tuatara.io:writing-refusal path :follow nil)))
            finally (return (eq outcome :deleted))))))

(defun delete-auto-save-copies (copies)
  "Delete those of COPIES, auto-saved copies, that are there, and the names kept
beside them (DELETE-AUTO-SAVE-FILES), their changes to be copied again where a
buffer still holds them (FORGET-COPY-WRITTEN), and have an open list of the
copies shown again. It goes on in the background when their drive is slow, or
links to evidence are looked for first (ONCE-COPIES-ANSWER); one written anew
meanwhile is not deleted (DELETE-UNWANTED-COPY)."
  (mapc #'forget-copy-written copies)
  (let ((going (loop for path in copies
                     for kept = (kept-copy path)
                     do (setf (kept-copy-newest kept) nil)
                     ;; a deletion asked before and yet to look sees to this one too
                     unless (eq :waiting (loop for was = (kept-copy-deletion kept)
                                               until (eq was (sb-ext:compare-and-swap (kept-copy-deletion kept)
                                                                                      was :waiting))
                                               finally (return was)))
                       collect kept)))
    (when going
      (once-copies-answer
       (lambda ()
         (unwind-protect (count-if #'delete-unwanted-copy going)
           (dolist (kept going)
             (sb-ext:compare-and-swap (kept-copy-deletion kept) :waiting nil))))
       (lambda (deleted)
         (when (and deleted (plusp deleted))
           (ignoring-errors-reported ("listing the auto-saves again")
             (refill-open-list "*Auto-saves*" 'auto-saves-mode))))))))

(defun delete-auto-save (buffer &optional copy)
  "Delete BUFFER's auto-saved copy, and its name kept beside it, when there is
one, and the copy made under the name its file had before, when it was
renamed or written as another file since (DELETE-AUTO-SAVE-COPIES), and those
of these in memory (AUTO-SAVE-MEMORY-DIRECTORY); COPY, an auto-saved copy, too
when given."
  (let* ((file (tuatara.buffer:buffer-file buffer))
         (files (remove nil (list (tuatara.buffer:buffer-local buffer 'auto-save-file)
                                  (and file (tuatara.io:native file)))))
         (directories (and files (remove nil (list (auto-save-directory) (auto-save-memory-directory))))))
    (delete-auto-save-copies
     (remove-duplicates (append (and copy (list copy))
                                (loop for directory in directories
                                      append (loop for file in files collect (auto-save-path file directory))))
                        :test #'string=)))
  (setf (tuatara.buffer:buffer-local buffer 'auto-save-written) nil
        (tuatara.buffer:buffer-local buffer 'auto-save-seen) nil
        (tuatara.buffer:buffer-local buffer 'auto-save-failed) nil
        (tuatara.buffer:buffer-local buffer 'auto-save-file) nil
        (tuatara.buffer:buffer-local buffer 'auto-save-for) nil))

(defun note-auto-save-file (buffer file)
  "Note that BUFFER's changes are auto-saved as those of FILE, a native name:
its file as it is now, kept as given too, so that a file not renamed since
is told at a glance (AUTO-SAVE-FOLLOW-FILE)."
  (setf (tuatara.buffer:buffer-local buffer 'auto-save-file) file
        (tuatara.buffer:buffer-local buffer 'auto-save-for) (tuatara.buffer:buffer-file buffer)))

(defun auto-save-follow-file (buffer)
  "When BUFFER's file has been given another name since its changes were
auto-saved, delete the copy made under the old name, for its changes to be
auto-saved under the new one. A file not given another file name since is
told without making its name again: nothing is made for each key typed."
  (let ((before (tuatara.buffer:buffer-local buffer 'auto-save-file))
        (file (tuatara.buffer:buffer-file buffer)))
    (when (and before (not (eq file (tuatara.buffer:buffer-local buffer 'auto-save-for)))
               (not (tuatara.buffer:buffer-local buffer 'auto-save-job)))
      (if (and file (equal before (tuatara.io:native file)))
          (setf (tuatara.buffer:buffer-local buffer 'auto-save-for) file)
          (progn (delete-auto-save-copies (list (auto-save-path before)))
                 (setf (tuatara.buffer:buffer-local buffer 'auto-save-written) nil
                       (tuatara.buffer:buffer-local buffer 'auto-save-file) nil
                       (tuatara.buffer:buffer-local buffer 'auto-save-for) nil))))))

(define-record (auto-save-job (:include tuatara.runtime:job)
                             (:constructor make-auto-save-job (buffer content copy))
                             (:copier nil))
  "BUFFER's text, CONTENT the number of the text it is, written to its
auto-saved copy at COPY in the background, a job."
  (content nil :documentation "The number of the text of the buffer of AUTO-SAVE-JOB that it writes.")
  (copy nil :documentation "The auto-saved copy AUTO-SAVE-JOB writes."))

(tuatara.runtime:define-job-words auto-save-job
  :doing "Auto-saving"
  :left-words "the auto-saved copy as it was"
  :at-exit :quiet)

(defmethod tuatara.runtime:job-holds-queue-p ((job auto-save-job))
  "False: other work on the buffer need not wait for its auto-save."
  nil)

(defmethod tuatara.runtime:job-shows-processing-p ((job auto-save-job))
  "False: an auto-save is not shown as work under way in the mode line."
  nil)

(defun write-auto-save (rope file copy)
  "Write ROPE, the text of a buffer visiting the native FILE, to COPY, its
auto-saved copy (AUTO-SAVE-PATH), for you alone, and FILE's name beside it
when COPY's name cannot hold it: these two files without waiting for a look for
links to evidence directories (TUATARA.IO:WITH-FILE-AT-ONCE)."
  (tuatara.io:with-file-at-once (copy)
    (tuatara.io:write-text-file rope copy :expected :any :follow-links nil :mode (constantly #o600)))
  (when (nth-value 1 (tuatara.io:path-file-name file))
    (let ((name (concatenate 'string copy ".path")))
      (tuatara.io:with-file-at-once (name)
        (tuatara.io:write-private-file name file)))))

(defparameter *auto-save-wait* 30
  "The most seconds the auto-saved copies are waited for as the editor is left
\(AUTO-SAVE-EVERY-CHANGE), and that writing one waits for a look for links to
evidence directories.")

(defun start-auto-save (buffer)
  "Write BUFFER's text as it is now to its auto-saved copy, a job in the
background: not when the copy is to be gone, or to hold a newer text, by the
time it would be written (KEPT-COPY-NEWEST)."
  (let* ((rope (tuatara.text:version-rope (tuatara.buffer:buffer-version buffer)))
         (file (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
         (directory (auto-save-directory))
         (copy (auto-save-path file directory))
         (kept (kept-copy copy)) (seconds *auto-save-wait*)
         (job (make-auto-save-job buffer (tuatara.buffer:buffer-content-number buffer) copy)))
    (setf (tuatara.buffer:buffer-local buffer 'auto-save-job) job
          (tuatara.buffer:buffer-local buffer 'auto-save-seen) nil)
    (setf (kept-copy-newest kept) job)
    (note-auto-save-file buffer file)
    (tuatara.runtime:start-job-thread
     job
     (lambda (job)
       ;; there already as a rule (MAKE-AUTO-SAVE-DIRECTORY); made for this one file otherwise
       (let ((*evidence-writing-wait* seconds))
         (tuatara.io:with-file-at-once (copy) (tuatara.io:ensure-private-directory directory)))
       (sb-thread:with-mutex ((kept-copy-lock kept))
         (when (eq job (kept-copy-newest kept)) (write-auto-save rope file copy))))
     :name "tuatara auto-save")))

(defun auto-save-every-change (&key asking (seconds *auto-save-wait*))
  "Write the changes not saved of every buffer that may be auto-saved
\(AUTO-SAVE-WANTED-P) to its auto-saved copy now (START-AUTO-SAVE), those whose
copy holds them already left as they are (COPIES-KEPT), so that
\\[recover-file] takes them back however the editor ends next. They are waited
for, SECONDS at most in all, as a drive may not answer; with ASKING, where
someone can be asked, the editor reads keys meanwhile and \\`C-g' ends the
waiting. Two values: how many were written, and the buffers whose changes are
now in their copies, without that of one that could not be written, was not
written in time, or is in memory alone (COPY-IN-MEMORY-P)."
  (let* ((deadline (tuatara.runtime:deadline-in seconds)) (going t)
         (changed (remove-if-not (lambda (buffer)
                                   (and (tuatara.buffer:buffer-modified-p buffer) (auto-save-wanted-p buffer)))
                                 tuatara.buffer:*buffers*))
         (kept (copies-kept changed (min seconds tuatara.runtime:*stop-wait*) :asking asking))
         (due (set-difference changed kept)))
    (flet ((job (buffer) (tuatara.buffer:buffer-local buffer 'auto-save-job))
           (await (jobs)
             (flet ((over-p () (or (notany #'tuatara.runtime:job-running-p jobs)
                                   (not (plusp (tuatara.runtime:seconds-left deadline))))))
               (when going
                 (if asking
                     (setf going (wait-until-interruptibly #'over-p :message "Auto-saving the changes"))
                     (loop until (over-p) do (sleep 1/100)))))))
      ;; an older text still being written in the background must not come after this one
      (await (remove nil (mapcar #'job due)))
      (let ((begun (loop for buffer in due
                         unless (or (not going) (and (job buffer) (tuatara.runtime:job-running-p (job buffer))))
                           ;; a copy written before and not found there now is not taken for this one
                           do (setf (tuatara.buffer:buffer-local buffer 'auto-save-written) nil)
                              (ignoring-errors-reported ("auto-saving ~a" (tuatara.buffer:buffer-name buffer))
                                (start-auto-save buffer))
                           and collect buffer)))
        (let ((jobs (remove nil (mapcar #'job begun))))
          (await jobs)
          (tuatara.runtime:take-in-jobs (lambda (job) (member job jobs))))
        (let ((written (and begun (not (copy-in-memory-p (auto-save-directory)))
                            (remove-if-not #'text-copied-p begun))))
          (values (length written) (append written kept)))))))

(defmethod tuatara.runtime:job-take-in ((job auto-save-job))
  "Note the copy written, or that it was not, saying why the first time it
fails after one written; one deleted since, or to hold a newer text, counts as
not written. When the buffer has nothing to save, the copy the job wrote is
deleted: the buffer was saved meanwhile, perhaps as another file, or killed."
  (let ((buffer (auto-save-job-buffer job))
        (newest (eq job (kept-copy-newest (kept-copy (auto-save-job-copy job))))))
    (when (and newest (not (tuatara.buffer:buffer-modified-p buffer)))
      (delete-auto-save buffer (auto-save-job-copy job)))
    (when (and (live-buffer-p buffer) (eq (tuatara.buffer:buffer-local buffer 'auto-save-job) job))
      (setf (tuatara.buffer:buffer-local buffer 'auto-save-job) nil)
      (case (auto-save-job-status job)
        (:done (setf (tuatara.buffer:buffer-local buffer 'auto-save-written)
                     (and newest (tuatara.buffer:buffer-modified-p buffer) (auto-save-job-content job))
                     (tuatara.buffer:buffer-local buffer 'auto-save-failed) nil)
               (refill-open-list "*Auto-saves*" 'auto-saves-mode))
        (:failed (unless (tuatara.buffer:buffer-local buffer 'auto-save-failed)
                   (message "~a could not be auto-saved: ~a" (tuatara.buffer:buffer-name buffer)
                            (or (tuatara.runtime:job-error job) "it ended unexpectedly")))
                 ;; when, in internal time units: tried again once the longest wait is over
                 (setf (tuatara.buffer:buffer-local buffer 'auto-save-failed) (get-internal-real-time)))))))

(defmethod tuatara.runtime:host-job-waits-p ((host defaults-host) (job auto-save-job))
  "Never: a copy written is noted also while a question about its buffer waits,
as the buffer is not changed by it."
  nil)

(defvar *auto-save-directory-made* (list :none)
  "The values of *AUTO-SAVE-DIRECTORY* and *STATE-DIRECTORY*, a cons, for which
the directory of the auto-saved copies was last made.")

(defun make-auto-save-directory ()
  "Have the directory of the auto-saved copies made, for you alone, on a thread
of its own, as the editor starts and when a setting names another
\(AUTO-SAVE-DIRECTORY), so that it is there before the first copy is written."
  (unless (or (null *auto-save*)
              (and (eq (car *auto-save-directory-made*) *auto-save-directory*)
                   (eq (cdr *auto-save-directory-made*) *state-directory*)))
    (setf *auto-save-directory-made* (cons *auto-save-directory* *state-directory*))
    (let ((directory (auto-save-directory)))
      (tuatara.runtime:make-guarded-thread
       (lambda ()
         (ignoring-errors-reported ("making the directory of the auto-saved copies, ~a" directory)
           (tuatara.io:ensure-private-directory directory)))
       :name "tuatara auto-save directory"))))

(defun copy-changes-apart (buffer)
  "Write BUFFER's text, as it last was whole, to its auto-saved copy from a thread
that is not the editor's, for when that is not heard. Once written, two values:
the mark this writing left as the newest of the copy (KEPT-COPY-NEWEST), the
same for as long as nothing has asked for another text or for the copy to be
gone; and true when the copy keeps it (COPY-IN-MEMORY-P). NIL, nothing written,
when either was asked for meanwhile, or BUFFER was saved, visits another file or
may not be copied (AUTO-SAVE-WANTED-P)."
  (let* ((file (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
         (directory (auto-save-directory)) (copy (auto-save-path file directory)) (kept (kept-copy copy))
         (mark (list :apart)))
    (when (tuatara.buffer:buffer-modified-p buffer)
      ;; before the text is read: an older one still to be written, and a deletion asked before, find it and do nothing
      (setf (kept-copy-newest kept) mark)
      (let ((rope (tuatara.text:version-rope (tuatara.buffer:buffer-version buffer))) (saved nil))
        (tuatara.io:with-file-at-once (copy) (tuatara.io:ensure-private-directory directory))
        (multiple-value-prog1
            (sb-thread:with-mutex ((kept-copy-lock kept))
              (cond ((not (eq mark (kept-copy-newest kept))) nil)
                    ;; saved meanwhile: a deletion that found the mark is made up for
                    ((not (tuatara.buffer:buffer-modified-p buffer))
                     (setf (kept-copy-newest kept) nil saved t)
                     nil)
                    ;; asked after the text is read: one kept from the disk is marked so before it is in its buffer
                    ((and (auto-save-wanted-p buffer)
                          (string= file (tuatara.io:native (tuatara.buffer:buffer-file buffer))))
                     (write-auto-save rope file copy)
                     (values mark (not (copy-in-memory-p copy))))))
          (when saved (delete-unwanted-copy kept)))))))

(defun auto-save-tick (editor)
  "Auto-save the buffers whose changes not saved are due (*AUTO-SAVE-IDLE*,
*AUTO-SAVE-INTERVAL*), each a job (START-AUTO-SAVE); the seconds until the
next is due, T while one is written, or NIL. A buffer whose auto-save failed
is tried again once *AUTO-SAVE-INTERVAL* has gone by since, its text changed
or not, so that a failure that has passed (a full disk given room) leaves no
change uncopied."
  (declare (ignore editor))
  (let ((now (get-internal-real-time))
        (idle (round (* *auto-save-idle* internal-time-units-per-second)))
        (interval (round (* *auto-save-interval* internal-time-units-per-second)))
        (soonest nil) (writing nil))
    (make-auto-save-directory)
    (dolist (buffer tuatara.buffer:*buffers*)
      (auto-save-follow-file buffer)
      (cond ((tuatara.buffer:buffer-local buffer 'auto-save-job) (setf writing t))
            ((and (tuatara.buffer:buffer-modified-p buffer) (auto-save-wanted-p buffer))
             (let ((content (tuatara.buffer:buffer-content-number buffer))
                   (seen (tuatara.buffer:buffer-local buffer 'auto-save-seen))
                   (failed (tuatara.buffer:buffer-local buffer 'auto-save-failed)))
               (unless (eql content (tuatara.buffer:buffer-local buffer 'auto-save-written))
                 ;; SEEN: the text's number, when it changed last, and when the first change not yet copied was
                 ;; made, in internal time units; changed in place as the text changes
                 (cond ((null seen)
                        (setf seen (list content now now)
                              (tuatara.buffer:buffer-local buffer 'auto-save-seen) seen))
                       ((not (eql (first seen) content))
                        (setf (first seen) content (second seen) now)))
                 (let ((due (max (min (+ (second seen) idle) (+ (third seen) interval))
                                 (if failed (+ failed interval) 0))))
                   (if (>= now due)
                       (progn (start-auto-save buffer) (setf writing t))
                       (setf soonest (if soonest (min soonest (- due now)) (- due now))))))))))
    (or writing (and soonest (values (ceiling soonest internal-time-units-per-second))))))

(defvar *directories-told* '()
  "The entries of TUATARA.IO:*DIRECTORIES-IN-MEMORY* said to be there
\(TELL-DIRECTORIES-IN-MEMORY).")

(defvar *directories-looked-for* nil
  "The thread looking whether the drives of *DIRECTORIES-TOLD* are there again,
and when it was begun, in internal time units, a cons; NIL before the first.")

(defun look-for-directories-again ()
  "Have the drives of the directories kept in memory looked for again, on a
thread of its own as they may not answer, once five seconds have gone by since
it was last done and that is over."
  (when (or (null *directories-looked-for*)
            (and (not (sb-thread:thread-alive-p (car *directories-looked-for*)))
                 (> (tuatara.runtime:seconds-since (cdr *directories-looked-for*)) 5)))
    (let ((settings (mapcar #'first *directories-told*)))
      (setf *directories-looked-for*
            (cons (tuatara.runtime:make-guarded-thread
                   (tuatara.runtime:carry-settings
                    settings
                    (lambda ()
                      (dolist (setting settings)
                        (when (symbol-value setting)
                          (ignoring-errors-reported ("looking for the directory of ~(~a~)" setting)
                            (tuatara.io:chosen-directory setting nil))))))
                   :name "tuatara directories looked for")
                  (get-internal-real-time))))))

(defun tell-directories-in-memory (editor)
  "Tick function (*TICK-FUNCTIONS*): say once when a directory a setting names is
not there, or its drive answers no more, so that its files are kept in memory
\(TUATARA.IO:DIRECTORIES-IN-MEMORY-WORDS), that changes not saved are then not
kept, and how to have them kept on this computer; and once when it is there
again, the changes then copied there anew. Five seconds while one is in memory,
else NIL."
  (declare (ignore editor))
  (when (or tuatara.io:*directories-in-memory* *directories-told*)
    (let* ((kept (remove-if-not #'tuatara.io:directory-in-memory-p tuatara.io:*directories-in-memory* :key #'first))
           (gone (remove-if (lambda (entry) (member entry *directories-told*)) kept))
           (back (remove-if (lambda (entry) (member (first entry) kept :key #'first)) *directories-told*)))
      (setf *directories-told* kept)
      (when gone
        (message "~{~a~^; ~}~@[. ~a~]" (tuatara.io:directories-in-memory-words gone)
                 (and *auto-save* (null *auto-save-directory*) (assoc '*state-directory* gone)
                      (format nil "Changes not saved count as not kept meanwhile: set *auto-save-directory* to ~s ~
                                   to have them copied on this computer"
                              (abbreviated-path
                               (concatenate 'string (first (tuatara.io:standard-own-directories)) "auto-save/"))))))
      (dolist (entry back)
        ;; one whose setting was changed is no news
        (when (eq (symbol-value (first entry)) (fourth entry))
          (when (eq (first entry) '*state-directory*)
            (dolist (buffer tuatara.buffer:*buffers*)
              (setf (tuatara.buffer:buffer-local buffer 'auto-save-written) nil
                    (tuatara.buffer:buffer-local buffer 'auto-save-seen) nil)))
          (message "~a (~(~a~)) is there again, and used" (second entry) (first entry))))
      (when kept
        (look-for-directories-again)
        5))))

(defun copies-lost-words ()
  "Why the changes of buffers left are not kept by their auto-saved copies, for
the details of a question."
  (let ((directory (auto-save-directory)))
    (if (copy-in-memory-p directory)
        (format nil "Their auto-saved copies are in memory alone, in ~a, gone once you log out: ~a ~
                     (*state-directory*) is not there"
                directory *state-directory*)
        (format nil "They could not be written to auto-saved copies either, in ~a" (abbreviated-path directory)))))

(defun auto-save-newer-look (buffer)
  "A function of none, for any thread, giving AUTO-SAVE-NEWER-P of BUFFER's file
as a list: NIL, or the copy, when it was written, and its size in octets. The
newest is taken of the copy and the one in memory, written while the drive of
the copies was not there (AUTO-SAVE-MEMORY-DIRECTORY)."
  (let* ((file (tuatara.buffer:buffer-file buffer)) (name (and file (tuatara.io:native file)))
         (copies (and file (loop for directory in (list (auto-save-directory) (auto-save-memory-directory))
                                 when directory collect (auto-save-path name directory)))))
    (lambda ()
      (let ((newest nil))
        (dolist (copy copies newest)
          (multiple-value-bind (newer time) (auto-save-newer-p name copy)
            (when (and newer (or (null newest) (> time (second newest))))
              (setf newest (list newer time (tuatara.io:path-size newer))))))))))

(defun auto-save-newer-p (file copy)
  "COPY, the auto-saved copy of the native FILE, when there is one changed later
than the file, with when it was written (a universal time) as a second value;
NIL otherwise."
  (let ((copy-stamp (tuatara.io:path-stamp copy))
        (file-stamp (tuatara.io:path-stamp file)))
    (when (and copy-stamp
               (or (null file-stamp) (> (tuatara.io:stamp-mtime copy-stamp) (tuatara.io:stamp-mtime file-stamp))))
      (values copy (mtime-universal-time (tuatara.io:stamp-mtime copy-stamp))))))

(defun auto-save-visited (buffer)
  "Say, when BUFFER's file was just visited, that an auto-saved copy holds
changes newer than it; said a little later when their drive is slow."
  (unless (tuatara.io:safe-visit-p buffer)
    (once-copies-answer (auto-save-newer-look buffer)
                        (lambda (newer)
                          (when (and newer (live-buffer-p buffer))
                            (message "~a has changes auto-saved ~a, newer than the file: \\[recover-file] takes them"
                                     (tuatara.buffer:buffer-name buffer) (short-time-words (second newer))))))))

(defun wait-for-newer-copy (buffer)
  "What AUTO-SAVE-NEWER-LOOK gives of BUFFER's file, waited for while the editor
reads keys (WAIT-FOR-LOOK)."
  (wait-for-look (auto-save-newer-look buffer)
                 (format nil "Looking for ~a's auto-saved changes" (tuatara.buffer:buffer-name buffer))))

(define-command recover-file (:cursors :once)
  "Take into the current buffer the changes auto-saved for its file (*AUTO-SAVE*)
after asking, as one edit: \\[undo] takes it back, a save writes it to the file.
A copy larger than *AUTO-SAVE-SIZE-LIMIT*, made while it was higher, is
recovered too, the question saying its size. For a buffer whose file has no
auto-saved copy newer than it, says so."
  (let ((buffer (current-buffer)))
    (cond ((null (tuatara.buffer:buffer-file buffer)) (message "~a visits no file" (tuatara.buffer:buffer-name buffer)))
          ((tuatara.io:safe-visit-p buffer) (message "~a is opened safely: nothing is recovered into it"
                                                     (tuatara.buffer:buffer-name buffer)))
          ((buffer-read-only-p buffer) (message "~a is read-only: \\[read-only-mode] first"
                                                (tuatara.buffer:buffer-name buffer)))
          (t (destructuring-bind (&optional copy time size) (wait-for-newer-copy buffer)
               (cond ((null copy) (message "~a has no auto-saved changes newer than its file"
                                           (tuatara.buffer:buffer-name buffer)))
                     ((y-or-n-p* (format nil "Recover ~a from its auto-saved changes?"
                                         (tuatara.buffer:buffer-name buffer))
                                 :details (format nil "Auto-saved ~a, ~a~@[, over the ~a of ~
                                                       *auto-save-size-limit*~]."
                                                  (short-time-words time) (octets-words size)
                                                  (and (> size *auto-save-size-limit*)
                                                       (octets-words *auto-save-size-limit*))))
                      (recover-in-background buffer copy (max size *auto-save-size-limit*)))
                     (t (message "Nothing recovered"))))))))

(defun recover-in-background (buffer copy limit)
  "Read COPY, BUFFER's auto-saved changes, on a thread of its own, no more than
LIMIT octets, then put it in BUFFER as one edit on the editor's thread: unless
BUFFER was killed or changed meanwhile, or COPY grew past LIMIT, which is
said."
  (let ((before (tuatara.buffer:buffer-text buffer)))
    (message "Reading ~a's auto-saved changes..." (tuatara.buffer:buffer-name buffer))
    (tuatara.runtime:make-guarded-thread
     (lambda ()
       (let ((octets (handler-case
                         (tuatara.io:file-octets copy :limit limit)
                       (error (e) (princ-to-string e)))))
         (defer-action
          (lambda ()
            (cond ((not (live-buffer-p buffer)))
                  ((stringp octets) (message "Nothing recovered: ~a" octets))
                  ((not (eq before (tuatara.buffer:buffer-text buffer)))
                   (message "Nothing recovered: ~a changed meanwhile" (tuatara.buffer:buffer-name buffer)))
                  (t (tuatara.buffer:widen-buffer buffer)
                     (tuatara.buffer:buffer-replace buffer 0 (tuatara.buffer:buffer-size buffer) octets)
                     (setf (tuatara.buffer:buffer-point buffer) 0)
                     (message "~a recovered: \\[save-buffer] saves it, \\[undo] takes it back"
                              (tuatara.buffer:buffer-name buffer))))))))
     :name "tuatara recovering")))

(defun auto-save-reverted (buffer)
  "Delete the copy BUFFER auto-saved of its changes, about to be thrown away by
reading its file again; a copy it did not write itself is kept. NIL, nothing
to say."
  (when (tuatara.buffer:buffer-local buffer 'auto-save-file)
    (delete-auto-save buffer))
  nil)

(defun auto-save-killed (buffer)
  "Delete the auto-saved copy of BUFFER, being killed, when it has nothing to save."
  (unless (tuatara.buffer:buffer-modified-p buffer)
    (delete-auto-save buffer)))

(defun auto-save-name-file-p (name)
  "True when NAME, an entry of the auto-save directory, is the file holding
the full name of a file whose copy's name is shortened (AUTO-SAVE-PATH), not
a copy: it ends in .path and holds the ~ only a shortened name has."
  (and (uiop:string-suffix-p name ".path") (shortened-copy-p name)))

(defun auto-save-copies ()
  "The auto-saved copies there are, newest first, each a plist: :COPY, its path;
:FILE, the file it is of; :TIME, when it was written (a universal time);
:SIZE, its octets; :STATE, :NEWER (than the file), :OLDER or :GONE (the file
is not there). Those in memory (AUTO-SAVE-MEMORY-DIRECTORY) are among them."
  (sort (loop for directory in (remove-duplicates (remove nil (list (auto-save-directory) (auto-save-memory-directory)))
                                                  :test #'string=)
              when (tuatara.io:path-stamp directory :failure nil) append (auto-save-copies-in directory))
        #'> :key (lambda (copy) (getf copy :time))))

(defun auto-save-copies-in (directory)
  "The auto-saved copies in DIRECTORY, a native name ending in /, as
AUTO-SAVE-COPIES gives them, in no order."
  (let ((copies '()))
    (loop for (name nil nil own stamp) in (and directory (ignoring-errors-reported ("listing ~a" directory)
                                                           (tuatara.io:directory-entries directory :stamps t)))
          for copy = (concatenate 'string directory name)
          do (when (and stamp (eq own :regular) (not (auto-save-name-file-p name)))
               (let* ((named (and (shortened-copy-p name) (concatenate 'string copy ".path")))
                      (file (if (and named (tuatara.io:path-stamp named :failure nil))
                                (ignoring-errors-reported ("reading ~a" named)
                                  (string-right-trim '(#\Newline) (tuatara.io:file-text named)))
                                (ignoring-errors-reported ("reading the name ~a" name)
                                  (tuatara.io:percent-decoded name))))
                      (file-stamp (and file (tuatara.io:path-stamp file :failure nil))))
                 (when (and file (plusp (length file)) (char= (char file 0) #\/))
                   (push (list :copy copy :file file :time (mtime-universal-time (tuatara.io:stamp-mtime stamp))
                               :size (tuatara.io:stamp-size stamp)
                               :state (cond ((null file-stamp) :gone)
                                            ((> (tuatara.io:stamp-mtime stamp) (tuatara.io:stamp-mtime file-stamp))
                                             :newer)
                                            (t :older)))
                         copies)))))
    (sort copies #'> :key (lambda (c) (getf c :time)))))

(define-major-mode auto-saves-mode sectioned-list-mode
  "The auto-saved copies there are (\\[auto-saves-manager]), in sections: those
newer than their file, those older, those whose file is gone. Each has a line
with its mark, when it was written, how large it is and the file. The list
is shown again as copies are written and deleted.
\\<auto-saves-mode>\\[list-visit] opens the file on the line and offers to
take its changes in; on a heading it folds or unfolds the section,
\\[list-fold-heading] folds it. \\[list-mark-entry] marks a copy (>),
\\[list-mark-for-deletion] marks it for deletion (D), \\[list-unmark-entry]
unmarks it, \\[list-unmark-all] unmarks them all. \\[list-delete-marked]
deletes the marked copies (the one on the line when none is),
\\[list-execute] those marked for deletion, after asking, their files not
touched. \\[list-toggle-preview] shows the copy on the line beside the list,
read only. \\[revert-buffer] lists them again, and \\[quit-window] closes."
  :lighter "Auto-saves" :interactive nil)

(defvar *auto-saves-keymap* (mode-keymap 'auto-saves-mode)
  "Keys of the list of auto-saved copies (auto-saves-mode's keymap).")

(defparameter *auto-saves-columns*
  '((" M" :width 2) ("Written" :width 16) ("Size" :width 9 :right t :elide nil) ("File"))
  "The columns of the list of auto-saved copies, as TABLE-HEADING-PIECES takes
them: the mark (> or D), when a copy was written, its size, and the file.")

(defparameter *auto-save-sections*
  '((:newer . "Newer than the file") (:older . "Older than the file") (:gone . "The file is gone"))
  "The sections of the list of auto-saved copies in order, each a state of a
copy against its file and the heading of its section.")

(defun auto-saves-show (buffer &optional (point :first-entry))
  "Fill BUFFER, the list of auto-saved copies, point on the first copy, or
with POINT :keep on the line it was on, marks kept on the copies still there; a copy
newer than its file in :warning, the file of a marked one in its mark's face.
The copies are looked at on a thread of their own (AUTO-SAVE-COPIES,
SHOW-LIST-FROM-THREAD), and BUFFER filled once they are."
  (show-list-from-thread buffer "Listing the auto-saved copies..."
                         (lambda (wanted) (declare (ignore wanted)) (auto-save-copies))
                         (lambda (copies) (auto-saves-fill buffer copies point))
                         :settings '(*auto-save-directory*)))

(defun auto-saves-fill (buffer copies point)
  "Fill BUFFER, the list of auto-saved copies, with COPIES (AUTO-SAVE-COPIES),
point as AUTO-SAVES-SHOW says."
  (render-table-list
   buffer *auto-saves-columns*
   (group-sections copies (lambda (copy) (if (member (getf copy :state) '(:newer :older)) (getf copy :state) :gone))
                   :order (lambda (a b) (< (position a *auto-save-sections* :key #'car)
                                           (position b *auto-save-sections* :key #'car))))
   (lambda (copy mark section)
     (declare (ignore section))
     (let ((face (and (eq (getf copy :state) :newer) :warning)))
       (list (list-mark-sign mark)
             (cons (short-time-words (getf copy :time)) face)
             (cons (octets-words (getf copy :size)) face)
             (cons (abbreviated-path (getf copy :file)) (or (list-mark-face mark) face)))))
   :sections t :section-title (lambda (state) (cdr (assoc state *auto-save-sections*)))
   :section-face (lambda (state) (and (eq state :newer) :warning))
   :marked-by (lambda (copy section) (declare (ignore section)) (auto-save-copy-key copy))
   :after (list (format nil
                        "~%Auto-saved changes in ~a: ~d~%"
                        (abbreviated-path (auto-save-directory))
                        (length copies)))
   :point point
   :refill (lambda (buffer) (auto-saves-show buffer :keep))))

(defun auto-save-copy-key (copy)
  "What a mark on COPY, one of AUTO-SAVE-COPIES, in their list is kept by: the
copy's path."
  (getf copy :copy))

(define-command auto-saves-manager (:cursors :once)
  "List the auto-saved copies of changes not saved (*AUTO-SAVE-DIRECTORY*), the
newest first, those newer than their file in a section before the rest: after a
crash or a quit without saving, what can be taken back. There
\\<auto-saves-mode>\\[list-visit] opens the file on the line and offers to take
its changes in (\\[recover-file]), \\[list-delete-marked] deletes the marked
copies or the one on the line."
  (let ((buffer (buffer-in-mode "*Auto-saves*" 'auto-saves-mode)))
    (show-buffer buffer)
    (auto-saves-show buffer)))

(defmethod list-entry-noun ((mode auto-saves-mode))
  "An auto-saved copy."
  "auto-save")

(defmethod preview-entry ((mode auto-saves-mode) list copy)
  "The auto-saved COPY itself beside the list, opened safely: read only, its
text as it is, nothing in it run."
  (declare (ignore list))
  (multiple-value-bind (buffer existing) (tuatara.io:visit-file (getf copy :copy) :safe t)
    (values buffer (not existing))))

(defmethod visit-entry ((mode auto-saves-mode) list copy other)
  "Open the file of COPY and offer to take its changes in (\\[recover-file]); a
file no longer there is opened as a new one. With OTHER in another window."
  (declare (ignore list))
  (visit-path (getf copy :file) :show (lambda (b) (if other (pop-to-buffer b :other t) (show-buffer b))))
  (if (wait-for-newer-copy (current-buffer))
      (recover-file)
      (message "The copy is older than ~a: nothing to take in" (abbreviated-path (getf copy :file)))))

(defmethod delete-entries ((mode auto-saves-mode) list keys mark)
  "Delete the auto-saved copies, after asking; their files are not touched."
  (declare (ignore mark))
  (let ((copies (list-entries-of list keys)))
    (if (ask-list-question (yes-or-no-p*)
          (list-question "Delete the auto-saved changes of" "file" copies :the nil
                         :name-of (lambda (copy) (tuatara.io:native-file-name (getf copy :file)))
                         :details (format nil "~a~@[~%~%Open here with changes not saved, copied again soon: ~a~]"
                                          (names-shown copies :name-of (lambda (copy)
                                                                         (abbreviated-path (getf copy :file))))
                                          (let ((mine (auto-saves-in-use)))
                                            (names-shown (remove-if-not (lambda (copy)
                                                                          (member (auto-save-copy-key copy) mine
                                                                                  :test #'string=))
                                                                        copies)
                                                         :name-of (lambda (copy)
                                                                    (tuatara.io:native-file-name
                                                                     (getf copy :file))))))))
        (progn (delete-auto-save-copies (loop for copy in copies collect (getf copy :copy)))
               (unmark-list list)
               (message "Deleted ~d auto-saved cop~:@p" (length copies)))
        (message "Kept"))))

(defvar *auto-saves-counting* nil
  "The GATHERING counting in the background, as the editor starts, the files
whose auto-saved changes are newer than them (AUTO-SAVES-STARTUP-NOTICE).")

(defun auto-saves-startup-notice (editor)
  "Tick function: say once, as the editor starts, how many files have
auto-saved changes newer than them, and how to see them
\(\\[auto-saves-manager]); they are counted in the background, so that a file
on a drive not answering cannot hold the start up. :WAITING while they are
counted, the counting waking the editor (*TICK-FUNCTIONS*)."
  (declare (ignore editor))
  (let ((counting *auto-saves-counting*))
    (cond ((null counting)
           (setf *auto-saves-counting*
                 (start-gathering "tuatara auto-saves counted"
                                  (tuatara.runtime:carry-settings
                                   '(*auto-save-directory*)
                                   (lambda (give cancel)
                                     (declare (ignore cancel))
                                     (funcall give (count :newer (ignoring-errors-reported ("listing the auto-saves")
                                                                   (auto-save-copies))
                                                          :key (lambda (c) (getf c :state))))))))
           :waiting)
          ((not (gathering-done counting)) :waiting)
          (t
           (setf *tick-functions* (remove 'auto-saves-startup-notice *tick-functions*)
                 *auto-saves-counting* nil)
           (let ((newer (or (first (take-gathered counting)) 0)))
             (when (plusp newer)
               (message "~d file~:p ~:*~[~;has~:;have~] changes auto-saved and not saved: ~
                         \\[auto-saves-manager] lists them"
                        newer)))
           nil))))

(defun auto-save-at-exit (editor)
  "Write the changes not saved as auto-saved copies (AUTO-SAVE-EVERY-CHANGE) as
EDITOR ends however it stopped, its terminal gone or hung up as well as
\\[save-buffers-kill-editor] answered n, so that \\[recover-file] takes them
back. Those being deleted, their changes saved, are waited for a moment
\(TUATARA.RUNTIME:*STOP-WAIT*). Returns the buffers whose copies keep their
changes."
  (declare (ignore editor))
  (multiple-value-bind (written kept) (auto-save-every-change)
    (loop with deadline = (tuatara.runtime:deadline-in tuatara.runtime:*stop-wait*)
          until (or (not (copies-going-p)) (not (plusp (tuatara.runtime:seconds-left deadline))))
          do (sleep 1/100))
    (when (plusp written)
      (tuatara.runtime:debug-report :file "The editor stopped: ~d buffer~:p with changes auto-saved" written))
    kept))

(defun install-auto-save ()
  "Have buffers' changes not saved auto-saved (*AUTO-SAVE*), their copies
deleted on a save, written as the editor stops however it stops, a file whose
copy is newer said so when visited, and how many have newer copies said as the
editor starts; bind the keys of their list, \\`P' showing the copy on the
line beside it. The scratch buffers' text is kept with them when
*SCRATCH-TEXT-KEPT* says so (INSTALL-SCRATCH-TEXTS)."
  (setf *auto-saves-counting* nil)
  (setf *directories-told* '() *directories-looked-for* nil)
  (pushnew 'tell-directories-in-memory *tick-functions*)
  (pushnew 'auto-save-tick *tick-functions*)
  (pushnew 'changes-at-exit *exit-functions*)
  (install-scratch-texts)
  (pushnew 'delete-auto-save *after-save-functions*)
  (pushnew 'auto-save-reverted *before-reload-functions*)
  (pushnew 'auto-save-visited tuatara.buffer:*find-file-functions*)
  (pushnew 'auto-save-killed tuatara.buffer:*kill-buffer-functions*)
  (when *auto-save* (pushnew 'auto-saves-startup-notice *tick-functions*))
  (entry-list-keys 'auto-saves-mode "the list of auto-saved copies")
  (entry-preview-keys 'auto-saves-mode "the list of auto-saved copies (\\[auto-saves-manager])"))

(commands-for-mode 'auto-saves-mode "the list of auto-saved copies (\\[auto-saves-manager])" 'list-visit)
