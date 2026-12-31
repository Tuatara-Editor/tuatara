;;;; lisp/files/files.lisp --- Saving with care, files changed on disk, reverting.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The commands' side of tuatara.io. A save runs on a thread of its
;;;; own and is waited for briefly: a small file is written before you notice,
;;;; a large one carries on in the background with its progress in the mode
;;;; line while you work. Saving asks before overwriting a file another program
;;;; changed, a write-protected file, or another file by saving as. The
;;;; command loop's ticks take in finished saves and snapshots, and keep a
;;;; watcher thread told of the visited files: inotify tells it what happens to
;;;; them (files on network file systems it looks at every two seconds), so that
;;;; the editor hears of a change at once without looking for it, and no file
;;;; server that stops answering can hold the editor up. A file changed on disk
;;;; is said and shown in the mode line, many at once in one message; a buffer
;;;; whose text can no longer be trusted is made read-only; M-x revert-buffer
;;;; reads the file again, keeping point on the same text. With
;;;; *reload-changed-files*, or M-x follow-file for one buffer, a buffer keeps
;;;; up by itself: what a growing file gains is added (tail -f), and a file
;;;; rewritten is read again when the buffer has no changes of its own. Killing
;;;; a buffer being saved, or leaving the editor while saves run, asks and
;;;; waits for them.

(in-package #:tuatara.defaults)

(defvar *save-wait* 1/2
  "Seconds a save is waited for before it carries on in the background, with
its progress in the mode line.")

(define-setting *reload-changed-files* nil
  "Whether every buffer keeps up with its file on disk by itself.
What another program appends to the file is added to the buffer at once, even
one with changes of its own. With point at the end, it stays at the end, as
tail -f has it. A file rewritten is read again when the buffer has no changes
of its own, point and the window staying on the same text, and one undo takes
that back. When it is rewritten again and again with nothing of yours between,
undo keeps two texts: the one before the last reading, and before that the one
from before them all. \\[follow-file] chooses for one buffer.
- t: buffers keep up by themselves.
- nil: the mode line and echo area say the file changed, and \\[revert-buffer]
  reads it again. This is the standard."
  :values boolean)

(defvar *save-refusals* '()
  "Functions called with a buffer about to be saved: one returning a string
refuses the save, and the string is said. Work still writing into the buffer
adds one here, so that it is never saved half done.")

(defvar *save-agreements* '()
  "Functions called with a buffer about to be saved to its own file, and true when
nothing may be asked: one that asks what its save would lose, and returns NIL when the
answer is no, having said that the buffer is not saved. True lets the save go on.")

(defvar *before-reload-functions* '()
  "Functions called with a buffer whose text is about to be read again from
its file, replacing what it holds. One that returns a string has it said with
what reading again says.")

(defvar *after-reload-functions* '()
  "Functions called with a buffer whose text was just read again from its file.")

(defvar *saves-as* '()
  "Background saves that give their buffer a new file, whose buffer takes the
file's name when they are done.")

(defvar *save-continuations* '()
  "The saves under way whose command goes on once they are done, each (JOB .
THEN): THEN, a function of the buffer, runs as the next command once JOB has
saved it (SAVE-BUFFER-WITH-CARE's THEN).")

(defun save-reason-told-to-all (failed jobs)
  "Why FAILED, those of JOBS, saves written together, that failed with one error,
did, in words that every client may read: what the error says; but when one of
FAILED is of an encrypted file, or the error names such a one of JOBS, the reason
alone, and not even that when it names a file."
  (let ((error (some #'tuatara.io:save-job-error failed))
        (encrypted (remove-if-not #'encrypted-buffer-p jobs :key #'tuatara.io:save-job-buffer)))
    (flet ((names-one-p (words)
             (some (lambda (job) (search (tuatara.io:native-file-name (tuatara.io:save-job-path job)) words))
                   encrypted)))
      (if (or (intersection failed encrypted) (and error (names-one-p error)))
          (let ((reason (some #'tuatara.io:save-job-reason failed)))
            (if (or (null reason) (find #\/ reason) (names-one-p reason)) "it could not be written" reason))
          error))))

(defun joint-save-words (jobs)
  "How JOBS, saves written together (TUATARA.IO:START-SAVES) and all ended, went, in words:
which files were written, which not and why, encrypted ones counted (BUFFERS-TOLD-TO-ALL)
and no file named in the reason when it may be one of them (SAVE-REASON-TOLD-TO-ALL)."
  (labels ((status (job) (tuatara.runtime:published (tuatara.io:save-job-status job)))
           (path-of (buffer)
             (abbreviated-path (tuatara.io:save-job-path (find buffer jobs :key #'tuatara.io:save-job-buffer))))
           (told (jobs) (buffers-told-to-all (mapcar #'tuatara.io:save-job-buffer jobs) :name-of #'path-of)))
    (let* ((done (remove-if-not (lambda (status) (eq status :done)) jobs :key #'status))
           (left (set-difference jobs done))
           (stopped (find :stopped left :key #'status)))
      (cond ((null left) (format nil "Wrote ~a" (told done)))
            (done (format nil "Wrote ~a, but not ~{~a~^; nor ~}" (told done)
                          (loop for job in left collect (format nil "~a: ~a" (told (list job))
                                                                (save-reason-told-to-all (list job) jobs)))))
            (stopped (format nil "Stopped: ~a are as they were" (told jobs)))
            (t (format nil "None of ~a is written: ~a" (told jobs)
                       ;; it may be of any of them
                       (save-reason-told-to-all left jobs)))))))

(defmethod tuatara.runtime:job-take-in :after ((job tuatara.io:save-job))
  "Say how the background save JOB ended; of files written together once, when all are
taken in (JOINT-SAVE-WORDS). After a save, give a buffer saved as
another file that file's name, and the major mode that name calls for when it
calls for one. A scratch buffer saved as notes.org is in Org mode then. A
buffer opened safely keeps showing its text as it is. Then run
*AFTER-SAVE-FUNCTIONS*, save once more when that was asked for meanwhile
\(SAVE-BUFFER-WITH-CARE's AGAIN) and the buffer has changes, and go on with what was
to follow the save (*SAVE-CONTINUATIONS*)."
  (let* ((buffer (tuatara.io:save-job-buffer job))
         (mates (tuatara.io:save-job-mates job))
         (seconds (tuatara.runtime:seconds-since (tuatara.io:save-job-started job)))
         (then (cdr (assoc job *save-continuations*)))
         ;; however this one ended
         (again (shiftf (tuatara.buffer:buffer-local buffer 'save-again) nil)))
    (setf *save-continuations* (remove job *save-continuations* :key #'car))
    (when (and then (eq (tuatara.runtime:published (tuatara.io:save-job-status job)) :done) (live-buffer-p buffer))
      (defer-action (lambda () (funcall then buffer))))
    (ecase (tuatara.runtime:published (tuatara.io:save-job-status job))
      (:done
       (when (live-buffer-p buffer) (note-saved-encrypted buffer (tuatara.io:save-job-path job)))
       (let ((copy (when (and (member job *saves-as*) (live-buffer-p buffer))
                     (let ((name (tuatara.io:native-file-name (tuatara.buffer:buffer-file buffer))))
                       (unless (string= name (tuatara.buffer:buffer-name buffer))
                         (setf (tuatara.buffer:buffer-name buffer) (tuatara.buffer:unique-buffer-name name)))
                       (prog1 (take-in-copy buffer)
                         (take-mode-of-name buffer))))))
         (unless mates
           (message "Wrote ~a~:[~2*~; (~a in ~a)~]~@[; ~a~]~@[; ~a~]"
                    (abbreviated-path (tuatara.io:save-job-target job))
                    (> seconds *save-wait*) (octets-words (tuatara.io:save-job-total job)) (duration-words seconds)
                    copy (said-with-save buffer))))
       (when (live-buffer-p buffer)
         (note-file-written buffer)
         (run-hook *after-save-functions* buffer)
         (when (and again (tuatara.buffer:buffer-modified-p buffer) (not (tuatara.io:saving-p buffer)))
           (handling-errors-reported ("saving ~a once more" (tuatara.buffer:buffer-name buffer))
               (save-buffer-with-care buffer :quiet t :wait 0)
             (error (e) (message "~a is not saved: ~a" (tuatara.buffer:buffer-name buffer)
                                 (tuatara.runtime:failure-words e :said t)))))))
      ((:stopped :failed)
       (setf (tuatara.buffer:buffer-local buffer :copy-saved) nil)
       (unless mates (message "~a" (tuatara.runtime:job-ending-words job)))
       (save-given-up buffer)))
    ;; said after all that follows each of them, by the last taken in
    (when (and mates (null (intersection mates tuatara.runtime:*jobs*)))
      (message "~a~{; ~a~}" (joint-save-words mates)
               (loop for mate in mates when (said-with-save (tuatara.io:save-job-buffer mate)) collect it)))
    (setf *saves-as* (remove job *saves-as*))))

(defun copy-original (buffer)
  "The file BUFFER's text was read from that no save of it writes, as a list
of its path with links followed and its stamp (TUATARA.IO:PATH-STAMP): the
file it was opened safely from once it is saved as a copy, else the file it
visits safely, else the file whose text it shows read out (an Office
document read as text); NIL for none."
  (or (tuatara.buffer:buffer-local buffer :copy-of)
      (let ((file (tuatara.buffer:buffer-file buffer))
            (viewed (tuatara.buffer:buffer-local buffer :viewed-file)))
        (cond ((and file (tuatara.io:safe-visit-p buffer))
               (list (tuatara.io:resolve-links file) (tuatara.io:buffer-file-stamp buffer)))
              (viewed (list (tuatara.io:resolve-links viewed) (tuatara.io:path-stamp viewed :failure nil)))))))

(defun original-file-p (buffer target existing)
  "True when TARGET, the file a save of BUFFER would write with its links
followed, is the file its text was read from (COPY-ORIGINAL) under any name:
its links lead to the same name, or EXISTING, the stamp of the file there, is
of the file read or of the file at its name now (the same device and inode),
as with a second name of it (a hard link) or a path through a link to its
directory."
  (destructuring-bind (&optional path stamp) (copy-original buffer)
    (and path
         (or (equal target path)
             (tuatara.io:same-stamped-file-p existing stamp)
             (tuatara.io:same-stamped-file-p existing (tuatara.io:path-stamp path :failure nil))))))

(defun copy-kind (buffer quiet)
  "How BUFFER, about to be saved as another file, is kept once written: NIL
when it neither visits a file safely nor shows a file's text read out (an
Office document read as text). Else :OCTETS when what it holds may be all the
file held, its macros included: a file of evidence, or binary (a null octet
among its first 64 KB, TUATARA.IO:BINARY-HEAD-P). Else as asked: :SAFE to
keep it opened safely, :USUAL to open it as an ordinary file. With QUIET
nothing is asked, and it is kept safe."
  (let ((file (tuatara.buffer:buffer-file buffer))
        (text (tuatara.buffer:buffer-text buffer))
        (read-out (and (tuatara.buffer:buffer-local buffer :viewed-file)
                       (not (tuatara.buffer:buffer-local buffer :picture-view)))))
    (cond ((not (or (tuatara.io:safe-visit-p buffer) read-out)) nil)
          ((or (and file (evidence-buffer-p buffer))
               (tuatara.io:binary-head-p
                (tuatara.text:rope-octets text :start 0 :end (min tuatara.io:+binary-sample+
                                                         (tuatara.text:rope-octet-length text)))))
           :octets)
          (quiet :safe)
          ((string= "y" (read-key-choice
                         "Keep the copy safe?"
                         '(("y" . "keep it opened safely: no mode, nothing in it acted on")
                           ("n" . "open it as an ordinary file"))
                         :aliases '(("RET" . "y"))
                         :details (format nil "~:[The copy holds this text alone.~;The copy holds only the text ~
                                               read out of the document: its macros, links and pictures are left ~
                                               behind.~] As an ordinary file it gets its major mode, and its file ~
                                               settings are read as *file-local-variables* says. The file it came ~
                                               from is never written."
                                          read-out)))
           :safe)
          (t :usual))))

(defun take-in-copy (buffer)
  "When BUFFER has just been saved as a copy of the file it was opened safely
from, or of a file's text read out (COPY-KIND): keep it as chosen, and return
the words saying so; else NIL. Kept safe, it stays opened safely, and may be
changed when you may write the copy; \\[save-buffer] saves the copy.
Otherwise it is opened as an ordinary file (VISIT-AS-USUAL). Either way the
file it came from is never written by it (COPY-ORIGINAL)."
  (destructuring-bind (&optional kind &rest original) (shiftf (tuatara.buffer:buffer-local buffer :copy-saved) nil)
    (when kind
      ;; it shows its own file from now on, no longer the file it was read from
      (setf (tuatara.buffer:buffer-local buffer :copy-of) original
            (tuatara.buffer:buffer-local buffer :viewed-file) nil)
      (if (eq kind :usual)
          (progn (visit-as-usual buffer)
                 "an ordinary file now")
          (progn
            (setf (tuatara.io:safe-visit-p buffer) t
                  (buffer-read-only-p buffer)
                  (not (tuatara.io:writable-p (tuatara.buffer:buffer-file buffer) :wait nil)))
            (format nil "a copy ~:[kept safe~;of the file's own octets, macros included~]: still opened safely, ~
                         and may be changed; ~a saves the copy"
                    (eq kind :octets) (substitute-command-keys "\\[save-buffer]")))))))

(defun take-mode-of-name (buffer)
  "Give BUFFER the major mode the name of its file calls for, but for a name
that calls for none, or a file visited safely."
  (let ((mode (mode-for-file (tuatara.buffer:buffer-file buffer))))
    (unless (or (eq mode 'fundamental-mode) (eq mode (type-of (buffer-major-mode buffer)))
                (tuatara.io:safe-visit-p buffer))
      (set-major-mode buffer mode))))

(defun save-target (buffer path)
  "The file a save of BUFFER writes: PATH, read relative to the buffer's
directory (or *NO-FILE-DIRECTORY*) with a leading ~ for the home directory, or
the buffer's own file."
  (if (null path)
      (tuatara.buffer:buffer-file buffer)
      (let ((file (tuatara.buffer:buffer-file buffer)))
        (tuatara.io:expand-path path :directory (if file (tuatara.io:parent-path file) (buffer-directory buffer))))))

(defvar *save-path* nil
  "The file the save being made writes, when it is saved as another: for
*BEFORE-SAVE-FUNCTIONS* that make it again later.")

(defvar *save-then* nil
  "What is to follow the save being made, a function of the buffer, or NIL:
for *BEFORE-SAVE-FUNCTIONS* that make it again later (SAVE-BUFFER-WITH-CARE's
THEN).")

(defvar *save-encryption* '()
  "What was chosen to encrypt the saves being made to, each a list of the buffer, the native
name of the file and a plist of :KEYS and :SYMMETRIC: it holds for that save alone
\(SAVE-ENCRYPTION).")

(defun save-question (buffer file stamp quiet function prompt details)
  "Ask PROMPT, about a save of BUFFER to FILE, with FUNCTION (YES-OR-NO-P*, Y-OR-N-P*),
DETAILS, one line, shown beside it, unless QUIET, when it is not asked and counts as
answered no. A yes holds until that save begins, or is given up, while FILE is as STAMP
says it is, so that one put off (*BEFORE-SAVE-FUNCTIONS*) asks nothing twice."
  (let ((question (list file prompt stamp)))
    (or (member question (tuatara.buffer:buffer-local buffer 'save-answers) :test #'equalp)
        (and (not quiet)
             (funcall function prompt :details (list details))
             (push question (tuatara.buffer:buffer-local buffer 'save-answers))))))

(defun forget-save-answers (buffer &optional (file nil file-p))
  "Forget what was answered about saves of BUFFER (SAVE-QUESTION), or only of those to FILE."
  (setf (tuatara.buffer:buffer-local buffer 'save-answers)
        (and file-p (remove file (tuatara.buffer:buffer-local buffer 'save-answers) :key #'first :test #'equal))))

(defun say-with-save (buffer control &rest arguments)
  "Say CONTROL with ARGUMENTS, as MESSAGE does, now and again beside the words that BUFFER is
written, which would take its place: for what kept a save from being made as it should."
  (let ((words (apply #'format nil control arguments)))
    (setf (tuatara.buffer:buffer-local buffer 'said-with-save) words)
    (message "~a" words)))

(defun said-with-save (buffer)
  "What was said of the save of BUFFER (SAY-WITH-SAVE), said again once; NIL for nothing."
  (shiftf (tuatara.buffer:buffer-local buffer 'said-with-save) nil))

(defun save-as-p (buffer file)
  "True when FILE, the file a save of BUFFER writes (SAVE-TARGET), is another
than the one it visits: the save is a save as."
  (not (equal file (tuatara.buffer:buffer-file buffer))))

(defun save-called (buffer file)
  "How a save of BUFFER as FILE names what it writes: the buffer's name, or
FILE for a save as another."
  (if (save-as-p buffer file) (abbreviated-path file) (tuatara.buffer:buffer-name buffer)))

(defun never-saved-p (buffer)
  "True when \\[save-buffer] never saves BUFFER, whatever is changed in it: its file
was opened safely. Saved as another file (\\[write-file]), it shows that copy from
then on, and may be saved."
  (and (tuatara.io:safe-visit-p buffer) (null (tuatara.buffer:buffer-local buffer :copy-of))))

(defun save-not-taken-in (buffer)
  "The save of BUFFER that runs, or has ended and is not taken in yet, or NIL."
  (find-if #'tuatara.io:save-job-p (tuatara.runtime:jobs-of buffer)))

(defun take-in-ended-save (buffer)
  "Take in the save of BUFFER that has ended, if there is one, before another is asked for:
which file BUFFER visits, and whether it is encrypted, is known only then."
  (tuatara.runtime:take-in-jobs (lambda (job) (eq job (save-not-taken-in buffer)))))

(defun save-refusal (buffer path file target existing other)
  "Why BUFFER is not saved to FILE (PATH as given, TARGET with its links
followed, EXISTING the stamp of the file there, OTHER the buffer that visits
it), told before anything is asked, as the control string and arguments of a
message; NIL when nothing refuses it. See SAVE-BUFFER-WITH-CARE."
  (let ((as (save-as-p buffer file))
        (name (tuatara.buffer:buffer-name buffer))
        (called (save-called buffer file))
        (running (save-not-taken-in buffer))
        (refused (some (lambda (function) (funcall function buffer)) *save-refusals*))
        (evidence nil))
    (cond
      (running (list "~a is already being saved (~d%)" name (tuatara.io:save-progress running)))
      (refused (list "~a" refused))
      ((and (not as) (never-saved-p buffer))
       (list "~a is opened safely and not saved, even once made editable (~a); \\[write-file] saves it as another file"
             name (end-safe-visit-words buffer)))
      ((original-file-p buffer target existing)
       (list "~a is the file the text of ~a was read from: not written over" called name))
      ((remote-name-p path)
       (list "~a is on another machine: not saved; open it there (\\[find-file]) and save that buffer" path))
      ((and as (setf evidence (or (evidence-refusal "save" file)
                                  (and (not (equal target file)) (evidence-refusal "save" target)))))
       (list "~a" evidence))
      ((eq (tuatara.io:file-disk-state buffer) :stale)
       (list "~a cannot be saved: its file was rewritten on disk while shown from it; \\[revert-buffer] reads it again"
             name))
      ((and other (tuatara.buffer:buffer-modified-p other))
       (list "~a is open in ~a with changes not saved: not saved" called (tuatara.buffer:buffer-name other)))
      ((and (null existing) (unencryptable-name-p (tuatara.io:native-file-name file)))
       (list "~a is not saved: only .gpg files can be encrypted, and its text would be there to read" called)))))

(defun save-lands (file)
  "The file a save to FILE writes, its links followed; or NIL and why not, in words,
when a link on the way is where nothing may be written, which is then not read."
  (handler-case (tuatara.io:resolve-links file :writing "save")
    (tuatara.io:writing-refused (e) (values nil (princ-to-string e)))))

(defun save-agreed-p (buffer file target existing other quiet)
  "True when every question a save of BUFFER to FILE asks is answered yes
\(TARGET, EXISTING and OTHER as for SAVE-REFUSAL): to kill OTHER, to write over
another existing file, over a write-protected one, to make the directory for a
new one, and those of *SAVE-AGREEMENTS*. With QUIET none is asked, each counting as no. Says why not
when one is answered no."
  (let ((called (save-called buffer file)) (name (tuatara.io:native-file-name target)))
    (flet ((yes-p (function prompt details) (save-question buffer file existing quiet function prompt details))
           (not-saved (&optional why) (message "Not saved~@[: ~a~]" why) nil))
      (cond
        ((and other
              (not (and (kill-buffer-allowed-p other)
                        (yes-p #'yes-or-no-p*
                               (format nil "Kill ~a and write over its file?" (tuatara.buffer:buffer-name other))
                               (format nil "~a is open in ~a; saving as it writes over the file and kills that buffer."
                                       called (tuatara.buffer:buffer-name other))))))
         (not-saved))
        ((and (save-as-p buffer file) existing (not other)
              (not (yes-p #'yes-or-no-p* (format nil "Overwrite ~a?" (tuatara.io:native-file-name file))
                          (format nil "~a is there already; saving as it writes over it." called))))
         (not-saved))
        ((and existing (not (tuatara.io:writable-p target :wait nil))
              (not (yes-p #'yes-or-no-p* (format nil "Save write-protected ~a?" name)
                          (format nil "File ~a is write-protected; the system may refuse the save all the same."
                                  name))))
         (not-saved (format nil "~a is write-protected" name)))
        ((and (null existing) (null (tuatara.io:path-stamp (tuatara.io:parent-path target)))
              (not (yes-p #'y-or-n-p*
                          (format nil "Make directory ~a?"
                                  (escape-controls (abbreviated-path (tuatara.io:parent-path target))))
                          "It is not there yet; it is made for the new file.")))
         (not-saved))
        ((save-as-p buffer file) t)
        ;; asked now, not once a function that puts the save off is done and something else is typed
        ((not (write-over-change-p buffer file quiet)) (say-changed-not-saved buffer (list buffer)) nil)
        (t (every (lambda (function) (funcall function buffer quiet)) *save-agreements*))))))

(defun write-over-change-p (buffer file quiet)
  "True when BUFFER may be written to FILE, its own: the file is as it was when read or last
saved, or, changed on disk since, is to be written over all the same: asked, and no with QUIET.
Second value the stamp of the file so changed, which the yes is for."
  (let ((stamp (tuatara.io:changed-under-save buffer file)) (called (tuatara.buffer:buffer-name buffer)))
    (values (or (null stamp)
                (save-question buffer file stamp quiet #'yes-or-no-p*
                               (format nil "Overwrite ~a with this buffer?" called)
                               (format nil "~a changed on disk since it was read: overwriting it loses what was ~
                                            written there meanwhile."
                                       called)))
            stamp)))

(defparameter *most-changes-asked* 3
  "How many times one save, as it begins, asks about a file that changes on disk again while
it asks, before the file is left as it is.")

(defun say-changed-not-saved (buffer together &optional always)
  "Say that TOGETHER, the buffers one save was to write, are not saved because the file of
BUFFER, one of them, changed on disk, with ALWAYS because it is being written all the time.
What the change means for BUFFER is said there too, and so not again by SAY-DISK-STATE or
REACT-TO-DISK, whose words would take the place of these."
  (setf (tuatara.buffer:buffer-local buffer :disk-state-said) (tuatara.io:check-file buffer))
  (let ((name (buffers-told-to-all (list buffer))))
    (message "~a ~:[is~;are~] not saved: ~a ~:[changed on disk; ~;is being written all the time; ~
              \\[write-file] saves it as another file, ~]\\[revert-buffer] reads it again"
             (buffer-names together) (rest together) (if (rest together) name "its file") always)))

(defun change-agreed (buffer quiet asked together)
  "Ask whether BUFFER, whose file was found changed on disk as its save began, is to be written
over it (WRITE-OVER-CHANGE-P): a list of (BUFFER . STAMP) for TUATARA.IO:START-SAVES, the file
as it was when that was answered. NIL when TOGETHER, all that this save was to write, are not
saved, which is said (SAY-CHANGED-NOT-SAVED): after a no, or once ASKED, how many times this
save has asked, is *MOST-CHANGES-ASKED*."
  (if (< asked *most-changes-asked*)
      (multiple-value-bind (yes stamp) (write-over-change-p buffer (tuatara.buffer:buffer-file buffer) quiet)
        (if yes
            (list (cons buffer stamp))
            (progn (say-changed-not-saved buffer together) nil)))
      (progn (say-changed-not-saved buffer together t) nil)))

(defun safe-copy-keeper (buffer file)
  "What keeps the copy a save of BUFFER as FILE writes untrusted, when that copy
stays opened safely (COPY-KIND): a function for START-SAVE's AROUND, by which
the file is marked or remembered as come from outside (CALL-KEEPING-UNTRUSTED)
before it has its name; NIL for any other save."
  (destructuring-bind (&optional kind original stamp) (tuatara.buffer:buffer-local buffer :copy-saved)
    (declare (ignore stamp))
    (when (and (member kind '(:safe :octets)) original (save-as-p buffer file))
      (let ((original (tuatara.io:native original)) (target (tuatara.io:native (tuatara.io:resolve-links file))))
        (lambda (write)
          (block writing
            (call-keeping-untrusted original target
                                    (lambda (naming)
                                      (let ((written (multiple-value-list (funcall write naming))))
                                        ;; what stood there is left as it was
                                        (when (eq (first written) :stopped) (return-from writing :stopped))
                                        (values-list written)))
                                    :origin original)))))))

(defun begin-buffer-save (buffer file &key force quiet)
  "Start the save of BUFFER to FILE on a thread of its own (TUATARA.IO:START-SAVE): with
FORCE whatever is there, else a file changed on disk since it was read is written over
after a yes (none with QUIET), and asked about again when it changed once more meanwhile
\(CHANGE-AGREED). Returns the job, or NIL when not saved."
  (loop for asked from 0
        do (handler-case (let ((job (tuatara.io:start-save buffer :path file :force force
                                                                  :around (safe-copy-keeper buffer file))))
                           (forget-save-answers buffer file)
                           (return job))
             (tuatara.io:file-changed-on-disk ()
               (let ((agreed (change-agreed buffer quiet asked (list buffer))))
                 (unless agreed (return nil))
                 (setf force (cdr (first agreed))))))))

;;; Files saved together

(defvar *saved-together* '()
  "The buffers being saved together (SAVE-BUFFERS-TOGETHER), for *SAVE-AGREEMENTS* and
*BEFORE-SAVE-FUNCTIONS*.")

(define-record (joint-save (:constructor make-joint-save (buffers)) (:copier nil))
  "The save of BUFFERS together (SAVE-BUFFERS-TOGETHER), agreed to and not begun yet: put
off, maybe, until one of them is ready (formatted, say)."
  (buffers '() :read-only t :documentation "The buffers JOINT-SAVE saves.")
  (agreed '() :documentation "Those buffers of JOINT-SAVE whose own questions are answered.")
  (then '()
        :documentation "What follows JOINT-SAVE, a list of a buffer and a function of it, called once it is saved.")
  (encryption '() :documentation "What was chosen to encrypt files of JOINT-SAVE to, as *SAVE-ENCRYPTION* has it."))

(defvar *joint-saves* '()
  "The saves of several files together agreed to and not begun yet, each a JOINT-SAVE.")

(defun joint-save-of (buffers)
  "The JOINT-SAVE agreed to for just these BUFFERS, in any order, or NIL. One with a
buffer that is gone is forgotten."
  (setf *joint-saves* (remove-if-not (lambda (joint) (every #'live-buffer-p (joint-save-buffers joint))) *joint-saves*))
  (find-if (lambda (joint) (null (set-exclusive-or buffers (joint-save-buffers joint)))) *joint-saves*))

(defun agree-to-joint-save (buffers)
  "Note that BUFFERS are to be saved together, so that it is not asked again while they
are not ready yet, and return their JOINT-SAVE."
  (or (joint-save-of buffers)
      (first (push (make-joint-save buffers) *joint-saves*))))

(defun save-buffers-together (buffers &key then agreed)
  "Save each of BUFFERS, which all visit files, to its own, all of them or none: every
file is written whole beside its own, and on disk, before the first takes its file's
place (TUATARA.IO:START-SAVES), so that what went from one to another is on disk in one of
them at every moment. Each is asked about as \\[save-buffer] asks, but for AGREED, those
whose questions are answered. One not ready, as while it is formatted, puts them all off
until it is saved. THEN is an alist of a buffer and what follows once it is saved, a
function of it. True when they are being saved, or will be; else NIL, having said why not."
  (let ((made nil))
    (unwind-protect (setf made (begin-saving-together buffers then agreed))
      (unless made
        ;; said already
        (let ((joint (joint-save-of buffers))) (when joint (forget-joint-save joint)))
        (mapc #'save-given-up buffers)))))

(defun begin-saving-together (buffers then agreed)
  "Do what SAVE-BUFFERS-TOGETHER says, but for what follows when nothing is saved. True when
BUFFERS are being saved, or will be."
  (let ((joint (agree-to-joint-save buffers))
        (*saved-together* buffers)
        (names (buffers-told-to-all buffers)))
    (setf (joint-save-then joint) (append then (joint-save-then joint))
          (joint-save-agreed joint) (union agreed (joint-save-agreed joint))
          (joint-save-encryption joint)
          (union (remove-if-not (lambda (buffer) (member buffer buffers)) *save-encryption* :key #'first)
                 (joint-save-encryption joint)))
    (labels ((not-saved (control &rest arguments)
               (apply #'message control arguments)
               (return-from begin-saving-together nil))
             (stopped-by (buffer)
               ;; why is said already
               (not-saved "~a are not saved, as ~a was not" names (buffers-told-to-all (list buffer))))
             (look-at (buffer)
               (take-in-ended-save buffer)
               (let* ((file (save-target buffer nil))
                      (landing (multiple-value-list (save-lands file)))
                      (target (first landing))
                      (existing (and target (tuatara.io:path-stamp target)))
                      (refusal (if target
                                   (save-refusal buffer nil file target existing nil)
                                   (list "~a" (second landing)))))
                 (when refusal
                   (apply #'message refusal)
                   (stopped-by buffer))
                 (unless (or (member buffer (joint-save-agreed joint))
                             (save-agreed-p buffer file target existing nil *ending-under-way*))
                   (stopped-by buffer)))))
      (dolist (buffer buffers)
        (let ((why (tuatara.io:new-copy-refusal (tuatara.buffer:buffer-file buffer))))
          (when why
            (not-saved "~a are not saved: each must be written beside its own file first, and for ~a that cannot be: ~
                        ~a. Save ~:*~:*~a as another file (\\[write-file]), or undo what went from one to the other"
                       names (buffers-told-to-all (list buffer)) why))))
      (dolist (buffer buffers)
        (look-at buffer)
        (push buffer (joint-save-agreed joint)))
      ;; each made ready before anything is written; what follows a save is this one's to see to
      (let ((*save-path* nil) (*save-then* nil) (*save-encryption* (joint-save-encryption joint)))
        (dolist (buffer buffers)
          (case (before-save-answer buffer)
            (:later
             ;; ready at once, maybe, and all saved by then
             (when (member joint *joint-saves*)
               (message "~a are saved together once ~a is ready" names (buffers-told-to-all (list buffer))))
             (return-from begin-saving-together t))
            (:refused (stopped-by buffer)))))
      ;; why not is said already
      (let ((jobs (or (let ((*save-encryption* (joint-save-encryption joint))) (begin-joint-save buffers))
                      (return-from begin-saving-together nil))))
        (forget-joint-save joint)
        (mapc #'forget-save-answers buffers)
        (loop for job in jobs
              for thens = (loop for (buffer . function) in (joint-save-then joint)
                                when (eq buffer (tuatara.io:save-job-buffer job)) collect function)
              do (when thens
                   (let ((thens (reverse thens)))
                     (push (cons job (lambda (buffer) (dolist (function thens) (funcall function buffer))))
                           *save-continuations*))))
        (take-in-soon (first jobs) *save-wait* (format nil "Saving ~a" names))
        t))))

(defun save-given-up (buffer)
  "Note that a save of BUFFER asked for is not to be made after all, nor what was to follow
it: it failed, was stopped, or nothing was chosen for it (*SAVE-GIVEN-UP-FUNCTIONS*).
Those to be saved together with it are not saved either, which is said."
  (forget-save-answers buffer)
  (said-with-save buffer)
  (when *saves-given-up* (pushnew buffer (rest *saves-given-up*)))
  (dolist (joint *joint-saves*)
    (when (member buffer (joint-save-buffers joint))
      (forget-joint-save joint)
      (message "~a are not saved, as ~a was not"
               (buffers-told-to-all (joint-save-buffers joint)) (buffers-told-to-all (list buffer)))))
  (end-encryption-to-come buffer)
  (run-hook *save-given-up-functions* buffer))

(defun before-save-answer (buffer)
  "Call *BEFORE-SAVE-FUNCTIONS* on BUFFER, in order, until one stops the save. Its answer,
:LATER or :REFUSED; NIL when the save goes on."
  (loop for function in *before-save-functions*
        thereis (find (call-hook-function function buffer) '(:later :refused))))

(defun forget-joint-save (joint)
  "Forget JOINT, a JOINT-SAVE begun or not to be."
  (setf *joint-saves* (remove joint *joint-saves*))
  (mapc #'end-encryption-to-come (joint-save-buffers joint)))

(defun begin-joint-save (buffers)
  "Start the saves of BUFFERS, all or none (TUATARA.IO:START-SAVES), a file changed on disk
since it was read written over after a yes (CHANGE-AGREED). Returns the jobs, or NIL when
they are not saved."
  (let ((force '()))
    (loop
      (handler-case (return (tuatara.io:start-saves buffers :force force))
        (tuatara.io:file-changed-on-disk (e)
          (let ((buffer (find (tuatara.io:file-changed-on-disk-path e) buffers
                              :key (lambda (buffer) (tuatara.io:expand-path (tuatara.buffer:buffer-file buffer)))
                              :test #'equal)))
            (unless buffer (error e))
            (let ((agreed (change-agreed buffer *ending-under-way* (count buffer force :key #'car) buffers)))
              (unless agreed (return nil))
              (setf force (append agreed force)))))))))

(defun new-text-left-told (buffer)
  "Find-file function: say when a save of BUFFER's file together with others was cut short,
or failed, with its new text written whole beside it and never put in its place."
  (let* ((file (tuatara.buffer:buffer-file buffer))
         (left (and file (tuatara.runtime:ignoring-errors-reported ("looking beside ~a" file)
                           (tuatara.io:new-text-left file)))))
    (when left
      (tuatara.io:tell-writing (format nil "~a beside this file holds a new text of it that a save never put in its ~
                                            place, maybe the only copy of what was moved to it: look at it, then ~
                                            take it away"
                                       (abbreviated-path left))))))

(pushnew 'new-text-left-told tuatara.buffer:*find-file-functions*)

(defun start-buffer-save (buffer path file target other then quiet wait)
  "Start the save of BUFFER to FILE (PATH as given, TARGET with its links
followed), its directory made, once refusals and questions are past: on a
thread of its own, or later by a function of *BEFORE-SAVE-FUNCTIONS* that
returns :LATER, or not at all when one returns :REFUSED. OTHER, the buffer
visiting FILE, is killed first. The save is waited for up to WAIT seconds before
it goes on in the background. A file changed on disk since it was read is
written over after a yes (none with QUIET). True when the save is under way;
NIL when not."
  (let ((as (save-as-p buffer file)))
    (unless (tuatara.io:path-stamp (tuatara.io:parent-path target))
      (tuatara.io:ensure-directories (tuatara.io:parent-path target)))
    (case (let ((*save-path* path) (*save-then* then)) (before-save-answer buffer))
      ;; saved later by the function itself, which asks nothing again
      (:later (when other (tuatara.buffer:kill-buffer other))
       (return-from start-buffer-save t))
      (:refused (return-from start-buffer-save nil)))
    ;; the other buffer lets go of the file before it is written: no lease of it is broken, nor its text copied
    (when other (tuatara.buffer:kill-buffer other))
    (let ((job (begin-buffer-save buffer file :force as :quiet quiet)))
      (when job
        (when as (push job *saves-as*))
        (when then (push (cons job then) *save-continuations*))
        (take-in-soon job wait (format nil "Saving ~a" (tuatara.buffer:buffer-name buffer)))
        t))))

(defun save-buffer-with-care (buffer &key path then quiet (wait *save-wait*) again)
  "Save BUFFER to its file, or to PATH (save as), as \\[save-buffer] does: ask
before overwriting a file changed on disk since it was read, a write-protected
file, or another existing file; then save on a thread of its own, waiting up to
WAIT seconds for it (*SAVE-WAIT* when not given; 0 waits not at all), after
which it carries on in the background. An unmodified buffer whose file is as it
was is not written again. A new file in a directory not there yet has the
directory made, after asking. A new file whose name says encrypted but not by
GnuPG (.age) is not written: its text would be there to read. Nor is a buffer
that work still writes into (*SAVE-REFUSALS*), such as typing at a split's
places, nor one opened safely, even once made editable, other than as another
file, its copy (COPY-KIND, TAKE-IN-COPY). The file a buffer opened safely, or
an Office document read as text, was read from is never written by it, under
any name, a link to it or a second name of it (ORIGINAL-FILE-P). Saved as a
file in an evidence directory, or a link in one or leading to one, it is refused
before anything is asked. Saved as a file another buffer visits, that buffer is killed
after asking, just before the save starts, or the save is refused when it has
changes not saved. A function of *BEFORE-SAVE-FUNCTIONS* that returns :LATER
\(formatting first) has the save wait: it saves the buffer itself once ready.
THEN, a function of the buffer, runs once the buffer is saved, as the next
command when the save went on in the background, or at once when nothing needed
saving; never when it was not saved. True when BUFFER is saved, or being saved;
NIL when it was not. With QUIET nothing is asked, each question counting as
answered no (the file changed on disk, write-protected, another file's name):
the save is refused, and a copy is kept safe. So it is too, and not waited for
here, while the editor is ended with no one to ask (*ENDING-UNDER-WAY*). When it
is not saved, by a no, an error or \\`C-g', those waiting for it are told
\(SAVE-GIVEN-UP). While a save of BUFFER is under way another is refused; with
AGAIN, true at once, BUFFER is saved once more when that one is done, if it has
changes then, as with QUIET; put off by a function of *BEFORE-SAVE-FUNCTIONS*, it
may ask when it is made. AGAIN goes with neither PATH nor THEN."
  (when again
    (when (or path then) (error "A save asked for once more takes neither a path nor what is to follow it"))
    (when (tuatara.io:saving-p buffer)
      (setf (tuatara.buffer:buffer-local buffer 'save-again) t)
      (return-from save-buffer-with-care t)))
  ;; a save of BUFFER alone, also when others being saved together are asked about or made ready meanwhile
  (let ((made nil) (*saved-together* '()))
    (unwind-protect (handler-case (setf made (ask-and-save-buffer buffer path then (or quiet *ending-under-way*)
                                                                  (if *ending-under-way* 0 wait)))
                      (quit (e)
                        (tuatara.runtime:quit-saying
                         e (or (tuatara.runtime:quit-words e)
                               (format nil "~a is not saved" (tuatara.buffer:buffer-name buffer))))))
      (unless made (save-given-up buffer)))))

(defun ask-and-save-buffer (buffer path then quiet wait)
  "Do what SAVE-BUFFER-WITH-CARE says, but for what follows when BUFFER is not saved. True
when it is saved, or being saved."
  (take-in-ended-save buffer)
  (let* ((file (save-target buffer path))
         (landing (multiple-value-list (save-lands file)))
         (target (first landing))
         (existing (and target (tuatara.io:path-stamp target)))
         (other (and path (save-as-p buffer file) (buffer-visiting file :except buffer)))
         (refusal (if target
                      (save-refusal buffer path file target existing other)
                      (list "~a" (second landing)))))
    (cond (refusal (apply #'message refusal) nil)
          ((and (not (save-as-p buffer file)) existing (not (tuatara.buffer:buffer-modified-p buffer))
                (null (tuatara.io:check-file buffer)))
           (message "(No changes need to be saved)")
           (when then (funcall then buffer))
           t)
          ((save-agreed-p buffer file target existing other quiet)
           ;; a copy is kept as chosen once written (TAKE-IN-COPY)
           (let ((kind (and (save-as-p buffer file) (copy-kind buffer quiet))))
             (setf (tuatara.buffer:buffer-local buffer :copy-saved) (and kind (cons kind (copy-original buffer)))))
           (start-buffer-save buffer path file target other then quiet wait)))))

(defun following-p (buffer)
  "True when BUFFER keeps up with its file on disk by itself: as
\\[follow-file] chose for it, else as *RELOAD-CHANGED-FILES* says."
  (case (tuatara.buffer:buffer-local buffer :follow-file)
    (:on t) (:off nil) (t *reload-changed-files*)))

(define-record (reload-job (:include tuatara.runtime:job)
                           (:constructor make-reload-job (buffer content old &optional asked))
                           (:copier nil))
  "The file of BUFFER read again on a thread of its own, another program
having rewritten it (CATCH-UP) or ASKED true for \\[revert-buffer], a job:
CONTENT is the number of the buffer's text when it began, OLD that text;
OPENED is the file as read (TUATARA.IO:READ-FILE-AGAIN), MAPPING the two
functions taking positions in OLD to the new text and back (TEXT-MAPPING),
once read."
  (content 0 :read-only t :documentation "The number of the text of RELOAD-JOB's buffer when it began.")
  (old nil :read-only t :documentation "The text of RELOAD-JOB's buffer when it began.")
  (asked nil :read-only t :documentation "True when RELOAD-JOB was asked for, not begun by a change on disk.")
  (opened nil :documentation "The file RELOAD-JOB read, once read.")
  (mapping nil
           :documentation "The two functions taking positions in RELOAD-JOB's old text to the new and back, a list."))

(tuatara.runtime:define-job-words reload-job
  :doing "Reading again"
  :description (format nil "Reading ~a again~:[, changed on disk~;~]" (tuatara.runtime:job-buffer-name job)
                       (reload-job-asked job))
  :verb "read it again"
  :left-words "the buffer stays as it was")

(defun reload-buffer (buffer &key read)
  "Read BUFFER's file again (TUATARA.IO:REVERT-BUFFER-FILE), or take READ, a
RELOAD-JOB that read it, point and the first line of each window showing it
staying on the same text (TEXT-MAPPING), once *BEFORE-RELOAD-FUNCTIONS* have
run; then *AFTER-RELOAD-FUNCTIONS*. Returns BUFFER, and what those functions
said they did, joined in one string, or NIL."
  (let* ((said (format nil "~{~a~^; ~}"
                       (remove-if-not #'stringp (mapcar (lambda (function) (call-hook-function function buffer))
                                                        *before-reload-functions*))))
         (forward nil))
    (flet ((map-text (old new)
             (multiple-value-bind (f b) (if read (values-list (reload-job-mapping read)) (text-mapping old new))
               (setf forward f)
               (values f b))))
      (tuatara.display:call-keeping-window-starts
       (buffer-windows buffer)
       (lambda ()
         (if read
             (tuatara.io:take-file-read-again buffer (reload-job-opened read) :map #'map-text)
             (tuatara.io:revert-buffer-file buffer :map #'map-text))
         forward)))
    (run-hook *after-reload-functions* buffer)
    (values buffer (and (plusp (length said)) said))))

(defun reload-and-say (buffer &key read asked)
  "Read BUFFER's file again, or take READ, a RELOAD-JOB that read it
\(RELOAD-BUFFER), and say so; with ASKED, true for \\[revert-buffer], its
grammar parses it afresh and what was done as it was read again is said too.
Without, undo keeps few of the texts such readings gave
\(TUATARA.IO:CALL-AS-UNASKED-READING)."
  (let ((said (nth-value 1 (if asked
                               (reload-buffer buffer :read read)
                               (tuatara.io:call-as-unasked-reading
                                buffer (lambda () (reload-buffer buffer :read read))))))
        (name (tuatara.buffer:buffer-name buffer)))
    (setf (tuatara.buffer:buffer-local buffer :disk-state-said) nil)
    (cond (asked (parse-afresh buffer)
                 (message "Read ~a again~@[; ~a~]" name said))
          (t (message "Read ~a again, changed on disk (undo takes it back)" name)))))

(defmethod tuatara.runtime:job-take-in ((job reload-job))
  "Make the file read again the text of the job's buffer (RELOAD-BUFFER), its
grammar parsing it afresh when it was asked for, and say so; when the buffer
was edited meanwhile, the edit is kept and that is said, and when it was
killed or is being saved, or the reading failed, the file read is let go of."
  (let ((buffer (tuatara.runtime:job-buffer job))
        (opened (reload-job-opened job)))
    (cond ((not (eq (tuatara.runtime:job-status job) :done))
           (when opened (tuatara.io:discard-opened-file opened))
           (unless (eq (tuatara.runtime:job-status job) :stopped)
             (message "~a was not read again: ~a" (tuatara.buffer:buffer-name buffer)
                      (tuatara.runtime:job-ending-words job))))
          ((or (not (tuatara.buffer:live-buffer-p buffer)) (tuatara.io:saving-p buffer))
           (tuatara.io:discard-opened-file opened))
          ((and (/= (reload-job-content job) (tuatara.buffer:buffer-content-number buffer)) (reload-job-asked job))
           (tuatara.io:discard-opened-file opened)
           (message "~a was not read again, edited meanwhile: \\[revert-buffer] reads it again"
                    (tuatara.buffer:buffer-name buffer)))
          ((/= (reload-job-content job) (tuatara.buffer:buffer-content-number buffer))
           (tuatara.io:discard-opened-file opened)
           (message "~a changed on disk but is not read again, edited meanwhile: ~
                     \\[revert-buffer] takes the disk's, \\[save-buffer] writes yours over it"
                    (tuatara.buffer:buffer-name buffer)))
          (t (handler-case (reload-and-say buffer :read job :asked (reload-job-asked job))
               (refusal (condition)
                 (message "~a was not read again: ~a" (tuatara.buffer:buffer-name buffer) condition)))))))

(defun start-reload (buffer &key asked)
  "Read BUFFER's file again on a thread of its own (RELOAD-JOB), the text
taken in once read, ASKED true when \\[revert-buffer] asked for it; one still
reading for it is then stopped, for this one reads what is on disk now. Not
asked, one still reading is let finish, and nothing is begun: a file rewritten
faster than it is read would else never be shown, and what changed after it was
read is found out once it is taken in, as after any reading."
  (let ((reading (remove-if-not #'reload-job-p (jobs-of buffer :running t))))
    (when (or asked (null reading))
      (mapc #'tuatara.runtime:job-stop reading)
      (tuatara.runtime:start-job-thread
       (make-reload-job buffer (tuatara.buffer:buffer-content-number buffer) (tuatara.buffer:buffer-text buffer) asked)
       (lambda (job)
         (multiple-value-bind (opened text) (tuatara.io:read-file-again buffer)
           (setf (reload-job-opened job) opened
                 (reload-job-mapping job) (multiple-value-list (text-mapping (reload-job-old job) text)))))
       :name "tuatara reading again"))))

(defun catch-up (buffer)
  "Bring BUFFER up to its file on disk, which another program changed: add what
the file grew by when it only grew, else, when the buffer has no changes of
its own, read it again in the background (START-RELOAD), or there and then
for a buffer whose text is not its file's octets. Returns :APPENDED,
:READING, :RELOADED, or NIL when the buffer was left as it is (it has changes
of its own, or the file is gone)."
  (let ((file (tuatara.buffer:buffer-file buffer)))
    (cond ((or (null file) (tuatara.io:saving-p buffer)
               (not (member (tuatara.io:file-disk-state buffer) '(:changed :stale))))
           nil)
          ((tuatara.io:append-from-disk buffer) :appended)
          ((or (tuatara.buffer:buffer-modified-p buffer) (null (tuatara.io:path-stamp file :failure nil))) nil)
          ((null (tuatara.buffer:buffer-local buffer :reread)) (start-reload buffer) :reading)
          (t (handler-case (progn (tuatara.io:call-as-unasked-reading buffer (lambda () (reload-buffer buffer)))
                                  (setf (tuatara.buffer:buffer-local buffer :disk-state-said) nil)
                                  :reloaded)
               (tuatara.io:file-system-error () nil))))))

(defun buffer-names (buffers)
  "The names of BUFFERS for a message, encrypted ones counted (BUFFERS-TOLD-TO-ALL):
a, a and b, a, b and c, a, b, c and 2 more."
  (buffers-told-to-all buffers :most 3))

(defun react-to-disk (buffers &key visited)
  "Take in what the watcher found about BUFFERS, whose files changed on disk:
bring those that follow their files up to date (CATCH-UP), and say in one
message what became of them all, each state once. Growth taken in is not
said: a log followed would say it every second. With VISITED, BUFFERS were
just visited again: each is brought up to date as one that follows its file,
unless \\[follow-file] stopped it following or it has changes of its own, which
are never touched then; what became of it is said even when it was said
before."
  (let ((read-again '()) (changed '()) (kept '()) (deleted '()) (stale '()))
    (dolist (buffer buffers)
      (let* ((following (or (following-p buffer)
                            (and visited (not (eq (tuatara.buffer:buffer-local buffer :follow-file) :off)))))
             (done (and following
                        (not (and visited (tuatara.buffer:buffer-modified-p buffer)))
                        (catch-up buffer)))
             (state (tuatara.io:file-disk-state buffer)))
        (cond ((eq done :reloaded) (push buffer read-again))
              ((member done '(:appended :reading)))
              ((and (not visited) (eq state (tuatara.buffer:buffer-local buffer :disk-state-said))))
              (t (case state
                   ;; one that follows its file, left as it is: say why
                   (:changed (if (and following (tuatara.buffer:buffer-modified-p buffer))
                                 (push buffer kept)
                                 (push buffer changed)))
                   (:deleted (push buffer deleted))
                   (:stale (push buffer stale)))))
        (setf (tuatara.buffer:buffer-local buffer :disk-state-said) (tuatara.io:file-disk-state buffer))))
    (flet ((names (list) (buffer-names (reverse list))))
      (let ((parts (remove nil
                           (list (and read-again
                                      (format nil
                                              "Read ~a again, changed on disk (undo takes it back)"
                                              (names read-again)))
                                 (and kept (format-with-keys
                                            nil "~a changed on disk but ~:[is~;are~] not read again, having changes of ~
                                                 ~:*~:[its~;their~] own: \\[revert-buffer] takes the disk's, ~
                                                 \\[save-buffer] writes yours over it"
                                            (names kept) (rest kept)))
                                 (disk-state-words :changed changed)
                                 (disk-state-words :deleted deleted)
                                 (disk-state-words :stale stale)))))
        (when parts (message "~{~a~^; ~}" parts))))))

(defun disk-state-words (state buffers)
  "What has become on disk of the files of BUFFERS, given the latest last, in
the STATE they are in (:CHANGED, :DELETED or :STALE), as a sentence; NIL for
no buffers."
  (when buffers
    (format-with-keys nil (ecase state
                            (:changed "~a changed on disk; \\[revert-buffer] reads ~:[it~;each~] again")
                            (:deleted "~a ~:[was~;were~] deleted on disk; saving writes ~:*~:[it~;them~] again")
                            (:stale "~a ~:[was~;were~] rewritten on disk while shown from ~:*~:[it~;them~]; ~
                                     read-only now, \\[revert-buffer] reads ~:*~:[it~;each~] again"))
                      (buffer-names (reverse buffers)) (rest buffers))))

(defun say-disk-state (buffer)
  "Say once what has become of BUFFER's file on disk, if anything."
  (let ((state (tuatara.io:file-disk-state buffer)))
    (unless (eq state (tuatara.buffer:buffer-local buffer :disk-state-said))
      (setf (tuatara.buffer:buffer-local buffer :disk-state-said) state)
      (when (member state '(:changed :deleted :stale))
        (message "~a" (disk-state-words state (list buffer)))))))

(defvar *disk-news-put-off* '()
  "Buffers whose files changed on disk while a question waiting in a frame was
about them (BUFFER-HELD-BY-QUESTION-P): what the change brings is taken in
once it is answered.")

(defun files-tick (editor)
  "Tick function: take in the countings of lines, saves and snapshots that
have ended (a large file's lines are counted in the background after it
opens), and keep the watcher told of the files visited. Take in what it found
\(REACT-TO-DISK), but for buffers a waiting question is about, put that off
until it is answered (*DISK-NEWS-PUT-OFF*). Say what has become of the shown
buffer's file. Asks to be called soon while work runs; otherwise the watcher
wakes the editor when it has news."
  (let ((shown (tuatara.display:window-buffer (editor-window editor)))
        (counting (tuatara.io:finish-indexing)))
    (tuatara.io:finish-saves)
    (tuatara.runtime:take-in-jobs #'reload-job-p)
    (tuatara.io:finish-snapshots)
    (tuatara.io:finish-leases)
    (tuatara.io:watch-files tuatara.buffer:*buffers*)
    (multiple-value-bind (changed again) (tuatara.io:take-file-looks)
      (when (or changed again)
        (tuatara.runtime:debug-report :file
                                      "~@[changed on disk: ~{~a (~(~a~))~^, ~}~]~:[~;; ~]~@[grown on disk: ~{~a~^, ~}~]"
                                      (loop for b in changed
                                            collect (buffers-told-to-all (list b))
                                            collect (tuatara.io:file-disk-state b))
                                      (and changed again)
                                      (loop for b in again collect (buffers-told-to-all (list b)))))
      (let* ((news (remove-duplicates (append (shiftf *disk-news-put-off* '())
                                              changed (remove-if-not #'following-p again))))
             (now (remove-if #'buffer-held-by-question-p news)))
        (setf *disk-news-put-off* (remove-if-not #'buffer-held-by-question-p news))
        (when now (react-to-disk now))))
    (say-disk-state shown)
    (and (or counting (tuatara.io:saves-running) (tuatara.io:snapshots) (find-if #'reload-job-p tuatara.runtime:*jobs*)
             (tuatara.io:leases-moving-p) *disk-news-put-off*)
         t)))

(defun safe-mode-line (editor buffer)
  "Mode line function, just before the buffer's name: Safe for a file opened
safely."
  (declare (ignore editor))
  (and (tuatara.io:safe-visit-p buffer) "Safe"))

(defun files-mode-line (editor buffer)
  "Mode line function: carriage return and line feed (CRLF) for a buffer whose
lines end as Windows ends them, carriage return (CR) for one whose lines
end with a carriage return alone, Counting lines while a large file's lines
are counted, the saves running (this buffer's first), Save waits while one of
this buffer is put off (*SAVES-TO-COME*), and what has become of its file on
disk."
  (declare (ignore editor))
  (let ((saves (sort (copy-list (tuatara.io:saves-running)) #'<
                     :key (lambda (job) (if (eq (tuatara.io:save-job-buffer job) buffer) 0 1))))
        (state (case (tuatara.io:file-disk-state buffer)
                 (:changed "Changed on disk") (:deleted "Deleted on disk") (:stale "Stale, read-only")))
        (ending (unless (tuatara.display:hex-view-p buffer)
                  (case (tuatara.buffer:buffer-line-ending buffer) (:crlf "CRLF") (:cr "CR"))))
        (following (eq (tuatara.buffer:buffer-local buffer :follow-file) :on))
        (waiting (save-to-come buffer))
        (counting (tuatara.io:index-job-of buffer)))
    (when (or saves state ending following counting waiting)
      (format nil "~{~a~^  ~}"
              (append (and ending (list ending))
                      (and following (list "Following"))
                      (and counting (list (format nil "Counting lines ~d%" (tuatara.io:index-progress counting))))
                      (mapcar (lambda (job)
                                (format nil "~:[~a: ~;~*~]Saving ~d%"
                                        (eq (tuatara.io:save-job-buffer job) buffer)
                                        (tuatara.buffer:buffer-name (tuatara.io:save-job-buffer job))
                                        (tuatara.io:save-progress job)))
                              saves)
                      (and waiting (list "Save waits"))
                      (and state (list state)))))))

(defun wait-for-saves (jobs &key seconds)
  "Wait for the background saves JOBS, those sending a file to another machine too,
to end, saying so meanwhile, the editor reading keys all the while, and take them
in, with every other save that has ended: true when they all ended; NIL
when \\[keyboard-quit] stopped the waiting (a save on a file system that does not
answer), or SECONDS in all went by when given, the saves going on in the
background."
  (let ((deadline (and seconds (tuatara.runtime:deadline-in seconds))))
    (prog1 (loop for job in jobs
                 always (wait-interruptibly (tuatara.runtime:job-thread job)
                                            :message (format nil "Waiting for ~a to be saved"
                                                             (tuatara.buffer:buffer-name
                                                              (tuatara.runtime:job-buffer job)))
                                            :grace 1/20
                                            :seconds (and deadline (tuatara.runtime:seconds-left deadline))))
      (tuatara.runtime:take-in-jobs (lambda (job) (or (tuatara.io:save-job-p job) (member job jobs)))))))

(define-command revert-buffer (:cursors :once)
  "Read the current buffer's file again, replacing its text: one step that undo
takes back, unless the text could no longer be trusted (then the history goes
too). The file is read in the background and the text taken in once read; an
edit made meanwhile is kept, the file not taken. Point and the window stay on
the same text. A file that only grew has just what it grew by added. Asks
first when the buffer has changes not saved.
In a buffer a command made (a list, help, a report), make it again from what
it shows, point staying on its entry or its line: \\`r' and \\`g r' there.
A narrowed buffer is widened: all of it is read again. A grammar that went
wrong on its text before is tried on it again, the text parsed afresh."
  (let* ((buffer (current-buffer))
         (file (tuatara.buffer:buffer-file buffer))
         (refill (tuatara.buffer:buffer-local buffer :refill)))
    (cond ((and refill (null file)) (funcall refill buffer) (parse-afresh buffer))
          ;; a list or report not made again from anything, or a buffer of your own
          ((null file) (parse-afresh buffer)
                       (message (if (buffer-read-only-p buffer)
                                    "~a shows what was said or made then: nothing to read again"
                                    "~a visits no file: nothing to read again")
                                (tuatara.buffer:buffer-name buffer)))
          ((tuatara.io:save-of buffer) (message "~a is being saved; revert once the save is done"
                                                (tuatara.buffer:buffer-name buffer)))
          ((null (tuatara.io:path-stamp file)) (message "~a is not on disk" (abbreviated-path file)))
          ((and (tuatara.buffer:buffer-modified-p buffer)
                (not (yes-or-no-p* (format nil "Discard the changes to ~a and read it again?"
                                           (tuatara.buffer:buffer-name buffer)))))
           (message "Not reverted"))
          (t (tuatara.buffer:widen-buffer buffer)
             (let ((added (and (not (tuatara.buffer:buffer-modified-p buffer))
                               (tuatara.io:append-from-disk buffer))))
               (cond (added
                      (setf (tuatara.buffer:buffer-local buffer :disk-state-said) nil)
                      (parse-afresh buffer)
                      (message "Read what ~a grew by on disk (~a)" (tuatara.buffer:buffer-name buffer)
                               (octets-words added)))
                     ((null (tuatara.buffer:buffer-local buffer :reread))
                      (start-reload buffer :asked t)
                      (message "Reading ~a again" (tuatara.buffer:buffer-name buffer)))
                     (t (reload-and-say buffer :asked t))))))))

(define-command follow-file (:cursors :once)
  "Keep the current buffer up with its file on disk, or stop. What another
program appends to the file is added at once, even with changes of your own in
the buffer, and with point at the end it stays at the end, as tail -f has it.
A file rewritten is read again when the buffer has no changes of its own,
point staying on the same text; undo gives the text before the last such
reading, then the one from before them all. The mode line says Following.
*RELOAD-CHANGED-FILES* does this for every buffer."
  (let* ((buffer (current-buffer)) (on (not (following-p buffer))))
    (cond ((null (tuatara.buffer:buffer-file buffer)) (message "This buffer visits no file"))
          (t (setf (tuatara.buffer:buffer-local buffer :follow-file) (if on :on :off))
             (let ((done (and on (catch-up buffer))))
               (message "~:[No longer following~;Following~] ~a~@[ (~a)~]" on (tuatara.buffer:buffer-name buffer)
                        (case done
                          (:appended "added what it grew by")
                          (:reading "reading it again")
                          (:reloaded "read it again"))))))))

(defun wait-for-counting (buffer &optional line)
  "Wait for the lines of BUFFER's text to be counted in the background, for a
command that needs them (going to a line, say). It waits for all of them, or
with LINE, from 0, only until the count has passed that line. Far into a large
file on a slow drive, that line is there as soon as the lines before it are
counted, not the whole file. The echo area shows how far the count has got;
\\`C-g' gives up the command, the counting going on; other keys wait their
turn; a counting that failed gives an error saying why. With LINE, where that
line starts; NIL when the lines are all counted by then, or there is no
counting. Outside a command loop the lines are counted there and then (NIL
with LINE). Refused, saying so, while the file is still arriving
\(BUFFER-ARRIVING-P)."
  (when (tuatara.io:buffer-arriving-p buffer)
    (refuse "The lines of ~a are counted once the whole file has arrived" (tuatara.buffer:buffer-name buffer)))
  (let ((editor *editor*))
    (if (or (null editor) (null (editor-frontend editor)))
        (unless line
          (tuatara.buffer:buffer-adopt-text buffer (tuatara.text:index-rope (tuatara.buffer:buffer-text buffer)))
          nil)
        (loop
          (tuatara.io:finish-indexing)
          (when (tuatara.buffer:buffer-indexed-p buffer) (return nil))
          (let ((start (and line (tuatara.io:counted-line-start buffer line))))
            (when start (return start)))
          (when (eq (tuatara.buffer:buffer-local buffer :index-failed) (tuatara.buffer:buffer-text buffer))
            (refuse "The lines of ~a could not be counted: ~a" (tuatara.buffer:buffer-name buffer)
                    (tuatara.buffer:buffer-local buffer :index-error)))
          (let ((job (or (tuatara.io:index-job-of buffer) (tuatara.io:start-indexing buffer))))
            (unless job (return nil))
            (unless (wait-until-interruptibly
                     (lambda () (or (not (eq (tuatara.io:index-job-status job) :running))
                                    (and line (tuatara.io:counted-line-start buffer line))))
                     :message (lambda ()
                                (if line
                                    (format nil "Counting the lines of ~a up to line ~:d: ~d%"
                                            (tuatara.buffer:buffer-name buffer) (user-count-number line :line)
                                            (tuatara.runtime:running-percent
                                             (or (tuatara.io:counted-lines buffer) 0) line))
                                    (format nil "Counting the lines of ~a: ~d%"
                                            (tuatara.buffer:buffer-name buffer) (tuatara.io:index-progress job)))))
              (keyboard-quit-signal)))))))

(defmethod tuatara.buffer:host-wait-for-index ((host defaults-host) buffer)
  "Wait for BUFFER's lines to be counted in the background (WAIT-FOR-COUNTING)."
  (wait-for-counting buffer))

(defmethod tuatara.runtime:host-wait-for-job ((host defaults-host) job words)
  "Wait for JOB to end, the echo area showing WORDS while it takes a while;
\\`C-g' gives up what waited, JOB going on. A job that got no thread has ended
already."
  (let ((thread (tuatara.runtime:job-thread job)))
    (unless (or (null thread) (wait-interruptibly thread :message words))
      (keyboard-quit-signal))))

(define-setting *open-binary-files-safely* t
  "Whether a file that looks binary opens safely, as \\[find-file-safely] opens
it.
A file looks binary when it has a null (NUL) octet in its first 64 KB, as
executables, archives and disk images have and text has not.
\\[end-safe-visit] opens one as usual after all.
- t: such a file opens safely.
- nil: it opens as any file."
  :values boolean)

(defun visit-safely-reason (path &optional stamp usual)
  "Why the file at PATH opens safely although that was not asked for: it is
untrusted (UNTRUSTED-REASON, which given its STAMP counts another name it has
too), or it looks binary while *OPEN-BINARY-FILES-SAFELY* is true; NIL for
none. With USUAL, for a file read again in a buffer taken out of its safe
visit, only its being evidence counts (EVIDENCE-REASON), as only that keeps a
file opened safely (\\[end-safe-visit]). The copy of a file read from
another machine (REMOTE-COPY-P) is judged as that file is where it is read
\(VISIT-REMOTE), not as a copy. The kind of reason is a second value
\(TUATARA.IO:SAFE-VISIT-KIND): UNTRUSTED-REASON's, or :BINARY."
  (cond ((remote-copy-p path)
         (and (not usual) *open-binary-files-safely* (binary-reason path)))
        (usual (evidence-reason path stamp))
        (t (multiple-value-bind (words kind) (untrusted-reason path stamp)
             (if words
                 (values words kind)
                 (and *open-binary-files-safely* (binary-reason path)))))))

(defun binary-reason (path)
  "Why the file at PATH opens safely when it looks binary, and :BINARY, the
kind of that reason; NIL when it does not look binary."
  (and (tuatara.io:binary-head-p (tuatara.io:file-head path))
       (values "it looks binary (*open-binary-files-safely*)" :binary)))

(defmethod tuatara.io:host-visit-safely-reason ((host defaults-host) path &optional stamp usual)
  "Why the file at PATH opens safely although not asked to, and the kind of
reason (VISIT-SAFELY-REASON, USUAL as there)."
  (visit-safely-reason path stamp usual))

(defun say-why-safe (buffer &optional also)
  "Say why BUFFER's file opened safely, when that was not asked for, after
ALSO, what else there is to say of how it opened (why it is not shown as a
picture or a mailbox), which comes first when there is something."
  (let ((why (tuatara.io:safe-visit-reason buffer)))
    (when why
      (message "~:[~a~;~:*~a. It~*~] opened safely: ~a; ~a"
               also (tuatara.buffer:buffer-name buffer) why (end-safe-visit-words buffer)))))

;;; Directories watched on disk, for whichever parts want them

(defvar *directory-followers* '()
  "The parts that follow directories on disk, each (WANTED CHANGED TELLS READ):
WANTED a function of no arguments returning the directories (native names
ending in /) the part wants watched now, CHANGED a function called with those
of them the watcher found changed (a file in one made, deleted, renamed or
written). With TELLS true the part calls DIRECTORIES-FOLLOWED-CHANGED whenever
what WANTED returns changes, and WANTED is asked only then and when a buffer
is killed; else it is asked at every tick. READ, or NIL, is a function giving
for one of its directories the stamp it had when the part read it.")

(defvar *directories-followed* '()
  "What each part of *DIRECTORY-FOLLOWERS* wanted watched at the last tick, each
\(WANTED . DIRECTORIES), so that the watcher is told only when that changed.")

(defvar *directories-followed-count* (list 0)
  "A cons whose car counts the calls of DIRECTORIES-FOLLOWED-CHANGED.")

(defvar *directories-followed-seen* -1
  "The count of *DIRECTORIES-FOLLOWED-COUNT* at the last tick.")

(defun directories-followed-changed ()
  "Say that the directories a part following them (FOLLOW-DIRECTORIES-FOR with
TELLS) wants watched have changed, from any thread: they are asked for at the
next tick."
  (sb-ext:atomic-incf (car *directories-followed-count*))
  nil)

(defun follow-directories (editor)
  "Tick function: have the watcher watch the directories every part of
*DIRECTORY-FOLLOWERS* wants, telling it only when they changed (a part's list
the same object as before, or alike, costs nothing to compare; a directory
kept read has tens of thousands), and tell each part of those found changed.
A part that tells of its changes is asked only after it did."
  (declare (ignore editor))
  (let* ((count (car *directories-followed-count*))
         (told (/= count *directories-followed-seen*))
         (moved nil))
    (unless (and (= (length *directory-followers*) (length *directories-followed*))
                 (loop for follower in *directory-followers*
                       for kept in *directories-followed*
                       always (eq (first follower) (car kept))))
      (setf *directories-followed* (loop for (want) in *directory-followers* collect (list want))
            told t
            moved t))
    (loop for (want nil tells) in *directory-followers*
          for kept in *directories-followed*
          unless (and tells (not told))
            do (let ((new (ignoring-errors-reported ("asking which directories to follow") (funcall want))))
                 (unless (or (eq new (cdr kept)) (equal new (cdr kept)))
                   (setf (cdr kept) new
                         moved t))))
    (setf *directories-followed-seen* count)
    (when moved
      (tuatara.io:watch-directories (loop for (nil nil nil read) in *directory-followers*
                                          for (nil . list) in *directories-followed*
                                          collect (cons list read))))
    (let ((changed (tuatara.io:take-directory-news)))
      (when changed
        (loop for (nil told) in *directory-followers*
              do (ignoring-errors-reported ("telling of directories changed") (funcall told changed))))))
  nil)

(defun buffer-leaving-followers (buffer)
  "Say that BUFFER, about to be killed, may take with it directories a part
follows (DIRECTORIES-FOLLOWED-CHANGED)."
  (declare (ignore buffer))
  (directories-followed-changed))

(defun follow-directories-for (wanted changed &key tells read)
  "Have the directories WANTED returns watched on disk, and CHANGED called with
those found changed (see *DIRECTORY-FOLLOWERS*). With TELLS, WANTED is asked
only after DIRECTORIES-FOLLOWED-CHANGED is called, which the part does
whenever what WANTED returns changes, or a buffer is killed: nothing is
asked at each tick. A directory not watched until now is told to CHANGED once
as its watch begins, for what changed in it before; with READ, a function
giving the stamp one of the directories had when the part read it
\(TUATARA.IO:DIRECTORY-ENTRIES's third value), or NIL when that is not known,
only when it has changed since."
  (setf *directory-followers*
        (append (remove wanted *directory-followers* :key #'car) (list (list wanted changed tells read)))
        *directories-followed-seen* -1))

(defun install-files ()
  "Let saves, snapshots, countings of lines and the watcher of files on disk
tick, what they find show in the mode line, a buffer's private directory be
deleted when it is killed (FORGET-PRIVATE-DIRECTORY) and kept fresh while it
lives (KEEP-PRIVATE-DIRECTORIES-FRESH), \\[wipe-file] be refused in a buffer opened
safely, and the evidence directories be marked (INSTALL-EVIDENCE)."
  (pushnew 'wipe-file *file-changing-commands*)
  (pushnew 'files-tick *tick-functions*)
  (pushnew 'follow-directories *tick-functions*)
  (pushnew 'buffer-leaving-followers tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'keep-private-directories-fresh *tick-functions*)
  (pushnew 'forget-private-directory tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'files-mode-line *mode-line-functions*)
  (pushnew 'safe-mode-line *mode-line-name-functions*)
  (install-evidence))

(defun file-octets-shown-p (buffer)
  "True when BUFFER's text is the octets of the file it visits, as they were
read or last saved, a line of the text a line of the file; else NIL, with the
words saying why as a second value: no file, a view made from the file (an
Office document's text, a PDF's pages), its octets shown in hex, or text
decrypted from it. A command that keeps something about a file's lines asks
this first. Never touches the file system. Complexity: O(1)."
  (cond ((null (tuatara.buffer:buffer-file buffer)) (values nil "this buffer visits no file"))
        ((null (tuatara.io:buffer-file-stamp buffer))
         (values nil "this buffer shows a view made from its file, not the file's own text"))
        ((tuatara.buffer:hex-view-p buffer) (values nil "this buffer shows its file's octets in hex"))
        ((or (tuatara.io:buffer-plaintext-p buffer) (tuatara.buffer:buffer-local buffer :encrypted))
         (values nil "this buffer shows text decrypted from its file"))
        (t t)))
