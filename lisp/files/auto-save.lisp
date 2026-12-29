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
;;;; A copy goes only when its text is where it belongs, or when a person says
;;;; so. A buffer deletes the copy it wrote itself (DELETE-AUTO-SAVE), and the one
;;;; whose changes it took in, once they are saved; one it found, left by another
;;;; buffer or a second Tuatara, it neither deletes nor writes over: its own
;;;; changes then go beside it, in a copy with ~2, ~3 and so on after its name.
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
  "The auto-saved copy of FILE, a file's name as BUFFER-VISITED-NAME gives it: a
native name, or /ssh:HOST:/path on another machine. Its whole name is written as one
name in DIRECTORY (AUTO-SAVE-DIRECTORY, TUATARA.IO:PATH-FILE-NAME), or, for
a name too long for that, its start and a number made from all of it, its
own name then kept beside it in NAME.path. FILE may have more copies than this
one (NUMBERED-COPY)."
  (concatenate 'string directory (tuatara.io:path-file-name file)))

(defparameter *many-copies* 9
  "How many auto-saved copies of one file are made in a directory (NUMBERED-COPY) before
a new one takes the place of an old one, where there is one (OLD-COPIES).")

(defparameter *most-copies* 99
  "The most auto-saved copies one file has in a directory (NUMBERED-COPY), when none of
them is old (OLD-COPIES): then no more are written, which is said (JOB-TAKE-IN).")

(defparameter *copy-kept* (* 7 24 3600)
  "How long, in seconds, no other takes the place of an auto-saved copy after it was last
used (COPY-LAST-USED).")

(defun numbered-copy (first number)
  "The place of the copy NUMBER, from 1, of the file whose first copy is at FIRST
\(AUTO-SAVE-PATH): FIRST itself, then FIRST~2, FIRST~3 and so on, each with the
file's name kept beside it (SHORTENED-COPY-P)."
  (if (= number 1) first (format nil "~a~~~d" first number)))

(defun first-copy (copy)
  "Where the first copy is of the file the auto-saved COPY is of: COPY without the
number NUMBERED-COPY put after it."
  (let ((mark (position #\~ copy :from-end t)))
    (if (and mark (<= 2 (- (length copy) mark) 3) (every #'digit-char-p (subseq copy (1+ mark))))
        (subseq copy 0 mark)
        copy)))

(defun copies-of (file directory)
  "The auto-saved copies of FILE in DIRECTORY, a native name ending in /, each a
list of its path and its STAMP: the one of its own name and those beside it
\(NUMBERED-COPY). Reads the directory: for a thread of its own."
  (let ((first (auto-save-path file directory)))
    (loop for (name nil nil own stamp) in (tuatara.io:directory-entries directory :stamps t)
          for copy = (concatenate 'string directory name)
          when (and stamp (eq own :regular) (string= first (first-copy copy)))
            collect (list copy stamp))))

(defun auto-save-wanted-p (buffer)
  "True when BUFFER's changes not saved may be auto-saved: it visits a file,
was not opened safely, is not an encrypted file's text, can change or was
changed before it could no more (a file that became evidence meanwhile), is no
larger than *AUTO-SAVE-SIZE-LIMIT*, and is not one of the system's made-up
files."
  (and *auto-save*
       (tuatara.buffer:buffer-file buffer)
       (not (tuatara.io:safe-visit-p buffer))
       (not (tuatara.io:buffer-plaintext-p buffer))
       (or (not (buffer-read-only-p buffer)) (tuatara.buffer:buffer-modified-p buffer))
       (not (eq (tuatara.buffer:buffer-local buffer :file-class) :pseudo))
       (<= (tuatara.buffer:buffer-size buffer) *auto-save-size-limit*)))

(defun shortened-copy-p (name)
  "True when NAME, an entry of the auto-save directory, does not tell by itself the
name of the file it is of: it was shortened (AUTO-SAVE-PATH) or has a number after
it (NUMBERED-COPY), and holds the ~ only such a name has. Only such a copy has the
file's name kept beside it, in NAME.path."
  (and (find #\~ name) t))

(defun copy-note-path (copy)
  "Where what is noted of the auto-saved COPY of a file on another machine is kept
\(WRITE-COPY-NOTE): beside it, its name one no copy has (AUTO-SAVE-NAME-FILE-P)."
  (concatenate 'string copy "~.path"))

(defun files-beside (copy)
  "The files that may be beside the auto-saved COPY and go when it goes: what is noted of
it, and its file's name when its own does not tell it (SHORTENED-COPY-P)."
  (cons (copy-note-path copy)
        (when (shortened-copy-p (tuatara.io:native-file-name copy)) (list (concatenate 'string copy ".path")))))

(defun size-and-time (stamp)
  "The size and the time of the last change in STAMP, a list, as WRITE-COPY-NOTE keeps them."
  (list (tuatara.io:stamp-size stamp) (tuatara.io:stamp-mtime stamp)))

(defun write-copy-note (copy there &optional passed)
  "Note beside the auto-saved COPY of a file on another machine what cannot be told from
COPY itself: THERE, how the file there was when the text COPY changes was read or sent
\(REMOTE-FILE-THERE), with :SENDING after it while a text was being sent there from
here (THERE-TO-NOTE), or NIL when it is not known; and with PASSED, COPY's STAMP, that a
later text was sent since (PASS-COPIES-OVER), which holds for COPY as PASSED says it is
and no longer once it is written again."
  (let ((note (copy-note-path copy)))
    (tuatara.io:with-file-at-once (note)
      (tuatara.io:write-private-file
       note (format nil "~@[there ~{~(~a~)~^ ~}~%~]~@[passed ~{~d~^ ~}~%~]"
                    there (and passed (size-and-time passed)))))))

(defun read-copy-note (copy stamp)
  "What is noted beside the auto-saved COPY, whose STAMP is STAMP (WRITE-COPY-NOTE): two
values, how the file there was, or NIL when that is not known, and true when a later
text was sent since COPY was written. A line that is not whole tells nothing. Reads a
file: for a thread of its own."
  (let ((text (or (ignoring-errors-reported ("reading what is noted of ~a" copy)
                    (tuatara.io:file-text (copy-note-path copy) :limit 1000 :missing nil))
                  "")))
    (flet ((noted (line)
             (let ((words (nth-value 1 (cl-ppcre:scan-to-strings line text))))
               (and words (list* (parse-integer (aref words 0)) (parse-integer (aref words 1))
                                 (and (find "sending" words :test #'equal) '(:sending)))))))
      (values (noted "(?m)^there (-?[0-9]+) (-?[0-9]+)(?: (sending))?\\n")
              (equal (noted "(?m)^passed ([0-9]+) ([0-9]+)\\n") (size-and-time stamp))))))

(defun delete-auto-save-files (copy)
  "Delete the auto-saved copy at COPY, and what is kept beside it (FILES-BESIDE): true when
they are gone. For any thread."
  (ignoring-errors-reported ("deleting ~a" copy)
    (tuatara.io:remove-file-if-there copy)
    (mapc #'tuatara.io:remove-file-if-there (files-beside copy))
    t))

(defun copy-last-used (stamp)
  "When the auto-saved copy whose STAMP is STAMP was last written, taken back or known to
be that of a buffer in a Tuatara still running (MARK-COPY-USED), a universal time."
  (mtime-universal-time (max (tuatara.io:stamp-mtime stamp) (tuatara.io:stamp-ctime stamp))))

(defun mark-copy-used (copy)
  "Mark the auto-saved COPY as used now, so that no other takes its place for a time
\(OLD-COPIES), in another Tuatara neither: its change time (ctime) alone is made new, by
giving it the permissions it has. For a thread of its own."
  (ignoring-errors-reported ("marking ~a as used" copy)
    (tuatara.io:with-file-at-once (copy) (tuatara.io:set-path-mode copy #o600))))

(defun marked-as-used-p (copy stamp)
  "Mark the auto-saved COPY, whose STAMP was STAMP, as used (MARK-COPY-USED): true when its
change time (ctime) tells so then. On a drive that keeps none, or where the permissions
may not be changed, when a copy was last used is not known."
  (mark-copy-used copy)
  (let ((now (tuatara.io:path-stamp copy :follow nil :failure nil)))
    (and now (/= (tuatara.io:stamp-ctime now) (tuatara.io:stamp-ctime stamp)))))

(define-record (written-copy (:constructor make-written-copy (writer path stamp)) (:copier nil))
  "An auto-saved copy a buffer of this session wrote."
  (writer nil :read-only t :documentation "A weak pointer to the buffer that wrote WRITTEN-COPY.")
  (path nil :read-only t :documentation "The native name of WRITTEN-COPY.")
  (stamp nil :read-only t :documentation "The STAMP of WRITTEN-COPY as it was written."))

(define-record (taken-copy (:constructor make-taken-copy (copy file place there changed)) (:copier nil))
  "The auto-saved copy whose changes a buffer took in (RECOVER-FILE)."
  (copy nil :read-only t :documentation "The WRITTEN-COPY of TAKEN-COPY, its stamp as it was read.")
  (file nil :read-only t :documentation "The file whose changes TAKEN-COPY held (BUFFER-VISITED-NAME).")
  (place nil :read-only t :documentation "The place in the buffer's undo history just after TAKEN-COPY
was taken in (MAKE-UNDO-PLACE).")
  (there nil :read-only t :documentation "How the file on another machine was when the text TAKEN-COPY
changes was read or sent, as noted beside it (READ-COPY-NOTE), or NIL.")
  (changed nil :documentation "What CHANGED-THERE says of that file and TAKEN-COPY, until writing over it is
agreed to; else NIL."))

(defun copies-taken-in ()
  "The native names of the auto-saved copies whose changes the buffers of this session
took in and have not saved, undone since or not."
  (loop for buffer in tuatara.buffer:*buffers*
        for taken = (tuatara.buffer:buffer-local buffer 'auto-save-taken)
        when taken collect (written-copy-path (taken-copy-copy taken))))

(defun old-copies (copies)
  "Those of COPIES (COPIES-OF) that a new copy may take the place of, not used for longer
than *COPY-KEPT*, the one used longest ago first."
  (flet ((used (copy) (copy-last-used (second copy))))
    (sort (loop for copy in copies
                when (> (- (get-universal-time) (used copy)) *copy-kept*) collect copy)
          #'< :key #'used)))

(defun auto-save-files-of (file)
  "The files keeping the auto-saved changes of FILE that are there: its copies
\(COPIES-OF), and what is kept beside them."
  (loop for (copy) in (copies-of file (auto-save-directory))
        collect copy
        append (remove-if-not (lambda (path) (tuatara.io:path-stamp path :follow nil :failure nil))
                              (files-beside copy))))

(defun forget-copy-written (copy)
  "Have the changes not saved of the buffers visiting the file whose auto-saved
copy was COPY, deleted now, count as not copied, so that they are written again.
On the editor's thread."
  (let ((first (first-copy copy)))
    (dolist (buffer tuatara.buffer:*buffers*)
      (let ((file (tuatara.buffer:buffer-local buffer 'auto-save-file)))
        (when (and file
                   (tuatara.buffer:buffer-local buffer 'auto-save-written)
                   (string= first (auto-save-path file)))
          (setf (tuatara.buffer:buffer-local buffer 'auto-save-written) nil
                (tuatara.buffer:buffer-local buffer 'auto-save-seen) nil))))))

(defun text-copied-p (buffer)
  "True when BUFFER's text as it is now was written to its auto-saved copy; the
disk is not looked at."
  (and (tuatara.buffer:buffer-local buffer 'auto-save-file)
       (eql (tuatara.buffer:buffer-local buffer 'auto-save-written) (tuatara.buffer:buffer-content-number buffer))))

(defun copies-kept (buffers seconds &key asking)
  "Those of BUFFERS whose text as it is now is in their auto-saved copies
\(TEXT-COPIED-P), and the copies there as they were written: looked for on a thread of its own, for
SECONDS at most, as their drive may not answer; those it has not told of by then
count as not kept, and so does a copy in memory (COPY-IN-MEMORY-P). With ASKING
the editor reads keys meanwhile."
  (let* ((directory (and (some #'text-copied-p buffers) (auto-save-directory)))
         (copied (and directory (not (copy-in-memory-p directory)) (remove-if-not #'text-copied-p buffers)))
         (copies (loop for buffer in copied collect (own-copy buffer directory))))
    (when copied
      (let ((look (tuatara.runtime:make-guarded-thread
                   (lambda ()
                     (loop for copy in copies collect (and copy (written-copy-stands-p copy))))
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

(define-record (auto-save-job (:include tuatara.runtime:job)
                             (:constructor make-auto-save-job (buffer content copy))
                             (:copier nil))
  "BUFFER's text, CONTENT the number of the text it is, written to its
auto-saved copy, at COPY or beside it, in the background, a job."
  (content nil :documentation "The number of the text of the buffer of AUTO-SAVE-JOB that it writes.")
  (copy nil :documentation "The first copy of the file whose changes AUTO-SAVE-JOB writes (AUTO-SAVE-PATH).")
  (full nil :documentation "True when AUTO-SAVE-JOB found no place for its copy (WRITE-OWN-COPY)."))

(tuatara.runtime:define-job-words auto-save-job
  :doing "Auto-saving"
  :left-words "the auto-saved copy as it was"
  :at-exit :quiet)

(defun written-copy-stands-p (written)
  "True when WRITTEN, a WRITTEN-COPY, is there as it was written: another Tuatara has
neither deleted it nor written there."
  (let ((now (tuatara.io:path-stamp (written-copy-path written) :follow nil :failure nil)))
    (and now (tuatara.io:same-content-p now (written-copy-stamp written)))))

(define-record (kept-copy (:constructor make-kept-copy (path)) (:copier nil))
  "The auto-saved copy this session writes of one file, and what is to become of
it: written, or deleted, whichever was asked last."
  (path nil :read-only t :documentation "The native name of the first copy of KEPT-COPY's file (AUTO-SAVE-PATH).")
  (lock (sb-thread:make-mutex :name "an auto-saved copy") :read-only t
        :documentation "Held while a copy of KEPT-COPY is written or deleted; never waited for on the
editor's thread.")
  (newest nil :documentation "What is to write the copy of KEPT-COPY: the AUTO-SAVE-JOB whose text is to be
in it, or the mark of COPY-CHANGES-APART; NIL when the copy is to be gone.")
  (written nil :documentation "The WRITTEN-COPY this session wrote last of KEPT-COPY's file, or NIL.")
  (asked '() :documentation "What is asked to be deleted of KEPT-COPY and not looked at yet (UNWANTED-COPY).")
  (deletion nil :documentation "How far the deletion of the copy of KEPT-COPY is: :WAITING while a thread is
yet to look whether it is still to be gone, :DELETING while it is deleted, or
NIL."))

(defvar *kept-copies* (make-hash-table :test 'equal :synchronized t)
  "The KEPT-COPY of each file whose auto-saved copies were written or deleted in this
session, by the native name of its first copy (AUTO-SAVE-PATH).")

(defun kept-copy (copy)
  "The KEPT-COPY of the file the auto-saved COPY, a native name, is of: the same one
for all who ask, and for each copy of that file (FIRST-COPY)."
  (let ((path (first-copy copy)))
    (sb-ext:with-locked-hash-table (*kept-copies*)
      (or (gethash path *kept-copies*) (setf (gethash path *kept-copies*) (make-kept-copy path))))))

(defun written-by (kept buffer)
  "The WRITTEN-COPY of KEPT, a KEPT-COPY, when it was BUFFER that wrote it; else NIL."
  (let ((written (kept-copy-written kept)))
    (and written (eq buffer (sb-ext:weak-pointer-value (written-copy-writer written))) written)))

(defun wanted-by (kept)
  "The buffer whose text is to be in the copy of KEPT, a KEPT-COPY, or NIL."
  (let ((newest (kept-copy-newest kept)))
    (if (auto-save-job-p newest) (auto-save-job-buffer newest) (second newest))))

(defun own-copy (buffer &optional (directory (auto-save-directory)))
  "The WRITTEN-COPY BUFFER wrote of its changes in DIRECTORY, or NIL."
  (let ((file (tuatara.buffer:buffer-local buffer 'auto-save-file)))
    (and file (written-by (kept-copy (auto-save-path file directory)) buffer))))

(defun copies-going-p ()
  "True while an auto-saved copy is being deleted in the background."
  (loop for kept being the hash-values of *kept-copies* thereis (kept-copy-deletion kept)))

(defun unwanted-copy (kept asked)
  "The copy of KEPT, a KEPT-COPY, to be deleted because of ASKED, or NIL for none: the
one rule all that delete a copy go by, looked at last thing.
- a buffer: the copy it wrote itself, unless its text is to be written there again
  or another Tuatara has written there since.
- a WRITTEN-COPY: the one taken into a buffer, now saved, if it is as it was then.
- a path: a person named that copy. It goes whoever wrote it, unless a buffer's text
  is to be written there again."
  (let* ((written (kept-copy-written kept))
         (writer (and written (sb-ext:weak-pointer-value (written-copy-writer written))))
         (wanted (and writer (eq writer (wanted-by kept)))))
    (etypecase asked
      (written-copy (and (written-copy-stands-p asked) (written-copy-path asked)))
      (string (unless (and wanted (string= asked (written-copy-path written)))
                (and (tuatara.io:path-stamp asked :follow nil :failure nil) asked)))
      (tuatara.buffer:buffer
       (and (eq asked writer) (not wanted) (written-copy-stands-p written) (written-copy-path written))))))

(defun delete-unwanted-copy (kept)
  "Delete the copies of KEPT, a KEPT-COPY, asked to be gone that are still to be, told
last thing (UNWANTED-COPY): true when one was there and is gone. On a thread of its
own."
  (let ((left '()) (gone nil))
    (labels ((take-asked ()
               (loop for asked = (kept-copy-asked kept)
                     until (eq asked (sb-ext:compare-and-swap (kept-copy-asked kept) asked '()))
                     finally (return asked)))
             (refused-p (path) (tuatara.io:writing-refusal path :follow nil))
             (settled-p (asked)
               (let ((path (unwanted-copy kept asked)))
                 (or (null path)
                     (and (not (refused-p path)) (delete-auto-save-files path) (setf gone t)))))
             (attempt ()
               (sb-thread:with-mutex ((kept-copy-lock kept))
                 (sb-ext:compare-and-swap (kept-copy-deletion kept) :waiting :deleting)
                 (setf left (remove-if #'settled-p (append (take-asked) left)))
                 (sb-ext:compare-and-swap (kept-copy-deletion kept) :deleting (and left :waiting))
                 (and left (notany (lambda (asked)
                                     (let ((path (unwanted-copy kept asked))) (and path (refused-p path))))
                                   left)))))
      (loop repeat 5 while (attempt))
      gone)))

(defun wait-for-copies-deleted ()
  "Wait a moment (TUATARA.RUNTIME:*STOP-WAIT*) for the auto-saved copies being deleted
to be gone, as the editor ends."
  (tuatara.runtime:wait-until (lambda () (not (copies-going-p))) tuatara.runtime:*stop-wait* :interval 1/100))

(defun delete-in-background (kept-copies)
  "Delete the copies of KEPT-COPIES asked to be gone (KEPT-COPY-ASKED) on a thread of
its own, and have an open list of the copies shown again. It goes on in the
background when their drive is slow (ONCE-COPIES-ANSWER)."
  (let ((going (loop for kept in (remove-duplicates kept-copies)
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

(defun delete-auto-save-copies (copies)
  "Delete those of COPIES, auto-saved copies a person named, that are there, whoever
wrote them, and the names kept beside them (DELETE-AUTO-SAVE-FILES), their changes
to be copied again where a buffer still holds them (FORGET-COPY-WRITTEN). One
written anew meanwhile is not deleted (UNWANTED-COPY)."
  (mapc #'forget-copy-written copies)
  (delete-in-background
   (loop for path in copies
         for kept = (kept-copy path)
         for written = (kept-copy-written kept)
         when (and written (string= path (written-copy-path written)))
           do (setf (kept-copy-newest kept) nil)
         do (sb-ext:atomic-push path (kept-copy-asked kept))
         collect kept)))

(defun text-only-here-p (buffer)
  "True when BUFFER's text is not where its file is: it has changes not saved, or
saved ones on their way to another machine (BEING-SENT-P)."
  (or (tuatara.buffer:buffer-modified-p buffer) (being-sent-p buffer)))

(defun text-in-its-place-p (buffer)
  "True when BUFFER's text is where it belongs, in its file, and on its machine when
that is another one: its auto-saved copy is of no more use."
  (not (or (text-only-here-p buffer) (text-awaits-sending-p buffer))))

(defun auto-save-saved (buffer)
  "After-save function: delete BUFFER's auto-saved copy (DELETE-AUTO-SAVE); that of
a file on another machine only once its text is there, by what sends it."
  (unless (and (buffer-remote buffer) (not (text-in-its-place-p buffer)))
    (delete-auto-save buffer)))

(defun delete-own-copies (buffer first-copies)
  "Delete those of the auto-saved copies BUFFER wrote itself of the files whose first
copies are FIRST-COPIES (AUTO-SAVE-PATH). What another buffer or another Tuatara
wrote stays, and so does what a visit found there (UNWANTED-COPY)."
  (delete-in-background
   (loop for first in first-copies
         for kept = (kept-copy first)
         for wanted = (eq buffer (wanted-by kept))
         when (or wanted (written-by kept buffer))
           do (when wanted (setf (kept-copy-newest kept) nil))
              (sb-ext:atomic-push buffer (kept-copy-asked kept))
           and collect kept)))

(defun delete-auto-save (buffer &optional copy)
  "Delete the auto-saved copy BUFFER wrote of its changes, no longer needed, and its
name kept beside it, when there is one, and the copies it made under the names its
file had before, when it was renamed or written as another file since
\(DELETE-OWN-COPIES), and those of these in memory (AUTO-SAVE-MEMORY-DIRECTORY);
COPY, where it had one written, too when given. A copy whose changes BUFFER took in
goes with them (DELETE-TAKEN-COPY)."
  (let ((files (remove-duplicates
                (remove nil (list* (tuatara.buffer:buffer-local buffer 'auto-save-file) (buffer-visited-name buffer)
                                   (tuatara.buffer:buffer-local buffer 'auto-save-former)))
                :test #'string=)))
    (delete-own-copies buffer
                       (append (and copy (list copy))
                               (loop for directory in (and files (list (auto-save-directory)
                                                                       (auto-save-memory-directory)))
                                     when directory
                                       append (loop for file in files collect (auto-save-path file directory))))))
  (delete-taken-copy buffer)
  (dolist (name '(auto-save-written auto-save-seen auto-save-failed auto-save-file auto-save-for auto-save-former))
    (setf (tuatara.buffer:buffer-local buffer name) nil)))

(defun file-as-kept (buffer)
  "What BUFFER keeps of the file it visits, the same object until it visits another or
its file is given another name: its REMOTE-FILE for one on another machine, else its
file as given, or NIL."
  (or (buffer-remote buffer) (tuatara.buffer:buffer-file buffer)))

(defun note-auto-save-file (buffer file)
  "Note that BUFFER's changes are auto-saved as those of FILE, its file's name as it
is now (BUFFER-VISITED-NAME), what it keeps of that file (FILE-AS-KEPT) noted too, so
that a file not renamed since is told at a glance (AUTO-SAVE-FOLLOW-FILE)."
  (setf (tuatara.buffer:buffer-local buffer 'auto-save-file) file
        (tuatara.buffer:buffer-local buffer 'auto-save-for) (file-as-kept buffer)))

(defun auto-save-follow-file (buffer)
  "When BUFFER's file has been given another name since its changes were
auto-saved, have them auto-saved under the new one; the copy made under the old
name goes once that is done (AUTO-SAVE-FORMER). A file not given another file name
since is told without making its name again: nothing is made for each key typed."
  (let ((before (tuatara.buffer:buffer-local buffer 'auto-save-file))
        (file (file-as-kept buffer)))
    (when (and before (not (eq file (tuatara.buffer:buffer-local buffer 'auto-save-for)))
               (not (tuatara.buffer:buffer-local buffer 'auto-save-job)))
      (if (equal before (buffer-visited-name buffer))
          (setf (tuatara.buffer:buffer-local buffer 'auto-save-for) file)
          (progn (push before (tuatara.buffer:buffer-local buffer 'auto-save-former))
                 (setf (tuatara.buffer:buffer-local buffer 'auto-save-written) nil
                       (tuatara.buffer:buffer-local buffer 'auto-save-file) nil
                       (tuatara.buffer:buffer-local buffer 'auto-save-for) nil))))))

(defun delete-former-copies (buffer)
  "Delete the copies BUFFER wrote under the names its file had before
\(AUTO-SAVE-FOLLOW-FILE), its changes being in one under the name it has now."
  (let ((former (remove (tuatara.buffer:buffer-local buffer 'auto-save-file)
                        (tuatara.buffer:buffer-local buffer 'auto-save-former) :test #'equal)))
    (when former (delete-own-copies buffer (mapcar #'auto-save-path former)))
    (setf (tuatara.buffer:buffer-local buffer 'auto-save-former) nil)))

(defmethod tuatara.runtime:job-holds-queue-p ((job auto-save-job))
  "False: other work on the buffer need not wait for its auto-save."
  nil)

(defmethod tuatara.runtime:job-shows-processing-p ((job auto-save-job))
  "False: an auto-save is not shown as work under way in the mode line."
  nil)

(defun write-auto-save (rope file copy &optional (expected :any))
  "Write ROPE, the text of a buffer visiting FILE (BUFFER-VISITED-NAME), to COPY, one
of its auto-saved copies (AUTO-SAVE-PATH, NUMBERED-COPY), for you alone, and before it
FILE's name beside it when COPY's name does not tell it: these two files whether or
not every drive that may lead to evidence answers (TUATARA.IO:WITH-FILE-AT-ONCE).
EXPECTED is what is there, as TUATARA.IO:WRITE-TEXT-FILE has it. Returns the
copy's STAMP."
  (when (shortened-copy-p (tuatara.io:native-file-name copy))
    (let ((name (concatenate 'string copy ".path")))
      (tuatara.io:with-file-at-once (name)
        (tuatara.io:write-private-file name file))))
  (tuatara.io:with-file-at-once (copy)
    (values (tuatara.io:write-text-file rope copy :expected expected :follow-links nil :mode (constantly #o600)))))

(defun there-to-note (buffer)
  "How the file on another machine BUFFER visits was when the text its changes are made to
was read or sent, to be noted beside their copy (WRITE-COPY-NOTE), with :SENDING after
it while a text is on its way there, as the file may be that text by the time it is
asked. With the changes of an older copy taken in, and writing over what came there
since not agreed to, it is as it was for that copy, or NIL when that was not known. NIL
for a file here."
  (let ((taken (taken-copy-in buffer)) (there (remote-file-there buffer)))
    (cond ((and taken (taken-copy-changed taken)) (taken-copy-there taken))
          ((and there (being-sent-p buffer)) (append there '(:sending)))
          (t there))))

(defun write-own-copy (kept rope file buffer there)
  "Write ROPE, the text of BUFFER, which visits FILE, to an auto-saved copy of BUFFER's
own, for a file on another machine with THERE noted beside it (THERE-TO-NOTE). It is
noted in KEPT, FILE's KEPT-COPY, whose lock is held, and goes where BUFFER wrote
before, if that is as it left it or gone, else at the first place of FILE's copies
\(NUMBERED-COPY) where nothing is. So no copy is written over that was left by another
buffer, by a session before or by another Tuatara, but past *MANY-COPIES*: then this one
takes the place of an old one, which is said, if there is one (OLD-COPIES), known to be
old (MARKED-AS-USED-P) and not taken into a buffer here (COPIES-TAKEN-IN). True when it is
written, NIL when there are *MOST-COPIES* and none is old."
  (let* ((own (written-by kept buffer))
         (now (and own (tuatara.io:path-stamp (written-copy-path own) :follow nil))))
    (labels ((own-place-p (place) (and own (string= place (written-copy-path own))))
             (written-p (place now)
               (handler-case
                   (progn
                     ;; what is noted there is of another copy, or of one deleted
                     (when (and (remote-name-p file) (not (own-place-p place)))
                       (tuatara.io:remove-file-if-there (copy-note-path place)))
                     (setf (kept-copy-written kept)
                           (make-written-copy (sb-ext:make-weak-pointer buffer) place
                                              (write-auto-save rope file place now)))
                     ;; after the copy: cut short between them, a save of it asks once too often, not too seldom
                     (when (remote-name-p file) (write-copy-note place there))
                     t)
                 ;; another Tuatara was there first
                 (tuatara.io:file-changed-on-disk () nil)))
             (free-place-p (first last)
               (loop for number from first to last
                     for place = (numbered-copy (kept-copy-path kept) number)
                     thereis (and (null (tuatara.io:path-stamp place :follow nil)) (written-p place nil))))
             (old-place-p ()
               (loop for (place stamp) in (old-copies (copies-of file (tuatara.io:parent-path (kept-copy-path kept))))
                     when (and (not (member place (copies-taken-in) :test #'string=))
                               (marked-as-used-p place stamp)
                               (written-p place stamp))
                       do (message "The oldest auto-saved copy of ~a, of ~a, made way for a new one"
                                   (tuatara.buffer:buffer-name buffer)
                                   (short-time-words (stamp-modified-time stamp)))
                          (return t))))
      (or (and own
               (or (null now) (tuatara.io:same-content-p now (written-copy-stamp own)))
               (written-p (written-copy-path own) now))
          (free-place-p 1 *many-copies*)
          (old-place-p)
          (free-place-p (1+ *many-copies*) *most-copies*)))))

(defparameter *auto-save-wait* 30
  "The most seconds the auto-saved copies are waited for as the editor is left
\(AUTO-SAVE-EVERY-CHANGE).")

(defun start-auto-save (buffer)
  "Write BUFFER's text as it is now to its auto-saved copy, a job in the
background: not when the copy is to be gone, or to hold a newer text, by the
time it would be written (KEPT-COPY-NEWEST). A copy found there that BUFFER did not
write is left, and the text written beside it (WRITE-OWN-COPY)."
  (let* ((rope (tuatara.text:version-rope (tuatara.buffer:buffer-version buffer)))
         (file (buffer-visited-name buffer))
         (directory (auto-save-directory))
         (copy (auto-save-path file directory))
         (kept (kept-copy copy))
         (there (there-to-note buffer))
         (job (make-auto-save-job buffer (tuatara.buffer:buffer-content-number buffer) copy)))
    (setf (tuatara.buffer:buffer-local buffer 'auto-save-job) job
          (tuatara.buffer:buffer-local buffer 'auto-save-seen) nil)
    (setf (kept-copy-newest kept) job)
    (note-auto-save-file buffer file)
    (tuatara.runtime:start-job-thread
     job
     (lambda (job)
       ;; there already as a rule (MAKE-AUTO-SAVE-DIRECTORY); made for this one file otherwise
       (tuatara.io:with-file-at-once (copy) (tuatara.io:ensure-private-directory directory))
       (sb-thread:with-mutex ((kept-copy-lock kept))
         (when (and (eq job (kept-copy-newest kept)) (not (write-own-copy kept rope file buffer there)))
           (setf (auto-save-job-full job) t)
           (refuse "~a has ~d auto-saved copies, none of them old" file *most-copies*))))
     :name "tuatara auto-save")))

(defun auto-save-every-change (&key asking (seconds *auto-save-wait*))
  "Write the text of every buffer that is not where its file is (TEXT-ONLY-HERE-P)
and may be auto-saved (AUTO-SAVE-WANTED-P) to its auto-saved copy now
\(START-AUTO-SAVE), those whose copy holds them already left as they are
\(COPIES-KEPT), so that
\\[recover-file] takes them back however the editor ends next. They are waited
for, SECONDS at most in all, as a drive may not answer; with ASKING, where
someone can be asked, the editor reads keys meanwhile and \\`C-g' ends the
waiting. Two values: how many were written, and the buffers whose changes are
now in their copies, without that of one that could not be written, was not
written in time, or is in memory alone (COPY-IN-MEMORY-P)."
  (let* ((deadline (tuatara.runtime:deadline-in seconds)) (going t)
         (changed (remove-if-not (lambda (buffer)
                                   (and (text-only-here-p buffer) (auto-save-wanted-p buffer)))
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
fails after one written, and each time it fails for want of a place, as only you can
make one; one deleted since, or to hold a newer text, counts as
not written. When the buffer has nothing to save, the copy the job wrote is
deleted: the buffer was saved meanwhile, perhaps as another file, or killed. A copy
written under a name the file had before goes now (DELETE-FORMER-COPIES)."
  (let ((buffer (auto-save-job-buffer job))
        (newest (eq job (kept-copy-newest (kept-copy (auto-save-job-copy job))))))
    (when (and newest (text-in-its-place-p buffer))
      (delete-auto-save buffer (auto-save-job-copy job)))
    (when (and (live-buffer-p buffer) (eq (tuatara.buffer:buffer-local buffer 'auto-save-job) job))
      (setf (tuatara.buffer:buffer-local buffer 'auto-save-job) nil)
      (case (auto-save-job-status job)
        (:done (setf (tuatara.buffer:buffer-local buffer 'auto-save-written)
                     (and newest (text-only-here-p buffer) (auto-save-job-content job))
                     (tuatara.buffer:buffer-local buffer 'auto-save-failed) nil)
               (when (tuatara.buffer:buffer-local buffer 'auto-save-written) (delete-former-copies buffer))
               (refill-open-list "*Auto-saves*" 'auto-saves-mode))
        (:failed (cond ((auto-save-job-full job)
                        (message "~a is not auto-saved, it has ~d copies: save it, or \\[auto-saves-manager]"
                                 (tuatara.buffer:buffer-name buffer) *most-copies*))
                       ((not (tuatara.buffer:buffer-local buffer 'auto-save-failed))
                        (message "~a could not be auto-saved: ~a" (tuatara.buffer:buffer-name buffer)
                                 (or (tuatara.runtime:job-error job) "it ended unexpectedly"))))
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
  "Write BUFFER's text, as it last was whole, to its auto-saved copy
\(WRITE-OWN-COPY) from a thread that is not the editor's, for when that is not
heard. Once written, two values: the mark this writing left as the newest of the
copy (KEPT-COPY-NEWEST), the same for as long as nothing has asked for another
text or for the copy to be gone; and true when the copy keeps it
\(COPY-IN-MEMORY-P). NIL, nothing written, when either was asked for meanwhile, there
is no place for it, or BUFFER was saved, visits another file or may not be copied (AUTO-SAVE-WANTED-P)."
  (let* ((file (buffer-visited-name buffer))
         (directory (auto-save-directory)) (copy (auto-save-path file directory)) (kept (kept-copy copy))
         (mark (list :apart buffer)))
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
                     (sb-ext:atomic-push buffer (kept-copy-asked kept))
                     nil)
                    ;; asked after the text is read: one kept from the disk is marked so before it is in its buffer
                    ((and (auto-save-wanted-p buffer)
                          (equal file (buffer-visited-name buffer)))
                     (when (write-own-copy kept rope file buffer (there-to-note buffer))
                       (values mark (not (copy-in-memory-p copy)))))))
          (when saved (delete-unwanted-copy kept)))))))

(defun mark-copies-used ()
  "Mark the auto-saved copies the buffers of this session wrote as used now
\(MARK-COPY-USED), so that another Tuatara takes the place of none, however long ago
their text changed. The text of one no longer there as it was written, its place taken
while this computer slept for one, is written again. For a thread of its own."
  (loop for (nil . kept) in (locked-table-entries *kept-copies*)
        for written = (kept-copy-written kept)
        for writer = (and written (sb-ext:weak-pointer-value (written-copy-writer written)))
        when (and writer (live-buffer-p writer))
          do (let ((path (written-copy-path written)))
               (if (written-copy-stands-p written)
                   (mark-copy-used path)
                   (defer-action (lambda () (forget-copy-written path)) :without-screen t)))))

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

(defun copy-state (file copy copy-stamp file-stamp)
  "How the auto-saved COPY of FILE stands against it, COPY-STAMP and FILE-STAMP their
STAMPs, the latter NIL when FILE is not there: :NEWER, :OLDER or :GONE; or, for a file
on another machine, which is not asked, :UNSENT, and :OLDER once a later text was
sent there from here (PASS-COPIES-OVER). For a thread of its own."
  (cond ((remote-name-p file) (if (nth-value 1 (read-copy-note copy copy-stamp)) :older :unsent))
        ((null file-stamp) :gone)
        ((> (tuatara.io:stamp-mtime copy-stamp) (tuatara.io:stamp-mtime file-stamp)) :newer)
        (t :older)))

(defun auto-save-newer-look (buffer &optional wanted)
  "A function of none, for any thread, giving the auto-saved copy whose changes the file
BUFFER visits does not have (COPY-STATE): a list of its path, when it was written (a
universal time), its size in octets, how a file on another machine was as noted of it
\(READ-COPY-NOTE), and how many earlier copies of other changes there are; NIL when
there is none. The newest is taken of all its copies (COPIES-OF), those in memory,
written while the drive of the copies was not there (AUTO-SAVE-MEMORY-DIRECTORY),
among them; the one BUFFER wrote itself only when there is no other, and never one
whose changes are in it. With WANTED, a copy's path, only that one is looked at."
  (let* ((name (buffer-visited-name buffer))
         (own (own-copy buffer))
         (taken (taken-copy-in buffer))
         (directories (remove nil (list (auto-save-directory) (auto-save-memory-directory)))))
    (flet ((own-p (copy) (and own (string= (first copy) (written-copy-path own))))
           (taken-p (copy) (and taken (string= (first copy) (written-copy-path (taken-copy-copy taken)))))
           (all ()
             (if wanted
                 (let ((stamp (tuatara.io:path-stamp wanted :follow nil))) (and stamp (list (list wanted stamp))))
                 (loop for directory in directories append (copies-of name directory)))))
      (lambda ()
        (when name
          (let* ((file-stamp (and (not (remote-name-p name)) (tuatara.io:path-stamp name)))
                 (newer (remove-if (lambda (copy)
                                     (or (eq :older (copy-state name (first copy) (second copy) file-stamp))
                                         (and (not wanted) (taken-p copy))))
                                   (all)))
                 (others (sort (or (remove-if #'own-p newer) newer) #'>
                               :key (lambda (copy) (tuatara.io:stamp-mtime (second copy)))))
                 (newest (first others)))
            (when newest
              (destructuring-bind (path stamp) newest
                (list path (stamp-modified-time stamp) (tuatara.io:stamp-size stamp)
                      (and (remote-name-p name) (values (read-copy-note path stamp)))
                      (1- (length others)))))))))))

(defun changed-there (buffer there)
  "Whether the file on another machine BUFFER visits is another now than THERE, how it was
when an auto-saved copy of it was made (READ-COPY-NOTE), told by its size and time
there, never by the clock here: NIL when it is as it was, and for a file here;
:UNKNOWN when either is not known; :SENDING when it is another, and a text was being
sent there from here then, so that it may be that one; else :CHANGED."
  (let ((now (remote-file-there buffer)))
    (cond ((null (buffer-remote buffer)) nil)
          ((or (null there) (null now)) :unknown)
          ((equal now (subseq there 0 2)) nil)
          ((member :sending there) :sending)
          (t :changed))))

(defvar *old-copy-warning* nil
  "The message last shown that the next auto-saved copy takes the place of an old one
\(AUTO-SAVE-VISITED), or NIL.")

(defun warn-of-old-copy (buffer newer many)
  "Say that the next auto-saved copy of BUFFER's file takes the place of the oldest of the
MANY there are, and with NEWER first how to take back the changes there are: whole on 80
columns, BUFFER's name cut to fit."
  (let* ((control (if newer
                      "~a has changes: \\[recover-file]; next copy replaces the oldest of ~d"
                      "~a: next auto-save replaces the oldest of ~d: \\[auto-saves-manager]"))
         (rest (tuatara.display:string-columns
                (format nil (substitute-command-keys control :for-format t) "" many))))
    (setf *old-copy-warning*
          (message control
                   (values (tuatara.display:fit-columns (tuatara.buffer:buffer-name buffer) '() (max 8 (- 79 rest))
                                                        :middle t))
                   many))))

(defun auto-save-visited (buffer)
  "Say, when BUFFER's file was just visited, that an auto-saved copy holds changes the
file does not have, when a file on another machine was changed after them, and how
many earlier copies there are. When the next copy is to take the place of an old one
\(OLD-COPIES), that is said shortly with it (WARN-OF-OLD-COPY), the rest being in
*Messages*. Said a little later when their drive is slow."
  (unless (tuatara.io:safe-visit-p buffer)
    (let ((look (auto-save-newer-look buffer)) (file (buffer-visited-name buffer)) (directory (auto-save-directory)))
      (once-copies-answer
       (lambda ()
         (let ((copies (and file (copies-of file directory))))
           (list (funcall look) (and (>= (length copies) *many-copies*) (old-copies copies) (length copies)))))
       (lambda (seen)
         (destructuring-bind (newer many) seen
           (when (and newer (live-buffer-p buffer))
             (message "~a has changes auto-saved ~a, ~:[newer than the file~;not sent~]~
                       ~[~;; the file there has changed since~;; the file there may have changed since~
                       ~;; the file there has changed since, perhaps by a save from here~]: ~
                       \\[recover-file] takes them~[~:;~:*; ~d earlier cop~:@p too: \\[auto-saves-manager]~]"
                      (tuatara.buffer:buffer-name buffer) (short-time-words (second newer)) (buffer-remote buffer)
                      (position (changed-there buffer (fourth newer)) '(nil :changed :unknown :sending))
                      (fifth newer)))
           (when (and many (live-buffer-p buffer))
             (warn-of-old-copy buffer newer many))))))))

(defun wait-for-newer-copy (buffer &optional wanted)
  "What AUTO-SAVE-NEWER-LOOK gives of BUFFER's file and WANTED, waited for while the
editor reads keys (WAIT-FOR-LOOK)."
  (wait-for-look (auto-save-newer-look buffer wanted)
                 (format nil "Looking for ~a's auto-saved changes" (tuatara.buffer:buffer-name buffer))))

(defun recover-details (buffer time size there earlier)
  "The details of the question whether to take into BUFFER the changes auto-saved at TIME,
SIZE octets of them: when, how much, for a file on another machine whether it is as
THERE says it was then (CHANGED-THERE) and when it last changed, and how many EARLIER
copies there are."
  (let ((changed (changed-there buffer there)) (last (remote-file-time buffer)))
    (format nil "Auto-saved ~a, ~a~@[, over the ~a of *auto-save-size-limit*~].~@[ ~a~]~
                 ~[~:;~:* There ~[~;is~:;are~] ~:*~d earlier cop~:@p of other changes, in M-x auto-saves-manager.~]"
            (short-time-words time) (octets-words size)
            (and (> size *auto-save-size-limit*) (octets-words *auto-save-size-limit*))
            (and (buffer-remote buffer)
                 (format nil "The file on its machine ~[has not changed since~;has changed since: these changes ~
                              may lack what was written there~;may have changed since: how it was then is not known~
                              ~;has changed since, by the save that was under way from here or by someone else: ~
                              which is not known~]~
                              ~@[. It was last written ~a by the clock there~]."
                         (position changed '(nil :changed :unknown :sending)) (and last (short-time-words last))))
            earlier)))

(defun offer-to-recover (buffer &optional wanted)
  "Take into BUFFER the changes auto-saved for its file, after asking, or say why not:
those of the copy at WANTED when given, else of the newest (AUTO-SAVE-NEWER-LOOK)."
  (let ((name (tuatara.buffer:buffer-name buffer)))
    (cond ((null (tuatara.buffer:buffer-file buffer)) (message "~a visits no file" name))
          ((tuatara.io:safe-visit-p buffer) (message "~a is opened safely: nothing is recovered into it" name))
          ((buffer-read-only-p buffer) (message "~a is read-only: \\[read-only-mode] first" name))
          (t (destructuring-bind (&optional copy time size there earlier) (wait-for-newer-copy buffer wanted)
               (cond ((and wanted (null copy)) (message "The copy is older than ~a: nothing to take in" name))
                     ((null copy) (message "~a has no auto-saved changes newer than its file" name))
                     ((y-or-n-p* (format nil "Recover ~a from its auto-saved changes?" name)
                                 :details (recover-details buffer time size there earlier))
                      (recover-in-background buffer copy (max size *auto-save-size-limit*)))
                     (t (message "Nothing recovered"))))))))

(define-command recover-file (:cursors :once)
  "Take into the current buffer the changes auto-saved for its file (*AUTO-SAVE*)
after asking, as one edit: \\[undo] takes it back, a save writes it to the file, and
the copy then goes. The question says when they were auto-saved and, for a file on
another machine, whether it has changed there since; when it has, a save asks before
it writes over it. A copy larger than *AUTO-SAVE-SIZE-LIMIT*, made while it was
higher, is recovered too, the question saying its size. For a buffer whose file has
no auto-saved copy newer than it, says so."
  (offer-to-recover (current-buffer)))

(defun taken-copy-in (buffer)
  "The TAKEN-COPY whose changes are in BUFFER's text, taken in and not undone since, the
file being the one they were of; else NIL."
  (let ((taken (tuatara.buffer:buffer-local buffer 'auto-save-taken)))
    (and taken
         (equal (taken-copy-file taken) (buffer-visited-name buffer))
         (let ((stack (car (taken-copy-place taken))))
           (or (eq stack :let-go) (tailp stack (tuatara.buffer:buffer-undo-stack buffer))))
         taken)))

(defun forget-taken-copy (buffer)
  "Have BUFFER no longer know of a copy whose changes it took in, the copy left as it is."
  (let ((taken (tuatara.buffer:buffer-local buffer 'auto-save-taken)))
    (when taken
      (tuatara.buffer:forget-undo-place buffer (taken-copy-place taken))
      (setf (tuatara.buffer:buffer-local buffer 'auto-save-taken) nil))))

(defun note-copy-taken (buffer copy stamp there)
  "Note that the changes in the auto-saved COPY, STAMP what it was as it was read and
THERE how its file was on another machine (READ-COPY-NOTE), were just put in
BUFFER: the copy goes once they are saved."
  (forget-taken-copy buffer)
  (setf (tuatara.buffer:buffer-local buffer 'auto-save-taken)
        (make-taken-copy (make-written-copy nil copy stamp) (buffer-visited-name buffer)
                         (tuatara.buffer:make-undo-place buffer :let-go t) there (changed-there buffer there))))

(defun delete-taken-copy (buffer)
  "Delete the copy whose changes BUFFER took in and has saved, unless it was written
anew since; not when they were undone, or saved as another file."
  (let ((taken (taken-copy-in buffer)))
    (when taken
      (let* ((copy (taken-copy-copy taken)) (kept (kept-copy (written-copy-path copy))))
        (sb-ext:atomic-push copy (kept-copy-asked kept))
        (delete-in-background (list kept)))
      (forget-taken-copy buffer))))

(defun recovered-over-agreed-p (buffer quiet)
  "Whether BUFFER, about to be saved, may be: with changes recovered in it that were made
before its file on another machine changed, or may have been (CHANGED-THERE), writing
over that is asked about, once, as for a file changed on disk; with QUIET it is
not asked, and is a no, said."
  (let* ((taken (taken-copy-in buffer)) (changed (and taken (taken-copy-changed taken)))
         (name (tuatara.buffer:buffer-name buffer)))
    (cond ((null changed) t)
          ((and (not quiet)
                (yes-or-no-p* (format nil "Overwrite ~a with this buffer?" name)
                              :details (list (format nil "~a ~:[has~;may have~] changed after the changes recovered ~
                                                          here were auto-saved: overwriting it loses what was ~
                                                          written there meanwhile."
                                                     (taken-copy-file taken) (eq changed :unknown)))))
           (setf (taken-copy-changed taken) nil)
           t)
          (t (message "~a is not saved: its file ~:[~;may have ~]changed after the changes recovered; ~
                       \\[write-file] saves it as another file, \\[revert-buffer] reads it again"
                      name (eq changed :unknown))
             nil))))

(defun recover-in-background (buffer copy limit)
  "Read COPY, BUFFER's auto-saved changes, on a thread of its own, no more than
LIMIT octets, then put it in BUFFER as one edit on the editor's thread: unless
BUFFER was killed or changed meanwhile, or COPY grew past LIMIT, which is
said."
  (let ((before (tuatara.buffer:buffer-text buffer)))
    (message "Reading ~a's auto-saved changes..." (tuatara.buffer:buffer-name buffer))
    (tuatara.runtime:make-guarded-thread
     (lambda ()
       ;; the stamp before the text: a copy written anew between them is not the one taken
       (let* ((stamp (tuatara.io:path-stamp copy :follow nil :failure nil))
              (there (progn (mark-copy-used copy) (and stamp (values (read-copy-note copy stamp)))))
              (octets (handler-case
                          (tuatara.io:file-octets copy :limit limit)
                        (error (e) (tuatara.runtime:failure-words e :said t)))))
         (defer-action
          (lambda ()
            (cond ((not (live-buffer-p buffer)))
                  ((stringp octets) (message "Nothing recovered: ~a" octets))
                  ((not (eq before (tuatara.buffer:buffer-text buffer)))
                   (message "Nothing recovered: ~a changed meanwhile" (tuatara.buffer:buffer-name buffer)))
                  (t (tuatara.buffer:widen-buffer buffer)
                     (tuatara.buffer:buffer-replace buffer 0 (tuatara.buffer:buffer-size buffer) octets)
                     (setf (tuatara.buffer:buffer-point buffer) 0)
                     (when stamp
                       (note-copy-taken buffer copy stamp there))
                     (message "~a recovered: \\[save-buffer] saves it, \\[undo] takes it back"
                              (tuatara.buffer:buffer-name buffer))))))))
     :name "tuatara recovering")))

(defun pass-copies-over (buffer saved)
  "BUFFER's text, saved to the copy here whose STAMP was SAVED then, is on the other machine
its file is on: have the auto-saved copies of that file no longer offered as not sent
\(COPY-STATE), but for BUFFER's own and those written since the save, as by another
Tuatara. They stay, in the list of the copies, as those of a file here that are older
than it do. That is noted beside each (WRITE-COPY-NOTE); written again, it counts
again. Beside BUFFER's own, of what was typed meanwhile, the file is noted as it is
there now."
  (let* ((name (buffer-visited-name buffer))
         (own (own-copy buffer))
         (there (there-to-note buffer))
         (directories (remove nil (list (auto-save-directory) (auto-save-memory-directory)))))
    (once-copies-answer
     (lambda ()
       (loop for directory in directories
             sum (sb-thread:with-mutex ((kept-copy-lock (kept-copy (auto-save-path name directory))))
                   (loop for (copy stamp) in (copies-of name directory)
                         for own-p = (and own (string= copy (written-copy-path own)))
                         when (and own-p (written-copy-stands-p own))
                           do (ignoring-errors-reported ("noting how ~a is" name) (write-copy-note copy there))
                         count (and (not own-p)
                                    (<= (tuatara.io:stamp-mtime stamp) (tuatara.io:stamp-mtime saved))
                                    (eq :unsent (copy-state name copy stamp nil))
                                    (ignoring-errors-reported ("marking ~a" copy)
                                      (write-copy-note copy (values (read-copy-note copy stamp)) stamp)
                                      t))))))
     (lambda (passed)
       (when (and passed (plusp passed)) (refill-open-list "*Auto-saves*" 'auto-saves-mode))))))

(defun auto-save-reverted (buffer)
  "Delete the copy BUFFER auto-saved of its changes, about to be thrown away by
reading its file again; a copy it did not write itself is kept, the one it took
changes from too. NIL, nothing to say."
  (forget-taken-copy buffer)
  (delete-auto-save buffer)
  nil)

(defun auto-save-killed (buffer)
  "Delete the auto-saved copy BUFFER, being killed, wrote itself, when its text is where
it belongs. One it only found stays, to be told of when the file is visited again."
  (when (text-in-its-place-p buffer)
    (delete-auto-save buffer)))

(defun auto-save-name-file-p (name)
  "True when NAME, an entry of the auto-save directory, is a file kept beside a copy
\(FILES-BESIDE), not a copy: it ends in .path and holds a ~, which the name of a copy
made from its file's has only when that is shortened (SHORTENED-COPY-P)."
  (and (uiop:string-suffix-p name ".path") (shortened-copy-p name)))

(defun auto-save-copies ()
  "The auto-saved copies there are, newest first, each a plist: :COPY, its path;
:FILE, the file it is of; :TIME, when it was written (a universal time);
:SIZE, its octets; :STATE, how it stands against the file (COPY-STATE), or
:EARLIER for one of a file on another machine written by Tuatara 0.90.78 or
before (EARLIER-COPY), whose :FILE is a place in the cache when no more is known.
Those in memory (AUTO-SAVE-MEMORY-DIRECTORY) are among them."
  (sort (loop for directory in (remove-duplicates (remove nil (list (auto-save-directory) (auto-save-memory-directory)))
                                                  :test #'string=)
              when (tuatara.io:path-stamp directory :failure nil) append (auto-save-copies-in directory))
        #'> :key (lambda (copy) (getf copy :time))))

(defun earlier-copy (file)
  "Whether FILE, the file an auto-saved copy is of, is Tuatara's own copy, in the cache,
of a file on another machine, as Tuatara 0.90.78 and before named it. True then; second
value the file's name, /ssh:HOST:/path, while the cache still knows it, or NIL."
  (let ((place (cache-place (tuatara.io:parent-path file))))
    (when (and place (uiop:string-prefix-p "remote/" place))
      (let ((entry (cache-entry-of place)))
        (values t (and entry (remote-name-p (cache-entry-key entry)) (cache-entry-key entry)))))))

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
                      (there (and file (plusp (length file)) (char= (char file 0) #\/))))
                 (when there
                   (multiple-value-bind (earlier known) (and (not (remote-name-p file)) (earlier-copy file))
                     (push (list :copy copy :file (or known file)
                                 :time (stamp-modified-time stamp)
                                 :size (tuatara.io:stamp-size stamp)
                                 :state (if earlier
                                            :earlier
                                            (copy-state file copy stamp
                                                        (and (not (remote-name-p file))
                                                             (tuatara.io:path-stamp file :failure nil)))))
                           copies))))))
    (sort copies #'> :key (lambda (c) (getf c :time)))))

(define-major-mode auto-saves-mode sectioned-list-mode
  "The auto-saved copies there are (\\[auto-saves-manager]), in sections: those
newer than their file, those of files on other machines not sent there, those
older, those whose file is gone. Each has a line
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
  '((:newer . "Newer than the file") (:unsent . "Not sent to the machine of the file")
    (:earlier . "Of files on other machines, by Tuatara 0.90.78 or before")
    (:older . "Older than the file") (:gone . "The file is gone"))
  "The sections of the list of auto-saved copies in order, each a state of a
copy against its file and the heading of its section.")

(defparameter *states-to-take* '(:newer :unsent :earlier)
  "The states of the auto-saved copies (AUTO-SAVE-COPIES) whose changes are nowhere else.")

(defun copy-to-take-p (copy)
  "True when COPY, one of AUTO-SAVE-COPIES, holds changes its file does not have."
  (and (member (getf copy :state) *states-to-take*) t))

(defun copy-file-words (copy)
  "The file of COPY, one of AUTO-SAVE-COPIES, as the list shows it: its name, and that its
machine is not known any more when that is so (EARLIER-COPY)."
  (let ((file (getf copy :file)))
    (if (and (eq :earlier (getf copy :state)) (not (remote-name-p file)))
        (format nil "~a, on a machine not known any more" (tuatara.io:native-file-name file))
        (abbreviated-path file))))

(defun auto-saves-show (buffer &optional (point :first-entry))
  "Fill BUFFER, the list of auto-saved copies, point on the first copy, or
with POINT :keep on the line it was on, marks kept on the copies still there; a copy
whose changes its file does not have in :warning, the file of a marked one in its mark's face.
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
   (group-sections copies (lambda (copy) (getf copy :state))
                   :order (lambda (a b) (< (position a *auto-save-sections* :key #'car)
                                           (position b *auto-save-sections* :key #'car))))
   (lambda (copy mark section)
     (declare (ignore section))
     (let ((face (and (copy-to-take-p copy) :warning)))
       (list (list-mark-sign mark)
             (cons (short-time-words (getf copy :time)) face)
             (cons (octets-words (getf copy :size)) face)
             (cons (copy-file-words copy) (or (list-mark-face mark) face)))))
   :sections t :section-title (lambda (state) (cdr (assoc state *auto-save-sections*)))
   :section-face (lambda (state) (and (member state *states-to-take*) :warning))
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
  "Open the file of COPY and offer to take its changes in, as \\[recover-file] does; a
file no longer there is opened as a new one, and one on another machine is read from
there first. When its machine is not known any more, the copy itself is shown, opened
safely, to copy the text from. With OTHER in another window."
  (declare (ignore list))
  (flet ((show (buffer) (if other (pop-to-buffer buffer :other t) (show-buffer buffer)))
         (offer () (offer-to-recover (current-buffer) (getf copy :copy))))
    (if (and (eq :earlier (getf copy :state)) (not (remote-name-p (getf copy :file))))
        (progn (show (tuatara.io:visit-file (getf copy :copy) :safe t))
               (message "Changes of ~a, on a machine not known any more: copy them from here into that file"
                        (tuatara.io:native-file-name (getf copy :file))))
        (let ((buffer (visit-path (getf copy :file) :show #'show)))
          ;; still read from its machine: asked about once it is shown, unless you went elsewhere meanwhile
          (unless (remote-when-read buffer (lambda (read)
                                             (defer-action (lambda () (when (eq read (current-buffer)) (offer))))))
            (offer))))))

(defmethod delete-entries ((mode auto-saves-mode) list keys mark)
  "Delete the auto-saved copies, after asking; their files are not touched."
  (declare (ignore mark))
  (let ((copies (list-entries-of list keys)))
    (if (ask-list-question (yes-or-no-p*)
          (list-question "Delete the auto-saved changes of" "file" copies :the nil
                         :name-of (lambda (copy) (tuatara.io:native-file-name (getf copy :file)))
                         :details (format nil "~a~@[~%~%Open here with changes not saved, copied again soon: ~a~]"
                                          (names-shown copies :name-of #'copy-file-words)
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
whose auto-saved changes they do not have (AUTO-SAVES-STARTUP-NOTICE).")

(defun auto-saves-startup-notice (editor)
  "Tick function: say once, as the editor starts, how many files have
auto-saved changes they do not have (COPY-TO-TAKE-P), and how to see them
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
                                     (funcall give
                                              (length (remove-duplicates
                                                       (loop for copy in (ignoring-errors-reported
                                                                             ("listing the auto-saves")
                                                                           (auto-save-copies))
                                                             when (copy-to-take-p copy) collect (getf copy :file))
                                                       :test #'string=)))))))
           :waiting)
          ((not (gathering-done counting)) :waiting)
          ;; not over a warning just shown: said once a key is typed
          ((and *old-copy-warning* *editor* (eq *old-copy-warning* (editor-message *editor*))) nil)
          (t
           (setf *tick-functions* (remove 'auto-saves-startup-notice *tick-functions*)
                 *auto-saves-counting* nil)
           (let ((newer (or (first (take-gathered counting)) 0)))
             (when (plusp newer)
               (message "~d file~:p ~:*~[~;has~:;have~] changes auto-saved and not saved: ~
                         \\[auto-saves-manager] lists them"
                        newer)))
           nil))))

(defun auto-save-at-exit (editor &key (seconds *auto-save-wait*))
  "Write the changes not saved as auto-saved copies (AUTO-SAVE-EVERY-CHANGE) as
EDITOR ends however it stopped, its terminal gone or hung up as well as
\\[save-buffers-kill-editor] answered n, so that \\[recover-file] takes them
back, waited for SECONDS at most. Those being deleted, their changes saved, are
waited for a moment (WAIT-FOR-COPIES-DELETED). Returns the buffers whose copies
keep their changes."
  (declare (ignore editor))
  (multiple-value-bind (written kept) (auto-save-every-change :seconds seconds)
    (wait-for-copies-deleted)
    (when (plusp written)
      (tuatara.runtime:debug-report :file "The editor stopped: ~d buffer~:p with changes auto-saved" written))
    kept))

(defun install-auto-save ()
  "Have buffers' changes not saved auto-saved (*AUTO-SAVE*), their copies
deleted on a save, written as the editor stops however it stops, a file whose
copy is newer said so when visited, a save over a file changed after what was
recovered asked about, and how many have newer copies said as the editor
starts; bind the keys of their list, \\`P' showing the copy on the line beside it.
The scratch buffers' text is kept with them when *SCRATCH-TEXT-KEPT* says so
\(INSTALL-SCRATCH-TEXTS)."
  (setf *auto-saves-counting* nil *old-copy-warning* nil)
  (setf *directories-told* '() *directories-looked-for* nil)
  (pushnew 'tell-directories-in-memory *tick-functions*)
  (pushnew 'auto-save-tick *tick-functions*)
  (install-scratch-texts)
  (pushnew 'auto-save-saved *after-save-functions*)
  (pushnew 'auto-save-reverted *before-reload-functions*)
  (pushnew 'auto-save-visited tuatara.buffer:*find-file-functions*)
  (pushnew 'auto-save-killed tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'recovered-over-agreed-p *save-agreements*)
  (when *auto-save* (pushnew 'auto-saves-startup-notice *tick-functions*))
  (entry-list-keys 'auto-saves-mode "the list of auto-saved copies (\\[auto-saves-manager])")
  (entry-preview-keys 'auto-saves-mode "the list of auto-saved copies (\\[auto-saves-manager])"))
