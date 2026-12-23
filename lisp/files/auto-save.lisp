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

(defun auto-save-directory ()
  "The directory auto-saved copies go in, as *AUTO-SAVE-DIRECTORY* says; a native
name ending in /. It is made, for you alone, when a copy is first written."
  (tuatara.io:slash-ended
   (if *auto-save-directory*
       (tuatara.io:native (tuatara.io:expand-path (string-right-trim "/" *auto-save-directory*)))
       (tuatara.io:path-join (tuatara.io:native (tuatara.io:state-directory)) "auto-save"))))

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

(defun delete-auto-save-copy (copy)
  "Delete the auto-saved copy at COPY and its name kept beside it
\(DELETE-AUTO-SAVE-FILES), and have an open list of the copies shown again."
  (delete-auto-save-files copy)
  (ignoring-errors-reported ("listing the auto-saves again") (refill-open-list "*Auto-saves*" 'auto-saves-mode)))

(defun delete-auto-save-of (file)
  "Delete the auto-saved copy of the native FILE, and its name kept beside it,
when there is one."
  (let ((copy (auto-save-path file)))
    (when (tuatara.io:path-stamp copy)
      (delete-auto-save-copy copy))))

(defun delete-auto-save (buffer)
  "Delete BUFFER's auto-saved copy, and its name kept beside it, when there is
one, and the copy made under the name its file had before, when it was
renamed or written as another file since."
  (let ((file (tuatara.buffer:buffer-file buffer))
        (before (tuatara.buffer:buffer-local buffer 'auto-save-file)))
    (when before (delete-auto-save-of before))
    (when (and file (not (equal before (tuatara.io:native file))))
      (delete-auto-save-of (tuatara.io:native file))))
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
          (progn (delete-auto-save-of before)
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
when COPY's name cannot hold it."
  (tuatara.io:write-text-file rope copy :expected :any :follow-links nil :mode (constantly #o600))
  (when (nth-value 1 (tuatara.io:path-file-name file))
    (tuatara.io:write-private-file (concatenate 'string copy ".path") file)))

(defun start-auto-save (buffer)
  "Write BUFFER's text as it is now to its auto-saved copy, a job in the
background."
  (let* ((rope (tuatara.text:version-rope (tuatara.buffer:buffer-version buffer)))
         (file (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
         (directory (auto-save-directory))
         (copy (auto-save-path file directory))
         (job (make-auto-save-job buffer (tuatara.buffer:buffer-content-number buffer) copy)))
    (setf (tuatara.buffer:buffer-local buffer 'auto-save-job) job
          (tuatara.buffer:buffer-local buffer 'auto-save-seen) nil)
    (note-auto-save-file buffer file)
    (tuatara.runtime:start-job-thread
     job
     (lambda (job)
       (declare (ignore job))
       (tuatara.io:ensure-private-directory directory)
       (write-auto-save rope file copy))
     :name "tuatara auto-save")))

(defun auto-save-now (buffer)
  "Write BUFFER's text as it is now to its auto-saved copy at once, on this
thread: as the editor stops with no one to ask whether to save it."
  (let ((file (tuatara.io:native (tuatara.buffer:buffer-file buffer))))
    (tuatara.io:ensure-private-directory (auto-save-directory))
    (write-auto-save (tuatara.text:version-rope (tuatara.buffer:buffer-version buffer)) file (auto-save-path file))
    (setf (tuatara.buffer:buffer-local buffer 'auto-save-written) (tuatara.buffer:buffer-content-number buffer))
    (note-auto-save-file buffer file)))

(defun auto-save-every-change ()
  "Write the changes not saved of every buffer that may be auto-saved
\(AUTO-SAVE-WANTED-P) to its auto-saved copy at once, on this thread, those
whose copy holds them already left as they are, so that \\[recover-file] takes
them back however the editor ends next. How many were written."
  (let ((written 0))
    (dolist (buffer tuatara.buffer:*buffers* written)
      (when (and (tuatara.buffer:buffer-modified-p buffer) (auto-save-wanted-p buffer)
                 (not (eql (tuatara.buffer:buffer-local buffer 'auto-save-written)
                           (tuatara.buffer:buffer-content-number buffer))))
        (ignoring-errors-reported ("auto-saving ~a" (tuatara.buffer:buffer-name buffer))
          (auto-save-now buffer)
          (incf written))))))

(defmethod tuatara.runtime:job-take-in ((job auto-save-job))
  "Note the copy written, or that it was not, saying why the first time it
fails after one written. When the buffer has nothing to save, the copy the
job wrote is deleted: the buffer was saved meanwhile, perhaps as another
file, or killed, its copies deleted before this one was written."
  (let ((buffer (auto-save-job-buffer job)))
    (unless (tuatara.buffer:buffer-modified-p buffer)
      (delete-auto-save-copy (auto-save-job-copy job)))
    (when (and (live-buffer-p buffer) (eq (tuatara.buffer:buffer-local buffer 'auto-save-job) job))
      (setf (tuatara.buffer:buffer-local buffer 'auto-save-job) nil)
      (case (auto-save-job-status job)
        (:done (setf (tuatara.buffer:buffer-local buffer 'auto-save-written) (auto-save-job-content job)
                     (tuatara.buffer:buffer-local buffer 'auto-save-failed) nil)
               (refill-open-list "*Auto-saves*" 'auto-saves-mode))
        (:failed (unless (tuatara.buffer:buffer-local buffer 'auto-save-failed)
                   (message "~a could not be auto-saved: ~a" (tuatara.buffer:buffer-name buffer)
                            (or (tuatara.runtime:job-error job) "it ended unexpectedly")))
                 ;; when, in internal time units: tried again once the longest wait is over
                 (setf (tuatara.buffer:buffer-local buffer 'auto-save-failed) (get-internal-real-time))))
      (unless (tuatara.buffer:buffer-modified-p buffer) (delete-auto-save buffer)))))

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

(defun auto-save-newer-p (buffer)
  "The auto-saved copy of BUFFER's file when there is one changed later than
the file, with when it was written (a universal time) as a second value; NIL
otherwise."
  (let* ((file (tuatara.buffer:buffer-file buffer))
         (copy (and file (auto-save-path (tuatara.io:native file))))
         (copy-stamp (and copy (tuatara.io:path-stamp copy)))
         (file-stamp (and file (tuatara.io:path-stamp (tuatara.io:native file)))))
    (when (and copy-stamp
               (or (null file-stamp) (> (tuatara.io:stamp-mtime copy-stamp) (tuatara.io:stamp-mtime file-stamp))))
      (values copy (mtime-universal-time (tuatara.io:stamp-mtime copy-stamp))))))

(defun auto-save-visited (buffer)
  "Say, when BUFFER's file was just visited, that an auto-saved copy holds changes newer than it."
  (unless (tuatara.io:safe-visit-p buffer)
    (multiple-value-bind (copy time) (auto-save-newer-p buffer)
      (when copy
        (message "~a has changes auto-saved ~a, newer than the file: \\[recover-file] takes them"
                 (tuatara.buffer:buffer-name buffer) (short-time-words time))))))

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
          (t (multiple-value-bind (copy time) (auto-save-newer-p buffer)
               (let ((size (and copy (tuatara.io:path-size copy))))
                 (cond ((null copy) (message "~a has no auto-saved changes newer than its file"
                                             (tuatara.buffer:buffer-name buffer)))
                       ((y-or-n-p* (format nil "Recover ~a from its changes auto-saved ~a~@[ (~a, over ~a)~]?"
                                           (tuatara.buffer:buffer-name buffer) (short-time-words time)
                                           (and (> size *auto-save-size-limit*) (octets-words size))
                                           (octets-words *auto-save-size-limit*)))
                        (recover-in-background buffer copy (max size *auto-save-size-limit*)))
                       (t (message "Nothing recovered")))))))))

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
is not there)."
  (let ((directory (auto-save-directory)) (copies '()))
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
  "What a mark on COPY, one of AUTO-SAVE-COPIES, in their list is kept by: the copy's path."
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
  (if (auto-save-newer-p (current-buffer))
      (recover-file)
      (message "The copy is older than ~a: nothing to take in" (abbreviated-path (getf copy :file)))))

(defmethod delete-entries ((mode auto-saves-mode) list keys mark)
  "Delete the auto-saved copies, after asking; their files are not touched."
  (declare (ignore mark))
  (let ((copies (list-entries-of list keys)))
    (if (ask-list-question (yes-or-no-p*)
          (list-question "Delete the auto-saved changes of" "file" copies :the nil
                         :name-of (lambda (copy) (tuatara.io:native-file-name (getf copy :file)))
                         :details (names-shown copies :name-of (lambda (copy) (abbreviated-path (getf copy :file))))))
        (progn (dolist (copy copies)
                 (delete-auto-save-copy (getf copy :copy)))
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
  "Exit function (*EXIT-FUNCTIONS*) of EDITOR: write the changes not saved as
auto-saved copies (AUTO-SAVE-EVERY-CHANGE) however it stopped, its terminal
gone or hung up as well as \\[save-buffers-kill-editor] answered n, so that
\\[recover-file] takes them back."
  (declare (ignore editor))
  (let ((written (auto-save-every-change)))
    (when (plusp written)
      (tuatara.runtime:debug-report :file "The editor stopped: ~d buffer~:p with changes auto-saved" written))))

(defun install-auto-save ()
  "Have buffers' changes not saved auto-saved (*AUTO-SAVE*), their copies
deleted on a save, written as the editor stops however it stops, a file whose
copy is newer said so when visited, and how many have newer copies said as the
editor starts; bind the keys of their list, \\`P' showing the copy on the
line beside it. The scratch buffers' text is kept with them when
*SCRATCH-TEXT-KEPT* says so (INSTALL-SCRATCH-TEXTS)."
  (setf *auto-saves-counting* nil)
  (pushnew 'auto-save-tick *tick-functions*)
  (pushnew 'auto-save-at-exit *exit-functions*)
  (install-scratch-texts)
  (pushnew 'delete-auto-save *after-save-functions*)
  (pushnew 'auto-save-reverted *before-reload-functions*)
  (pushnew 'auto-save-visited tuatara.buffer:*find-file-functions*)
  (pushnew 'auto-save-killed tuatara.buffer:*kill-buffer-functions*)
  (when *auto-save* (pushnew 'auto-saves-startup-notice *tick-functions*))
  (entry-list-keys 'auto-saves-mode "the list of auto-saved copies")
  (entry-preview-keys 'auto-saves-mode "the list of auto-saved copies (\\[auto-saves-manager])"))

(commands-for-mode 'auto-saves-mode "the list of auto-saved copies (\\[auto-saves-manager])" 'list-visit)
