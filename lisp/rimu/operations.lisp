;;;; lisp/rimu/operations.lisp --- Rimu: marks, and files copied, moved, made and put in the trash.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A list's entries can be marked (>) or marked for deletion (D), a mark in
;;;; the first column of its line, kept by name while the list is read again.
;;;; The operations work on the marked entries, or the one on the line: copied
;;;; (C) or moved (M) to a directory asked for, another list's beside it
;;;; offered first, or renamed in place (R); put in the trash (D, and x for
;;;; those marked for deletion), or with C-u D deleted for good; packed into
;;;; one tar archive (c), or archives extracted (Z) or listed (C-c e), as
;;;; archives.lisp does it; two compared (=), as differences.lisp does it; +
;;;; makes a directory. What is asked, the place and whether names already there are
;;;; replaced, is asked first; the work then runs as a job in the background
;;;; (jobs.lisp), P lit in the list's mode line, C-x J (stop-job) stopping it,
;;;; and the lists of the directories it touched are read again after.
;;;; Nothing is replaced unasked, and what is replaced goes to the trash first.
;;;; Buffers visiting a file moved follow it. Deleted entries go to the
;;;; desktop's trash.

(in-package #:tuatara.defaults)

(define-setting *rimu-delete-to-trash* t
  "Whether rimu's deletions (\\<rimu-mode>\\[list-delete-marked],
\\[list-execute]) move files and directories to the trash.
The trash is the one the desktop's file managers use, from which they can be
put back.
- t: moved to the trash.
- nil: deleted for good, after asking twice."
  :values boolean)

;;; Marks

(defun rimu-marks (buffer)
  "The marks of the rimu list BUFFER: a table from a file's full native name
\(RIMU-MARK-KEY) to its mark, #\\> marked, #\\D marked for deletion, or
another character a command gives (RIMU-MARK-AND-GO-ON), as RIMU-MARK-MASTER marks
masters M. Marks stay with their files while the list goes to other
directories, so that files of several can be marked and acted on together.
The table is for reading: change marks through RIMU-UNMARK-PATHS and the
other commands, which keep the mode line's count right."
  (or (tuatara.buffer:buffer-local buffer 'rimu-marks)
      (setf (tuatara.buffer:buffer-local buffer 'rimu-marks) (make-hash-table :test 'equal))))

(defmethod list-mark-counts ((mode rimu-mode) buffer)
  "The files marked > and D in any directory the list has been in."
  (let ((marked 0) (deletion 0))
    (maphash (lambda (key mark)
               (declare (ignore key))
               (case mark (#\> (incf marked)) (#\D (incf deletion))))
             (rimu-marks buffer))
    (values marked deletion)))

(defun rimu-put-mark (buffer key mark)
  "Give the file known by KEY (RIMU-MARK-KEY) MARK in the marks of the rimu list
BUFFER, or no mark with NIL; returns true when it had one."
  (note-marks-changed buffer)
  (if mark
      (progn (setf (gethash key (rimu-marks buffer)) mark) nil)
      (remhash key (rimu-marks buffer))))

(defun rimu-unmark-paths (buffer paths &key only-mark)
  "Take the marks off the files PATHS (full native names) in the rimu list
BUFFER, as for those marked ONLY-MARK (a character such as #\\>) when given,
and refresh the count of marks the mode line shows. The list's lines are not
drawn again; read the directory again or call RIMU-UPDATE for that."
  (dolist (path paths)
    (let ((key (rimu-path-mark-key path)))
      (when (or (null only-mark) (eql (gethash key (rimu-marks buffer)) only-mark))
        (rimu-put-mark buffer key nil)))))

(defun rimu-clear-marks (buffer)
  "Take every mark off the files of the rimu list BUFFER."
  (note-marks-changed buffer)
  (clrhash (rimu-marks buffer)))

(defun rimu-path-mark-key (path)
  "The key of the mark of the entry at PATH, a full name, in a list's marks
\(RIMU-MARKS): its full native name."
  (tuatara.io:native path))

(defun rimu-mark-key (directory entry)
  "The key of the mark of ENTRY of DIRECTORY in a list's marks, as for its
path (RIMU-PATH-MARK-KEY)."
  (rimu-path-mark-key (rimu-path directory entry)))

(defun rimu-show-mark (buffer line mark)
  "Show MARK (or none, NIL) in the first column of LINE of the rimu list BUFFER."
  (let ((start (tuatara.buffer:buffer-goto-line buffer line)))
    (when (< start (tuatara.buffer:buffer-size buffer))
      (tuatara.buffer:with-read-only-lifted (buffer :after t)
        (tuatara.buffer:buffer-replace buffer start (1+ start) (string (or mark #\Space))))
      (tuatara.buffer:buffer-mark-saved buffer)
      (setf (tuatara.buffer:buffer-undo-stack buffer) '()
            (tuatara.buffer:buffer-redo-stack buffer) '()))))

(defun rimu-markable-p (entry)
  "True when ENTRY can be marked: any but . and .."
  (and entry (not (rimu-dots-p entry))))

(defun rimu-set-mark (buffer line mark)
  "Give the entry on LINE of the rimu list BUFFER MARK, or none with NIL; a
list narrowed by search filters is laid out again soon after, so that the
whole list it is narrowed from shows the mark too, and so is one being read or
laid out just then, with the marks it had before (RIMU-LAY-OUT-AGAIN)."
  (let ((entry (list-line-entry buffer line)))
    (when (rimu-markable-p entry)
      (let ((key (rimu-mark-key (rimu-list-directory buffer) entry)))
        (rimu-put-mark buffer key mark))
      (rimu-show-mark buffer line mark)
      (when (or (list-filters-on-p buffer) (rimu-list-job buffer))
        (rimu-flag-list buffer 'rimu-lay-out-again))
      t)))

(defun rimu-mark-and-go-on (mark)
  "Give the entry on the current line MARK (NIL: none) and go to the next line."
  (let* ((buffer (current-buffer))
         (line (tuatara.buffer:buffer-line-number buffer (point))))
    (rimu-set-mark buffer line mark)
    (when (list-line-entry buffer (1+ line))
      (goto (rimu-line-position buffer (1+ line))))))

(defmethod mark-entries ((mode rimu-mode) list mark count)
  "Marked (>), marked for deletion (D) or no mark, kept by the file's full
name (RIMU-MARKS), the line shown again at once."
  (let ((char (case mark (:marked #\>) (:deletion #\D))))
    (loop repeat (abs count)
          do (if (plusp count)
                 (rimu-mark-and-go-on char)
                 (let ((line (1- (tuatara.buffer:buffer-line-number list (point)))))
                   (when (>= line 0)
                     (goto (rimu-line-position list line))
                     (rimu-set-mark list line char)))))))

(defun rimu-each-line (buffer function)
  "Call FUNCTION with each line of the rimu list BUFFER showing an entry, and
the entry, in the order shown; those search filters hide
\(\\[search-filter-regex]) too, with NIL for their line."
  (let ((layout (tuatara.buffer:buffer-local buffer 'rimu-layout)))
    (when layout
      (let ((lines (and (list-filters-on-p buffer)
                        (let ((table (make-hash-table :test 'eq)))
                          (multiple-value-bind (entries lines) (list-shown-entries buffer)
                            (loop for entry in entries
                                  for line across lines
                                  do (setf (gethash entry table) line)))
                          table))))
        (loop for entry across (rimu-layout-lines layout)
              for line from 0
              when (rimu-markable-p entry)
                do (funcall function (if lines (gethash entry lines) line) entry))))))

(defparameter *rimu-marks-shown-by-line* 200
  "The most lines of a rimu list whose marks are changed line by line at once;
when more change together, the list is laid out again in the background with
its new marks (RIMU-SET-MARKS).")

(defun rimu-set-marks (buffer changes)
  "Give the entries of the rimu list BUFFER new marks, CHANGES each (LINE ENTRY
MARK), MARK NIL for none: line by line for a few, else in its marks table,
the list then laid out again in the background, as it is while search
filters narrow it."
  (if (and (<= (length changes) *rimu-marks-shown-by-line*) (not (list-filters-on-p buffer)))
      (loop for (line nil mark) in changes do (rimu-set-mark buffer line mark))
      (let ((directory (rimu-list-directory buffer)))
        (loop for (nil entry mark) in changes
              do (rimu-put-mark buffer (rimu-mark-key directory entry) mark))
        (rimu-update buffer))))

(defmethod unmark-entries ((mode rimu-mode) buffer)
  "Every mark of any kind, in this directory and the others; the line saying
how many are marked in other directories goes too."
  (let* ((marks (rimu-marks buffer))
         (count (hash-table-count marks))
         (directory (rimu-list-directory buffer))
         (found (rimu-found-p buffer)))
    (if (loop for key being the hash-keys of marks thereis (not (rimu-mark-here-p key directory found)))
        (progn (rimu-clear-marks buffer)
               (rimu-update buffer))
        (let ((changes '()))
          (rimu-each-line buffer (lambda (line entry)
                                   (when (gethash (rimu-mark-key directory entry) marks)
                                     (push (list line entry nil) changes))))
          (rimu-set-marks buffer changes)
          (rimu-clear-marks buffer)))
    count))

(defmethod swap-entry-marks ((mode rimu-mode) buffer)
  "The entries of the directory shown; the files marked in other directories
stay so, as do the entries search filters hide."
  (let ((marked 0)
        (directory (rimu-list-directory buffer))
        (changes '()))
    (rimu-each-line buffer (lambda (line entry)
                             (when line
                               (case (gethash (rimu-mark-key directory entry) (rimu-marks buffer))
                                 (#\> (push (list line entry nil) changes))
                                 ((nil) (push (list line entry #\>) changes) (incf marked))))))
    (rimu-set-marks buffer changes)
    marked))

(defun rimu-chosen (buffer mark &key here-only)
  "The entries of the directory the rimu list BUFFER shows with MARK, in the
order shown, those search filters hide among them; with MARK #\\> and none
marked in any directory (with HERE-ONLY, in this one), the one on the line,
when it is not . or .. (RIMU-CHOSEN-PATHS takes those of the others too)."
  (let ((chosen '())
        (directory (rimu-list-directory buffer)))
    ;; with nothing marked, no name is made for each line to look for a mark
    (when (plusp (hash-table-count (rimu-marks buffer)))
      (rimu-each-line buffer (lambda (line entry)
                               (declare (ignore line))
                               (when (eql mark (gethash (rimu-mark-key directory entry) (rimu-marks buffer)))
                                 (push entry chosen)))))
    (or (nreverse chosen)
        (and (eql mark #\>)
             (or here-only (null (rimu-mark-keys-elsewhere buffer mark)))
             (let ((entry (list-entry-at buffer (tuatara.buffer:buffer-point buffer))))
               (and (rimu-markable-p entry) (list entry)))))))

(defun rimu-mark-here-p (key directory &optional found)
  "True when KEY, the full name of a file marked (RIMU-MARK-KEY), is of the
directory DIRECTORY (a native name ending in /) a list shows: in it, or with
FOUND, for a list of files found under DIRECTORY, anywhere under it."
  (let ((length (length directory)))
    (and (> (length key) length)
         (string= directory key :end2 length)
         (or found (not (position #\/ key :start length :end (1- (length key))))))))

(defun rimu-looked-up (function message)
  "What FUNCTION, of no arguments, that looks at files on the disk, gives: run
on a thread of its own while the editor reads keys, MESSAGE shown when it
takes a while; \\`C-g' gives up the waiting, and the command with it. Away
from the editor's thread, FUNCTION is simply called."
  (if (away-from-editor-p)
      (funcall function)
      (run-and-wait-interruptibly function :message message :name "tuatara rimu looking")))

(defun rimu-marked-elsewhere (buffer &key (mark #\>) files-only)
  "The full names of the files of the rimu list BUFFER with MARK in other
directories than the one it shows, still there, in order of their names; with
FILES-ONLY only regular files, a link to one too. Each is looked at once, on a
thread of its own (RIMU-LOOKED-UP)."
  (let ((keys (rimu-mark-keys-elsewhere buffer mark)))
    (and keys
         (sort (rimu-looked-up (lambda ()
                                 (remove-if-not (lambda (key) (rimu-mark-still-there-p key files-only)) keys))
                               "Looking at the files marked in other directories...")
               #'string<))))

(defun rimu-nothing-words (buffer verb &key (mark #\>) files-only none)
  "What is said when an operation that would VERB the entries with MARK of
the rimu list BUFFER finds none (RIMU-CHOSEN-PATHS, FILES-ONLY as there):
that those marked in other directories are gone, or not files, when it has
such marks; else NONE, or that there is nothing to VERB here."
  (cond ((rimu-mark-keys-elsewhere buffer mark)
         (substitute-command-keys
          (format nil "Nothing to ~a: the files marked in other directories are gone~:[~; or are not files~] ~
                       (\\<rimu-mode>\\[list-unmark-all] takes the marks away)"
                  verb files-only)))
        (none)
        (t (format nil "Nothing to ~a here" verb))))

(defun rimu-take-out (buffer entries &key reread only)
  "Take the lines of ENTRIES, of the directory the rimu list BUFFER shows, out
of the list, the files left as they are, and lay it out again, reading the
directory again with REREAD; with ONLY, the lines taken out before are shown
again, so that ENTRIES alone are out (none: every line shown).
\\<rimu-mode>\\[revert-buffer] or listing another directory shows them again. Their
marks stay."
  (when only (setf (tuatara.buffer:buffer-local buffer 'rimu-taken-out) nil))
  (let ((out (or (tuatara.buffer:buffer-local buffer 'rimu-taken-out)
                 (setf (tuatara.buffer:buffer-local buffer 'rimu-taken-out) (make-hash-table :test 'equalp)))))
    (dolist (entry entries)
      (setf (gethash (tuatara.io:listed-octets entry) out) t))
    (rimu-update buffer :reread reread)))

(define-command rimu-take-out-lines (:cursors :once)
  "Take the lines of the entries marked in this directory out of this list, or
with none marked here the line point is on, their marks taken away: the files
stay as they are, only the list shows fewer, to look at what is left.
\\[revert-buffer] shows them again, as does listing another directory."
  (let* ((buffer (current-buffer))
         (chosen (rimu-chosen buffer #\> :here-only t)))
    (if (null chosen)
        (refuse "No file on this line")
        (progn
          (dolist (entry chosen)
            (rimu-put-mark buffer (rimu-mark-key (rimu-list-directory buffer) entry) nil))
          (rimu-take-out buffer chosen)
          (message "~d line~:p taken out of the list; \\<rimu-mode>\\[revert-buffer] shows ~:*~[~;it~:;them~] again"
                   (length chosen))))))

(defun rimu-chosen-paths (buffer &key files-only (mark #\>) here-only)
  "The paths of the entries an operation in the rimu list BUFFER works on, those
with MARK: the directory's shown in their order (RIMU-CHOSEN), then, unless
HERE-ONLY, those marked in other directories (RIMU-MARKED-ELSEWHERE); with
FILES-ONLY only regular files. NIL when BUFFER is no list."
  (when (rimu-list-p buffer)
    (let ((directory (rimu-list-directory buffer)))
      (append (loop for entry in (rimu-chosen buffer mark)
                    when (or (not files-only) (eq (rimu-leads-to entry) :regular))
                      collect (tuatara.io:native (rimu-path directory entry)))
              (and (not here-only)
                   (rimu-marked-elsewhere buffer :mark mark :files-only files-only))))))

(defmethod mode-chosen-files ((mode rimu-mode) buffer)
  "The entries marked in a rimu list, or the one on the line: those shown, in their
order, then by name every other one marked, in another directory, not shown or gone."
  (let* ((directory (rimu-list-directory buffer))
         (left (loop with left = (make-hash-table :test 'equal)
                     for key being the hash-keys of (rimu-marks buffer) using (hash-value mark)
                     when (eql mark #\>) do (setf (gethash key left) t)
                     finally (return left)))
         (marked (plusp (hash-table-count left)))
         ;; the line's own entry only when nothing at all is marked
         (shown (loop for entry in (rimu-chosen buffer #\>)
                      for key = (rimu-mark-key directory entry)
                      when (or (remhash key left) (not marked)) collect key)))
    (or (append shown (sort (alexandria:hash-table-keys left) #'string<))
        (refuse "~a" (rimu-nothing-words buffer "work on")))))

(defun rimu-paths-marked-anywhere (mark &key files-only)
  "The paths of the entries with MARK in every rimu list and every directory
each has shown, as RIMU-CHOSEN-PATHS gives them, each once, the first list's
first; with FILES-ONLY only regular files."
  (let ((seen (make-hash-table :test 'equal)))
    (loop for buffer in tuatara.buffer:*buffers*
          when (rimu-list-p buffer)
            nconc (loop for path in (rimu-chosen-paths buffer :files-only files-only :mark mark)
                        unless (shiftf (gethash path seen) t)
                          collect path))))

(defun rimu-paths-marked-apart (mark &key files-only (buffer (current-buffer)))
  "The paths with MARK in every rimu list (RIMU-PATHS-MARKED-ANYWHERE), and
those an operation in the rimu list BUFFER works on in the directory it shows
\(RIMU-CHOSEN-PATHS), less those with MARK, as two values: masters marked
anywhere, and what is compared with them here. With FILES-ONLY only regular
files."
  (let* ((marked (rimu-paths-marked-anywhere mark :files-only files-only))
         (masters (make-hash-table :test 'equal :size (max 16 (length marked)))))
    (dolist (path marked) (setf (gethash path masters) t))
    (values marked
            (remove-if (lambda (path) (gethash path masters))
                       (rimu-chosen-paths buffer :files-only files-only :here-only t)))))

(defparameter *rimu-master-mark* #\M
  "The mark of a master in a rimu list (\\<rimu-mode>\\[rimu-mark-master]): a file the
files marked here are compared with, by the commands that compare them.")

(define-command rimu-mark-master (:cursors :once)
  "Mark the file on the line of this rimu list as a master (M), a file that
the files marked (\\<rimu-mode>\\[list-mark-entry]) are compared with by the
commands that compare files, and go to the next line; \\[list-unmark-entry]
takes the mark away. \\[rimu-diff] compares with it, \\[rimu-duplicates] looks for
copies of it, and a package may have a use of its own, as one comparing photos
of people has. Masters may be marked in any list: such a command takes them
all."
  (if (rimu-list-p (current-buffer))
      (rimu-mark-and-go-on *rimu-master-mark*)
      (refuse "Masters are marked in a rimu list (\\[rimu])")))

(defun rimu-masters-here (&key files-only)
  "The paths of the masters marked in every rimu list (\\<rimu-mode>\\[rimu-mark-master]),
for a command that reads files on this computer; with FILES-ONLY only regular
files. Refused, naming it, when one is on another machine."
  (let* ((masters (rimu-paths-marked-anywhere *rimu-master-mark* :files-only files-only))
         (elsewhere (find-if #'remote-name-p masters)))
    (when elsewhere
      (refuse "The master ~a is on another machine: masters are compared here with this computer's files"
              (escape-controls elsewhere)))
    masters))

(defun rimu-masters-words (masters)
  "MASTERS, a list of paths, in words: the name of the one there is, or how many."
  (if (rest masters)
      (format nil "~:d masters" (length masters))
      (escape-controls (tuatara.io:native-file-name (first masters)))))

;;; Where to

(defun rimu-other-directory (buffer)
  "The directory of another rimu list shown in a window beside BUFFER's, the
target copies and moves are offered first; NIL when there is none."
  (loop for window in (editor-windows)
        for shown = (tuatara.display:window-buffer window)
        when (and (not (eq shown buffer)) (rimu-list-p shown)
                  (not (tuatara.buffer:buffer-local shown 'rimu-preview-buffer)))
          return (rimu-list-directory shown)))

(defun rimu-place-kind (target)
  "What TARGET, a place files are copied or moved to, is, as TUATARA.IO:PATH-KIND
says: a directory on another machine is taken for a directory, not asked for."
  (if (remote-name-p target) :directory (tuatara.io:path-kind target)))

(defun rimu-destinations (paths target)
  "Where each of PATHS goes, copied or moved to TARGET: into it when it is a
directory, else (one path only) to that name. A list of (FROM . TO)."
  (if (eq :directory (rimu-place-kind target))
      (mapcar (lambda (from)
                (cons from (funcall (if (remote-name-p target) #'remote-join #'tuatara.io:path-join)
                                    target (tuatara.io:native-file-name from))))
              paths)
      (list (cons (first paths) (string-right-trim "/" target)))))

;;; Work in the background

(define-record (rimu-operation (:include tuatara.runtime:job)
                              (:constructor make-rimu-operation (verb pairs buffer left &optional then))
                              (:copier nil))
  "Files being worked on in the background for BUFFER, a rimu list or the list
of the trash, a job (TUATARA.RUNTIME:JOB). VERB is one of *RIMU-VERBS*. PAIRS
are each (FROM . TO), TO NIL for a deletion and for what is touched or made.
LEFT is what was left alone before it began, as words. DONE is how many are through. FAILED is sentences
of what could not be done. GONE is how many things to delete from the trash were
gone already, only what the trash noted of them deleted. REPLACED is how many names there went to the trash
first. DONE-PAIRS are the pairs done. PARTLY-DONE are those moved to another
drive but for what could not be deleted here, or was changed meanwhile. LOCKED are the pairs of archives to
extract that wait for their passwords. THEN is a function of the operation
called once it is taken in, or NIL. REFUSED is the WRITING-REFUSED for which it did
nothing, when one of its files would be written in an evidence directory. It
stops between files."
  (verb nil :documentation "The verb of RIMU-OPERATION, one of *RIMU-VERBS*.")
  (pairs nil :documentation "The files RIMU-OPERATION works on, each (FROM . TO), with TO NIL for a deletion.")
  (left nil :documentation "What was left alone before RIMU-OPERATION began, as words.")
  (then nil :documentation "A function of RIMU-OPERATION called once that is taken in, or NIL.")
  (done 0 :documentation "How many of the pairs of RIMU-OPERATION are through.")
  (failed '() :documentation "The sentences saying what RIMU-OPERATION could not do.")
  (gone 0 :documentation "How many things to delete from the trash were gone already, their .trashinfo alone deleted.")
  (replaced 0 :documentation "How many names RIMU-OPERATION replaced after sending them to the trash first.")
  (done-pairs '() :documentation "The pairs RIMU-OPERATION has done.")
  (partly-done '() :documentation "The pairs moved to another drive of which something is left where it was.")
  (locked '() :documentation "The pairs of archives to extract that wait for their passwords.")
  (refused nil
           :documentation "The WRITING-REFUSED for which RIMU-OPERATION did nothing, as with evidence, or NIL."))

(defparameter *rimu-verbs*
  '((:copy "copy" "Copy" "Copying" "Copied")
    (:move "move" "Move" "Moving" "Moved")
    (:symlink "symlink" "Symlink" "Symlinking" "Symlinked")
    (:hardlink "hard link" "Hard link" "Hard linking" "Hard linked")
    (:archive "archive" "Archive" "Archiving" "Archived")
    (:extract "extract" "Extract" "Extracting" "Extracted")
    (:trash "move to the trash" "Move to the trash" "Moving to the trash" "Moved to the trash")
    (:delete "delete" "Delete" "Deleting" "Deleted for good")
    (:restore "put back" "Put back" "Putting back" "Put back")
    (:touch "touch" "Touch" "Touching" "Touched")
    (:new-file "make" "Make" "Making" "Made")
    (:new-directory "make" "Make" "Making" "Made"))
  "What rimu does to files in the background, each with the words said of it:
the verb, the verb to ask with, what it is doing and what it did.")

(defun rimu-verb-words (verb which)
  "The words of VERB, one of *RIMU-VERBS*: WHICH :verb (copy), :ask (Copy),
:doing (Copying) or :done (Copied)."
  (nth (ecase which (:verb 1) (:ask 2) (:doing 3) (:done 4)) (assoc verb *rimu-verbs*)))

(defun rimu-counted (verb count)
  "COUNT of what VERB acts on, in words: 3 files, or for an extraction 1 archive."
  (format nil (case verb
                (:extract "~:d archive~:p")
                (:touch "~:d entr~:@p")
                (:new-directory "~:d director~:@p")
                (t "~:d file~:p"))
          count))

(defun rimu-target (verb pairs)
  "Where VERB puts what it does to PAIRS, in words, NIL for a deletion: the
directory copies, moves and links go to, the archive made, the directory
archives are extracted into."
  (let ((to (cdr (first pairs))))
    (and to (case verb
              ((:copy :move :symlink :hardlink) (abbreviated-path (tuatara.io:parent-path to)))
              ((:archive :extract) (abbreviated-path to))))))

(defun rimu-done-words (operation count)
  "What OPERATION did to COUNT of its files, in words: Copied 3 files. One thing
touched or made is named, a new file with the key that opens it."
  (let* ((verb (rimu-operation-verb operation))
         (one (and (= count 1) (member verb '(:touch :new-file :new-directory))
                   (car (first (rimu-operation-done-pairs operation))))))
    (format nil "~a ~a~@[~a~]"
            (rimu-verb-words verb :done)
            (cond ((null one) (rimu-counted verb count))
                  ((eq verb :touch) (tuatara.io:native-file-name one))
                  (t (abbreviated-path one)))
            (and one (eq verb :new-file)
                 (substitute-command-keys "; \\<rimu-mode>\\[rimu-open] opens it")))))

(defun rimu-operation-words (operation)
  "What OPERATION does, in a word or a few: Copying, Moving, Symlinking and the others."
  (rimu-verb-words (rimu-operation-verb operation) :doing))

(defmethod tuatara.runtime:job-percent ((job rimu-operation))
  "How much of the files of JOB, a copy, move or other operation, is done, from 0 to 99."
  (tuatara.runtime:running-percent (rimu-operation-done job) (length (rimu-operation-pairs job))))

(tuatara.runtime:define-job-words rimu-operation
  :doing (rimu-operation-words job)
  :description (let ((pairs (rimu-operation-pairs job)))
    (format nil "~a ~a~@[ to ~a~]" (rimu-operation-words job) (rimu-counted (rimu-operation-verb job) (length pairs))
            (rimu-target (rimu-operation-verb job) pairs)))
  :verb (rimu-verb-words (rimu-operation-verb job) :verb))

(defmethod tuatara.runtime:job-consequence ((job rimu-operation))
  "What stopping JOB, an operation on files, leaves: the file under way taken
away for a copy, a move or an archive, what is extracted so far kept."
  (case (rimu-operation-verb job)
    ((:copy :move :archive) "The file under way is taken away")
    (:extract "What is extracted so far stays")))

(defmethod tuatara.runtime:job-holds-queue-p ((job rimu-operation))
  "False: other work on the list need not wait for an operation on its files."
  nil)

(defun rimu-work (verb pair cancel &key password begun)
  "Do VERB to PAIR, (FROM . TO), stopping between files when CANCEL's car
turns true; an archive locked is extracted with PASSWORD (ARCHIVE-LOCKED
signalled without one). Returns what was left alone, as words (the names
in an archive extracted that were there already, and its links leading out
of the directory or to evidence, which are not made). An error when not all of
it was done: a named pipe, a socket or a device left out of a copy is said; a
copy stopped or failed half-way is taken away, so that no file is left with
part of what it should hold. A move to another drive leaves what was changed or
added meanwhile where it was, and says so. With BEGUN, a function, such a move
ends with the copy made: BEGUN is called with it, a TUATARA.IO:BEGUN-MOVE for
TUATARA.IO:FINISH-MOVES, and with a function giving, for the error that kept it from
ending, the one to say. A file or directory on another
machine is worked on through SFTP (REMOTE-RIMU-WORK). What a copy, a move, a
hard link or an archive extracted makes here from an untrusted file, or from a
machine not trusted, is marked as come from outside (KEEPING-UNTRUSTED), and
stays untrusted wherever it is."
  (destructuring-bind (from . to) pair
    (let ((skipped '()))
      (labels ((skip (path words) (push (format nil "~a (~a)" (tuatara.io:native-file-name path) words) skipped))
               (said (e) (format nil "~a~@[; left out: ~{~a~^, ~}~]"
                                 (tuatara.runtime:failure-words e :said t) (reverse skipped)))
               (move ()
                 (let ((moved (handler-case (keeping-untrusted (from to naming)
                                              (tuatara.io:move-path from to :cancel cancel :skipped #'skip
                                                                            :naming naming :begin begun))
                                (tuatara.io:file-system-error (e)
                                  (if skipped (refuse "~a" (said e)) (error e))))))
                   (when (tuatara.io:begun-move-p moved) (funcall begun moved #'said)))))
        (when (or (remote-name-p from) (and to (remote-name-p to)))
          (if (eq verb :copy)
              (keeping-untrusted (from to) (remote-rimu-work verb from to #'skip))
              (remote-rimu-work verb from to #'skip))
          (when skipped
            (refuse "not all copied, left out: ~{~a~^, ~}" (reverse skipped)))
          (return-from rimu-work nil))
        (ecase verb
          ;; a copy stopped or failed half-way leaves nothing under its name (COPY-PATH-TREE)
          (:copy (let ((whole (keeping-untrusted (from to naming)
                                (tuatara.io:copy-path-tree from to :cancel cancel :skipped #'skip :naming naming))))
                   (cond ((and (not whole) (car cancel))
                          (refuse "stopped; what was copied of it taken away"))
                         ((not whole)
                          (refuse "not all copied~@[, left out: ~{~a~^, ~}~]" (reverse skipped))))))
          (:move (move))
          (:symlink (tuatara.io:make-symbolic-link (string-right-trim "/" from) to))
          (:hardlink (keeping-untrusted (from to naming)
                       (funcall naming from to)
                       (tuatara.io:make-hard-link (string-right-trim "/" from) to)))
          (:extract (multiple-value-bind (directory left out)
                        (extract-archive from to :cancel cancel :password password)
                      (declare (ignore directory))
                      (let ((archive (tuatara.io:native-file-name from)))
                        (return-from rimu-work
                          (append (mapcar (lambda (name) (format nil "~a (in ~a)" name archive)) left)
                                  (mapcar (lambda (name)
                                            (format nil "~a (in ~a, a link leading out or to evidence: not made)"
                                                    name archive))
                                          out))))))
          (:trash (trash-path-untrusted from))
          (:delete (unless (tuatara.io:delete-tree from :cancel cancel)
                     (refuse "stopped; part of it left")))
          (:touch (tuatara.io:touch-path from))
          (:new-file (tuatara.io:write-new-file from "" :mode #o666))
          ;; those above it too, where they are not there
          (:new-directory (tuatara.io:ensure-directories (tuatara.io:slash-ended from)))
          ;; out of the trash, the directories above it made again when they are gone
          (:restore (let ((above (tuatara.io:parent-path to)))
                      (unless (tuatara.io:path-stamp above)
                        (tuatara.io:ensure-directories above))
                      (move))))
        nil))))

(defun rimu-same-file-p (a b)
  "True when the paths A and B are the same file, as two names of one
directory reached through a symbolic link are, or when A is a symbolic link
that leads to B: put in B's place, it would lose what it leads to."
  (let ((other (tuatara.io:path-stamp b :follow nil)))
    (and other
         (or (tuatara.io:same-stamped-file-p (tuatara.io:path-stamp a :follow nil) other)
             (tuatara.io:same-stamped-file-p (tuatara.io:path-stamp a :failure nil) other)))))

(defun rimu-archive-work (operation pairs replace password)
  "Pack the FROMs of PAIRS, all of one TO, into that archive for OPERATION
\(WRITE-ARCHIVE), with REPLACE what is there moved to the trash first, locked
with PASSWORD when it is given: all of them in one step, or none."
  (let ((archive (cdr (first pairs))))
    (handling-errors-reported ("packing ~a" archive)
        (let ((there (tuatara.io:path-stamp archive :follow nil)))
          (write-archive (mapcar #'car pairs) archive :cancel (rimu-operation-cancel operation) :replace replace
                         :password password)
          (when (and replace there) (incf (rimu-operation-replaced operation)))
          (setf (rimu-operation-done-pairs operation) (reverse pairs)
                (rimu-operation-done operation) (length pairs)))
      (serious-condition (e)
        (push (format nil "~a: ~a" (tuatara.io:native-file-name archive) e) (rimu-operation-failed operation))
        (setf (rimu-operation-done operation) 1)))))

(defun rimu-evidence-refusal (verb pairs)
  "Why VERB may not be done to PAIRS, (FROM . TO) each, as one of them would
write in an evidence directory (*EVIDENCE-DIRECTORIES*): the WRITING-REFUSED of
the first such, or NIL."
  (loop for (from . to) in pairs
        thereis (or (and (member verb '(:move :trash :delete :hardlink :restore :touch :new-file :new-directory))
                         (evidence-writing-refused (rimu-verb-words verb :verb) from))
                    (and to (evidence-writing-refused (rimu-verb-words verb :verb) to)))))

(defparameter *trash-note-settles* 3600
  "The seconds after a .trashinfo was written before it is taken for one whose
file is gone for good rather than still on its way to the trash: a program
writes it first, and a large file from another drive may take long to follow.")

(defun trash-file-gone-p (path info began)
  "True when PATH, the file of a thing in the trash, is known to be gone while
its .trashinfo INFO is there, so that INFO is all there is to delete: the
directory it was in, files/, is there on INFO's own drive, no link to another
that may not be mounted, and INFO was written *TRASH-NOTE-SETTLES* ago or
longer, and before BEGAN, in nanoseconds, when the work began; for an INFO dated
later than that, when it last changed counts instead. NIL while PATH
is there, and when INFO is gone as well, as with a drive pulled out. Refused,
saying why, for a file that is not there and not known to be gone."
  (let ((note (and (null (tuatara.io:path-stamp path :follow nil)) (tuatara.io:path-stamp info :follow nil))))
    (when note
      (let ((files (tuatara.io:path-stamp (tuatara.io:parent-path path) :follow nil)))
        (unless (and files (eq :directory (tuatara.io:stamp-kind files))
                     (= (tuatara.io:stamp-dev files) (tuatara.io:stamp-dev note)))
          (refuse "it is not there, and the directory it was in may be on a drive not mounted; left as it is"))
        (let* ((changed (tuatara.io:stamp-ctime note))
               (written (if (> (tuatara.io:stamp-mtime note) began) changed (tuatara.io:stamp-mtime note))))
          (when (> changed began)
            (refuse "it is not there, and its note in the trash, ~a, is dated later than now; left as it is"
                    (tuatara.io:native-file-name info)))
          (unless (<= (+ written (* *trash-note-settles* 1000000000)) began)
            (refuse "it is not there, but may still be on its way to the trash; left as it is")))
        t))))

(defun rimu-work-on-pair (operation pair began &key replace along password begun)
  "Do what OPERATION does to PAIR, one of its (FROM . TO), and note in OPERATION
what came of it, as RIMU-START-OPERATION says of REPLACE and ALONG. PASSWORD
opens a locked archive to extract; BEGAN is when the operation began, in
nanoseconds. With BEGUN, a function, a move to another drive ends with the copy
made: it is called with the move, a function to call once that is ended, for what
is left to do, and one giving what to say of an error (RIMU-WORK). An error when it
cannot be done."
  (let ((verb (rimu-operation-verb operation)))
    (when (and (cdr pair) (rimu-same-file-p (car pair) (cdr pair)))
      (refuse "it is there already, the very same file"))
    (when (and replace (cdr pair) (tuatara.io:path-stamp (cdr pair) :follow nil))
      (trash-path-untrusted (cdr pair))
      (incf (rimu-operation-replaced operation)))
    (let* ((with (and along (funcall along (car pair))))
           (gone (and with (trash-file-gone-p (car pair) with began)))
           (waits nil))
      (flet ((end ()
               (let ((note (and with (tuatara.io:path-stamp with :follow nil))))
                 (cond ((null note))
                       ;; no note of a trash's own, but nothing may keep the trash full
                       ((and (eq verb :delete) (eq :directory (tuatara.io:stamp-kind note)))
                        (tuatara.io:delete-tree with))
                       (t (tuatara.io:remove-file with))))
               (push pair (rimu-operation-done-pairs operation))))
        (let ((kept (cond ((not gone)
                           (rimu-work verb pair (rimu-operation-cancel operation)
                                      :password password
                                      :begun (and begun (lambda (move said)
                                                          (setf waits t)
                                                          (funcall begun move #'end said)))))
                          ((eq verb :delete)
                           (incf (rimu-operation-gone operation))
                           nil)
                          (t (refuse "it is no longer in the trash")))))
          (when kept
            (setf (rimu-operation-left operation) (append (rimu-operation-left operation) kept)))
          (unless waits (end)))))))

(defun let-go-of-passwords (passwords)
  "Wipe PASSWORDS, each (NAME . PASSWORD), held as secrets, and let go of them
\(LET-GO-OF-SECRET)."
  (dolist (password passwords) (wipe-string (cdr password)))
  (let-go-of-secret))

(defmacro with-passwords-held ((passwords) &body body)
  "Run BODY, which asks for passwords and puts each in PASSWORDS, a variable
bound here to a list, as (NAME . PASSWORD), and return what it returns. They
are held as secrets meanwhile (HOLD-SECRET). BODY returns true once an
operation begun with them has taken them over (RIMU-START-OPERATION); else, or
when it is left in another way, they are wiped and let go of."
  (let ((taken (gensym "TAKEN")))
    `(let ((,passwords '()) (,taken nil) (*secret-at-hand* t))
       (hold-secret)
       (unwind-protect (setf ,taken (progn ,@body))
         (unless ,taken (let-go-of-passwords ,passwords))))))

(defun rimu-sorted-out (operation before pairs replace)
  "What BEFORE, called with PAIRS, leaves of them for OPERATION to work on, and
whether the names there are replaced, REPLACE without BEFORE, two values; what
it leaves alone is noted in OPERATION."
  (if (null before)
      (values pairs replace)
      (multiple-value-bind (kept replacing left) (funcall before pairs)
        (setf (rimu-operation-pairs operation) kept
              (rimu-operation-left operation) (append (rimu-operation-left operation) left))
        (values kept replacing))))

(defun rimu-operate (operation pairs &key replace along passwords before)
  "The work of OPERATION, a job of RIMU-START-OPERATION, on PAIRS, on the job's
thread: REPLACE, ALONG, PASSWORDS and BEFORE as that has them. What would write
in an evidence directory is refused whole, as is the one thing to touch or make
when only the write finds it so (by another name of the file); a pair that
cannot be done is noted, and the next one gone on with. Moves to another drive are all copied first, then
put on the disk at once, and what was copied deleted (TUATARA.IO:FINISH-MOVES)."
  (let ((verb (rimu-operation-verb operation))
        (*secret-at-hand* (or *secret-at-hand* (and passwords t)))
        (began (tuatara.io:now-nanoseconds))
        (begun '()))
    (labels ((failed (pair words)
               (push (format nil "~a: ~a" (tuatara.io:native-file-name (car pair)) words)
                     (rimu-operation-failed operation)))
             (work-on (pair replace)
               (handling-errors-reported ("~(~a~) ~a" verb (car pair))
                   (rimu-work-on-pair operation pair began
                                      :replace replace :along along
                                      :password (cdr (assoc (car pair) passwords :test #'string=))
                                      :begun (lambda (move end said) (push (list move pair end said) begun)))
                 (archive-locked () (push pair (rimu-operation-locked operation)))
                 (serious-condition (e)
                   (if (and (typep e 'tuatara.io:writing-refused) (null (rest pairs))
                            (member verb '(:touch :new-file :new-directory)))
                       (setf (rimu-operation-refused operation) e)
                       (failed pair (tuatara.runtime:failure-words e :said t)))))
               (incf (rimu-operation-done operation))
               (let ((wake (rimu-operation-wake operation)))
                 (when wake (ignoring-errors-reported ("waking the editor") (funcall wake)))))
             (finish-begun ()
               ;; one sync for all of them; those copied before a stop are ended too
               (let ((moves (reverse begun)))
                 (tuatara.io:finish-moves
                  (mapcar #'first moves)
                  (lambda (move failure)
                    (declare (ignore move))
                    (destructuring-bind (pair end said) (rest (pop moves))
                      (if failure
                          (progn (push pair (rimu-operation-partly-done operation))
                                 (failed pair (funcall said failure)))
                          (handling-errors-reported ("moving ~a" (car pair))
                              (funcall end)
                            (error (e) (failed pair (tuatara.runtime:failure-words e :said t)))))))))))
      (unless (setf (rimu-operation-refused operation) (rimu-evidence-refusal verb pairs))
        (multiple-value-bind (pairs replace) (rimu-sorted-out operation before pairs replace)
          (flet ((work-on-all ()
                   (tuatara.io:with-places-looked-at-once ()
                     (unwind-protect
                          (dolist (pair pairs)
                            (when (car (rimu-operation-cancel operation)) (return))
                            (work-on pair replace))
                       (finish-begun)))))
            (case verb
              (:archive (rimu-archive-work operation pairs replace
                                           (cdr (assoc (cdr (first pairs)) passwords :test #'string=))))
              ;; an archive extracted has names of its own to remember (EXTRACT-ARCHIVE)
              (:extract (work-on-all))
              ;; what is replaced goes to the trash first
              (t (call-with-outside-names (append pairs (and replace
                                                             (loop for (nil . to) in pairs
                                                                   when to collect (list to))))
                                          #'work-on-all)))))))))

;;; Work in the background while recorded keys play

(defgeneric rimu-entry-file (mode list entry)
  (:documentation "The full native name of the file ENTRY of LIST, a buffer in MODE, stands for, no / at
its end, as an operation on it is given it (RIMU-START-OPERATION); NIL for none.")
  (:method (mode list entry)
    (declare (ignore mode list entry))
    nil)
  (:method ((mode rimu-mode) list entry)
    "The entry in the directory listed."
    (string-right-trim "/" (tuatara.io:native (rimu-path (rimu-list-directory list) entry)))))

(defun rimu-file-at-point (list)
  "The file of the entry point of LIST is on (RIMU-ENTRY-FILE), or NIL."
  (let ((entry (and (live-buffer-p list) (list-entry-at list))))
    (and entry (rimu-entry-file (buffer-major-mode list) list entry))))

(defun rimu-renamed-in-place-p (list from to)
  "True when the file at FROM, moved TO, stays in LIST, a list of files found, under its
new name: when it stays in its directory."
  (and (rimu-list-p list) (rimu-found-p list)
       (string= (tuatara.io:parent-path from) (tuatara.io:parent-path to))
       (rimu-name-here list to)
       t))

(defun rimu-file-to-come (verb pairs list)
  "The file point of LIST, a list of files, is to be on once VERB is done to PAIRS,
\(FROM . TO) each, as the list shows them now: a new file, else the one it is on,
under its new name when it is renamed, or when it goes, the next below that stays.
:NONE when none does, NIL when point is on no file, or LIST not the buffer you are
in. Complexity: O(PAIRS and the entries passed over)."
  (let ((here (and (eq list (current-buffer)) (rimu-file-at-point list)))
        (going (make-hash-table :test 'equal)))
    (when (member verb '(:move :trash :delete :restore))
      (loop for (from) in pairs do (setf (gethash (string-right-trim "/" from) going) t)))
    (flet ((goes-p (file)
             (call-with-each-above file (lambda (above rest) (declare (ignore rest)) (gethash above going))))
           (listed-p (file) (and (rimu-list-p list) (not (rimu-found-p list)) (rimu-name-here list file))))
      (cond ((null here) nil)
            ((and (eq verb :new-file) (listed-p (car (first pairs)))) (car (first pairs)))
            ((not (goes-p here)) here)
            (t (let ((to (cdr (assoc here pairs :key (lambda (from) (string-right-trim "/" from)) :test #'string=))))
                 (if (and to (eq verb :move) (or (listed-p to) (rimu-renamed-in-place-p list here to)))
                     to
                     (loop with entries = (tuatara.buffer:buffer-local list 'list-entries)
                           for i from (- (tuatara.buffer:buffer-line-number list (tuatara.buffer:buffer-point list))
                                         (tuatara.buffer:buffer-local list 'list-first-line 0))
                             below (length entries)
                           for entry = (elt entries i)
                           for file = (and entry (rimu-entry-file (buffer-major-mode list) list entry))
                           when (and file (not (goes-p file))) return file
                           finally (return :none)))))))))

(defun rimu-finish-in-play (operation pairs list next)
  "While recorded keys play, wait for OPERATION on PAIRS, just started for LIST, to
end (FINISH-IN-PLAY) and for the lists to be read again, for the keys after it to
act as they did when they were recorded. The play stops, saying why, when not all of
PAIRS was done, and when point of LIST is not on NEXT then (RIMU-AWAIT-FILE)."
  (let ((*rimu-working-on* (mapcar #'car pairs)))
    (finish-in-play operation)
    (rimu-check-done-in-play operation pairs)
    (rimu-await-file list next (loop for (from . to) in pairs collect from when to collect to))))

(defun rimu-check-done-in-play (operation pairs)
  "Stop a play of recorded keys, saying why, when OPERATION, over, did not do all of
PAIRS."
  (cond ((rimu-operation-refused operation) (error (rimu-operation-refused operation)))
        ((not (and (eq (rimu-operation-status operation) :done)
                   (= (length (rimu-operation-done-pairs operation)) (length pairs))))
         ;; said as it was taken in
         (refuse "~a" (or (editor-message *editor*) "Not all of the files were done")))))

(defun rimu-await-file (list next paths &optional made)
  "While recorded keys play, wait for the lists, that of the trash too, to show what
was done to PATHS (RIMU-AWAIT-LISTS), and stop the play, saying why, when point of LIST
is then on another file than NEXT, the one to come (RIMU-FILE-TO-COME), or MADE, a file
the work made that may take the place of the one gone (RIMU-LINE-AFTER)."
  (rimu-await-trash list)
  (rimu-await-lists paths)
  (let ((here (rimu-file-at-point list)))
    (flet ((told (file) (rimu-place-told (tuatara.io:native-file-name file))))
      (cond ((or (null next) (and made (equal made here))))
            ((eq next :none) (refuse "No file is left below the one gone"))
            ((equal next here))
            ((and here (rimu-list-p list) (rimu-name-line list (rimu-name-here list next)))
             (refuse "The cursor is on ~a, not on ~a: the list changed meanwhile" (told here) (told next)))
            (t (refuse "~a is not in this list" (told next)))))))

(defun rimu-start-operation (verb pairs list &key replace left then along passwords before)
  "Do VERB to each of PAIRS, (FROM . TO), as a job of LIST, a rimu list or the
list of the trash (TUATARA.RUNTIME:START-JOB-THREAD), :archive to all of them
at once (RIMU-ARCHIVE-WORK); with REPLACE, the names there first moved to the
trash. ALONG, a function of a pair's FROM, gives a file to delete with it once
it is done, or NIL (a thing's .trashinfo in the trash), not counted apart. For
a FROM to delete that has one and is itself known to be gone already
\(TRASH-FILE-GONE-P) the file given is deleted, and that is said, not that FROM
was. LEFT, what was left alone, is said when it is
over; THEN, a function of the operation, is called then. PASSWORDS, each
\(FROM . PASSWORD), open the archives extracted that are locked, or, each
\(TO . PASSWORD), lock the archive made; they are wiped once the job is over,
and let go of (LET-GO-OF-SECRET). An archive
found locked without one waits, and its password is asked for once the job
is taken in (RIMU-ASK-PASSWORDS). BEFORE, a function of PAIRS, is called first
on the job's thread, for what looks at the disk: it gives the pairs to work
on, REPLACE, and more of what was left alone, words. Nothing is done when one
of them would write in an evidence directory (*EVIDENCE-DIRECTORIES*), as
looked at first on the job's thread: that is said when it is taken in. What must
be asked is asked before the job begins (TUATARA.IO:ASK-BEFORE-WRITING). While
recorded keys play it is waited for (RIMU-FINISH-IN-PLAY), but with PASSWORDS the
play stops. Who records keys is told that those typed before it is over act on
the list as it is."
  (when (member verb '(:move :trash :delete))
    (check-not-saving (mapcar #'car pairs)))
  (let ((place (or (cdr (first pairs)) (car (first pairs)))))
    (unless (or (null place) (remote-name-p place))
      (tuatara.io:ask-before-writing place (rimu-verb-words verb :verb))))
  (let ((operation (make-rimu-operation verb pairs list left then))
        (next (and (keys-playing-p) (rimu-file-to-come verb pairs list)))
        (words (format nil "~a ~d...~@[ (~a)~]" (rimu-verb-words verb :doing) (length pairs) (rimu-target verb pairs))))
    (tuatara.runtime:start-job-thread
     operation (lambda (operation)
                 (unwind-protect (rimu-operate operation pairs :replace replace :along along
                                                               :passwords passwords :before before)
                   (when passwords (let-go-of-passwords passwords))))
     :name "tuatara rimu operation" :details (format nil "~:d file~:p" (length pairs)))
    (if (and (keys-recording-p) (not (keys-playing-p)))
        (rimu-say-recorded-early words)
        (message "~a" words))
    (when (keys-playing-p)
      (if passwords
          ;; the caller holds them until this returns: it is not left by a refusal
          (progn (message "~a; the keys after a password are not played" words)
                 (note-command-failed))
          (rimu-finish-in-play operation pairs list next)))
    operation))

(defun rimu-given-touched-p (given touched)
  "True when one of GIVEN, the files a list was given to show (RIMU-SHOW-PATHS),
each (PATH . GROUP), is in the table TOUCHED of paths with no / at their end,
or under one of them. Complexity: O(GIVEN), each looked up once for each
directory above it."
  (loop for (path) in given
          thereis (loop for at = (string-right-trim "/" path) then (string-right-trim "/" (tuatara.io:parent-path at))
                        until (string= at "")
                          thereis (gethash at touched))))

(defun rimu-refresh-lists (paths &key below)
  "Read again, in the background, the rimu lists showing a directory any of
PATHS is in, or is, the lists of files found under a directory any of PATHS
is in, and those of files given that any of PATHS is, or holds. The sizes
kept of PATHS and the directories above them are forgotten
\(RIMU-FORGET-SIZES); with BELOW, for PATHS that are trees written, moved or
taken away, those of the directories under them too."
  (rimu-forget-sizes paths :below below)
  (let ((directories (make-hash-table :test 'equal))
        (touched (make-hash-table :test 'equal)))
    (dolist (path paths)
      (setf (gethash (string-right-trim "/" path) touched) t
            (gethash (tuatara.io:parent-path path) directories) t
            (gethash (concatenate 'string (string-right-trim "/" path) "/") directories) t))
    (dolist (buffer (copy-list tuatara.buffer:*buffers*))
      (when (and (rimu-list-p buffer)
                 (let ((directory (rimu-list-directory buffer)))
                   ;; a directory as a commit left it does not change; one on another machine does
                   (and (or (not (rimu-source buffer)) (remote-name-p directory))
                        (cond ((not (rimu-found-p buffer)) (gethash directory directories))
                              ;; a list of given files takes in no others, and those elsewhere cost a look there
                              ((eq :given (getf (rimu-found-p buffer) :kind))
                               (rimu-given-touched-p (getf (rimu-found-p buffer) :paths) touched))
                              (t (some (lambda (path) (tuatara.io:path-within-p path directory)) paths))))))
        (rimu-update buffer :reread t :wait nil)))))

(defvar *rimu-operation-awaited* nil
  "The pairs of the RIMU-OPERATION a command waits for, which signals its refusal
itself (RIMU-TOUCH-OR-MAKE), or NIL.")

(defmethod tuatara.runtime:job-take-in ((operation rimu-operation))
  "Take in OPERATION, over: say how it went, follow the files moved, forget the
marks of what went, and read the lists touched again; or say why it did
nothing, as it would have written in an evidence directory, unless the command
waiting for it does (*RIMU-OPERATION-AWAITED*)."
  (when (rimu-operation-refused operation)
    (unless (and *rimu-operation-awaited* (eq (rimu-operation-pairs operation) *rimu-operation-awaited*))
      (message "~a: nothing done" (rimu-operation-refused operation)))
    (return-from tuatara.runtime:job-take-in))
  (let* ((pairs (rimu-operation-pairs operation))
         ;; only what was done is followed and forgotten: a move that failed leaves its marks, and its buffers but
         ;; those of files that went
         (done (rimu-operation-done-pairs operation))
         (failed (reverse (rimu-operation-failed operation)))
         (list (rimu-operation-buffer operation))
         (locked (reverse (rimu-operation-locked operation)))
         (count (- (rimu-operation-done operation) (length failed) (length locked) (rimu-operation-gone operation)))
         (target (rimu-target (rimu-operation-verb operation) pairs)))
    (when (eq (rimu-operation-verb operation) :move)
      (follow-moved-paths (append done (visited-files-moved (rimu-operation-partly-done operation)))))
    (when (and (live-buffer-p list) (rimu-list-p list) (member (rimu-operation-verb operation) '(:move :trash :delete)))
      (let ((directory (rimu-list-directory list))
            (found (rimu-found-p list))
            (elsewhere nil))
        (dolist (pair done)
          (let ((key (rimu-path-mark-key (car pair))))
            (when (and (rimu-put-mark list key nil) (not (rimu-mark-here-p key directory found)))
              (setf elsewhere t))))
        ;; the line saying how many are marked elsewhere, laid out again (a read of its directory below comes after)
        (when elsewhere (rimu-update list :wait nil))))
    ;; renamed where it stood, a file of a list of files given or found stays in it, before that is read again
    (when (and (live-buffer-p list) (rimu-list-p list) (rimu-found-p list) (eq (rimu-operation-verb operation) :move))
      (loop for (from . to) in done
            when (rimu-renamed-in-place-p list from to)
              do (rimu-found-renamed list from to)))
    ;; whole trees were written, moved or taken away: sizes kept while that went on, under them too, no longer hold
    (rimu-refresh-lists (append (mapcar #'car pairs) (remove nil (mapcar #'cdr pairs))) :below t)
    (when (or (member (rimu-operation-verb operation) '(:trash :delete :restore))
              (plusp (rimu-operation-replaced operation)))
      (trash-changed))
    (when (rimu-operation-then operation)
      (funcall (rimu-operation-then operation) operation))
    (let ((said (format nil "~a~@[ to ~a~]~@[ (~d replaced, the old in the trash)~]~@[; ~a~]~
                             ~@[; left alone: ~{~a~^, ~}~]~@[; not done: ~{~a~^; ~}~]"
                        (rimu-done-words operation count) target
                        (and (plusp (rimu-operation-replaced operation)) (rimu-operation-replaced operation))
                        (and (plusp (rimu-operation-gone operation))
                             (format nil "~d gone already, only the trash's note of ~:*~[~;it~:;them~] deleted"
                                     (rimu-operation-gone operation)))
                        (rimu-operation-left operation) failed)))
      (ecase (rimu-operation-status operation)
        ;; nothing but archives waiting for their passwords: those are asked for at once
        (:done (cond ((null pairs)
                      (message "Nothing to ~a~@[; left alone: ~{~a~^, ~}~]"
                               (rimu-verb-words (rimu-operation-verb operation) :verb)
                               (rimu-operation-left operation)))
                     ((not (and locked (zerop count) (null failed))) (message "~a" said))))
        ;; what was done before it stopped, or failed, is said too
        (:stopped (message "Stopped: ~(~a~)~a" (subseq said 0 1) (subseq said 1)))
        (:failed (message "~a; ~(~a~)~a"
                          (tuatara.runtime:job-ending-words operation) (subseq said 0 1) (subseq said 1)))))
    (when (and locked (eq (rimu-operation-status operation) :done))
      (ask-unrecorded (format nil "~a is locked with a password" (tuatara.io:native-file-name (car (first locked))))
                      (lambda () (rimu-ask-passwords locked list))))))

(defun rimu-ask-passwords (pairs list)
  "Ask for the password of each archive of PAIRS, (ARCHIVE . DIRECTORY), found
locked as they were extracted for LIST, typed hidden, then extract them with
those (RIMU-START-OPERATION); wiped when nothing is begun. \\`C-g' extracts none
of them, which is said."
  (undone-said ("Not extracted, as locked: ~{~a~^, ~}"
                (mapcar (lambda (pair) (tuatara.io:native-file-name (car pair))) pairs))
    (with-passwords-held (passwords)
      (dolist (pair pairs)
        ;; asked unasked: keys typed before it shows never become the password
        (push (cons (car pair) (read-password (format nil "Password for ~a: " (tuatara.io:native-file-name (car pair)))
                                              :fresh t))
              passwords))
      (rimu-start-operation :extract pairs list :passwords passwords))))

;;; The operations

(defun rimu-question (verb paths &key here after details)
  "What rimu asks before VERB acts on PATHS, as the lists ask (LIST-QUESTION),
as two values: the question without the question mark, VERB, the name of one
or how many, and AFTER; and its details. With HERE, the directory the list
shows, the whole name of one that is elsewhere, and in the details where they
are when that is elsewhere: \"in 3 directories\". The details also say how
many of them the search filters narrowing the current list hide, then
DETAILS, lines of the caller's own."
  (let ((directories (make-hash-table :test 'equal))
        (*list-hidden-count* (if (and *editor* (rimu-list-p (current-buffer)))
                                 (list-hidden-count (current-buffer) paths)
                                 *list-hidden-count*)))
    (when here
      (dolist (path paths) (setf (gethash (tuatara.io:parent-path path) directories) t)))
    (list-question verb "file" paths :the nil :after after :details details
                   :name-of (lambda (path)
                              (if (and here (not (gethash here directories)))
                                  (abbreviated-path path)
                                  (tuatara.io:native-file-name path)))
                   :where (and here (rest paths)
                               (not (and (= 1 (hash-table-count directories)) (gethash here directories)))
                               (if (= 1 (hash-table-count directories))
                                   (format nil "in ~a" (abbreviated-path (tuatara.io:parent-path (first paths))))
                                   (format nil "in ~d directories" (hash-table-count directories)))))))

(defun rimu-place (verb)
  "Copy (VERB :copy), move (:move) or link (:symlink, :hardlink) the chosen
entries to a place asked for."
  (let* ((buffer (current-buffer))
         (paths (rimu-chosen-paths buffer))
         (here (rimu-list-directory buffer)))
    (if (null paths)
        (refuse "~a" (rimu-nothing-words buffer (rimu-verb-words verb :verb)))
        (let* ((offered (or (rimu-other-directory buffer)
                            here))
               (target (ask-list-question (read-native-path :end " ")
                         (rimu-question (rimu-verb-words verb :ask) paths :here here :after "to:")
                         :initial (abbreviated-path offered) :writing t)))
          (cond ((null target) (refuse "Nowhere given: nothing done"))
                ((and (eq verb :move) (not (eq :directory (rimu-place-kind target))))
                 (refuse "~a is no directory: nothing moved (\\<rimu-mode>\\[rimu-rename] renames)"
                         (abbreviated-path target)))
                ((and (> (length paths) 1) (not (eq :directory (rimu-place-kind target))))
                 (refuse "~a is no directory: ~d files go only into one" (abbreviated-path target) (length paths)))
                (t (rimu-place-to verb paths target buffer)))))))

(defun rimu-itself-p (pair &key (follow t))
  "True when PAIR, (FROM . TO), would copy or move FROM onto itself or into
itself, a symbolic link on the way followed (FROM's own last link not
followed: a link is copied as a link); with FOLLOW NIL, told by the names
alone, the disk not looked at."
  (or (string= (string-right-trim "/" (car pair)) (cdr pair))
      (tuatara.io:path-within-p (cdr pair) (car pair))
      (and follow (not (remote-name-p (car pair))) (not (remote-name-p (cdr pair)))
           (let ((from (let ((above (tuatara.io:real-path (tuatara.io:parent-path (car pair)))))
                         (and above (tuatara.io:path-join above (tuatara.io:native-file-name (car pair))))))
                 (into (tuatara.io:real-path (tuatara.io:parent-path (cdr pair)))))
             (and from into (tuatara.io:path-within-p into from))))))

(defun rimu-doubled-pairs (pairs)
  "Those of PAIRS, each (FROM . TO), whose TO an earlier one has: files of
one name from several directories, of which only one can go there."
  (let ((seen (make-hash-table :test 'equal)))
    (remove-if-not (lambda (pair) (shiftf (gethash (cdr pair) seen) t)) pairs)))

(defun rimu-ask-doubled (verb doubled pairs)
  "Ask whether to VERB (one of *RIMU-VERBS*) only the first of PAIRS of each
name there, DOUBLED (RIMU-DOUBLED-PAIRS) left alone, a typed answer
\(YES-OR-NO-P*), the names and why in its details; true for yes."
  (let ((names (remove-duplicates (mapcar (lambda (pair) (escape-controls (tuatara.io:native-file-name (cdr pair))))
                                          doubled)
                                  :test #'string= :from-end t))
        (verb (rimu-verb-words verb :verb)))
    (if (rest names)
        (yes-or-no-p* (format nil "~@(~a~) the first of each and leave the others alone?" verb)
                      :details (format nil "Files of the same name from several directories (~{~a~^, ~}): only one ~
                                            of each can be there."
                                       names))
        (let ((others (length doubled)))
          (yes-or-no-p* (format nil "~@(~a~) the one in ~a and leave the other~p alone?"
                                verb
                                (abbreviated-path (tuatara.io:parent-path
                                                   (car (find (cdr (first doubled)) pairs :key #'cdr :test #'string=))))
                                others)
                        :details (format nil "~d files named ~a: only one can be there." (1+ others) (first names)))))))

(defun rimu-without-pairs (pairs gone)
  "PAIRS without those that are among GONE (the same conses), in their order,
in one pass whatever their number."
  (if (null gone)
      pairs
      (let ((table (make-hash-table :test 'eq)))
        (dolist (pair gone) (setf (gethash pair table) t))
        (remove-if (lambda (pair) (gethash pair table)) pairs))))

(defun rimu-place-to (verb paths target buffer)
  "Copy (VERB :copy), move (:move) or link (:symlink, :hardlink) PATHS, chosen
in the rimu list BUFFER, to TARGET, asking first about files of one name from
several directories, and, once the job has looked at the disk, about names
there already (RIMU-PLACE-SORTED-OUT); what is left alone is said."
  (let* ((pairs (rimu-sort-pairs (rimu-destinations paths target) paths))
         (itself (remove-if-not (lambda (pair) (rimu-itself-p pair :follow nil)) pairs))
         (pairs (rimu-without-pairs pairs itself))
         (doubled (rimu-doubled-pairs pairs)))
    (when (and doubled (not (rimu-ask-doubled verb doubled pairs)))
      (refuse "Nothing ~(~a~): only one file of a name can be there" (rimu-verb-words verb :done)))
    (let ((pairs (rimu-without-pairs pairs doubled))
          (left (append (rimu-itself-words itself)
                        (mapcar (lambda (p)
                                  (format nil
                                          "~a (another of its name goes there)"
                                          (tuatara.io:native-file-name (car p))))
                                doubled))))
      (if pairs
          (rimu-start-operation verb pairs buffer :left left :before #'rimu-place-sorted-out)
          (refuse "Nothing to ~a~@[; left alone: ~{~a~^, ~}~]" (rimu-verb-words verb :verb) left)))))

(defun rimu-itself-words (pairs)
  "The words saying that each of PAIRS was left alone, as its FROM would go
onto or into itself; each pair is (FROM . TO)."
  (mapcar (lambda (p) (format nil "~a (itself)" (tuatara.io:native-file-name (car p)))) pairs))

(defun rimu-place-sorted-out (pairs)
  "On a copy's, move's or link's thread, before the work: PAIRS without those
going onto or into themselves through a link and those whose TO is a
directory there already, each pair (FROM . TO); those whose TO is another
file there already are replaced only when asked so (ASK-ON-EDITOR). Three
values for RIMU-START-OPERATION's BEFORE: the pairs, whether to replace, and
the words saying what was left alone."
  (let* ((itself (remove-if-not #'rimu-itself-p pairs))
         (pairs (rimu-without-pairs pairs itself))
         (there (remove-if-not (lambda (pair) (tuatara.io:path-stamp (cdr pair) :follow nil)) pairs))
         (directories (remove-if-not (lambda (pair) (eq :directory (tuatara.io:path-kind (cdr pair)))) there))
         (pairs (rimu-without-pairs pairs directories))
         (there (rimu-without-pairs there directories))
         (replace (and there
                       (ask-on-editor
                        (lambda ()
                          (ask-list-question (yes-or-no-p*)
                            (rimu-question "Replace" (mapcar #'car there)
                                           :details (format nil "~:[It is~;They are~] there already; the old ~
                                                                 ~:*~:[one goes~;ones go~] to the trash."
                                                            (rest there)))))))))
    (values (if replace pairs (rimu-without-pairs pairs there))
            replace
            (append (rimu-itself-words itself)
                    (mapcar (lambda (p)
                              (format nil "~a (a directory is there)" (tuatara.io:native-file-name (car p))))
                            directories)
                    (and (not replace)
                         (mapcar (lambda (p)
                                   (format nil "~a (there already)" (tuatara.io:native-file-name (car p))))
                                 there))))))

(defun rimu-sort-pairs (pairs paths)
  "PAIRS, each (FROM . TO), in the order of their FROM among PATHS. O(n log n)."
  (let ((order (make-hash-table :test 'equal)))
    (loop for path in paths
          for i from 0
          do (unless (gethash path order) (setf (gethash path order) i)))
    (stable-sort (copy-list pairs) #'< :key (lambda (pair) (gethash (car pair) order 0)))))

(define-command rimu-copy (:cursors :once)
  "Copy the marked entries, or the one on the line, to a place asked for: the
directory of the other list beside this one offered first, or this one; one
entry may be given a new name. A directory is copied with all in it, links as
links, the modes and times kept. Names already there are replaced only when
you say so, the old going to the trash; a directory there is not merged. On
another machine nothing is replaced: a name there already is refused, said
once the copy is done."
  (rimu-place :copy))

(define-command rimu-move (:cursors :once)
  "Move the marked entries, or the one on the line, into a directory asked
for, navigating to it as \\[find-file] does, only directories offered: the directory
of the other list beside this one offered first. On another drive, a copy,
the original taken away once all of it is copied. Buffers visiting a file
moved follow it. Names already there are replaced only when you say so, the
old going to the trash; on another machine they are refused, said once the
move is done. \\<rimu-mode>\\[rimu-rename] renames one in its place."
  (rimu-place :move))

(define-command rimu-symlink (:cursors :once)
  "Make symbolic links to the marked entries, or the one on the line, in a
place asked for, as \\<rimu-mode>\\[rimu-copy] asks: the directory of the other
list beside this one offered first; one entry's link may be given a new name.
Each link leads to its entry's whole name. Names already there are replaced
only when you say so, the old going to the trash."
  (rimu-place :symlink))

(define-command rimu-hardlink (:cursors :once)
  "Give the marked files, or the one on the line, a second name in a place
asked for, as \\<rimu-mode>\\[rimu-copy] asks: one file, two names, on the same drive
only, and no directory. Names already there are replaced only when you say
so, the old going to the trash."
  (rimu-place :hardlink))

(define-command rimu-archive-create (:cursors :once)
  "Pack the marked entries, from every directory they are marked in, or the
one on the line, into one archive asked for, navigating to it as
\\[find-file] does: the directory of the other list beside this one offered
first. Its name says what kind it is and how it is compressed: .tar.gz or
.tgz with gzip, .tar.bz2, .tbz2 or .tbz with bzip2, .tar.xz or .txz with xz,
.tar.zst or .tzst with zstd, .tar not at all, all by tar; .zip a zip archive
\(Deflate), .7z a 7z one (LZMA), each by 7-Zip where it is installed, else
by bsdtar. A directory given, it is named after what it holds, .tar.gz.
With \\[universal-argument] first, a zip or 7z archive is locked with a
password, asked for twice, typed hidden, after the name (named after a
directory given, .zip): a zip one with AES-256, its names still seen; a 7z
one with its names locked too, which only 7-Zip makes. A password takes only
plain ASCII. Directories go in with all in them, links as links; inside,
each keeps its path below the deepest directory all of them are in. It is
done in the background, shut in the sandbox, the archive given its name only
once whole. One there already is replaced only when you say so, the old
going to the trash."
  (let* ((buffer (current-buffer))
         (paths (rimu-chosen-paths buffer))
         (here (rimu-list-directory buffer))
         (locked (and (prefix-argument) t)))
    (if (null paths)
        (refuse "~a" (rimu-nothing-words buffer "archive"))
        (let* ((name (format nil "~a~:[.tar.gz~;.zip~]"
                             (tuatara.io:native-file-name
                              (if (rest paths) (string-right-trim "/" (paths-common-directory paths)) (first paths)))
                             locked))
               (target (ask-list-question (read-native-path :end " ")
                         (rimu-question "Archive" paths :here here :after (if locked "with a password, as:" "as:"))
                         :initial (abbreviated-path (or (rimu-other-directory buffer) here))
                         :kind :any :writing t))
               (target (if (and target (eq :directory (tuatara.io:path-kind target)))
                           (tuatara.io:path-join target (if (member name '(".tar.gz" ".zip") :test #'string=)
                                                            (format nil "archive~a" name)
                                                            name))
                           target))
               (kind (and target (archive-kind-of-name target :made t))))
          (cond ((null target) (refuse "Nowhere given: nothing archived"))
                ((remote-name-p target) (refuse "rimu does not archive files on another machine: nothing archived"))
                ((null kind)
                 (refuse "Name the archive ~a: nothing archived" (archive-made-endings)))
                ((and locked (not (getf (rest kind) :made)))
                 (refuse "~a: nothing archived" (archive-password-refusal kind "")))
                ((some (lambda (path) (tuatara.io:path-within-p target path)) paths)
                 (refuse "~a would be inside what it holds: nothing archived" (abbreviated-path target)))
                (t (let ((replace (and (tuatara.io:path-stamp target :follow nil)
                                       (yes-or-no-p* (format nil "Replace ~a?" (tuatara.io:native-file-name target))
                                                     :details (list (format nil "~a is there already; the old one ~
                                                                                 goes to the trash."
                                                                            (abbreviated-path target)))))))
                     (cond ((and (tuatara.io:path-stamp target :follow nil) (not replace))
                            (refuse "Nothing archived: ~a is there already" (abbreviated-path target)))
                           ((not locked)
                            (rimu-start-operation :archive (mapcar (lambda (path) (cons path target)) paths) buffer
                                                  :replace replace))
                           (t (rimu-archive-locked paths target buffer replace))))))))))

(defun rimu-archive-locked (paths target list replace)
  "Ask for the password to lock the archive TARGET with, twice, typed hidden,
then pack PATHS, chosen in LIST, into it (RIMU-START-OPERATION), with
REPLACE the one there moved to the trash first. A password that cannot lock
it (ARCHIVE-PASSWORD-REFUSAL) is said, nothing begun, and wiped."
  (with-passwords-held (passwords)
    (let ((password (read-password (format nil "Password for ~a: " (tuatara.io:native-file-name target)) :confirm t)))
      (push (cons target password) passwords)
      (let ((refusal (archive-password-refusal (archive-kind-of-name target :made t) password)))
        (cond (refusal (refuse "~a: nothing archived" refusal))
              (t (rimu-start-operation :archive (mapcar (lambda (path) (cons path target)) paths) list
                                       :replace replace :passwords passwords)))))))

(define-command rimu-diff (:cursors :once)
  "Compare the two entries marked, from every directory they are marked in,
the one shown first taken as the old, and show the differences in a buffer
of their own, which \\`q' closes, as \\[diff-files] does: unified, the old's
lines taken out after -, the other's put in after +; two directories with
all in them. With one marked, or none, that one, or the one on the line, is
compared with another asked for, navigating to it as \\[find-file] does: the
directory of the other list beside this one offered first. diff does it in
the background, shut in the sandbox.

With a master marked in any rimu list (\\<rimu-mode>\\[rimu-mark-master]), each entry
marked, or the one on the line, is compared with it instead, the master taken
as the old, all in one buffer. More masters than one are refused. With
\\[universal-argument], masters are left out of it."
  (let* ((buffer (current-buffer))
         (masters (and (not (prefix-argument)) (rimu-masters-here)))
         (chosen (rimu-chosen-paths buffer))
         (paths (or (remove (first masters) chosen :test #'equal) chosen))
         (here (rimu-list-directory buffer)))
    (cond ((rest masters)
           (refuse "~:d masters are marked: leave one, or \\[universal-argument] ~
                    \\<rimu-mode>\\[rimu-diff] compares without them"
                   (length masters)))
          ((null paths) (refuse "~a" (rimu-nothing-words buffer "compare")))
          ;; the master alone is compared with another asked for
          ((and masters (not (equal paths masters))) (compare-paths (first masters) paths))
          ((rest (rest paths))
           (refuse "~d entries are marked: mark two to compare them, or one to compare with another" (length paths)))
          ((rest paths) (compare-paths (first paths) (second paths)))
          (t (let ((other (ask-list-question (read-native-path :end " ")
                            (rimu-question "Compare" paths :here here :after "with:")
                            :initial (abbreviated-path (or (rimu-other-directory buffer) here))
                            :kind :any)))
               (if other
                   (compare-paths (first paths) other)
                   (refuse "Nothing to compare with")))))))

(define-command rimu-archive-extract (:cursors :once)
  "Extract the archives marked, from every directory they are marked in, or
the one on the line, into a directory asked for, navigating to it as
\\[find-file] does, made when it is not there: for one archive, a directory of
its name beside it offered first. A tar archive, plain or compressed with
gzip, bzip2, xz or zstd, a zip, 7z, rar, ISO 9660 or cpio one, each told by
what it holds, whatever its name; a file of none of these kinds is refused,
said so, and an archive held inside another is left as it is. An archive
locked with a password asks for it once found so, typed hidden; a wrong one
is said and extracts nothing. Zip, 7z and rar archives are extracted by
7-Zip where it is installed, which opens them locked too; else by bsdtar,
which opens only zip ones locked. The files extracted are yours, their modes
as your umask has them and yours to change, move and delete, none setuid,
none written outside that directory whatever names and links an archive
holds, no named pipe or device made, no link made that leads out of that
directory or to evidence, and those of a name there already left as they are, each said
so. Extracting stops before the drive has less than
*archive-free-reserve* free, or room for too few more files. A tar archive
that ends without its end mark, as one cut short may, is said not to be done:
what came out of it stays, and files may be missing. tar, 7-Zip or bsdtar
does it in the background, shut in the sandbox."
  (let* ((buffer (current-buffer))
         (paths (or (rimu-chosen-paths buffer :files-only t)
                    (refuse "~a" (rimu-nothing-words buffer "extract" :files-only t
                                                    :none "No file here: mark archives, or put the cursor on one"))))
         (here (rimu-list-directory buffer))
         (offered (if (rest paths)
                      here
                      (tuatara.io:slash-ended (tuatara.io:path-join (tuatara.io:parent-path (first paths))
                                                                    (archive-stem (first paths))))))
         (target (ask-list-question (read-native-path :end " ")
                   (rimu-question "Extract" paths :here here :after "into:")
                   :initial (abbreviated-path offered) :writing t)))
    (cond ((null target) (refuse "Nowhere given: nothing extracted"))
          ((and (tuatara.io:path-kind target :follow nil) (not (eq :directory (tuatara.io:path-kind target))))
           (refuse "~a is no directory: nothing extracted" (abbreviated-path target)))
          (t (rimu-start-operation :extract (mapcar (lambda (path) (cons path (tuatara.io:slash-ended target))) paths)
                                   buffer)))))

(define-command rimu-rename (:cursors :once)
  "Rename the entry on the line, or the one marked, in its place, the new name
asked for, the old offered: a name only, no directory; a name there already is
refused. Buffers visiting it follow it. \\<rimu-mode>\\[rimu-edit-names]
renames many as text, \\[rimu-move] moves into another directory."
  (let* ((buffer (current-buffer))
         (paths (rimu-chosen-paths buffer)))
    (cond ((null paths) (refuse "~a" (rimu-nothing-words buffer "rename")))
          ((rest paths) (refuse "~d marked: \\<rimu-mode>\\[rimu-rename] renames one; \\[rimu-edit-names] renames ~
                                         many as text, \\[rimu-move] moves them"
                                (length paths)))
          (t
           (let* ((from (first paths))
                  (old (tuatara.io:native-file-name from))
                  (new (ask-list-question (read-string :end " ")
                         (rimu-question "Rename" paths :here (rimu-list-directory buffer) :after "to:")
                         :initial old))
                  (to (tuatara.io:path-join (tuatara.io:parent-path from) new)))
             (cond ((or (string= new "") (string= new old)) (refuse "Not renamed"))
                   ((not (tuatara.io:entry-name-p new :controls t))
                    (refuse "~a is no name: a name only, no directory nor control ~
                             character (\\<rimu-mode>\\[rimu-move] moves)"
                            (escape-controls new)))
                   ;; on another machine in the background, a name there already refused by the server
                   ((remote-name-p from)
                    (rimu-start-operation
                     :move (list (cons from to)) buffer
                     :then (lambda (operation)
                             ;; point follows the file, unless it was moved meanwhile
                             (when (and (rimu-operation-done-pairs operation)
                                        (equal (string-right-trim "/" from) (rimu-file-at-point buffer)))
                               (if (rimu-found-p buffer)
                                   (rimu-point-on-read buffer (rimu-name-here buffer to) :wait (not (keys-playing-p)))
                                   (rimu-point-on-made buffer to))))))
                   ((tuatara.io:path-stamp to :follow nil) (refuse "~a is there already" new))
                   (t (reporting-errors ("renaming ~a" from)
                        (rename-path-following from to :tell nil)
                        ;; a file marked in another directory is on no line here, and point stays
                        (let ((shown (if (rimu-found-p buffer)
                                         (rimu-found-renamed buffer from to)
                                         t)))
                          (rimu-put-mark buffer (rimu-path-mark-key from) nil)
                          (paths-changed (list from to))
                          (let ((name (and shown (rimu-name-here buffer to))))
                            (cond (name (rimu-point-on-read buffer name))
                                  ((keys-playing-p) (rimu-await-lists (list from to))))))
                        (message "Renamed to ~a" new)))))))))

(alexandria:define-constant +cannot-be-put-back+ '(("It cannot be put back." . :warning)) :test #'equal
  :documentation "What the details of a question before deleting for good say, a warning always in view.")

(defun rimu-delete-paths (paths buffer &key for-good)
  "Put PATHS, of the rimu list BUFFER, in the trash, or with FOR-GOOD delete
them, asking first; those that cannot go to the trash are deleted only after a
second, plain yes. Those on another machine, which keeps no trash, are
deleted for good after one plain yes that says so."
  (let ((here (and (live-buffer-p buffer) (rimu-list-directory buffer)))
        (remote (remove-if-not #'remote-name-p paths)))
    (when remote
      (when (ask-list-question (yes-or-no-p* :end " for good?")
              (rimu-question "Delete" remote
                             :here here :details '(("A server keeps no trash: nothing deleted there can be put back."
                                                    . :warning))))
        (rimu-start-operation :delete (mapcar #'list remote) buffer))
      (setf paths (remove-if #'remote-name-p paths))
      (unless paths (return-from rimu-delete-paths nil)))
    (cond ((or for-good (not *rimu-delete-to-trash*))
           (when (and (ask-list-question (yes-or-no-p* :end " for good?") (rimu-question "Delete" paths :here here))
                      (ask-list-question (yes-or-no-p* :end " for good?")
                        (rimu-question "Really delete" paths :here here :details +cannot-be-put-back+)))
             (rimu-start-operation :delete (mapcar #'list paths) buffer)))
          ((ask-list-question (y-or-n-p*) (rimu-question "Move" paths :here here :after "to the trash"))
           ;; whether a trash can be had is the same for every file of one directory
           (let ((trash-p (make-hash-table :test 'equal)) (to-trash '()) (no-trash '()))
             (dolist (path paths)
               (let ((directory (tuatara.io:parent-path path)))
                 (multiple-value-bind (known found) (gethash directory trash-p)
                   (if (if found known (setf (gethash directory trash-p)
                                             (and (ignoring-errors-reported ("finding a trash for ~a" path)
                                                    (tuatara.io:trash-for path))
                                                  t)))
                       (push path to-trash)
                       (push path no-trash)))))
             (setf to-trash (nreverse to-trash) no-trash (nreverse no-trash))
             (when to-trash
               (rimu-start-operation :trash (mapcar #'list to-trash) buffer))
             (when (and no-trash
                        (ask-list-question (yes-or-no-p* :end " for good?")
                          (rimu-question "Delete" no-trash
                                         :details (details-lines
                                                   (format nil "No trash can be made on ~:[its~;their~] drive."
                                                           (rest no-trash))
                                                   +cannot-be-put-back+))))
               (rimu-start-operation :delete (mapcar #'list no-trash) buffer)))))))

(defmethod delete-list-entries ((mode rimu-mode) list mark)
  "Move the entries marked for deletion (D), or the marked ones (>) or with
none marked the one on the line, to the trash the desktop's file managers use,
after asking, so that they can be put back; on another drive, that drive's
own trash; those marked in other directories too. \\<rimu-mode>\\[list-delete-marked] with
\\[universal-argument] deletes them for good, asked twice; *RIMU-DELETE-TO-TRASH* NIL
always does."
  (let* ((deletion (eq mark :deletion))
         (paths (rimu-chosen-paths list :mark (if deletion #\D #\>))))
    (cond (paths (rimu-delete-paths paths list :for-good (and (not deletion) (prefix-argument))))
          (deletion (refuse "~a" (rimu-nothing-words list "delete" :mark #\D
                                                     :none (substitute-command-keys
                                                            (concatenate
                                                             'string "Nothing marked for deletion "
                                                             "(\\<rimu-mode>\\[list-mark-for-deletion] marks one)")))))
          (t (refuse "~a" (rimu-nothing-words list "delete"))))))

(define-command rimu-make-directory (:cursors :once)
  "Make a directory, asked for, in this list's directory unless given
elsewhere, with those above it that are not there; the list shows it."
  (let* ((buffer (current-buffer))
         (here (rimu-list-directory buffer))
         (native (read-native-path "Make directory: " :initial (abbreviated-path here) :writing t))
         (path (and native (string-right-trim "/" native))))
    (cond ((or (null path) (string= (concatenate 'string path "/") here)) (refuse "No directory named"))
          ((remote-name-p path) (refuse "rimu does not make directories on another machine"))
          ((rimu-there-p path) (refuse "~a is there already" (abbreviated-path path)))
          (t (rimu-touch-or-make :new-directory (list path) buffer)))))

(defun rimu-there-p (path)
  "True when something is at PATH, a link that leads nowhere too, looked at on a
thread of its own (RIMU-LOOKED-UP)."
  (rimu-looked-up (lambda () (tuatara.io:path-stamp path :follow nil))
                  (format nil "Looking at ~a..." (abbreviated-path path))))

(defun rimu-touch-or-make (verb paths list)
  "Do VERB, :touch, :new-file or :new-directory, to PATHS for the rimu list LIST
\(RIMU-START-OPERATION), taken in before this returns when it is quick, as it is
but on a drive slow to answer; what could not be done then fails the command, so
that keys played from a recording stop there, and what would write in an
evidence directory signals its WRITING-REFUSED. Point goes to a new file in
LIST, unless it was moved meanwhile."
  (let* ((at (tuatara.buffer:buffer-point list))
         (pairs (mapcar #'list paths))
         (*rimu-operation-awaited* pairs)
         (operation (rimu-start-operation
                     verb pairs list
                     :then (lambda (operation)
                             (when (and (eq verb :new-file) (rimu-operation-done-pairs operation)
                                        (live-buffer-p list) (= at (tuatara.buffer:buffer-point list)))
                               (rimu-point-on-made list (first paths)))))))
    (take-in-soon operation *save-wait*)
    (unless (tuatara.runtime:job-running-p operation)
      (let ((refused (rimu-operation-refused operation)) (failed (rimu-operation-failed operation)))
        (cond (refused (error refused))
              (failed (refuse "Not ~(~a~): ~{~a~^; ~}" (rimu-verb-words verb :done) (reverse failed))))))))

;;; Names edited as text

(define-major-mode rimu-names-mode fundamental-mode
  "The names of a directory's entries as text, a line each, to rename them
by editing (\\<rimu-mode>\\[rimu-edit-names] in a list):
\\<rimu-names-mode>\\[rimu-names-finish] renames those whose line changed,
\\[rimu-names-cancel] leaves them as they are. Each line stands for its entry:
lines are not added, taken away or joined; an empty line leaves its entry's
name."
  :lighter "Rename" :interactive nil)

(defvar *rimu-names-keymap* (mode-keymap 'rimu-names-mode)
  "Keys of a list's names edited as text (rimu-names-mode's keymap).")

(defun rimu-name-editable-p (entry)
  "True when ENTRY's name can be edited as a line of text: it holds no control
or invisible character (ESCAPE-CONTROLS leaves it as it is) and is written as
its octets are."
  (let ((name (tuatara.io:listed-name entry)))
    (and (eq (escape-controls name) name)
         (equalp (tuatara.text:string-octets name) (tuatara.io:listed-octets entry)))))

(define-command rimu-edit-names (:cursors :once)
  "Edit the names of this list's entries as text, a line each, in its window,
with every key that edits text: \\<rimu-names-mode>\\[rimu-names-finish]
renames those whose line changed, \\[rimu-names-cancel] leaves them. Names may
be swapped; a name given twice, or one another file has, is refused. Each line
stays its own entry's: when a line is taken away, added or joined to another,
nothing is renamed. A name with a control or invisible character in it (a line
break, a tab) is left out, the header line saying how many, for
\\<rimu-mode>\\[rimu-rename] to rename. Buffers visiting a file renamed follow
it. Not in a list of files found, whose names are paths. While search filters
narrow the list, only the names it shows are edited."
  (let* ((list (current-buffer))
         (here (list-entry-at list (tuatara.buffer:buffer-point list)))
         (all (remove-if-not #'rimu-markable-p (list-shown-entries list)))
         (entries (remove-if-not #'rimu-name-editable-p all))
         (left-out (- (length all) (length entries))))
    (cond
      ((rimu-found-p list)
       (refuse "Names are edited in a directory's own list; \\<rimu-mode>\\[rimu-rename] renames the files found"))
      ((null all)
       (refuse "No names to edit here"))
      ((null entries)
       (refuse "No names to edit here: ~d with a control or invisible character in ~
                it (\\<rimu-mode>\\[rimu-rename] renames one)"
               left-out))
      (t
        (let ((buffer (tuatara.buffer:make-buffer
                       (tuatara.buffer:unique-buffer-name
                        (format nil "*Rename: ~a*"
                                (tuatara.io:native-file-name
                                 (string-right-trim "/" (rimu-list-directory list)))))
                       :text (format nil "~{~a~%~}" (mapcar #'tuatara.io:listed-name entries)))))
          (set-major-mode buffer 'rimu-names-mode)
          (setf (tuatara.buffer:buffer-local buffer 'rimu-names-list) list
                (tuatara.buffer:buffer-local buffer 'rimu-names-entries) (coerce entries 'vector)
                ;; each entry's line followed through the edits, to know it is still its own
                (tuatara.buffer:buffer-local buffer 'rimu-names-starts)
                (let ((version (tuatara.buffer:buffer-version buffer)))
                  (coerce (loop for line below (length entries)
                                collect (tuatara.text:make-anchor version
                                                                  (tuatara.buffer:buffer-goto-line buffer line)))
                          'vector))
                (buffer-given-directory buffer) (rimu-list-directory list)
                (tuatara.display:buffer-header-line buffer)
                (let ((text (substitute-command-keys
                             (format nil " Rename: \\<rimu-names-mode>\\[rimu-names-finish] renames the lines changed, ~
                                          \\[rimu-names-cancel] leaves them~[~:;; ~:*~d name~:p with a control or ~
                                          invisible character left out (\\<rimu-mode>\\[rimu-rename] renames one)~]"
                                     left-out))))
                  (lambda (window) (declare (ignore window)) text)))
          (let ((line (or (position here entries) 0)))
            (setf (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-goto-line buffer line)))
          (tuatara.buffer:buffer-mark-saved buffer)
          (show-buffer buffer))))))

(defun rimu-names-paired-p (buffer lines)
  "True when LINES, those of BUFFER, a list's names edited as text, are still
each its entry's: as many as the entries, each entry's line where its start
has been followed to, none taken away, added or joined to another."
  (let ((starts (tuatara.buffer:buffer-local buffer 'rimu-names-starts))
        (version (tuatara.buffer:buffer-version buffer)))
    (and (= (length lines) (length starts))
         (loop for anchor across starts
               for before = -1 then at
               for at = (tuatara.text:anchor-position anchor version)
               always (and (> at before) (= at (tuatara.buffer:buffer-line-start buffer at)))))))

(defun rimu-names-lines (buffer)
  "The lines of BUFFER, a list's names edited as text, the empty one after the last newline left out."
  (let ((lines (uiop:split-string (tuatara.buffer:buffer-string buffer) :separator '(#\Newline))))
    (if (and lines (string= "" (car (last lines)))) (butlast lines) lines)))

(defun rimu-names-back (buffer)
  "Leave BUFFER, a list's names edited as text, for its list: shown in its place, BUFFER killed."
  (let ((list (tuatara.buffer:buffer-local buffer 'rimu-names-list)))
    (when (live-buffer-p list) (show-buffer list))
    (tuatara.buffer:kill-buffer buffer)
    list))

(define-command rimu-names-cancel (:cursors :once)
  "Leave the names as they are, and go back to the list."
  (rimu-names-back (current-buffer))
  (message "No name changed"))

(defun rimu-names-refusal (directory names finals changes)
  "Why the files NAMES of DIRECTORY cannot be given the names FINALS, each
CHANGES, (OLD . NEW), one changed: a name given twice, one that is no name,
or one another file there has that is not renamed away; NIL when they can.
Time grows with the number of names alone."
  (let ((given (make-hash-table :test 'equal :size (max 16 (length finals))))
        (old (make-hash-table :test 'equal :size (max 16 (length names)))))
    (dolist (name names) (setf (gethash name old) t))
    (dolist (name finals)
      (when (gethash name given)
        (return-from rimu-names-refusal (format nil "~a is given twice" name)))
      (setf (gethash name given) t))
    (loop for (nil . new) in changes
          do (cond ((not (tuatara.io:entry-name-p new :controls t))
                    (return (format nil "~a is no name in this directory" (escape-controls new))))
                   ((and (not (gethash new old))
                         (tuatara.io:path-stamp (tuatara.io:path-join directory new) :follow nil))
                    (return (format nil "~a is there already" new)))))))

(defun rimu-rename-in-two-steps (directory changes)
  "Rename the files of DIRECTORY as CHANGES says, each (OLD . NEW), in two
steps, so that names can be swapped: each to a name of its own, then to its
new name. Returns the renames done, each (FROM . TO), full names, and the
words for each that failed in the second step, put back under its old name
when it could be. When one fails in the first step, or the job doing it is
asked to stop there, those gone before it are put back and nothing is renamed:
the third value says why. The second step runs to its end, whatever goes wrong
with one, memory running out too, so that a file is left under a name of the
first only when it could not be put back; both its names are then said."
  (let ((temporary (loop for nil in changes collect (tuatara.io:scratch-name directory "rename")))
        (done '()) (failed '()) (moved '()))
    (call-with-outside-names
     ;; what is remembered of a file is so at both its names
     (loop for (old . new) in changes
           for temp in temporary
           for from = (tuatara.io:path-join directory old)
           collect (cons from temp)
           collect (cons from (tuatara.io:path-join directory new)))
     (lambda ()
       (labels ((renamed (from to)
                  ;; NIL once FROM is TO, else what went wrong, which may have been after the rename itself
                  (handling-errors-reported ("renaming ~a" from)
                      (progn (call-keeping-untrusted from to
                                                     (lambda (naming)
                                                       (funcall naming from to)
                                                       (tuatara.io:rename-path from to)))
                             nil)
                    (serious-condition (condition)
                      (if (and (not (typep condition 'tuatara.io:file-system-error))
                               (tuatara.io:path-stamp to :follow nil :failure nil)
                               (null (tuatara.io:path-stamp from :follow nil :failure nil)))
                          nil
                          condition))))
                (left-words (temp old)
                  ;; puts TEMP back as OLD; the words for it when it could not be
                  (and (renamed temp (tuatara.io:path-join directory old))
                       (format nil "~a is left as ~a" old (tuatara.io:native-file-name temp))))
                (put-back (why)
                  (return-from rimu-rename-in-two-steps
                    (values '() '() (format nil "~a~@[; ~{~a~^; ~}~]"
                                            why (loop for (temp . old) in moved
                                                      for left = (left-words temp old)
                                                      when left collect left))))))
         (loop for (old . nil) in changes
               for temp in temporary
               do (when (car (tuatara.runtime:current-job-cancel)) (put-back "stopped"))
                  (let ((problem (renamed (tuatara.io:path-join directory old) temp)))
                    (when problem (put-back (format nil "~a: ~a" old problem))))
                  (push (cons temp old) moved))
         (loop for (old . new) in changes
               for temp in temporary
               for problem = (renamed temp (tuatara.io:path-join directory new))
               do (if problem
                      ;; its old name may be taken meanwhile by another's new one
                      (push (format nil "~a: ~a~@[; ~a~]" old problem (left-words temp old)) failed)
                      (push (cons (tuatara.io:path-join directory old) (tuatara.io:path-join directory new)) done)))))
     :origin-of (constantly nil))
    (values done (reverse failed) nil)))

(defun rimu-marks-renamed (list done)
  "Move the marks of the rimu LIST with the files renamed, DONE, each (FROM .
TO), full names."
  (let* ((marks (rimu-marks list))
         (moving (loop for (from . to) in done
                       for key = (rimu-path-mark-key from)
                       for mark = (gethash key marks)
                       do (rimu-put-mark list key nil)
                       when mark collect (cons (rimu-path-mark-key to) mark))))
    (loop for (key . mark) in moving do (rimu-put-mark list key mark))))

(define-record (rimu-names-job (:include tuatara.runtime:job)
                               (:constructor make-rimu-names-job (buffer edits directory names finals changes))
                               (:copier nil))
  "The files of DIRECTORY, listed in the rimu list BUFFER, renamed as their
names were edited as text in EDITS, a job (TUATARA.RUNTIME:JOB) of BUFFER,
so that what is typed in the list meanwhile waits for it: NAMES the names
they had, FINALS the names they are given, CHANGES each (OLD . NEW) of
those that change. Once over, DONE is the renames done, each (FROM . TO),
FAILED the words for each that failed, and WHY, when nothing was renamed,
the words saying why."
  (edits nil :documentation "The buffer of the names RIMU-NAMES-JOB renames as they were edited.")
  (directory nil :documentation "The directory of the files RIMU-NAMES-JOB renames.")
  (names nil :documentation "The names the files RIMU-NAMES-JOB renames had.")
  (finals nil :documentation "The names RIMU-NAMES-JOB gives the files, those not changed as they were.")
  (changes nil :documentation "The renames RIMU-NAMES-JOB is to make, each (OLD . NEW).")
  (done nil :documentation "The renames RIMU-NAMES-JOB made, each (FROM . TO), full names.")
  (failed nil :documentation "The words for each rename of RIMU-NAMES-JOB that failed.")
  (why nil :documentation "Why RIMU-NAMES-JOB renamed nothing, or NIL."))

(tuatara.runtime:define-job-words rimu-names-job
  :doing "Renaming"
  :description (format nil "Renaming ~d in ~a" (length (rimu-names-job-changes job))
                       (abbreviated-path (rimu-names-job-directory job)))
  :verb "rename"
  :left-words "no name changed"
  :at-exit :wait)

(defmethod tuatara.runtime:job-take-in ((job rimu-names-job))
  "Take in JOB, the names edited as text renamed: say why nothing was, the
names shown again as edited; else follow the files renamed, move their
marks, let the names go and say how many were renamed, one asked to stop too
late for it as any other."
  (let ((buffer (rimu-names-job-edits job))
        (list (tuatara.runtime:job-buffer job))
        (done (rimu-names-job-done job))
        (failed (rimu-names-job-failed job)))
    (cond ((rimu-names-job-why job)
           (when (live-buffer-p buffer) (show-buffer buffer))
           (message "Nothing renamed: ~a" (rimu-names-job-why job)))
          ;; ended before anything was renamed
          ((not (or done failed (eq (tuatara.runtime:job-status job) :done)))
           (message "Renaming in ~a: ~a" (abbreviated-path (rimu-names-job-directory job))
                    (tuatara.runtime:job-ending-words job)))
          (t
           (follow-moved-paths done)
           (rimu-forget-sizes (loop for (from . to) in done collect from collect to))
           (when (live-buffer-p list)
             (rimu-marks-renamed list done))
           (let ((list (if (live-buffer-p buffer) (rimu-names-back buffer) list)))
             (when (live-buffer-p list)
               (rimu-update list :reread t :wait nil
                                 :point-on (and done (rimu-name-here list (cdr (first done)))))))
           (message "Renamed ~d~@[; not renamed: ~{~a~^; ~}~]" (length done) failed)))))

(define-command rimu-names-finish (:cursors :once)
  "Rename the entries whose line changed, in the background, and go back to
the list: all or, when a line does not do, none, and why is said."
  (let* ((buffer (current-buffer))
         (list (tuatara.buffer:buffer-local buffer 'rimu-names-list))
         (entries (tuatara.buffer:buffer-local buffer 'rimu-names-entries))
         ;; the directory the names were taken from, wherever the list has gone since
         (directory (buffer-given-directory buffer))
         (lines (rimu-names-lines buffer)))
    (flet ((nothing-renamed (control &rest arguments)
             (refuse "Nothing renamed: ~?" control arguments)))
      (unless (rimu-names-paired-p buffer lines)
        (nothing-renamed (substitute-command-keys "a line was added, taken away or joined ~
                                                   (~d line~:p for ~d name~:p); ~
                                                   \\<rimu-names-mode>\\[rimu-names-cancel], then ~
                                                   \\<rimu-mode>\\[rimu-edit-names] starts again"
                                                  :for-format t)
                         (length lines) (length entries)))
      (let* ((names (map 'list #'tuatara.io:listed-name entries))
             (finals (loop for line in lines for name in names collect (if (string= line "") name line)))
             (changes (loop for old in names for new in finals unless (string= old new) collect (cons old new))))
        (when (null changes)
          (rimu-names-back buffer)
          (refuse "No name changed"))
        (handling-errors-reported ("renaming in ~a" directory)
            (progn (check-not-saving (mapcar (lambda (change) (tuatara.io:path-join directory (car change)))
                                             changes))
                   (unless (remote-name-p directory) (tuatara.io:ask-before-writing directory "rename in")))
          (error (e) (nothing-renamed "~a" e)))
        ;; back in the list while they are renamed, the names kept should nothing be renamed
        (when (live-buffer-p list) (show-buffer list))
        ;; what looks at the disk and renames, in the background
        (let ((job (make-rimu-names-job (if (live-buffer-p list) list buffer) buffer directory names finals changes)))
          (tuatara.runtime:start-job-thread
           job (lambda (job)
                 (let ((why (rimu-names-refusal directory names finals changes)))
                   (if why
                       (setf (rimu-names-job-why job) why)
                       (multiple-value-bind (done failed why) (rimu-rename-in-two-steps directory changes)
                         (setf (rimu-names-job-done job) done
                               (rimu-names-job-failed job) failed
                               (rimu-names-job-why job) why)))))
           :name "tuatara rename")
          (when (keys-playing-p)
            (finish-in-play job)
            (unless (= (length changes) (length (rimu-names-job-done job)))
              (refuse "~a" (editor-message *editor*)))
            (rimu-await-lists (loop for (from . to) in changes
                                    collect (tuatara.io:path-join directory from)
                                    collect (tuatara.io:path-join directory to)))))))))

;;; New files

(define-command rimu-touch (:cursors :once)
  "Touch a name asked for in this list's directory, as touch does: a name not
there is made a new, empty file, the list on it for \\<rimu-mode>\\[rimu-open] to
open it; a file or directory there has its times set to now (a link's own,
not those of where it leads). \\`RET' alone touches the marked entries, or the
one on the line. A name with a / or a control character in it is refused. On a
drive slow to answer it goes on in the background, as a copy does."
  (let* ((buffer (current-buffer))
         (here (rimu-list-directory buffer))
         (chosen (rimu-chosen-paths buffer))
         (name (multiple-value-bind (words details) (and chosen (rimu-question nil chosen))
                 (read-string "Touch: "
                              :details (details-lines (list (format nil "In ~a.~@[ RET alone touches ~a.~]"
                                                                    (abbreviated-path here) words))
                                                      details))))
         (path (tuatara.io:path-join here name)))
    (cond ((and (string= name "") chosen) (rimu-touch-or-make :touch chosen buffer))
          ((string= name "") (refuse "No file named"))
          ((not (tuatara.io:entry-name-p name :controls t))
           (refuse "~a is no name of a file in ~a" (escape-controls name) (abbreviated-path here)))
          (t (rimu-touch-or-make (if (rimu-there-p path) :touch :new-file) (list path) buffer)))))

(defun rimu-point-on-made (list path)
  "Have point of the rimu list LIST go to PATH, made just now, when it is in LIST's
directory, which is being read again for it (RIMU-POINT-ON-READ); a play of
recorded keys waits for that as it waits for the work (RIMU-FINISH-IN-PLAY). A
list of files found does not get new files."
  (let ((name (and (not (rimu-found-p list)) (rimu-name-here list path))))
    (when name (rimu-point-on-read list name :wait (not (keys-playing-p))))))

(defun rimu-show-made (list path)
  "Show PATH, made just now, in LIST when it is in LIST's directory, point on
it; the other lists of its directory read again."
  (rimu-refresh-lists (list path))
  (rimu-point-on-made list path)
  (when (keys-playing-p) (rimu-await-lists (list path)))
  (message "Made ~a; \\<rimu-mode>\\[rimu-open] opens it" (abbreviated-path path)))

(define-command rimu-make-formatted-file (:cursors :once)
  "Make a new file with a formatted name in this list's directory, asking
what new-file-formatted asks but the subdirectory (the title, the keywords,
the kind and the template), with the header of its kind, saved at once; the
list shows it, point on it."
  (let* ((list (current-buffer))
         (directory (rimu-list-directory list)))
    (multiple-value-bind (asked title keywords type template) (ask-formatted-file-answers :skip '(:subdirectory))
      (declare (ignore asked))
      (reporting-errors ("making a formatted file in ~a" directory)
        (let ((made (make-formatted-file directory title keywords (second type) :template template :write t)))
          (cond ((stringp made) (rimu-show-made list made))
                (made (message "~a is made when saved, encrypted: \\[save-buffer]"
                               (tuatara.buffer:buffer-name made)))
                ;; why was said
                (t (note-command-failed))))))))

(defun rimu-start-wiping (paths)
  "Wipe PATHS in the background (START-WIPING), waited for while recorded keys play
\(RIMU-FINISH-WIPING)."
  (let ((job (start-wiping paths)))
    (when (keys-playing-p) (rimu-finish-wiping job (current-buffer)))))

(defun rimu-finish-wiping (job buffer)
  "While recorded keys play, wait for JOB, wiping files for BUFFER, a list of files or
another, as RIMU-START-OPERATION waits: the play stops when not all were wiped, or point
is then on another file than the one to come, or than the one encrypted in its place."
  (let* ((paths (wipe-job-paths job))
         (next (rimu-file-to-come :delete (mapcar #'list paths) buffer))
         (*rimu-working-on* paths))
    (finish-in-play job)
    (unless (= (length paths) (length (wipe-job-wiped job)))
      (refuse "~a" (or (editor-message *editor*) "Not all of the files were wiped")))
    (rimu-await-file buffer next paths (wipe-job-made job))))

(define-command rimu-wipe-files (:cursors :once)
  "Wipe the files marked (or the one on the line) as \\[wipe-file] does, asked once: overwritten, then deleted."
  (let* ((buffer (current-buffer))
         (paths (or (rimu-chosen-paths buffer :files-only t)
                    (refuse "~a" (rimu-nothing-words buffer "wipe"
                                                     :files-only t
                                                     :none "No file here: mark files, or put the cursor on one")))))
    (when (multiple-value-call #'confirm-wipe paths
            (rimu-question nil paths :here (rimu-list-directory buffer)))
      (rimu-start-wiping paths))))

(defun install-rimu-operations ()
  "Bind the keys of the marks and operations of rimu's lists."
  (define-keys *rimu-keymap*
      '(("m" list-mark-entry) ("u" list-unmark-entry) ("U" list-unmark-all) ("t" list-toggle-marks)
        ("d" list-mark-for-deletion) ("x" list-execute) ("D" list-delete-marked)
        ("C" rimu-copy) ("R" rimu-rename) ("M" rimu-move) ("Y" rimu-symlink) ("L" rimu-hardlink)
        ("c" rimu-archive-create) ("Z" rimu-archive-extract) ("C-c e" rimu-archive-list)
        ("=" rimu-diff)
        ("+" rimu-make-directory) ("K" rimu-take-out-lines)
        ("a" rimu-touch) ("A" rimu-make-formatted-file) ("C-x C-q" rimu-edit-names)
        ("g t" trash-manager) ("g w" rimu-wipe-files)
        ("g m" rimu-mark-master) ("C-c *" rimu-mark-master)))
  (commands-for-mode 'rimu-mode "a rimu list (\\[rimu])"
                     'list-mark-entry 'list-mark-for-deletion 'list-unmark-entry 'list-unmark-all 'list-toggle-marks
                     'list-execute 'list-delete-marked 'rimu-mark-master 'rimu-edit-names 'rimu-take-out-lines)
  (define-keys *rimu-names-keymap* '(("C-c C-c" rimu-names-finish) ("C-c C-k" rimu-names-cancel)))
  (install-rimu-trash))
