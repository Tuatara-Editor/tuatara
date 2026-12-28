;;;; lisp/files/recent.lisp --- The files visited lately: find-recent-file.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The list of recent files lives in the state directory (state.lisp): each
;;;; visit puts the file first, written in the background with what the other
;;;; sessions put there, so that sessions side by side, in the terminal and in
;;;; the window, share one list.
;;;; A file visited safely is remembered as such and opened safely again; a
;;;; file visited both ways is in the list twice, once each way.

(in-package #:tuatara.defaults)

(define-setting *remember-recent-files* t
  "Whether a list of the files you visit is kept, the latest first, for
find-recent-file (\\[find-recent-file], \\<normal>\\[find-recent-file]) to
offer.
The list is the file recent-files in $XDG_STATE_HOME/tuatara/
(~/.local/state/tuatara/), readable by you alone.
- t: the list is kept.
- nil: nothing is added to it."
  :values boolean)

(define-setting *recent-files-limit* 25
  "How many files the list of recent files keeps.
Raise it to choose among more files; lower it for a shorter list.
- a whole number: the count, 25 as standard."
  :values (integer 0 *))

(define-setting *recent-files-auto-cleanup* t
  "Whether the files no longer there are taken out of the list of recent files
when the editor starts.
A file that cannot be looked at just then, on a drive not answering, is kept.
- t: they are taken out.
- nil: they are kept, shown as not found."
  :values boolean)

(defvar *recent-files-cleaned* nil
  "True once this session has cleaned the list of recent files.")

(defvar *recent-files-cleaner* nil
  "The thread looking for the recent files no longer there, while it runs.")

(defvar *recent-files-gone* nil
  "The paths the clean-up found no longer there, for the editor to take out:
:LOOKING while it looks, :FAILED when it could not.")

(defun parse-recent-file-line (line)
  "The entry of the list of recent files LINE writes, (PATH . SAFE): file,
or safe for a file visited safely, then its path (STATE-LINE-PATH); NIL for
a line that makes no sense."
  (let ((space (position #\Space line)))
    (when (and space (member (subseq line 0 space) '("file" "safe") :test #'string=))
      (let ((path (state-line-path line (1+ space))))
        (and (plusp (length path)) (cons path (string= "safe" line :end2 space)))))))

(defun recent-file-line (entry)
  "The line of the list of recent files for ENTRY, (PATH . SAFE)."
  (format nil "~:[file~;safe~] ~a" (cdr entry) (escape-path (car entry))))

(define-state-list *recent-files* "recent-files" 'parse-recent-file-line 'recent-file-line '*recent-files-limit*
  :header (format nil "# The files Tuatara visited lately, the latest first: file, or safe for one~%~
                       # opened safely, then its path (\\\\, \\n and \\r stand for \\, a newline and a return).~%")
  :path-of #'car
  :key #'identity
  :line-key (spaced-line-key 1 (lambda (word) (member word '("file" "safe") :test #'string=))))

(defun read-recent-files ()
  "The list of recent files: a list of (PATH . SAFE), the latest first, SAFE
true for a file visited safely, a file visited both ways there once each
way; empty when there is none (STATE-LIST-ENTRIES)."
  (state-list-entries *recent-files*))

(defun remember-file (path &key safe)
  "Put PATH first in the list of recent files, remembered as visited SAFE or
not, when *REMEMBER-RECENT-FILES* is true; visited the other way too, it stays
there that way as well. The list on disk is written in the background, with
what sessions side by side put there meanwhile (STATE-LIST-PUT). The copy of a
file read from another machine is not remembered (REMOTE-COPY-P)."
  (when *remember-recent-files*
    (let ((native (tuatara.io:native path)))
      (when (and native (not (remote-copy-p native)))
        (state-list-put *recent-files* (list (cons native (and safe t))))))))

(defun remember-buffer-file (buffer)
  "Put the file BUFFER visits first in the list of recent files, when there is
one on disk: after a visit, and after a save (a new file, or saving as). A
file on another machine is remembered by its name there."
  (let ((file (tuatara.buffer:buffer-file buffer)))
    (cond ((buffer-remote buffer) (remember-file (buffer-remote-name buffer) :safe (tuatara.io:safe-visit-p buffer)))
          ((and file (tuatara.io:path-stamp file :failure nil))
           (remember-file file :safe (tuatara.io:safe-visit-p buffer))))))

(defun start-recent-file-stamps (entries)
  "Start examining the files of ENTRIES, each a (PATH . SAFE) of the recent
files, on a thread of their own (START-GATHERING), so that a file on a drive
that does not answer holds nothing up: the GATHERING gives (PATH . STAMP)
for each, STAMP NIL for a file not found, or reached by a link in evidence,
which is not read. Those on another machine are not asked."
  (start-gathering "tuatara recent files examined"
                   (lambda (give cancel)
                     (loop for (path) in entries
                           until (car cancel)
                           unless (remote-name-p path)
                             do (funcall give (cons path (and (null (link-in-evidence path))
                                                           (tuatara.io:path-stamp path :failure nil))))))))

(defun take-recent-file-stamps (gathering stamps)
  "Keep in STAMPS what GATHERING (START-RECENT-FILE-STAMPS) has found since
last asked, by path; true when it found any."
  (let ((found (take-gathered gathering)))
    (loop for (path . stamp) in found
          do (setf (gethash path stamps) stamp))
    (and found t)))

(defun recent-file-fields (entry stamps now)
  "What is shown at the right of ENTRY, a (PATH . SAFE) of the recent files: as
for any file its permissions, size and when it last changed, or not found;
for a file on another machine, that it is there, the machine not asked; ...
while it is still being examined. STAMPS keeps what was found of each file
so far (TAKE-RECENT-FILE-STAMPS)."
  (let ((path (car entry)))
    (when (remote-name-p path)
      (return-from recent-file-fields (list (list "on another machine" :completion-annotation))))
    (multiple-value-bind (stamp known) (gethash path stamps)
      (cond ((not known) (list (list "..." :completion-annotation)))
            (stamp (stamp-fields stamp now))
            (t (list (list "not found" :completion-annotation)))))))

(define-command find-recent-file (:cursors :once)
  "Visit a file visited lately: the latest first, each with its permissions,
size and when it last changed beside it. A file opened safely is marked safe
and opened safely again; one opened both ways is there twice, so either way
can be chosen. The file of the current buffer is left out, so that
\\<minibuffer>\\[minibuffer-finish] alone goes back to the one before. With
*preview-files*, the file selected is shown meanwhile, opened safely."
  (let* ((current (let ((file (tuatara.buffer:buffer-file (current-buffer))))
                    (or (buffer-remote-name (current-buffer)) (and file (tuatara.io:native file)))))
         (entries (remove current (ignoring-errors-reported ("reading the recent files") (read-recent-files))
                          :key #'car :test #'equal)))
    (if (null entries)
        (message "No recent files")
        (let* ((stamps (make-hash-table :test 'equal))
               (gathering (start-recent-file-stamps entries))
               (now (get-universal-time))
               ;; a file opened safely says so right after its name
               (candidates (mapcar (lambda (entry)
                                     (make-candidate (abbreviated-path (car entry)) :value entry
                                                     :suffix (and (cdr entry) (list (list "safe" :completion-safe)))))
                                   entries))
               (chosen (unwind-protect
                            (call-with-window-preview
                             (lambda (candidate made)
                               (preview-file-buffer (car (candidate-value candidate)) made))
                             (lambda (show)
                               (completing-read "Open recent file: " candidates
                                                ;; the latest first, among those that match, not the best
                                                ;; match first: the two ways of one file stay in order
                                                :keep-order t
                                                :require-match t
                                                :annotate (lambda (candidate)
                                                            (recent-file-fields (candidate-value candidate)
                                                                                stamps now))
                                                ;; drawn again as the files are examined, the
                                                ;; candidates and the one selected staying as they are
                                                :source (lambda ()
                                                          (when (take-recent-file-stamps gathering stamps)
                                                            (incf tuatara.command:*display-generation*))
                                                          (values nil nil (length candidates)))
                                                :preview (and *preview-files* show))))
                         (stop-gathering gathering))))
          (when (consp chosen)
            (visit-path (car chosen) :safe (cdr chosen)))))))

(defun recent-files-renamed (pairs)
  "Have the list of recent files name the files renamed, or in a directory
renamed, by PAIRS, each (FROM . TO), where they are now, visited safely or not as
they were."
  (state-list-follow *recent-files* (moved-path-function pairs)))

(defun gone-recent-files (entries)
  "The paths of ENTRIES, (PATH . SAFE) of the list of recent files, that name
no file any more. One that cannot be looked at is not counted gone, nor one
reached by a link in evidence, which is not read, nor one on another machine,
which is not asked."
  (remove-duplicates (loop for (path) in entries
                           when (and (not (remote-name-p path))
                                     (null (link-in-evidence path))
                                     (ignoring-errors-reported ("examining ~a" path)
                                       (null (tuatara.io:path-stamp path))))
                             collect path)
                     :test #'string=))

(defun drop-recent-files (paths)
  "Take PATHS out of the list of recent files (STATE-LIST-DROP)."
  (state-list-drop *recent-files* paths))

(defun start-recent-files-cleanup (editor)
  "Once a session, when *RECENT-FILES-AUTO-CLEANUP* is true: look in the
background for the files of the list of recent files no longer there, which
the list then loses (RECENT-FILES-TICK), so that a drive not answering cannot
hold the editor up. How many went is said, and kept in *Messages*."
  (when (and *remember-recent-files* *recent-files-auto-cleanup* (not *recent-files-cleaned*))
    (setf *recent-files-cleaned* t)
    (let ((entries (ignoring-errors-reported ("reading the recent files") (read-recent-files))))
      (if (null entries)
          (say-recent-files-cleaned 0)
          (setf *recent-files-gone* :looking
                *recent-files-cleaner*
                (tuatara.runtime:make-guarded-thread
                 (lambda ()
                   (setf *recent-files-gone* (handling-errors-reported ("looking for recent files gone")
                                                 (gone-recent-files entries)
                                               (error () :failed)))
                   (wake-editor editor))
                 :name "tuatara recent files"))))))

(defun recent-files-tick (editor)
  "Tick function: once the clean-up has looked, take the files it found gone
out of the list of recent files; :WAITING while it looks, the clean-up waking
the editor when it has its answer (*TICK-FUNCTIONS*)."
  (declare (ignore editor))
  (cond ((null *recent-files-cleaner*) nil)
        ((eq *recent-files-gone* :looking) :waiting)
        (t (setf *recent-files-cleaner* nil)
           (let ((gone (shiftf *recent-files-gone* nil)))
             (if (eq gone :failed)
                 (message "Cleaning up the list of recent files...failed: the files could not be looked at")
                 (progn
                   (when gone (drop-recent-files gone))
                   (say-recent-files-cleaned (length gone)))))
           nil)))

(defun say-recent-files-cleaned (removed)
  "Say that the list of recent files lost REMOVED files no longer there: in
the echo area when there were any and it says nothing else, else only in
*Messages*, leaving the echo area to what is said there as the editor starts."
  (let ((words (format nil "Cleaning up the list of recent files...done (~d removed)" removed)))
    (if (and (plusp removed) (not (and *editor* (editor-message *editor*))))
        (message "~a" words)
        (log-message words))))

(defun install-recent-files ()
  "Remember the files visited, saved and renamed in the list of recent files, and take
those no longer there out of it as the editor starts (START-RECENT-FILES-CLEANUP,
once the init file has had its say)."
  (pushnew 'remember-buffer-file tuatara.buffer:*find-file-functions*)
  (pushnew 'remember-buffer-file *after-save-functions*)
  (pushnew 'recent-files-renamed *files-renamed-functions*)
  (pushnew 'recent-files-tick *tick-functions*))
