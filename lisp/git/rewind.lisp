;;;; lisp/git/rewind.lisp --- Going back through git's history: a file, or a directory, as each commit left it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; C-x G in a file
;;;; shows it as its latest commit left it, read only, in its own mode; p goes
;;;; a commit older, n newer, r to a commit chosen from its log, c shows the
;;;; commit, C-c w copies its hash. In rimu it does that for the directory, in
;;;; a rimu list of its own (lisp/git/rimu.lisp), and RET on a file goes on
;;;; through that file's history from there. C-x G again goes back
;;;; to the file or the directory as it is now. The mode line says Rewind and
;;;; the commit, lit up.

(in-package #:tuatara.git)

;;; Histories read

(defun git-file-history (text)
  "TEXT, what git log printed for a file with *GIT-COMMIT-FORMAT*,
--name-only and -z, as a vector of GIT-COMMITs, the latest first, each with
the file's name in it (PARSE-GIT-COMMITS)."
  (coerce (parse-git-commits text :names t) 'simple-vector))

(defun git-rewind-file-log (job top path &optional at)
  "On JOB's thread: the commits of PATH in the repository at TOP, the latest
first (GIT-FILE-HISTORY), followed back across renames, from the commit AT
or HEAD; one that deleted it left out."
  (git-file-history (git-job-output job top (append (list "log" "--follow" "--diff-filter=d" "--date=short"
                                                          "--name-only" "-z" *git-commit-format*)
                                                    (and at (list "--end-of-options" at))
                                                    (list "--" path)))))

(defun git-directory-history-page (job top path skip count &optional (from (git-head-hash job top)))
  "On JOB's thread: the commits of PATH, a directory (from TOP, . for TOP
itself), in the repository at TOP, the latest first, after the SKIP latest.
COUNT of them at most are given, as a vector of GIT-COMMITs, and, when there
are more, FROM, the hash they are counted from, as a second value. The next
page is to be read from that one, as a commit made meanwhile would shift them."
  (let ((revisions (coerce (parse-git-commits (git-job-output job top (list "log" "--date=short" *git-commit-format*
                                                                            (format nil "--skip=~d" skip)
                                                                            (format nil "-n~d" (1+ count))
                                                                            "--end-of-options" (or from "HEAD")
                                                                            "--" path))
                                              :path path)
                           'simple-vector)))
    (if (> (length revisions) count)
        (values (subseq revisions 0 count) from)
        (values revisions nil))))

(defun git-rewind-revision-octets (job top revision)
  "On JOB's thread: the file as REVISION, a GIT-COMMIT of its history, left
it, as octets, read from the repository at TOP; no more than
*GIT-SHOWN-LIMIT*."
  (git-blob-octets top (git-commit-hash revision) (git-commit-path revision) :job job :limit *git-shown-limit*))

;;; Buffers going back

(defvar *git-rewind-keymap* (make-keymap :name "git history, a commit at a time" :parent *made-text-keymap*)
  "The keys of a file or directory shown as a commit left it (\\[git-rewind]),
before the modal keys and a rimu list's: \\`p' a commit older, \\`n' newer, \\`r'
one chosen from its log, \\`c' the commit, \\`C-c w' copies its hash, \\`q'
closes.")

(defun git-rewind-buffer-p (buffer)
  "True when BUFFER goes through a file's or a directory's history (\\[git-rewind]),
its history read or still being read."
  (and (or (tuatara.buffer:buffer-local buffer 'git-rewind-revisions)
           (buffer-owned-keymap buffer 'git-rewind))
       t))

(defun git-rewind-words (buffer index)
  "What is said of the commit INDEX (0 the latest) of BUFFER's history: which
of how many, + after them while there are older ones to read, its short
hash, date, author and subject."
  (let ((revisions (tuatara.buffer:buffer-local buffer 'git-rewind-revisions)))
    (let ((revision (svref revisions index)))
      (format nil
              "~:d of ~:d~:[~;+~]: ~a ~a ~a: ~a"
              (1+ index)
              (length revisions)
              (tuatara.buffer:buffer-local buffer 'git-rewind-more)
              (git-commit-short revision)
              (git-commit-date revision)
              (escape-controls (git-commit-author revision)) (escape-controls (git-commit-subject revision))))))

(defun git-rewind-buffer (top name mode &key safe (show #'show-buffer))
  "Show at once with SHOW, a function of the buffer (in the current window by
default), a new buffer NAME (one by that name before is killed) in MODE for a
history in the repository at TOP, saying it is being read, read only, its keys
*GIT-REWIND-KEYMAP*'s; one opened safely with SAFE. Returns it."
  (let ((buffer (fresh-made-buffer name mode (format nil "Reading the history...~%"))))
    (git-set-top buffer top)
    (setf (buffer-owned-keymap buffer 'git-rewind) *git-rewind-keymap*)
    (when safe (setf (tuatara.io:safe-visit-p buffer) t))
    (funcall show buffer)
    buffer))

;;; A file

(defun git-rewind-file (top path &key (line 0) at list safe (show #'show-buffer))
  "Go through the history of PATH (from TOP) in the repository at TOP, in a
buffer of its own shown at once, in the mode of the file (plain text for a
file that opens safely, MODE-FOR-SHOWN-TEXT): the file as its latest commit
left it, or with AT, a commit, as it was then; point at the start of LINE (0
the first). LIST is the directory's history it was opened from, if any. With
SAFE it is opened safely, as plain text; SHOW, a function of the buffer, shows
it, in the current window by default."
  (let ((buffer (git-rewind-buffer top (format nil "*git rewind: ~a*" (tuatara.io:native-file-name path))
                                   (if safe
                                       'fundamental-mode
                                       (mode-for-shown-text
                                        (sb-ext:parse-native-namestring (concatenate 'string top path))
                                        (tuatara.text:string-octets "")))
                                   :safe safe :show show)))
    (setf (tuatara.buffer:buffer-local buffer 'git-rewind-path) path
          (tuatara.buffer:buffer-local buffer 'git-rewind-list) list)
    (start-git-job "Reading the file's history"
                   (lambda (job)
                     ;; from a directory's commit: the file followed back from there, and the
                     ;; commits after it that kept its name (following from HEAD a name
                     ;; gone there follows another file)
                     (let* ((newer (and at (git-file-history
                                            (git-job-output job top (list "log" "--diff-filter=d" "--date=short"
                                                                          "--name-only" "-z" *git-commit-format*
                                                                          "--end-of-options"
                                                                          (format nil "~a..HEAD" at)
                                                                          "--" path)))))
                            (revisions (concatenate 'simple-vector newer (git-rewind-file-log job top path at)))
                            ;; renamed in what is staged: its history is that of the name HEAD has
                            (revisions (or (and (zerop (length revisions)) (null at)
                                                (let ((before (git-staged-rename-source job top path)))
                                                  (and before (git-rewind-file-log job top before))))
                                           revisions))
                            (index (min (length newer) (max 0 (1- (length revisions))))))
                       (values revisions index
                               (and (plusp (length revisions))
                                    (git-rewind-revision-octets job top (svref revisions index)))
                               (git-rewind-candidates revisions))))
                   (lambda (revisions index octets candidates)
                     (setf (tuatara.buffer:buffer-local buffer 'git-rewind-candidates) candidates)
                     (cond ((zerop (length revisions))
                            (git-rewind-given-up buffer (format nil "~a has no history in git" path)))
                           ((tuatara.io:binary-head-p octets)
                            (git-rewind-given-up buffer (format nil "~a is not text: ~a lists its commits"
                                                                path
                                                                (substitute-command-keys "\\[git-log-file]"))))
                           (t (git-rewind-file-begin buffer (concatenate 'string top path) revisions index octets
                                                     line))))
                   ;; a history that could not be read, or a job stopped, shows nothing: the buffer goes
                   :after (lambda ()
                            (when (and (live-buffer-p buffer)
                                       (null (tuatara.buffer:buffer-local buffer 'git-rewind-revisions)))
                              (git-rewind-given-up buffer nil)))
                   :quiet t :buffer buffer)))

(defun git-rewind-given-up (buffer words)
  "End BUFFER, a file's history that has nothing to show, the window going
back to what it showed before, and say WORDS, when given."
  (tuatara.buffer:kill-buffer buffer)
  (when words (message "~a" words)))

(defun git-staged-rename-source (job top path)
  "On JOB's thread: the name the file PATH (from TOP) has in HEAD of the
repository at TOP when it is renamed in what is staged; NIL when it is not."
  (let ((fields (uiop:split-string (git-job-try job top (list "diff" "--cached" "-M" "--name-status" "-z" "HEAD"))
                                   :separator (list (code-char 0)))))
    (loop while fields
          do (let ((status (pop fields)))
               (if (and (plusp (length status)) (member (char status 0) '(#\R #\C)))
                   (let ((from (pop fields)) (to (pop fields)))
                     (when (and (char= (char status 0) #\R) (equal to path))
                       (return from)))
                   (pop fields))))))

(defun git-rewind-file-begin (buffer path revisions index octets line)
  "Show in BUFFER, opened by GIT-REWIND-FILE, the file at PATH as the commit
INDEX of REVISIONS (GIT-REWIND-FILE-LOG) left it, OCTETS, point at the start
of LINE (0 the first, the last there is when it has fewer); a file whose name
gives no mode takes the one its first line gives (#!/bin/sh), unless it opens
safely (MODE-FOR-SHOWN-TEXT) or BUFFER was asked for so."
  (setf (tuatara.buffer:buffer-local buffer 'git-rewind-revisions) revisions
        (tuatara.buffer:buffer-local buffer 'git-rewind-at) index
        (tuatara.buffer:buffer-local buffer 'git-rewind-wanted) index)
  (when (and (eq (type-of (buffer-major-mode buffer)) 'fundamental-mode) (not (tuatara.io:safe-visit-p buffer)))
    (let ((mode (mode-for-shown-text (sb-ext:parse-native-namestring path) octets)))
      (unless (eq mode 'fundamental-mode)
        (set-major-mode buffer mode))))
  (show-list-text buffer (tuatara.text:octets->rope (coerce octets 'tuatara.text:octets)) nil nil :point line)
  (message "~a" (git-rewind-words buffer index)))

;;; Going through it

(defun git-rewind-show (buffer index)
  "Show in BUFFER, a file's or a directory's history, what its commit INDEX (0
the latest) left, read in the background, point kept on its line; when a
later move asked for another before it came, that one is shown instead."
  (if (rimu-source buffer)
      (rimu-rewind-show buffer index)
      (let ((top (git-here buffer))
            (revision (svref (tuatara.buffer:buffer-local buffer 'git-rewind-revisions) index)))
        (setf (tuatara.buffer:buffer-local buffer 'git-rewind-wanted) index)
        (start-git-job "Reading a revision"
                       (lambda (job)
                         (tuatara.text:octets->rope (coerce (git-rewind-revision-octets job top revision)
                                                            'tuatara.text:octets)))
                       (lambda (rope)
                         (when (eql index (tuatara.buffer:buffer-local buffer 'git-rewind-wanted))
                           (show-list-text buffer rope nil nil)
                           (setf (tuatara.buffer:buffer-local buffer 'git-rewind-at) index)
                           (message "~a" (git-rewind-words buffer index))))
                       :quiet t :buffer buffer))))

(defun git-rewind-commit-shown (buffer)
  "The commit BUFFER's history shows (GIT-REWIND-SHOWN); NIL, said so, while
the history is still being read and none is shown yet."
  (or (git-rewind-shown buffer)
      (progn (message "No commit shown yet: it is being read")
             nil)))

(defun git-rewind-move (by)
  "Show the current history BY commits older (newer for a negative BY), said
so at its ends; past the oldest commit of a directory's history read so far,
the next *GIT-LOG-LENGTH* are read (GIT-REWIND-READ-MORE)."
  (let ((buffer (current-buffer)))
    (when (git-rewind-commit-shown buffer)
      (let ((revisions (tuatara.buffer:buffer-local buffer 'git-rewind-revisions))
            (index (+ (tuatara.buffer:buffer-local buffer 'git-rewind-wanted) by))
            (what (if (rimu-source buffer) "directory" "file")))
        (cond ((< index 0) (message "This is the latest commit of the ~a" what))
              ((< index (length revisions)) (git-rewind-show buffer index))
              ((tuatara.buffer:buffer-local buffer 'git-rewind-more) (git-rewind-read-more buffer index))
              (t (message "This is the first commit of the ~a" what)))))))

(defun git-rewind-read-more (buffer index)
  "Read in the background the next *GIT-LOG-LENGTH* commits of BUFFER's
history, a directory's not read to its end, and show the commit INDEX (0 the
latest) once they are read, or say the first is shown when there is none
so old. Asked again while they are read, nothing more is done."
  (unless (tuatara.buffer:buffer-local buffer 'git-rewind-reading-more)
    (let ((top (git-here buffer))
          (more (tuatara.buffer:buffer-local buffer 'git-rewind-more))
          (skip (length (tuatara.buffer:buffer-local buffer 'git-rewind-revisions)))
          (count *git-log-length*))
      (setf (tuatara.buffer:buffer-local buffer 'git-rewind-reading-more) t)
      (message "Reading older commits...")
      (start-git-job "Reading older commits"
                     (lambda (job)
                       (destructuring-bind (path . from) more
                         (multiple-value-bind (revisions older-p)
                             (git-directory-history-page job top path skip count from)
                           (values revisions older-p (git-rewind-candidates revisions skip)))))
                     (lambda (revisions older-p candidates)
                       (let ((all (concatenate 'simple-vector
                                               (tuatara.buffer:buffer-local buffer 'git-rewind-revisions) revisions)))
                         (setf (tuatara.buffer:buffer-local buffer 'git-rewind-revisions) all
                               (tuatara.buffer:buffer-local buffer 'git-rewind-candidates)
                               (append (tuatara.buffer:buffer-local buffer 'git-rewind-candidates) candidates)
                               (tuatara.buffer:buffer-local buffer 'git-rewind-more) (and older-p more))
                         (if (< index (length all))
                             (git-rewind-show buffer index)
                             (message "This is the first commit of the directory"))))
                     :after (lambda () (setf (tuatara.buffer:buffer-local buffer 'git-rewind-reading-more) nil))
                     :quiet t :buffer buffer))))

(define-command git-rewind-older (:cursors :once)
  "Show the file or directory of this history as the commit before left it."
  (git-rewind-move 1))

(define-command git-rewind-newer (:cursors :once)
  "Show the file or directory of this history as the commit after left it."
  (git-rewind-move -1))

(defun git-rewind-candidates (revisions &optional (start 0))
  "The candidates of \\[git-rewind-to] for REVISIONS, a history's commits:
each one's short hash, date, author and subject, its place in the history
taken, the first of REVISIONS at START. Made with the history, on the thread
reading it."
  (loop for revision across revisions
        for i from start
        collect (make-candidate (format nil "~a ~a ~a: ~a" (git-commit-short revision) (git-commit-date revision)
                                        (escape-controls (git-commit-author revision))
                                        (escape-controls (git-commit-subject revision)))
                                :value i)))

(define-command git-rewind-to (:cursors :once)
  "Show the file or directory of this history as a commit chosen from its log
left it, the latest first, by its hash, date, author or subject: of a
directory's, from the commits read so far (\\[git-rewind-older] past the oldest
reads more)."
  (when (git-rewind-commit-shown (current-buffer))
    (let ((index (completing-read-value
                  "Rewind to: "
                  (or (tuatara.buffer:buffer-local (current-buffer) 'git-rewind-candidates)
                      (git-rewind-candidates (tuatara.buffer:buffer-local (current-buffer) 'git-rewind-revisions)))
                  :require-match t :keep-order t)))
      (when (integerp index) (git-rewind-show (current-buffer) index)))))

(define-command git-rewind-show-commit (:cursors :once)
  "Show the commit that left the file or directory of this history as it is
shown: what it says and its changes."
  (let ((revision (git-rewind-commit-shown (current-buffer))))
    (when revision
      (git-show-commit (git-here) (git-commit-hash revision)))))

(define-command git-rewind-copy-hash (:cursors :once)
  "Copy the short hash of the commit that left the file or directory of this
history as it is shown."
  (let ((revision (git-rewind-commit-shown (current-buffer))))
    (when revision
      (kill-text (git-commit-short revision) :append nil)
      (message "Copied ~a" (git-commit-short revision)))))

(commands-for-mode 'git-rewind-buffer-p "a file's or directory's history (\\[git-rewind])"
                   'git-rewind-older 'git-rewind-newer 'git-rewind-to 'git-rewind-show-commit 'git-rewind-copy-hash)

;;; Back to now

(defun git-rewind-leave (buffer)
  "End the history BUFFER shows, and a directory's it was opened from: show the
file as it is now on the same line, safely when the history was opened so, or
the directory now in rimu (RIMU-REWIND-LEAVE); a file gone now, the nearest
directory above it that is there, said so."
  (if (rimu-source buffer)
      (rimu-rewind-leave buffer)
      (let* ((top (git-here buffer))
             (path (concatenate 'string top (tuatara.buffer:buffer-local buffer 'git-rewind-path)))
             (line (tuatara.buffer:buffer-line-number buffer (tuatara.buffer:buffer-point buffer)))
             (list (tuatara.buffer:buffer-local buffer 'git-rewind-list))
             (safe (tuatara.io:safe-visit-p buffer)))
        (tuatara.buffer:kill-buffer buffer)
        (if (eq :regular (tuatara.io:path-kind path))
            (progn
              (when (and list (live-buffer-p list))
                (tuatara.buffer:kill-buffer list))
              (let ((file (visit-path path :safe safe)))
                (when file
                  (goto-shown file (tuatara.buffer:buffer-goto-line
                                    file (min line (max 0 (1- (tuatara.buffer:buffer-line-count file)))))))))
            (progn
              (if (and list (live-buffer-p list))
                  (rimu-rewind-leave list)
                  (rimu-show-nearest (tuatara.io:parent-path path)))
              (message "~a is not there now" (tuatara.io:native-file-name path)))))))

;;; The command

(define-command git-rewind (:cursors :once)
  "Go back through git's history a commit at a time, and come back. In a file,
or on a file's line of a status, the file is shown as its latest commit left
it, in a buffer of its own in its mode, read only, on the line you were on. In
a list of a directory (\\[rimu]), the directory is listed as its latest commit
left it, as rimu lists it, in a list of its own. \\<rimu-mode>\\[rimu-open] on
a directory lists it as that commit left it. On a file it goes through the file's
history from that commit (\\[quit-window] comes back to the directory).
\\[rimu-up] goes up. The preview shows the files as they were then, and what
changes files or reads them as they are now is refused there. In either,
\\<*git-rewind-keymap*>\\[git-rewind-older] shows a commit older,
\\[git-rewind-newer] a commit newer, \\[git-rewind-to] one chosen from its log;
\\[git-rewind-show-commit] shows the commit, \\[git-rewind-copy-hash] copies
its hash, and the mode line says which it is, Rewind and its hash lit up. Run
again there, it goes back to the file or directory as it is now, on the same line
or entry. A file is followed back across renames; changes not committed are not
in it, nor is a file that is not text shown. From a file opened safely, both
ways open safely."
  (let ((buffer (current-buffer)))
    (cond ((or (rimu-source buffer) (tuatara.buffer:buffer-local buffer 'git-rewind-path))
           (git-rewind-leave buffer))
          ((rimu-list-p buffer)
           (with-git-repository (top)
             (let ((directory (tuatara.io:native (rimu-list-directory buffer))))
               (if (tuatara.io:path-within-p directory top)
                   (rimu-rewind buffer top)
                   (message "~a is not in the repository at ~a" (abbreviated-path directory) (abbreviated-path top))))))
          (t
           (with-git-file (top path :missing "No file here to rewind")
             (if (or (uiop:string-suffix-p path "/")
                     (eq :directory (tuatara.io:path-kind (concatenate 'string top path))))
                 (message "~a is a directory: rewind a file in it, or the directory from its list (\\[rimu])"
                          path)
                 (git-rewind-file top path :safe (tuatara.io:safe-visit-p buffer)
                                  :line (if (tuatara.buffer:buffer-file buffer)
                                            (tuatara.buffer:buffer-line-number buffer
                                                                               (tuatara.buffer:buffer-point buffer))
                                            0))))))))

(defun git-rewind-shown (buffer)
  "The commit BUFFER's history shows, a GIT-COMMIT, and as a second value
which it is (0 the latest) of how many read, a third, and as a fourth true
while older ones are still to be read; NIL when BUFFER shows none."
  (let ((revisions (tuatara.buffer:buffer-local buffer 'git-rewind-revisions)))
    (let ((at (tuatara.buffer:buffer-local buffer 'git-rewind-at)))
      (when (and revisions at)
        (values (svref revisions at) at (length revisions)
                (and (tuatara.buffer:buffer-local buffer 'git-rewind-more) t))))))

(defun git-rewind-mode-line (editor buffer)
  "What the mode line of a history adds first: Rewind and the short hash of
the commit shown, lit up in the warning colour (:mode-line-rewind)."
  (declare (ignore editor))
  (let ((revision (git-rewind-shown buffer)))
    (and revision (list (format nil " Rewind ~a " (git-commit-short revision)) :mode-line-rewind))))

(defun git-rewind-mode-line-place (editor buffer)
  "What the mode line of a history adds after GIT-REWIND-MODE-LINE: the date
of the commit shown, and which of how many it is, + after them while there
are older ones to read."
  (declare (ignore editor))
  (multiple-value-bind (revision at count more) (git-rewind-shown buffer)
    (and revision (format nil "~a ~:d/~:d~:[~;+~]" (git-commit-date revision) (1+ at) count more))))

(defun install-git-rewind ()
  "Bind \\`C-x G' to \\[git-rewind], beside \\`C-x g' for the status, and the keys of a
history; let the mode line say the commit shown."
  (define-key *global-keymap* "C-x G" 'git-rewind)
  (define-keys *git-rewind-keymap* '(("p" git-rewind-older) ("n" git-rewind-newer) ("r" git-rewind-to)
                                     ("c" git-rewind-show-commit) ("C-c w" git-rewind-copy-hash)))
  ;; pushed in turn to the front: Rewind and the hash first, the date and place after
  (pushnew 'git-rewind-mode-line-place *mode-line-functions*)
  (pushnew 'git-rewind-mode-line *mode-line-functions*))
