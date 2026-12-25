;;;; lisp/git/commits.lisp --- Commits: written, amended, reworded, extended, fixed up, squashed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; In a status c opens the commit menu: c writes a commit
;;;; of what is staged in a buffer of its own (C-c C-c commits, C-c C-k gives
;;;; it up), a amends the last commit with what is staged and its message
;;;; written again, w rewords it alone, e extends it with what is staged as it
;;;; is, f and s make a commit fixing up or squashed into one asked for, for a
;;;; rebase to fold in later. Its switches go to git commit: -a every change of
;;;; a file git tracks, -e an empty commit, -s a Signed-off-by line, -n no
;;;; hooks, -R you as its author again, =A another author.

(in-package #:tuatara.git)

(defun parse-git-name-status (text)
  "TEXT, what git diff --name-status -z --no-renames printed, as a list of
\(PATH KIND), KIND as GIT-CHANGE-WORD says it. A name may hold a newline."
  (loop for (code path) on (uiop:split-string text :separator (list (code-char 0))) by #'cddr
        when (and path (plusp (length code)))
          collect (list path (git-change-word (char code 0)))))

(defun git-staged-files (job top)
  "On JOB's thread: the files staged at TOP, each (PATH KIND), as git diff --cached --name-status lists them."
  (parse-git-name-status (git-job-output job top (list "diff" "--cached" "--name-status" "--no-renames" "-z"))))

(defun git-last-message (job top)
  "On JOB's thread: the message of the last commit at TOP, or NIL when there is none."
  (multiple-value-bind (text ok) (git-job-try job top (list "log" "-1" "--format=%B"))
    (and ok (string-right-trim '(#\Newline) text))))

(defun git-merge-message (job top &optional (directory (git-directory job top)))
  "On JOB's thread: the message git has made ready for a merge, or a
cherry-pick or revert, stopped half way at TOP, its comments, the lines
beginning with git's comment character (GIT-COMMENT-STRING), left out; NIL
when there is none, or it is no plain file of a message's size. DIRECTORY
is git's own directory of TOP, asked of git when not given (GIT-DIRECTORY)."
  (let ((file (concatenate 'string directory "MERGE_MSG")))
    ;; a file of its own, never a link, a pipe or a device, and of a message's size
    (when (eq (tuatara.io:path-kind file :follow nil) :regular)
      (let ((text (tuatara.io:file-text file :limit (* 1024 1024) :too-large (constantly nil) :missing nil)))
        (when text
          (git-uncommented-lines (string-right-trim '(#\Newline) text) (git-comment-string job top)))))))

(defparameter *git-commit-comments-line* "# Write the message above; this line and those below are left out."
  "The line a commit's message buffer has after the message, before what it
says of the commit: it and all after it are left out of the message.")

(defun git-commit-text (message staged doing)
  "The text a commit's message is written in: MESSAGE (empty for a new one),
then *GIT-COMMIT-COMMENTS-LINE* and comments saying how it is committed,
that DOING it (Committing what is staged) is what
\\<git-commit-mode>\\[git-commit-finish] does, and the files STAGED, each (PATH
KIND); none listed when STAGED is :NONE, as for a note."
  (format nil "~a~%~%~a~%# ~a: ~a. ~a gives it up.~%~
               ~:[#~%~:[# Nothing staged.~%~;# Staged:~%~:*~{#   ~{~10a ~a~}~%~}~]~;~]"
          message *git-commit-comments-line*
          (substitute-command-keys "\\<git-commit-mode>\\[git-commit-finish]") doing
          (substitute-command-keys "\\<git-commit-mode>\\[git-commit-cancel]") (eq staged :none)
          (and (listp staged) (mapcar (lambda (f) (list (second f) (escape-controls (first f)))) staged))))

(defun git-commit-message (text)
  "The message TEXT, a commit's message buffer's (GIT-COMMIT-TEXT), holds:
all before its last *GIT-COMMIT-COMMENTS-LINE*, every other line kept, one
beginning with # too; all of it when it has none."
  (let ((at (search (format nil "~%~a" *git-commit-comments-line*) text :from-end t)))
    (if at (subseq text 0 at) text)))

(defun git-write-commit (top message staged doing arguments amended)
  "Show a buffer to write the message of a commit of the repository at TOP
in, MESSAGE written in it to begin with, the files STAGED listed, DOING said
of C-c C-c; the commit then takes ARGUMENTS too, and is made only while HEAD
is at the commit AMENDED, a hash, when that is not NIL. A message begun
already for the repository is shown as it is, with the arguments it was begun
with."
  (let ((buffer (git-buffer-of top 'git-commit-mode)))
    (if buffer
        (progn (message "A commit's message is begun already: ~a"
                        (substitute-command-keys
                         "\\<git-commit-mode>\\[git-commit-finish] commits it, \\[git-commit-cancel] gives it up"))
               (pop-to-buffer buffer :other t))
        (git-edit-buffer "*git commit: ~a*" top 'git-commit-mode (git-commit-text message staged doing) 0
                         'git-commit-arguments arguments 'git-amended amended))))

(defun git-begin-commit (top doing arguments &key amend)
  "Begin writing a commit of the repository at TOP, DOING said of C-c C-c, with
ARGUMENTS for git commit. The files staged are read in the background. With
AMEND the last commit's message is written in the buffer to begin with, else the
one git made ready for a merge stopped half way. A new commit with nothing
staged, and nothing in ARGUMENTS that commits without it, is refused, but
one concluding a merge, a cherry-pick or a revert stopped half way, which
git makes all the same."
  (git-ask "Reading what is staged" top
           (lambda (job top)
             (let ((directory (git-directory job top))
                   ;; before its message, so that a commit made in between is found out
                   (amended (and amend (git-head-hash job top))))
               (values (git-staged-files job top)
                       (if amend (git-last-message job top) (git-merge-message job top directory))
                       (git-operation directory)
                       amended)))
           (lambda (staged last doing-now amended)
             (cond ((and amend (null last)) (message "No commit yet to amend"))
                   ((and (not amend) (null staged)
                         (not (member doing-now '(:merge :cherry-pick :revert)))
                         (notany (lambda (a) (member a '("--all" "--allow-empty") :test #'string=)) arguments))
                    (message "Nothing staged: \\<git-status-mode>\\[git-stage] stages a file, ~
                              -a in the commit menu commits every change"))
                   (t (git-write-commit top (or last "") staged doing arguments amended))))))

(define-command git-commit (:cursors :once)
  "Write a commit of what is staged: its message in a buffer of its own, what
is staged listed under it as comments; \\<git-commit-mode>\\[git-commit-finish]
commits it, \\[git-commit-cancel] gives it up. The commit menu's switches go
with it."
  (with-git-repository (top switches)
    (git-begin-commit top "commit what is staged" switches)))

(define-command git-commit-amend (:cursors :once)
  "Amend the last commit: what is staged goes into it, and its message,
written in a buffer to begin with, is written again; \\<git-commit-mode>\\[git-commit-finish] amends it."
  (with-git-repository (top switches)
    (git-begin-commit top
                      "amend the last commit with this message and what is staged"
                      (cons "--amend" switches)
                      :amend t)))

(define-command git-commit-reword (:cursors :once)
  "Reword the last commit: its message, written in a buffer to begin with, is
written again, nothing staged going into it; \\<git-commit-mode>\\[git-commit-finish] rewords it."
  (with-git-repository (top switches)
    (git-begin-commit top
                      "reword the last commit, nothing staged going into it"
                      (list* "--amend" "--only" switches)
                      :amend t)))

(define-command git-commit-extend (:cursors :once)
  "Extend the last commit with what is staged, its message as it is."
  (with-git-repository (top switches)
    (git-run "Extending the last commit" top (list* "commit" "--amend" "--no-edit" switches)
             "Extended the last commit")))

(define-command git-commit-fixup (:cursors :once)
  "Make a commit of what is staged fixing up one asked for: a rebase with
autosquash folds it into that one, its message left as it was."
  (with-git-repository (top switches)
    (git-ask-revision "Fix up commit: " top
                      (lambda (hash)
                        (git-run "Committing a fixup" top (list* "commit" (format nil "--fixup=~a" hash) switches)
                                 (format nil "Committed a fixup of ~a" hash)))
                      :commits-only t)))

(define-command git-commit-squash (:cursors :once)
  "Make a commit of what is staged to be squashed into one asked for: a
rebase with autosquash folds it in, its message added to that one's."
  (with-git-repository (top switches)
    (git-ask-revision "Squash into commit: " top
                      (lambda (hash)
                        (git-run "Committing a squash" top
                                 (list* "commit" (format nil "--squash=~a" hash) "--no-edit" switches)
                                 (format nil "Committed a squash into ~a" hash)))
                      :commits-only t)))

(defun git-message-file-p (buffer)
  "True when BUFFER visits a message git asks its editor for (COMMIT_EDITMSG
and the like), the editor run by git commit, say."
  (and (tuatara.buffer:buffer-file buffer) (typep (buffer-major-mode buffer) 'git-commit-mode)))

(defun git-message-file-done (buffer &key give-up)
  "Be done with BUFFER, a message git asked the editor for: once it is saved,
or with GIVE-UP left as it was, the editor ends when it was started for it, so
that git goes on (with GIVE-UP, the editor ends with 1, and git makes
nothing); else the buffer is closed. A client of an editor running in the
background started for it ends so, the editor going on. Not saved (asked,
refused), nothing more is done: git would take the message as it was."
  (flet ((done (buffer)
           (cond ((member buffer (client-startup-buffers (current-client)))
                  (when give-up
                    (setf (client-exit-code (current-client)) 1)
                    (tuatara.buffer:buffer-mark-saved buffer))
                  (save-buffers-kill-editor))
                 (t (tuatara.buffer:kill-buffer buffer)
                    (message (if give-up "Given up: the message is as it was" "Saved: git takes it"))))))
    (if give-up
        (done buffer)
        (save-buffer-with-care buffer :then #'done))))

(define-command git-commit-finish (:cursors :once)
  "Commit with the message of this buffer (what it says of the commit below
the message left out, a line beginning with # in the message kept),
as git commit does with your settings (a signature among them) and the
arguments the commit was begun with (--amend for an amended one), and close it.
A commit to amend that is no longer the last is left as it is, the message kept.
In a note on a commit (\\[git-notes-edit]), write the note. In a message git
asked the editor for (git commit run in a terminal, Tuatara its editor), save
it and end the editor git started, so that git goes on."
  (let* ((buffer (current-buffer))
         (top (git-here))
         (message (git-commit-message (tuatara.buffer:buffer-string buffer)))
         (note-on (tuatara.buffer:buffer-local buffer 'git-note-on))
         (amended (tuatara.buffer:buffer-local buffer 'git-amended)))
    (cond ((and (null top) (git-message-file-p buffer)) (git-message-file-done buffer))
          ((null top) (message "Not a commit's message: save it, and git takes it"))
          (note-on (git-note-finish buffer top note-on message))
          ((zerop (length (string-trim '(#\Space #\Newline #\Tab) message))) (message "No message: not committed"))
          (t (git-run "Committing" top
                      (list* "commit" "--cleanup=whitespace" "-F" "-"
                             (tuatara.buffer:buffer-local buffer 'git-commit-arguments))
                      (lambda (text)
                        (let ((first (subseq text 0 (or (position #\Newline text) (length text)))))
                          (if (plusp (length first)) first "Committed")))
                      :input message
                      :before (and amended
                                   (lambda (job)
                                     (git-check-head job top "the last commit is not the one this message amends"
                                                     :hash amended)))
                      :then (lambda (text)
                              (declare (ignore text))
                              (when (live-buffer-p buffer) (tuatara.buffer:kill-buffer buffer))))))))

(define-command git-commit-cancel (:cursors :once)
  "Give up this commit's message: nothing is committed; in a note, nothing is
written. In a message git asked the editor for, end the editor git started
with an error, so that git makes nothing (Aborting commit)."
  (if (and (null (git-here)) (git-message-file-p (current-buffer)))
      (git-message-file-done (current-buffer) :give-up t)
      (git-give-up 'git-commit-mode
                   (if (tuatara.buffer:buffer-local (current-buffer) 'git-note-on) "No note written" "Not committed")
                   "Not a commit's message written here")))

(define-menu git-commit-menu (:title "Commit" :show git-menu-shows-p :note git-menu-note)
  "Open the commit menu: write a commit, amend, reword or extend the last
one, or make one fixing up or squashed into another; its switches go to git
commit. \\`C-h' there lists every action."
  ("Make"
   ("c" "Commit" git-commit))
  ("Change the last one"
   ("a" "Amend" git-commit-amend)
   ("w" "Reword" git-commit-reword)
   ("e" "Extend" git-commit-extend))
  ("For a rebase to fold in"
   ("f" "Fix up" git-commit-fixup)
   ("s" "Squash" git-commit-squash))
  ("Switches"
   ("- a" "Every change" :switch "--all")
   ("- e" "Empty" :switch "--allow-empty")
   ("- s" "Sign off" :switch "--signoff")
   ("- n" "No hooks" :switch "--no-verify")
   ("- R" "Me as author" :switch "--reset-author")
   ("= A" "Author" :option "--author=")))

(commands-for-mode 'git-commit-mode "a commit's message" 'git-commit-finish 'git-commit-cancel)

(defun install-git-commits ()
  "Bind the commit menu to c in a status, and C-c C-c and C-c C-k in a commit's message."
  (define-keys *git-status-keymap* '(("c" git-commit-menu)))
  (define-keys (mode-keymap 'git-commit-mode) '(("C-c C-c" git-commit-finish) ("C-c C-k" git-commit-cancel))))
