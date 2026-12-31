;;;; lisp/git/git.lisp --- Git from the editor: a repository's state, staging, commits, the log.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; C-x g shows the state of the repository the current file is in: the
;;;; branch and how it stands with its upstream, the files not tracked, those
;;;; changed and those staged, and the latest commits. On a file, s stages
;;;; it, u unstages it, x reverses its changes (asked); on a section's
;;;; heading, the same for all its files; on a hunk, the same for the hunk,
;;;; and with lines selected in hunks, for those lines alone. TAB shows a
;;;; file's changes under it, in hunks. The sections are headed and folded as
;;;; in every list in sections: TAB on a heading folds it, S-TAB folds them
;;;; all. n and p go to the next and the previous file or hunk, j and k by
;;;; lines, l (or RET) visits, h closes. c writes a commit's message (C-c C-c
;;;; commits it, C-c C-k gives it up), P pushes, F pulls, L lists the log, d
;;;; shows every change, g looks again. In a file's own buffer M-x
;;;; git-stage-hunk and M-x git-unstage-hunk do it for the hunk at point. Git
;;;; runs as a job in the background: nothing waits for it.
;;;;
;;;; Git runs programs a repository names for itself (hooks on a commit,
;;;; filters as it compares files), so it is run only for a project you
;;;; trust, as language servers are: C-x g asks once for one not trusted.
;;;; Answered look only, or for a repository that is, is in or holds an
;;;; evidence directory, the status opens all the same, saying so at its top and
;;;; in the mode line of each of its buffers: git only reads there and runs
;;;; none of its programs (CALL-GIT-READING), and what would change the
;;;; repository is shown dimmed in the menus and key hints and refused.

(in-package #:tuatara.git)

(define-setting *git-log-length* 200
  "How many commits \\[git-log] lists, and how many of a directory's history
\\[git-rewind] reads at a time, reading the next as you go past them.
- a whole number: that many commits, 200 as standard."
  :values (integer 1 *))

(define-setting *git-recent-commits* 10
  "How many of the latest commits \\[git] shows.
- a whole number: that many commits, 10 as standard."
  :values (integer 0 *))

(define-setting *git-diff-lines* 1000
  "How many lines of a file's changes \\[git-toggle-diff] shows under it at
first, and how many more each \\[git-toggle-diff] on the line after them
shows.
- a whole number: that many lines, 1000 as standard."
  :values (integer 1 *))

(define-setting *git-section-lines* 1000
  "How many files each section of a status (\\[git]) lists at first, and how
many more each \\[git-toggle-diff] on the line after them lists.
- a whole number: that many files, 1000 as standard."
  :values (integer 1 *))

(define-setting *git-menus* :slim
  "How much the git menus (branch, worktree ...) show.
\\<git-status-mode>\\[git-toggle-full-menus] in a status switches between
the two for that status.
- :slim: the actions *GIT-SLIM-ACTIONS* names, the ones most used, as
  standard.
- :full: every action."
  :values (member :slim :full))

(define-setting *git-slim-actions*
  '(git-commit git-commit-amend git-commit-reword git-commit-extend
    git-checkout git-branch-and-checkout git-branch-rename git-branch-delete
    git-worktree-branch git-worktree-status git-worktree-delete
    git-stash git-stash-apply git-stash-pop git-stash-drop
    git-log git-log-other git-log-file git-diff git-diff-staged git-diff-commit
    git-fetch git-fetch-all git-pull git-push git-push-elsewhere
    git-merge git-merge-continue git-merge-abort git-rebase-upstream git-rebase-onto
    git-rebase-interactive git-rebase-continue git-rebase-abort
    git-cherry-pick git-cherry-pick-continue git-cherry-pick-abort
    git-revert git-revert-continue git-revert-abort git-reset-mixed git-reset-hard git-reset-file
    git-tag-create git-tag-delete git-remote-add git-remote-set-address
    git-bisect-start git-bisect-good git-bisect-bad git-bisect-skip git-bisect-reset
    git-submodule-add git-submodule-update git-ignore-shared git-ignore-private
    git-stage-file git-unstage-file git-stage-hunk git-unstage-hunk git-diff-file git-blame git-rewind
    git-format-patch git-apply-patch git-am git-am-continue git-am-abort git-notes-edit
    git-subtree-add git-subtree-pull git-subtree-push git-sparse-set git-sparse-disable)
  "The actions the slim git menus show (*GIT-MENUS*).
- a list of command names: those actions. Push one to show it too, or take
  one away."
  :values (list-of function))

;;; Git in the background

(define-record (git-job (:include tuatara.runtime:job)
                       (:constructor make-git-job (buffer doing then after quiet))
                       (:copier nil))
  "Git at work for BUFFER (a status, a log, a commit's message), a job: DOING
says what it does (Pushing); THEN is called on the editor's thread with what
its work gave once it is done, AFTER, when given, however it ended. QUIET
work only reads the repository: it is stopped without asking when its buffer
is killed or the editor left. RESULT is what the work gave, SAID what git said
went wrong when it failed."
  (doing nil :documentation "What GIT-JOB does, as in \"Pushing\".")
  (then nil :documentation "The function called on the editor's thread with what the work of GIT-JOB gave.")
  (after nil :documentation "The function called once GIT-JOB is done, however it ended, or NIL.")
  (quiet nil
         :documentation "True when GIT-JOB only reads the repository, so it is stopped without asking when its buffer
is killed or the editor left.")
  (result '() :documentation "What the work of GIT-JOB gave.")
  (said nil :documentation "What git said went wrong when GIT-JOB failed."))

(tuatara.runtime:define-job-words git-job
  :doing (git-job-doing job)
  :description (format nil "git: ~(~a~)" (git-job-doing job))
  :left-words (if (git-job-quiet job) "nothing was changed" "the repository as git left it")
  :at-exit (if (git-job-quiet job) :quiet :stop))

(defmethod tuatara.runtime:job-holds-queue-p ((job git-job))
  "False: other work on the buffer need not wait for git."
  nil)

(defmethod tuatara.runtime:job-take-in ((job git-job))
  "Hand what the work gave to the job's THEN, or say how it ended; then call its AFTER, even when THEN failed."
  (unwind-protect
       (case (tuatara.runtime:job-status job)
         (:done (apply (git-job-then job) (git-job-result job)))
         (:failed (message "~a" (or (git-job-said job) (tuatara.runtime:job-ending-words job))))
         (:stopped (unless (killed-job-buffer-p job)
                     (message "~a" (tuatara.runtime:job-ending-words job)))))
    (when (git-job-after job) (funcall (git-job-after job)))))

(defvar *git-acting-on* '()
  "While a command changes files named beforehand and git's work for it is waited for
\(GIT-FINISH-IN-PLAY), their paths from the top of the repository: the status read
again then differs by those alone (GIT-CHECK-STATUS-IN-PLAY).")

(defvar *git-acting-lines* '()
  "While a command changes some lines of the files in *GIT-ACTING-ON*, the lines it takes
of the changes shown (GIT-LINES-CHOSEN), and then, once the status is read again, each
file with none: what else was changed in them is to be as it was.")

(defun git-finish-in-play (before)
  "While recorded keys play, wait for the work of git begun since the jobs were BEFORE,
and for what it begins in turn, the status read again among it (FINISH-IN-PLAY). The
play stops when some of it failed or was stopped."
  (loop for job = (find-if (lambda (job) (and (typep job 'git-job) (not (member job before)))) tuatara.runtime:*jobs*)
        while job
        do (finish-in-play job)
           (unless (eq (tuatara.runtime:job-status job) :done) (note-command-failed))))

(defun start-git-job (doing work then &key after refresh quiet (buffer (current-buffer)))
  "Run WORK, a function of the job, on a thread of its own as a job of BUFFER
doing DOING (GIT-JOB), listed by \\[jobs-manager] and stopped by \\[stop-job];
THEN is called on the editor's thread with the values WORK returned once it
did all of it, AFTER, a function of no arguments, however it ended, and then,
with REFRESH, the top of a repository, that repository's state read again
\(GIT-REFRESH-REPOSITORY), even when AFTER failed. QUIET for work that only
reads; before any other, what must be asked is asked
\(TUATARA.IO:ASK-BEFORE-WRITING). While recorded keys play, it and what it begins
in turn are waited for (GIT-FINISH-IN-PLAY)."
  (unless quiet
    (let ((place (or refresh (tuatara.io:native (tuatara.io:default-directory)))))
      (unless (remote-name-p place) (tuatara.io:ask-before-writing place "run git in"))))
  (let ((before (copy-list tuatara.runtime:*jobs*)))
    (prog1 (tuatara.runtime:start-job-thread
            (make-git-job buffer doing then
                          (if refresh
                              (lambda ()
                                (unwind-protect (when after (funcall after))
                                  (git-refresh-repository refresh)))
                              after)
                          quiet)
            (lambda (job)
              (let* ((result '())
                     (said (catch 'git-failed
                             (handler-case (setf result (multiple-value-list (funcall work job)))
                               ;; refused for evidence: said as it is, in one sentence
                               (git-refused (e) (throw 'git-failed (princ-to-string e))))
                             nil)))
                (if said
                    (setf (git-job-said job) said
                          (tuatara.runtime:job-error job) said
                          (tuatara.runtime:job-status job) :failed)
                    (setf (git-job-result job) result))))
            :name "tuatara git")
      ;; begun as other work is taken in, it is waited for by the command waiting for that
      (when (and (keys-playing-p) (null tuatara.runtime:*job-taken-in*))
        (git-finish-in-play before)))))

(defvar *git-ssh-directory* nil
  "The private directory the ssh git runs now keeps its log and error output
in, apart from what git says (CALL-WITH-SSH-DIRECTORY), or NIL when git is run
without a server.")

(defun git-failure-words (command text)
  "Why git COMMAND failed, in one line: git and COMMAND, then the first line of
TEXT, what it printed, that begins with git's fatal or error, else its last
line, else \"it failed\". When ssh would not reach the server
\(*GIT-SSH-DIRECTORY*), the line says why in plain words (SSH-REFUSAL-WORDS): a
key it does not know yet, a revoked one, or a changed one, which may be an
attack; of several servers, the first refused so counts. When the server
refused every ssh key, it says so and how to give ssh yours; when the address
begins with http:// it says that https is to be given. Anything else ssh wrote
follows git's line, said to be, or to quote, what may be the server's
\(SSH-SAID-WORDS)."
  (let ((lines (remove-if (lambda (line) (zerop (length (string-trim '(#\Space #\Tab #\Return) line))))
                          (uiop:split-string (tuatara.runtime:secrets-hidden text) :separator '(#\Newline)))))
    (let ((written (and *git-ssh-directory* (ssh-written *git-ssh-directory*))))
      (format nil "git ~a: ~a" command
              (or (ssh-refusal-words written :script (and *git-ssh-directory*
                                                          (ssh-asking-script-path *git-ssh-directory*)))
                  (and (some (lambda (part)
                               (search "Permission denied (publickey"
                                       (or (car (last (ssh-log-lines (second part)))) "")))
                             written)
                       (concatenate 'string "the server took none of the ssh keys offered "
                                    "(Permission denied (publickey)): ssh-add puts yours in your ssh agent"))
                  (format nil "~a~@[ (~a)~]"
                          (or (find-if (lambda (line)
                                         (or (uiop:string-prefix-p "fatal:" line) (uiop:string-prefix-p "error:" line)))
                                       lines)
                              (car (last lines))
                              "it failed")
                          (if (search "transport 'http' not allowed" text)
                              "http is never used, as anyone on the way can read and change it: give its https address"
                              (ssh-said-words written))))))))

(defun git-job-try (job top arguments &key errors environment input)
  "On JOB's thread (with JOB NIL, the thread calling it, never the
editor's): run git with ARGUMENTS in TOP (RUN-GIT), ENVIRONMENT (NAME=VALUE
strings) added and INPUT, a string, on its standard input; what it printed,
as text, and true as a second value when it succeeded; with ERRORS, what it
said on its error output as a third. The job goes on however git ended."
  (multiple-value-bind (octets ok too-large said)
      (run-git top arguments :cancel (and job (tuatara.runtime:job-cancel job)) :errors errors
                             :environment environment :input input)
    (declare (ignore too-large))
    (values (if octets (tuatara.text:octets-string octets) "") ok said)))

(defparameter *git-shown-limit* (* 64 1024 1024)
  "The most git may print for a commit, a stash or changes shown in a buffer
of their own (GIT-SHOW-OUTPUT).")

(defun git-job-octets (job top arguments &key environment input limit)
  "On JOB's thread: run git with ARGUMENTS in TOP (RUN-GIT), what it says on
its error output read apart, ENVIRONMENT (NAME=VALUE strings) added and INPUT,
a string, on its standard input; what it printed, as octets, when it
succeeded. When it did not, or printed more than LIMIT octets
\(*PROGRAM-OUTPUT-LIMIT* when it is NIL), JOB ends there: stopped when it was
asked to, else failed, saying what git said went wrong (GIT-FAILURE-WORDS) or
that it printed too much. It ends by a throw to GIT-FAILED, caught for the work
of a job START-GIT-JOB began; anywhere else, GIT-JOB-TRY is the one to call."
  (multiple-value-bind (octets ok too-large said)
      (run-git top arguments :cancel (and job (tuatara.runtime:job-cancel job)) :errors t
                             :environment environment :input input :limit limit)
    (cond (too-large
           (throw 'git-failed (format nil "git ~a printed more than ~a: too much to show"
                                      (first (git-command-words arguments))
                                      (tuatara.text:octets-words (or limit *program-output-limit*)))))
          (ok (or octets (make-array 0 :element-type '(unsigned-byte 8))))
          (t (tuatara.runtime:job-check-stop)
             ;; what it said, or, saying nothing, what it printed (nothing to commit)
             (throw 'git-failed (git-failure-words (first (git-command-words arguments))
                                                   (cond ((plusp (length said)) said)
                                                         (octets (tuatara.text:lenient-string octets))
                                                         (t ""))))))))

(defun git-job-output (job top arguments &key environment input)
  "On JOB's thread: what git printed with ARGUMENTS in TOP, as text, as
GIT-JOB-OCTETS runs it, an octet that is not UTF-8 kept as its raw byte's
character (TUATARA.TEXT:OCTETS-STRING), so that a file's name is given back
to git as the very octets it has; JOB ends there when git failed."
  (tuatara.text:octets-string (git-job-octets job top arguments :environment environment :input input)))

(defun git-output-line (job top arguments)
  "On JOB's thread: what git prints with ARGUMENTS in TOP, often one line,
the newlines at its ends left out (GIT-JOB-OUTPUT)."
  (string-trim '(#\Newline) (git-job-output job top arguments)))

(defun git-top-directory (buffer)
  "The directory whose repository BUFFER's file or directory is in, as GIT-TOP
looks from it, or NIL for a file or directory on another machine. Asks the
file system nothing."
  (let ((directory (or (let ((file (and (not (buffer-remote buffer)) (tuatara.buffer:buffer-file buffer))))
                         (and file (tuatara.io:parent-path file)))
                       (tuatara.buffer:buffer-local buffer :git-top)
                       (buffer-directory buffer))))
    (and directory (not (remote-name-p directory)) directory)))

(defun directory-repository-top (directory)
  "The top of the repository DIRECTORY is in (REPOSITORY-TOP), or NIL; NIL too
when DIRECTORY is NIL or cannot be looked at, said in the debug log."
  (and directory
       (ignoring-errors-reported ("finding the repository of ~a" directory) (repository-top directory))))

(defun git-top (buffer)
  "The top of the repository BUFFER's file or directory is in, or NIL: NIL too
for a file or directory on another machine, whose copy here is in none."
  (directory-repository-top (git-top-directory buffer)))

(defun git-here (&optional (buffer (current-buffer)))
  "The top of the repository BUFFER (the current buffer), a status, log,
commit's message or history, is for."
  (tuatara.buffer:buffer-local buffer :git-top))

(defun git-repository ()
  "The top of the repository to act on: the current status's, log's or
commit message's, else that of the current file or directory when its project
is trusted (asked once when it is not); NIL, said so, when there is none, or
when it is to be looked at only and the command running changes a repository
\(GIT-CHANGING-COMMAND-P)."
  (or (git-here)
      (let ((top (git-top-said (current-buffer)))
            (command (editor-this-command *editor*)))
        (case (and top (ask-project-trust top))
          ((nil) nil)
          (:look-only (cond ((git-changing-command-p command)
                             (message "~a" (git-look-only-words command top (project-look-only-reason top)))
                             (note-command-failed)
                             nil)
                            (t top)))
          (t top)))))

(defun git-top-said (buffer)
  "The top of the repository BUFFER's file or directory is in (GIT-TOP); NIL,
said so, when it is in none."
  (or (git-top buffer)
      (progn (message "~a is in no git repository" (tuatara.buffer:buffer-name buffer)) (note-command-failed) nil)))

(defmacro with-git-repository ((top &optional switches) &body body)
  "Run BODY with TOP bound to the repository to act on (GIT-REPOSITORY), and
SWITCHES, when named, to the switches and options of the menu the command
was run from (MENU-ARGUMENTS), read before anything is asked; nothing when
there is no repository."
  `(let (,@(and switches `((,switches (menu-arguments))))
         (,top (git-repository)))
     (when ,top ,@body)))

(defun git-entry-here ()
  "The entry on point's line of a git buffer when it is a list, as a status's
are, the first its kind (:FILE, :HUNK, :STASH, :COMMIT); NIL elsewhere and on
a line of a log, which is a GIT-COMMIT."
  (let ((entry (and (git-here) (list-entry-at))))
    (and (consp entry) entry)))

(defun git-file-here (top)
  "The file of the repository at TOP to act on, relative to TOP: the one on
point's line of a status, else the one the current buffer shows (SHOWN-FILE:
the entry on the line in a list of a directory, the file visited); NIL when
there is none."
  (let ((entry (git-entry-here)))
    (if (member (first entry) '(:file :hunk))
        (third entry)
        (let* ((file (shown-file (current-buffer)))
               (file (and file (tuatara.io:native file))))
          (and file (uiop:string-prefix-p top file) (< (length top) (length file)) (subseq file (length top)))))))

(defun call-with-git-file (top missing function)
  "Call FUNCTION with the file of the repository at TOP to act on
\(GIT-FILE-HERE), relative to TOP; refused, MISSING said, when there is none."
  (let ((path (git-file-here top)))
    (if path (funcall function path) (refuse "~a" missing))))

(defmacro with-git-file ((top path &key switches (missing "No file here")) &body body)
  "Run BODY with TOP bound to the repository to act on (WITH-GIT-REPOSITORY,
SWITCHES as it takes them) and PATH to the file of it to act on, relative to
TOP (CALL-WITH-GIT-FILE); MISSING, a string, is said when there is none."
  `(with-git-repository (,top ,@(and switches (list switches)))
     (call-with-git-file ,top ,missing (lambda (,path) ,@body))))

(defun git-inside-path-p (path)
  "True when PATH names a place within a repository, from its top: not empty,
not beginning with - (an option to git) or /, and never going up with .."
  (and (plusp (length path))
       (not (member (char path 0) '(#\- #\/)))
       (notany (lambda (part) (string= part "..")) (uiop:split-string path :separator "/"))))

(defun git-refresh-repository (top)
  "Read the repository at TOP again in its status, when one is open."
  (let ((status (git-buffer-of top 'git-status-mode)))
    (when status (git-refresh-status status))))

(defun git-head-hash (job top)
  "On JOB's thread: the hash of the commit HEAD is at in the repository at TOP, NIL when there is none yet."
  (multiple-value-bind (text ok) (git-job-try job top (list "rev-parse" "--verify" "-q" "HEAD"))
    (and ok (string-right-trim '(#\Newline) text))))

(defun git-check-head (job top undone &key (branch nil branch-given-p) hash)
  "On JOB's thread: end JOB, saying why and UNDONE (nothing was reset), when
HEAD at TOP is not where it was as a question was asked or a text begun: when
BRANCH, given, is no longer the one checked out (NIL for a detached HEAD), or
HASH, given, no longer the commit HEAD is at."
  (cond ((and branch-given-p (not (equal branch (git-current-branch job top))))
         (throw 'git-failed (format nil "~:[HEAD is on a branch now~;~:*~a is no longer checked out~]: ~a"
                                    branch undone)))
        ((and hash (not (equal hash (git-head-hash job top))))
         (throw 'git-failed (format nil "HEAD is at another commit now: ~a" undone)))))

(defun git-branch-hashes (job top)
  "On JOB's thread: the commit each branch of the repository at TOP is at, a
list of (REF . HASH), REF the branch's full name (refs/heads/main).
Complexity: O(branches)."
  (mapcar (lambda (line)
            (let ((space (position #\Space line)))
              (cons (subseq line (1+ space)) (subseq line 0 space))))
          (git-lines job top (list "for-each-ref" "--format=%(objectname) %(refname)" "refs/heads/"))))

(defun git-needs-fresh-index-p (arguments)
  "True when git run with ARGUMENTS refuses over an index whose record of the
files is out of date (a repository copied, or a file written again as it was),
though nothing in them has changed, and does not read it again itself: reset
--keep or --merge, apply --index or --3way, and subtree add, merge and pull."
  (destructuring-bind (&optional command &rest more) (git-command-words arguments)
    (flet ((given (&rest options)
             (some (lambda (option) (member option more :test #'string=)) options)))
      (cond ((equal command "reset") (given "--keep" "--merge"))
            ((equal command "apply") (given "--index" "--3way"))
            ((equal command "subtree") (given "add" "merge" "pull"))))))

(defun git-refresh-index (job top arguments)
  "On JOB's thread: before git is run with ARGUMENTS for the repository at TOP,
have it read again the files its index is out of date about, for a command
that needs that (GIT-NEEDS-FRESH-INDEX-P). Refused, with nothing written, when
the command itself is (CHECK-GIT-WRITING); what else goes wrong is left to
the command to say."
  (when (git-needs-fresh-index-p arguments)
    (check-git-writing top arguments)
    (git-job-try job top (list "update-index" "-q" "--unmerged" "--refresh"))))

(defun git-run (doing top arguments done &key input environment then before)
  "Run git with ARGUMENTS for the repository at TOP as a job doing DOING,
INPUT on its standard input and ENVIRONMENT added (as
CALL-WITH-GIT-ENVIRONMENT takes it); once it has, say DONE (a string, or a
function of what git printed giving one) and call THEN, when given, with what
it printed; what went wrong is said when it failed. BEFORE, a function of the
job, is called on its thread first, and may end it (GIT-CHECK-HEAD). The
status is read again however git ended. Git runs as a job of the current
buffer (START-GIT-JOB, GIT-JOB-OUTPUT)."
  (start-git-job doing (lambda (job)
                         (when before (funcall before job))
                         (git-refresh-index job top arguments)
                         (call-with-git-environment environment top arguments
                                                    (lambda (environment)
                                                      (git-job-output job top arguments :environment environment
                                                                                        :input input))))
                 (lambda (text)
                   (message "~a" (if (functionp done) (funcall done text) done))
                   (when then (funcall then text)))
                 :refresh top))

(defun git-remote-names (job top)
  "On JOB's thread: the names of the remotes of the repository at TOP."
  (git-lines job top (list "remote")))

(defun git-entry-at (kind)
  "The second element of the entry of a status on point's line when the entry is
of KIND (:stash, :submodule); NIL when point is elsewhere."
  (let ((entry (git-entry-here)))
    (and (eq (first entry) kind) (second entry))))

(defun git-lines (job top arguments)
  "On JOB's thread: the lines git prints with ARGUMENTS for the repository at TOP, empty ones left out."
  (tuatara.text:split-words (git-job-output job top arguments) '(#\Newline)))

(defun git-ask (doing top work then)
  "Read with WORK, a function of the job and TOP, what a question offers, in
the background, as a job doing DOING; then call THEN with it on the editor's
thread, where questions are asked."
  (start-git-job doing (lambda (job) (funcall work job top)) then :quiet t))

(defun git-ask-one-of (doing top reader prompt none then &key candidates default)
  "Ask with PROMPT for one of the things READER, a function of the job and
TOP, reads in the background as a job doing DOING (GIT-ASK), offered in the
order read, then call THEN with the one chosen; NONE is said instead when
there are none. CANDIDATES, a function, makes the candidates offered of what
was read (the things themselves, names, when NIL); DEFAULT, a function of
what was read, gives the one offered when nothing is typed. Nothing typed and
no default calls nothing."
  (git-ask doing top reader
           (lambda (things)
             (if (null things)
                 (refuse "~a" none)
                 (let ((name (completing-read prompt (if candidates (funcall candidates things) things)
                                              :require-match t :keep-order t
                                              :default (and default (funcall default things)))))
                   (when (plusp (length name)) (funcall then name)))))))

(defun git-branches (job top &key remote (local t))
  "On JOB's thread: the names of the repository's branches at TOP, with LOCAL
its own first, then with REMOTE those of its remotes (origin/main)."
  (git-lines job top (append (list "for-each-ref" "--format=%(refname:short)")
                             (and local (list "refs/heads"))
                             (and remote (list "refs/remotes")))))

(defun git-current-branch (job top)
  "On JOB's thread: the branch checked out at TOP, or NIL when HEAD is detached."
  (let ((name (git-output-line job top (list "branch" "--show-current"))))
    (and (plusp (length name)) name)))

(defun git-branches-and-head (job top)
  "On JOB's thread: every branch of the repository at TOP, its remotes' too,
and the branch checked out (HEAD when detached), as two values."
  (values (git-branches job top :remote t) (or (git-current-branch job top) "HEAD")))

(defun git-name-p (name)
  "True when NAME may be given to git as a branch, revision or remote: not
empty, not beginning with -, which git would read as an option, no space or
control character in it."
  (and (plusp (length name))
       (char/= (char name 0) #\-)
       (notany (lambda (c) (or (char<= c #\Space) (char= c #\Rubout))) name)))

(defun git-read-name (prompt names &key default require-match)
  "Ask for a branch, revision or remote with PROMPT, NAMES offered, DEFAULT
when nothing is typed; NIL, said so, when the name could not be given to git
\(GIT-NAME-P)."
  (let ((name (completing-read prompt names :require-match require-match :default default)))
    (if (git-name-p name)
        name
        (progn (message "~:[No name given~;Not a name git takes: ~:*~a~]"
                        (and (plusp (length name)) name))
               (note-command-failed)
               nil))))

;;; Menus, slim and full

(defun git-menus-level ()
  "How much the git menus show here: the current status's own choice, else *GIT-MENUS*."
  (or (tuatara.buffer:buffer-local (current-buffer) 'git-menus) *git-menus*))

(defun git-menu-shows-p (entry)
  "True when a git menu shows ENTRY: its switches and options always, its
actions in the full menus all, in the slim ones those *GIT-SLIM-ACTIONS* names
\(by name, as an init file's symbols are its own)."
  (let ((command (menu-entry-command entry)))
    (or (null command) (eq (git-menus-level) :full) (member command *git-slim-actions* :test #'string=))))

(defun git-menu-note (menu)
  "The line C-h says first in a git MENU: slim or full, and how many actions the slim one leaves out."
  (let ((hidden (count-if-not #'git-menu-shows-p (menu-entries menu :all t)))
        (key (substitute-command-keys "\\<git-status-mode>\\[git-toggle-full-menus]")))
    (if (eq (git-menus-level) :full)
        (format nil "Full menus: every action. ~a in the status makes them slim." key)
        (format nil "Slim menus: ~d action~:p not shown; ~a in the status shows every one, ~
                     *git-slim-actions* chooses."
                hidden key))))

(define-command git-toggle-full-menus (:cursors :once)
  "Make the git menus of this status show every action, or only the ones
most used again (*GIT-MENUS*, *GIT-SLIM-ACTIONS*)."
  (let ((full (eq (git-menus-level) :full)))
    (setf (tuatara.buffer:buffer-local (current-buffer) 'git-menus) (if full :slim :full))
    (message (if full "Slim git menus: the actions most used" "Full git menus: every action"))))

(defparameter *git-commit-format* "--format=%x00%H%x00%h%x00%ad%x00%an%x00%cr%x00%D%x00%s"
  "How git log is asked to write each commit, for PARSE-GIT-COMMITS: a NUL,
then its hash, short hash, date, author, how long ago it was made, the names
at it and its subject, a NUL between each. No field of a commit can hold a
NUL nor, but for the names after it with --name-only -z, a new line, so
nothing a commit says of itself can make another row.")

(define-record (git-commit (:constructor make-git-commit
                               (&key hash short date author ago names subject path (graph "")))
                           (:copier nil))
  "A commit as git log wrote it (PARSE-GIT-COMMITS): its HASH and SHORT hash,
its DATE, AUTHOR, how long AGO it was made (2 days ago), the NAMES at it
\(branches, tags) and its SUBJECT, as git writes them; PATH, what the file
of a history was called in it; GRAPH, the characters of the graph before
it, with --graph. A line of the graph alone is a GIT-COMMIT with no HASH."
  (hash nil :documentation "The hash of GIT-COMMIT, NIL for a line of the graph alone.")
  (short nil :documentation "The short hash of GIT-COMMIT.")
  (date nil :documentation "The date of GIT-COMMIT as git writes it.")
  (author nil :documentation "The author of GIT-COMMIT.")
  (ago nil :documentation "How long ago GIT-COMMIT was made, as in \"2 days ago\".")
  (names nil :documentation "The names at GIT-COMMIT, branches and tags.")
  (subject nil :documentation "The subject of GIT-COMMIT.")
  (path nil :documentation "What the file of a history was called in GIT-COMMIT.")
  (graph "" :documentation "The characters of the graph before GIT-COMMIT, with --graph."))

(defun git-commit-from-fields (fields)
  "FIELDS, the seven fields *GIT-COMMIT-FORMAT* writes of a commit, as a
GIT-COMMIT; NIL when they are not seven or its hash or short hash is not one
\(GIT-HASH-P)."
  (and (= (length fields) 7)
       (destructuring-bind (hash short date author ago names subject) fields
         (and (git-hash-p hash) (git-hash-p short :short t)
              (make-git-commit :hash hash :short short :date date :author author :ago ago :names names
                               :subject subject)))))

(defun git-commit-reader (each)
  "A function to be given, one at a time, the NUL-parted pieces of what git
log printed with *GIT-COMMIT-FORMAT*, --name-only and -z, in order. EACH is
called with each commit (a GIT-COMMIT) and each name of a file after it, one
call for each name, as they come; a commit naming none, or whose fields are
not a commit's (GIT-COMMIT-FROM-FIELDS), makes no call. Each record begins
with an empty piece, which no name is, and has its seven fields by place."
  (let ((fields '()) (wanted 0) (commit nil) (first-name nil))
    (lambda (piece)
      (cond ((plusp wanted)
             (push piece fields)
             (when (zerop (decf wanted))
               (setf commit (git-commit-from-fields (nreverse fields)) fields '() first-name t)))
            ((zerop (length piece)) (setf wanted 7 commit nil))
            (commit
             ;; the names begin on a line of their own
             (when (and first-name (char= (char piece 0) #\Newline))
               (setf piece (subseq piece 1)))
             (setf first-name nil)
             (when (plusp (length piece)) (funcall each commit piece)))))))

(defun parse-git-commits (text &key names path)
  "TEXT, what git log printed with *GIT-COMMIT-FORMAT*, as a list of
GIT-COMMITs, the latest first. With NAMES, git was asked for the names of
the files each changed (--name-only -z): each one's PATH is the first name
after it, one naming none left out (GIT-COMMIT-READER). PATH, when given, is
every one's. Without NAMES, each line is a commit and the lines of a graph
\(--graph) are kept: each commit's GRAPH, the characters before its first
NUL, and a line of the graph alone a GIT-COMMIT of its own."
  (let ((commits '()))
    (if names
        (let ((reader (git-commit-reader (lambda (commit name)
                                           (unless (eq commit (first commits))
                                             (setf (git-commit-path commit) (or path name))
                                             (push commit commits))))))
          (dolist (piece (uiop:split-string text :separator (list (code-char 0))))
            (funcall reader piece)))
        (dolist (line (uiop:split-string text :separator '(#\Newline)))
          (let* ((pieces (uiop:split-string line :separator (list (code-char 0))))
                 (commit (git-commit-from-fields (rest pieces))))
            (cond (commit (setf (git-commit-graph commit) (first pieces) (git-commit-path commit) path)
                          (push commit commits))
                  ((and (null (rest pieces)) (plusp (length line))) (push (make-git-commit :graph line) commits))))))
    (nreverse commits)))

(defun git-log-arguments (count)
  "The arguments of git log listing the latest COUNT commits as PARSE-GIT-COMMITS reads them."
  (list "log" (format nil "-n~d" count) *git-commit-format* "--date=short"))

(defun git-commit-line (commit)
  "COMMIT as a status lists it: (SHORT SUBJECT)."
  (list (git-commit-short commit) (git-commit-subject commit)))

;;; What the repository holds

(define-record (git-state (:constructor make-git-state ()) (:copier nil))
  "A repository as \\[git] shows it. BRANCH is the branch (NIL when detached) and
COMMIT the commit ((initial) before the first). UPSTREAM is its upstream, and
AHEAD and BEHIND are how many commits it is ahead of and behind it. Its files
are UNMERGED (in conflict, git having joined two changes to them only in part,
KIND saying how each side changed it, see GIT-UNMERGED-WORD), UNTRACKED,
UNSTAGED and STAGED. Each is a list of (PATH KIND), KIND a word, and a rename
or a copy is (PATH KIND ORIGINAL), ORIGINAL the file it was made of. A
directory none of whose files is tracked is one entry of UNTRACKED ending in
/. STASHES are as GIT-STASHES gives them, the latest first. RECENT are the
recent commits, each (HASH SUBJECT). UNPUSHED are the commits not pushed, each
\(HASH SUBJECT), the latest first, at most *GIT-RECENT-COMMITS* of
UNPUSHED-COUNT. UNPUSHED-TO is the upstream they are not in, or NIL for those
on no remote at all, a branch with none. DOING is what git is in the middle of:
:AM, :MERGE, :REBASE, :CHERRY-PICK, :REVERT, :BISECT, or NIL. SUBMODULES are
each (PATH STATE). IGNORED are the files it ignores, each (PATH KIND), KIND the
word ignored, a directory ignored whole being one entry ending in /.
IGNORED-READ is true when they were read with the rest, false when they are
those of the state read before. STASH-STAMP is the stamp of git's list of
stashes when they were read, NIL when there was none."
  (branch nil :documentation "The branch of GIT-STATE, NIL when detached.")
  (commit nil :documentation "The commit of GIT-STATE, \"(initial)\" before the first.")
  (upstream nil :documentation "The upstream of the branch of GIT-STATE.")
  (ahead 0 :documentation "How many commits the branch is ahead of its upstream.")
  (behind 0 :documentation "How many commits the branch is behind its upstream.")
  (unmerged '()
            :documentation "The files in conflict, each (PATH KIND), KIND saying how each side changed it
\(GIT-UNMERGED-WORD).")
  (untracked '()
             :documentation "The untracked files, each (PATH KIND); a directory none of whose files is tracked is one
entry ending in /.")
  (unstaged '() :documentation "The unstaged files, each (PATH KIND), a rename or a copy being (PATH KIND ORIGINAL).")
  (staged '() :documentation "The staged files, each (PATH KIND), a rename or a copy being (PATH KIND ORIGINAL).")
  (stashes '() :documentation "The stashes, each (NAME SUBJECT HASH), the latest first.")
  (recent '() :documentation "The recent commits, each (HASH SUBJECT).")
  (unpushed '()
            :documentation "The commits not pushed, each (HASH SUBJECT), the latest first, at most
*GIT-RECENT-COMMITS* of UNPUSHED-COUNT.")
  (unpushed-count 0 :documentation "How many commits are not pushed.")
  (unpushed-to nil :documentation "The upstream the unpushed commits are not in, or NIL for those on no remote at all.")
  (doing nil
         :documentation "What git is in the middle of: :AM, :MERGE, :REBASE, :CHERRY-PICK, :REVERT, :BISECT, or NIL.")
  (submodules '() :documentation "The submodules, each (PATH STATE).")
  (ignored '()
           :documentation "The files git ignores, each (PATH KIND); a directory ignored whole is one entry ending in
/.")
  (ignored-read t
                :documentation "True when the files ignored were read with the rest of GIT-STATE, false when they are
those of the state read before.")
  (stash-stamp nil :documentation "The stamp of git's list of stashes when they were read, NIL when there was none."))

(defun git-state-unborn-p (state)
  "True when the repository STATE is of has no commit yet."
  (equal (git-state-commit state) "(initial)"))

(defun git-change-word (code)
  "The word for the change git marks with the character CODE."
  (case code
    (#\M "modified") (#\A "new file") (#\D "deleted") (#\R "renamed") (#\C "copied")
    (#\T "typechange") (#\U "unmerged") (t "changed")))

(defun git-unmerged-word (xy)
  "The words for how both sides changed a file in conflict, git marking how
with the two characters XY: us the first side of its conflicts, them the
second, as \\[conflict-markers-mode] says which is which in a merge and in a
rebase."
  (cond ((string= xy "DD") "both deleted")
        ((string= xy "AU") "added by us")
        ((string= xy "UD") "deleted by them")
        ((string= xy "UA") "added by them")
        ((string= xy "DU") "deleted by us")
        ((string= xy "AA") "both added")
        (t "both changed")))

(defun parse-git-status (text)
  "TEXT, what git status --porcelain=v2 --branch -z printed, as a GIT-STATE; a
submodule's KIND is submodule; the files ignored, with --ignored, ignored; a
file in conflict's, how both sides changed it (GIT-UNMERGED-WORD)."
  (let ((state (make-git-state))
        (fields (uiop:split-string text :separator (list (code-char 0)))))
    (loop while fields
          do (let ((entry (pop fields)))
               (cond ((uiop:string-prefix-p "# branch.oid " entry)
                      (setf (git-state-commit state) (subseq entry 13)))
                     ((uiop:string-prefix-p "# branch.head " entry)
                      (let ((head (subseq entry 14)))
                        (setf (git-state-branch state) (and (string/= head "(detached)") head))))
                     ((uiop:string-prefix-p "# branch.upstream " entry)
                      (setf (git-state-upstream state) (subseq entry 18)))
                     ((uiop:string-prefix-p "# branch.ab " entry)
                      (let ((counts (uiop:split-string (subseq entry 12) :separator '(#\Space))))
                        (setf (git-state-ahead state) (abs (or (parse-integer (first counts) :junk-allowed t) 0))
                              (git-state-behind state)
                              (abs (or (parse-integer (or (second counts) "0") :junk-allowed t) 0)))))
                     ((uiop:string-prefix-p "? " entry)
                      (push (list (subseq entry 2) "untracked") (git-state-untracked state)))
                     ((uiop:string-prefix-p "! " entry)
                      (push (list (subseq entry 2) "ignored") (git-state-ignored state)))
                     ((or (uiop:string-prefix-p "1 " entry)
                          (uiop:string-prefix-p "2 " entry)
                          (uiop:string-prefix-p "u " entry))
                      ;; the path is the last field; a rename's original comes after, on its own
                      (let* ((parts (uiop:split-string entry :separator '(#\Space)))
                             (xy (second parts))
                             (submodule (uiop:string-prefix-p "S" (third parts)))
                             (path (format nil "~{~a~^ ~}"
                                           (nthcdr (case (char entry 0) (#\1 8) (#\2 9) (t 10)) parts))))
                        (flet ((kind (code) (if submodule "submodule" (git-change-word code))))
                          (let ((original (and (char= (char entry 0) #\2) (pop fields))))
                            (if (char= (char entry 0) #\u)
                                (push (list path (git-unmerged-word xy)) (git-state-unmerged state))
                                ;; the original is of the side that is the rename or the copy
                                (flet ((file (code)
                                         (list* path (kind code)
                                                (and original (find code "RC") (list original)))))
                                  (unless (char= (char xy 0) #\.)
                                    (push (file (char xy 0)) (git-state-staged state)))
                                  (unless (char= (char xy 1) #\.)
                                    (push (file (char xy 1)) (git-state-unstaged state))))))))))))
    (setf (git-state-untracked state) (nreverse (git-state-untracked state))
          (git-state-ignored state) (nreverse (git-state-ignored state))
          (git-state-unmerged state) (nreverse (git-state-unmerged state))
          (git-state-unstaged state) (nreverse (git-state-unstaged state))
          (git-state-staged state) (nreverse (git-state-staged state)))
    state))

(defun git-records (text count)
  "TEXT, lines git printed each of COUNT fields apart by null (NUL), as a list
of the lists of their fields; a line of another count of fields left out."
  (loop for line in (uiop:split-string text :separator '(#\Newline))
        for fields = (uiop:split-string line :separator (list (code-char 0)))
        when (= count (length fields)) collect fields))

(defun git-stashes (job top)
  "On JOB's thread: the stashes of the repository at TOP, the latest first,
each (NAME SUBJECT HASH), NAME its place among them (stash@{0}), which is
another's once one is made or dropped, HASH its commit, always its own."
  (git-records (git-job-output job top (list "stash" "list" "--format=%gd%x00%gs%x00%H")) 3))

(defun git-stash-stamp (common)
  "The stamp of the list of stashes in COMMON, the directory a repository and
all its worktrees keep their references in, NIL when there is none: no
stash. In a repository whose references are in a table (reftable/), the
stamp of the table's list, which changes with every reference written."
  (tuatara.io:path-stamp (concatenate 'string common (if (tuatara.io:path-kind (concatenate 'string common "reftable/")
                                                                               :follow nil)
                                                         "reftable/tables.list"
                                                         "logs/refs/stash"))
                         :follow nil :failure nil))

(defun git-uncommented-lines (text &optional (comment "#"))
  "The lines of TEXT, those beginning with COMMENT left out, joined again by newlines."
  (format nil "~{~a~^~%~}" (remove-if (lambda (line) (uiop:string-prefix-p comment line))
                                     (uiop:split-string text :separator '(#\Newline)))))

(defparameter *git-operations*
  '((:am "rebase-apply/applying") (:rebase "rebase-merge/" "rebase-apply/")
    (:merge "MERGE_HEAD")
    (:cherry-pick "CHERRY_PICK_HEAD")
    (:revert "REVERT_HEAD") (:bisect "BISECT_LOG"))
  "What git can be in the middle of, each with the files in its own directory
that say so, in the order they are looked for.")

(defun git-directory (job top)
  "On JOB's thread: git's own directory for the repository or worktree at TOP,
ending in /, and as a second value the common one, where the references
of the repository and all its worktrees are (the same for the main
worktree), as git says for one you trust; for one not trusted, read without
git (GIT-REAL-DIRECTORIES), for git there reads a shadow of it."
  (if (not (git-reads-only-p top))
      (destructuring-bind (&optional own common &rest more)
          (uiop:split-string (git-output-line job top (list "rev-parse" "--path-format=absolute" "--git-dir"
                                                            "--git-common-dir"))
                             :separator '(#\Newline))
        (declare (ignore more))
        (values (tuatara.io:slash-ended (or own "")) (tuatara.io:slash-ended (or common own ""))))
      (multiple-value-bind (own common) (git-real-directories-or-nil top)
        (unless own
          (throw 'git-failed (format nil "~a has no directory of git's own git could read" (abbreviated-path top))))
        (values own common))))

(defun git-operation (directory)
  "What git is in the middle of (*GIT-OPERATIONS*), its own DIRECTORY tells, or NIL."
  (loop for (operation . files) in *git-operations*
        when (some (lambda (file) (tuatara.io:path-kind (concatenate 'string directory file) :follow nil)) files)
          return operation))

(defun git-read-state (job top directory &key previous (ignored t) (common directory))
  "On JOB's thread, read the repository at TOP, git's own DIRECTORY and the
common one COMMON (GIT-DIRECTORY), as a GIT-STATE. The state is read by git
status (taking no lock that git run elsewhere would meet). With IGNORED, or
with no PREVIOUS state, the files it ignores are found in the same walk of
its tree, a directory ignored whole being one entry; else they are kept from
PREVIOUS, the state read before, and no directory ignored is walked. Its
latest commits are read by git log, and its stashes by git stash list when
it has any, kept from PREVIOUS while their list is as it was then."
  (let* ((walk (or ignored (null previous)))
         (state (parse-git-status (git-job-output job top (list* "status" "--porcelain=v2" "--branch" "-z"
                                                                 "--untracked-files=normal"
                                                                 (and walk (list "--ignored=traditional")))
                                                  :environment (list "GIT_OPTIONAL_LOCKS=0"))))
         (stamp (git-stash-stamp common)))
    (unless walk
      (setf (git-state-ignored state) (git-state-ignored previous)
            (git-state-ignored-read state) nil))
    (setf (git-state-doing state) (git-operation directory)
          (git-state-submodules state) (git-submodules job top)
          (git-state-stash-stamp state) stamp)
    (when (and stamp (not (git-state-unborn-p state)))
      (setf (git-state-stashes state)
            (if (and previous (equalp stamp (git-state-stash-stamp previous)))
                (git-state-stashes previous)
                (git-stashes job top))))
    (unless (git-state-unborn-p state)
      (setf (git-state-recent state)
            (mapcar #'git-commit-line
                    (parse-git-commits (git-job-output job top (git-log-arguments *git-recent-commits*)))))
      (git-read-unpushed job top state))
    state))

(defun git-read-unpushed (job top state)
  "On JOB's thread: put in STATE, of the repository at TOP, the commits of its
branch not pushed, those its upstream lacks when it has one, else, when the
repository has a remote, those on no remote at all."
  (let ((range (cond ((git-state-upstream state) (and (plusp (git-state-ahead state)) (list "@{upstream}..HEAD")))
                     ((plusp (length (string-trim '(#\Space #\Newline) (git-job-try job top (list "remote")))))
                      (list "HEAD" "--not" "--remotes")))))
    (when range
      (setf (git-state-unpushed-to state) (git-state-upstream state)
            (git-state-unpushed-count state)
            (if (git-state-upstream state)
                (git-state-ahead state)
                (or (parse-integer (git-job-try job top (append (list "rev-list" "--count") range)) :junk-allowed t)
                    0))
            (git-state-unpushed state)
            (and (plusp (git-state-unpushed-count state))
                 (mapcar #'git-commit-line
                         (parse-git-commits (git-job-try job top (append (git-log-arguments *git-recent-commits*)
                                                                         range)))))))))

;;; Hunks

(defun git-parse-diff (text)
  "TEXT, what git diff printed for one file, as a list: its header (the lines
before its first hunk, a string ending in a newline, empty with no changes),
then each hunk, a list of its lines, the first its @@ line. Of a file that
became a link or stopped being one git writes two parts, the old taken away
and the new put there; the header of the second is in the list between their
hunks, a list of its lines as a hunk is."
  (if (zerop (length text))
      (list "")
      (let ((header '()) (hunks '())
            ;; the newline ending the text alone: an empty line before it may be a line of the hunk
            (text (if (uiop:string-suffix-p text (string #\Newline)) (subseq text 0 (1- (length text))) text)))
        (dolist (line (uiop:split-string text :separator '(#\Newline)))
          (cond ((or (uiop:string-prefix-p "@@" line)
                     ;; no line of a hunk begins so
                     (and header (uiop:string-prefix-p "diff --git " line)))
                 (push (list line) hunks))
                (hunks (push line (first hunks)))
                (t (push line header))))
        (cons (format nil "~{~a~%~}" (nreverse header)) (nreverse (mapcar #'reverse hunks))))))

(defun git-read-diff (job top section paths)
  "On JOB's thread: the changes of the file of SECTION (:UNMERGED, :UNSTAGED
or :STAGED) of the repository at TOP (or in that directory, the paths being
relative to it) that PATHS name, its name and, for a rename, its name
before, as GIT-PARSE-DIFF gives them. An octet that is not UTF-8 is kept as
its raw byte's character (TUATARA.TEXT:OCTETS-STRING), so that a patch made of
these lines gives git the very octets the file holds."
  (git-parse-diff (tuatara.text:octets-string (git-job-octets job top (git-diff-arguments section paths)))))

(defparameter *git-show-options* (list "--no-color" "--no-ext-diff")
  "The options of a git diff or show whose text is shown as it is: no colours
and no program of your own to make the changes.")

(defparameter *git-patch-options*
  (append *git-show-options*
          (list "--src-prefix=a/" "--dst-prefix=b/" "--no-relative" "--no-textconv" "--unified=3" "--submodule=short"))
  "The options of a git diff whose text is read as a patch or given to git
apply: those of *GIT-SHOW-OPTIONS*, and the patch git itself would write
whatever your settings say. The names of the files are from the top of the
repository, after a/ and b/ (diff.noprefix, diff.mnemonicPrefix,
diff.relative), the lines are the files' own, not those a converter makes of
them (textconv), with three lines round each change (diff.context), and a
submodule is its commit (diff.submodule).")

(defun git-diff-arguments (section paths)
  "The arguments of git diff for the changes of SECTION (:UNMERGED, :UNSTAGED
or :STAGED) of the files at PATHS (*GIT-PATCH-OPTIONS*)."
  (append (list "diff") *git-patch-options*
          (and (eq section :staged) (list "--cached" "-M"))
          (list "--")
          paths))

(defun git-path-plain-p (path)
  "True when git writes PATH in a diff's first line as it is, unquoted:
printable ASCII, neither a quote nor a backslash."
  (every (lambda (c) (and (char< #\Space c #\Rubout) (char/= c #\") (char/= c #\\))) path))

(defun git-read-diffs (job top shown)
  "On JOB's thread: the changes of the files SHOWN names, each (KEY . PATHS),
KEY's car its section and PATHS as GIT-READ-DIFF takes them, as a list of
each (KEY . changes). The files of one section, :UNSTAGED or :STAGED, whose
names git writes unquoted are read by one git diff, split by file; a name
that is not UTF-8, which git cannot be given as an argument (a file renamed
so while its changes were shown), has none, and its changes are shown no
longer; any other is read by a git diff of its own (GIT-READ-DIFF)."
  (let ((diffs '()) (batches (make-hash-table)))
    (loop for entry in shown
          for (key . paths) = entry
          do (cond ((some #'git-raw-name-p paths)
                    (push (list key "") diffs))
                   ((and (member (car key) '(:unstaged :staged)) (every #'git-path-plain-p paths))
                    (push entry (gethash (car key) batches)))
                   (t (push (cons key (git-read-diff job top (car key) paths)) diffs))))
    (maphash (lambda (section entries)
               (let ((chunks (git-diff-chunks
                              (tuatara.text:octets-string
                               (git-job-octets job top (git-diff-arguments section
                                                                           (remove-duplicates
                                                                            (loop for (nil . paths) in entries
                                                                                  append paths)
                                                                            :test #'string=)))))))
                 (loop for (key . paths) in entries
                       ;; a rename's paths are (NEW OLD), its first line naming OLD then NEW
                       for first-line = (format nil "diff --git a/~a b/~a"
                                                (or (second paths) (first paths)) (first paths))
                       do (push (cons key (git-parse-diff (or (gethash first-line chunks) ""))) diffs))))
             batches)
    diffs))

(defun git-diff-chunks (text)
  "TEXT, what one git diff printed for several files, as a table from the
first line of each file's part (diff --git a/A b/B) to that part, or to both
its parts together for a file that became a link or stopped being one."
  (let ((table (make-hash-table :test 'equal)) (starts '()))
    (when (uiop:string-prefix-p "diff --git " text) (push 0 starts))
    (loop with mark = (format nil "~%diff --git ")
          for at = (search mark text) then (search mark text :start2 (1+ at))
          while at do (push (1+ at) starts))
    (setf starts (nreverse starts))
    (loop for (start next) on starts
          for end = (or next (length text))
          do (let ((name (subseq text start (or (position #\Newline text :start start :end end) end))))
               (setf (gethash name table)
                     (concatenate 'string (gethash name table "") (subseq text start end)))))
    table))

(defun git-entry-paths (file)
  "The paths FILE, an entry of a status's section (PATH KIND [ORIGINAL]), is
about: its own, and for a rename the name it had. The original of a copy is
a file of its own, still there, and is none of them."
  (cons (first file) (and (equal (second file) "renamed") (copy-list (cddr file)))))

(defun git-new-file-p (file section unborn)
  "True when FILE, an entry of SECTION of a status, is one git has no earlier
text of, so that reversing it is moving it to the trash: not tracked, ignored,
new or a copy, staged or only told to git (git add -N), or staged in a
repository with no commit yet (UNBORN)."
  (let ((kind (second file)))
    (or (member section '(:untracked :ignored))
        (and (eq section :staged) (or unborn (member kind '("new file" "copied") :test #'equal)))
        ;; in the files alone, a new name is one git was told of without its text
        (and (eq section :unstaged) (member kind '("new file" "copied" "renamed") :test #'equal)))))

(defun git-diff-of-two-types-p (diff)
  "True when DIFF, as GIT-PARSE-DIFF gives one, is of a file that became a
link or stopped being one: in two parts, whose hunks no patch can take apart."
  (some (lambda (hunk) (not (git-hunk-p hunk))) (rest diff)))

(defun git-whole-only-words (path)
  "What is said when a hunk of the file PATH is asked for alone and it is of
another type than it was (GIT-DIFF-OF-TWO-TYPES-P)."
  (format nil "~a is a file of another type now: it is staged, unstaged or reversed whole" (escape-controls path)))

(defun git-diff-binary-p (diff)
  "True when DIFF, as GIT-PARSE-DIFF gives one, is of a binary file, which git shows no lines of."
  (search "Binary files " (first diff)))

;;; The status

(define-major-mode git-status-mode special-mode
  "The state of a repository (\\[git]): its branch, its files in conflict
\(unmerged), not tracked, changed and staged, and its latest commits.
\\<git-status-mode>\\[git-stage] stages the file on the line (on a section's
title, all of its files; on a hunk, the hunk; the lines selected in hunks
alone). \\[git-unstage] unstages. \\[git-reverse] reverses changes (asked).
\\[git-toggle-diff] shows a file's changes under it, and on a section's heading
folds the section or unfolds it, as in every list in sections (▸ before a folded
one, the files ignored folded at first). \\[list-toggle-all-folds] does the same
to every section. \\[git-next-section] and \\[git-previous-section] go to the
next and the previous file or hunk. \\[git-visit] visits the file (at the hunk's
line) or shows the commit. \\[git-commit-menu] opens the commit menu,
\\[git-push-menu] the push menu, \\[git-pull-menu] the pull menu,
\\[git-log-menu] the log menu, \\[git-diff-menu] the diff menu.
\\[revert-buffer] looks again, \\[quit-window] closes. j and k move by lines, as
everywhere."
  :lighter "Git" :interactive nil)

(defvar *git-status-keymap* (mode-keymap 'git-status-mode)
  "Keys of a repository's status (git-status-mode's keymap).")

(define-major-mode git-log-mode special-mode
  "A repository's commits (\\[git-log-menu]), a line each: its hash (with the
graph when asked for), date, author, the branches and tags at it, and its
subject. \\<git-log-mode>\\[list-visit] shows the commit on the line, \\[list-visit-other]
with the log kept selected; \\[quit-window] or \\`h' closes."
  :lighter "Git log" :interactive nil)

(defmethod mode-wraps-p ((mode git-log-mode))
  "The log is laid out in columns, with its graph: its lines never wrap."
  nil)

(defvar *git-log-keymap* (mode-keymap 'git-log-mode)
  "Keys of a repository's log (git-log-mode's keymap).")

(defparameter *git-sections*
  '((:unmerged "Unmerged files") (:untracked "Untracked files")
    (:unstaged "Unstaged changes")
    (:staged "Staged changes"))
  "The sections of files in a status, in order, and their titles.")

(defun git-section-files (state section)
  "The files of SECTION (:UNMERGED, :UNTRACKED, :UNSTAGED, :STAGED or :IGNORED) in STATE."
  (ecase section
    (:unmerged (git-state-unmerged state))
    (:untracked (git-state-untracked state))
    (:unstaged (git-state-unstaged state))
    (:staged (git-state-staged state))
    (:ignored (git-state-ignored state))))

(defun git-diff-face (line)
  "The face a line of a difference is shown in."
  (cond ((uiop:string-prefix-p "+" line) :diff.plus)
        ((uiop:string-prefix-p "-" line) :diff.minus)
        ((uiop:string-prefix-p "@@" line) :diff.delta)))

(defparameter *git-operation-words*
  '((:am "taking in patches"
     "\\<git-status-mode>\\[git-am-menu] c goes on, \\[git-am-menu] s skips this patch, \\[git-am-menu] a stops it")
    (:rebase "rebasing"
     "\\<git-status-mode>\\[git-rebase-menu] c goes on, \\[git-rebase-menu] s skips this commit, ~
      \\[git-rebase-menu] a stops it")
    (:merge "merging"
     "\\<git-status-mode>\\[git-commit-menu] c commits once the files are put right and staged, ~
      \\[git-merge-menu] a stops it")
    (:cherry-pick "cherry-picking"
     "\\<git-status-mode>\\[git-cherry-pick-menu] c goes on, \\[git-cherry-pick-menu] s skips this commit, ~
      \\[git-cherry-pick-menu] a stops it")
    (:revert "reverting"
     "\\<git-status-mode>\\[git-revert-menu] c goes on, \\[git-revert-menu] s skips this commit, ~
      \\[git-revert-menu] a stops it")
    (:bisect "bisecting"
     "\\<git-status-mode>\\[git-bisect-menu] g, \\[git-bisect-menu] b and \\[git-bisect-menu] s say good, bad, ~
      skip; \\[git-bisect-menu] r stops it"))
  "For each of *GIT-OPERATIONS*, what a status says of it and of the keys
going on with it, a format control taking no arguments, the menus' keys
written in by SUBSTITUTE-COMMAND-KEYS.")

(defun git-status-head-lines (state)
  "The lines at the top of a status of STATE: its head, the branch in a face
of its own (:git-status-branch), then its upstream and how far ahead and
behind it is, when it has one, then what git is in the middle of and the keys
going on with it, when it is."
  (append (list (list "Head:     "
                      (cons (if (git-state-branch state) (escape-controls (git-state-branch state)) "(detached)")
                            :git-status-branch)
                      (format nil "  ~a" (if (git-state-unborn-p state)
                                             "(no commit yet)"
                                             (escape-controls (or (second (first (git-state-recent state))) ""))))))
          (and (git-state-upstream state)
               (list (format nil "Upstream: ~a~:[~*~*~; (~d ahead, ~d behind)~]"
                             (escape-controls (git-state-upstream state))
                             (plusp (+ (git-state-ahead state) (git-state-behind state)))
                             (git-state-ahead state) (git-state-behind state))))
          (let ((words (assoc (git-state-doing state) *git-operation-words*)))
            (and words (list (format nil "Doing:    ~a (~a)"
                                     (second words) (substitute-command-keys (format nil (third words)))))))))

(defun git-staged-face (kind)
  "The face of a file staged as KIND says: a deletion's own, else the one of every file staged."
  (if (string= kind "deleted") :git-status-deleted :git-status-staged))

(defun git-more-line (line left step what entry)
  "Give LINE, a function of a line's text, face and entry (ENTRY-LINES), the
line after a part of a status cut short. It says that LEFT more of WHAT (a
format given LEFT, its first part the indent) are not shown, and that
\\[git-toggle-diff] on it shows as many more as STEP, at most LEFT. ENTRY is its
entry, (:MORE SECTION) after a section's files, (:MORE SECTION PATH) after a
file's changes."
  (funcall line (format nil "~@?: ~a here shows ~:d more" what left
                        (substitute-command-keys "\\<git-status-mode>\\[git-toggle-diff]") (min step left))
           :list-dim entry))

(defun git-section-shown (files section limits)
  "Those of FILES, of SECTION of a status, that it lists, as many as LIMITS
has for (SECTION), *GIT-SECTION-LINES* when it has none, and how many more
there are, as two values."
  (let* ((limit (gethash (list section) limits *git-section-lines*))
         (left (max 0 (- (length files) limit))))
    (values (if (plusp left) (subseq files 0 limit) files) left)))

(defun git-status-sections (state limits)
  "The sections of a status of STATE, for SECTIONED-PIECES, each (SECTION .
MEMBERS), those with nothing in them left out: the files not tracked,
changed and staged, as many as GIT-SECTION-SHOWN lists, its submodules, its
stashes, its commits not pushed, its latest commits, and the files it
ignores."
  (flet ((section (name members) (and members (list (cons name members)))))
    (append (loop for (section) in *git-sections*
                  append (section section (git-section-shown (git-section-files state section) section limits)))
            (section :submodules (git-state-submodules state))
            (section :stashes (git-state-stashes state))
            (section :unpushed (git-state-unpushed state))
            (section :recent (git-state-recent state))
            (section :ignored (git-section-shown (git-state-ignored state) :ignored limits)))))

(defun git-status-section-title (state section)
  "The title of SECTION of a status of STATE."
  (case section
    (:submodules "Submodules")
    (:stashes "Stashes")
    (:unpushed (if (git-state-unpushed-to state)
                   (format nil "Unpushed to ~a" (escape-controls (git-state-unpushed-to state)))
                   "Unpushed, on no remote"))
    (:recent "Recent commits")
    (:ignored "Ignored files")
    (t (second (assoc section *git-sections*)))))

(defun git-status-section-count (state section members)
  "How many SECTION of a status of STATE holds, MEMBERS of them shown: all
its files, all its commits not pushed."
  (case section
    (:unpushed (git-state-unpushed-count state))
    ((:unmerged :untracked :unstaged :staged :ignored) (length (git-section-files state section)))
    (t (length members))))

(defun git-status-row (member section shown limits)
  "The lines of MEMBER of SECTION of a status, as pieces and entries
\(ENTRY-LINES). For a file they are the file (staged ones in GIT-STAGED-FACE's
face), its changes under it when SHOWN has them, as many lines of them as LIMITS
has for the file (*GIT-DIFF-LINES* when it has none), then a line saying how
many more there are. The other kinds are an ignored file, a submodule, a stash,
or a commit."
  (entry-lines
   (lambda (line)
     (case section
       (:submodules (destructuring-bind (path kind) member
                      (funcall line (format nil "  ~a ~a" (column-text kind 16 :elide nil) (escape-controls path))
                               nil (list :submodule path))))
       (:stashes (destructuring-bind (name subject hash) member
                   (funcall line
                            (format nil "  ~a ~a" name (escape-controls subject))
                            :git-status-commit (list :stash name hash))))
       ((:unpushed :recent) (destructuring-bind (hash subject) member
                              (funcall line
                                       (format nil "  ~a ~a" hash (escape-controls subject))
                                       :git-status-commit (list :commit hash))))
       (:ignored (destructuring-bind (path kind) member
                   (funcall line
                            (format nil "  ~a ~a" (column-text kind 10 :elide nil) (escape-controls path))
                            :list-dim (list :file :ignored path))))
       (t (destructuring-bind (path kind &optional original) member
            (let* ((key (cons section path))
                   (diff (gethash key shown)))
              (funcall line
                       (format nil
                               "  ~a ~@[~a -> ~]~a"
                               (column-text kind (if (eq section :unmerged) 15 10) :elide nil)
                               (and original (escape-controls original))
                               (escape-controls path))
                       (and (eq section :staged) (git-staged-face kind))
                       (list :file section path))
              (when diff
                (let ((limit (gethash key limits *git-diff-lines*))
                      (total (loop for hunk in (rest diff) sum (length hunk)))
                      (count 0))
                  (block lines
                    (loop for hunk in (rest diff)
                          for h from 0
                          do (loop for l in hunk
                                   for i from 0
                                   do (when (>= count limit) (return-from lines))
                                      (funcall line (format nil "    ~a" (escape-controls l)) (git-diff-face l)
                                               (list :hunk section path h i))
                                      (incf count))))
                  (when (< count total)
                    (git-more-line line (- total count) *git-diff-lines* "    ... ~:d more line~:p of changes"
                                   (list :more section path))))))))))))

(defun git-status-after (state section members)
  "The line after the MEMBERS of SECTION of a status of STATE, as pieces and
entries (ENTRY-LINES), when it shows only some of them: how many more files
\(GIT-MORE-LINE), how many more commits not pushed."
  (entry-lines
   (lambda (line)
     (case section
       (:unpushed
        (let ((left (- (git-state-unpushed-count state) (length members))))
          (when (plusp left)
            (funcall line (format nil "  ... and ~d more (~a lists them all)" left
                                  (substitute-command-keys "\\<git-status-mode>\\[git-log-menu]"))
                     :list-dim))))
       ((:unmerged :untracked :unstaged :staged :ignored)
        (let ((left (- (git-status-section-count state section members) (length members))))
          (when (plusp left)
            (git-more-line line left *git-section-lines* "  ... ~:d more file~:p" (list :more section)))))))))

(defun git-status-render (buffer &optional (point :keep))
  "Fill BUFFER, a status, with its repository's state as last read: why it
is looked at only, when it is (GIT-LOOK-ONLY-LINE), its head, then its
sections (GIT-STATUS-SECTIONS), each under a heading saying how many it holds
and folded as in any list in sections (SECTIONED-PIECES). The files ignored,
kept from an earlier reading while their section was folded, are read again
once it is open
\(GIT-READ-IGNORED-WHEN-OPEN)."
  (git-read-ignored-when-open buffer)
  (let ((state (tuatara.buffer:buffer-local buffer 'git-state))
        (shown (tuatara.buffer:buffer-local buffer 'git-shown))
        (limits (or (tuatara.buffer:buffer-local buffer 'git-shown-limits)
                    (setf (tuatara.buffer:buffer-local buffer 'git-shown-limits) (make-hash-table :test 'equal)))))
    (multiple-value-bind (head-pieces head-entries)
        (entry-lines (lambda (line)
                       (let ((looking (git-look-only-of buffer)))
                         (when looking (funcall line (escape-controls (git-look-only-line looking)) :git-look-only)))
                       (dolist (note (tuatara.buffer:buffer-local buffer 'git-elsewhere))
                         (funcall line (escape-controls note) :git-look-only))
                       (if state
                           (progn (mapc line (git-status-head-lines state)) (funcall line ""))
                           (funcall line "Reading the repository..."))))
      (multiple-value-bind (entries pieces)
          (if state
              (sectioned-pieces buffer (git-status-sections state limits)
                                (lambda (section) (git-status-section-title state section))
                                (lambda (member section) (git-status-row member section shown limits))
                                :count (lambda (section members) (git-status-section-count state section members))
                                :after (lambda (section members) (git-status-after state section members)))
              (values '() '()))
        (render-pieces buffer (append head-pieces pieces) :point point
                                                           :entries (concatenate 'vector head-entries entries)
                                                           :refill (lambda (b) (git-refresh-status b :fresh t))
                                                           :redraw 'git-status-render)))))

(defparameter *git-watched-files*
  '(("index" . :own) ("HEAD" . :own) ("logs/HEAD" . :own) ("FETCH_HEAD" . :own) ("logs/refs/stash" . :common)
    ("packed-refs" . :common) ("reftable/tables.list" . :common))
  "The files whose change means the repository changed, each in git's own
directory (:OWN) or in the common one (:COMMON): what is staged, the
commit checked out, where HEAD has been, what was fetched, the stashes and
the references packed or in a table. Git changes them whenever it commits,
stages, checks out, resets, fetches or stashes, run from the editor or from
anywhere else.")

(defun git-watched-paths (directory &optional (common directory) upstream)
  "The paths of *GIT-WATCHED-FILES* for git's own DIRECTORY and the common
one COMMON, and with UPSTREAM, the full name of a branch's upstream
\(refs/remotes/origin/main, GIT-UPSTREAM-REFERENCE), last, its reference,
which a fetch, a push or a commit to it writes."
  (append (loop for (file . where) in *git-watched-files*
                collect (concatenate 'string (if (eq where :own) directory common) file))
          (and upstream (list (concatenate 'string common upstream)))))

(defun git-upstream-reference (job top directory)
  "On JOB's thread: the full name of the upstream of the branch checked out
in the repository or worktree at TOP, git's own DIRECTORY, as git names it
\(refs/remotes/origin/main for a remote's branch, refs/heads/main for a
branch of its own). NIL with HEAD detached, a branch with no upstream, or a
name with an empty, . or .. part."
  (let ((branch (git-head-branch top (concatenate 'string directory "HEAD"))))
    (when branch
      (multiple-value-bind (text ok)
          (git-job-try job top (list "for-each-ref" "--format=%(upstream)" "--count=1"
                                     (concatenate 'string "refs/heads/" branch)))
        (let ((name (string-trim '(#\Newline) text)))
          (and ok (uiop:string-prefix-p "refs/" name) (not (cl-ppcre:scan "(^|/)\\.\\.?(/|$)|//" name))
               name))))))

(defun git-paths-stamps (paths)
  "The stamps of PATHS, NIL for one not there."
  (mapcar (lambda (path) (tuatara.io:path-stamp path :follow nil :failure nil)) paths))

(defun git-stamps (directory &optional (common directory) upstream)
  "The stamps of the files whose change means the repository changed
\(GIT-WATCHED-PATHS of git's own DIRECTORY, the common one COMMON and
UPSTREAM, a remote's branch named as origin/main), NIL for one not there.
Obsolete since 0.90.51, with nothing in its place; it goes at 1.0."
  (git-paths-stamps (git-watched-paths directory common
                                       (and upstream (concatenate 'string "refs/remotes/" upstream)))))

(defun git-directories-of (paths)
  "The directories PATHS (GIT-WATCHED-PATHS) are in, those there."
  (remove-duplicates
   (loop for path in paths
         for directory = (tuatara.io:parent-path path)
         when (eq :directory (tuatara.io:path-kind directory))
           collect directory)
   :test #'string= :from-end t))

(defun git-shown-paths (buffer key)
  "The paths whose changes the status BUFFER shows under the file KEY,
\(SECTION . PATH), names: what GIT-ENTRY-PATHS gives for one staged, else the
file's own, git add -N having told git nothing of the name it had."
  (let* ((state (tuatara.buffer:buffer-local buffer 'git-state))
         (file (and state (eq (car key) :staged)
                    (assoc (cdr key) (git-state-staged state) :test #'string=))))
    (if file (git-entry-paths file) (list (cdr key)))))

(defun git-refresh-status (buffer &key fresh)
  "Read BUFFER's repository again in the background, with the changes of the
files it shows them of, and show it once read; a file with no changes left in
its section shows none; whether it is looked at only is looked at again
too. With FRESH, asked for (\\[git], \\[revert-buffer]), a repository read
on a shadow has it made anew, a reference written over in place seen too,
and one whose git took too long is tried again (FORGET-GIT-SHADOW). The
stamps of the files git changes (GIT-WATCHED-PATHS), taken before it is read,
are kept, and the directories they are in watched, for GIT-WATCH-TICK to see
when the repository changes. Only the reading begun last is shown, should
an earlier one end after it."
  (let ((top (tuatara.buffer:buffer-local buffer :git-top))
        (shown (mapcar (lambda (key) (cons key (git-shown-paths buffer key)))
                       (alexandria:hash-table-keys (tuatara.buffer:buffer-local buffer 'git-shown))))
        (directory (tuatara.buffer:buffer-local buffer 'git-directory))
        (common (tuatara.buffer:buffer-local buffer 'git-common))
        (previous (tuatara.buffer:buffer-local buffer 'git-state))
        (ignored (not (member :ignored (list-folded buffer) :test #'equal)))
        (number (setf (tuatara.buffer:buffer-local buffer 'git-reading-number)
                      (1+ (tuatara.buffer:buffer-local buffer 'git-reading-number 0)))))
    (flet ((newest-p () (and (live-buffer-p buffer)
                             (eql number (tuatara.buffer:buffer-local buffer 'git-reading-number)))))
      (setf (tuatara.buffer:buffer-local buffer 'git-reading) t)
      (start-git-job "Reading the repository"
                     (lambda (job)
                       (when fresh (forget-git-shadow top))
                       (multiple-value-bind (directory common)
                           (if directory (values directory common) (git-directory job top))
                         (let* ((look-only (git-look-only-reason top))
                                ;; taken first, HEAD's among them: a change made while git reads, or a branch
                                ;; checked out with another upstream, is seen at the next look
                                (stamps (git-paths-stamps (git-watched-paths directory common)))
                                (upstream (git-upstream-reference job top directory))
                                (paths (git-watched-paths directory common upstream))
                                (stamps (append stamps (git-paths-stamps (nthcdr (length stamps) paths))))
                                (state (git-read-state job top directory :previous previous :ignored ignored
                                                                         :common common))
                                (diffs (git-read-diffs job top shown)))
                           (values state diffs directory common paths stamps (git-directories-of paths)
                                   (git-elsewhere-notes top) look-only))))
                     (lambda (state diffs directory common paths stamps watched elsewhere look-only)
                       (when (newest-p)
                         (setf (tuatara.buffer:buffer-local buffer 'git-common) common
                               (tuatara.buffer:buffer-local buffer 'git-watched-paths) paths)
                         (git-show-read-status buffer state diffs directory stamps watched elsewhere look-only)))
                     :after (lambda ()
                              (when (newest-p)
                                ;; the time before it is read again counts from here, however long this took
                                (setf (tuatara.buffer:buffer-local buffer 'git-reading) nil
                                      (tuatara.buffer:buffer-local buffer 'git-read-at) (get-internal-real-time))
                                (git-read-ignored-when-open buffer)
                                ;; what changed on disk meanwhile is looked at now (GIT-WATCH-TICK)
                                (when (and *editor* (tuatara.buffer:buffer-local buffer 'git-disk-changed))
                                  (wake-editor *editor*))))
                     :quiet t :buffer buffer))))

(defun git-files-besides (state acting)
  "The files of STATE, a repository's as read, but those ACTING, paths, holds, is in or
is, as a table whose keys are (SECTION . PATH). Complexity: O(files), times ACTING for
each directory git tracks nothing of."
  (let ((besides (make-hash-table :test 'equal)) (acted (make-hash-table :test 'equal)))
    (flet ((directory-p (path) (uiop:string-suffix-p path "/"))
           (keep (section path) (setf (gethash (cons section path) besides) t)))
      (dolist (path acting) (setf (gethash path acted) t))
      (let ((directories (remove-if-not #'directory-p acting)))
        (dolist (section '(:unmerged :untracked :unstaged :staged) besides)
          (loop for (path) in (git-section-files state section)
                unless (or (gethash path acted)
                           (some (lambda (directory) (uiop:string-prefix-p directory path)) directories)
                           (and (directory-p path)
                                (some (lambda (acted) (uiop:string-prefix-p path acted)) acting)))
                  do (keep section path)))))))

(defun git-changed-line-p (line)
  "True when LINE, one of a hunk below its @@ line, is of a line added or taken away."
  (and (plusp (length line)) (find (char line 0) "+-") t))

(defun git-lines-chosen (chosen section shown)
  "The lines added or taken away that CHOSEN (GIT-HUNKS-CHOSEN) of SECTION takes of the
changes SHOWN in a status, for each file ((SECTION . PATH) . LINES). O(lines)."
  (loop for (path . hunks) in chosen
        for key = (cons section path)
        for all = (coerce (rest (gethash key shown)) 'vector)
        collect (cons key (loop for (h . numbers) in hunks
                                for hunk = (coerce (aref all h) 'vector)
                                append (loop for i in (or numbers (alexandria:iota (1- (length hunk)) :start 1))
                                             for line = (aref hunk i)
                                             when (git-changed-line-p line) collect line)))))

(defun git-changes-left-p (old new &optional taken)
  "True when NEW, the changes of a file (GIT-PARSE-DIFF), or NIL for none, adds and
takes away just the lines that OLD, its changes before, did but for the lines TAKEN,
each as often. The lines round the changes and the places of the hunks are not compared:
some of the changes staged alter those of the rest. Complexity: O(lines)."
  (or (and (null taken) (equal old new))
      (let ((counts (make-hash-table :test 'equal)))
        (flet ((count-lines (lines by)
                 (dolist (line lines)
                   (when (git-changed-line-p line) (incf (gethash line counts 0) by)))))
          (dolist (hunk (rest old)) (count-lines (rest hunk) 1))
          (dolist (hunk (rest new)) (count-lines (rest hunk) -1))
          (count-lines taken -1))
        (loop for count being the hash-values of counts always (zerop count)))))

(defun git-check-status-in-play (buffer before entry shown)
  "While recorded keys play, stop the play when the status BUFFER, just read again and
shown, may have the cursor elsewhere than when they were recorded, SHOWN being the
changes it showed before, each ((SECTION . PATH) . DIFF). After a command that acts on
files (*GIT-ACTING-ON*) that is when anything else differs from its state BEFORE: the
other files, their changes shown, or what the command left of those it took some lines
of (*GIT-ACTING-LINES*). After another it is when ENTRY, on point's line before, is
gone, or is of a hunk and the changes of its file are others."
  (let ((after (tuatara.buffer:buffer-local buffer 'git-state))
        (now (tuatara.buffer:buffer-local buffer 'git-shown)))
    (when (and
           ;; one no window shows has point at its start when it is shown again (GIT-SHOW-STATUS)
           (or (eq buffer (current-buffer)) (buffer-windows buffer))
           (if *git-acting-on*
               (let ((old (git-files-besides before *git-acting-on*))
                     (new (git-files-besides after *git-acting-on*)))
                 (or (/= (hash-table-count old) (hash-table-count new))
                     (loop for file being the hash-keys of old thereis (not (gethash file new)))
                     (loop for (key . diff) in shown
                           for taken = (assoc key *git-acting-lines* :test #'equal)
                           thereis (and (or taken (not (member (cdr key) *git-acting-on* :test #'string=)))
                                        (not (git-changes-left-p diff (gethash key now) (cdr taken)))))))
               (or (and (member (first entry) '(:file :hunk :more :submodule :stash :commit))
                        (not (find entry (tuatara.buffer:buffer-local buffer 'list-entries) :test #'equal)))
                   (and (eq (first entry) :hunk)
                        (let ((key (cons (second entry) (third entry))))
                          (not (git-changes-left-p (cdr (assoc key shown :test #'equal)) (gethash key now))))))))
      (message "~a changed otherwise than by the recorded keys: the cursor may be on another line"
               (tuatara.buffer:buffer-name buffer))
      (note-command-failed))
    ;; taken once: read again for the same command, the status is to be as it is now
    (setf *git-acting-lines* (mapcar (lambda (acted) (list (first acted))) *git-acting-lines*))))

(defun git-show-read-status (buffer state diffs directory stamps watched elsewhere look-only)
  "Show in BUFFER, a status, its repository as GIT-REFRESH-STATUS read it:
STATE, the DIFFS of the files shown, git's own DIRECTORY, the STAMPS of its
files and the directories WATCHED, the notes of a repository ELSEWHERE, and
why it is LOOK-ONLY. A play of recorded keys goes on only when the cursor is where
they are to act (GIT-CHECK-STATUS-IN-PLAY)."
  (let* ((shown (tuatara.buffer:buffer-local buffer 'git-shown))
         (before (and (keys-playing-p) (tuatara.buffer:buffer-local buffer 'git-state)))
         (entry (and before (list-entry-at buffer)))
         (shown-before (and before (alexandria:hash-table-alist shown))))
    (loop for (key . diff) in diffs
          do (if (rest diff) (setf (gethash key shown) diff) (remhash key shown)))
    (unless (equal watched (tuatara.buffer:buffer-local buffer 'git-watched))
      (directories-followed-changed))
    (setf (tuatara.buffer:buffer-local buffer 'git-look-only) look-only
          (tuatara.buffer:buffer-local buffer 'git-state) state
          (tuatara.buffer:buffer-local buffer 'git-directory) directory
          (tuatara.buffer:buffer-local buffer 'git-stamps-read) stamps
          (tuatara.buffer:buffer-local buffer 'git-watched) watched
          (tuatara.buffer:buffer-local buffer 'git-elsewhere) elsewhere)
    (git-status-render buffer)
    (when before (git-check-status-in-play buffer before entry shown-before))))

(defun git-read-ignored-when-open (buffer)
  "Read BUFFER's repository again (GIT-REFRESH-STATUS) when its section of files
ignored is open but they were kept from an earlier reading, made while it was
folded, and it is not being read now."
  (let ((state (tuatara.buffer:buffer-local buffer 'git-state)))
    (when (and state (not (git-state-ignored-read state))
               (not (tuatara.buffer:buffer-local buffer 'git-reading))
               (not (member :ignored (list-folded buffer) :test #'equal)))
      (git-refresh-status buffer))))

(define-setting *git-watch-seconds* 2
  "The least time between two readings of a status on the screen when git
changes its repository, from a terminal too (GIT-WATCH-TICK). A shorter time
shows changes made elsewhere sooner and reads the status more often, which
takes longer in a large repository.
- a time: seconds, or words such as \"500ms\" or \"5s\"; 2 as standard.
- nil: a status never follows the repository; \\<git-status-mode>\\[revert-buffer]
  reads it again, and it is read only when asked."
  :values (or (member nil) (seconds 0 *)))

(defun git-statuses-shown ()
  "The statuses shown in the editor's windows, each once."
  (and *editor*
       (let ((statuses '()))
         (do-frames-windows (window *editor*)
           (let ((buffer (tuatara.display:window-buffer window)))
             (when (typep (buffer-major-mode buffer) 'git-status-mode)
               (pushnew buffer statuses))))
         (nreverse statuses))))

(defun git-watched-directories ()
  "The directories of git's own files (*GIT-WATCHED-FILES*) of each status shown,
to be watched on disk while *GIT-WATCH-SECONDS* is true."
  (and *git-watch-seconds*
       (loop for buffer in (git-statuses-shown)
             append (tuatara.buffer:buffer-local buffer 'git-watched))))

(defun git-directories-changed (changed)
  "Note that the statuses shown whose git directories are among CHANGED are to be
looked at again, and look at them (GIT-WATCH-TICK)."
  (dolist (buffer (git-statuses-shown))
    (when (intersection (tuatara.buffer:buffer-local buffer 'git-watched) changed :test #'string=)
      (setf (tuatara.buffer:buffer-local buffer 'git-disk-changed) t)))
  (git-watch-tick *editor*))

(defvar *git-statuses-followed* '()
  "The statuses that were shown when GIT-WATCH-TICK last looked.")

(defvar *git-watching* nil
  "Whether *GIT-WATCH-SECONDS* had the statuses shown watched when GIT-WATCH-TICK last looked.")

(defun git-watch-tick (editor)
  "Tick function: read again each status shown whose repository changed on
disk since it was read, as when git ran in a terminal (*GIT-WATCHED-FILES*),
no sooner than *GIT-WATCH-SECONDS* after its last reading ended; a status shown
again is looked at once; one a waiting question is about, once it is answered
\(BUFFER-HELD-BY-QUESTION-P)."
  (declare (ignore editor))
  (let ((soonest nil) (reading nil) (shown (git-statuses-shown)))
    (when *git-watch-seconds*
      (dolist (buffer shown)
        (unless (member buffer *git-statuses-followed*)
          (setf (tuatara.buffer:buffer-local buffer 'git-disk-changed) t))))
    ;; the directories watched are those of the statuses shown, while watching is on
    (unless (and (equal shown *git-statuses-followed*) (eq *git-watching* (and *git-watch-seconds* t)))
      (setf *git-watching* (and *git-watch-seconds* t))
      (directories-followed-changed))
    (setf *git-statuses-followed* shown)
    (dolist (buffer shown (or soonest (and reading :waiting)))
      ;; a status a waiting question is about is read again once it is answered
      (when (and (tuatara.buffer:buffer-local buffer 'git-disk-changed) (not (buffer-held-by-question-p buffer)))
        (let ((paths (tuatara.buffer:buffer-local buffer 'git-watched-paths))
              (left (if *git-watch-seconds*
                        (- *git-watch-seconds*
                           (tuatara.runtime:seconds-since (or (tuatara.buffer:buffer-local buffer 'git-read-at) 0)))
                        0)))
          ;; a reading under way wakes the editor as it ends, the tick looking again then
          (cond ((tuatara.buffer:buffer-local buffer 'git-reading) (setf reading t))
                ((and paths (equalp (git-paths-stamps paths) (tuatara.buffer:buffer-local buffer 'git-stamps-read)))
                 (setf (tuatara.buffer:buffer-local buffer 'git-disk-changed) nil))
                ((plusp left) (setf soonest (min left (or soonest left))))
                (t (setf (tuatara.buffer:buffer-local buffer 'git-disk-changed) nil)
                   (git-refresh-status buffer))))))))

(defun git-buffer-of (top mode &key note-on)
  "The buffer in MODE kept for the repository at TOP (its status, its
commit's message), when there is one; with NOTE-ON, a revision, the one
where its note is written (GIT-NOTES-EDIT), and without, never such a one."
  (find-if (lambda (b) (and (typep (buffer-major-mode b) mode)
                            (equal (tuatara.buffer:buffer-local b :git-top) top)
                            (equal (tuatara.buffer:buffer-local b 'git-note-on) note-on)))
           tuatara.buffer:*buffers*))

(defun git-buffer-name (control top)
  "A name for a new buffer of the repository at TOP: CONTROL, a format, given
the name of the repository's directory, with <2>, <3>... after it when another
repository's buffer has that name."
  (tuatara.buffer:unique-buffer-name (format nil control (tuatara.io:native-file-name (string-right-trim "/" top)))))

(defun git-list-buffer (top mode control)
  "The buffer in MODE kept for the repository at TOP (GIT-BUFFER-OF), and NIL;
when there is none, one made and named by CONTROL (GIT-BUFFER-NAME), and true."
  (let ((buffer (git-buffer-of top mode)))
    (if buffer
        (values buffer nil)
        (let ((new (find-or-make-buffer (git-buffer-name control top) :mode mode)))
          (git-set-top new top)
          (values new t)))))

(defun git-status-buffer (top)
  "The status of the repository at TOP, made when there is none, the files
it ignores folded away."
  (multiple-value-bind (buffer new) (git-list-buffer top 'git-status-mode "*git: ~a*")
    (when new
      (setf (tuatara.buffer:buffer-local buffer 'git-shown) (make-hash-table :test 'equal)
            (tuatara.buffer:buffer-local buffer 'list-folded) (list :ignored)))
    buffer))

(defun git-show-status (top)
  "Show the status of the repository or worktree at TOP, asking first
whether you trust it when its project is not trusted; looked at only, it
says so at its top (GIT-LOOK-ONLY-LINE)."
  (when (ask-project-trust top)
    (let ((buffer (git-status-buffer top)))
      (git-status-render buffer 0)
      (show-buffer buffer)
      (git-refresh-status buffer :fresh t))))

(define-command git ()
  "Show the state of the git repository the current file (or directory) is in:
the branch, the files not tracked, changed and staged, the latest commits;
\\[describe-bindings] there lists its keys. Asks first whether you trust a
project not trusted, git running programs it names: y trusts it, l looks
only (git reads it and runs nothing of it, and what would change it is
dimmed and refused), n shows nothing. A repository that is, is in or holds
an evidence directory is looked at only at once; \\[trust-project] asks again."
  (let ((top (git-top-said (current-buffer))))
    (when top (git-show-status top))))

(defun git-after-save (buffer)
  "After BUFFER is saved: the status of its repository, when open, looked at
again. The status open whose repository holds the file by its name is found
first, the deepest of them; else the repository is looked for only while a
status is open, and then as GIT-LOOK-ONLY-HERE keeps it, so that a save waits
on the file system at most once for it. Complexity: O(statuses open) without
waiting on the file system, but that once."
  (let* ((file (tuatara.buffer:buffer-file buffer))
         (file (and file (tuatara.io:native file)))
         (statuses (remove-if-not (lambda (b) (typep (buffer-major-mode b) 'git-status-mode))
                                  tuatara.buffer:*buffers*)))
    (when (and file statuses)
      (let ((top (or (loop with deepest = nil
                           for status in statuses
                           for top = (git-here status)
                           when (and top (uiop:string-prefix-p top file)
                                     (or (null deepest) (> (length top) (length deepest))))
                             do (setf deepest top)
                           finally (return deepest))
                     (nth-value 1 (git-look-only-here buffer)))))
        (when top (git-refresh-repository top))))))

;;; Acting on files

(defun git-files (entry)
  "The files ENTRY of a status is about, each (PATH KIND) as its section
holds them, and their section, as two values: a file's line, the file; a
section's title, all its files; the title of a section of commits, stashes
or submodules, none."
  (let ((state (tuatara.buffer:buffer-local (current-buffer) 'git-state)))
    (when state
      (case (first entry)
        ((:file :hunk) (values (list (or (assoc (third entry) (git-section-files state (second entry)) :test #'string=)
                                         (list (third entry) "changed")))
                               (second entry)))
        (:section (when (member (second entry) '(:unmerged :untracked :unstaged :staged :ignored))
                    (values (git-section-files state (second entry)) (second entry))))))))

(defun git-unborn-here-p ()
  "True when the repository of the current status has no commit yet."
  (let ((state (tuatara.buffer:buffer-local (current-buffer) 'git-state)))
    (and state (git-state-unborn-p state))))

(defparameter *git-paths-from-input* (list "--pathspec-from-file=-" "--pathspec-file-nul")
  "The arguments telling git to take the paths it acts on from its standard
input (GIT-PATHS-INPUT), however many there are.")

(defun git-paths-input (paths)
  "PATHS as git reads them with *GIT-PATHS-FROM-INPUT*: each ended by a null
(NUL)."
  (with-output-to-string (out)
    (dolist (path paths) (write-string path out) (write-char (code-char 0) out))))

(defun git-lines-selected-p (buffer)
  "True when BUFFER's selection chooses lines: it spans more than one line, or
covers its line from start to end, as selecting lines does; a selection
inside a line, as a search leaves its match, chooses none."
  (and (tuatara.buffer:buffer-mark-active-p buffer)
       (multiple-value-bind (start end) (tuatara.buffer:buffer-region buffer)
         (or (/= (tuatara.buffer:buffer-line-number buffer start) (tuatara.buffer:buffer-line-number buffer end))
             (and (= start (tuatara.buffer:buffer-line-start buffer start))
                  (= end (tuatara.buffer:buffer-line-end buffer start))
                  (< start end))))))

(defun git-entries-selected (buffer)
  "The entries of the lines of BUFFER, a status, that its selection covers,
the line its end is at the start of left out."
  (multiple-value-bind (start end) (tuatara.buffer:buffer-region buffer)
    (loop for line from (tuatara.buffer:buffer-line-number buffer start)
            to (tuatara.buffer:buffer-line-number buffer (max start (1- end)))
          for entry = (list-entry-at buffer (tuatara.buffer:buffer-goto-line buffer line))
          when entry collect entry)))

(defun git-hunks-chosen ()
  "The hunks of the current status chosen, as two values: a list of (PATH .
HUNKS), each of HUNKS (H . LINES), H the hunk's number in the file's changes
and LINES the numbers of its lines chosen, NIL for all of them; and their
section. With lines selected in hunks (GIT-LINES-SELECTED-P), those lines (or
the hunks whose @@ lines alone are selected); else the hunk on point's line.
NIL when no hunk is chosen."
  (let* ((buffer (current-buffer))
         (selected (git-lines-selected-p buffer))
         (entries (remove-if-not (lambda (kind) (eq kind :hunk))
                                 (if selected (git-entries-selected buffer) (list (list-entry-at buffer)))
                                 :key #'first))
         (section (second (first entries)))
         (entries (remove-if-not (lambda (in) (eq in section)) entries :key #'second))
         (lines (and selected (remove 0 entries :key #'fifth)))
         (whole (null lines))
         (chosen '()))
    ;; each line's entry is there once
    (dolist (entry (if whole entries lines))
      (destructuring-bind (path h i) (cddr entry)
        (let* ((file (or (assoc path chosen :test #'string=)
                         (let ((new (list path))) (push new chosen) new)))
               (hunk (or (assoc h (rest file))
                         (let ((new (list h))) (push new (rest file)) new))))
          (unless whole (push i (rest hunk))))))
    (values (nreverse chosen) section)))

(defun git-refuse-hunks (chosen section)
  "Refuse, saying why, when the hunks CHOSEN (GIT-HUNKS-CHOSEN) of SECTION of
the current status cannot be staged, unstaged or reversed by themselves:
those of a file in conflict, or of one that became a link or stopped being
one, which is changed whole."
  (let* ((shown (tuatara.buffer:buffer-local (current-buffer) 'git-shown))
         (two (find-if (lambda (path) (git-diff-of-two-types-p (gethash (cons section path) shown)))
                       chosen :key #'first)))
    (cond ((eq section :unmerged) (git-refuse-in-conflict (first (first chosen))))
          (two (refuse "~a" (git-whole-only-words (first two)))))))

(defun hunk-changes-among (hunk numbers)
  "How many of the lines of HUNK, a list of its lines, at NUMBERS (from 0) are
changes: added (+) or taken away (-); the hunk's lines looked at once each."
  (let ((lines (coerce hunk 'vector)))
    (count-if (lambda (i)
                (and (< -1 i (length lines))
                     (let ((line (aref lines i)))
                       (or (uiop:string-prefix-p "+" line) (uiop:string-prefix-p "-" line)))))
              numbers)))

(defun git-hunks-words (chosen section)
  "What CHOSEN of SECTION, as GIT-HUNKS-CHOSEN gives it, is called: the hunk
of a.txt, 2 hunks of a.txt, 3 lines of 2 files, the lines counted those
that are changes."
  (let* ((shown (tuatara.buffer:buffer-local (current-buffer) 'git-shown))
         (hunks (loop for file in chosen append (rest file)))
         (lines (loop for (path . file-hunks) in chosen
                      for diff = (gethash (cons section path) shown)
                      sum (loop with hunks = (coerce (rest diff) 'vector)
                                for (h . numbers) in file-hunks
                                sum (hunk-changes-among (and (< h (length hunks)) (aref hunks h)) numbers)))))
    (format nil "~:[~:[~d hunks~;the hunk~*~]~;~*~d line~:p~] of ~:[~d files~;~*~a~]"
            (plusp lines) (null (rest hunks)) (if (plusp lines) lines (length hunks))
            (null (rest chosen)) (length chosen) (first (first chosen)))))

(defun git-hunks-patch (chosen section reverse)
  "The patch making the changes CHOSEN (GIT-HUNKS-CHOSEN) of SECTION of the
current status, as it shows them, for applying backwards when REVERSE; NIL
when it makes none."
  (let* ((shown (tuatara.buffer:buffer-local (current-buffer) 'git-shown))
         (patches (loop for (path . hunks) in chosen
                        for diff = (gethash (cons section path) shown)
                        for made = (loop for (h . lines) in (sort (copy-list hunks) #'< :key #'first)
                                         for hunk = (nth h (rest diff))
                                         for patch = (and hunk (git-hunk-patch hunk :lines lines :reverse reverse))
                                         when patch collect patch)
                        when made collect (git-patch (first diff) made :reverse reverse))))
    (and patches (format nil "~{~a~}" patches))))

(defun git-refuse-in-conflict (path)
  "Refuse to go on, as the file PATH is in conflict, to be put right and then staged
whole before its changes can be reversed or staged in parts."
  (refuse "~a is in conflict: put it right, then ~
           \\<git-status-mode>\\[git-stage] on its line stages it whole"
          path))

(defun git-apply-hunks (chosen section how doing done)
  "Apply the changes CHOSEN (GIT-HUNKS-CHOSEN) of SECTION of the current
status HOW (GIT-APPLY-ARGUMENTS) as a job doing DOING, then say DONE, a
format given what they are called (GIT-HUNKS-WORDS); the selection ends.
Those of a file changed only whole are refused (GIT-REFUSE-HUNKS)."
  (git-refuse-hunks chosen section)
  (let ((patch (git-hunks-patch chosen section (not (eq how :stage))))
        (*git-acting-on* (mapcar #'first chosen))
        (*git-acting-lines* (and (keys-playing-p)
                                 (git-lines-chosen chosen section
                                                   (tuatara.buffer:buffer-local (current-buffer) 'git-shown)))))
    (unless patch (refuse "No change among the lines selected"))
    (when (git-lines-selected-p (current-buffer)) (drop-selection))
    (git-run doing (git-here) (git-apply-arguments how) (format nil done (git-hunks-words chosen section))
             :input patch)))

(defun git-stage-paths (top paths done)
  "Stage PATHS, files of the repository at TOP, in the background; say DONE once done."
  (let ((*git-acting-on* paths))
    (git-run "Staging" top (list* "add" *git-paths-from-input*) done :input (git-paths-input paths))))

(define-command git-stage (:cursors :once)
  "Stage the file on the line of the status, or on a section's title all of
its files; on a hunk, the hunk; with lines selected in hunks, those lines."
  (multiple-value-bind (chosen section) (git-hunks-chosen)
    (if chosen
        (if (eq section :staged)
            (refuse "Staged already")
            (git-apply-hunks chosen section :stage "Staging" "Staged ~a"))
        (multiple-value-bind (files section) (git-files (list-entry-at))
          (cond ((null files) (refuse "No file on this line"))
                ((eq section :staged) (refuse "Staged already"))
                ((eq section :ignored) (refuse "Ignored by git: it stages none of these"))
                (t (git-stage-paths (git-here) (mapcan #'git-entry-paths files)
                                    (format nil "Staged ~d file~:p" (length files)))))))))

(defun git-forget-paths (job top paths)
  "On JOB's thread: take PATHS, files of the repository at TOP, out of its
index, the files themselves left as they are, changed since they were staged
too."
  ;; -f for a file whose staged text is nowhere else: with --cached git never touches the file itself
  (git-job-output job top (list* "rm" "--cached" "-r" "-q" "-f" *git-paths-from-input*)
                  :input (git-paths-input paths)))

(defun git-unborn-p (job top)
  "On JOB's thread: true when the repository at TOP has no commit yet."
  (null (git-head-hash job top)))

(defun git-unstage-paths (top paths done)
  "Take PATHS, files of the repository at TOP, out of what is staged, in the
background: back to HEAD, or out of the index altogether in a repository
with no commit yet; say DONE once done."
  (let ((*git-acting-on* paths))
    (start-git-job "Unstaging"
                   (lambda (job)
                     (if (git-unborn-p job top)
                         (git-forget-paths job top paths)
                         (git-job-output job top (list* "restore" "--staged" *git-paths-from-input*)
                                         :input (git-paths-input paths))))
                   (lambda (text) (declare (ignore text)) (message "~a" done))
                   :refresh top)))

(define-command git-unstage (:cursors :once)
  "Unstage the file on the line of the status, or on a section's title all of
its files, a rename by both its names; on a hunk, the hunk; with lines
selected in hunks, those lines."
  (multiple-value-bind (chosen section) (git-hunks-chosen)
    (if chosen
        (if (eq section :staged)
            (git-apply-hunks chosen section :unstage "Unstaging" "Unstaged ~a")
            (refuse "Not staged"))
        (multiple-value-bind (files section) (git-files (list-entry-at))
          (cond ((null files) (refuse "No file on this line"))
                ((not (eq section :staged)) (refuse "Not staged"))
                (t (git-unstage-paths (git-here)
                                      (mapcan #'git-entry-paths files)
                                      (format nil "Unstaged ~d file~:p" (length files)))))))))

(defun git-file-inside-p (top path &optional (real-top (real-directory top)))
  "True when the file PATH, relative to TOP, the top of its repository, is
reached from TOP through directories alone, none of them a link, as far as where
they really are tells; REAL-TOP is where TOP really is."
  (let* ((name (string-right-trim "/" path))
         (slash (position #\/ name :from-end t)))
    (and real-top
         (equal (real-directory (tuatara.io:parent-path (concatenate 'string top name)))
                (concatenate 'string real-top (if slash (subseq name 0 (1+ slash)) ""))))))

(defun git-untracked-among (job top paths)
  "On JOB's thread: those of PATHS, files of the repository at TOP, that git
does not track, ignored ones too, as an EQUAL hash table of them, a directory
ending in / there when git tracks none of its files. Git is asked of those
paths, a thousand at a time or fewer long ones, files apart from directories,
so that a file is answered for itself and not by a directory holding it; a
name that is not UTF-8, which git can be given only on its standard input, is
looked for among all git does not track, a file in a directory git tracks
none of found by that directory. Complexity: O(length of PATHS' names), and O(untracked) more
when a name is not UTF-8."
  (let* ((untracked (make-hash-table :test 'equal))
         (raw (remove-if-not #'git-raw-name-p paths))
         (plain (remove-if #'git-raw-name-p paths))
         (directories (remove-if-not (lambda (path) (uiop:string-suffix-p path "/")) plain))
         (files (remove-if (lambda (path) (uiop:string-suffix-p path "/")) plain)))
    (dolist (group (list files directories))
      (loop with rest = group
            while rest
            ;; a thousand names, or fewer long ones, well within what a program may be given
            do (let ((some (loop with characters = 0
                                 for count below 1000
                                 while (and rest (or (zerop count) (< (+ characters (length (first rest))) 32768)))
                                 do (incf characters (length (first rest)))
                                 collect (pop rest))))
                 (dolist (path (uiop:split-string
                                (git-job-output job top (list* "ls-files" "-z" "--others" "--directory" "--" some))
                                :separator (list (code-char 0))))
                   (when (plusp (length path)) (setf (gethash path untracked) t))))))
    (when raw
      (let ((listed (make-hash-table :test 'equal)))
        (dolist (path (uiop:split-string (git-job-output job top (list "ls-files" "-z" "--others" "--directory"))
                                         :separator (list (code-char 0))))
          (setf (gethash path listed) t))
        (dolist (path raw)
          (when (or (gethash path listed)
                    ;; a file of a directory listed whole
                    (loop for slash = (position #\/ path) then (position #\/ path :start (1+ slash))
                          while (and slash (< (1+ slash) (length path)))
                          thereis (gethash (subseq path 0 (1+ slash)) listed)))
            (setf (gethash path untracked) t)))))
    untracked))

(defun git-trash-untracked (job top paths)
  "On JOB's thread: move to the trash those of PATHS, files of the repository
at TOP, that git still does not track and that are inside it (GIT-FILE-INSIDE-P),
a link moved as a link, never what it points to. Two values: the paths moved,
and those left as they are, each (PATH WHY)."
  (tuatara.io:with-places-looked-at-once ()
    (let ((untracked (git-untracked-among job top paths))
          (real-top (real-directory top))
          (moved '()) (left '()))
      (dolist (path paths)
        (cond ((not (gethash path untracked)) (push (list path "git tracks it now, or it is gone") left))
              ((not (git-file-inside-p top path real-top)) (push (list path "it is reached through a link") left))
              (t (handler-case (progn (trash-path-untrusted (concatenate 'string top path)) (push path moved))
                   (tuatara.io:file-system-error (e) (push (list path (princ-to-string e)) left))))))
      (values (nreverse moved) (nreverse left)))))

(defun git-reverse-work (top files section unborn)
  "The work, a function of the job, reversing the changes of FILES, each (PATH
KIND [ORIGINAL]), of SECTION of the status of the repository at TOP, UNBORN
when it has no commit yet. Files git has no earlier text of (GIT-NEW-FILE-P),
once taken out of the index, are moved to the trash (GIT-TRASH-UNTRACKED), the
file a new name was found to be renamed from put back. The changes of the others
are undone in the file, and for those staged in the index too, a rename under
both its names. A submodule is left as it is. It gives the paths whose changes
were undone, those moved to the trash, and those left as they are, each (PATH
WHY)."
  (lambda (job)
    (let* ((submodules (remove-if-not (lambda (kind) (string= kind "submodule")) files :key #'second))
           (files (remove "submodule" files :key #'second :test #'string=))
           (new '()) (changed '())
           ;; the names files had before, put back with them and not counted as files of their own
           (originals (make-hash-table :test 'equal)))
      (dolist (file files)
        (destructuring-bind (path &rest before) (git-entry-paths file)
          (if (git-new-file-p file section unborn) (push path new) (push path changed))
          (dolist (original before)
            (push original changed)
            (setf (gethash original originals) t))))
      (setf new (nreverse new) changed (nreverse changed))
      (when changed
        (git-job-output job top (append (list "restore") (and (eq section :staged) (list "--staged" "--worktree"))
                                        *git-paths-from-input*)
                        :input (git-paths-input changed)))
      (when (and new (member section '(:staged :unstaged)))
        (git-forget-paths job top new))
      (multiple-value-bind (moved left) (if new (git-trash-untracked job top new) (values '() '()))
        (values (remove-if (lambda (path) (gethash path originals)) changed)
                moved
                (append (mapcar (lambda (file)
                                  (list (first file) "a submodule, whose changes are its own repository's"))
                                submodules)
                        left))))))

(defun git-reverse-words (changed moved left)
  "What is said once changes are reversed: of how many files the changes
were undone (CHANGED), how many were moved to the trash (MOVED), and each
file left as it is and why (LEFT, each (PATH WHY))."
  (let ((parts (append (and changed (list (format nil "reversed the changes of ~d file~:p" (length changed))))
                       (and moved (list (format nil "moved ~d file~:p to the trash" (length moved))))
                       (mapcar (lambda (file)
                                 (format nil "left ~a as it is: ~a" (first file) (second file)))
                               left))))
    (if parts
        (let ((words (format nil "~{~a~^; ~}" parts)))
          (concatenate 'string (string-upcase (subseq words 0 1)) (subseq words 1)))
        "Nothing reversed")))

(alexandria:define-constant +no-copy-kept+ '(("It cannot be undone: git kept no copy of them." . :warning))
  :test #'equal
  :documentation "What the details of a question before changes are thrown away say, a warning always in view.")

(define-command git-reverse (:cursors :once)
  "Reverse the changes of the file on the line of the status (on a
section's title, of all its files), after asking, which says it cannot be
undone: git kept no copy of them. A file not tracked, or a new file or a
copy, staged or not, is moved to the trash instead, from where it can be put
back; a staged change is reversed in the index and the file both, a rename
under both its names; a submodule is left as it is. On a hunk, its changes
alone (a new file's one hunk is the file); with lines selected in hunks, those
lines."
  (multiple-value-bind (chosen section) (git-hunks-chosen)
    (cond ((or (null chosen)
               ;; the hunk of a new file is all of it, which has the trash to go to
               (and (not (git-lines-selected-p (current-buffer)))
                    (git-new-file-p (first (git-files (list-entry-at))) section (git-unborn-here-p))))
           (git-reverse-files))
          (t
           ;; before anything is asked
           (git-refuse-hunks chosen section)
           (when (yes-or-no-p* (format nil "Reverse ~a~:[~;, staged and in the file~]?"
                                       (git-hunks-words chosen section)
                                       (eq section :staged))
                               :details +no-copy-kept+)
             (git-apply-hunks chosen section (if (eq section :staged) :reverse-staged :reverse)
                              "Reversing changes" "Reversed ~a"))))))

(defun git-reverse-files ()
  "Reverse the changes of the file on the line of the status, or of all the
files of the section whose title it is, after asking, as \\[git-reverse] does."
  (multiple-value-bind (files section) (git-files (list-entry-at))
    (cond ((null files) (refuse "No file on this line"))
          ((eq section :unmerged) (git-refuse-in-conflict (first (first files))))
          ((let* ((unborn (git-unborn-here-p))
                  (new (count-if (lambda (file) (git-new-file-p file section unborn)) files))
                  (trash (= new (length files))))
             (yes-or-no-p* (format nil "~:[Reverse the changes of~;Move to the trash~] ~:[~*~a~;~d files~*~]~
                                        ~:[~;, staged and in the file~]?"
                                   trash (rest files) (length files) (first (first files))
                                   (and (not trash) (eq section :staged)))
                           :details (cond (trash nil)
                                          ((zerop new) +no-copy-kept+)
                                          (t (list (format nil "~d of them ~:*~[~;is~:;are~] new and moved to ~
                                                                the trash."
                                                           new)
                                                   '("The rest cannot be undone: git kept no copy of them."
                                                     . :warning))))))
           (let ((top (git-here))
                 (*git-acting-on* (mapcan #'git-entry-paths files)))
             (start-git-job "Reversing changes" (git-reverse-work top files section (git-unborn-here-p))
                            (lambda (changed moved left)
                              (when moved (trash-changed))
                              (message "~a" (git-reverse-words changed moved left))
                              (when left (note-command-failed)))
                            :refresh top))))))

(define-command git-toggle-diff (:cursors :once)
  "Show the changes of the file on the line of the status under it, in hunks,
the first *GIT-DIFF-LINES* of them, or no longer. On the line saying more lines
or files are not shown, show more of them. On a section's heading, or another
line of it (a commit, a stash, a file ignored), fold the section or unfold it,
as in every list in sections (\\[list-toggle-fold]). The files ignored are
folded at first, and read once opened."
  (let* ((entry (list-entry-at))
         (status (current-buffer))
         (shown (tuatara.buffer:buffer-local status 'git-shown))
         (limits (tuatara.buffer:buffer-local status 'git-shown-limits))
         (key (and (member (first entry) '(:file :hunk :more)) (cons (second entry) (third entry))))
         (top (git-here)))
    (cond ((eq (first entry) :more)
           (let ((step (if (cdr key) *git-diff-lines* *git-section-lines*)))
             (setf (gethash key limits) (+ (gethash key limits step) step)))
           (git-status-render status))
          ((or (null key) (eq (car key) :ignored))
           (let ((section (list-section-at status)))
             (if section
                 (list-toggle-section status section)
                 (refuse "No file on this line"))))
          ((gethash key shown) (remhash key shown) (remhash key limits) (git-status-render status))
          ((eq (second entry) :untracked) (refuse "Not tracked: no changes to show"))
          (t (let ((paths (git-shown-paths status key)))
               (start-git-job "Reading the changes" (lambda (job) (git-read-diff job top (car key) paths))
                              (lambda (diff)
                                (when (live-buffer-p status)
                                  (cond ((rest diff) (setf (gethash key shown) diff) (git-status-render status))
                                        ((git-diff-binary-p diff)
                                         (message "~a is binary: its changes are not shown as lines"
                                                  (cdr key))
                                         (note-command-failed))
                                        (t (refuse "No changes to show")))))
                              :quiet t))))))

(define-command git-next-section (:cursors :once)
  "Go to the next file or hunk of the status, or the next title."
  (git-go-to-section 1))

(define-command git-previous-section (:cursors :once)
  "Go to the previous file or hunk of the status, or the previous title."
  (git-go-to-section -1))

(defun git-go-to-section (direction)
  "Put point on the next line of the status (DIRECTION 1), or the previous
\(-1), that begins something: a section's title, a file, a hunk or a commit."
  (unless (list-step-entry (current-buffer) direction
                           :test (lambda (entry) (or (not (eq (first entry) :hunk)) (zerop (fifth entry)))))
    (refuse "No more ~:[above~;below~]" (plusp direction))))

(define-command git-visit (:cursors :once)
  "Visit the file on the line of the status, at the line of the hunk's line
point is on, a file in conflict at its first conflict, its conflicts shown
\(\\[conflict-markers-mode]); or show the commit or the stash on it, or a
submodule's status; a file deleted is said to be. On a section's heading,
fold or unfold the section, as in every list in sections."
  (let ((entry (list-entry-at))
        (top (git-here)))
    (case (first entry)
      ((:file :hunk)
       (let ((path (concatenate 'string top (third entry)))
             (hunk (and (eq (first entry) :hunk)
                        (nth (fourth entry)
                             (rest (gethash (cons (second entry) (third entry))
                                            (tuatara.buffer:buffer-local (current-buffer) 'git-shown)))))))
         (cond ((not (tuatara.io:path-kind path :follow nil)) (refuse "~a is deleted" (third entry)))
               ((eq (second entry) :unmerged)
                ;; its conflicts shown, and point at the first
                (let ((buffer (visit-path path)))
                  (unless (tuatara.io:safe-visit-p buffer)
                    (conflict-look-through buffer :tell t :go t))))
               ((and (visit-path path) hunk)
                (goto-shown (current-buffer) (git-line-start (current-buffer) (git-hunk-line hunk (fifth entry))))))))
      (:commit (git-show-commit top (second entry)))
      (:stash (git-show-commit top (third entry) :stash (second entry)))
      (:submodule (git-show-status (concatenate 'string top (string-right-trim "/" (second entry)) "/")))
      (:section (list-toggle-section (current-buffer) (second entry)))
      (t (refuse "No file or commit on this line")))))

(defun git-counted-text (buffer)
  "BUFFER's text, its lines counted. Refused while the lines of a large file
are still being counted in the background, which is never waited for."
  (unless (tuatara.buffer:buffer-indexed-p buffer)
    (refuse "The lines of ~a are still being counted: try again in a moment" (tuatara.buffer:buffer-name buffer)))
  (tuatara.buffer:buffer-text buffer))

(defun git-line-of (buffer position)
  "The line of BUFFER holding POSITION as git numbers lines (1 the first),
by newlines alone: a carriage return that no newline follows ends a line in
the editor, but not in git's patches (TUATARA.TEXT:BYTE->ROW). Refused while
the lines of a large file are still being counted (GIT-COUNTED-TEXT).
Complexity: O(log n)."
  (1+ (tuatara.text:byte->row (git-counted-text buffer) position)))

(defun git-line-start (buffer line)
  "Where the line LINE (1 the first) of BUFFER as git numbers lines begins
\(GIT-LINE-OF); the end of the text when it has fewer. Refused while the
lines of a large file are still being counted (GIT-COUNTED-TEXT).
Complexity: O(log n)."
  (tuatara.text:row->byte (git-counted-text buffer) (1- line)))

(defun git-file-hunk (how)
  "Stage (HOW :STAGE) or unstage (:UNSTAGE) the hunk of the current file at
point, as git has the file on disk, in the background. To unstage, point's
line is first found in what is staged, past the changes not staged above it
\(GIT-LINE-BEFORE-HUNKS)."
  (let* ((buffer (current-buffer))
         (file (tuatara.buffer:buffer-file buffer))
         (top nil))
    (cond ((null file) (refuse "No file here"))
          ((null (git-top-said buffer)))
          ((tuatara.buffer:buffer-modified-p buffer)
           (refuse "Save it first: git takes the hunk from the file on disk"))
          ((setf top (git-repository))
           (let ((line (git-line-of buffer (tuatara.buffer:buffer-point buffer)))
                 (*git-acting-on* (remove nil (list (git-file-here top)))))
             (start-git-job (if (eq how :stage) "Staging" "Unstaging")
                            (lambda (job)
                              (let* ((directory (tuatara.io:parent-path file))
                                     (name (list (tuatara.io:native-file-name file)))
                                     (diff (git-read-diff job directory (if (eq how :stage) :unstaged :staged) name))
                                     ;; the line as what is staged has it
                                     (at (if (eq how :stage)
                                             line
                                             (git-line-before-hunks (rest (git-read-diff job directory :unstaged name))
                                                                    line)))
                                     (hunk (find-if (lambda (h) (git-hunk-covers-p h at)) (rest diff))))
                                (when (git-diff-of-two-types-p diff)
                                  (throw 'git-failed (git-whole-only-words (first name))))
                                (when hunk
                                  (git-job-output job top (git-apply-arguments how)
                                                  :input (git-patch (first diff) (list hunk)
                                                                    :reverse (not (eq how :stage)))))
                                (and hunk t)))
                            (lambda (done)
                              (message (if done
                                           (if (eq how :stage)
                                               "Staged the hunk at line ~d"
                                               "Unstaged the hunk at line ~d")
                                           (if (eq how :stage)
                                               "No change at line ~d left to stage"
                                               "No change staged at line ~d"))
                                       (user-count-number (1- line) :line))
                              (unless done (note-command-failed))
                              (git-refresh-repository top))
                            :buffer buffer))))))

(define-command git-stage-hunk (:cursors :once)
  "Stage the hunk at point: in the status (\\[git]) the one on point's line,
as \\<git-status-mode>\\[git-stage] does; in a file's own buffer, saved, the change git sees at
point's line, as the file is on disk."
  (if (typep (buffer-major-mode (current-buffer)) 'git-status-mode)
      (git-stage)
      (git-file-hunk :stage)))

(define-command git-unstage-hunk (:cursors :once)
  "Unstage the hunk at point: in the status (\\[git]) the one on point's
line, as \\<git-status-mode>\\[git-unstage] does; in a file's own buffer, saved, the change staged
at point's line."
  (if (typep (buffer-major-mode (current-buffer)) 'git-status-mode)
      (git-unstage)
      (git-file-hunk :unstage)))

;;; Buffers of git's own

(defun git-set-top (buffer top)
  "Make BUFFER one of the repository at TOP: git acts there on it, files
asked for from it are looked for from its top, and why it is looked at
only, when it is, is kept for its mode line (GIT-LOOK-ONLY-OF)."
  (setf (tuatara.buffer:buffer-local buffer :git-top) top
        (buffer-given-directory buffer) top
        (tuatara.buffer:buffer-local buffer 'git-look-only) (git-look-only-reason top)))

(defun git-edit-buffer (control top mode text line &rest locals)
  "Show in another window a new buffer of the repository at TOP to edit, named
by CONTROL (GIT-BUFFER-NAME), holding TEXT, in MODE, point at the start of
LINE (0 the first), LOCALS, names and values in turn, set in it. GIT-GIVE-UP
kills it when given MODE."
  (let ((buffer (find-or-make-buffer (git-buffer-name control top))))
    (tuatara.buffer:widen-buffer buffer)
    (tuatara.buffer:buffer-replace buffer 0 (tuatara.buffer:buffer-size buffer) text)
    (set-major-mode buffer mode)
    (git-set-top buffer top)
    (setf (tuatara.buffer:buffer-local buffer 'git-edited-in) mode)
    (loop for (name value) on locals by #'cddr
          do (setf (tuatara.buffer:buffer-local buffer name) value))
    (setf (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-goto-line buffer line))
    (pop-to-buffer buffer :other t)))

(defun git-give-up (mode done elsewhere)
  "Kill the current buffer and say DONE when GIT-EDIT-BUFFER made it in MODE;
else say ELSEWHERE."
  (let ((buffer (current-buffer)))
    (if (eq (tuatara.buffer:buffer-local buffer 'git-edited-in) mode)
        (progn (tuatara.buffer:kill-buffer buffer) (message "~a" done))
        (message "~a" elsewhere))))

;;; Commits and stashes shown

(defun git-commit-at-point ()
  "The hash of the commit on point's line of a status (its Recent commits) or
of a log, or NIL."
  (let ((entry (and (git-here) (list-entry-at))))
    (cond ((git-commit-p entry) (git-commit-short entry))
          ((eq (first entry) :commit) (second entry))
          ((and (typep (buffer-major-mode (current-buffer)) 'git-log-mode) (stringp (first entry))) (first entry)))))

(defun git-text-buffer (name top text &key (mode 'diff-mode))
  "A buffer NAME showing TEXT (a string or a rope), what git printed for the
repository at TOP, read-only, in MODE, coloured as MODE colours it but read
as a support buffer is in modal editing (moving, selecting, copying, nothing
that edits), q closing it (VIEW-MADE-TEXT)."
  (let ((buffer (buffer-in-mode name mode)))
    (set-made-text buffer text)
    (setf (tuatara.buffer:buffer-point buffer) 0)
    (git-set-top buffer top)
    (view-made-text buffer)))

(defun git-show-output (doing top arguments name &key empty (mode 'diff-mode) environment after (select t))
  "Run git with ARGUMENTS (a list, or a function of the job giving one on its
thread) for the repository at TOP as a job doing DOING, and show what it
printed in the buffer NAME in MODE (GIT-TEXT-BUFFER) in another window,
selected unless SELECT is NIL, its text made on the job's thread, no more
than *GIT-SHOWN-LIMIT* of it; EMPTY is said when it printed nothing.
ENVIRONMENT is added to git's; AFTER, when given, is called however it ended,
else the work only reads."
  (start-git-job doing
                 (lambda (job)
                   (let ((arguments (if (functionp arguments) (funcall arguments job) arguments)))
                     (call-with-git-environment
                      environment top arguments
                      (lambda (environment)
                        (tuatara.text:octets->rope (coerce (git-job-octets job top arguments :environment environment
                                                                                            :limit *git-shown-limit*)
                                                           'tuatara.text:octets))))))
                 (lambda (rope)
                   (if (and empty (zerop (tuatara.text:rope-octet-length rope)))
                       (message "~a" empty)
                       (let ((buffer (git-text-buffer name top rope :mode mode)))
                         (if select
                             (pop-to-buffer buffer :other t)
                             (display-buffer buffer :other t)))))
                 :after after :quiet (null after)))

(defun git-show-commit (top name &key stash (select t))
  "Show the commit NAME of the repository at TOP in another window, selected
unless SELECT is NIL: what it says, the files it changes and its changes. With
STASH, a stash's name (stash@{0}), show the stash whose commit NAME is, its
buffer named by STASH, which another stash may have by now."
  (git-show-output (if stash "Reading the stash" "Reading the commit") top
                   (append (if stash (list "stash" "show") (list "show"))
                           *git-show-options* (list "--stat" "--patch" "--end-of-options" name))
                   (format nil (if stash "*git ~a*" "*git commit ~a*") (escape-controls (or stash name)))
                   :select select))

;;; Looked at only

(defparameter *git-look-only-commands*
  '(git git-toggle-diff git-next-section git-previous-section git-visit git-toggle-full-menus git-run-command
    git-blame git-diff-file git-stash-show git-worktree-status git-submodule-status
    git-log git-log-other git-log-branches git-log-all git-log-file git-reflog git-show-refs
    git-diff git-diff-staged git-diff-unstaged git-diff-revision git-diff-range git-diff-commit
    git-rewind git-rewind-older git-rewind-newer git-rewind-to git-rewind-show-commit git-rewind-copy-hash)
  "The git commands that only read, run in a repository looked at only as
anywhere; its menus open there too. Every other command whose name begins
with git- is refused there and dimmed in its menus and key hints
\(GIT-LOOK-ONLY-REFUSAL).")

(defun git-elsewhere-notes (top)
  "The lines a status of the repository at TOP says first of what git reads
from elsewhere than its directory: git's own directory, when its .git leads
elsewhere (GIT-DIRECTORY-ELSEWHERE), and in one not trusted the directories of
objects outside it its alternates name, its objects shown from there too."
  (append (let ((elsewhere (git-directory-elsewhere top)))
            (and elsewhere (list (format nil "Git's own directory: ~a, not this directory's .git" elsewhere))))
          (and (git-reads-only-p top)
               (mapcar (lambda (objects) (format nil "Objects also from: ~a, outside this repository" objects))
                       (git-shadow-elsewhere-of top)))))

(defun git-look-only-of (buffer)
  "Why the repository BUFFER, a git buffer, is for is looked at only, a
phrase, as it was last looked at (on making the buffer, at each reading of a
status, and when \\[trust-project] answers anew); NIL when it is not."
  (tuatara.buffer:buffer-local buffer 'git-look-only))

(defun git-look-only-line (why)
  "The line at the top of a status of a repository looked at only for WHY, a
phrase: that it is, why, and what that means."
  (format nil "Look only: ~a. Git reads this repository and runs nothing of it; what would change it is ~
               dimmed~:[~; (~a trusts it)~]"
          why (string= why "it is not trusted") (substitute-command-keys "\\[trust-project]")))

(defun git-look-only-mode-line (editor buffer)
  "Mode line function, just before the buffer's name: Look only, in
:mode-line-look-only, in every git buffer of a repository looked at only."
  (declare (ignore editor))
  (and (git-look-only-of buffer) (list " Look only " :mode-line-look-only)))

(defun git-command-p (command)
  "True when COMMAND is one of git's: its name begins with git- or is git."
  (let ((name (symbol-name command)))
    (and (eq (symbol-package command) (find-package '#:tuatara.git))
         (or (string= name "GIT") (uiop:string-prefix-p "GIT-" name)))))

(defun git-changing-command-p (command)
  "True when COMMAND is one of git's that changes a repository: not of *GIT-LOOK-ONLY-COMMANDS*, nor a menu."
  (and (git-command-p command)
       (not (member command *git-look-only-commands*))
       (not (menu-named command))))

(defun git-look-only-words (command top why)
  "What is said when COMMAND, one that changes a repository, is asked for in the one at TOP, looked at only for WHY."
  (escape-controls (format nil "~(~a~) is not run: ~a is looked at only (~a), and git only reads there"
                           command (abbreviated-path top) why)))

(defun git-look-only-refusal (command buffer)
  "What to say instead of running COMMAND in BUFFER when it is a git command
that changes a repository (GIT-CHANGING-COMMAND-P) and
BUFFER is of a repository looked at only: a git buffer of one, or a file or
directory in one; else NIL."
  (when (git-changing-command-p command)
    (multiple-value-bind (why top) (git-look-only-here buffer)
      (and why (git-look-only-words command top why)))))

(defun git-look-only-here (buffer)
  "Why the repository BUFFER is of, a git buffer's (GIT-LOOK-ONLY-OF) or the
one its file or directory is in, is looked at only, a phrase, and its top, as
two values; NIL when it is not. For a buffer not of git, the answer is kept
with the buffer while it stands in the same directory, and looked for again
on a thread of its own once a second old (TUATARA.RUNTIME:KEPT-ANSWER): the
menus, key hints and M-x ask it of many commands at a time, and the editor
waits on the file system only the first time."
  (if (git-here buffer)
      (values (git-look-only-of buffer) (git-here buffer))
      (let ((kept (or (tuatara.buffer:buffer-local buffer 'git-look-only-seen)
                      (setf (tuatara.buffer:buffer-local buffer 'git-look-only-seen)
                            (tuatara.runtime:make-kept-answer)))))
        (destructuring-bind (top . why)
            (tuatara.runtime:kept-answer kept (git-top-directory buffer) 1
                                         (lambda (directory)
                                           (let ((top (directory-repository-top directory)))
                                             (cons top (and top (project-look-only-reason top))))))
          (values why top)))))

(defun git-trust-changed (root)
  "After whether the project at ROOT is trusted was answered anew: each git
buffer of a repository there, or within it, looks again whether it is looked at only, and
each status shown reads its repository again."
  (let ((real (real-directory root)))
    (dolist (buffer tuatara.buffer:*buffers*)
      (let ((kept (tuatara.buffer:buffer-local buffer 'git-look-only-seen)))
        (when kept (tuatara.runtime:forget-kept-answer kept)))
      (let ((top (git-here buffer)))
        (when (and top real (let ((own (real-directory top))) (and own (tuatara.io:path-within-p own real))))
          (setf (tuatara.buffer:buffer-local buffer 'git-look-only) (git-look-only-reason top))
          (when (typep (buffer-major-mode buffer) 'git-status-mode)
            (git-status-render buffer)
            (git-refresh-status buffer)))))))

(commands-for-mode 'git-status-mode "a repository's status (\\[git])"
                   'git-stage 'git-unstage 'git-reverse 'git-toggle-diff 'git-next-section 'git-previous-section
                   'git-visit 'git-toggle-full-menus 'list-toggle-fold 'list-toggle-all-folds)

(defmethod visit-entry ((mode git-log-mode) list entry other)
  "Show the commit on the line, with OTHER the log kept selected."
  (declare (ignore list))
  (let ((hash (cond ((git-commit-p entry) (git-commit-short entry))
                    ((stringp (first entry)) (first entry)))))
    (if hash
        (git-show-commit (git-here) hash :select (not other))
        (refuse "No commit on this line"))))

(defmethod list-entry-noun ((mode git-log-mode))
  "A log's entries are commits."
  "commit")

(defun install-git ()
  "Bind \\`C-x g' to \\[git] and the keys of its status (j and k left to move
by lines, h to close and l to visit, as in every list); and let a save, and
git run from anywhere, look at its repository again (GIT-WATCH-TICK), the
directories of git's own files watched on disk for it. A repository looked at
only says so in its buffers' mode lines, refuses what would change it, and
is looked at again when \\[trust-project] answers anew; the shadows of
repositories not trusted that sessions no longer running left are deleted
on a thread of its own.
Then the keys of the rest: commits, stashes, branches, the log, remotes,
history, references, files, rewinding, the repository's parts, patches and
rimu's git column."
  (define-key *global-keymap* "C-x g" 'git)
  (define-keys *git-status-keymap* '(("s" git-stage) ("u" git-unstage) ("x" git-reverse) ("TAB" git-toggle-diff)
                                     ("RET" git-visit) ("l" git-visit) ("C-f" git-visit)
                                     ("n" git-next-section) ("p" git-previous-section) ("S-TAB" list-toggle-all-folds)))
  (declare-list-kind 'git-status-mode :plain)
  (pushnew 'git-after-save *after-save-functions*)
  (pushnew 'git-look-only-mode-line *mode-line-name-functions*)
  (pushnew 'git-look-only-refusal *command-refusal-functions*)
  (pushnew 'git-trust-changed *trust-changed-functions*)
  (pushnew 'git-watch-tick *tick-functions*)
  (follow-directories-for 'git-watched-directories 'git-directories-changed :tells t)
  (install-git-commits)
  (install-git-stash)
  (install-git-branches)
  (install-git-log)
  (install-git-remote)
  (install-git-history)
  (install-git-references)
  (install-git-files)
  (install-git-rewind)
  (install-git-repository)
  (install-git-patches)
  (install-rimu-git))
