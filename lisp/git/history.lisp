;;;; lisp/git/history.lisp --- Merging, rebasing, cherry-picking, reverting and resetting.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; In a status m opens the merge menu, R the rebase menu, A the cherry-pick
;;;; menu, _ the revert menu and X the reset menu. Each that
;;;; can stop half way (files changed both sides) goes on (c), skips (s) or
;;;; stops (a) from its menu, and the status says what git is in the middle
;;;; of. Git keeps the messages it would ask to be edited as they are; what
;;;; would lose changes not committed is asked first.

(in-package #:tuatara.git)

(defparameter *git-keep-messages* (list "GIT_EDITOR=true")
  "What git is given where it would open an editor on a message (going on
with a rebase, a merge stopped half way): the message kept as it is.")

(defun git-commit-candidate (commit)
  "COMMIT, a GIT-COMMIT, as a candidate of a question: its short hash and
subject, its date beside them, its hash taken."
  (make-candidate (format nil "~a ~a" (git-commit-short commit) (escape-controls (git-commit-subject commit)))
                  :value (git-commit-short commit) :annotation (git-commit-date commit)))

(defun git-ask-revision (prompt top then &key commits-only details)
  "Ask with PROMPT for a revision of the repository at TOP, DETAILS shown
beside the question when given: a branch, a tag, or one of the latest
commits, offered with its subject (the commit on point's line first, of
whatever branch it is, else HEAD); anything else git takes may be typed. With
COMMITS-ONLY a commit alone, one of the latest or the one on point's line.
Then call THEN with it. The candidates are made in the background with what
they offer."
  (let ((at (git-commit-at-point)))
    (git-ask "Reading the revisions" top
             (lambda (job top) (git-revision-candidates job top at commits-only))
             (lambda (candidates default)
               (if (null candidates)
                   (refuse "No commit yet")
                   (let ((revision (completing-read-value prompt candidates
                                                          :keep-order t :require-match commits-only
                                                          :default (candidate-string default) :details details)))
                     (cond ((zerop (length revision)))
                           ((git-revision-p revision) (funcall then revision))
                           (t (refuse "Not a name git takes: ~a" revision)))))))))

(defun git-revision-candidates (job top at commits-only)
  "On JOB's thread: what GIT-ASK-REVISION offers for the repository at TOP, in
order, and the one offered first, as two values. They are HEAD, when it has a
commit, the branches and tags, and the latest commits; the commits alone with
COMMITS-ONLY. AT, the hash of the commit on point's line or NIL, is the first
offered, read by itself when it is none of the latest, as one of another
branch's log is. None on a branch with no commit in a repository with no
other."
  (flet ((commits (arguments) (mapcar #'git-commit-candidate (parse-git-commits (git-job-try job top arguments))))
         (at-among (candidates) (and at (find at candidates :key #'candidate-result :test #'equal))))
    (let* ((latest (commits (git-log-arguments *git-log-length*)))
           (elsewhere (and at (not (at-among latest))
                           (commits (append (git-log-arguments 1) (list "--end-of-options" at "--")))))
           (names (and (not commits-only)
                       (git-lines job top (list "for-each-ref" "--format=%(refname:short)"
                                                "refs/heads" "refs/remotes" "refs/tags"))))
           (candidates (append (and latest (not commits-only) (list (make-candidate "HEAD")))
                               (mapcar #'make-candidate names) elsewhere latest)))
      (values candidates (or (first elsewhere) (at-among candidates) (first candidates))))))

(defun git-revision-p (text)
  "True when TEXT may be given to git as a revision: as GIT-NAME-P, but that
it may hold spaces, as HEAD@{2 days ago} and :/a subject do."
  (and (string= text (string-trim " " text)) (git-name-p (remove #\Space text))))

(defun git-files-skip-resets (job top what)
  "On JOB's thread: the files of the repository at TOP that git WHAT --skip
puts back to HEAD, their changes lost: those staged or in conflict, and for a
rebase those changed on disk too, in the order of their names."
  (flet ((changed (&rest options)
           (remove "" (uiop:split-string (git-job-output job top (append (list "diff" "--name-only" "-z" "--no-renames"
                                                                               "--no-ext-diff" "--ignore-submodules")
                                                                         options (list "HEAD" "--")))
                                         :separator (list (code-char 0)))
                   :test #'string=)))
    ;; a file staged and then put back on disk differs from HEAD in the index alone
    (let ((staged (changed "--cached")))
      (if (string= what "rebase")
          (sort (union staged (changed) :test #'string=) #'string<)
          staged))))

(defun git-sequence-skip (what noun top)
  "Skip the commit git WHAT, called NOUN, stopped at in the repository at TOP
\(GIT-SEQUENCE-STEP), after asking when changes in the files are lost with it, which
no recorded key answers (ASK-UNRECORDED)."
  (git-ask "Looking for changes" top
           (lambda (job top) (git-files-skip-resets job top what))
           (lambda (files)
             (if files
                 (ask-unrecorded
                  "Not skipped: changes in the files are lost with this commit"
                  (lambda ()
                    (git-sequence-step
                     what noun :skip top
                     :ask "Skip this commit?"
                     :details (details-lines
                               '(("These files go back to the last commit; what was changed in them is lost:"
                                  . :warning))
                               (names-shown files)))))
                 (git-sequence-step what noun :skip top)))))

(defun git-sequence-step (what noun step top &key ask details)
  "Go on with, skip or stop (STEP :CONTINUE, :SKIP or :ABORT) what git is in
the middle of, WHAT a git command (rebase, merge, cherry-pick, revert, am)
and NOUN what it is called, at TOP; ASK, when given, is asked first, with
DETAILS shown beside it."
  (when (or (null ask) (yes-or-no-p* ask :details details))
    (git-run (ecase step (:continue "Going on") (:skip "Skipping") (:abort "Stopping"))
             top (list what (ecase step (:continue "--continue") (:skip "--skip") (:abort "--abort")))
             (ecase step
               (:continue (format nil "Went on with the ~a" noun))
               (:skip (format nil "Skipped a step of the ~a" noun))
               (:abort (format nil "Stopped the ~a: as before it began" noun)))
             :environment *git-keep-messages*)))

(defmacro define-git-sequence-commands (what noun &key (skip t))
  "Define the commands going on with, skipping a commit of (with SKIP), and
stopping the WHAT (a git command, a string) git is in the middle of, NOUN
saying what it is in their documentation."
  (flet ((name (step) (intern (format nil "GIT-~:@(~a~)-~a" what step) :tuatara.git)))
    `(progn
       (define-command ,(name "CONTINUE") (:cursors :once)
         ,(format nil "Go on with the ~a stopped half way, once the files git could not join are put right ~
                       and staged."
                  noun)
         (with-git-repository (top) (git-sequence-step ,what ,noun :continue top)))
       ,@(when skip
           `((define-command ,(name "SKIP") (:cursors :once)
               ,(format nil "Skip the commit the ~a stopped at and go on with the next, after asking when ~
                             changes in the files are lost with it."
                        noun)
               (with-git-repository (top) (git-sequence-skip ,what ,noun top)))))
       (define-command ,(name "ABORT") (:cursors :once)
         ,(format nil "Stop the ~a, after asking: the branch and the files go back to where they were before ~
                       it began."
                  noun)
         (with-git-repository (top)
           (git-sequence-step ,what ,noun :abort top
                                          :ask ,(format nil "Stop the ~a?" noun)
                                          :details '(("What was done for it is lost." . :warning))))))))

;;; Merging

(defun git-commit-keys ()
  "The keys that commit what is staged from a status, as bound now."
  (substitute-command-keys "\\<git-status-mode>\\[git-commit-menu] c"))

(defun git-merge-with (doing done arguments)
  "Merge a branch asked for into the one checked out, git merge given
ARGUMENTS and the merge menu's switches, DOING said meanwhile and DONE, a
format given the branch and the keys that commit (GIT-COMMIT-KEYS), once done."
  (with-git-repository (top switches)
    (git-ask-branch "Merge: " top
                    (lambda (branch current)
                      (declare (ignore current))
                      (git-run doing top (append (list "merge") arguments switches (list branch))
                               (format nil done branch (git-commit-keys)) :environment *git-keep-messages*))
                    :remote t)))

(define-command git-merge (:cursors :once)
  "Merge a branch, asked for, into the one checked out, committing it with
git's own message; files changed on both sides stop it half way, said so in
the status (\\<git-status-mode>\\[git-commit-menu] c commits once they are
put right, \\[git-merge-menu] a stops it)."
  (git-merge-with "Merging" "Merged ~a" (list "--no-edit")))

(define-command git-merge-no-commit (:cursors :once)
  "Merge a branch, asked for, without committing: the merge is left staged,
to look at and commit (\\<git-status-mode>\\[git-commit-menu] c) or stop
\(\\[git-merge-menu] a)."
  (git-merge-with "Merging" "Merged ~a, not committed: ~a commits it" (list "--no-commit" "--no-ff")))

(define-command git-merge-squash (:cursors :once)
  "Bring the changes of a branch, asked for, into the files and stage them as
one change, not a merge: \\<git-status-mode>\\[git-commit-menu] c commits them."
  (git-merge-with "Squashing" "~a's changes staged as one: ~a commits them" (list "--squash")))

(define-git-sequence-commands "merge" "merge" :skip nil)

(define-menu git-merge-menu (:title "Merge" :show git-menu-shows-p :note git-menu-note)
  "Open the merge menu: merge a branch, committed or not, squash its changes
into one, or stop a merge stopped half way. \\`C-h' there lists every action."
  ("Merge a branch"
   ("m" "Merge" git-merge)
   ("n" "Without committing" git-merge-no-commit)
   ("s" "Squashed, staged" git-merge-squash))
  ("Stopped half way"
   ("c" "Commit it" git-merge-continue)
   ("a" "Stop the merge" git-merge-abort))
  ("Switches"
   ("- f" "Only if it can simply move on" :switch "--ff-only")
   ("- n" "Always a merge commit" :switch "--no-ff")))

;;; Rebasing

(define-command git-rebase-upstream (:cursors :once)
  "Rebase the branch checked out on its upstream: its own commits made again
after the upstream's."
  (with-git-repository (top switches)
    (git-run "Rebasing" top (list* "rebase" switches) "Rebased on the upstream" :environment *git-keep-messages*)))

(define-command git-rebase-onto (:cursors :once)
  "Rebase the branch checked out on a revision asked for: its commits since
they parted made again after it."
  (with-git-repository (top switches)
    (git-ask-revision "Rebase on: " top
                      (lambda (revision)
                        (git-run "Rebasing" top (append (list "rebase") switches (list revision))
                                 (format nil "Rebased on ~a" revision) :environment *git-keep-messages*)))))

(define-git-sequence-commands "rebase" "rebase")

(define-menu git-rebase-menu (:title "Rebase" :show git-menu-shows-p :note git-menu-note)
  "Open the rebase menu: rebase the branch on its upstream or a revision, or
go on with, skip a commit of, or stop a rebase stopped half way. \\`C-h'
there lists every action."
  ("Rebase on"
   ("u" "The upstream" git-rebase-upstream)
   ("e" "A revision asked for" git-rebase-onto))
  ("Change the commits"
   ("i" "As a list says" git-rebase-interactive))
  ("Stopped half way"
   ("c" "Go on" git-rebase-continue)
   ("s" "Skip this commit" git-rebase-skip)
   ("a" "Stop the rebase" git-rebase-abort))
  ("Switches"
   ("- A" "Put changes aside meanwhile" :switch "--autostash")
   ("- q" "Fold fixups and squashes in" :switch "--autosquash")))

;;; Rebasing as a list says

(defun git-sequence-editor (body)
  "The program git is told to edit its list of commits with: a shell function
of the list's path doing BODY, a shell command where $1 is that path."
  (format nil "f() { ~a; }; f" body))

(defun git-rebase-todo-lines (text &optional (comment "#"))
  "The lines of a rebase's list TEXT that are not comments, those beginning
with COMMENT (GIT-COMMENT-STRING), or empty."
  (remove-if (lambda (line)
               (let ((l (string-left-trim '(#\Space #\Tab) line)))
                 (or (zerop (length l)) (uiop:string-prefix-p comment l))))
             (uiop:split-string text :separator '(#\Newline))))

(defun git-comment-string (job top &optional todo)
  "On JOB's thread: what begins a comment line of a message git wrote in the
repository at TOP, or of TODO, a rebase's list. That is its
core.commentString or core.commentChar, # when neither is set. With auto, it
is # for a message, which git writes its comments in with #, and for TODO the
first character of its last line, git's help at its end being comments."
  (let ((set (loop for name in '("core.commentString" "core.commentChar")
                   for (text ok) = (multiple-value-list (git-job-try job top (list "config" "--get" name)))
                   for value = (string-right-trim '(#\Newline) text)
                   when (and ok (plusp (length value))) return value)))
    (cond ((null set) "#")
          ((string-equal set "auto")
           (let ((last (and todo (find-if (lambda (line) (plusp (length line)))
                                          (reverse (uiop:split-string todo :separator '(#\Newline)))))))
             (if last (subseq last 0 1) "#")))
          (t set))))

(defun git-reword-line-p (line)
  "The hash and subject of LINE of a rebase's list when it rewords a commit
\(reword or r), as two values; the # git writes before the subject, and the
# empty after an empty commit's, left out. NIL for a line whose hash git
would read as an option (beginning with -)."
  (let ((words (tuatara.text:split-words (string-trim '(#\Space #\Tab) line) '(#\Space #\Tab))))
    (when (and (member (first words) '("reword" "r") :test #'string=) (second words) (git-name-p (second words)))
      (let* ((subject (cddr words))
             (subject (if (equal (first subject) "#") (rest subject) subject))
             (subject (if (equal (last subject 2) '("#" "empty")) (butlast subject 2) subject)))
        (values (second words) (format nil "~{~a~^ ~}" subject))))))

(defun git-rebase-list (job top base switches directory)
  "What GIT-REBASE-INTERACTIVE shows, read on JOB's thread, with DIRECTORY as
GIT-READ-REBASE-TODO has it. Four values are git's list or NIL, what git said
when it made none, what was checked out and where the branches were before the
list, so that a commit made since is found out, and git's comment
\(GIT-COMMENT-STRING)."
  (let ((head (list (git-current-branch job top) (git-head-hash job top) (git-branch-hashes job top))))
    (multiple-value-bind (todo said) (git-read-rebase-todo job top base switches directory)
      (values todo said head (and todo (git-comment-string job top todo))))))

(define-command git-rebase-interactive (:cursors :once)
  "Rebase the commits after a revision asked for (the commit on point's line
first) as a list says. Git's own list of them is shown to change, a line a
commit, pick keeping one, reword giving it a new subject, edit stopping at
it, squash and fixup folding it into the one above, drop leaving it out,
the lines in the order wanted. \\<git-rebase-mode>\\[git-rebase-todo-finish]
rebases as the list says, \\[git-rebase-todo-cancel] gives it up. The rebase
menu's switches go with it (--autosquash orders fixups first)."
  (with-git-repository (top switches)
    (git-ask-revision "Rebase the commits after: " top
                      (lambda (base)
                        (let ((directory (new-private-directory (private-cache-directory "git/"))))
                          (start-git-job "Reading the commits to rebase"
                                         (lambda (job) (git-rebase-list job top base switches directory))
                                         (lambda (todo said head comment)
                                           (cond ((null todo)
                                                  (refuse "git made no list of commits after ~a to rebase~@[: ~a~]"
                                                          base
                                                          (and said (plusp (length said))
                                                               (git-failure-words "rebase" said))))
                                                 ((null (git-rebase-todo-lines todo comment))
                                                  (refuse "No commits after ~a to rebase" base))
                                                 (t (git-show-rebase-todo top base switches head todo comment))))
                                         :after (lambda () (delete-private-directory directory))
                                         :quiet t))))))

(defun git-read-rebase-todo (job top base switches directory)
  "On JOB's thread: git's own list of the commits of the repository at TOP
after BASE, the rebase given SWITCHES, or NIL and what git said when it made
none. Nothing is rebased and nothing in the files or staged is touched.
DIRECTORY, private and empty, holds what is needed for it."
  (let* ((copy (concatenate 'string directory "todo-from-git"))
         ;; git writes its list, which is copied out, then the rebase is given up: the editor fails, and git
         ;; starts nothing
         (editor (git-sequence-editor (format nil "cp \"$1\" ~a; exit 1" (tuatara.text:shell-quoted copy))))
         ;; putting changes aside brings them back with nothing staged, so the list is made without
         (index (and (git-autostash-p job top switches) (git-index-without-changes job top directory)))
         (said (nth-value 3 (run-git top (append (list "-c" "rebase.autoStash=false" "-c" "rebase.instructionFormat=%s"
                                                       "rebase" "-i")
                                                 (remove "--autostash" switches :test #'string=)
                                                 (list base))
                                     :environment (append (list (concatenate 'string "GIT_SEQUENCE_EDITOR=" editor))
                                                          index *git-keep-messages*)
                                     :cancel (tuatara.runtime:job-cancel job)
                                     :errors t))))
    (if (eq :regular (tuatara.io:path-kind copy :follow nil))
        (tuatara.io:file-text copy :limit tuatara.io:*memory-read-limit*)
        (values nil said))))

(defun git-autostash-p (job top switches)
  "On JOB's thread: true when a rebase of the repository at TOP given SWITCHES
puts changes aside meanwhile: with --autostash, or with rebase.autoStash set."
  (or (member "--autostash" switches :test #'string=)
      (string= "true" (string-right-trim '(#\Newline)
                                         (git-job-try job top (list "config" "--type=bool" "--get"
                                                                    "rebase.autoStash"))))))

(defun git-index-without-changes (job top directory)
  "On JOB's thread: what to add to git's environment for it to take the files
of the repository at TOP as unchanged and nothing as staged: an index of its
own in DIRECTORY holding HEAD, its files marked as not to be looked at.
Complexity: O(files git tracks)."
  (let ((environment (list (format nil "GIT_INDEX_FILE=~aindex" directory))))
    (git-job-output job top (list "read-tree" "HEAD") :environment environment)
    (git-job-output job top (list "update-index" "-z" "--assume-unchanged" "--stdin")
                    :environment environment
                    :input (git-job-output job top (list "ls-files" "-z") :environment environment))
    environment))

(defun git-show-rebase-todo (top base switches head todo comment)
  "Show git's list TODO of the commits of the repository at TOP after BASE to
change, the rebase to take SWITCHES, HEAD what was checked out as it was made
\(GIT-REBASE-BY-LIST). The line put above it to say what the keys do begins
with COMMENT, git's comment (GIT-COMMENT-STRING)."
  (git-edit-buffer "*git rebase: ~a*" top 'git-rebase-mode
                   (format nil "~a ~a~%~a"
                           comment
                           (substitute-command-keys
                            (concatenate 'string "\\<git-rebase-mode>\\[git-rebase-todo-finish] rebases as these "
                                         "lines say, \\[git-rebase-todo-cancel] gives it up."))
                           todo)
                   1
                   'git-rebase (list base switches head)))

(defun git-ask-new-subjects (lines)
  "Ask the new subject of each commit LINES, a rebase's list, reword, as a
list of each (HASH SUBJECT) in order, and true as a second value; NIL, said
so, once one is given none, which git would not commit."
  (let ((subjects '()))
    (dolist (line lines (values (nreverse subjects) t))
      (multiple-value-bind (hash subject) (git-reword-line-p line)
        (when hash
          (let ((new (read-string (format nil "New subject of ~a: " hash) :initial subject)))
            (when (zerop (length (string-trim '(#\Space #\Tab) new)))
              (message "~a was given no subject: nothing was rebased" hash)
              (note-command-failed)
              (return nil))
            (push (list hash new) subjects)))))))

(defun git-moved-branch (job top lines hashes)
  "On JOB's thread: a branch of the repository at TOP that LINES, a rebase's
list, would move too (its update-ref lines, as rebase.updateRefs has git
write) and that is no longer at the commit HASHES (GIT-BRANCH-HASHES) has it
at; NIL when there is none."
  (let ((moved (loop for line in lines
                     for words = (tuatara.text:split-words (string-trim '(#\Space #\Tab) line) '(#\Space #\Tab))
                     when (and (member (first words) '("update-ref" "u") :test #'string=) (second words))
                       collect (second words))))
    (when moved
      (let ((now (git-branch-hashes job top)))
        (flet ((hash (ref hashes) (cdr (assoc ref hashes :test #'string=))))
          (find-if-not (lambda (ref) (equal (hash ref hashes) (hash ref now))) moved))))))

(defun git-rebase-by-list (job top lines subjects arguments head)
  "On JOB's thread: rebase the repository at TOP, git rebase given ARGUMENTS,
as LINES say, SUBJECTS the new ones of its reword lines (GIT-ASK-NEW-SUBJECTS).
Two values: true when git stopped half way, and what it said when it stopped
because it could not go on, NIL when it was told to stop there. HEAD lists
where the repository was when LINES were made: the branch checked out, its
commit and those of all branches (GIT-BRANCH-HASHES). JOB ends, the repository
as it was, when git would not begin, or when HEAD, or another branch LINES
would move, is elsewhere now: a commit made since is in none of them, and would
be lost. The files git is given are in a directory of their own, deleted once
git is done."
  (let* (;; where git keeps the list, and the messages beside it, while it rebases
         (kept (concatenate 'string (git-directory job top) "rebase-merge/"))
         (messages '())
         (directory (new-private-directory (private-cache-directory "git/"))))
    (flet ((under-way-p () (tuatara.io:path-kind kept :follow nil))
           (reworded (hash)
             ;; the commit made as it was, then its message replaced, a line beginning with # kept, an
             ;; empty commit amended as it is. One that was skipped or came out empty left HEAD where it was,
             ;; and the commit there keeps its message.
             (let* ((subject (second (find hash subjects :key #'first :test #'string=)))
                    (body (git-output-line job top (list "log" "-1" "--format=%b" "--end-of-options" hash)))
                    (name (format nil "tuatara-message-~d" (1+ (length messages))))
                    (file (concatenate 'string directory name))
                    (before (tuatara.text:shell-quoted (concatenate 'string kept "tuatara-head"))))
               (tuatara.io:write-private-file file (format nil "~a~@[~%~%~a~]~%" subject
                                                           (and (plusp (length body)) body)))
               (push file messages)
               (format nil "exec git rev-parse HEAD > ~a~%pick ~a~%~a~a"
                       before hash
                       (format nil "exec test \"$(git rev-parse HEAD)\" = \"$(cat ~a)\" || " before)
                       (format nil "git commit --amend --only --allow-empty --cleanup=whitespace -F ~a"
                               (tuatara.text:shell-quoted (concatenate 'string kept name)))))))
      (unwind-protect
           (let ((todo (concatenate 'string directory "todo")))
             (when (under-way-p)
               (throw 'git-failed "a rebase is stopped half way already: go on with it or stop it first"))
             (let ((undone "nothing was rebased, as this list is of the commits before that"))
               (destructuring-bind (branch hash branches) head
                 (git-check-head job top undone :branch branch :hash hash)
                 (let ((moved (git-moved-branch job top lines branches)))
                   (when moved
                     (throw 'git-failed (format nil "~a is at another commit now: ~a"
                                                (cl-ppcre:regex-replace "^refs/heads/" moved "") undone))))))
             (tuatara.io:write-private-file
              todo (format nil "~{~a~%~}" (mapcar (lambda (line)
                                                    (let ((hash (git-reword-line-p line)))
                                                      (if hash (reworded hash) line)))
                                                  lines)))
             (let ((editor (git-sequence-editor
                            (format nil "cp ~a \"$1\"~@[ && cp ~{~a~^ ~} \"$(dirname \"$1\")\"~]"
                                    (tuatara.text:shell-quoted todo)
                                    (mapcar #'tuatara.text:shell-quoted (reverse messages))))))
               (multiple-value-bind (text ok said)
                   (git-job-try job top (append (list "rebase" "-i") arguments)
                                :errors t
                                :environment (list* (format nil "GIT_SEQUENCE_EDITOR=~a" editor)
                                                    (append *git-english* *git-keep-messages*)))
                 (let ((words (and (not ok) (git-failure-words "rebase" (if (plusp (length said)) said text)))))
                   (cond ((under-way-p) (values t words))
                         (ok (values nil nil))
                         (t (tuatara.runtime:job-check-stop)
                            (throw 'git-failed words)))))))
        (delete-private-directory directory)))))

(define-command git-rebase-todo-finish (:cursors :once)
  "Rebase as this list says: each reword line asks the commit's new subject
first (the rest of its message kept), then git rebases in the background.
The new messages go with the list into git's own directory of the rebase,
where they stay until the rebase ends, stopped half way and gone on with
too. When git would not begin (changes in the files, say), it says why and
the list stays, to be carried out once that is put right. So it does when a
commit was made or another branch checked out since the list was shown, on a
branch below that the list moves along too (rebase.updateRefs) as well."
  (let* ((buffer (current-buffer))
         (top (git-here))
         (rebase (tuatara.buffer:buffer-local buffer 'git-rebase)))
    (if (null rebase)
        (refuse "Not a rebase's list")
        (destructuring-bind (base switches head) rebase
          (let ((lines (uiop:split-string (tuatara.buffer:buffer-string buffer) :separator '(#\Newline))))
            (multiple-value-bind (subjects ok) (git-ask-new-subjects lines)
              (when ok
                (start-git-job "Rebasing"
                               (lambda (job)
                                 (git-rebase-by-list job top lines subjects (append switches (list base)) head))
                               (lambda (stopped said)
                                 ;; carried out, or as far as git has got: going on with it needs the list no more
                                 (when (live-buffer-p buffer) (tuatara.buffer:kill-buffer buffer))
                                 (message "~a"
                                          (cond (said said)
                                                (stopped
                                                 (substitute-command-keys
                                                  (concatenate 'string "Stopped at a commit to edit: "
                                                               "\\<git-status-mode>\\[git-commit-menu] a amends it, "
                                                               "\\[git-rebase-menu] c goes on")))
                                                (t "Rebased as the list said"))))
                               :refresh top))))))))

(define-command git-rebase-todo-cancel (:cursors :once)
  "Give up this rebase's list: nothing is rebased."
  (git-give-up 'git-rebase-mode "Not rebased" "Not a rebase's list"))

;;; Cherry-picking and reverting

(defun git-apply-commit (what doing done arguments)
  "Apply a commit, asked for (the one on point's line first; a branch's name
for its newest commit, from any branch), as git WHAT (cherry-pick, revert)
does with ARGUMENTS and the menu's switches, DOING said meanwhile and DONE,
a format given the commit and the keys that commit (GIT-COMMIT-KEYS), once
done."
  (with-git-repository (top switches)
    (git-ask-revision (format nil "~@(~a~) commit: " what) top
                      (lambda (revision)
                        (git-run doing top (append (list what) arguments switches (list revision))
                                 (format nil done revision (git-commit-keys)) :environment *git-keep-messages*)))))

(define-command git-cherry-pick (:cursors :once)
  "Make a commit, asked for (the one on point's line of a status or a log
first, or another branch's newest by the branch's name), again on the branch
checked out, with its message."
  (git-apply-commit "cherry-pick" "Cherry-picking" "Cherry-picked ~a" '()))

(define-command git-cherry-pick-no-commit (:cursors :once)
  "Bring the changes of a commit, asked for, into the files and stage them, not committed."
  (git-apply-commit "cherry-pick" "Cherry-picking" "~a's changes staged: ~a commits them" (list "--no-commit")))

(define-git-sequence-commands "cherry-pick" "cherry-pick")

(define-menu git-cherry-pick-menu (:title "Cherry-pick" :show git-menu-shows-p :note git-menu-note)
  "Open the cherry-pick menu: make a commit again on this branch, or bring its
changes in uncommitted; go on with, skip or stop one stopped half way.
\\`C-h' there lists every action."
  ("Pick a commit"
   ("A" "Pick" git-cherry-pick)
   ("n" "Its changes, not committed" git-cherry-pick-no-commit))
  ("Stopped half way"
   ("c" "Go on" git-cherry-pick-continue)
   ("s" "Skip this commit" git-cherry-pick-skip)
   ("a" "Stop" git-cherry-pick-abort))
  ("Switches"
   ("- x" "Say where it came from" :switch "-x")
   ("- s" "Sign off" :switch "--signoff")
   ("- f" "Simply move on when it can" :switch "--ff")))

(define-command git-revert (:cursors :once)
  "Make a commit undoing a commit asked for (the one on point's line of a
status or a log first), with git's message saying so."
  (git-apply-commit "revert" "Reverting" "Reverted ~a" (list "--no-edit")))

(define-command git-revert-no-commit (:cursors :once)
  "Undo the changes of a commit, asked for, in the files and stage that, not committed."
  (git-apply-commit "revert" "Reverting" "~a undone, staged: ~a commits it" (list "--no-commit")))

(define-git-sequence-commands "revert" "revert")

(define-menu git-revert-menu (:title "Revert" :show git-menu-shows-p :note git-menu-note)
  "Open the revert menu: make a commit undoing another, or undo it in the
files uncommitted; go on with, skip or stop one stopped half way. \\`C-h'
there lists every action."
  ("Revert a commit"
   ("_" "Revert" git-revert)
   ("n" "Undone, not committed" git-revert-no-commit))
  ("Stopped half way"
   ("c" "Go on" git-revert-continue)
   ("s" "Skip this commit" git-revert-skip)
   ("a" "Stop" git-revert-abort))
  ("Switches"
   ("- s" "Sign off" :switch "--signoff")))

;;; Bisecting

(defun git-bisect-words (text)
  "What is said after a step of a bisection: git's line naming the first bad
commit, or the one saying how many are left to try, else its first line."
  (let ((lines (tuatara.text:split-words text '(#\Newline))))
    (or (find-if (lambda (l) (search "is the first" l)) lines)
        (find-if (lambda (l) (uiop:string-prefix-p "Bisecting:" l)) lines)
        (first lines)
        "Done")))

(define-command git-bisect-start (:cursors :once)
  "Begin looking for the commit that brought a fault in: a revision that has
it (HEAD when nothing is typed) and one that has not are asked for, and git
checks out one between to try; B g, B b and B s then say it is good, bad, or
not to be tried."
  (with-git-repository (top)
    (git-ask-revision "Bad revision (has the fault): " top
                      (lambda (bad)
                        (git-ask-revision "Good revision (has not): " top
                                          (lambda (good)
                                            (git-run "Bisecting" top (list "bisect" "start" bad good) #'git-bisect-words
                                                    :environment *git-english*)))))))

(defmacro define-git-bisect-step (name word doc)
  "Define the command NAME, documented by DOC, saying git bisect WORD of the commit checked out."
  `(define-command ,name (:cursors :once)
     ,doc
     (with-git-repository (top)
       (git-run "Bisecting" top (list "bisect" ,word) #'git-bisect-words :environment *git-english*))))

(define-git-bisect-step git-bisect-good "good" "Say the commit checked out has not the fault: git tries one after it.")
(define-git-bisect-step git-bisect-bad "bad" "Say the commit checked out has the fault: git tries one before it.")
(define-git-bisect-step git-bisect-skip "skip" "Say the commit checked out cannot be tried: git tries one beside it.")

(define-command git-bisect-reset (:cursors :once)
  "Stop looking: HEAD goes back to where it was when the bisection began."
  (with-git-repository (top)
    (git-run "Stopping the bisection" top (list "bisect" "reset") "Stopped bisecting: back where it began")))

(define-command git-bisect-run (:cursors :once)
  "Let a command asked for, run by the shell in the repository, say of each
commit tried whether it has the fault (it fails) or not (it succeeds, 125 for
one not to be tried), until the first bad commit is found."
  (with-git-repository (top)
    (let ((command (read-string "Test command: "
                                :details "Run by the shell in the repository at each commit tried: it succeeds
for a good one, fails for a bad one, and exits with 125 for one not to be
tried.")))
      (when (plusp (length command))
        (git-run "Bisecting" top (list "bisect" "run" "sh" "-c" command) #'git-bisect-words
                 :environment *git-english*)))))

(define-menu git-bisect-menu (:title "Bisect" :show git-menu-shows-p :note git-menu-note)
  "Open the bisect menu: look for the commit that brought a fault in, saying
of each commit tried whether it is good or bad, or letting a command say.
\\`C-h' there lists every action."
  ("Look for the first bad commit"
   ("B" "Begin" git-bisect-start)
   ("x" "Let a command say" git-bisect-run))
  ("The commit tried"
   ("g" "Good" git-bisect-good)
   ("b" "Bad" git-bisect-bad)
   ("s" "Skip" git-bisect-skip))
  ("Done"
   ("r" "Stop" git-bisect-reset)))

;;; Resetting

(defun git-reset-to (how prompt done &key ask details)
  "Move the branch checked out to a revision asked for with PROMPT, as git
reset HOW (--soft, --mixed, --keep, --hard) does, DONE a format given it,
saying once done; ASK, a format given it too, is asked first when given,
with DETAILS shown beside it."
  (with-git-repository (top)
    (git-ask-revision prompt top
                      (lambda (revision)
                        (when (or (null ask) (yes-or-no-p* (format nil ask revision) :details details))
                          (git-run "Resetting" top (list "reset" how revision "--") (format nil done revision)))))))

(define-command git-reset-mixed (:cursors :once)
  "Move the branch checked out to a revision asked for, what is staged put
back to it too, the files as they are (their changes shown as not staged)."
  (git-reset-to "--mixed" "Reset to: " "Reset to ~a, the files as they were"))

(define-command git-reset-soft (:cursors :once)
  "Move the branch checked out to a revision asked for, what is staged and
the files as they are (the commits' changes shown as staged)."
  (git-reset-to "--soft" "Reset to (soft): " "Reset to ~a, what is staged as it was"))

(define-command git-reset-keep (:cursors :once)
  "Move the branch checked out to a revision asked for, the files with it,
keeping changes not committed; git refuses when they would be lost."
  (git-reset-to "--keep" "Reset to (keep): " "Reset to ~a, changes not committed kept"))

(define-command git-reset-hard (:cursors :once)
  "Move the branch checked out to a revision asked for, what is staged and
the files with it, after asking: changes not committed are lost."
  (git-reset-to "--hard" "Reset to (hard): " "Reset to ~a, files and all"
                :ask "Reset everything to ~a?"
                :details '(("Changes not committed are lost and cannot be got back." . :warning))))

(define-command git-reset-file (:cursors :once)
  "Put a file, the one on point's line of a status or the current one, back
to how a revision asked for has it, staged, after asking: its changes not
committed are lost."
  (with-git-file (top path :missing "No file here to put back")
    (git-ask-revision "Put the file back to: " top
                      (lambda (revision)
                        (when (yes-or-no-p* (format nil "Put it back to ~a?" revision)
                                            :details (list path '("Its changes not committed are lost." . :warning)))
                          (git-run "Putting a file back" top (list "checkout" revision "--" path)
                                   (format nil "Put ~a back to ~a" path revision))))
                      :details (escape-controls path))))

(commands-for-mode 'git-rebase-mode "a rebase's list" 'git-rebase-todo-finish 'git-rebase-todo-cancel)

(define-menu git-reset-menu (:title "Reset" :show git-menu-shows-p :note git-menu-note)
  "Open the reset menu: move the branch to a revision, keeping what is staged,
the files, or changes not committed, or nothing; or put a file back to a
revision. \\`C-h' there lists every action."
  ("Move the branch to a revision"
   ("m" "Keeping the files" git-reset-mixed)
   ("s" "Keeping the files and what is staged" git-reset-soft)
   ("K" "Keeping changes not committed" git-reset-keep)
   ("H" "Keeping nothing" git-reset-hard))
  ("A file"
   ("f" "Put back to a revision" git-reset-file)))

(defun install-git-history ()
  "Bind the merge menu to m, the rebase menu to R, the cherry-pick menu to A,
the revert menu to _, the reset menu to X and the bisect menu to B in a
status, and C-c C-c and C-c C-k in a rebase's list."
  (define-keys *git-status-keymap* '(("m" git-merge-menu) ("R" git-rebase-menu) ("A" git-cherry-pick-menu)
                                     ("_" git-revert-menu) ("X" git-reset-menu) ("B" git-bisect-menu)))
  (define-keys (mode-keymap 'git-rebase-mode) '(("C-c C-c" git-rebase-todo-finish) ("C-c C-k" git-rebase-todo-cancel))))
