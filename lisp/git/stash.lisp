;;;; lisp/git/stash.lisp --- Stashes: changes put aside, brought back, dropped, made a branch.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; In a status z opens the stash menu: z puts every change
;;;; aside (asking for a message), i only what is staged, x every change but
;;;; keeping what is staged in place; a applies a stash, p applies and drops
;;;; it, d drops it, b makes a branch of it, v shows it. A status lists the
;;;; stashes; on one, RET shows it and the menu's actions take it first.

(in-package #:tuatara.git)

(defun git-stash-at-point ()
  "The stash on point's line of a status, or NIL."
  (git-entry-at :stash))

(defun git-ask-stash (prompt top then)
  "Ask with PROMPT for a stash of the repository at TOP, offered with their
subjects (the one on point's line first, else the latest), then call THEN
with its name (stash@{0}) and its hash; said so when there is none."
  (let* ((state (tuatara.buffer:buffer-local (current-buffer) 'git-state))
         ;; by its hash: another may have its name by now
         (at (third (assoc (git-stash-at-point) (and state (git-state-stashes state)) :test #'equal)))
         (read '()))
    (flet ((shown (stash) (format nil "~a ~a" (first stash) (escape-controls (second stash)))))
      (git-ask-one-of "Reading the stashes" top #'git-stashes prompt "No stash"
                      (lambda (name)
                        (let ((stash (assoc name read :test #'string=)))
                          (when stash (funcall then name (third stash)))))
                      :candidates (lambda (stashes)
                                    (setf read stashes)
                                    (mapcar (lambda (stash) (make-candidate (shown stash) :value (first stash)))
                                            stashes))
                      :default (lambda (stashes)
                                 (shown (or (find at stashes :key #'third :test #'equal) (first stashes))))))))

(defun git-run-on-stash (doing top arguments name hash done)
  "Run git stash with ARGUMENTS and then the stash NAME for the repository at
TOP, as a job doing DOING, and say DONE once it has. A stash made or dropped
while the question was open gives NAME to another: when its commit is not HASH
any more, nothing is done, which is said."
  (start-git-job doing
                 (lambda (job)
                   (unless (equal hash (string-trim '(#\Newline)
                                                    (git-job-try job top (list "rev-parse" "--verify" "-q" name))))
                     (throw 'git-failed (format nil "~a is another stash now: nothing was done" name)))
                   (git-job-output job top (append (list "stash") arguments (list name))))
                 (lambda (text) (declare (ignore text)) (message "~a" done))
                 :refresh top))

(defun git-stash-push (doing done arguments)
  "Put changes aside as a stash with a message asked for (git's own, WIP on
the branch, when none is typed), git stash push given ARGUMENTS and the
stash menu's switches; DOING is said while it works, DONE once it has."
  (with-git-repository (top switches)
    (let ((message (read-string "Stash message (none for git's own): ")))
      (git-run doing top (append (list "stash" "push") arguments switches
                                 (and (plusp (length message)) (list "-m" message)))
               done))))

(define-command git-stash (:cursors :once)
  "Put every change aside as a stash, staged or not, with a message asked
for; the files go back to the last commit. The stash menu's switches take
files not tracked (-u), and ignored ones (-a), too."
  (git-stash-push "Stashing" "Put the changes aside" '()))

(define-command git-stash-index (:cursors :once)
  "Put only what is staged aside as a stash, with a message asked for; the
changes not staged stay."
  (git-stash-push "Stashing what is staged" "Put what is staged aside" (list "--staged")))

(define-command git-stash-keep-index (:cursors :once)
  "Put every change aside as a stash, with a message asked for, keeping what
is staged in place in the files and staged."
  (git-stash-push "Stashing" "Put the changes aside, what is staged kept" (list "--keep-index")))

(define-command git-stash-apply (:cursors :once)
  "Bring the changes of a stash, asked for, back into the files, the stash
kept; git says when they meet changes of their own."
  (with-git-repository (top)
    (git-ask-stash "Apply stash: " top
                   (lambda (name hash)
                     (git-run-on-stash "Applying a stash" top (list "apply") name hash
                                       (format nil "Applied ~a" name))))))

(define-command git-stash-pop (:cursors :once)
  "Bring the changes of a stash, asked for, back into the files and drop it;
one whose changes meet others is kept, said so."
  (with-git-repository (top)
    (git-ask-stash "Pop stash: " top
                   (lambda (name hash)
                     (git-run-on-stash "Popping a stash" top (list "pop") name hash
                                       (format nil "Popped ~a" name))))))

(define-command git-stash-drop (:cursors :once)
  "Drop a stash, asked for, after asking: its changes are gone."
  (with-git-repository (top)
    (git-ask-stash "Drop stash: " top
                   (lambda (name hash)
                     (when (yes-or-no-p* (format nil "Drop ~a?" name) :details "It cannot be undone.")
                       (git-run-on-stash "Dropping a stash" top (list "drop") name hash
                                         (format nil "Dropped ~a" name)))))))

(define-command git-stash-branch (:cursors :once)
  "Make a new branch, asked for, of a stash, asked for: checked out at the
commit the stash was made on, its changes brought back, the stash dropped."
  (with-git-repository (top)
    (git-ask-stash "Branch from stash: " top
                   (lambda (name hash)
                     (let ((branch (git-read-name (format nil "Branch from ~a: " name) '())))
                       (when branch
                         (git-run-on-stash "Making a branch of a stash" top (list "branch" branch) name hash
                                           (format nil "On the new branch ~a, ~a brought back" branch name))))))))

(define-command git-stash-show (:cursors :once)
  "Show a stash, asked for: the files it changes and its changes."
  (with-git-repository (top)
    (git-ask-stash "Show stash: " top (lambda (name hash)
                                         (declare (ignore hash))
                                         (git-show-commit top name :stash t)))))

(define-menu git-stash-menu (:title "Stash" :show git-menu-shows-p :note git-menu-note)
  "Open the stash menu: put changes aside (all, only what is staged, or
keeping it), apply, pop, drop or show a stash, or make a branch of one.
\\`C-h' there lists every action."
  ("Put aside"
   ("z" "Every change" git-stash)
   ("i" "What is staged" git-stash-index)
   ("x" "Keeping what is staged" git-stash-keep-index))
  ("Bring back"
   ("a" "Apply" git-stash-apply)
   ("p" "Pop" git-stash-pop)
   ("b" "As a branch" git-stash-branch))
  ("Other"
   ("v" "Show" git-stash-show)
   ("d" "Drop" git-stash-drop))
  ("Switches"
   ("- u" "Files not tracked too" :switch "--include-untracked")
   ("- a" "Ignored files too" :switch "--all")))

(defun install-git-stash ()
  "Bind the stash menu to z in a status."
  (define-keys *git-status-keymap* '(("z" git-stash-menu))))
