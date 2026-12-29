;;;; lisp/git/remote.lisp --- Fetching, pulling and pushing, each from a menu of its own.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; In a status f opens the fetch menu, F the pull menu and P the push menu,
;;;; each from or to the branch's upstream, from or to a remote asked
;;;; for, every remote, tags. Git never asks for a password on the terminal
;;;; (the editor's) and never runs a program an address names (it goes only
;;;; over https, ssh, git and to directories here, these last never for a
;;;; submodule, whose address the repository names); the keys and
;;;; credentials it needs come from your agent and helpers. What ssh asks, a
;;;; server's key it has not seen or a key's passphrase, is put to you in the
;;;; minibuffer as for a server's files (remote/asking.lisp): ssh itself adds
;;;; a key you accept to your known hosts, and refuses a changed one, which is
;;;; said plainly and never offered. With nobody to ask, a desktop's window asks
;;;; for a passphrase and a key ssh does not know is refused, saying so. A pull
;;;; with no switch only moves the branch on (fast-forward); a forced push is
;;;; asked first.

(in-package #:tuatara.git)

(defparameter *git-protocols* "https:ssh:git:file"
  "The protocols git may reach a server by, as GIT_ALLOW_PROTOCOL lists them:
https, ssh, git and directories on this computer.")

(defparameter *git-submodule-protocols* "https:ssh:git"
  "The protocols git may reach the addresses a repository's .gitmodules names
by, as GIT_ALLOW_PROTOCOL lists them: no directory on this computer, for
whoever wrote that file chose the address, not you.")

(defun git-into-submodules-p (top arguments)
  "On a job's thread: true when git running ARGUMENTS for the repository at
TOP may clone what .gitmodules names. Git submodule may, but for submodule
add, whose address is given it; so may any command told to take the submodules
too, and a pull or a fetch where the settings say every command does
\(submodule.recurse)."
  (let* ((words (git-command-words arguments))
         (command (first words))
         (options (subseq words 0 (position "--" words :test #'string=))))
    (or (and (equal command "submodule")
             (not (equal "add" (find-if-not (lambda (word) (uiop:string-prefix-p "-" word)) (rest words)))))
        (some (lambda (word)
                (or (string= word "--recursive")
                    (and (uiop:string-prefix-p "--recurse-submodules" word)
                         (string/= word "--recurse-submodules=no"))))
              options)
        (and (member command '("pull" "fetch") :test #'equal)
             ;; with the settings given before the command, as it would have them
             (equal (format nil "true~%")
                    (git-job-try nil top (append (ldiff arguments words)
                                                 (list "config" "--type=bool" "--get" "submodule.recurse"))))))))

(defun git-network-environment (settings &optional (protocols *git-protocols*))
  "What git is given to fetch or push, with SETTINGS, each (KEY VALUE), of its
configuration besides, by PROTOCOLS alone, when nobody is asked what ssh asks
\(GIT-NETWORK-VARIABLES)."
  (git-network-variables nil nil settings protocols))

(defun git-network-variables (ssh asking settings &optional (protocols *git-protocols*))
  "The environment (NAME=VALUE strings) git reaches a server with, SETTINGS,
each (KEY VALUE), of its configuration besides: only by PROTOCOLS, a list as
GIT_ALLOW_PROTOCOL takes it, which git holds to whatever its configuration
says (protocol.NAME.allow), so never to run a program an address names
\(ext::, or NAME:: for a helper git-remote-NAME), nor the ssh a repository's
own configuration names. The keys and credentials it needs come from your
agent and helpers. Ssh is run by its full path, the system's
\(TUATARA.IO:SYSTEM-PROGRAM), never one a PATH naming the repository's own
directory would find. With SSH, the command running ssh, and ASKING, its
environment (CALL-ANSWERING-SSH), what ssh asks is put to you in the
minibuffer: a key not seen before, a key's passphrase. Without, a key's
passphrase the agent does not hold is asked in ssh's own window on a desktop
\(SSH-WINDOW-ASKPASS), never on the terminal, with no desktop ssh asks
nothing and fails, and a server whose key ssh does not know yet is refused.
With no ssh installed, git is given a command that fails at once. Ssh keeps its
log and its error output, where a server's banner comes, in
*GIT-SSH-DIRECTORY*, when it is set, so that neither passes for git's words,
each connection its own there, as git may reach several servers."
  (let* ((askpass (and (null ssh) (ssh-window-askpass)))
         (program (or (first ssh) (system-ssh)))
         ;; a shell runs it: the path quoted unless plain; with none, a failure of the shell's own, found nowhere
         (word (cond ((null program) "exit 1 #")
                     ((plain-path-p program) program)
                     (t (tuatara.text:shell-quoted program))))
         ;; git's shell puts the host and the command after it, and its process ID, another each time, for $$
         (kept (if *git-ssh-directory*
                   (destructuring-bind (option log &rest level) (ssh-log-arguments *git-ssh-directory*)
                     (format nil " ~a ~a.$$~{ ~a~} 2>>~a.$$" option (tuatara.text:shell-quoted log) level
                             (tuatara.text:shell-quoted (ssh-error-path *git-ssh-directory*))))
                   "")))
    (append (cond (ssh (cons (format nil "GIT_SSH_COMMAND=~a~{ ~a~}~a" word (rest ssh) kept) asking))
                  (askpass
                   (list (format nil "GIT_SSH_COMMAND=~a -o StrictHostKeyChecking=yes~a" word kept)
                         (format nil "SSH_ASKPASS=~a" askpass) "SSH_ASKPASS_REQUIRE=force"))
                  (t (list (format nil "GIT_SSH_COMMAND=~a -o BatchMode=yes~a" word kept))))
            (list (format nil "GIT_ALLOW_PROTOCOL=~a" protocols) (format nil "GIT_CONFIG_COUNT=~d" (length settings)))
            (loop for (key value) in settings
                  for i from 0
                  collect (format nil "GIT_CONFIG_KEY_~d=~a" i key)
                  collect (format nil "GIT_CONFIG_VALUE_~d=~a" i value)))))

(defun call-with-git-environment (environment top arguments function)
  "On a job's thread, call FUNCTION with ENVIRONMENT, the NAME=VALUE strings
given to git running ARGUMENTS for the repository at TOP. :NETWORK first in it,
for git reaching a server, adds GIT-NETWORK-VARIABLES', no directory here among
the places it may reach when it takes their addresses from .gitmodules
\(GIT-INTO-SUBMODULES-P), and what ssh asks is put to you in the minibuffer
meanwhile when someone can answer (CALL-ANSWERING-SSH)."
  (if (eq (first environment) :network)
      (call-answering-ssh (format nil "the server of git ~a" (or (first (git-command-words arguments)) ""))
                          (lambda (ssh asking directory)
                            (let ((*git-ssh-directory* directory))
                              (funcall function
                                       (append (git-network-variables ssh asking '()
                                                                      (if (git-into-submodules-p top arguments)
                                                                          *git-submodule-protocols*
                                                                          *git-protocols*))
                                               (rest environment))))))
      (funcall function environment)))

(defparameter *git-network-commands* '("fetch" "pull" "push" "clone" "ls-remote" "fetch-pack" "send-pack"
                                       "submodule" "subtree" "svn" "maintenance")
  "The git commands that may reach a server (GIT-REACHES-SERVER-P).")

(defun git-reaches-server-p (words)
  "True when git run with WORDS may reach a server: its command (after any
options before it) is one of *GIT-NETWORK-COMMANDS*, is remote update, show,
prune or set-head, remote add fetching at once (-f), or archive asked of a
remote. A git alias is not told from the command it is for."
  (destructuring-bind (&optional command &rest rest) (git-command-words words)
    (flet ((option-p (word) (uiop:string-prefix-p "-" word)))
      (cond ((null command) nil)
            ((member command *git-network-commands* :test #'string=) t)
            ((string= command "archive") (some (lambda (word) (uiop:string-prefix-p "--remote" word)) rest))
            ((string= command "remote")
             (let ((action (find-if-not #'option-p rest)))
               (or (and (member action '("update" "show" "prune" "set-head") :test #'equal) t)
                   (and (equal action "add")
                        ;; -f alone, among other letters (-ft), or written out
                        (some (lambda (word)
                                (or (string= word "--fetch")
                                    (and (option-p word) (not (uiop:string-prefix-p "--" word)) (find #\f word) t)))
                              rest)))))))))

(defun git-no-editor-environment (words)
  "The environment (NAME=VALUE strings) in which git run with WORDS opens no
editor, there being no terminal for one: what would have opened it fails,
saying which menus write a message and change commits. Nothing for a command
whose own -c options name an editor."
  (unless (some (lambda (word)
                  (or (uiop:string-prefix-p "core.editor=" word) (uiop:string-prefix-p "sequence.editor=" word)))
                (ldiff words (git-command-words words)))
    (let ((editor (git-sequence-editor
                   (format nil "echo ~a >&2; exit 1"
                           (tuatara.text:shell-quoted
                            (substitute-command-keys
                             (concatenate 'string "error: no editor opens for a command typed here: "
                                          "\\<git-status-mode>\\[git-commit-menu] c writes a commit's message, "
                                          "\\[git-rebase-menu] i rebases as a list says")))))))
      (list (format nil "GIT_EDITOR=~a" editor) (format nil "GIT_SEQUENCE_EDITOR=~a" editor)))))

(defun git-over-network (doing top arguments done)
  "Run git with ARGUMENTS for the repository at TOP over the network, as a job
doing DOING, saying DONE once it has (GIT-RUN), and that it works in the
background meanwhile; what ssh asks is put to you (CALL-WITH-GIT-ENVIRONMENT)."
  (git-run doing top arguments done :environment '(:network))
  (say-in-background doing))

(defun git-ask-remote (prompt top then)
  "Ask with PROMPT for a remote of the repository at TOP (origin first when
it has one), then call THEN with its name; said so when it has none."
  (git-ask-one-of "Reading the remotes" top #'git-remote-names prompt
                  (substitute-command-keys "No remote: \\[git-remote-add] adds one")
                  (lambda (remote) (when (git-name-p remote) (funcall then remote)))
                  :default (lambda (remotes) (if (member "origin" remotes :test #'string=) "origin" (first remotes)))))

;;; Fetching

(define-command git-fetch (:cursors :once)
  "Fetch the commits of the branch's upstream remote (or origin) that this
repository has not, the branches checked out left as they are."
  (with-git-repository (top switches)
    (git-over-network "Fetching" top (list* "fetch" switches) "Fetched")))

(define-command git-fetch-all (:cursors :once)
  "Fetch from every remote."
  (with-git-repository (top switches)
    (git-over-network "Fetching from every remote" top (list* "fetch" "--all" switches) "Fetched from every remote")))

(define-command git-fetch-remote (:cursors :once)
  "Fetch from a remote asked for."
  (with-git-repository (top switches)
    (git-ask-remote "Fetch from: " top
                    (lambda (remote)
                      (git-over-network "Fetching" top (append (list "fetch") switches (list remote))
                                        (format nil "Fetched from ~a" remote))))))

(define-menu git-fetch-menu (:title "Fetch" :show git-menu-shows-p :note git-menu-note)
  "Open the fetch menu: fetch from the upstream remote, a remote asked for, or
every remote. \\`C-h' there lists every action."
  ("Fetch from"
   ("u" "The upstream remote" git-fetch)
   ("e" "A remote asked for" git-fetch-remote)
   ("a" "Every remote" git-fetch-all))
  ("Switches"
   ("- p" "Forget branches gone from the remote" :switch "--prune")
   ("- t" "Every tag" :switch "--tags")))

;;; Pulling

(defun git-pull-arguments (arguments)
  "ARGUMENTS for git pull, with --ff-only added when none of them says how
to bring in commits the branch cannot simply move on to."
  (if (intersection arguments '("--rebase" "--no-rebase") :test #'string=)
      arguments
      (cons "--ff-only" arguments)))

(define-command git-pull (:cursors :once)
  "Bring in the upstream's commits: only when the branch can simply move on
to them (fast-forward), unless the pull menu says to rebase (-r) or merge
\(-m) when it cannot. With HEAD detached there is no branch to bring them in to."
  (with-git-repository (top switches)
    (git-ask "Reading the branch" top #'git-current-branch
             (lambda (branch)
               (if branch
                   (git-over-network "Pulling" top (list* "pull" (git-pull-arguments switches)) "Pulled")
                   (message "HEAD is detached: no branch to pull into"))))))

(defun git-remote-branches (job top remote)
  "On JOB's thread (with JOB NIL, the thread calling it): the branches of
REMOTE, a remote of the repository at TOP, as this repository last fetched
them, named without the remote's name, which may hold a slash."
  (let ((prefix (format nil "refs/remotes/~a/" remote)))
    (mapcar (lambda (name) (subseq name (length prefix)))
            (git-lines job top (list "for-each-ref" "--format=%(refname)" prefix)))))

(define-command git-pull-from (:cursors :once)
  "Bring in the commits of a branch, asked for, of a remote asked for, as \\[git-pull] does."
  (with-git-repository (top switches)
    (git-ask-remote "Pull from remote: " top
                    (lambda (remote)
                      (git-ask "Reading the branches" top
                               (lambda (job top)
                                 (values (git-remote-branches job top remote) (git-current-branch job top)))
                               (lambda (branches current)
                                 (let ((branch (git-read-name (format nil "Pull from ~a's branch: " remote) branches
                                                              :default current)))
                                   (when branch
                                     (git-over-network "Pulling" top
                                                       (append (list "pull") (git-pull-arguments switches)
                                                               (list remote branch))
                                                       (format nil "Pulled ~a from ~a" branch remote))))))))))

(define-menu git-pull-menu (:title "Pull" :show git-menu-shows-p :note git-menu-note)
  "Open the pull menu: bring in the upstream's commits, or a branch's of a
remote asked for. \\`C-h' there lists every action."
  ("Pull from"
   ("u" "The upstream" git-pull)
   ("e" "A branch asked for" git-pull-from))
  ("When the branch cannot simply move on"
   ("- r" "Rebase on them" :switch "--rebase")
   ("- m" "Merge them" :switch "--no-rebase"))
  ("Switches"
   ("- A" "Put changes aside meanwhile" :switch "--autostash")))

;;; Pushing

(defun git-push-allowed-p (arguments)
  "True when a push with ARGUMENTS may go: one forcing the remote, which can
take away commits it has, only once asked."
  (cond ((member "--force" arguments :test #'string=)
         (yes-or-no-p* "Force the push?"
                       :details '(("Commits the remote has that this branch has not are taken away." . :warning))))
        ((member "--force-with-lease" arguments :test #'string=)
         (yes-or-no-p* "Force the push, if the remote has nothing new?"
                       :details '(("Its commits not on this branch go, unless it has new ones since the last fetch."
                                   . :warning))))
        (t t)))

(define-command git-push (:cursors :once)
  "Push the branch to its upstream, in the background; the push menu's
switches go with it (a forced push asked first)."
  (with-git-repository (top switches)
    (when (git-push-allowed-p switches)
      (git-over-network "Pushing" top (list* "push" switches) "Pushed"))))

(define-command git-push-elsewhere (:cursors :once)
  "Push the branch checked out to a remote asked for, under its own name; -u
in the push menu makes that its upstream."
  (with-git-repository (top switches)
    (git-ask "Reading the branch" top #'git-current-branch
             (lambda (branch)
               (if (null branch)
                   (message "HEAD is detached: no branch to push")
                   (git-ask-remote (format nil "Push ~a to: " branch) top
                                   (lambda (remote)
                                     (when (git-push-allowed-p switches)
                                       (git-over-network "Pushing" top
                                                         (append (list "push") switches (list remote branch))
                                                         (format nil "Pushed ~a to ~a" branch remote))))))))))

(define-command git-push-tags (:cursors :once)
  "Push every tag to the upstream remote (or origin)."
  (with-git-repository (top switches)
    (when (git-push-allowed-p switches)
      (git-over-network "Pushing the tags" top (list* "push" "--tags" switches) "Pushed the tags"))))

(define-command git-push-tag (:cursors :once)
  "Push a tag, asked for, to a remote asked for."
  (with-git-repository (top switches)
    (git-ask-tag "Push tag: " top
                 (lambda (tag)
                   (git-ask-remote (format nil "Push ~a to: " tag) top
                                   (lambda (remote)
                                     (when (git-push-allowed-p switches)
                                       (git-over-network "Pushing a tag" top
                                                         (append (list "push") switches
                                                                 (list remote (format nil "refs/tags/~a" tag)))
                                                         (format nil "Pushed ~a to ~a" tag remote)))))))))

(define-menu git-push-menu (:title "Push" :show git-menu-shows-p :note git-menu-note)
  "Open the push menu: push the branch to its upstream or a remote asked for,
every tag or one; its switches force, set the upstream, try only, skip the
hooks. \\`C-h' there lists every action."
  ("Push"
   ("p" "To the upstream" git-push)
   ("e" "To a remote asked for" git-push-elsewhere))
  ("Tags"
   ("t" "Every tag" git-push-tags)
   ("T" "A tag" git-push-tag))
  ("Switches"
   ("- f" "Force, if nothing new there" :switch "--force-with-lease")
   ("- F" "Force" :switch "--force")
   ("- u" "Make it the upstream" :switch "--set-upstream")
   ("- n" "Only try" :switch "--dry-run")
   ("- N" "No hooks" :switch "--no-verify")))

;;; Any git command

(defvar *git-built-in-commands* nil
  "The commands built into git, as git --list-cmds=builtins lists them, read
in the background the first time they are wanted (GIT-RUN-COMMAND).")

(defun git-built-in-commands ()
  "The commands built into git (*GIT-BUILT-IN-COMMANDS*): those it runs
itself, never a program or an alias of a repository's or yours. Git is asked
the first time, on the thread calling it, and again the next time when it
could not list them; NIL then."
  (or *git-built-in-commands*
      (setf *git-built-in-commands*
            (let* ((git (tuatara.io:find-program "git"))
                   (listed (and git
                                (ignoring-errors-reported ("asking ~a for its own commands" git)
                                  (multiple-value-bind (output said code)
                                      (tuatara.io:filter-through-program (list git "--list-cmds=builtins") nil)
                                    (declare (ignore said))
                                    (and (eql code 0) (tuatara.text:lenient-string output)))))))
              (tuatara.text:split-words listed '(#\Newline))))))

(defun git-command-refusal (words &key (own nil own-given))
  "Why git is not run with WORDS, typed for \\[git-run-command], in words; NIL
when it may be. OWN, when given, is what GIT-BUILT-IN-COMMANDS gave, read
already. While evidence directories are named (*EVIDENCE-DIRECTORIES*), three
rules hold. Only *GIT-LINE-OPTIONS-ALLOWED* may stand as an option before the
command (-c, --config-env, --exec-path and the like could name a program for
git to run or point it elsewhere). Only commands built into git are run (an
alias or a program of git's family runs what a repository or a setting names).
And git config only reads, never setting what a later command would run (hooks,
filters, programs)."
  (when (tuatara.io:writing-refused-anywhere-p)
    (let* ((rest (git-command-words words))
           (command (first rest))
           (leading (git-leading-options-refused words rest))
           (own (if own-given own (and command (not leading) (git-built-in-commands)))))
      (cond (leading
             (format nil "while evidence directories are named, git is given no option before its command here ~
                          but ~{~a~^, ~} (not ~a)"
                     *git-line-options-allowed* (first leading)))
            ((and command (null own))
             "while evidence directories are named, only git's own commands run here, and git did not list them")
            ((and command (not (member command own :test #'string=)))
             (format nil "while evidence directories are named, only git's own commands run here, not ~a ~
                          (an alias, or a program of its family)"
                     command))
            ((and (equal command "config") (not (git-config-reading-p (rest rest))))
             (concatenate 'string "while evidence directories are named, git config only reads here (--get, --list): "
                          "a setting it writes could have git run a program"))))))

(define-command git-run-command (:cursors :once)
  "Run git with the words asked for (log --oneline -5, say; quotes group
words as in a shell) in the repository at hand, no shell between, and show
what it printed; for what the menus have no action for. One that would open
an editor fails, saying which menus to use. While evidence directories are
named, only git's own commands, with no setting given on the line
\(GIT-COMMAND-REFUSAL)."
  (with-git-repository (top)
    (multiple-value-bind (words ok) (tuatara.text:command-words (read-string "Run git: "))
      (flet ((run (&optional (own nil own-given))
               (let ((refusal (if own-given (git-command-refusal words :own own) (git-command-refusal words))))
                 (if refusal
                     (message "Nothing run: ~a" refusal)
                     (git-show-output (format nil "Running git ~a" (first words)) top words "*git output*"
                                      :mode 'special-mode :empty (format nil "git ~a printed nothing" (first words))
                                      :environment (append (and (git-reaches-server-p words) (list :network))
                                                           (git-no-editor-environment words))
                                      :after (lambda () (git-refresh-repository top)))))))
        (cond ((not ok) (message "A quote is left open: nothing run"))
              ((null words) (message "Nothing to run"))
              ((or *git-built-in-commands* (not (tuatara.io:writing-refused-anywhere-p))) (run))
              ;; git's own commands are asked of it once, in the background
              (t (start-git-job "Reading git's own commands"
                                (lambda (job) (declare (ignore job)) (git-built-in-commands))
                                #'run
                                :quiet t)))))))

(defun install-git-remote ()
  "Bind the fetch menu to f, the pull menu to F, the push menu to P and
running a git command to ! in a status."
  (define-keys *git-status-keymap*
               '(("f" git-fetch-menu) ("F" git-pull-menu) ("P" git-push-menu) ("!" git-run-command))))
