;;;; test/git-outcomes.lisp --- What the git commands leave in a repository is what git itself leaves in a copy of it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Each test is a table of cases (CHECK-GIT-OUTCOMES). A case readies a
;;;; repository, copies it, types its keys in the one and runs git's own
;;;; commands in the other, and compares all there is in both: the branch,
;;;; every reference and its history, what is staged, the files, stashes,
;;;; settings, and the remotes, which are directories beside the repository.
;;;; Every question of a case is also left with C-g and answered no first,
;;;; which must change nothing.

(in-package #:tuatara.tests)

(define-test git-outcomes
  :description "Each command of the git menus leaves a repository as git's own does, and alone when answered no.")

(defparameter *git-told*
  "told() (
cd \"$1\" || exit 1
export LC_ALL=C GIT_OPTIONAL_LOCKS=0 GIT_CEILING_DIRECTORIES=\"$1\"
for d in */; do
  d=${d%/}
  echo \"directory $d\"
  own=$(git -C \"$d\" rev-parse --absolute-git-dir 2>/dev/null) || continue
  echo \"$d on $(git -C \"$d\" symbolic-ref -q HEAD || echo no branch)\"
  # each commit by its tree and those of its parents, in no order: two of the same second have none
  git -C \"$d\" log --all --format='%H %T %P' | awk '{ line[NR] = $0; tree[$1] = $2 }
    END { for (i in line) { n = split(line[i], f, \" \"); s = f[2] \" from\"
                            for (j = 3; j <= n; j++) s = s \" \" tree[f[j]]; print s } }' | sort
  git -C \"$d\" log --all --decorate=full --format='%T %an %D %B' | sort
  git -C \"$d\" for-each-ref --format='%(refname) %(objecttype) %(symref) %(subject)'
  [ -e \"$d/.git\" ] || continue
  git -C \"$d\" log -g --format='stash %gs %T' refs/stash -- 2>/dev/null
  git -C \"$d\" config --local --list | sort
  echo \"$d staged\"
  git -C \"$d\" ls-files -s
  git -C \"$d\" status --porcelain
  echo \"$d files\"
  (cd \"$d\" && find . -name .git -prune -o -printf '%y %m %p %l\\n' -type f -exec sha1sum {} + | sort)
  echo \"$d under way\"
  ls \"$own\" \"$own/worktrees\" 2>/dev/null | grep -v -e \"^$own\" -e ORIG_HEAD
  cat \"$own/MERGE_MSG\" \"$own/SQUASH_MSG\" 2>/dev/null
done | sed \"s/Merge commit '[0-9a-f]*'/Merge commit/\" | cat -v
)"
  "A shell function, told, telling all that a test compares of the repositories in
the directory it is given, in lines: no hash of a commit made by the commands
compared, as their times differ, but the trees and messages of each history.")

(defparameter *git-outcome-seconds* 30
  "The most seconds a case of CHECK-GIT-OUTCOMES waits for a question, for words said or for git to be at rest:
only a bound on a wait that never ends.")

(defun git-at-rest ()
  "A step of AUTO-SAVE-SESSION waiting until no git job runs."
  (list :until (lambda () (notany #'tuatara.git::git-job-p tuatara.runtime:*jobs*)) *git-outcome-seconds*))

(defun git-script (dir control &rest arguments)
  "Run the shell script CONTROL, a format given ARGUMENTS, in DIR, where told is
defined (*GIT-TOLD*), and return the lines it prints. A case does much in one
script, as starting a program takes long from a Lisp holding much."
  (uiop:run-program (list "sh" "-c" (format nil "~a~%~?" *git-told* control arguments))
                    :directory (native-in dir "") :output :lines :ignore-error-status t))

(defun lines-apart (expected found)
  "The lines of EXPECTED and FOUND, two lists of them, that only one has, each with
the list it is in; those out of order when both have the same; NIL when they are equal."
  (unless (equal expected found)
    (or (append (mapcar (lambda (line) (list :expected line)) (set-difference expected found :test #'string=))
                (mapcar (lambda (line) (list :found line)) (set-difference found expected :test #'string=)))
        (list :order (loop for a in expected for b in found unless (string= a b) collect (list a b))))))

(defun git-step-script (step)
  "STEP, done in a repository, as a line of a shell script: a list of git's
arguments, or (:put NAME TEXT) writing a file, (:commit NAME TEXT SUBJECT)
committing it too, (:in NAME ARGUMENT...) running git in another repository
beside it, or (:sh SCRIPT) running a shell script."
  (flet ((git (arguments) (format nil "git -c core.editor=true~{ ~a~}" (mapcar #'tuatara.text:shell-quoted arguments))))
    (destructuring-bind (kind &optional name text subject) (subseq step 0 (min 4 (length step)))
      (case kind
        (:put (format nil "printf %s ~a > ~a" (tuatara.text:shell-quoted text)
                      (tuatara.text:shell-quoted (concatenate 'string "./" name))))
        (:commit (format nil "~a; ~a; ~a" (git-step-script (list :put name text)) (git (list "add" "--" name))
                         (git (list "commit" "-q" "-m" subject))))
        (:in (format nil "(cd ~a && ~a)" (tuatara.text:shell-quoted (format nil "../~a" name)) (git (cddr step))))
        (:sh (format nil "(~a)" name))
        (t (git step))))))

(defun git-steps-script (where steps)
  "A shell script doing STEPS (GIT-STEP-SCRIPT) in the repository repo of the directory WHERE, printing nothing."
  (format nil "(cd ~a/repo || exit~%~{~a~%~}) > /dev/null 2>&1~%" where (mapcar #'git-step-script steps)))

(defun make-git-outcomes-repositories (dir)
  "Make in DIR the repositories the cases start from. repo is on main, a commit
Mine ahead of origin, where another's commit came since; its branch side joins
main cleanly, and the first of the two commits of clash does not. The remote
backup has a branch extra ahead of main, a branch late not fetched yet, and has
lost its branch old. The tags v1 and v2, annotated, are on no remote."
  (scratch-repository (ensure-directories-exist (merge-pathnames "repo/" dir)) :trusted nil)
  (git-script
   dir "~a"
   (git-steps-script
    "."
    `(("tag" "v1")
      ("checkout" "-q" "-b" "side")
      (:commit "side.txt" "side" "Side file")
      (:commit "side 2.txt" "side" "Side second")
      ("checkout" "-q" "-b" "clash" "v1")
      (:commit "a.txt" ,(format nil "theirs~%") "Theirs one")
      (:commit "more.txt" "more" "Theirs two")
      ("checkout" "-q" "main")
      (:commit "main.txt" "main" "Main file")
      (:commit "a.txt" ,(format nil "ours~%") "Ours")
      ("tag" "-a" "-m" "Second version" "v2")
      ("init" "-q" "--bare" "-b" "main" "../origin.git")
      ("init" "-q" "--bare" "-b" "main" "../backup.git")
      ("remote" "add" "origin" "../origin.git")
      ("remote" "add" "backup" "../backup.git")
      ("push" "-q" "-u" "origin" "main")
      ;; another's commit, not fetched
      ("checkout" "-q" "--detach")
      (:commit "other.txt" "other" "Another's")
      ("push" "-q" "origin" "HEAD:main")
      ("update-ref" "refs/remotes/origin/main" "main")
      ("checkout" "-q" "main")
      (:commit "mine.txt" "mine" "Mine")
      ("checkout" "-q" "--detach")
      (:commit "extra.txt" "extra" "Extra")
      ("push" "-q" "backup" "v1^{commit}:refs/heads/main" "HEAD:refs/heads/extra" "side:old")
      (:in "backup.git" "branch" "-q" "-D" "old")
      (:in "backup.git" "fetch" "-q" "--no-tags" "../repo" "clash:late")
      ("checkout" "-q" "main")))))

(defun git-outcome-steps (keys unchanged)
  "KEYS of a case of CHECK-GIT-OUTCOMES as steps of AUTO-SAVE-SESSION. They are
typed first as far as the first question, left with C-g, and as far as each
that takes a yes, left with C-g and answered no; then UNCHANGED, a function
of no arguments, is called when there was a question, and they are typed whole."
  (labels ((until (question) (list :until (asking (second question)) *git-outcome-seconds*))
           (typed (keys)
             (loop for key in keys
                   append (cond ((stringp key) (list key))
                                (t (ecase (first key)
                                     (:ask (list (until key)))
                                     (:yes (list (until key) "y e s RET"))
                                     (:until (list key))
                                     (:type (list (format nil "~a RET" (rimu-typed (second key))))))))))
           (left (at how) (append (typed (subseq keys 0 at)) (list (until (nth at keys)) how (git-at-rest)))))
    (let* ((first (position-if #'consp keys))
           (given-up (append (when (and first (eq :ask (first (nth first keys)))) (left first "C-g"))
                             (loop for key in keys
                                   for at from 0
                                   when (and (consp key) (eq :yes (first key)))
                                     append (append (left at "C-g") (left at "n o RET"))))))
      (append given-up (and given-up (list unchanged)) (typed keys)))))

(defun check-git-outcome (dir base name &key before each (file "a.txt") opening keys said git refused)
  "Check one case of CHECK-GIT-OUTCOMES, called NAME, on copies in DIR of the
repositories in its directory BASE."
  (let ((tuatara-user:*git-menus* :full)
        (refresh '(("status"))))
    (unwind-protect
         ;; what git keeps of each file's inode is another's in a copy: status reads it again, else git takes the files
         ;; for changed
         (let ((start (git-script dir (concatenate 'string "mkdir case && cp -a ~a/. case/ours~%~a"
                                                   "cp -a case/ours case/theirs~%~a~atold \"$PWD/case/ours\"")
                                  base
                                  (git-steps-script "case/ours" (append refresh before))
                                  (git-steps-script "case/ours" (append refresh each))
                                  (git-steps-script "case/theirs" (append refresh each))))
               (repo (merge-pathnames "case/ours/repo/" dir)))
           (trust-test-repository repo)
           (git-session repo file
                        (append opening
                                (git-outcome-steps keys
                                                   (lambda ()
                                                     (is equal '()
                                                         (lines-apart start (git-script dir "told \"$PWD/case/ours\""))
                                                         "~a: no and C-g change nothing" name)))
                                (list (list :until (lambda () (search said (messages-since-step)))
                                            *git-outcome-seconds*)
                                      (git-at-rest))))
           (let* ((told (git-script dir "~atold \"$PWD/case/theirs\"; echo '=== ours'; told \"$PWD/case/ours\""
                                    (git-steps-script "case/theirs" git)))
                  (ours (member "=== ours" told :test #'string=))
                  (expected (ldiff told ours)))
             (is eq (and refused t) (equal start expected) "~a: git itself ~:[changes~;leaves~] it" name refused)
             (is equal '() (lines-apart expected (rest ours)) "~a: as git leaves it" name)))
      (dolist (buffer (test-buffers))
        (unless (member (tuatara.buffer:buffer-name buffer) *buffers-kept-between-tests* :test #'string=)
          (tuatara.buffer:kill-buffer buffer)))
      ;; by rm: a name that is not UTF-8 is not read back by the test directory's own cleaning
      (git-script dir "rm -rf case"))))

(defun check-git-outcomes (cases)
  "Check each of CASES, (NAME . PLIST), on copies of the repositories
MAKE-GIT-OUTCOMES-REPOSITORIES makes. :KEYS are typed in the status, FILE (:FILE,
a.txt when not given) visited before it: strings of keys, (:ask PROMPT) waiting
for a question, (:type TEXT) answering one, (:yes PROMPT) waiting for one and
answering yes; :OPENING are steps taken once before them; :SAID is what the
editor says once done. What they leave must be what the steps :GIT
\(GIT-STEP-SCRIPT) leave in a copy. :BEFORE are the steps readying the
repository, :EACH those done again in each copy, for what holds a path. With
:REFUSED git itself changes nothing, else it must change something."
  (with-test-directory (dir)
    (make-git-outcomes-repositories (ensure-directories-exist (merge-pathnames "base/" dir)))
    (dolist (case cases) (apply #'check-git-outcome dir "base" case))))

(define-test (git-outcomes stopped-half-way-as-git-does)
  ;; what stopped at a clash goes on once put right, is refused before that, skips the commit or stops, as git does
  (check-git-outcomes
   (loop for (what menu noun . begun)
           in '(("merge" "m" "merge" ("merge" "clash"))
                ("rebase" "R" "rebase" ("checkout" "-q" "clash") ("rebase" "main"))
                ("cherry-pick" "A" "cherry-pick" ("cherry-pick" "clash~1" "clash"))
                ("revert" "_" "revert" (:commit "a.txt" "newer" "Newer") ("revert" "--no-edit" "HEAD~2" "HEAD~1"))
                ("am" "w" "taking in of patches" ("format-patch" "-q" "-o" "../patches" "clash~2..clash")
                 ("am" "-3" "../patches/0001-Theirs-one.patch" "../patches/0002-Theirs-two.patch")))
         append (list (list (format nil "~a gone on with" what)
                            :before (append begun (list (list :put "a.txt" (format nil "joined~%")) '("add" "a.txt")))
                            :keys (list (format nil "~a c" menu))
                            :said (format nil "Went on with the ~a" noun)
                            :git (list (list what "--continue")))
                      (list (format nil "~a gone on with too soon" what)
                            :before begun
                            :keys (list (format nil "~a c" menu))
                            :said (format nil "git ~a:" what)
                            :git (list (list what "--continue"))
                            :refused t)
                      (list (format nil "~a stopped" what)
                            :before begun
                            :keys (list (format nil "~a a" menu) (list :yes (format nil "Stop the ~a?" noun)))
                            :said (format nil "Stopped the ~a" noun)
                            :git (list (list what "--abort"))))
         unless (equal what "merge")
           collect (list (format nil "~a skipping" what)
                         :before begun
                         :keys (list (format nil "~a s" menu) '(:yes "Skip this commit?"))
                         :said (format nil "Skipped a step of the ~a" noun)
                         :git (list (list what "--skip"))))))

(define-test (git-outcomes bisected-as-git-does)
  ;; a commit that cannot be tried is skipped, and a command finds the first bad commit
  (check-git-outcomes
   '(("bisect skip" :before (("bisect" "start" "main" "v1")) :keys ("B s") :said "Bisecting:" :git (("bisect" "skip")))
     ("bisect run" :before (("bisect" "start" "main" "v1"))
      :keys ("B x" (:ask "Test command") (:type "test ! -e mine.txt")) :said "is the first"
      :git (("bisect" "run" "sh" "-c" "test ! -e mine.txt"))))))

(define-test (git-outcomes reset-as-git-does)
  ;; what is staged, changed and not tracked is kept or lost as each reset says; hard loses nothing with a no
  (let ((changes (list (list :put "main.txt" (format nil "staged~%")) '("add" "main.txt")
                       (list :put "a.txt" (format nil "not staged~%"))
                       (list :put "new.txt" (format nil "new~%")))))
    (check-git-outcomes
     `(("reset soft" :before ,changes :keys ("X s" (:ask "Reset to (soft)") (:type "HEAD~1"))
        :said "Reset to HEAD~1" :git (("reset" "--soft" "HEAD~1")))
       ("reset mixed" :before ,changes :keys ("X m" (:ask "Reset to (default") (:type "HEAD~1"))
        :said "Reset to HEAD~1" :git (("reset" "--mixed" "HEAD~1")))
       ("reset keep" :before ,(last changes 2) :keys ("X K" (:ask "Reset to (keep)") (:type "HEAD~1"))
        :said "Reset to HEAD~1" :git (("reset" "--keep" "HEAD~1")))
       ("reset keep over a change" :before ,(last changes 2) :keys ("X K" (:ask "Reset to (keep)") (:type "HEAD~2"))
        :said "git reset:" :git (("reset" "--keep" "HEAD~2")) :refused t)
       ("reset hard" :before ,changes
        :keys ("X H" (:ask "Reset to (hard)") (:type "HEAD~1") (:yes "Reset everything to HEAD~1?"))
        :said "Reset to HEAD~1" :git (("reset" "--hard" "HEAD~1")))
       ("file put back" :before ,changes
        :keys ("M-< C-s m o d i f i e d SPC SPC SPC a . t x t RET X f" (:ask "Put the file back to") (:type "v1")
               (:yes "Put it back to v1?"))
        :said "Put a.txt back to v1" :git (("checkout" "v1" "--" "a.txt")))
       ("another branch moved" :before ,changes
        :keys ("b x" (:ask "Reset branch") (:type "side") (:ask "Reset side to:") (:type "main")
               (:yes "Move side to main?"))
        :said "Moved side to main" :git (("branch" "-f" "side" "main")))
       ("branch checked out moved" :before ,(last changes 2)
        :keys ("b x" (:ask "Reset branch") "RET" (:ask "Reset main to:") (:type "HEAD~1") (:yes "Move main to HEAD~1?"))
        :said "Moved main to HEAD~1" :git (("reset" "--keep" "HEAD~1")))))))

;;; An index out of date about files that are as they were, as in a repository copied

(defparameter *git-index-made-stale*
  '(("status") (:sh "find . -name .git -prune -o -type f -exec touch -d 2020-01-01 {} +"))
  "Steps of a case of CHECK-GIT-OUTCOMES after which git's index is out of date about every file, though none
has changed.")

(define-test (git-outcomes index-read-again-before-a-command-that-needs-it)
  ;; reset --keep and apply --index refuse over such an index, where git status run first lets them go on; a change
  ;; of yours still stops them
  (let ((stale *git-index-made-stale*)
        (patch '((:sh "printf 'patched\\n' > a.txt && git diff > ../p.patch && git checkout -q a.txt"))))
    (check-git-outcomes
     `(("reset keep, stale" :each ,stale :keys ("X K" (:ask "Reset to (keep)") (:type "HEAD~1"))
        :said "Reset to HEAD~1" :git (("status") ("reset" "--keep" "HEAD~1")))
       ("reset keep over a change, stale" :each (,@stale (:put "mine.txt" "an hour of work"))
        :keys ("X K" (:ask "Reset to (keep)") (:type "HEAD~1"))
        :said "git reset:" :git (("status") ("reset" "--keep" "HEAD~1")) :refused t)
       ("branch checked out moved, stale" :each ,stale
        :keys ("b x" (:ask "Reset branch") "RET" (:ask "Reset main to:") (:type "HEAD~1") (:yes "Move main to HEAD~1?"))
        :said "Moved main to HEAD~1" :git (("status") ("reset" "--keep" "HEAD~1")))
       ("patch applied and staged, stale" :before ,patch :each ,stale
        :keys ("W - i a" (:ask "Apply patch") (:type "../p.patch"))
        :said "Applied " :git (("status") ("apply" "--index" "--" "../p.patch")))
       ("patch joined three ways, stale" :before ,patch :each ,stale
        :keys ("W - 3 a" (:ask "Apply patch") (:type "../p.patch"))
        :said "Applied " :git (("status") ("apply" "--3way" "--" "../p.patch")))))))

(define-test (git-outcomes index-not-read-again-where-nothing-is-written)
  ;; in a repository that holds evidence the command is refused before its index is touched
  (with-test-directory (dir)
    (let ((top (ensure-directories-exist (merge-pathnames "repo/" dir))))
      (scratch-repository top :trusted nil)
      (git-script dir "~a" (git-steps-script "." `((:commit "kept.txt" "kept" "Kept")
                                                   (:sh "mkdir case && echo e > case/e")
                                                   ,@*git-index-made-stale*)))
      (let ((index (merge-pathnames ".git/index" top))
            (tuatara-user:*evidence-directories* (list (native-in top "case/"))))
        (let ((before (alexandria:read-file-into-byte-vector index)))
          (fail (tuatara.git::git-refresh-index nil (native-in top "") '("reset" "--keep" "HEAD"))
              'tuatara.io:writing-refused)
          (is equalp before (alexandria:read-file-into-byte-vector index)))))))

(define-test (git-outcomes stashed-as-git-does)
  ;; the stash on the line is the one taken; one that clashes is kept; what is put aside is what was asked
  (let ((two (list (list :put "a.txt" (format nil "older~%")) '("stash" "push" "-q" "-m" "older")
                   (list :put "main.txt" (format nil "newer~%")) '("stash" "push" "-q" "-m" "newer")))
        (changes (list (list :put "main.txt" (format nil "staged~%")) '("add" "main.txt")
                       (list :put "a.txt" (format nil "not staged~%"))
                       (list :put "new.txt" (format nil "new~%"))))
        (older "M-< C-s o l d e r RET "))
    (check-git-outcomes
     `(("stash popped" :before ,two :keys (,(format nil "~az p" older) (:ask "Pop stash") "RET")
        :said "Popped stash@{1}" :git (("stash" "pop" "stash@{1}")))
       ("stash popped, clashing" :before (,@two (:commit "a.txt" "since" "Since"))
        :keys (,(format nil "~az p" older) (:ask "Pop stash") "RET")
        :said "git stash:" :git (("stash" "pop" "stash@{1}")))
       ("stash popped over a change" :before (,@two (:put "main.txt" "an hour of work"))
        :keys ("z p" (:ask "Pop stash") "RET")
        :said "git stash:" :git (("stash" "pop")) :refused t)
       ("stash applied" :before ,two :keys (,(format nil "~az a" older) (:ask "Apply stash") "RET")
        :said "Applied stash@{1}" :git (("stash" "apply" "stash@{1}")))
       ("stash dropped" :before ,two
        :keys (,(format nil "~az d" older) (:ask "Drop stash (") "RET" (:yes "Drop stash@{1}?"))
        :said "Dropped stash@{1}" :git (("stash" "drop" "stash@{1}")))
       ("branch of a stash" :before (,@two (:commit "a.txt" "since" "Since"))
        :keys (,(format nil "~az b" older) (:ask "Branch from stash (") "RET" (:ask "Branch from stash@{1}")
               (:type "taken"))
        :said "On the new branch taken" :git (("stash" "branch" "taken" "stash@{1}")))
       ("everything stashed" :before ,changes :keys ("z z" (:ask "Stash message") "RET")
        :said "Put the changes aside" :git (("stash" "push")))
       ("files not tracked stashed" :before ,changes :keys ("z - u z" (:ask "Stash message") (:type "with new"))
        :said "Put the changes aside" :git (("stash" "push" "--include-untracked" "-m" "with new")))
       ("what is staged stashed" :before ,changes :keys ("z i" (:ask "Stash message") (:type "kept apart"))
        :said "Put what is staged aside" :git (("stash" "push" "--staged" "-m" "kept apart")))
       ("stashed keeping the index" :before ,changes :keys ("z x" (:ask "Stash message") (:type "kept"))
        :said "what is staged kept" :git (("stash" "push" "--keep-index" "-m" "kept")))))))

(define-test (git-outcomes pushed-as-git-does)
  ;; another's commit on the remote goes only with a forced push answered yes; a push changes the remote it names alone
  (check-git-outcomes
   '(("push refused" :keys ("P p") :said "git push:" :git (("push")) :refused t)
     ("push forced" :keys ("P - F p" (:yes "Force the push?")) :said "Pushed" :git (("push" "--force")))
     ("push forced, something new there" :keys ("P - f p" (:yes "if the remote has nothing new?")) :said "git push:"
      :git (("push" "--force-with-lease")) :refused t)
     ("push forced, nothing new there" :before (("fetch" "-q" "origin"))
      :keys ("P - f p" (:yes "if the remote has nothing new?")) :said "Pushed" :git (("push" "--force-with-lease")))
     ("push elsewhere" :keys ("P e" (:ask "Push main to") (:type "backup")) :said "Pushed main to backup"
      :git (("push" "backup" "main")))
     ("push elsewhere, now the upstream" :keys ("P - u e" (:ask "Push main to") (:type "backup"))
      :said "Pushed main to backup" :git (("push" "--set-upstream" "backup" "main")))
     ("push elsewhere forced" :before (("push" "backup" "+main") ("reset" "--hard" "HEAD~1"))
      :keys ("P - F e" (:ask "Push main to") (:type "backup") (:yes "Force the push?"))
      :said "Pushed main to backup" :git (("push" "--force" "backup" "main")))
     ("push tags" :keys ("P t") :said "Pushed the tags" :git (("push" "--tags")))
     ("push a tag" :keys ("P T" (:ask "Push tag") (:type "v1") (:ask "Push v1 to") (:type "backup"))
      :said "Pushed v1 to backup" :git (("push" "backup" "refs/tags/v1")))
     ("push a tag moved" :before (("push" "backup" "v1") ("tag" "-f" "v1" "main"))
      :keys ("P T" (:ask "Push tag") (:type "v1") (:ask "Push v1 to") (:type "backup"))
      :said "git push:" :git (("push" "backup" "refs/tags/v1")) :refused t)
     ("push a tag moved, forced" :before (("push" "backup" "v1") ("tag" "-f" "v1" "main"))
      :keys ("P - F T" (:ask "Push tag") (:type "v1") (:ask "Push v1 to") (:type "backup") (:yes "Force the push?"))
      :said "Pushed v1 to backup" :git (("push" "--force" "backup" "refs/tags/v1"))))))

(define-test (git-outcomes fetched-and-pulled-as-git-does)
  ;; a branch that parted from its upstream moves only when told how; the remote and branch named are those taken
  (let ((clash '(:commit "other.txt" "mine too" "Mine too")))
    (check-git-outcomes
     `(("fetch" :keys ("f u") :said "Fetched" :git (("fetch")))
       ("fetch from a remote" :keys ("f e" (:ask "Fetch from") (:type "backup")) :said "Fetched from backup"
        :git (("fetch" "backup")))
       ("fetch from every remote" :keys ("f a") :said "Fetched from every remote" :git (("fetch" "--all")))
       ("fetch pruning" :keys ("f - p e" (:ask "Fetch from") (:type "backup")) :said "Fetched from backup"
        :git (("fetch" "--prune" "backup")))
       ("pull moving on" :before (("reset" "-q" "--hard" "HEAD~1")) :keys ("F u") :said "Pulled" :git (("pull")))
       ("pull when parted" :keys ("F u") :said "git pull:" :git (("pull" "--ff-only")))
       ("pull rebasing" :keys ("F - r u") :said "Pulled" :git (("pull" "--rebase")))
       ("pull merging" :keys ("F - m u") :said "Pulled" :git (("pull" "--no-rebase" "--no-edit")))
       ("pull rebasing, clashing" :before (,clash) :keys ("F - r u") :said "git pull:" :git (("pull" "--rebase")))
       ("pull merging, clashing" :before (,clash) :keys ("F - m u") :said "git pull:"
        :git (("pull" "--no-rebase" "--no-edit")))
       ("pull over a change" :before (("reset" "-q" "--hard" "HEAD~1") (:put "other.txt" "not tracked")) :keys ("F u")
        :said "git pull:" :git (("pull" "--ff-only")))
       ("pull from elsewhere" :before (("fetch" "-q" "backup"))
        :keys ("F e" (:ask "Pull from remote") (:type "backup") (:ask "Pull from backup's branch") (:type "extra"))
        :said "Pulled extra from backup" :git (("pull" "--ff-only" "backup" "extra")))))))

(define-test (git-outcomes joined-as-git-does)
  ;; branches merged, squashed or not, and commits picked and reverted without a commit, and a rebase on the upstream
  (check-git-outcomes
   '(("merge" :keys ("m m" (:ask "Merge:") (:type "side")) :said "Merged side" :git (("merge" "--no-edit" "side")))
     ("merge only moving on" :keys ("m - f m" (:ask "Merge:") (:type "side")) :said "git merge:"
      :git (("merge" "--no-edit" "--ff-only" "side")) :refused t)
     ("merge not committed" :keys ("m n" (:ask "Merge:") (:type "side")) :said "Merged side, not committed"
      :git (("merge" "--no-commit" "--no-ff" "side")))
     ("merge squashed" :keys ("m s" (:ask "Merge:") (:type "side")) :said "side's changes staged as one"
      :git (("merge" "--squash" "side")))
     ("merge squashed, clashing" :keys ("m s" (:ask "Merge:") (:type "clash")) :said "git merge:"
      :git (("merge" "--squash" "clash")))
     ("rebase on the upstream" :before (("fetch" "-q")) :keys ("R u") :said "Rebased on the upstream" :git (("rebase")))
     ("rebase on the upstream, clashing" :before ((:commit "other.txt" "mine too" "Mine too") ("fetch" "-q"))
      :keys ("R u") :said "git rebase:" :git (("rebase")))
     ("rebase with a change" :before (("fetch" "-q") (:put "a.txt" "changed")) :keys ("R u") :said "git rebase:"
      :git (("rebase")) :refused t)
     ("rebase putting a change aside" :before (("fetch" "-q") (:put "a.txt" "changed")) :keys ("R - A u")
      :said "Rebased on the upstream" :git (("rebase" "--autostash")))
     ("cherry-pick not committed" :keys ("A n" (:ask "Cherry-pick commit") (:type "side"))
      :said "side's changes staged" :git (("cherry-pick" "--no-commit" "side")))
     ("cherry-pick not committed, clashing" :keys ("A n" (:ask "Cherry-pick commit") (:type "clash~1"))
      :said "git cherry-pick:" :git (("cherry-pick" "--no-commit" "clash~1")))
     ("revert not committed" :keys ("_ n" (:ask "Revert commit") (:type "HEAD~1"))
      :said "HEAD~1 undone, staged" :git (("revert" "--no-commit" "HEAD~1"))))))

(define-test (git-outcomes named-things-as-git-does)
  ;; branches, tags, remotes and notes made, renamed and taken away, each one named and no other
  (check-git-outcomes
   '(("remote pruned" :keys ("M p" (:ask "Prune remote") (:type "backup")) :said "Pruned backup"
      :git (("remote" "prune" "backup")))
     ("remote removed" :keys ("M d" (:ask "Remove remote") (:type "backup") (:yes "Remove the remote backup"))
      :said "Removed the remote backup" :git (("remote" "remove" "backup")))
     ("remote renamed" :keys ("M r" (:ask "Rename remote") (:type "backup") (:ask "Rename backup to") (:type "spare"))
      :said "Renamed backup to spare" :git (("remote" "rename" "backup" "spare")))
     ("tag deleted" :keys ("t d" (:ask "Delete tag") (:type "v1") (:yes "Delete the tag v1?"))
      :said "Deleted the tag v1" :git (("tag" "-d" "v1")))
     ("branch made" :keys ("b n" (:ask "Make branch") (:type "idea") (:ask "Start idea at") (:type "side"))
      :said "Made the branch idea" :git (("branch" "idea" "side")))
     ("branch renamed" :keys ("b m" (:ask "Rename branch") (:type "side") (:ask "Rename side to") (:type "aside"))
      :said "Renamed side to aside" :git (("branch" "-m" "side" "aside")))
     ("branch renamed as another"
      :keys ("b m" (:ask "Rename branch") (:type "side") (:ask "Rename side to") (:type "clash"))
      :said "git branch:" :git (("branch" "-m" "side" "clash")) :refused t)
     ("branch deleted" :before (("branch" "done" "main"))
      :keys ("b d" (:ask "Delete branch") (:type "done") (:yes "Delete the branch done?"))
      :said "Deleted done" :git (("branch" "-d" "done")))
     ("branch not merged deleted"
      :keys ("b d" (:ask "Delete branch") (:type "side") (:yes "Delete the branch side?")
             (:yes "Delete side all the same?"))
      :said "Deleted side" :git (("branch" "-D" "side")))
     ("note taken away" :before (("notes" "add" "-m" "one" "main") ("notes" "add" "-m" "two" "side"))
      :keys ("T r" (:ask "Take the note away from") (:type "side")) :said "Took the note away from side"
      :git (("notes" "remove" "side")))
     ("notes pruned" :before (("notes" "add" "-m" "one" "main") (:commit "gone.txt" "gone" "Gone")
                              ("notes" "add" "-m" "two" "HEAD") ("reset" "-q" "--hard" "HEAD~1")
                              ("reflog" "expire" "--expire=now" "--all") ("update-ref" "-d" "ORIG_HEAD")
                              ("prune" "--expire=now"))
      :keys ("T p") :said "Pruned the notes" :git (("notes" "prune"))))))

(define-test (git-outcomes worktrees-as-git-does)
  ;; a worktree with a changed file goes only after a second yes
  (check-git-outcomes
   '(("worktree deleted" :each (("worktree" "add" "-q" "../wt" "side"))
      :keys ("Z d" (:ask "Delete worktree") "RET" (:yes "Delete the worktree")) :said "Deleted the worktree"
      :git (("worktree" "remove" "../wt")))
     ("worktree with a change deleted" :each (("worktree" "add" "-q" "../wt" "side") (:sh "echo mine > ../wt/a.txt"))
      :keys ("Z d" (:ask "Delete worktree") "RET" (:yes "Delete the worktree") (:yes "all the same?"))
      :said "Deleted the worktree" :git (("worktree" "remove" "--force" "../wt")))
     ("worktree made" :keys ("Z b" (:ask "Worktree for branch") (:type "side") (:ask "Worktree for side at") "RET")
      :said "side checked out in" :git (("worktree" "add" "../repo-side" "side"))))))

(define-test (git-outcomes parts-as-git-does)
  ;; a sparse checkout widened and narrowed again; a submodule put back to its commit, its address taken again, and
  ;; the one on point's line removed
  (let ((sparse '((:sh "mkdir -p x y z && touch x/f y/f z/f") ("add" ".") ("commit" "-q" "-m" "Directories")
                  ("sparse-checkout" "set" "--cone" "x")))
        (modules '((:sh "for m in one two; do
git init -q --bare -b main ../$m.git && git push -q ../$m.git side:main &&
git -c protocol.file.allow=always submodule --quiet add \"$(cd .. && pwd)/$m.git\" $m; done")
                   ("commit" "-q" "-m" "Modules"))))
    (check-git-outcomes
     `(("sparse checkout widened" :before ,sparse :keys ("> a" (:ask "Check out the directories too") (:type "y"))
        :said "Checked out y too" :git (("sparse-checkout" "add" "y")))
       ("sparse checkout narrowed again" :before (,@sparse (:sh "git checkout -q --ignore-skip-worktree-bits -- z"))
        :keys ("> r") :said "Checked out as the sparse checkout says" :git (("sparse-checkout" "reapply")))
       ("submodules updated" :before (,@modules (:sh "git -C two checkout -q HEAD~1")) :keys ("o u")
        :said "Updated the submodules" :git (("submodule" "update" "--init" "--recursive")))
       ("submodules synced" :before (,@modules ("config" "-f" ".gitmodules" "submodule.two.url" "/elsewhere.git"))
        :keys ("o s") :said "Synced the submodules" :git (("submodule" "sync" "--recursive")))
       ("submodule on the line removed" :before ,modules
        :keys ("M-< C-s S u b m o d u l e s RET C-n C-n o d" (:ask "Remove submodule (") "RET"
               (:yes "Remove the submodule two"))
        :said "Removed the submodule two" :git (("submodule" "deinit" "-f" "--" "two") ("rm" "-f" "--" "two")))))))

(define-test (git-outcomes subtrees-as-git-does)
  ;; another repository's branch brought into a directory, its newer commits after, and the directory's sent back
  (if (search "not a git command" (uiop:run-program (list "git" "subtree" "-h") :output :string :error-output :output
                                                                                :ignore-error-status t))
      (skip "git subtree is not installed here" (true t))
      (let ((lib '(("init" "-q" "--bare" "-b" "main" "../lib.git") ("push" "-q" "../lib.git" "side~1:refs/heads/main")))
            (added '("subtree" "add" "--prefix=lib" "../lib.git" "main")))
        (flet ((keys (menu verb) (list menu (list :ask (format nil "Subtree directory to ~a" verb)) '(:type "lib")
                                       (list :ask (format nil "Repository to ~a" verb)) '(:type "../lib.git")
                                       '(:ask "Branch or revision") "RET")))
          (check-git-outcomes
           `(("subtree added" :before ,lib :keys ,(keys "O a" "add") :said "Added the subtree lib" :git (,added))
             ("subtree added as one commit" :before ,lib :keys ,(keys "O - s a" "add") :said "Added the subtree lib"
              :git (("subtree" "add" "--prefix=lib" "--squash" "../lib.git" "main")))
             ("subtree pulled" :before (,@lib ,added ("push" "-q" "../lib.git" "side:main"))
              :keys ,(keys "O f" "pull") :said "Pulled into the subtree lib"
              :git (("subtree" "pull" "--prefix=lib" "../lib.git" "main")))
             ("subtree pushed" :before (,@lib ,added (:commit "lib/a.txt" "changed here" "In the subtree"))
              :keys ,(keys "O p" "push") :said "Pushed the subtree lib"
              :git (("subtree" "push" "--prefix=lib" "../lib.git" "main")))))))))

(defun text-of-blocks (&rest lines)
  "A text of ten lines, then the same block of nine twice, LINES (one a line of
its own) put in as (WHERE LINE): before the first line (:TOP), or after
the fifth line of block 1 or 2."
  (flet ((put (where) (loop for (at line) in lines when (eql at where) collect line)))
    (format nil "~{~a~%~}"
            (append (put :top)
                    (loop for i from 1 to 10 collect (format nil "head ~d" i))
                    (loop for block from 1 to 2
                          append (append (loop repeat 5 collect "same") (put block) (loop repeat 4 collect "same")))))))

(define-test (git-outcomes hunk-of-a-repeated-block)
  ;; of two blocks changed alike, the hunk of the second is taken from the second, with lines added above left out;
  ;; from the file's own buffer, the staged change between two not staged is the one unstaged
  (let* ((base (list :commit "r.txt" (text-of-blocks) "Blocks"))
         (added (loop for i from 1 to 9 collect (list :top (format nil "added ~d" i))))
         (first '(1 "below it")) (second '(2 "below it"))
         ;; the changes of the file shown under it
         (shown (list "M-< C-s r . t x t RET TAB"
                      (list :until (lambda ()
                                     (search "+below it" (tuatara.buffer:buffer-string (git-status-here))))))))
    (flet ((text (&rest lines) (list :put "r.txt" (apply #'text-of-blocks lines)))
           ;; KEY on the last of the hunks
           (keys (key) (format nil "M-> C-r b e l o w SPC i t RET ~a" key)))
      (let ((all (apply #'text first second added))
            (without (apply #'text first added)))
        (check-git-outcomes
         `(("hunk staged" :before (,base ,all) :opening ,shown :keys (,(keys "s")) :said "Staged the hunk"
            :git (,(text second) ("add" "r.txt") ,all))
           ("hunk unstaged" :before (,base ,all ("add" "r.txt")) :opening ,shown :keys (,(keys "u"))
            :said "Unstaged the hunk" :git (,without ("add" "r.txt") ,all))
           ("hunk reversed" :before (,base ,all) :opening ,shown
            :keys (,(keys "x") (:yes "Reverse the hunk of r.txt?")) :said "Reversed the hunk" :git (,without))
           ("staged hunk reversed" :before (,base ,all ("add" "r.txt")) :opening ,shown
            :keys (,(keys "x") (:yes "Reverse the hunk of r.txt")) :said "Reversed the hunk"
            :git (,without ("add" "r.txt")))
           ("hunk unstaged from the file"
            :before (,base ,(text '(1 "between") second) ("add" "r.txt")
                           ,(apply #'text '(1 "between") second '(2 "not staged") added))
            :file "r.txt"
            :keys ("q M-< C-s b e t w e e n RET M-x g i t - u n s t a g e - h u n k RET") :said "Unstaged the hunk"
            :git (,(text second) ("add" "r.txt")
                  ,(apply #'text '(1 "between") second '(2 "not staged") added)))))))))

(define-test (git-outcomes files-of-odd-names)
  ;; names with a space, a newline, a dash first and octets that are not UTF-8 are staged, unstaged, reversed and
  ;; stashed, each by itself and all at once
  (let* ((make "for n in 'a space.txt' '-dash.txt' 'two
lines.txt' \"$(printf 'octets\\377.txt')\"; do printf '%s\\n' TEXT > \"./$n\"; done")
         (changed (list (list :sh (cl-ppcre:regex-replace "TEXT" make "before")) '("add" "-A")
                        '("commit" "-q" "-m" "Odd names") (list :sh (cl-ppcre:regex-replace "TEXT" make "after")))))
    (check-git-outcomes
     `(("odd names staged one by one" :before ,changed
        :keys ,(loop repeat 4 append (list "M-< C-s U n s t a g e d RET C-n s" (git-at-rest)))
        :said "Staged 1 file" :git (("add" "-A")))
       ("odd names unstaged one by one" :before (,@changed ("add" "-A"))
        :keys ,(loop repeat 4 append (list "M-< C-s S t a g e d RET C-n u" (git-at-rest)))
        :said "Unstaged 1 file" :git (("reset" "-q")))
       ("odd names unstaged at once" :before (,@changed ("add" "-A")) :keys ("M-< C-s S t a g e d RET u")
        :said "Unstaged 4 files" :git (("reset" "-q")))
       ("odd names reversed" :before ,changed
        :keys ("M-< C-s U n s t a g e d RET x" (:yes "Reverse the changes of 4 files"))
        :said "Reversed the changes of 4 files" :git (("reset" "-q" "--hard")))
       ("odd names stashed" :before ,changed :keys ("z z" (:ask "Stash message") "RET")
        :said "Put the changes aside" :git (("stash")))
       ("odd names brought back" :before (,@changed ("stash")) :keys ("z p" (:ask "Pop stash") "RET")
        :said "Popped" :git (("stash" "pop")))))))

(define-test (git-outcomes patch-saved-makes-the-files-again)
  ;; the changes saved as a patch, applied to a clean copy, give the files as they are: a file .gitignore matches that
  ;; git tracks all the same, one added so, those new, gone, made executable or not text, and odd names; the editor
  ;; standing in another repository
  (with-test-directory (dir)
    (let ((repo (ensure-directories-exist (merge-pathnames "repo/" dir)))
          (elsewhere (ensure-directories-exist (merge-pathnames "elsewhere/" dir)))
          (patch (native-in dir "saved.patch"))
          (stood (sb-posix:getcwd)))
      (flet ((run (script) (uiop:run-program (list "sh" "-c" script) :directory (native-in dir "") :output :string)))
        (scratch-repository repo)
        (scratch-repository elsewhere)
        (unwind-protect
             (let ((tuatara-user:*git-menus* :full))
               (run "cd repo && echo '*.log' > .gitignore && echo old > kept.log && echo old > gone.txt &&
echo old > run.sh && printf '\\001\\000\\377' > data && echo old > 'a space.txt' && echo old > './-dash.txt' &&
echo old > \"$(printf 'octets\\377.txt')\" && printf 'no newline' > end.txt &&
git add . && git add -f kept.log && git commit -q -m Files &&
echo new >> a.txt && echo new >> kept.log && echo forced > forced.log && git add -f forced.log && rm gone.txt &&
chmod +x run.sh && printf '\\002\\000\\376' > data && echo new >> 'a space.txt' && echo new >> './-dash.txt' &&
echo new >> \"$(printf 'octets\\377.txt')\" && printf ' still' >> end.txt && echo fresh > 'two
lines.txt' && git add data && echo noise > noise.log")
               (sb-posix:chdir (native-in elsewhere ""))
               (git-session repo "a.txt"
                            (list "W s" (list :until (asking "Save the changes as") *git-outcome-seconds*)
                                  (format nil "C-a C-k ~a RET" (rimu-typed patch))
                                  (list :until (asking-said "Saved the changes as") *git-outcome-seconds*)))
               (run "git clone -q repo clean && git -C clean apply --whitespace=nowarn ../saved.patch")
               (is string= (format nil "Only in repo: noise.log~%")
                   (run "diff -r --exclude=.git repo clean; exit 0"))
               (run "rm repo/noise.log")
               (is string= (run "cd repo && find . -name .git -prune -o -printf '%m %p\\n' | sort | cat -v")
                   (run "cd clean && find . -name .git -prune -o -printf '%m %p\\n' | sort | cat -v")))
          (sb-posix:chdir stood)
          ;; by rm: a name that is not UTF-8 is not read back by the test directory's own cleaning
          (run "rm -rf repo clean"))))))

(define-test (git-outcomes trust-answered-anew-followed-at-once)
  ;; once trust-project is answered, the git buffers open for that project, and no other's, say at once whether it is
  ;; looked at only, and stage or refuse to
  (with-test-directory (dir)
    (let* ((repo (ensure-directories-exist (merge-pathnames "repo/" dir)))
           (other (ensure-directories-exist (merge-pathnames "other/" dir)))
           (tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*untrusted-directories* '("/"))
           (real (tuatara.defaults::real-directory (namestring repo))))
      (labels ((status (dir)
                 (tuatara.git::git-buffer-of (tuatara.git:repository-top (namestring dir))
                                             'tuatara.git::git-status-mode))
               (look-only-p (dir) (and (tuatara.git::git-look-only-of (status dir)) t))
               (opened (dir)
                 (list (format nil "C-x C-f C-a C-k ~a RET C-x g" (rimu-typed (native-in dir "a.txt")))
                       (list :until (lambda ()
                                      (and (status dir)
                                           (tuatara.buffer:buffer-local (status dir) 'tuatara.git::git-state)))
                             *git-outcome-seconds*)))
               (staged () (git-output repo "diff" "--cached" "--name-only")))
        (scratch-repository repo)
        (scratch-repository other)
        (put-file (merge-pathnames "a.txt" repo) (format nil "two~%"))
        (unwind-protect
             (auto-save-session
              (append (opened other) (opened repo)
                      (list "M-x t r u s t - p r o j e c t RET" (list :until #'asking-p *git-outcome-seconds*) "l"
                            (lambda ()
                              (true (look-only-p repo))
                              (true (search "Look only" (tuatara.buffer:buffer-string (status repo))))
                              (false (look-only-p other)))
                            (git-at-rest) "M-< C-s m o d i f i e d RET s"
                            (list :until (asking-said "git-stage is not run") *git-outcome-seconds*) (git-at-rest)
                            (lambda () (is string= "" (staged)))
                            "M-x t r u s t - p r o j e c t RET" (list :until #'asking-p *git-outcome-seconds*) "y"
                            (list :until (asking "to run its own programs?") *git-outcome-seconds*) "y e s RET"
                            (lambda ()
                              (false (look-only-p repo))
                              (false (search "Look only" (tuatara.buffer:buffer-string (status repo))))
                              (false (look-only-p other)))
                            (git-at-rest) "M-< C-s m o d i f i e d RET s"
                            (list :until (asking-said "Staged 1 file") *git-outcome-seconds*)
                            (lambda () (is string= (format nil "a.txt~%") (staged)))))
              :width 160 :height 30)
          (tuatara.defaults::state-list-drop tuatara.defaults::*look-only* (list real)))))))

(define-test (git-outcomes branches-offered)
  ;; moving a branch offers every branch as where to, the remotes' too; an upstream only the remotes'
  (with-test-directory (dir)
    (make-git-outcomes-repositories dir)
    (let ((repo (merge-pathnames "repo/" dir)))
      (trust-test-repository repo)
      (git-output repo "fetch" "-q" "--all")
      (flet ((names (&rest where)
               (sort (remove "" (uiop:split-string (apply #'git-output repo "for-each-ref" "--format=%(refname:short)"
                                                          where)
                                                   :separator '(#\Newline))
                             :test #'string=)
                     #'string<)))
        (let ((tuatara-user:*git-menus* :full))
          (git-session repo "a.txt"
                       (list "b x" (list :until (asking "Reset branch") *git-outcome-seconds*) "s i d e RET"
                             (list :until (asking "Reset side to:") *git-outcome-seconds*)
                             (lambda ()
                               (is equal (names "refs/heads" "refs/remotes") (sort (shown-candidates) #'string<)))
                             "C-g b u" (list :until (asking "Upstream of (") *git-outcome-seconds*) "s i d e RET"
                             (list :until (asking "Upstream of side:") *git-outcome-seconds*)
                             (lambda () (is equal (names "refs/remotes") (sort (shown-candidates) #'string<)))
                             "C-g")))))))
