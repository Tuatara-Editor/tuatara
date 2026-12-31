;;;; test/git.lisp --- Git from the editor (C-x g): a repository's state, staging, commits.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test git
  :description "C-x g shows the state of the repository a file is in: its branch, files not tracked, changed and staged, its latest commits. s stages, u unstages, x reverses changes (files, hunks or lines selected) or moves untracked files to the trash, TAB shows a file's changes, n and p go by files and hunks, c commits, L lists the log. It is only for a project trusted.")

(defun scratch-repository (dir &key (trusted t))
  "Make DIR a git repository of its own, signing nothing, holding a.txt
committed; trusted, as when asked, unless TRUSTED is NIL (a test directory
forgets it: WITH-TEST-DIRECTORY)."
  (flet ((git (&rest arguments)
           (uiop:run-program (list* "git" "-C" (namestring dir) arguments) :ignore-error-status t)))
    (git "init" "-q" "-b" "main")
    (git "config" "user.name" "Test")
    (git "config" "user.email" "test@example.invalid")
    (git "config" "commit.gpgsign" "false")
    (alexandria:write-string-into-file (format nil "one~%") (merge-pathnames "a.txt" dir))
    (git "add" "a.txt")
    (git "commit" "-q" "-m" "First"))
  (when trusted (trust-test-repository dir)))

(defun trust-test-repository (dir)
  "Trust the repository at DIR, as when asked (a test directory forgets it: WITH-TEST-DIRECTORY)."
  (tuatara.defaults::state-list-put tuatara.defaults::*trusted*
                                    (list (tuatara.defaults::real-directory (namestring dir)))))

(defmacro with-untrusted-directories ((directories) &body body)
  "Run BODY with *UNTRUSTED-DIRECTORIES* DIRECTORIES for every thread, the git
jobs' too, set back after."
  (let ((old (gensym)))
    `(let ((,old tuatara-user:*untrusted-directories*))
       (unwind-protect (progn (setf tuatara-user:*untrusted-directories* ,directories) ,@body)
         (setf tuatara-user:*untrusted-directories* ,old)))))

(defun git-output (dir &rest arguments)
  "What git prints with ARGUMENTS in DIR."
  (uiop:run-program (list* "git" "-C" (namestring dir) arguments) :output :string :ignore-error-status t))

(defun git-buffer-named (prefix)
  "The buffer the test running made whose name begins with PREFIX, when there is one."
  (find-if (lambda (b) (uiop:string-prefix-p prefix (tuatara.buffer:buffer-name b))) (test-buffers)))

(define-test (git end-waited-for-asleep)
  ;; git that shuts its output and goes on is waited for without waking again and again while it runs
  (flet ((switches ()
           (with-open-file (in "/proc/thread-self/status")
             (loop for line = (read-line in nil)
                   while line
                   when (uiop:string-prefix-p "voluntary_ctxt_switches:" line)
                     return (parse-integer line :start 24)))))
    (let ((before (switches)))
      (tuatara.git::run-git-process (list "/bin/sh" "-c" "exec >&-; sleep 0.5") nil)
      (true (< (- (switches) before) 50) "~d wakes" (- (switches) before)))))

(define-test (git look-ended-in-time)
  ;; a repository whose settings take in a named pipe leaves git waiting: the gutter's and rimu's looks end it
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((fifo (namestring (merge-pathnames ".git/fifo" dir))))
      (sb-posix:mkfifo fifo #o600)
      (with-open-file (out (merge-pathnames ".git/config" dir) :direction :output :if-exists :append)
        (format out "[include]~%	path = fifo~%"))
      (let ((start (get-internal-real-time)))
        (false (nth-value 1 (tuatara.git:run-git (namestring dir) (list "cat-file" "-e" "HEAD:./a.txt") :seconds 1)))
        ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
        (true (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second)))))))

(define-test (git status-stage-commit)
  (with-test-directory (dir)
    (scratch-repository dir)
    (alexandria:write-string-into-file (format nil "one~%two~%") (merge-pathnames "a.txt" dir) :if-exists :supersede)
    (alexandria:write-string-into-file (format nil "new~%") (merge-pathnames "b.txt" dir))
    (let ((tuatara.defaults::*modal-editing* nil)
          (tuatara-user:*untrusted-directories* '())
          (staged nil))
      (flet ((status () (find-if (lambda (b) (typep (tuatara.modes:buffer-major-mode b) 'tuatara.git::git-status-mode))
                                 tuatara.buffer:*buffers*)))
        (multiple-value-bind (f editor)
            (auto-save-session
             (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (namestring (merge-pathnames "a.txt" dir))))
                   "C-x g"
                   (list :until
                         (lambda () (and (status) (tuatara.buffer:buffer-local (status) 'tuatara.git::git-state))))
                   ;; a.txt's changes shown under it
                   "C-s a . t x t RET TAB"
                   (list :until (lambda () (search "+two" (tuatara.buffer:buffer-string (status)))))
                   ;; both staged, b.txt from its section's title
                   "M-< C-s U n t r a c k e d RET s" (list :until (lambda () (null (tuatara.git::git-state-untracked
                                                                                      (tuatara.buffer:buffer-local (status) 'tuatara.git::git-state)))))
                   "M-< C-s m o d i f i e d RET s"
                   (list :until (lambda () (= 2 (length (tuatara.git::git-state-staged
                                                         (tuatara.buffer:buffer-local (status)
                                                                                      'tuatara.git::git-state))))))
                   (list :until (lambda () (setf staged (mapcar #'first (tuatara.git::git-state-staged
                                                                          (tuatara.buffer:buffer-local (status) 'tuatara.git::git-state))))))
                   ;; committed, its message written in a buffer of its own
                   "c c" (list :until
                               (lambda ()
                                 (tuatara.git::git-buffer-of (tuatara.git:repository-top (namestring dir))
                                                             'tuatara.defaults::git-commit-mode))) "S e c o n d C-c C-c"
                   (list :until (lambda () (search "Second" (git-output dir "log" "--format=%s"))))
                   (list :until (lambda () (null (tuatara.git::git-state-staged
                                                  (tuatara.buffer:buffer-local (status) 'tuatara.git::git-state))))))
             :width 120 :height 30)
          (declare (ignore editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "Head:     main  First"))
          (true (tuatara.frontend.fake:fake-frame-showing f "Untracked files (1)"))
          (true (tuatara.frontend.fake:fake-frame-showing f "Unstaged changes (1)"))
          (true (tuatara.frontend.fake:fake-frame-showing f "modified   a.txt"))
          (true (tuatara.frontend.fake:fake-frame-showing f "+two"))
          (is equal '("a.txt" "b.txt") (sort staged #'string<))
          (is equal (format nil "Second~%First~%") (git-output dir "log" "--format=%s"))
          (true (tuatara.frontend.fake:fake-frame-showing f "Head:     main  Second")))))))

(define-test (git trusted-only)
  ;; a project not trusted: asked, and with no, git never runs
  (with-test-directory (dir)
    (scratch-repository dir :trusted nil)
    (let ((tuatara.defaults::*modal-editing* nil)
          (tuatara-user:*untrusted-directories* '("/")))
      (let ((f (auto-save-session (list (format nil
                                                "C-x C-f C-a C-k ~a RET"
                                                (rimu-typed (namestring (merge-pathnames "a.txt" dir))))
                                        "C-x g" (list :wait 0.1) "n" (list :wait 0.1))
                                  :width 160)))
        (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "git runs the programs it names"))
        (false (tuatara.git::git-buffer-of (tuatara.git:repository-top (namestring dir))
                                           'tuatara.git::git-status-mode))))))

(define-test (git status-read)
  ;; what git status --porcelain=v2 says, read: branch, upstream, files of each kind, a rename
  (let ((state (tuatara.git::parse-git-status
                (format nil "# branch.oid abc~a# branch.head main~a# branch.upstream origin/main~a# branch.ab +2 -1~a1 .M N... 100644 100644 100644 1 2 src/a b.lisp~a1 A. N... 0 100644 100644 0 2 new.txt~a2 R. N... 100644 100644 100644 1 2 R100 to.txt~afrom.txt~a? loose.txt~a"
                        #\Nul #\Nul #\Nul #\Nul #\Nul #\Nul #\Nul #\Nul #\Nul))))
    (is equal "main" (tuatara.git::git-state-branch state))
    (is equal "origin/main" (tuatara.git::git-state-upstream state))
    (is = 2 (tuatara.git::git-state-ahead state))
    (is = 1 (tuatara.git::git-state-behind state))
    (is equal '(("src/a b.lisp" "modified")) (tuatara.git::git-state-unstaged state))
    (is equal '(("new.txt" "new file") ("to.txt" "renamed" "from.txt")) (tuatara.git::git-state-staged state))
    (is equal '(("loose.txt" "untracked")) (tuatara.git::git-state-untracked state))))

(define-test (git unmerged-files-read)
  ;; git status's u lines are files in conflict, a section of their own
  (let ((state (tuatara.git::parse-git-status
                (format nil "u UU N... 100644 100644 100644 100644 a1 b2 c3 both.txt~au UD N... 100644 100644 0 100644 a1 b2 c3 gone.txt~a1 .M N... 100644 100644 100644 1 2 plain.txt~a"
                        #\Nul #\Nul #\Nul))))
    (is equal '(("both.txt" "both changed") ("gone.txt" "deleted by them")) (tuatara.git::git-state-unmerged state))
    (is equal '(("plain.txt" "modified")) (tuatara.git::git-state-unstaged state))))

(define-test (git trusted-where-it-really-is)
  ;; a project is trusted by where it really is: a link from a trusted directory into an untrusted
  ;; one lends none, nor does .. out of one
  (with-test-directory (trusted)
    (with-test-directory (elsewhere)
      (let ((tuatara-user:*untrusted-directories* (list (namestring elsewhere)))
            (inside (merge-pathnames "inside/" trusted))
            (link (concatenate 'string (string-right-trim "/" (namestring trusted)) "/link")))
        (ensure-directories-exist inside)
        (sb-posix:symlink (string-right-trim "/" (namestring elsewhere)) link)
        (true (tuatara.defaults::project-trusted-p (namestring inside)))
        (false (tuatara.defaults::project-trusted-p link))
        (false (tuatara.defaults::project-trusted-p (concatenate 'string
                                                                 (namestring trusted)
                                                                 "../"
                                                                 (car (last (pathname-directory elsewhere)))
                                                                 "/")))
        (false (tuatara.defaults::project-trusted-p (concatenate 'string (namestring trusted) "not-there/")))))))

(defun native-in (dir name)
  "The native name of NAME in the directory DIR, NAME taken as it is (a * no pattern)."
  (concatenate 'string (tuatara.io:native dir) name))

(define-test (git unpushed-commits)
  ;; the commits not pushed have a section of their own: those the upstream lacks,
  ;; else, a branch with no upstream, those on no remote at all
  (with-test-directory (dir)
    (let ((repo (merge-pathnames "unpushed/" dir))
          (remote (native-in dir "remote.git")))
      (ensure-directories-exist repo)
      (scratch-repository repo)
      (git-output dir "init" "-q" "--bare" "-b" "main" remote)
      (git-output repo "remote" "add" "origin" remote)
      (git-output repo "push" "-q" "-u" "origin" "main")
      (put-file (merge-pathnames "a.txt" repo) (format nil "one~%two~%"))
      (git-output repo "commit" "-q" "-am" "Second")
      (put-file (merge-pathnames "a.txt" repo) (format nil "one~%two~%three~%"))
      (git-output repo "commit" "-q" "-am" "Third")
      (let ((f (git-session repo "a.txt" (list (list :wait 0.2)))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Unpushed to origin/main (2)"))
        ;; the branch you are on lit up at the top
        (let ((row (loop for r below 30 when (search "Head:     main"
                                                     (tuatara.frontend.fake:fake-screen-line f r)) return r)))
          (true row)
          (when row
            (true (covered-by-face (aref (tuatara.frontend.fake:fake-spans f) row) :git-status-branch 10 14))))
        (let ((state (git-state-here)))
          (is equal '("Third" "Second") (mapcar #'second (tuatara.git::git-state-unpushed state)))))
      ;; a branch of its own, not pushed: on no remote
      (git-output repo "checkout" "-q" "-b" "idea")
      (put-file (merge-pathnames "b.txt" repo) "b")
      (git-output repo "add" "b.txt")
      (git-output repo "commit" "-q" "-m" "Idea")
      (let ((f (git-session repo "a.txt" (list (list :wait 0.2)))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Unpushed, on no remote (3)")))
      ;; all pushed: no section
      (git-output repo "checkout" "-q" "main")
      (git-output repo "push" "-q")
      (let ((f (git-session repo "a.txt" (list (list :until (lambda () (let ((state (git-state-here)))
                                                                        (and state (equal "main" (tuatara.git::git-state-branch state))
                                                                             (zerop (tuatara.git::git-state-ahead state))))))
                                                (list :wait 0.2)))))
        ;; on the screen now, as the frames before showed the section
        (false (loop for row below 30 thereis (search "Unpushed" (tuatara.frontend.fake:fake-screen-line f row))))
        (false (tuatara.git::git-state-unpushed (git-state-here))))
      ;; the buffers the sessions made go, for the tests after
      (dolist (buffer (copy-list tuatara.buffer:*buffers*))
        (when (search "unpushed" (tuatara.buffer:buffer-name buffer))
          (tuatara.buffer:kill-buffer buffer)))
      (kill-buffers-visiting dir))))

(define-test (git branch-moved-while-asked-not-spun-back)
  ;; a commit made on the branch while the new branch's name is asked for is never dropped from it
  (with-test-directory (dir)
    (let ((repo (merge-pathnames "spin/" dir))
          (remote (native-in dir "remote.git"))
          (committed nil)
          (said nil))
      (ensure-directories-exist repo)
      (scratch-repository repo)
      (git-output dir "init" "-q" "--bare" "-b" "main" remote)
      (git-output repo "remote" "add" "origin" remote)
      (git-output repo "push" "-q" "-u" "origin" "main")
      (put-file (merge-pathnames "a.txt" repo) (format nil "one~%two~%"))
      (git-output repo "commit" "-q" "-am" "Second")
      (git-session repo "a.txt"
                   (list "M-x g i t - b r a n c h - s p i n - o f f RET" (list :until (asking "Spin off"))
                         (list :until (lambda ()
                                        (unless committed
                                          (git-output repo "commit" "-q" "--allow-empty" "-m" "Third")
                                          (setf committed t))))
                         "w o r k RET"
                         (list :until (asking-said "was not moved back"))
                         (lambda () (setf said (tuatara.command:editor-message tuatara.command:*editor*)))))
      (true (and said (search "made where HEAD was; main was not moved back" said)) "~a" said)
      (is string= (format nil "Third~%") (git-output repo "log" "-1" "--format=%s" "main"))
      (is string= (format nil "Third~%") (git-output repo "log" "-1" "--format=%s" "work"))
      (kill-buffers-visiting dir))))

(define-test (git branch-left-while-asked-not-spun-off)
  ;; another branch checked out while the new branch's name is asked for: nothing is spun off, and the branch
  ;; keeps its commits
  (with-test-directory (dir)
    (let ((repo (merge-pathnames "spin/" dir))
          (remote (native-in dir "remote.git"))
          (switched nil))
      (ensure-directories-exist repo)
      (scratch-repository repo)
      (git-output dir "init" "-q" "--bare" "-b" "main" remote)
      (git-output repo "remote" "add" "origin" remote)
      (git-output repo "push" "-q" "-u" "origin" "main")
      (put-file (merge-pathnames "a.txt" repo) (format nil "one~%two~%"))
      (git-output repo "commit" "-q" "-am" "Second")
      (let ((f (git-session repo "a.txt"
                            (list "M-x g i t - b r a n c h - s p i n - o f f RET" (list :until (asking "Spin off"))
                                  (list :until (lambda ()
                                                 (unless switched
                                                   (git-output repo "checkout" "-q" "-b" "other" "origin/main")
                                                   (setf switched t))))
                                  "w o r k RET"
                                  (list :until (asking-said "no longer checked out"))))))
        (true (tuatara.frontend.fake:fake-frame-showing f "main is no longer checked out: nothing spun off"))
        (is string= (format nil "Second~%") (git-output repo "log" "-1" "--format=%s" "main"))
        (is string= "" (git-output repo "branch" "--list" "work")))
      (kill-buffers-visiting dir))))

(define-test (git branch-moved-under-the-checkout-not-spun-back)
  ;; HEAD moved to another commit just before the new branch is made: the new branch does not hold the work, so
  ;; the branch is not moved back
  (with-test-directory (dir)
    (let ((repo (merge-pathnames "spin/" dir))
          (remote (native-in dir "remote.git"))
          (said nil))
      (ensure-directories-exist repo)
      (scratch-repository repo)
      (git-output dir "init" "-q" "--bare" "-b" "main" remote)
      (git-output repo "remote" "add" "origin" remote)
      (git-output repo "push" "-q" "-u" "origin" "main")
      (put-file (merge-pathnames "a.txt" repo) (format nil "one~%two~%"))
      (git-output repo "commit" "-q" "-am" "Second")
      (sb-int:encapsulate 'tuatara.git:run-git 'moved
                          (lambda (function directory arguments &rest keys)
                            (when (let ((words (tuatara.git::git-command-words arguments)))
                                    (and (equal (first words) "checkout") (equal (second words) "-b")))
                              (git-output repo "checkout" "-q" "--detach" "origin/main"))
                            (apply function directory arguments keys)))
      (unwind-protect
           (git-session repo "a.txt"
                        (list "M-x g i t - b r a n c h - s p i n - o f f RET" (list :until (asking "Spin off"))
                              "w o r k RET" (list :until (asking-said "was not moved back"))
                              (lambda () (setf said (tuatara.command:editor-message tuatara.command:*editor*)))))
        (sb-int:unencapsulate 'tuatara.git:run-git 'moved))
      (true (and said (search "made where HEAD was; main was not moved back" said)) "~a" said)
      (is string= (format nil "Second~%") (git-output repo "log" "-1" "--format=%s" "main"))
      (kill-buffers-visiting dir))))

(define-test (git branch-spun-off)
  ;; the commits a branch has that its upstream has not go to a new branch checked out; the branch goes back to
  ;; its upstream, it is said so and the status is read again
  (with-test-directory (dir)
    (let ((repo (merge-pathnames "spin/" dir))
          (remote (native-in dir "remote.git")))
      (ensure-directories-exist repo)
      (scratch-repository repo)
      (git-output dir "init" "-q" "--bare" "-b" "main" remote)
      (git-output repo "remote" "add" "origin" remote)
      (git-output repo "push" "-q" "-u" "origin" "main")
      (put-file (merge-pathnames "a.txt" repo) (format nil "one~%two~%"))
      (git-output repo "commit" "-q" "-am" "Second")
      (let ((f (git-session repo "a.txt"
                            (list "M-x g i t - b r a n c h - s p i n - o f f RET" (list :until (asking "Spin off"))
                                  "w o r k RET" (list :until (asking-said "spun off"))
                                  (list :until (lambda () (equal "work" (tuatara.git::git-state-branch
                                                                         (git-state-here)))))))))
        (true (tuatara.frontend.fake:fake-frame-showing f "On work, its work spun off from main, which went back"))
        (is equal "work" (tuatara.git::git-state-branch (git-state-here)))
        (is string= (git-output repo "rev-parse" "origin/main") (git-output repo "rev-parse" "main"))
        (is string= (format nil "Second~%") (git-output repo "log" "-1" "--format=%s" "work")))
      (kill-buffers-visiting dir))))

(defun git-status-here ()
  "The status buffer the test running made, when there is one."
  (find-if (lambda (b) (typep (tuatara.modes:buffer-major-mode b) 'tuatara.git::git-status-mode))
           (test-buffers)))

(defun git-state-here ()
  "The state of the repository the session's status last read, or NIL."
  (let ((status (git-status-here)))
    (and status (tuatara.buffer:buffer-local status 'tuatara.git::git-state))))

(defun git-session (dir file steps &key (width 120) (height 30))
  "Run STEPS (as AUTO-SAVE-SESSION takes them) once FILE in the repository
DIR is visited and its status read, the project trusted. Returns the frontend."
  (let ((tuatara.defaults::*modal-editing* nil)
        (tuatara-user:*untrusted-directories* '()))
    (values (auto-save-session (list* (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir file)))
                                      "C-x g" (list :until #'git-state-here)
                                      steps)
                               :width width :height height))))

(define-test (git names-one-line-each-and-moved-to-the-trash)
  ;; a name with a newline is one line of the status, \n in it; a file called * is
  ;; staged alone, never as a pattern; k moves a file not tracked to the trash
  (with-test-directory (dir)
    (scratch-repository dir)
    (dolist (name (list "*" "loose.txt" (format nil "two~%lines.txt")))
      (put-file (sb-ext:parse-native-namestring (native-in dir name)) "text"))
    (assert (search (namestring *test-data-directory*) (tuatara.io:home-trash)))
    (flet ((staged () (mapcar #'first (tuatara.git::git-state-staged (git-state-here))))
           (gone (name) (lambda () (null (tuatara.io:path-kind (native-in dir name) :follow nil)))))
      (let ((f (git-session dir "a.txt"
                            (list "M-< C-s U n t r a c k e d RET C-n s"
                                  (list :until (lambda () (staged)))
                                  "M-< C-s l o o s e RET x y e s RET" (list :until (gone "loose.txt"))
                                  "M-< C-s l i n e s RET x y e s RET" (list :until (gone (format nil "two~%lines.txt")))
                                  (list :until
                                        (lambda () (null (tuatara.git::git-state-untracked (git-state-here)))))))))
        (true (tuatara.frontend.fake:fake-frame-showing f "untracked  two^Jlines.txt"))
        (is equal '("*") (staged))
        (true (tuatara.io:path-kind (native-in dir "*")))
        (true (tuatara.io:path-kind (concatenate 'string (tuatara.io:home-trash) "files/loose.txt") :follow nil))
        (true (tuatara.frontend.fake:fake-frame-showing f "Moved 1 file to the trash"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Move to the trash loose.txt?"))))))

(define-test (git trashed-never-through-a-link)
  ;; a file is moved to the trash only where it really is in the repository
  (with-test-directory (dir)
    (let ((top (tuatara.io:native dir)))
      (ensure-directories-exist (merge-pathnames "real/" dir))
      (put-file (merge-pathnames "real/x.txt" dir) "x")
      (sb-posix:symlink (native-in dir "real") (native-in dir "link"))
      (true (tuatara.git::git-file-inside-p top "real/x.txt"))
      (true (tuatara.git::git-file-inside-p top "link"))
      (false (tuatara.git::git-file-inside-p top "link/x.txt")))))

(define-test (git no-commit-yet)
  ;; in a repository with no commit, a new file is unstaged, and moved to the trash
  (with-test-directory (dir)
    (flet ((git (&rest arguments) (apply #'git-output dir arguments)))
      (git "init" "-q" "-b" "main")
      (trust-test-repository dir)
      (put-file (merge-pathnames "new.txt" dir) "new")
      (git "add" "new.txt")
      (flet ((untracked () (tuatara.git::git-state-untracked (git-state-here)))
             (staged () (tuatara.git::git-state-staged (git-state-here))))
        (let ((f (git-session dir "new.txt"
                              (list "M-< C-s n e w RET u" (list :until (lambda () (untracked)))
                                    "M-< C-s n e w RET s" (list :until (lambda () (staged)))
                                    "M-< C-s n e w RET x y e s RET"
                                    (list :until (lambda () (null (probe-file (merge-pathnames "new.txt" dir)))))
                                    (list :until (lambda () (and (null (staged)) (null (untracked)))))))))
          (true (tuatara.frontend.fake:fake-frame-showing f "(no commit yet)"))
          (true (tuatara.frontend.fake:fake-frame-showing f "Unstaged 1 file"))
          (true (tuatara.frontend.fake:fake-frame-showing f "Moved 1 file to the trash"))
          (false (tuatara.frontend.fake:fake-frame-showing f "fatal"))
          (is equal "" (git "ls-files")))))))

(define-test (git deleted-file-not-visited)
  ;; RET on a file deleted says so: no empty buffer that saving would make the file again
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "rm" "-q" "a.txt")
    (put-file (merge-pathnames "b.txt" dir) "b")
    (let ((f (git-session dir "b.txt" (list "M-< C-s d e l e t e d RET RET" (list :wait 0.2)))))
      (true (tuatara.frontend.fake:fake-frame-showing f "a.txt is deleted"))
      (false (tuatara.buffer:find-buffer "a.txt")))))

(define-test (git a-status-for-each-repository)
  ;; two repositories whose directories share a name have a status each, found by their top
  (with-test-directory (dir)
    (let* ((one (native-in dir "one/repo/"))
           (two (native-in dir "two/repo/"))
           (a (tuatara.git::git-status-buffer one))
           (b (tuatara.git::git-status-buffer two)))
      (unwind-protect
           (progn
             (false (eq a b))
             (is equal "*git: repo*" (tuatara.buffer:buffer-name a))
             (is equal "*git: repo*<2>" (tuatara.buffer:buffer-name b))
             (is eq a (tuatara.git::git-status-buffer one))
             (is equal two (tuatara.buffer:buffer-local b :git-top)))
        (tuatara.buffer:kill-buffer a)
        (tuatara.buffer:kill-buffer b)))))

(define-test (git passphrase-window)
  ;; on a desktop with an askpass program, ssh asks a key's passphrase in its window; else it asks nothing
  (flet ((with-env (askpass display)
           (with-environment-variable ("SSH_ASKPASS" askpass)
             (with-environment-variable ("DISPLAY" display)
               (with-environment-variable ("WAYLAND_DISPLAY" nil)
                 (let ((tuatara.defaults::*ssh-program* "/bin/true"))
                   (tuatara.git:git-network-environment '())))))))
    (let ((tuatara.io:*askpass-programs* '()))
      (let ((env (with-env "/bin/true" ":0")))
        (true (member "GIT_SSH_COMMAND=/bin/true -o StrictHostKeyChecking=yes" env :test #'string=)
              "a server whose key is not known yet is still refused")
        (true (member "SSH_ASKPASS=/bin/true" env :test #'string=))
        (true (member "SSH_ASKPASS_REQUIRE=force" env :test #'string=))
        ;; still no program an address names
        (true (member "GIT_ALLOW_PROTOCOL=https:ssh:git:file" env :test #'string=)))
      (dolist (env (list (with-env "/bin/true" nil) (with-env "/bin/true" "") (with-env "/nonexistent/askpass" ":0")
                         (with-env nil ":0")))
        (true (member "GIT_SSH_COMMAND=/bin/true -o BatchMode=yes" env :test #'string=))
        (false (member "SSH_ASKPASS_REQUIRE=force" env :test #'string=))))
    ;; with SSH_ASKPASS naming none, OpenSSH's own, where the system put it, as ssh-agent finds it
    (let ((tuatara.io:*askpass-programs* '("/nonexistent/ssh-askpass" "/bin/true")))
      (let ((env (with-env nil ":0")))
        (true (member "SSH_ASKPASS=/bin/true" env :test #'string=))
        (true (member "SSH_ASKPASS_REQUIRE=force" env :test #'string=)))
      (with-environment-variable ("SSH_ASKPASS" nil)
        (with-environment-variable ("DISPLAY" nil)
          (with-environment-variable ("WAYLAND_DISPLAY" nil)
            (false (tuatara.git::ssh-window-askpass))
            (false (tuatara.io:desktop-p) "no desktop")
            (sb-posix:setenv "WAYLAND_DISPLAY" "" 1)
            (false (tuatara.io:desktop-p) "an empty WAYLAND_DISPLAY names none")
            (sb-posix:setenv "WAYLAND_DISPLAY" "wayland-0" 1)
            (true (tuatara.io:desktop-p))
            (is equal "/bin/true" (tuatara.git::ssh-window-askpass))))))))

(defun git-words-after-ssh (command text log &optional (said ""))
  "What GIT-FAILURE-WORDS says of git COMMAND, which printed TEXT, its ssh
having written LOG in its log and SAID on its error output."
  (tuatara.defaults::call-with-ssh-directory
   (lambda (directory)
     (put-file (tuatara.defaults::ssh-log-path directory) log)
     (put-file (tuatara.defaults::ssh-error-path directory) said)
     (let ((tuatara.git:*git-ssh-directory* directory))
       (tuatara.git:git-failure-words command text)))))

(defparameter *git-no-server-text*
  (format nil "fatal: Could not read from remote repository.~%~%~
               Please make sure you have the correct access rights~%and the repository exists.~%")
  "What git says when its ssh reached no server.")

(define-test (git what-went-wrong)
  ;; what git said went wrong: its fatal: or error: line, else its last
  (is equal "git push: fatal: You are not currently on a branch."
      (tuatara.git:git-failure-words "push" (format nil "fatal: You are not currently on a branch.~%To push the history leading to the current (detached HEAD)~%state now, use~%~%    git push origin HEAD:<name-of-remote-branch>~%")))
  (is equal "git commit: nothing added to commit"
      (tuatara.git:git-failure-words "commit" (format nil "On branch main~%nothing added to commit~%~%")))
  (is equal "git status: it failed" (tuatara.git:git-failure-words "status" ""))
  (is equal (concatenate 'string "git fetch: fatal: transport 'http' not allowed (http is never used, as anyone on "
                         "the way can read and change it: give its https address)")
      (tuatara.git:git-failure-words "fetch" (format nil "fatal: transport 'http' not allowed~%")))
  ;; no key the server takes: said plainly, with how to give ssh yours
  (is equal "git push: the server took none of the ssh keys offered (Permission denied (publickey)): ssh-add puts yours in your ssh agent"
      (git-words-after-ssh "push" *git-no-server-text* (format nil "git@github.com: Permission denied (publickey).~%")))
  ;; a submodule's changes are its own: said so, and nothing claimed reversed
  (is equal "Left sub as it is: a submodule, whose changes are its own repository's"
      (tuatara.git::git-reverse-words '() '() '(("sub" "a submodule, whose changes are its own repository's"))))
  (is equal "Reversed the changes of 2 files; moved 1 file to the trash"
      (tuatara.git::git-reverse-words '("a" "b") '("c") '()))
  (is equal '(("sub" "submodule"))
      (tuatara.git::git-state-unstaged
       (tuatara.git::parse-git-status (format nil "1 .M S.M. 160000 160000 160000 abc abc sub~a" #\Nul)))))

(define-test (git unknown-host-key-said)
  ;; a server whose key ssh does not know yet, or that you did not accept: said so, not git's last words
  (dolist (log (list (format nil "No ED25519 host key is known for github.com and you have requested strict checking.~%~
                                  Host key verification failed.~%")
                     (format nil "Host key verification failed.~%")))
    (is equal (concatenate 'string "git push: the server's key was not accepted, so ssh does not know it yet "
                           "(Host key verification failed)")
        (git-words-after-ssh "push" *git-no-server-text* log))))

(define-test (git changed-key-among-several-servers)
  ;; git reaching several servers has a log for each, so that what ssh says of one never hides another's changed key
  (tuatara.defaults::call-with-ssh-directory
   (lambda (directory)
     (put-file (tuatara.defaults::ssh-log-path directory "100")
               (format nil "** WARNING: connection is not using a post-quantum key exchange algorithm.~%"))
     (put-file (tuatara.defaults::ssh-error-path directory "100") "Welcome")
     (put-file (tuatara.defaults::ssh-log-path directory "101") (ssh-key-log :changed))
     (let ((tuatara.git:*git-ssh-directory* directory))
       (true (search "git fetch: the host key of the server differs"
                     (tuatara.git:git-failure-words "fetch" *git-no-server-text*)))))))

(define-test (git changed-host-key-refused)
  ;; a changed key is never offered: said to differ and maybe be an attack, nothing changed; the same words from the
  ;; server are only what it says, and git's own line is never taken from them
  (let* ((text (format nil "@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@~%~
                            @    WARNING: REMOTE HOST IDENTIFICATION HAS CHANGED!     @~%~
                            IT IS POSSIBLE THAT SOMEONE IS DOING SOMETHING NASTY!~%~
                            Host key for github.com has changed and you have requested strict checking.~%~
                            Host key verification failed.~%"))
         (words (git-words-after-ssh "pull" *git-no-server-text* text)))
    (true (uiop:string-prefix-p "git pull: the host key of the server differs from the one ssh knows" words))
    (true (search "attack" words))
    (true (search "nothing was changed" words))
    (false (search "github.com" words))
    (false (search "accept" words))
    (true (uiop:string-prefix-p (concatenate 'string "git pull: fatal: Could not read from remote repository. "
                                             "(said while connecting, perhaps by the server: @")
                                (git-words-after-ssh "pull" *git-no-server-text* "" text)))
    (true (uiop:string-prefix-p "git pull: fatal: Could not read"
                                (git-words-after-ssh "pull" *git-no-server-text* ""
                                                     (format nil "fatal: run this~%"))))))

(define-test (git ssh-questions-put-when-someone-can-answer)
  ;; with ssh's questions put to you: known keys not insisted on, ssh run by its full path, asking through the script
  (let ((env (tuatara.git::git-network-variables
              '("/usr/bin/ssh" "-o" "StrictHostKeyChecking=ask" "-o" "UpdateHostKeys=no")
              '("SSH_ASKPASS=/c/ask" "SSH_ASKPASS_REQUIRE=force") '())))
    (true (member "GIT_SSH_COMMAND=/usr/bin/ssh -o StrictHostKeyChecking=ask -o UpdateHostKeys=no" env
                  :test #'string=))
    (true (member "SSH_ASKPASS=/c/ask" env :test #'string=))
    (false (find-if (lambda (setting) (search "BatchMode" setting)) env))
    (true (member "GIT_ALLOW_PROTOCOL=https:ssh:git:file" env :test #'string=)))
  ;; ssh's log and error output kept apart from git's words
  (let ((tuatara.git:*git-ssh-directory* "/c/d e/"))
    (is equal "GIT_SSH_COMMAND=/usr/bin/ssh -E '/c/d e/log'.$$ -o LogLevel=INFO 2>>'/c/d e/e'.$$"
        (first (tuatara.git::git-network-variables '("/usr/bin/ssh") '() '()))))
  ;; a path the shell would read otherwise is quoted in git's ssh command, never left to PATH
  (is equal "GIT_SSH_COMMAND='/a b/ssh' -o StrictHostKeyChecking=ask"
      (first (tuatara.git::git-network-variables '("/a b/ssh" "-o" "StrictHostKeyChecking=ask") '() '()))))

(define-test (git repository-ssh-never-run)
  ;; git's ssh is the system's, by its full path: an ssh in the repository, with . on PATH, never runs; 127.0.0.1
  ;; port 1, where nothing listens, so nothing leaves this machine. The system's ssh is the fence's stand-in, which
  ;; refuses: each run of it is the one asked for here, not a reach into ~/.ssh
  (with-test-directory (dir)
    (let* ((repo (namestring (ensure-directories-exist (merge-pathnames "repo/" dir))))
           (ran (namestring (merge-pathnames "ran" dir)))
           (git (tuatara.io:find-program "git")))
      (put-program (merge-pathnames "repo/ssh" dir) (format nil "#!/bin/sh~%echo ran > '~a'~%exit 1~%" ran))
      (dolist (env (list (tuatara.git:git-network-environment '())
                         (tuatara.git::git-network-variables nil nil '())))
        (let ((command (find-if (lambda (e) (uiop:string-prefix-p "GIT_SSH_COMMAND=" e)) env))
              (before *real-home-reached*))
          (false (uiop:string-prefix-p "GIT_SSH_COMMAND=ssh" command) "~a" command)
          (sb-ext:run-program git (list "ls-remote" "ssh://127.0.0.1:1/x.git") :directory repo :output nil :error nil
                              :environment (append (list "PATH=.:/usr/bin:/bin" "GIT_TERMINAL_PROMPT=0"
                                                         (format nil "HOME=~a" (namestring dir)))
                                                   env))
          (false (probe-file ran) "the repository's ssh ran")
          (note-system-ssh-runs)
          (let ((reached (ldiff *real-home-reached* before)))
            (sb-thread:with-mutex (*real-home-lock*)
              (setf *real-home-reached* (set-difference *real-home-reached* reached)))
            (is = 1 (length reached) "the system's ssh ran once: ~s" reached)))))))

(define-test (git run-command-reaches-a-server-only-when-it-must)
  ;; the ssh machinery (a private directory, a pipe, a thread) is set up for the commands that reach a server, not
  ;; for log or status; options before the command do not hide it
  (flet ((reaches (&rest words) (tuatara.git::git-reaches-server-p words)))
    (dolist (words '(("fetch") ("pull" "--rebase") ("push" "origin" "main") ("clone" "x" "y") ("ls-remote" "origin")
                     ("submodule" "update") ("remote" "update") ("remote" "show" "origin") ("-c" "a.b=c" "fetch")
                     ("-C" "/tmp" "push")))
      (true (apply #'reaches words) "~s" words))
    (dolist (words '(("log" "--oneline" "-5") ("status") ("remote" "add" "x" "y") ("remote") ("branch" "-a")
                     ("--no-pager" "diff") ("fetchish") ()))
      (false (apply #'reaches words) "~s" words))))

(define-test (git work-is-a-job)
  ;; git's work is a job: listed, and stopped by M-x stop-job, a commit not made
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
    (git-output dir "add" "a.txt")
    (let ((hook (merge-pathnames ".git/hooks/pre-commit" dir))
          (described '()))
      (put-program hook (format nil "#!/bin/sh~%sleep 30~%"))
      (flet ((git-jobs () (remove-if-not #'tuatara.git::git-job-p tuatara.runtime:*jobs*)))
        (let ((f (git-session dir "a.txt"
                              (list "c c" (list :until (lambda () (tuatara.git::git-buffer-of (tuatara.git:repository-top (namestring dir)) 'tuatara.defaults::git-commit-mode))) "S e c o n d C-c C-c"
                                    (list :until
                                          (lambda ()
                                            (setf described (mapcar #'tuatara.runtime:job-description (git-jobs)))))
                                    "M-x s t o p - j o b RET y e s RET"
                                    (list :until (lambda () (null (git-jobs))))))))
          (true (member "git: committing" described :test #'equal))
          (false (git-jobs))
          (true (tuatara.frontend.fake:fake-frame-showing f "Stopped"))
          (is equal (format nil "First~%") (git-output dir "log" "--format=%s")))))))

(define-test (git found-where-path-names-it-from-the-root)
  ;; git is run from a directory PATH names from the root, never from one relative to wherever the editor is
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((path (sb-posix:getenv "PATH")))
      (unwind-protect
           (progn (sb-posix:setenv "PATH" "bin:." 1)
                  (false (nth-value 1 (tuatara.git:run-git (tuatara.io:native dir) '("rev-parse")))))
        (sb-posix:setenv "PATH" path 1)))
    (true (nth-value 1 (tuatara.git:run-git (tuatara.io:native dir) '("rev-parse"))))))

(define-test (git hunk-patches)
  ;; a hunk's lines chosen: a change not chosen stays as it is, a line taken away
  ;; kept and one added left out, or the other way round for a patch applied backwards
  (let ((hunk '("@@ -3,4 +3,5 @@ (defun f ()" " a" "-b" "+B" "+C" " d" "\\ No newline at end of file")))
    (multiple-value-bind (old-start old-count start count) (tuatara.git::git-hunk-range hunk)
      (is equal '(3 4 3 5) (list old-start old-count start count)))
    (is equal hunk (tuatara.git::git-hunk-patch hunk))
    (is equal '("@@ -3,3 +3,4 @@" " a" " b" "+B" " d" "\\ No newline at end of file")
        (tuatara.git::git-hunk-patch hunk :lines '(3)))
    (is equal '("@@ -3,3 +3,2 @@" " a" "-b" " d" "\\ No newline at end of file")
        (tuatara.git::git-hunk-patch hunk :lines '(2)))
    (is equal '("@@ -3,3 +3,4 @@" " a" "+B" " C" " d" "\\ No newline at end of file")
        (tuatara.git::git-hunk-patch hunk :lines '(3) :reverse t))
    (false (tuatara.git::git-hunk-patch hunk :lines '(1 5)))
    ;; where a hunk's lines are in the file, and which lines it covers
    (is = 3 (tuatara.git::git-hunk-line hunk 1))
    (is = 4 (tuatara.git::git-hunk-line hunk 3))
    (is = 6 (tuatara.git::git-hunk-line hunk 5))
    (true (tuatara.git::git-hunk-covers-p hunk 5))
    (true (tuatara.git::git-hunk-covers-p hunk 4))
    (false (tuatara.git::git-hunk-covers-p hunk 6))
    (true (tuatara.git::git-hunk-covers-p '("@@ -4,3 +4,2 @@" " a" "-gone" " b") 5))
    (false (tuatara.git::git-hunk-covers-p '("@@ -4,3 +4,2 @@" " a" "-gone" " b") 3)))
  (is equal (list (format nil "diff --git a/a b/a~%") '("@@ -1 +1 @@" "-x" "+y") '("@@ -9 +9 @@" "-p" "+q"))
      (tuatara.git::git-parse-diff (format nil "diff --git a/a b/a~%@@ -1 +1 @@~%-x~%+y~%@@ -9 +9 @@~%-p~%+q~%")))
  (is equal '("") (tuatara.git::git-parse-diff "")))

(defun numbered-lines (count &rest changed)
  "COUNT lines, l1, l2 ..., but for those whose numbers CHANGED names, given in upper case, L2."
  (format nil "~{~a~%~}" (loop for i from 1 to count
                               collect (format nil "~:[l~;L~]~d" (member i changed) i))))

(define-test (git stage-hunks-and-lines)
  ;; s on a hunk stages it alone, u unstages it, x reverses it; lines selected
  ;; in a hunk are staged alone; l visits the file at the hunk's line
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (numbered-lines 20))
    (git-output dir "commit" "-q" "-am" "Twenty")
    (put-file (merge-pathnames "a.txt" dir) (numbered-lines 20 2 15))
    (flet ((shows (text) (lambda () (search text (tuatara.buffer:buffer-string (git-status-here)))))
           (staged () (git-output dir "diff" "--cached"))
           (unstaged () (git-output dir "diff")))
      (let ((f (git-session dir "a.txt"
                            (list ;; title, file, first hunk: staged alone
                                  "M-< n n TAB" (list :until (shows "+L15"))
                                  "n s" (list :until (lambda () (search "+L2" (staged))))
                                  ;; the hunk staged leaves the unstaged changes
                                  (list :until (shows "Staged changes"))
                                  ;; unstaged again from the staged section
                                  "M-< C-s S t a g e d RET n TAB"
                                  (list :until (lambda () (let ((text (tuatara.buffer:buffer-string (git-status-here))))
                                                    (search "+L2" text :start2 (search "Staged changes" text)))))
                                  "n u" (list :until (lambda () (zerop (length (staged)))))
                                  ;; the second hunk reversed, asked, which says it cannot be undone
                                  "M-< C-s L 1 5 RET x y e s RET"
                                  (list :until (lambda () (not (search "L15" (unstaged)))))))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Reverse the hunk of a.txt? (y or n"))
        (true (tuatara.frontend.fake:fake-frame-showing f "It cannot be undone: git kept no copy of them."))
        (true (tuatara.frontend.fake:fake-frame-showing f "Reversed the hunk of a.txt"))
        (is equal (numbered-lines 20 2) (alexandria:read-file-into-string (merge-pathnames "a.txt" dir)))))
    ;; two lines added, one of them selected and staged
    (put-file (merge-pathnames "a.txt" dir) (format nil "l1~%new one~%new two~%~a" (subseq (numbered-lines 20) 3)))
    (let ((f (git-session dir "a.txt"
                          (list "M-< n n TAB"
                                (list :until
                                      (lambda () (search "+new two" (tuatara.buffer:buffer-string (git-status-here)))))
                                "M-< C-s n e w SPC o RET C-a C-SPC C-e s"
                                (list :until (lambda () (search "new one" (git-output dir "diff" "--cached"))))
                                ;; l on a hunk's line visits the file there
                                "M-< C-s n e w SPC t RET l" (list :wait 0.3)))))
      (declare (ignore f))
      (false (search "new two" (git-output dir "diff" "--cached")))
      (true (search "new two" (git-output dir "diff")))
      (let ((visited (tuatara.buffer:find-buffer "a.txt")))
        (is = 2 (tuatara.buffer:buffer-line-number visited (tuatara.buffer:buffer-point visited)))))))

(define-test (git stage-hunk-in-the-file)
  ;; M-x git-stage-hunk in a file's own buffer stages the change at point alone
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (numbered-lines 20))
    (git-output dir "commit" "-q" "-am" "Twenty")
    (put-file (merge-pathnames "a.txt" dir) (numbered-lines 20 2 15))
    (let ((tuatara.defaults::*modal-editing* nil)
          (tuatara-user:*untrusted-directories* '()))
      (let ((f (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "a.txt")))
                                        "M-< C-s L 1 5 RET M-x g i t - s t a g e - h u n k RET"
                                        (list :until (lambda () (search "L15" (git-output dir "diff" "--cached"))))
                                        "M-< M-x g i t - s t a g e - h u n k RET" (list :wait 0.3))
                                  :width 120)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Staged the hunk at line 15"))
        (true (tuatara.frontend.fake:fake-frame-showing f "No change at line 1 left to stage"))
        (false (search "L2" (git-output dir "diff" "--cached")))
        (true (search "L2" (git-output dir "diff")))))))

(define-test (git stage-hunk-never-waits-for-line-counts)
  ;; staging a hunk in a file whose lines are still being counted says so at once, never waiting
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (numbered-lines 20 2 15))
    (let ((tuatara.defaults::*modal-editing* nil)
          (tuatara-user:*untrusted-directories* '())
          (waits 0)
          (staging nil))
      ;; the file's lines not counted yet, as for a large file just opened, while its hunk is staged
      (sb-int:encapsulate 'tuatara.git::git-file-hunk 'staging (lambda (function how)
                                                                 (setf staging t)
                                                                 (unwind-protect (funcall function how)
                                                                   (setf staging nil))))
      (sb-int:encapsulate 'tuatara.buffer:buffer-indexed-p 'not-yet (lambda (function buffer)
                                                                      (and (not staging) (funcall function buffer))))
      (sb-int:encapsulate 'tuatara.buffer:ensure-indexed 'count-waits (lambda (function buffer)
                                                                        (when staging (incf waits))
                                                                        (funcall function buffer)))
      (unwind-protect
           (let ((f (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "a.txt")))
                                             "M-x g i t - s t a g e - h u n k RET"
                                             (list :until (asking-said "still being counted")))
                                       :width 120)))
             (true (tuatara.frontend.fake:fake-frame-showing f "still being counted")))
        (sb-int:unencapsulate 'tuatara.git::git-file-hunk 'staging)
        (sb-int:unencapsulate 'tuatara.buffer:buffer-indexed-p 'not-yet)
        (sb-int:unencapsulate 'tuatara.buffer:ensure-indexed 'count-waits))
      (is = 0 waits))))

(define-test (git status-look-only-read-in-the-background)
  ;; reading a status again finds whether its repository is looked at only on the job's thread
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((on-editor '()) (editor-thread nil))
      (sb-int:encapsulate 'tuatara.git::git-look-only-reason 'where
                          (lambda (function &rest arguments)
                            (when (eq sb-thread:*current-thread* editor-thread) (push t on-editor))
                            (apply function arguments)))
      (unwind-protect
           (git-session dir "a.txt"
                        (list (list :until (lambda ()
                                             (setf editor-thread sb-thread:*current-thread*)
                                             (tuatara.git::git-refresh-status (git-status-here))
                                             (setf editor-thread nil)
                                             t))
                              (list :until (lambda ()
                                             (not (tuatara.buffer:buffer-local (git-status-here)
                                                                               'tuatara.git::git-reading))))))
        (sb-int:unencapsulate 'tuatara.git::git-look-only-reason 'where))
      (false on-editor))))

(define-test (git own-commands-asked-in-the-background)
  ;; while evidence directories are named, git is asked for its own commands on a job's thread
  (with-test-directory (dir)
    (let ((repo (namestring (ensure-directories-exist (merge-pathnames "repo/" dir))))
          (ev (namestring (ensure-directories-exist (merge-pathnames "ev/" dir))))
          (on-editor '()) (editor-thread nil))
      (scratch-repository repo)
      (sb-int:encapsulate 'tuatara.io:filter-through-program 'where
                          (lambda (function &rest arguments)
                            (when (eq sb-thread:*current-thread* editor-thread) (push t on-editor))
                            (apply function arguments)))
      (unwind-protect
           (with-evidence-directories ((list ev))
             (setf tuatara.git::*git-built-in-commands* nil)
             (let ((f (git-session repo "a.txt"
                                   (list (list :until (lambda () (setf editor-thread sb-thread:*current-thread*) t))
                                         "M-x g i t - r u n - c o m m a n d RET l o g SPC - - o n e l i n e RET"
                                         (list :until (lambda () (tuatara.buffer:find-buffer "*git output*")))
                                         (list :wait 0.3)))))
               (true (tuatara.frontend.fake:fake-frame-showing f "First"))))
        (sb-int:unencapsulate 'tuatara.io:filter-through-program 'where))
      (true tuatara.git::*git-built-in-commands*)
      (false on-editor))))

(define-test (git own-commands-not-kept-when-git-fails)
  ;; git failing to list its own commands is said, not kept: asked again, the list is read
  (with-test-directory (dir)
    (let ((ev (namestring (ensure-directories-exist (merge-pathnames "ev/" dir))))
          (kept tuatara.git::*git-built-in-commands*))
      (with-evidence-directories ((list ev))
        (unwind-protect
             (progn
               (setf tuatara.git::*git-built-in-commands* nil)
               (sb-int:encapsulate 'tuatara.io:filter-through-program 'failing
                                   (lambda (function &rest arguments)
                                     (declare (ignore function arguments))
                                     (values (tuatara.text:string-octets "") "" 1)))
               (unwind-protect
                    (true (search "git did not list them" (or (tuatara.git::git-command-refusal '("log")) "")))
                 (sb-int:unencapsulate 'tuatara.io:filter-through-program 'failing))
               (false tuatara.git::*git-built-in-commands*)
               (false (tuatara.git::git-command-refusal '("log")))
               (true (member "log" tuatara.git::*git-built-in-commands* :test #'string=)))
          (setf tuatara.git::*git-built-in-commands* kept))))))

(define-test (git helper-addresses-refused)
  ;; an address naming a helper program (NAME::) is never given to git; others are
  (dolist (address '("ext::sh" "fd::17" "Transport::x" "a+b.c-d::y"))
    (false (tuatara.git::git-address-p address) "~s" address))
  (dolist (address '("https://example.invalid/r.git" "git@example.invalid:r.git" "/tmp/a::b" "ssh://h/r::x"
                     "/home/u/My Repos/x.git"))
    (true (tuatara.git::git-address-p address) "~s" address))
  (dolist (address (list "-x" "" (format nil "/tmp/a~cb" #\Newline)))
    (false (tuatara.git::git-address-p address) "~s" address)))

(define-test (git stage-hunk-in-a-file-of-lone-returns)
  ;; in a file whose carriage returns end lines alone, git counts lines by newlines: the
  ;; hunk staged is git's at point's line, never the one at the editor's line of that number
  (with-test-directory (dir)
    (scratch-repository dir)
    (flet ((text (first last)
             (format nil
                     "~a~%~{~a~%~}"
                     (substitute #\Return #\| first)
                     (append (loop for i from 2 to 11 collect (format nil "l~d" i)) (list last)))))
      (put-file (merge-pathnames "a.txt" dir) (text "h|h|h|h|h|h|h|h" "l12"))
      (git-output dir "commit" "-q" "-am" "Lone returns")
      (put-file (merge-pathnames "a.txt" dir) (text "H|h|h|h|h|h|h|h" "L12")))
    (let ((tuatara.defaults::*modal-editing* nil)
          (tuatara-user:*untrusted-directories* '())
          (visit (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "a.txt")))))
      ;; l5, the editor's 12th line and git's 5th, is no change
      (let ((f (auto-save-session (list visit "M-< C-s l 5 RET M-x g i t - s t a g e - h u n k RET"
                                        (list :until (asking-said "left to stage")))
                                  :width 120)))
        (true (tuatara.frontend.fake:fake-frame-showing f "No change at line 5 left to stage"))
        (is string= "" (git-output dir "diff" "--cached")))
      (tuatara.buffer:kill-buffer (git-buffer-named "a.txt"))
      ;; L12, git's 12th line, stages its hunk alone
      (let ((f (auto-save-session (list visit "M-< C-s L 1 2 RET M-x g i t - s t a g e - h u n k RET"
                                        (list :until (lambda () (search "L12" (git-output dir "diff" "--cached")))))
                                  :width 120)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Staged the hunk at line 12"))
        (false (search "H" (git-output dir "diff" "--cached")))
        (true (search (format nil "+H~ch" #\Return) (git-output dir "diff")))))))

(defun asking-said (words)
  "A function true once the echo area says something holding WORDS."
  (lambda () (let ((message (tuatara.command:editor-message tuatara.command:*editor*)))
               (and message (search words message)))))

(defun asking (prompt &key details)
  "A function true while the editor asks a question whose prompt holds PROMPT;
with DETAILS, a prompt under 80 columns with DETAILS in the details shown
beside it."
  (lambda ()
    (let* ((editor tuatara.command:*editor*)
           (asked (and editor (tuatara.command:editor-minibuffer-active editor)
                       (or (tuatara.command:editor-minibuffer-prompt editor) "")))
           (beside (tuatara.buffer:find-buffer "*Question*")))
      (and asked (search prompt asked)
           (or (null details)
               (and (< (length asked) 80) beside (search details (tuatara.buffer:buffer-string beside))))))))

(defun git-branch-names (dir)
  "The branches of the repository DIR, as git lists them."
  (sort (remove ""
                (uiop:split-string (git-output dir "for-each-ref" "--format=%(refname:short)" "refs/heads")
                                   :separator '(#\Newline))
                :test #'string=)
        #'string<))

(define-test (git branch-questions-from-one-reading)
  ;; moving a branch and setting its upstream ask both their questions from one reading of the branches
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "branch" "side")
    (let ((readings 0))
      (sb-int:encapsulate 'tuatara.git::git-ask 'count-readings
                          (lambda (function doing &rest arguments)
                            (when (equal doing "Reading the branches") (incf readings))
                            (apply function doing arguments)))
      (unwind-protect
           (let ((f (git-session dir "a.txt"
                                 (list "~ b x" (list :until (asking "Reset branch"))
                                       "s i d e RET" (list :until (asking "Reset side to:")) "C-g"
                                       "b u" (list :until (asking "Upstream of ("))
                                       "s i d e RET" (list :until (asking "Upstream of side:")) "C-g"))))
             (true (tuatara.frontend.fake:fake-frame-showing f "Upstream of side:")))
        (sb-int:unencapsulate 'tuatara.git::git-ask 'count-readings))
      (is = 2 readings))))

(define-test (git branch-menu)
  ;; b opens the branch menu: a new branch checked out, another checked out,
  ;; renamed, deleted; ~ shows the actions the slim menu leaves out
  (with-test-directory (dir)
    (scratch-repository dir)
    (flet ((on () (string-trim '(#\Newline) (git-output dir "branch" "--show-current"))))
      (let ((f (git-session dir "a.txt"
                            (list "b" (list :wait 0.1)
                                  "c" (list :until (asking "New branch:")) "t o p i c RET"
                                  (list :until (asking "Start topic at")) "RET"
                                  (list :until (lambda () (equal "topic" (on))))
                                  "b b" (list :until (asking "Check out:")) "m a i n RET"
                                  (list :until (lambda () (equal "main" (on))))
                                  "b m" (list :until (asking "Rename branch")) "t o p i c RET"
                                  (list :until (asking "Rename topic to:")) "f e a t RET"
                                  (list :until (lambda () (equal '("feat" "main") (git-branch-names dir))))
                                  "b d" (list :until (asking "Delete branch:")) "f e a t RET"
                                  (list :until (asking "Delete the branch feat?")) "y e s RET"
                                  (list :until (lambda () (equal '("main") (git-branch-names dir))))
                                  "~ b" (list :wait 0.2) "C-g")
                            :width 120 :height 30)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Branch"))
        (true (tuatara.frontend.fake:fake-frame-showing f "b Branch or revision"))
        (true (tuatara.frontend.fake:fake-frame-showing f "c New branch"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Checked out main"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Deleted feat"))
        (true (tuatara.frontend.fake:fake-frame-showing f "s Spin off the work"))))
    ;; a branch with commits no other has is deleted only when asked again
    (git-output dir "checkout" "-q" "-b" "side")
    (put-file (merge-pathnames "side.txt" dir) "side")
    (git-output dir "add" "side.txt")
    (git-output dir "commit" "-q" "-m" "Side")
    (git-output dir "checkout" "-q" "main")
    (git-session dir "a.txt"
                 (list "b d" (list :until (asking "Delete branch:")) "s i d e RET"
                       (list :until (asking "Delete the branch side?")) "y e s RET"
                       (list :until (asking "Delete side all the same?" :details "on no other branch")) "y e s RET"
                       (list :until (lambda () (equal '("main") (git-branch-names dir))))))
    (is equal '("main") (git-branch-names dir))
    ;; a name git would read as an option is never given to it
    ;; an action pushed to the slim menus by an init file, its symbol its own, is shown
    (let ((tuatara-user:*git-slim-actions* (list (intern "GIT-BRANCH-RESET" :tuatara-user)))
          (tuatara.command::*current-buffer* (tuatara.buffer:make-buffer "*slim test*")))
      (true (tuatara.git::git-menu-shows-p
             (find 'tuatara.git::git-branch-reset
                   (tuatara.command::menu-entries (gethash 'tuatara.git::git-branch-menu tuatara.command::*menus*)
                                                  :all t)
                   :key #'tuatara.command:menu-entry-command))))
    (false (tuatara.git::git-name-p "--force"))
    (false (tuatara.git::git-name-p "a b"))
    (true (tuatara.git::git-name-p "origin/main"))))

(define-test (git worktree-menu)
  ;; Z makes a worktree for a new branch, shows its status, and deletes it, asked
  (with-test-directory (dir)
    ;; both in a directory whose name holds the worktree's: part of its name would choose the main one
    (let ((repo (merge-pathnames "a-wt-b/repo/" dir))
          (tree (native-in dir "a-wt-b/wt")))
      (ensure-directories-exist repo)
      (scratch-repository repo)
      (with-untrusted-directories ('())
      (let ((tuatara.defaults::*modal-editing* nil)
            (typed-tree (format nil "~a RET" (rimu-typed (tuatara.defaults::abbreviated-path tree)))))
        (let ((f (auto-save-session
                  (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in repo "a.txt")))
                        "C-x g" (list :until #'git-state-here)
                        "~ Z c" (list :until (asking "New branch:")) "w o r k RET"
                        (list :until (asking "Start work at")) "RET"
                        (list :until (asking "Worktree for work at:")) (format nil "C-a C-k ~a RET" (rimu-typed tree))
                        (list :until (lambda () (search "[work]" (git-output repo "worktree" "list"))))
                        "Z g" (list :until (asking "Status of worktree:")) typed-tree
                        (list :until (lambda () (tuatara.buffer:find-buffer "*git: wt*")))
                        "Z d" (list :until (asking "Delete worktree:")) typed-tree
                        (list :until (asking "Delete the worktree")) "y e s RET"
                        (list :until (lambda () (not (search "[work]" (git-output repo "worktree" "list"))))))
                  :width 120 :height 30)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Worktree"))
          (true (tuatara.frontend.fake:fake-frame-showing f "The new branch work checked out in"))
          (true (tuatara.frontend.fake:fake-frame-showing f "Deleted the worktree"))
          (false (probe-file (concatenate 'string tree "/")))
          (true (member "work" (git-branch-names repo) :test #'string=))))))))

(defun git-log-subjects (dir)
  "The subjects of the commits of the repository DIR, the latest first."
  (remove "" (uiop:split-string (git-output dir "log" "--format=%s") :separator '(#\Newline)) :test #'string=))

(define-test (git commit-menu)
  ;; c c commits what is staged; -a every change; c a amends with the message
  ;; written again; c w rewords alone; c e extends; c f and c s fix up and squash
  (with-test-directory (dir)
    (scratch-repository dir)
    (flet ((change (name text) (put-file (merge-pathnames name dir) text))
           (committed-p (subject) (lambda () (equal subject (first (git-log-subjects dir)))))
           (commit-buffer ()
             (tuatara.git::git-buffer-of (tuatara.git:repository-top (namestring dir))
                                         'tuatara.defaults::git-commit-mode)))
      (change "a.txt" (format nil "one~%two~%"))
      (let* ((first (string-trim '(#\Newline) (git-output dir "rev-parse" "--short" "HEAD")))
             (reworded nil)
             (f (git-session dir "a.txt"
                            (list ;; nothing staged: refused, then committed with -a
                                  "c c" (list :wait 0.4)
                                  "c - a c"
                                  (list :until #'commit-buffer)
                                  "S e c o n d C-c C-c"
                                  (list :until (committed-p "Second"))
                                  ;; amended: the message written again, the new change in it
                                  (lambda ()
                                    (change "a.txt" (format nil "one~%two~%three~%"))
                                    (git-output dir "add" "a.txt"))
                                  "c a"
                                  (list :until #'commit-buffer)
                                  "C-k T w o RET"
                                  (list :wait 0.1)
                                  "C-c C-c"
                                  (list :until (committed-p "Two"))
                                  ;; reworded: what is staged left out
                                  (lambda () (change "b.txt" "b") (git-output dir "add" "b.txt"))
                                  "c w"
                                  (list :until #'commit-buffer)
                                  "C-k D u e RET"
                                  (list :wait 0.1)
                                  "C-c C-c"
                                  (list :until (committed-p "Due"))
                                  (lambda () (setf reworded (git-output dir "show" "--stat" "HEAD")))
                                  ;; extended with what is staged, the message kept
                                  "c e"
                                  (list :until (lambda () (search "b.txt" (git-output dir "show" "--stat" "HEAD"))))
                                  ;; a fixup of the first commit and a squash into it
                                  (lambda () (change "c.txt" "c") (git-output dir "add" "c.txt"))
                                  ;; left out of the slim menu: said so, the menu kept open, nothing else run
                                  "c f" (list :wait 0.2) "C-g"
                                  "~ c f"
                                  (list :until (asking "Fix up commit"))
                                  (format nil "~a RET" (key-string first))
                                  (list :until (committed-p "fixup! First"))
                                  (lambda () (change "d.txt" "d") (git-output dir "add" "d.txt"))
                                  "c s"
                                  (list :until (asking "Squash into commit"))
                                  (format nil "~a RET" (key-string first))
                                  (list :until (committed-p "squash! First"))))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Nothing staged: s stages a file"))
        (true (tuatara.frontend.fake:fake-frame-showing f "- a Every change (--all)"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Fix up (f) is left out of this menu now; Slim menus:"))
        (is equal '("squash! First" "fixup! First" "Due" "First") (git-log-subjects dir))
        (is equal (format nil "one~%two~%three~%") (git-output dir "show" "HEAD~2:a.txt"))
        (false (search "b.txt" reworded))
        (true (search "b.txt" (git-output dir "show" "--stat" "HEAD~2")))))))

(define-test (git commit-message-typed-at-once)
  ;; with modal editing, a new commit's message, shown when git has read what is staged (work
  ;; from the background), begins in INSERT state, its very first key typed; amending, the
  ;; message there already, begins in NORMAL
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
    (git-output dir "add" "a.txt")
    (let ((tuatara.defaults::*modal-editing* t)
          (tuatara-user:*untrusted-directories* '())
          (states '()))
      (flet ((commit-buffer ()
               (tuatara.git::git-buffer-of (tuatara.git:repository-top (namestring dir))
                                           'tuatara.defaults::git-commit-mode))
             (committed-p (subject) (lambda () (equal subject (first (git-log-subjects dir))))))
        (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "a.txt")))
                                 "C-x g" (list :until #'git-state-here)
                                 "c c" (list :until #'commit-buffer)
                                 (list :until (lambda () (push (tuatara.defaults::modal-state (commit-buffer)) states)))
                                 "S e c o n d C-c C-c" (list :until (committed-p "Second"))
                                 "c a" (list :until #'commit-buffer)
                                 (list :until (lambda () (push (tuatara.defaults::modal-state (commit-buffer)) states)))
                                 "C-c C-k")
                           :width 120 :height 30)
        (is equal '(:normal :insert) states)
        (is equal '("Second" "First") (git-log-subjects dir)))))
  ;; the message git in a terminal asks for, opened as a file: typed at once too
  (with-test-directory (dir)
    (let ((path (merge-pathnames "COMMIT_EDITMSG" dir))
          (tuatara.defaults::*modal-editing* t))
      (put-file path (format nil "~%# Please enter the commit message.~%"))
      (let* ((editor (nth-value 1 (run-keys "T h i r d" :file (namestring path))))
             (b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
        (is string= (format nil "Third~%# Please enter the commit message.~%") (tuatara.buffer:buffer-string b))
        (tuatara.buffer:kill-buffer b)))))

(define-test (git file-left-typing-opened-in-normal-state)
  ;; with modal editing, a file left in INSERT state for the status (C-x g works while typing)
  ;; and opened again from it with RET comes back in NORMAL state: j moves, typing nothing
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
    (let ((tuatara.defaults::*modal-editing* t)
          (tuatara-user:*untrusted-directories* '())
          (state nil))
      (flet ((file () (tuatara.buffer:find-buffer "a.txt")))
        (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "a.txt")))
                                 "i x" "C-x g" (list :until #'git-state-here)
                                 "M-< C-s a . t x t RET RET"
                                 (list :until (lambda () (eq (file) (tuatara.display:window-buffer
                                                                     (tuatara.command:editor-window tuatara.command:*editor*)))))
                                 (lambda () (setf state (tuatara.defaults::modal-state (file))))
                                 "j")
                           :width 120 :height 30)
        (is eq :normal state)
        (is string= (format nil "xone~%two~%") (tuatara.buffer:buffer-string (file)))))))

(define-test (git stash-menu)
  ;; z z puts changes aside with a message; the status lists the stash; RET
  ;; shows it; z p brings it back and drops it; z d drops one, asked
  (with-test-directory (dir)
    (scratch-repository dir)
    (flet ((change (text) (put-file (merge-pathnames "a.txt" dir) text))
           (stashes () (git-output dir "stash" "list")))
      (change (format nil "one~%two~%"))
      (let ((f (git-session dir "a.txt"
                            (list "z z" (list :until (asking "Stash message")) "P a r k e d RET"
                                  (list :until (lambda () (search "Parked" (stashes))))
                                  (list :until
                                        (lambda ()
                                          (search "Stashes (1)" (tuatara.buffer:buffer-string (git-status-here)))))
                                  "M-< C-s s t a s h @ RET RET"
                                  (list :until (lambda () (git-buffer-named "*git stash@{0}*")))
                                  (list :wait 0.1) "C-x o"
                                  "z p" (list :until (asking "Pop stash")) "RET"
                                  (list :until (lambda () (zerop (length (stashes)))))
                                  (lambda () (change (format nil "one~%three~%")))
                                  "z z" (list :until (asking "Stash message")) "RET"
                                  (list :until (lambda () (plusp (length (stashes)))))
                                  "z d" (list :until (asking "Drop stash")) "RET"
                                  (list :until (asking "Drop stash@{0}?" :details "It cannot be undone")) "y e s RET"
                                  (list :until (lambda () (zerop (length (stashes)))))))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Put the changes aside"))
        (true (search "+two" (tuatara.buffer:buffer-string (git-buffer-named "*git stash@{0}*"))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Popped stash@{0}"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Dropped stash@{0}"))
        (is equal (format nil "one~%") (alexandria:read-file-into-string (merge-pathnames "a.txt" dir)))))))

(define-test (git log-and-diff-menus)
  ;; L L lists the commits; -g draws the graph; L f a file's; L r the reflog;
  ;; RET shows a commit; d d every change, d s what is staged, -s the counts
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
    (git-output dir "commit" "-q" "-am" "Second")
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%three~%"))
    (flet ((log-text () (let ((b (tuatara.buffer:find-buffer "*git log*"))) (and b (tuatara.buffer:buffer-string b)))))
      (let ((f (git-session dir "a.txt"
                            (list "~ L L" (list :until (lambda () (search "Second" (or (log-text) ""))))
                                  (lambda () (setf (getf (symbol-plist 'log-and-diff) :plain) (log-text)))
                                  "h C-x g" (list :wait 0.2)
                                  "L - g L" (list :until (lambda () (search "* " (or (log-text) ""))))
                                  "h C-x g" (list :wait 0.2)
                                  "L r" (list :until (lambda () (search "commit (initial): First" (or (log-text) ""))))
                                  "M-< C-s i n i t i a l RET RET"
                                  (list :until (lambda () (git-buffer-named "*git commit ")))
                                  "C-x 1 C-x g" (list :wait 0.2)
                                  "d d" (list :until (lambda () (tuatara.buffer:find-buffer "*git diff*")))
                                  "C-x 1 C-x g" (list :wait 0.2)
                                  "d s" (list :wait 0.4)
                                  "d - s u"
                                  (list :until (lambda () (tuatara.buffer:find-buffer "*git diff unstaged*")))))))
        (let ((plain (getf (symbol-plist 'log-and-diff) :plain)))
          (true (search "Log of HEAD" plain))
          (true (search "First" plain))
          (true (search "(HEAD -> main) Second" plain)))
        (true (search "commit (initial): First" (log-text)))
        (true (search "+three" (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*git diff*"))))
        (true (tuatara.frontend.fake:fake-frame-showing f "Nothing staged"))
        (true (search "a.txt | 1 +"
                      (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*git diff unstaged*"))))))))

(define-test (git fetch-pull-push-menus)
  ;; a remote in a directory: P p pushes, f u fetches what another clone pushed,
  ;; F u brings it in; a forced push is asked first, and no leaves it
  (with-test-directory (dir)
    (let ((repo (merge-pathnames "repo/" dir))
          (remote (native-in dir "remote.git"))
          (other (merge-pathnames "other/" dir)))
      (ensure-directories-exist repo)
      (scratch-repository repo)
      (git-output dir "init" "-q" "--bare" "-b" "main" remote)
      (git-output repo "remote" "add" "origin" remote)
      (git-output repo "push" "-q" "-u" "origin" "main")
      (git-output dir "clone" "-q" remote (namestring other))
      (git-output other "config" "user.name" "Other")
      (git-output other "config" "user.email" "o@example.invalid")
      (git-output other "config" "commit.gpgsign" "false")
      (put-file (merge-pathnames "a.txt" repo) (format nil "one~%two~%"))
      (git-output repo "commit" "-q" "-am" "Mine")
      (flet ((remote-subjects () (git-log-subjects remote)))
        (let ((tuatara.defaults::*modal-editing* nil)
              (tuatara-user:*untrusted-directories* '()))
          (let ((f (auto-save-session
                    (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in repo "a.txt")))
                          "C-x g" (list :until #'git-state-here)
                          "P p" (list :until (lambda () (equal "Mine" (first (remote-subjects)))))
                          (lambda ()
                            (git-output other "pull" "-q")
                            (put-file (merge-pathnames "b.txt" other) "b")
                            (git-output other "add" "b.txt")
                            (git-output other "commit" "-q" "-m" "Theirs")
                            (git-output other "push" "-q"))
                          "f u"
                          (list :until
                                (lambda () (search "Theirs" (git-output repo "log" "--format=%s" "origin/main"))))
                          (list :until (lambda () (notany #'tuatara.git::git-job-p tuatara.runtime:*jobs*)))
                          (list :wait 0.1)
                          "F u" (list :until (lambda () (equal "Theirs" (first (git-log-subjects repo)))))
                          "P - f p" (list :until (asking "Force the push, if the remote" :details "unless it has new ones"))
                          "n o RET" (list :wait 0.3))
                    :width 120 :height 30)))
            (true (tuatara.frontend.fake:fake-frame-showing f "Pushed"))
            (true (tuatara.frontend.fake:fake-frame-showing f "Fetched"))
            (true (tuatara.frontend.fake:fake-frame-showing f "Pulled"))
            (is equal '("Theirs" "Mine" "First") (git-log-subjects repo))))))))

(defun git-commit-file (dir name text subject)
  "Write TEXT to the file NAME of the repository DIR and commit it with SUBJECT."
  (put-file (merge-pathnames name dir) text)
  (git-output dir "add" name)
  (git-output dir "commit" "-q" "-m" subject))

(define-test (git merge-rebase-pick-revert-reset)
  ;; m m merges a branch; one changing a line both sides stops half way, the
  ;; status says so, m a stops it; R e rebases; A A picks; _ _ reverts; X m
  ;; and X H reset, the hard one asked
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "checkout" "-q" "-b" "side")
    (git-commit-file dir "side.txt" "side" "Side file")
    (git-output dir "checkout" "-q" "main")
    (git-commit-file dir "main.txt" "main" "Main file")
    (flet ((subjects () (git-log-subjects dir))
           (status-text () (tuatara.buffer:buffer-string (git-status-here))))
      (let ((f (git-session dir "a.txt"
                            (list "m m" (list :until (asking "Merge:")) "s i d e RET"
                                  (list :until (lambda () (probe-file (merge-pathnames "side.txt" dir)))))
                            :width 120 :height 30)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Merged side"))
        (true (search "Merge branch 'side'" (first (subjects)))))
      ;; a merge stopped half way, then stopped
      (git-output dir "checkout" "-q" "-b" "clash" "HEAD~1")
      (git-commit-file dir "a.txt" (format nil "theirs~%") "Theirs")
      (git-output dir "checkout" "-q" "main")
      (git-commit-file dir "a.txt" (format nil "ours~%") "Ours")
      (let ((f (git-session dir "a.txt"
                            (list "m m" (list :until (asking "Merge:")) "c l a s h RET"
                                  (list :until (lambda () (search "Doing:    merging" (status-text))))
                                  "m a" (list :until (asking "Stop the merge?")) "y e s RET"
                                  (list :until (lambda () (not (search "Doing:" (status-text))))))
                            :width 160 :height 30)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Doing:    merging (c c commits once the files are put right and staged, m a stops it)"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Stopped the merge"))
        (is equal (format nil "ours~%") (alexandria:read-file-into-string (merge-pathnames "a.txt" dir))))
      ;; a branch rebased on main, a commit picked, one reverted
      (git-output dir "checkout" "-q" "-b" "topic" "HEAD~2")
      (git-commit-file dir "topic.txt" "topic" "Topic file")
      (let ((pick (string-trim '(#\Newline) (git-output dir "rev-parse" "--short" "clash"))))
        (git-session dir "a.txt"
                     (list "R e" (list :until (asking "Rebase on")) "m a i n RET"
                           (list :until (lambda () (search "Ours" (git-output dir "log" "--format=%s"))))
                           "A A" (list :until (asking "Cherry-pick commit")) (format nil "~a RET" (key-string pick))
                           (list :until
                                 (lambda ()
                                   (or (equal "Theirs" (first (subjects)))
                                       (search "Doing:    cherry" (status-text)))))))
        (true (search "Topic file" (git-output dir "log" "--format=%s")))
        ;; the pick clashed with Ours: stopped from its menu
        (git-session dir "a.txt"
                     (list (list :until (lambda () (search "Doing:    cherry-picking" (status-text))))
                           "A a" (list :until (asking "Stop the cherry-pick?")) "y e s RET"
                           (list :until (lambda () (not (search "Doing:" (status-text)))))))
        (is equal "Topic file" (first (subjects))))
      (let ((topic (string-trim '(#\Newline) (git-output dir "rev-parse" "--short" "HEAD"))))
        (git-session dir "a.txt"
                     (list "_ _" (list :until (asking "Revert commit")) (format nil "~a RET" (key-string topic))
                           (list :until (lambda () (search "Revert \"Topic file\"" (first (subjects)))))))
        (false (probe-file (merge-pathnames "topic.txt" dir)))
        ;; reset: mixed to before the revert, then hard with a change, asked
        (put-file (merge-pathnames "a.txt" dir) (format nil "changed~%"))
        (let ((f (git-session dir "a.txt"
                              (list "X m" (list :until (asking "Reset to")) "H E A D ~ 1 RET"
                                    (list :until (lambda () (equal "Topic file" (first (subjects)))))
                                    "X H" (list :until (asking "Reset to (hard)")) "RET"
                                    (list :until (asking "Reset everything to" :details "not committed are lost"))
                                    "y e s RET"
                                    (list :until (lambda () (zerop (length (git-output dir "status" "--porcelain"))))))
                              :width 120 :height 30)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Reset to HEAD~1, the files as they were"))
          (true (probe-file (merge-pathnames "topic.txt" dir)))
          (is equal (format nil "ours~%") (alexandria:read-file-into-string (merge-pathnames "a.txt" dir))))))))

(define-test (git rebase-as-a-list-says)
  ;; R i shows git's own list of the commits after a revision; a line dropped
  ;; leaves its commit out, a reword line asks the new subject
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "a.txt" (format nil "one~%A~%") "Add A")
    (git-commit-file dir "b.txt" "b" "Add B")
    (git-commit-file dir "c.txt" "c" "Add C")
    (flet ((todo () (git-buffer-named "*git rebase:"))
           (set-word (subject word)
             ;; the first word of the list's line for SUBJECT becomes WORD
             (let* ((buffer (git-buffer-named "*git rebase:"))
                    (text (tuatara.buffer:buffer-string buffer))
                    (at (search subject text))
                    (start (1+ (or (position #\Newline text :end at :from-end t) -1)))
                    (end (position #\Space text :start start)))
               (tuatara.buffer:buffer-replace buffer start end word))))
      (let ((f (git-session dir "a.txt"
                            (list "~ R i" (list :until (asking "Rebase the commits after")) "F i r s t RET"
                                  (list :until #'todo)
                                  (lambda () (set-word "Add B" "drop") (set-word "Add C" "reword"))
                                  "C-c C-c" (list :until (asking "New subject of")) "C-a C-k C SPC a d d e d RET"
                                  (list :until (lambda () (equal "C added" (first (git-log-subjects dir))))))
                            :width 120 :height 30)))
        (true (tuatara.frontend.fake:fake-frame-showing f "# C-c C-c rebases as these lines say"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Rebased as the list said"))
        (is equal '("C added" "Add A" "First") (git-log-subjects dir))
        (false (probe-file (merge-pathnames "b.txt" dir)))
        (true (probe-file (merge-pathnames "c.txt" dir)))))))

(define-test (git rebase-leaves-no-directory)
  ;; the directories a rebase keeps its files in, while its commits are read and while git carries the list
  ;; out, are gone once the list is there, is given up, and is carried out
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "b.txt" "b" "Add B")
    (let ((made '()))
      (flet ((todo () (git-buffer-named "*git rebase:"))
             (gone () (notany #'probe-file made)))
        (sb-int:encapsulate 'tuatara.git::new-private-directory 'noted
                            (lambda (f &rest arguments)
                              (let ((directory (apply f arguments))) (push directory made) directory)))
        (unwind-protect
             (git-session dir "a.txt"
                          (list "~ R i" (list :until (asking "Rebase the commits after")) "F i r s t RET"
                                (list :until #'todo) (list :until #'gone)
                                "C-c C-k" (list :until #'gone)
                                "~ R i" (list :until (asking "Rebase the commits after")) "F i r s t RET"
                                (list :until #'todo)
                                "C-c C-c" (list :until (lambda () (and (not (todo)) (gone)))))
                          :width 120 :height 30)
          (sb-int:unencapsulate 'tuatara.git::new-private-directory 'noted))
        (true (<= 3 (length made)))
        (true (gone))))))

(define-test (git file-put-back-asked-short)
  ;; putting a file back asks for the revision in a short question, the file named beside it
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "changed~%"))
    (git-session dir "a.txt"
                 (list "C-x b a . t x t RET"
                       "M-x g i t - r e s e t - f i l e RET"
                       (list :until (asking "Put the file back" :details "a.txt"))
                       "C-g"))
    (is string= (format nil "changed~%") (alexandria:read-file-into-string (merge-pathnames "a.txt" dir)))
    (kill-buffers-visiting dir)))

(define-test (git renamed-file-followed)
  ;; a file renamed from git's file menu is followed by the buffer visiting it,
  ;; and the lists showing it are told, as they are of one deleted
  (with-test-directory (dir)
    (scratch-repository dir)
    (let* ((told '())
           (tuatara.defaults::*paths-changed-functions*
             (cons (lambda (paths) (setf told (append paths told))) tuatara.defaults::*paths-changed-functions*))
           (renamed (native-in dir "c.txt"))
           (visits nil))
      (flet ((visiting () (find-if (lambda (b) (equal (tuatara.buffer:buffer-file b) (tuatara.io:expand-path renamed)))
                                   tuatara.buffer:*buffers*)))
        (git-session dir "a.txt"
                     (list "C-x b a . t x t RET"
                           "M-x g i t - r e n a m e - f i l e RET" (list :until (asking "Rename to:"))
                           "C-a C-k c . t x t RET" (list :until (lambda () (member renamed told :test #'string=)))
                           (lambda () (setf visits (and (visiting) (tuatara.buffer:buffer-name (visiting)))))
                           "C-x b c . t x t RET"
                           "M-x g i t - d e l e t e - f i l e RET" (list :until (asking "Delete c.txt"))
                           "y e s RET" (list :until (lambda () (not (probe-file renamed))))
                           (list :until (lambda () (= 2 (count renamed told :test #'string=))))))
        (is equal "c.txt" visits)
        (is = 2 (count renamed told :test #'string=))))))

(define-test (git tags-and-remotes)
  :time-limit 900
  ;; t t tags, -a with a message; t d deletes; M a adds a remote, M r renames
  ;; it, M u gives it a new address, M d removes it; ext:: is never taken
  (with-test-directory (dir)
    (scratch-repository dir)
    (flet ((tags () (git-output dir "tag" "--list" "-n1"))
           (remotes () (git-output dir "remote" "-v")))
      (let ((f (git-session dir "a.txt"
                            (list "t t"
                                  (list :until (asking "Tag name:"))
                                  "v 1 RET"
                                  (list :until (asking "Tag v1 at"))
                                  "RET"
                                  (list :until (lambda () (search "v1" (tags))))
                                  "t - a t"
                                  (list :until (asking "Tag name:"))
                                  "v 2 RET"
                                  (list :until (asking "Tag v2 at"))
                                  "RET"
                                  (list :until (asking "Message of v2:")) "S e c o n d SPC r e l e a s e RET"
                                  (list :until (lambda () (search "Second release" (tags))))
                                  "~ t d"
                                  (list :until (asking "Delete tag:"))
                                  "v 1 RET"
                                  (list :until (asking "Delete the tag v1?"))
                                  "y e s RET"
                                  (list :until (lambda () (not (search "v1 " (tags)))))
                                  "M a"
                                  (list :until (asking "Remote name"))
                                  "RET"
                                  (list :until (asking "Address of origin:"))
                                  "e x t : : s h SPC - c SPC t o u c h SPC x RET" (list :wait 0.2)
                                  "M a"
                                  (list :until (asking "Remote name"))
                                  "RET"
                                  (list :until (asking "Address of origin:"))
                                  "/ t m p / o n e . g i t RET"
                                  (list :until (lambda () (search "/tmp/one.git" (remotes))))
                                  "M r"
                                  (list :until (asking "Rename remote"))
                                  "RET"
                                  (list :until (asking "Rename origin to:"))
                                  "u p RET"
                                  (list :until (lambda () (search "up	" (remotes))))
                                  "M u"
                                  (list :until (asking "Address of remote"))
                                  "RET"
                                  (list :until (asking "Address of up:"))
                                  "C-a C-k / t m p / t w o . g i t RET"
                                  (list :until (lambda () (search "/tmp/two.git" (remotes))))
                                  ;; a directory written from ~/ is made whole
                                  "M a"
                                  (list :until (asking "Remote name"))
                                  "h o m e RET"
                                  (list :until (asking "Address of home:"))
                                  "~ / x . g i t RET" (list :until (lambda () (search "x.git" (remotes))))
                                  "M d"
                                  (list :until (asking "Remove remote"))
                                  "u p RET"
                                  (list :until (asking "Remove the remote up"))
                                  "y e s RET"
                                  (list :until (lambda () (not (search "up	" (remotes))))))
                            :width 120 :height 30)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Not an address git is given: ext::sh -c touch x"))
        (let ((url (string-trim '(#\Newline) (git-output dir "remote" "get-url" "home"))))
          (true (char= #\/ (char url 0)))
          (true (uiop:string-suffix-p url "/x.git"))
          (is equal (truename (user-homedir-pathname)) (truename (tuatara.io:parent-path url))))
        (is equal '("v2")
          (remove "" (uiop:split-string (git-output dir "tag" "--list") :separator '(#\Newline)) :test #'string=))
        (is equal "tag" (string-trim '(#\Newline) (git-output dir "cat-file" "-t" "v2")))
        (false (probe-file (merge-pathnames "x" dir)))))))

(define-test (git bisect-menu)
  ;; B B begins with a bad and a good revision; B b and B g, said of each
  ;; commit tried, narrow it to the first bad commit, named; B r stops
  (with-test-directory (dir)
    (scratch-repository dir)
    (dolist (n '(2 3 4 5))
      (git-commit-file dir "a.txt" (format nil "~:[good~;bad~] ~d~%" (>= n 4) n) (format nil "Change ~d" n)))
    (flet ((bad-p () (search "bad" (alexandria:read-file-into-string (merge-pathnames "a.txt" dir))))
           (status-text () (tuatara.buffer:buffer-string (git-status-here)))
           (messages () (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))))
      (let ((f (git-session dir "a.txt"
                            (list "~ B B" (list :until (asking "Bad revision")) "RET"
                                  (list :until (asking "Good revision")) "F i r s t RET"
                                  (list :until (lambda () (search "Doing:    bisecting" (status-text)))))
                            :width 160 :height 30)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Doing:    bisecting (B g, B b and B s say good, bad, skip; B r stops it)")))
      (loop repeat 4
            until (search "is the first" (messages))
            do (git-session dir
                 "a.txt"
                 (list (if (bad-p) "B b" "B g")
                       (list :until (lambda () (search "Bisecting" (messages))))
                       (list :wait 0.4))))
      (true (search "is the first" (messages)))
      (true (search "first 'bad' commit: [" (git-output dir "bisect" "log")))
      (true (search "Change 4"
              (subseq (git-output dir "bisect" "log") (search "first 'bad' commit" (git-output dir "bisect" "log")))))
      (git-session dir "a.txt" (list "B r" (list :until (lambda () (not (search "Doing:" (status-text)))))))
      (true (search "bad 5" (alexandria:read-file-into-string (merge-pathnames "a.txt" dir)))))))

(define-test (git submodules-ignore-blame-file-menu)
  ;; o a adds a submodule, the status lists it; i t and i p ignore a file;
  ;; M-x git-blame lists who changed each line; the file menu stages the file
  (with-test-directory (dir)
    (let ((repo (merge-pathnames "repo/" dir))
          (sub (merge-pathnames "sub/" dir)))
      (ensure-directories-exist repo)
      (ensure-directories-exist sub)
      (scratch-repository repo)
      (scratch-repository sub)
      ;; a submodule from a directory, which git refuses by default: allowed by a
      ;; global settings file of the test's own, never yours
      (put-file (merge-pathnames "gitconfig" dir)
                (format nil "[protocol \"file\"]~%	allow = always~%[commit]~%	gpgsign = false~%"))
      (put-file (merge-pathnames "loose.log" repo) "x")
      (put-file (merge-pathnames "secret.txt" repo) "x")
      (let ((tuatara.defaults::*modal-editing* nil)
            (tuatara-user:*untrusted-directories* '())
            (global (sb-posix:getenv "GIT_CONFIG_GLOBAL")))
        (sb-posix:setenv "GIT_CONFIG_GLOBAL" (native-in dir "gitconfig") 1)
        (unwind-protect
             (flet ((status-text () (tuatara.buffer:buffer-string (git-status-here))))
               (let ((f (auto-save-session
                         (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in repo "a.txt")))
                               "C-x g" (list :until #'git-state-here)
                               "o a"
                               (list :until (asking "Address of the submodule:"))
                               (format nil "~a RET" (rimu-typed (namestring sub)))
                               (list :until (asking "Path of the submodule")) "C-a C-k l i b RET"
                               (list :until (lambda () (search "Submodules (1)" (status-text))))
                               "M-< C-s l o o s e RET i t" (list :until (asking "Ignore:")) "RET"
                               (list :until (lambda () (not (search "loose.log" (status-text)))))
                               "M-< C-s s e c r e t RET i p" (list :until (asking "Ignore:")) "RET"
                               (list :until (lambda () (not (search "secret.txt" (status-text)))))
                               "C-x b a . t x t RET M-x g i t - b l a m e RET"
                               (list :until (lambda () (git-buffer-named "*git blame: a.txt*")))
                               "C-x b a . t x t RET"
                               (lambda () (put-file (merge-pathnames "a.txt" repo) (format nil "one~%two~%")))
                               "M-x r e v e r t - b u f f e r RET" (list :wait 0.2)
                               "M-x g i t - f i l e - m e n u RET s"
                               (list :until
                                     (lambda () (search "a.txt" (git-output repo "diff" "--cached" "--name-only")))))
                         :width 120 :height 30)))
                 (true (tuatara.frontend.fake:fake-frame-showing f "as recorded"))
                 (true (search "/loose.log" (alexandria:read-file-into-string (merge-pathnames ".gitignore" repo))))
                 (true (search "/secret.txt"
                               (alexandria:read-file-into-string (merge-pathnames ".git/info/exclude" repo))))
                 (true (search "Commit   Author"
                               (tuatara.buffer:buffer-string (git-buffer-named "*git blame: a.txt*"))))
                 (true (search "one" (tuatara.buffer:buffer-string (git-buffer-named "*git blame: a.txt*"))))
                 (true (tuatara.frontend.fake:fake-frame-showing f "Staged a.txt"))
                 (true (probe-file (merge-pathnames "lib/a.txt" repo)))))
          (if global (sb-posix:setenv "GIT_CONFIG_GLOBAL" global 1) (sb-posix:unsetenv "GIT_CONFIG_GLOBAL")))))))

(define-test (git patches-notes-sparse-refs-run)
  ;; W c writes commits as patches; w w takes one in on another branch; W s
  ;; saves the changes as a patch, W a applies it; T T notes a commit; > s
  ;; checks out one directory, > d all again; y lists the branches and tags; !
  ;; runs a git command; W b writes a bundle, W v checks it
  (with-test-directory (dir)
    (let ((repo (merge-pathnames "repo/" dir)))
      (ensure-directories-exist repo)
      (scratch-repository repo)
      (git-output repo "tag" "v1")
      (git-output repo "checkout" "-q" "-b" "work")
      (ensure-directories-exist (merge-pathnames "docs/" repo))
      (git-commit-file repo "docs/guide.txt" "guide" "Add the guide")
      (git-output repo "checkout" "-q" "main")
      (put-file (merge-pathnames "a.txt" repo) (format nil "one~%two~%"))
      (flet ((messages () (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))))
        (let ((tuatara.defaults::*modal-editing* nil)
              (tuatara-user:*untrusted-directories* '())
              (tuatara-user:*git-menus* :full))
          (let ((f (auto-save-session
                    (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in repo "a.txt")))
                          "C-x g" (list :until #'git-state-here)
                          ;; the changes saved as a patch, reversed, then applied again
                          "W s"
                          (list :until (asking "Save the changes as:"))
                          (format nil "C-a C-k ~a RET" (rimu-typed (native-in dir "changes.patch")))
                          (list :until (lambda () (probe-file (merge-pathnames "changes.patch" dir))))
                          (lambda () (git-output repo "checkout" "--" "a.txt"))
                          "W a"
                          (list :until (asking "Apply patch:"))
                          (format nil "C-a C-k ~a RET" (rimu-typed (native-in dir "changes.patch")))
                          (list :until
                                ;; git takes the file away before it writes it again
                                (lambda ()
                                  (search "two" (or (ignore-errors (file-text (merge-pathnames "a.txt" repo))) ""))))
                          (lambda () (git-output repo "checkout" "--" "a.txt")))
                    :width 120 :height 30)))
            (declare (ignore f)))
          ;; work's commit, as a patch, taken in on main; then written out again
          (git-output repo "format-patch" "-q" "-o" (native-in dir "out2/") "main..work")
          (let* ((patch (namestring (first (directory (merge-pathnames "out2/*.patch" dir)))))
                 (f (auto-save-session
                     (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in repo "a.txt")))
                           "C-x g" (list :until #'git-state-here)
                           "w w"
                           (list :until (asking "Take in patch:"))
                           (format nil "C-a C-k ~a RET" (rimu-typed patch))
                           (list :until (lambda () (equal "Add the guide" (first (git-log-subjects repo)))))
                           "W c" (list :until (asking "Commits after")) "v 1 RET"
                           (list :until (asking "Write the patches in:"))
                           (format nil "C-a C-k ~a RET" (rimu-typed (native-in dir "out/")))
                           (list :until (lambda () (directory (merge-pathnames "out/*.patch" dir))))
                           "T T"
                           (list :until (asking "Note on"))
                           "RET"
                           (list :until (lambda () (git-buffer-named "*git note:")))
                           "R e v i e w e d C-c C-c"
                           (list :until (lambda () (search "Reviewed" (git-output repo "notes" "show" "HEAD"))))
                           "> s" (list :until (asking "Check out only the directories:")) "d o c s RET"
                           (list :until (lambda () (search "true" (git-output repo "config" "core.sparseCheckout"))))
                           "> d"
                           (list :until
                                 (lambda () (not (search "true" (git-output repo "config" "core.sparseCheckout")))))
                           "y" (list :until (lambda () (git-buffer-named "*git refs:")))
                           "C-x 1 C-x g" (list :wait 0.2)
                           "!"
                           (list :until (asking "Run git:"))
                           "r e v - p a r s e SPC - - a b b r e v - r e f SPC H E A D RET"
                           (list :until (lambda () (git-buffer-named "*git output*")))
                           "C-x 1 C-x g" (list :wait 0.2)
                           "W b"
                           (list :until (asking "Write the bundle as:"))
                           (format nil "C-a C-k ~a RET" (rimu-typed (native-in dir "all.bundle")))
                           (list :until (lambda () (probe-file (merge-pathnames "all.bundle" dir))))
                           "W v"
                           (list :until (asking "Check bundle:"))
                           (format nil "C-a C-k ~a RET" (rimu-typed (native-in dir "all.bundle")))
                           (list :until (lambda () (search "is good" (messages))))
                           "O s" (list :until (asking "Subtree directory to split:")) "d o c s RET"
                           (list :until (lambda () (or (search "docs split off" (messages))
                                                       (search "not a git command" (messages))))))
                     :width 120 :height 30)))
            (true (probe-file (merge-pathnames "docs/guide.txt" repo)))
            (let ((refs (tuatara.buffer:buffer-string (git-buffer-named "*git refs:"))))
              (true (search "Branches (2)" refs))
              (true (search "* main" refs))
              (true (search "Tags (1)" refs))
              (true (search "v1" refs)))
            (is equal (format nil "main~%") (tuatara.buffer:buffer-string (git-buffer-named "*git output*")))
            (true (search "all.bundle is good" (messages)))
            (true (search "Wrote 1 patch in" (messages)))
            ;; the commit the split ends at; a git without subtree says so, in git's words
            (if (probe-file (concatenate 'string (string-trim '(#\Newline) (git-output repo "--exec-path"))
                                         "/git-subtree"))
                (true (search (format nil "docs split off, ending at ~a"
                                      (string-trim '(#\Newline) (git-output repo "subtree" "split" "--prefix=docs")))
                              (messages)))
                (true (tuatara.frontend.fake:fake-frame-showing f "subtree")))))))))

(define-test (git many-changes-shown-in-part)
  ;; a file changed in many lines shows the first *git-diff-lines* of them and
  ;; a line saying how many more; TAB there shows more
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "~{line ~d~%~}" (loop for i from 1 to 25 collect i)))
    (let ((tuatara-user:*git-diff-lines* 10))
      (flet ((status-text () (tuatara.buffer:buffer-string (git-status-here))))
        (let ((f (git-session dir "a.txt"
                              (list "M-< n n TAB" (list :until (lambda () (search "more line" (status-text))))
                                    (lambda () (setf (getf (symbol-plist 'many-changes) :first) (status-text)))
                                    "M-< C-s m o r e SPC l i n e RET TAB"
                                    (list :until (lambda () (search "+line 18" (status-text))))))))
          (declare (ignore f))
          (let ((first (getf (symbol-plist 'many-changes) :first)))
            (true (search "... 17 more lines of changes: TAB here shows 10 more" first))
            (false (search "+line 10" first)))
          (true (search "+line 18" (status-text)))
          (true (search "... 7 more lines of changes: TAB here shows 7 more" (status-text))))))))

(define-test (git untracked-directory-one-line)
  ;; a directory none of whose files git tracks is one line of Untracked files,
  ;; however many it holds; l lists the directory, s stages every file in it
  (with-test-directory (dir)
    (scratch-repository dir)
    (ensure-directories-exist (merge-pathnames "big/deep/" dir))
    (dotimes (i 50) (put-file (merge-pathnames (format nil "big/f~d.txt" i) dir) "x"))
    (put-file (merge-pathnames "big/deep/g.txt" dir) "x")
    (flet ((status-text () (tuatara.buffer:buffer-string (git-status-here)))
           (rimu () (find-if #'tuatara.defaults::rimu-list-p tuatara.buffer:*buffers*))
           (staged () (tuatara.git::git-state-staged (git-state-here))))
      (git-session dir "a.txt"
                   (list (lambda () (setf (getf (symbol-plist 'untracked-directory) :first) (status-text)))
                         "M-< C-s b i g RET l" (list :until #'rimu)
                         (lambda ()
                           (setf (getf (symbol-plist 'untracked-directory) :listed)
                                 (tuatara.defaults::rimu-list-directory (rimu))))
                         "C-x g" (list :until (lambda () (eq (tuatara.command:current-buffer) (git-status-here))))
                         "M-< C-s b i g RET s" (list :until (lambda () (= 51 (length (staged)))))))
      (let ((first (getf (symbol-plist 'untracked-directory) :first)))
        (true (search "Untracked files (1)" first))
        (true (search "untracked  big/" first))
        (false (search "f1.txt" first)))
      (true (uiop:string-suffix-p (getf (symbol-plist (quote untracked-directory)) :listed) "big/")
            "listed ~s; messages ~a"
            (getf (symbol-plist (quote untracked-directory)) :listed)
            (messages-text))
      (is = 51 (length (staged))))))

(define-test (git many-files-listed-in-part)
  ;; a section of more files than *git-section-lines* lists that many and a
  ;; line saying how many more; TAB there lists more
  (with-test-directory (dir)
    (scratch-repository dir)
    (dotimes (i 25) (put-file (merge-pathnames (format nil "f~2,'0d.txt" i) dir) "x"))
    (let ((tuatara-user:*git-section-lines* 10))
      (flet ((status-text () (tuatara.buffer:buffer-string (git-status-here))))
        (git-session dir "a.txt"
                     (list (lambda () (setf (getf (symbol-plist 'many-files) :first) (status-text)))
                           "M-< C-s m o r e SPC f i l e RET TAB"
                           (list :until (lambda () (search "f19.txt" (status-text))))))
        (let ((first (getf (symbol-plist 'many-files) :first)))
          (true (search "Untracked files (25)" first))
          (true (search "f09.txt" first))
          (false (search "f10.txt" first))
          (true (search "... 15 more files: TAB here shows 10 more" first)))
        (false (search "f20.txt" (status-text)))
        (true (search "... 5 more files: TAB here shows 5 more" (status-text)))))))

(define-test (git staged-kinds-coloured)
  ;; staged files are coloured as staged, but for a deletion
  (is eq :git-status-deleted (tuatara.git::git-staged-face "deleted"))
  (dolist (kind '("new file" "renamed" "modified"))
    (is eq :git-status-staged (tuatara.git::git-staged-face kind))))

(define-test (git status-follows-git-elsewhere)
  ;; git run from elsewhere (a terminal) changes the repository: the status
  ;; shown reads it again by itself
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((tuatara-user:*git-watch-seconds* 0.2))
      (flet ((status-text () (tuatara.buffer:buffer-string (git-status-here))))
        (git-session dir "a.txt"
                     (list (list :until
                                 (lambda () (tuatara.buffer:buffer-local (git-status-here) 'tuatara.git::git-stamps-read)))
                           (lambda () (git-commit-file dir "b.txt" "b" "Made in a terminal"))
                           (list :until (lambda () (search "Made in a terminal" (status-text))))))
        (true (search "Made in a terminal" (status-text)))))))

(define-test (git status-with-an-upstream-read-once)
  ;; a status opened on a branch with an upstream is read once, not again at the first look for its upstream
  (with-test-directory (dir)
    (with-test-directory (remote)
      (scratch-repository dir)
      (git-output remote "init" "--bare" "-q")
      (git-output dir "remote" "add" "origin" (namestring remote))
      (git-output dir "push" "-q" "-u" "origin" "main")
      (let ((tuatara-user:*git-watch-seconds* 0.2) (reads 0))
        (sb-int:encapsulate 'tuatara.git::git-read-state 'counted
                            (lambda (function &rest arguments) (incf reads) (apply function arguments)))
        (unwind-protect
             (git-session dir "a.txt"
                          (list (list :until (lambda () (tuatara.buffer:buffer-local (git-status-here)
                                                                                      'tuatara.git::git-stamps-read)))
                                (list :wait 1)))
          (sb-int:unencapsulate 'tuatara.git::git-read-state 'counted))
        (is = 1 reads)))))

(define-test (git status-read-again-a-while-after-it-was-read)
  ;; a repository that takes longer to read than the least time between two readings, changed meanwhile: that time
  ;; counts from the end of a reading, so the readings do not follow each other without a pause
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((tuatara-user:*git-watch-seconds* 0.7) (began '()) (ended '()) (count 0))
      (sb-int:encapsulate 'tuatara.git::git-read-state 'timed
                          (lambda (function &rest arguments)
                            (push (get-internal-real-time) began)
                            (when (<= (incf count) 3)
                              (git-output dir "commit" "-q" "--allow-empty" "-m" (format nil "Made ~d" count)))
                            (sleep 1)
                            (multiple-value-prog1 (apply function arguments)
                              (push (get-internal-real-time) ended))))
      (unwind-protect (git-session dir "a.txt" (list (list :until (lambda () (>= (length ended) 3)))))
        (sb-int:unencapsulate 'tuatara.git::git-read-state 'timed))
      (loop for start in (rest (reverse began))
            for end in (reverse ended)
            do (let ((seconds (/ (- start end) internal-time-units-per-second)))
                 (true (>= seconds 65/100) "~,2f s between two readings" seconds))))))

(define-test (git status-follows-a-local-upstream)
  ;; a branch following one of its own repository's is told of a commit to that branch made elsewhere
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "checkout" "-q" "-b" "topic")
    (git-output dir "branch" "-q" "--set-upstream-to=main")
    (let ((job (tuatara.defaults::%make-hash-job :what "git"))
          (tuatara-user:*git-watch-seconds* 0.2))
      (is equal "refs/heads/main"
          (tuatara.git::git-upstream-reference job (namestring dir) (namestring (merge-pathnames ".git/" dir))))
      (git-session dir "a.txt"
                   (list (list :until (lambda () (tuatara.buffer:buffer-local (git-status-here)
                                                                                'tuatara.git::git-stamps-read)))
                         (lambda ()
                           ;; a commit made on main, topic left checked out, as from a terminal
                           (let ((commit (string-trim '(#\Newline)
                                                      (git-output dir "commit-tree" "-p" "main" "-m" "Elsewhere"
                                                                  "main^{tree}"))))
                             (git-output dir "update-ref" "refs/heads/main" commit)))
                         (list :until (lambda () (eql 1 (tuatara.git::git-state-behind (git-state-here)))))))
      (is eql 1 (tuatara.git::git-state-behind (git-state-here))))))

(define-test (git status-at-rest-asks-no-wakes)
  ;; a status shown, its repository unchanged, asks the editor to wake for
  ;; nothing: the directories of git's own files are watched on disk instead
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((tick :unset) (watched '()))
      (git-session dir "a.txt"
                   (list (list :until
                               (lambda () (tuatara.buffer:buffer-local (git-status-here) 'tuatara.git::git-stamps-read)))
                         (list :wait 0.3)
                         (lambda ()
                           (setf tick (tuatara.git::git-watch-tick tuatara.command:*editor*)
                                 watched (tuatara.git::git-watched-directories)))))
      (false tick)
      (true (find-if (lambda (directory) (uiop:string-suffix-p directory "/.git/")) watched)))))

(define-test (git status-being-read-waits-for-its-end)
  ;; a status changed on disk while it is being read is looked at again when the reading ends, which wakes the
  ;; editor, not once a second with a redisplay each time
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((tick :unset))
      (git-session dir "a.txt"
                   (list (list :until
                               (lambda () (tuatara.buffer:buffer-local (git-status-here) 'tuatara.git::git-stamps-read)))
                         (lambda ()
                           (let ((status (git-status-here)))
                             (setf (tuatara.buffer:buffer-local status 'tuatara.git::git-disk-changed) t
                                   (tuatara.buffer:buffer-local status 'tuatara.git::git-reading) t)
                             (unwind-protect (setf tick (tuatara.git::git-watch-tick tuatara.command:*editor*))
                               (setf (tuatara.buffer:buffer-local status 'tuatara.git::git-reading) nil))))))
      (is eq :waiting tick))))

(define-test (git status-changed-while-read-looked-at-at-once)
  ;; a status changed on disk while it is being read is looked at as the reading ends, not at the next of the
  ;; editor's slow wakes, thirty seconds later: the tick that takes the reading in wakes the editor
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((woken nil))
      (git-session dir "a.txt"
                   (list (list :until
                               (lambda ()
                                 (tuatara.buffer:buffer-local (git-status-here) 'tuatara.git::git-stamps-read)))
                         (list :wait 0.3)
                         (lambda ()
                           (let* ((status (git-status-here)) (editor tuatara.command:*editor*)
                                  (wake (tuatara.frontend.fake::fake-wake (tuatara.command:editor-frontend editor))))
                             (tuatara.git::git-refresh-status status)
                             (setf (tuatara.buffer:buffer-local status 'tuatara.git::git-disk-changed) t)
                             (wait-until (lambda () (notany #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*)) 20)
                             ;; the wakes until now are the job's own
                             (loop while (sb-thread:try-semaphore wake))
                             (tuatara.command:run-tick-functions editor)
                             (setf woken (sb-thread:try-semaphore wake))))))
      (true woken))))

(define-test (git shown-text-closes-with-q)
  ;; a commit shown in a buffer of its own is read in SUPPORT state, and closes
  ;; with q
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((tuatara.defaults::*modal-editing* t)
          (tuatara-user:*untrusted-directories* '()))
      (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "a.txt")))
                               "C-x g" (list :until #'git-state-here)
                               "d c" (list :until (asking "Show commit")) "RET"
                               (list :until (lambda () (git-buffer-named "*git commit ")))
                               (list :wait 0.2)
                               (lambda () (setf (getf (symbol-plist 'shown-text) :class)
                                                (tuatara.defaults::buffer-modal-class (git-buffer-named "*git commit "))))
                               "q" (list :wait 0.2)
                               (lambda () (setf (getf (symbol-plist 'shown-text) :after)
                                                (tuatara.buffer:buffer-name (tuatara.command:current-buffer)))))
                         :width 100 :height 24)
      (is eq :support (getf (symbol-plist 'shown-text) :class))
      (false (uiop:string-prefix-p "*git commit " (getf (symbol-plist 'shown-text) :after))))))

(define-test (git ignored-files-folded)
  ;; the files git ignores are under Ignored files, folded: TAB on the heading
  ;; lists them (a directory ignored whole as one line) and folds them again; s
  ;; stages none of them
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames ".gitignore" dir) (format nil "*.log~%build/~%"))
    (git-output dir "add" ".gitignore")
    (git-output dir "commit" "-q" "-m" "Ignore")
    (put-file (merge-pathnames "debug.log" dir) "x")
    (ensure-directories-exist (merge-pathnames "build/deep/" dir))
    (put-file (merge-pathnames "build/deep/out.o" dir) "x")
    (flet ((status-text () (tuatara.buffer:buffer-string (git-status-here))))
      (let ((f (git-session dir "a.txt"
                            (list (list :until (lambda () (search "▸ Ignored files" (status-text))))
                                  (lambda () (setf (getf (symbol-plist 'ignored-folded) :folded) (status-text)))
                                  "M-< C-s I g n o r e d SPC f RET TAB"
                                  (list :until (lambda () (search "build/" (status-text))))
                                  (lambda () (setf (getf (symbol-plist 'ignored-folded) :open) (status-text)))
                                  "C-s d e b u g RET s" (list :wait 0.2)
                                  "TAB" (list :until (lambda () (not (search "debug.log" (status-text)))))))))
        (let ((folded (getf (symbol-plist 'ignored-folded) :folded))
              (open (getf (symbol-plist 'ignored-folded) :open)))
          (true (< (search "Recent commits" folded) (search "▸ Ignored files" folded)))
          (true (search "▾ Ignored files (2)" open))
          (false (search "debug.log" folded))
          (true (search "ignored    build/" open))
          (true (search "ignored    debug.log" open))
          (false (search "out.o" open)))
        (true (tuatara.frontend.fake:fake-frame-showing f "Ignored by git: it stages none of these"))
        (is equal "" (git-output dir "diff" "--cached" "--name-only"))))))

(define-test (git sections-headed-and-folded-as-every-list)
  ;; the status and the list of references head their sections as every list
  ;; in sections does, ▾ Title (N), and fold them alike: TAB or RET on a
  ;; heading, S-TAB all of them
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "b.txt" dir) "new")
    (let ((seen '()))
      (flet ((status-text () (tuatara.buffer:buffer-string (git-status-here)))
             (refs-text ()
               (let ((refs (git-buffer-named "*git refs: "))) (if refs (tuatara.buffer:buffer-string refs) "")))
             (keep (name text) (lambda () (push (cons name (funcall text)) seen))))
        (git-session dir "a.txt"
                     (list (list :until (lambda () (search "▾ Recent commits (1)" (status-text))))
                           (keep :open #'status-text)
                           "M-< C-s R e c e n t RET TAB"
                       (list :until (lambda () (search "▸ Recent commits (1)" (status-text))))
                           (keep :recent-folded #'status-text)
                           "S-TAB" (list :until (lambda () (search "▸ Untracked files (1)" (status-text))))
                           (keep :all-folded #'status-text)
                           "S-TAB" (list :until (lambda () (search "▾ Untracked files (1)" (status-text))))
                           (keep :all-open #'status-text)
                           (keep :folds (lambda () (tuatara.defaults::list-folded (git-status-here))))
                           "y" (list :until (lambda () (search "▾ Branches (1)" (refs-text))))
                           "TAB" (list :until (lambda () (search "▸ Branches (1)" (refs-text))))
                           (keep :refs-folded #'refs-text)
                           "RET" (list :until (lambda () (search "* main" (refs-text))))
                           (keep :refs-open #'refs-text))))
      (flet ((text (name) (cdr (assoc name seen))))
        (true (search "▾ Untracked files (1)" (text :open)))
        (true (search "First" (text :open) :start2 (search "▾ Recent commits" (text :open))))
        (false (search "First" (text :recent-folded) :start2 (search "▸ Recent commits" (text :recent-folded))))
        (true (search "b.txt" (text :recent-folded)))
        (false (search "b.txt" (text :all-folded)))
        (true (search "▸ Recent commits (1)" (text :all-folded)))
        (true (search "b.txt" (text :all-open)))
        (true (search "▾ Recent commits (1)" (text :all-open)))
        ;; the files ignored, none here, stay folded for when there are some
        (is equal '(:ignored) (text :folds))
        (false (search "main" (text :refs-folded)))
        (true (search "▾ Branches (1)" (text :refs-open)))))))

(define-test (git message-given-up-alone)
  ;; giving up a commit's message or a rebase's list kills only a buffer made for that, never a status or a log
  (let ((status (tuatara.buffer:make-buffer "*git status: given up*")))
    (unwind-protect
         (progn
           (setf (tuatara.buffer:buffer-local status :git-top) "/nowhere/")
           (tuatara.command:with-buffer-current (status)
             (tuatara.git::git-commit-cancel)
             (tuatara.git::git-rebase-todo-cancel))
           (true (tuatara.buffer:live-buffer-p status)))
      (when (tuatara.buffer:live-buffer-p status) (tuatara.buffer:kill-buffer status)))))

(define-test (git commands-only-where-they-work)
  ;; the commands of a status, a log, a blame, a list of references, a commit's
  ;; message and a rebase's list run there alone, and M-x offers them nowhere else
  (loop for (mode . commands) in '((tuatara.git::git-status-mode tuatara.git::git-stage tuatara.git::git-unstage
                                    tuatara.git::git-reverse tuatara.git::git-toggle-diff tuatara.git::git-next-section
                                    tuatara.git::git-previous-section
                                    tuatara.git::git-visit
                                    tuatara.git::git-toggle-full-menus)
                                   (tuatara.git::git-refs-mode tuatara.git::list-toggle-fold)
                                   (tuatara.defaults::git-commit-mode
                                    tuatara.git::git-commit-finish
                                    tuatara.git::git-commit-cancel)
                                   (tuatara.defaults::git-rebase-mode
                                    tuatara.git::git-rebase-todo-finish
                                    tuatara.git::git-rebase-todo-cancel))
        do (dolist (command commands)
             (true (assoc mode (gethash command tuatara.defaults::*mode-commands*)) "~a only in ~a" command mode)))
  ;; RET in a log, a blame and a list of references opens the line's entry: no command of their own copies it
  (dolist (name '("GIT-LOG-SHOW" "GIT-BLAME-SHOW" "GIT-REFS-LOG"))
    (false (fboundp (find-symbol name :tuatara.git)) "~a" name))
  (let ((refusal nil) (offered :unset))
    (auto-save-session (list (lambda ()
                               (setf refusal (tuatara.defaults::mode-command-refusal 'tuatara.git::git-stage)
                                     offered (find 'tuatara.git::git-stage (tuatara.defaults::command-candidates)
                                                   :key #'tuatara.command:candidate-result)))))
    (true (search "works in a repository's status" refusal))
    (false offered)))

(define-test (git git-run-safety)
  ;; git stash runs git again on :/, which --literal-pathspecs would spoil: it
  ;; is run without it, and -u takes the files not tracked away; the paths
  ;; given to other commands stay literal
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "loose.txt" dir) "loose")
    (true (nth-value 1 (tuatara.git:run-git (tuatara.io:native dir) (list "stash" "push" "-u" "-m" "Parked"))))
    (false (probe-file (merge-pathnames "loose.txt" dir)))
    (true (search "Parked" (git-output dir "stash" "list")))
    (true (nth-value 1 (tuatara.git:run-git (tuatara.io:native dir) (list "stash" "pop"))))
    (true (probe-file (merge-pathnames "loose.txt" dir)))
    (is equal '("--no-lazy-fetch" "-c" "core.fsmonitor=false" "-c" "log.showSignature=false" "-c" "core.pager=cat")
        (tuatara.git::git-safety '("stash" "push")))
    (true (member "--literal-pathspecs" (tuatara.git::git-safety '("add" "--" "*")) :test #'string=))
    ;; more than the limit: nothing given, and said too large
    (multiple-value-bind (octets ok too-large) (tuatara.git:run-git (tuatara.io:native dir) (list "log") :limit 10)
      (false octets) (false ok) (true too-large))))

(define-test (git lines-after-no-newline-staged)
  ;; lines added after a last line with no newline, staged alone: the line
  ;; before them gains its newline, never joined to them
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "nonl.txt" (format nil "l1~%l2~%l3") "No newline")
    (put-file (merge-pathnames "nonl.txt" dir) (format nil "l1~%l2~%l3~%l4~%l5"))
    (let* ((diff (tuatara.git::git-parse-diff (git-output dir "diff" "--no-color" "--" "nonl.txt")))
           (hunk (second diff))
           (l4 (position "+l4" hunk :test #'string=))
           (patch (tuatara.git::git-patch (first diff) (list (tuatara.git::git-hunk-patch hunk :lines (list l4))))))
      (uiop:run-program (list "git" "-C" (namestring dir) "apply" "--cached" "--whitespace=nowarn")
                        :input (make-string-input-stream patch))
      (is equal (format nil "l1~%l2~%l3~%l4~%") (git-output dir "show" ":nonl.txt"))
      ;; and unstaged again, applied backwards from what is staged
      (let* ((staged (tuatara.git::git-parse-diff (git-output dir "diff" "--cached" "--no-color" "--" "nonl.txt")))
             (hunk (second staged))
             (patch (tuatara.git::git-patch (first staged)
                                                 (list (tuatara.git::git-hunk-patch
                                                        hunk :lines (list (position "+l4" hunk :test #'string=))
                                                        :reverse t))
                                                 :reverse t)))
        (uiop:run-program (list "git" "-C" (namestring dir) "apply" "--cached" "--reverse" "--whitespace=nowarn")
                          :input (make-string-input-stream patch))
        (is equal (format nil "l1~%l2~%l3~%") (git-output dir "show" ":nonl.txt"))))))

(define-test (git rebase-list-subjects)
  ;; git writes its list as pick HASH # SUBJECT, an empty commit's ending # empty
  (is equal '("abc1234" "Real subject")
      (multiple-value-list (tuatara.git::git-reword-line-p "reword abc1234 # Real subject")))
  (is equal '("abc1234" "Multi subject")
      (multiple-value-list (tuatara.git::git-reword-line-p "r abc1234 # Multi subject # empty")))
  (is equal '("abc1234" "Plain one")
      (multiple-value-list (tuatara.git::git-reword-line-p "reword abc1234 Plain one")))
  (false (tuatara.git::git-reword-line-p "pick abc1234 # Real subject"))
  ;; a hash git would read as an option is no reword: never handed to git log
  (false (tuatara.git::git-reword-line-p "reword --output=/tmp/x s")))

(define-test (git staged-rename-both-names)
  ;; a rename staged shows both names; u unstages it whole and x undoes it,
  ;; the old name back as committed, the new one gone
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "b.txt" (format nil "bee~%") "Bee")
    (git-output dir "mv" "a.txt" "a moved.txt")
    (git-output dir "mv" "b.txt" "b moved.txt")
    (let ((f (git-session dir "a moved.txt"
                          (list (list :until
                                      (lambda ()
                                        (search "a.txt -> a moved.txt"
                                                (tuatara.buffer:buffer-string (git-status-here)))))
                                "M-< C-s b SPC m o v e d RET u"
                                (list :until
                                      (lambda () (search "?? \"b moved.txt\"" (git-output dir "status" "--short"))))
                                "M-< C-s a SPC m o v e d RET x"
                                (list :until (asking "Reverse the changes of" :details "It cannot be undone"))
                                "y e s RET"
                                (list :until (lambda () (probe-file (merge-pathnames "a.txt" dir))))
                                (list :wait 0.3))
                          :width 140)))
      (true (tuatara.frontend.fake:fake-frame-showing f "renamed    a.txt -> a moved.txt"))
      (is equal "" (git-output dir "diff" "--cached" "--name-only" "--" "b.txt" "b moved.txt"))
      (is equal (format nil "one~%") (alexandria:read-file-into-string (merge-pathnames "a.txt" dir)))
      (false (probe-file (merge-pathnames "a moved.txt" dir))))))

(define-test (git ignore-patterns-escaped)
  ;; a name holding what a pattern reads otherwise is written as itself, and a
  ;; line there already is not added again
  (is equal "a\\[1\\].txt" (tuatara.git::git-ignore-escaped "a[1].txt"))
  (is equal "back\\\\slash" (tuatara.git::git-ignore-escaped "back\\slash"))
  (is equal "star\\*\\?" (tuatara.git::git-ignore-escaped "star*?"))
  (is equal "trail\\ \\ " (tuatara.git::git-ignore-escaped "trail  "))
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((file (native-in dir ".gitignore")))
      (tuatara.git::git-write-ignore-pattern file "/a\\[1\\].txt")
      (tuatara.git::git-write-ignore-pattern file "/a\\[1\\].txt")
      (is equal (format nil "/a\\[1\\].txt~%") (alexandria:read-file-into-string file))
      (put-file (sb-ext:parse-native-namestring (native-in dir "a[1].txt")) "x")
      (put-file (merge-pathnames "a1.txt" dir) "x")
      (is equal (format nil "?? .gitignore~%?? a1.txt~%") (git-output dir "status" "--short"))
      ;; git's own exclude file, its directory not there yet: both made
      (uiop:delete-directory-tree (merge-pathnames ".git/info/" dir) :validate t :if-does-not-exist :ignore)
      (tuatara.git::git-write-ignore-pattern (native-in dir ".git/info/exclude") "/x")
      (is equal (format nil "/x~%") (alexandria:read-file-into-string (merge-pathnames ".git/info/exclude" dir)))
      ;; a name holding \\ and * offered from its directory as written, not as a Lisp pathname reads it
      (sb-int:encapsulate 'tuatara.git::git-file-here 'ignore-test (lambda (f top)
                                                                     (declare (ignore f top))
                                                                     "sub/a*\\b.txt"))
      (unwind-protect
           (is equal "/a\\*\\\\b.txt"
               (tuatara.git::git-ignore-pattern (tuatara.io:native dir)
                                                (concatenate 'string (tuatara.io:native dir) "sub/")))
        (sb-int:unencapsulate 'tuatara.git::git-file-here 'ignore-test)))))

(define-test (git ignore-file-made-a-link-meanwhile)
  ;; a file of patterns swapped for a link once it was found a file of its own is not read through the link
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((file (native-in dir ".gitignore")))
      (put-file (merge-pathnames "elsewhere.txt" dir) "private words")
      (sb-posix:symlink (native-in dir "elsewhere.txt") file)
      (sb-int:encapsulate 'tuatara.io:path-kind 'swapped (lambda (f path &rest keys)
                                                          (if (equal path file) :regular (apply f path keys))))
      (unwind-protect (ignore-errors (tuatara.git::git-write-ignore-pattern file "/x"))
        (sb-int:unencapsulate 'tuatara.io:path-kind 'swapped))
      ;; the link is left, not made a file holding what it named
      (false (eq :regular (tuatara.io:path-kind file :follow nil)))
      (is string= "private words" (tuatara.io:file-text (native-in dir "elsewhere.txt"))))))

(define-test (git output-paths-of-clone-and-submodule)
  ;; clone and submodule add with no directory given write where git runs, which is checked as such
  (flet ((paths (&rest words) (tuatara.git::git-output-paths words)))
    (is equal '(".") (paths "clone" "https://example.invalid/a.git"))
    (is equal '("b") (paths "clone" "https://example.invalid/a.git" "b"))
    (is equal '(".") (paths "submodule" "add" "https://example.invalid/a.git"))
    (is equal '("lib") (paths "submodule" "add" "https://example.invalid/a.git" "lib"))))

(define-test (git conflict-staged-whole)
  ;; a hunk of a file in conflict is not made a patch: said plainly that the
  ;; file is staged whole once put right
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "checkout" "-q" "-b" "side")
    (git-commit-file dir "a.txt" (format nil "side~%") "Side")
    (git-output dir "checkout" "-q" "main")
    (git-commit-file dir "a.txt" (format nil "mainline~%") "Main")
    (git-output dir "merge" "-q" "side")
    (let ((f (git-session dir "a.txt"
                          (list "M-< C-s b o t h SPC c h RET TAB"
                                (list :until
                                      (lambda () (search "@@@" (tuatara.buffer:buffer-string (git-status-here)))))
                                "C-s @ @ @ RET s" (list :wait 0.3))
                          :width 140)))
      (true (tuatara.frontend.fake:fake-frame-showing
             f "a.txt is in conflict: put it right, then s on its line stages it whole"))
      (false (tuatara.frontend.fake:fake-frame-showing f "git apply")))))

(define-test (git conflict-visited-as-on-disk)
  ;; a file open already into which a merge wrote its conflicts: RET on it in
  ;; the status shows it as it is on disk now
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "checkout" "-q" "-b" "side")
    (git-commit-file dir "a.txt" (format nil "side~%") "Side")
    (git-output dir "checkout" "-q" "main")
    (git-commit-file dir "a.txt" (format nil "mainline~%") "Main")
    (let ((merged nil))
      (git-session dir "a.txt"
                   (list (list :until (lambda () (or merged (progn (git-output dir "merge" "-q" "side")
                                                                   (setf merged t)))))
                         "C-x g"
                         (list :until (lambda () (tuatara.git::git-state-unmerged (git-state-here))))
                         "M-< C-s b o t h SPC c h RET RET"
                         (list :until (lambda () (search "<<<<<<<" (tuatara.buffer:buffer-string
                                                                   (tuatara.command:current-buffer)))))))
      (true merged))
    (kill-buffers-visiting dir)))

(define-test (git buffers-stand-at-the-top)
  ;; a git buffer stands in its repository's top: files are asked for from there
  (with-test-directory (dir)
    (let* ((top (native-in dir "repo/"))
           (status (tuatara.git::git-status-buffer top)))
      (unwind-protect (is equal top (tuatara.command:buffer-directory status))
        (tuatara.buffer:kill-buffer status)))))

(define-test (git no-commit-yet-diff)
  ;; d d in a repository with no commit yet shows the changes, against nothing
  (with-test-directory (dir)
    (git-output dir "init" "-q" "-b" "main")
    (trust-test-repository dir)
    (put-file (merge-pathnames "f.txt" dir) (format nil "first~%"))
    (git-output dir "add" "f.txt")
    (let ((f (git-session dir
                          "f.txt"
                          (list "d d" (list :until (lambda () (tuatara.buffer:find-buffer "*git diff*")))))))
      (false (tuatara.frontend.fake:fake-frame-showing f "bad revision"))
      (true (search "+first" (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*git diff*")))))))

(define-test (git no-commit-yet-file-unstaged)
  ;; the file menu's unstage works in a repository with no commit yet, as the
  ;; status's does
  (with-test-directory (dir)
    (git-output dir "init" "-q" "-b" "main")
    (trust-test-repository dir)
    (put-file (merge-pathnames "f.txt" dir) (format nil "first~%"))
    (git-output dir "add" "f.txt")
    (flet ((staged () (git-output dir "diff" "--cached" "--name-only")))
      (git-session dir "f.txt" (list "C-x b f . t x t RET" "M-x g i t - u n s t a g e - f i l e RET"
                                     (list :until (lambda () (string= "" (string-trim '(#\Newline) (staged)))))))
      (is string= "" (string-trim '(#\Newline) (staged))))))

(define-test (git hashes-told-one-way)
  ;; a commit's hash, whole or cut short, told by one test: the packages' and the logs'
  (true (tuatara.git:git-hash-p (make-string 40 :initial-element #\a)))
  (false (tuatara.git:git-hash-p "abc1234"))
  (true (tuatara.git:git-hash-p "abc1234" :short t))
  (false (tuatara.git:git-hash-p "abc12" :short t))
  (false (tuatara.git:git-hash-p "abc123g" :short t))
  (is string= "abc1234" (tuatara.packages::package-commit-name (format nil "abc1234~%") "here"))
  (fail (tuatara.packages::package-commit-name "not-a-hash" "here"))
  ;; a path as an address writes it, one way for a file: address and the trash
  (is string= "file:///a%20b/c~-._%25" (tuatara.defaults::path-uri "/a b/c~-._%"))
  (is string= "/a%20b/c~-._%25" (tuatara.io:url-path "/a b/c~-._%")))

(define-test (git run-words-split)
  ;; the words of ! are split as a shell splits them, though no shell runs
  (is equal '("log" "-1" "--format=[%s] two words")
      (tuatara.text:command-words "log -1 \"--format=[%s] two words\""))
  (is equal '("a b" "c\"d" "e f" "$HOME")
      (tuatara.text:command-words "'a b' \"c\\\"d\" e\\ f $HOME"))
  (is equal '(nil nil) (subseq (multiple-value-list (tuatara.text:command-words "log 'open")) 0 2))
  (is equal '(nil t) (multiple-value-list (tuatara.text:command-words "   "))))

(define-test (git pull-detached)
  ;; a pull with HEAD detached says so, git not run
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "b.txt" "b" "Second")
    (git-output dir "checkout" "-q" "HEAD~1")
    (let ((f (git-session dir "a.txt" (list "F u" (list :wait 0.4)))))
      (true (tuatara.frontend.fake:fake-frame-showing f "HEAD is detached: no branch to pull into")))))

(define-test (git binary-changes-said)
  (true (tuatara.git::git-diff-binary-p
         (tuatara.git::git-parse-diff (format nil "diff --git a/b.dat b/b.dat~%index 1..2 100644~%Binary files a/b.dat and b/b.dat differ~%"))))
  (false (tuatara.git::git-diff-binary-p (tuatara.git::git-parse-diff (format nil "diff --git a/a b/a~%@@ -1 +1 @@~%-a~%+b~%")))))

(define-test (git refs-tags-and-columns)
  ;; an annotated tag is listed at its commit, with its subject; a wide name
  ;; keeps the columns
  (is = (tuatara.defaults::text-columns (tuatara.git::git-refs-line "" "main" "abc1234" "" "x"))
      (tuatara.defaults::text-columns (tuatara.git::git-refs-line "" "機能ブランチ" "abc1234" "" "x")))
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "tag" "-a" "v1" "-m" "Release one")
    (let ((commit (string-trim '(#\Newline) (git-output dir "rev-parse" "--short" "HEAD"))))
      (git-session dir "a.txt" (list "y" (list :until (lambda () (git-buffer-named "*git refs: "))) (list :wait 0.2)))
      (let ((text (tuatara.buffer:buffer-string (git-buffer-named "*git refs: "))))
        (true (search (format nil "v1~22@a ~a" "" commit) text))
        (true (search "First" text :start2 (search "v1" text)))))))

(define-test (git lines-counted-are-changes)
  ;; lines selected and staged are counted by the changes among them
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
    (git-output dir "commit" "-q" "-am" "Two")
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%TWO~%"))
    (let ((f (git-session dir "a.txt"
                          (list "M-< C-s m o d i f i e d RET TAB"
                                (list :until
                                      (lambda () (search "+TWO" (tuatara.buffer:buffer-string (git-status-here)))))
                                "M-< C-s - t w o RET C-p C-a C-SPC C-n C-n C-e s"
                                (list :until (lambda () (plusp (length (git-output dir "diff" "--cached"))))))
                          :width 140)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Staged 2 lines of a.txt"))
      (false (tuatara.frontend.fake:fake-frame-showing f "Staged 3 lines")))))

(define-test (git status-window-keeps-its-place)
  ;; a status in a window not selected, read again, keeps its point on its
  ;; entry and its first line
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
    (put-file (merge-pathnames "b.txt" dir) "b")
    (let ((tuatara-user:*git-watch-seconds* 0.2) (entry nil))
      (progn
          (git-session dir "a.txt"
                       (list "M-< C-s m o d i f i e d RET" (list :wait 0.1)
                             "C-x 2 C-x o C-x b a . t x t RET" (list :wait 0.2)
                             (lambda () (git-output dir "add" "a.txt"))
                             (list :until (lambda () (tuatara.git::git-state-staged (git-state-here))))
                             (list :wait 0.2)
                             (lambda ()
                               (let ((window (find (git-status-here)
                                                   (tuatara.command:editor-windows tuatara.command:*editor*)
                                                   :key #'tuatara.display:window-buffer)))
                                 (setf entry
                                       (list (tuatara.defaults::list-entry-at (git-status-here)
                                                                              (tuatara.display:window-point window))
                                             (tuatara.display:window-start window))))))
                       :height 40)
        (is equal '(:file :staged "a.txt") (first entry))
        (is = 0 (second entry))))))

(define-test (git list-point-follows-its-entry)
  ;; a list made again with entries alike but new keeps point on its entry
  (let ((buffer (tuatara.modes:find-or-make-buffer "*git list test*")))
    (unwind-protect
         (progn
           (tuatara.defaults::render-pieces buffer
                                            (list (format nil "a~%b~%c~%"))
                                            :entries (vector (list :x "a") (list :x "b") (list :x "c")))
           (setf (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-goto-line buffer 2))
           (tuatara.defaults::render-pieces buffer
                                            (list (format nil "b~%c~%"))
                                            :entries (vector (list :x "b") (list :x "c")))
           (is equal '(:x "c") (tuatara.defaults::list-entry-at buffer)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (git log-how-many)
  ;; = n in the log menu asks how many commits, a whole number
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "b.txt" "b" "Second")
    (git-session dir "a.txt" (list "L = n" (list :until (asking "How many")) "1 RET" "L"
                                   (list :until (lambda () (tuatara.buffer:find-buffer "*git log*")))))
    (let ((text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*git log*"))))
      (true (search "Second" text))
      (false (search "First" text)))))

(define-test (git rewind-through-history)
  ;; M-x git-rewind shows a file as its latest commit left it; p goes a commit
  ;; older, n newer, back across a rename, point kept on its line; r takes one
  ;; from its log, c shows the commit, C-c w copies its hash; M-x git-rewind
  ;; again goes back to the file as it is, on the same line
  (with-test-directory (dir)
    (scratch-repository dir)
    (flet ((git (&rest arguments) (apply #'git-output dir arguments))
           (put (name text) (alexandria:write-string-into-file text (merge-pathnames name dir) :if-exists :supersede))
           (rewind () (git-buffer-named "*git rewind: b.txt*"))
           (rewind-text ()
             (let ((b (git-buffer-named "*git rewind: b.txt*"))) (and b (tuatara.buffer:buffer-string b)))))
      (put "a.txt" (format nil "one~%two~%"))
      (git "commit" "-q" "-am" "Second")
      (git "mv" "a.txt" "b.txt")
      (git "commit" "-q" "-m" "Third")
      (put "b.txt" (format nil "one~%two~%three~%four~%"))
      (git "commit" "-q" "-am" "Fourth")
      (put "b.txt" (format nil "one~%not committed~%"))
      (let ((tuatara.defaults::*modal-editing* t)
            (tuatara-user:*untrusted-directories* '())
            (fourth (string-trim '(#\Newline) (git "log" "-1" "--format=%h")))
            (seen '()))
        (multiple-value-bind (f editor)
            (auto-save-session
             (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "b.txt")))
                   "j j M-x g i t - r e w i n d RET"
                   (list :until (lambda () (equal (rewind-text) (format nil "one~%two~%three~%four~%"))))
                   (lambda ()
                     (push (tuatara.buffer:buffer-line-number (rewind) (tuatara.buffer:buffer-point (rewind))) seen))
                   "p" (list :until (lambda () (equal (rewind-text) (format nil "one~%two~%"))))
                   "p p" (list :until (lambda () (equal (rewind-text) (format nil "one~%"))))
                   "p" (list :wait 0.2)
                   (lambda ()
                     (push (search "first commit of the file"
                                   (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))) seen))
                   "n" (list :until (lambda () (equal (rewind-text) (format nil "one~%two~%"))))
                   (lambda ()
                     (push (tuatara.buffer:buffer-line-number (rewind) (tuatara.buffer:buffer-point (rewind))) seen))
                   "r" (list :until (asking "Rewind to:")) "F o u r t h RET"
                   (list :until (lambda () (equal (rewind-text) (format nil "one~%two~%three~%four~%"))))
                   "C-c w" (list :wait 0.1)
                   (lambda () (push (tuatara.git::git-rewind-mode-line nil (rewind)) seen)
                                (push (tuatara.git::git-rewind-mode-line-place nil (rewind)) seen))
                   "c" (list :until (lambda () (git-buffer-named (format nil "*git commit ~a" fourth))))
                   ;; C-x G, as M-x git-rewind, back to now
                   "q C-x G" (list :until (lambda () (null (rewind))))
                   (lambda () (let ((b (tuatara.command:current-buffer)))
                                (push (list (tuatara.buffer:buffer-name b)
                                            (tuatara.buffer:buffer-line-number b (tuatara.buffer:buffer-point b)))
                                      seen))))
             :width 120 :height 30)
          (declare (ignore f))
          (is equal fourth (first (tuatara.command:editor-kill-ring editor)))
          (true (git-buffer-named (format nil "*git commit ~a" fourth)))
          (destructuring-bind (line end line-after mode-line place back) (reverse seen)
            (is = 2 line)
            (true end)
            ;; kept as far as the shortest went
            (is = 1 line-after)
            (is equal (list (format nil " Rewind ~a " fourth) :mode-line-rewind) mode-line)
            (is equal (format nil "~a 1/4" (subseq (git "log" "-1" "--format=%ad" "--date=short") 0 10)) place)
            ;; back in the file as it is, on the line the history was on
            (is equal '("b.txt" 1) back)))))))

(define-test (git rewind-of-evidence-is-plain-text)
  ;; a file rewound in a repository among evidence is shown as plain text, in no
  ;; mode its name or first line calls for, as it would open safely; elsewhere in its mode
  (with-test-directory (dir)
    (let ((seized (namestring (ensure-directories-exist (merge-pathnames "ev/seized/" dir)))))
      (scratch-repository seized)
      (put-file (merge-pathnames "run" seized) (format nil "#!/bin/sh~%echo one~%"))
      (put-file (merge-pathnames "b.py" seized) (format nil "x = 1~%"))
      (git-output seized "add" "run" "b.py")
      (git-output seized "commit" "-q" "-m" "Second")
      (flet ((modes ()
               (let ((seen '()))
                 (auto-save-session
                  (loop for name in '("run" "b.py")
                        for buffer-name = (format nil "*git rewind: ~a*" name)
                        append (list (let ((name name)) (lambda () (tuatara.git::git-rewind-file seized name)))
                                     (let ((buffer-name buffer-name))
                                       (list :until
                                             (lambda ()
                                               (let ((b (git-buffer-named buffer-name)))
                                                 (and b (tuatara.buffer:buffer-local
                                                         b 'tuatara.git::git-rewind-revisions))))))
                                     (let ((buffer-name buffer-name))
                                       (lambda ()
                                         (let ((b (git-buffer-named buffer-name)))
                                           (push (type-of (tuatara.modes:buffer-major-mode b)) seen)
                                           (tuatara.buffer:kill-buffer b)))))))
                 (reverse seen))))
        (let ((tuatara-user:*untrusted-directories* '()))
          (true (notany (lambda (mode) (eq mode 'tuatara.modes:fundamental-mode)) (modes)))
          (with-evidence-directories ((list (namestring (merge-pathnames "ev/" dir))))
            (is equal '(tuatara.modes:fundamental-mode tuatara.modes:fundamental-mode) (modes))))))))

(define-test (git rewind-opened-safely-and-elsewhere)
  ;; a file's history asked for safely is plain text in a buffer opened safely, whatever its name calls for, and
  ;; stays so a commit on; SHOW says where it is shown
  (with-test-directory (dir)
    (let ((top (namestring dir)) (tuatara-user:*untrusted-directories* '()) (shown '()))
      (scratch-repository dir)
      (git-commit-file dir "b.py" (format nil "x = 1~%") "Second")
      (git-commit-file dir "b.py" (format nil "x = 2~%") "Third")
      (flet ((rewind () (git-buffer-named "*git rewind: b.py*"))
             (reads (text)
               (list :until (lambda ()
                              (let ((b (git-buffer-named "*git rewind: b.py*")))
                                (and b
                                     (equal text (string-right-trim '(#\Newline) (tuatara.buffer:buffer-string b))))))))
             (safely ()
               (true (tuatara.io:safe-visit-p (git-buffer-named "*git rewind: b.py*")))
               (is eq 'tuatara.modes:fundamental-mode
                   (type-of (tuatara.modes:buffer-major-mode (git-buffer-named "*git rewind: b.py*"))))))
        (auto-save-session
         (list (lambda () (tuatara.git::git-rewind-file top "b.py" :safe t))
               (reads "x = 2") #'safely
               (lambda () (tuatara.git::git-rewind-move 1))
               (reads "x = 1") #'safely
               ;; back to the file now, safely too
               (lambda () (tuatara.git::git-rewind-leave (rewind)))
               (lambda ()
                 (is equal "b.py" (tuatara.buffer:buffer-name (tuatara.command:current-buffer)))
                 (true (tuatara.io:safe-visit-p (tuatara.command:current-buffer))))
               ;; from the file opened safely, its history is too
               "C-x G" (reads "x = 2") #'safely
               (lambda ()
                 (tuatara.buffer:kill-buffer (rewind))
                 (let ((before (tuatara.command:current-buffer)))
                   (tuatara.git::git-rewind-file top "b.py" :show (lambda (b) (push b shown)))
                   (is equal (list (rewind)) shown)
                   (is eq before (tuatara.command:current-buffer))
                   (false (tuatara.io:safe-visit-p (rewind)))))
               (reads "x = 2")
               (lambda () (tuatara.buffer:kill-buffer (rewind)))))))))

(define-test (git rewind-directory)
  ;; in rimu M-x git-rewind lists the directory as its commits left it, in a rimu
  ;; list of its own: p goes a commit older, l into a directory as it was then, h
  ;; up, RET on a file through its history from there, q back to the list;
  ;; what works on the files as they are now is refused; M-x git-rewind again
  ;; goes back to the directory now, the histories ended
  (with-test-directory (dir)
    (scratch-repository dir)
    (flet ((git (&rest arguments) (apply #'git-output dir arguments))
           (put (name text)
             (ensure-directories-exist (merge-pathnames name dir))
             (alexandria:write-string-into-file text (merge-pathnames name dir) :if-exists :supersede))
           (rewound () (find-if #'tuatara.defaults::rimu-source tuatara.buffer:*buffers*))
           (text (b) (and b (tuatara.buffer:buffer-string b))))
      (put "a.txt" (format nil "one~%two~%"))
      (put "c.txt" (format nil "kept~%"))
      (put "sub/s.txt" (format nil "inner~%"))
      (git "add" "c.txt" "sub/s.txt")
      (git "commit" "-q" "-am" "Second")
      (git "rm" "-q" "-r" "a.txt" "sub")
      (put "c.txt" (format nil "kept and changed~%"))
      (git "commit" "-q" "-am" "Delete a and sub")
      (let ((tuatara.defaults::*modal-editing* t)
            (tuatara-user:*untrusted-directories* '())
            (seen '()))
        (auto-save-session
         (list (format nil "C-x d C-a C-k ~a C-j" (rimu-typed (namestring dir)))
               (list :wait 0.3) "M-x g i t - r e w i n d RET"
               (list :until (lambda () (search "c.txt" (or (text (rewound)) ""))))
               (lambda () (push (text (rewound)) seen)
                          (push (tuatara.git::git-rewind-mode-line nil (rewound)) seen))
               "p" (list :until (lambda () (search "a.txt" (or (text (rewound)) ""))))
               (lambda () (push (text (rewound)) seen))
               "C" (list :wait 0.2)
               (lambda () (push (tuatara.command:editor-message tuatara.command:*editor*) seen))
               "g g C-s s u b RET l" (list :until (lambda () (search "s.txt" (or (text (rewound)) ""))))
               "h" (list :until (lambda () (search "a.txt" (or (text (rewound)) ""))))
               "g g C-s a . t x t RET RET"
               (list :until
                     (lambda () (equal (text (git-buffer-named "*git rewind: a.txt*")) (format nil "one~%two~%"))))
               "q" (list :wait 0.2)
               (lambda () (push (eq (tuatara.command:current-buffer) (rewound)) seen))
               "M-x g i t - r e w i n d RET" (list :until (lambda () (null (rewound))))
               (lambda () (push (list (git-buffer-named "*git rewind: a.txt*")
                                      (tuatara.defaults::rimu-list-p (tuatara.command:current-buffer)))
                                seen)))
         :width 120 :height 30)
        (destructuring-bind (now mode-line then refused back-to-list back) (reverse seen)
          (true (search "c.txt" now))
          (false (search "a.txt" now))
          (is equal :mode-line-rewind (second mode-line))
          (true (search "a.txt" then))
          (true (search "sub" then))
          (true (search "rimu-copy works on the files as they are now" (format nil "~a" refused)))
          (true back-to-list)
          (is equal '(nil t) back))))))

(define-test (git rewound-directory-opens-as-asked)
  ;; in a directory as a commit left it: C-u RET opens a directory in no way, as the list was opened as usual, and
  ;; C-o none in another window, both said; C-u RET on a file opens its history safely
  (with-test-directory (dir)
    (scratch-repository dir)
    (ensure-directories-exist (merge-pathnames "sub/" dir))
    (git-commit-file dir "sub/s.txt" (format nil "inner~%") "Second")
    (let ((tuatara.defaults::*modal-editing* t)
          (tuatara-user:*untrusted-directories* '())
          (said '())
          (history '()))
      (labels ((history () (find "*git rewind: a.txt*" tuatara.buffer:*buffers*
                                 :key #'tuatara.buffer:buffer-name :test #'string=))
               (rewound () (find-if #'tuatara.defaults::rimu-source tuatara.buffer:*buffers*))
               (on (name)
                 (lambda ()
                   (tuatara.defaults::rimu-goto-line
                    (rewound) (tuatara.defaults::rimu-entry-line (rewound) (tuatara.text:string-octets name)))))
               (keep ()
                 (push (list (tuatara.command:editor-message tuatara.command:*editor*)
                             (eq (tuatara.command:current-buffer) (rewound))
                             (tuatara.defaults::rimu-list-directory (rewound)))
                       said)))
        (auto-save-session
         (list (format nil "C-x d C-a C-k ~a C-j" (rimu-typed (namestring dir)))
               (list :wait 0.3) "M-x g i t - r e w i n d RET"
               (list :until (lambda () (and (rewound) (search "a.txt" (tuatara.buffer:buffer-string (rewound))))))
               (on "sub") "C-u RET" #'keep "C-o" #'keep
               (on "a.txt") "C-u RET"
               (list :until (lambda () (and (history) (plusp (tuatara.buffer:buffer-size (history))))))
               (lambda ()
                 (setf history (list (tuatara.io:safe-visit-p (history))
                                     (type-of (tuatara.defaults::buffer-major-mode (history)))
                                     (eq (tuatara.command:current-buffer) (history))))))
         :width 160 :height 30))
      (loop for (words here directory) in (reverse said)
            for expected in '("not open safely" "only in this list")
            do (true (and (search expected (format nil "~a" words)) (search "sub" (format nil "~a" words))) "~s" words)
               (true here)
               (is string= (tuatara.io:native dir) directory))
      (is = 2 (length said))
      (is equal (list t 'tuatara.defaults::fundamental-mode t) history))))

(define-test (git rewind-directory-reads-on-past-a-page)
  ;; a directory's history is read *git-log-length* commits at a time: p past the oldest read reads the next,
  ;; the count saying + while there are more, and the first commit is reached
  (with-test-directory (dir)
    (scratch-repository dir)
    (dolist (subject '("Second" "Third" "Fourth"))
      (git-commit-file dir "a.txt" (format nil "~a~%" subject) subject))
    (let ((tuatara.defaults::*modal-editing* t)
          (tuatara-user:*untrusted-directories* '())
          (tuatara-user:*git-log-length* 2)
          (seen '()))
      (labels ((rewound () (find-if #'tuatara.defaults::rimu-source tuatara.buffer:*buffers*))
               (at (index)
                 (lambda ()
                   (and (rewound) (eql index (tuatara.buffer:buffer-local (rewound) 'tuatara.git::git-rewind-at))))))
        (auto-save-session
         (list (format nil "C-x d C-a C-k ~a C-j" (rimu-typed (namestring dir)))
               (list :wait 0.3) "M-x g i t - r e w i n d RET" (list :until (at 0))
               (lambda () (push (tuatara.git::git-rewind-mode-line-place nil (rewound)) seen))
               "p" (list :until (at 1)) "p" (list :until (at 2)) "p" (list :until (at 3))
               (lambda () (push (tuatara.git::git-rewind-mode-line-place nil (rewound)) seen))
               "p" (list :wait 0.3)
               (lambda () (push (tuatara.command:editor-message tuatara.command:*editor*) seen)))
         :width 120 :height 30))
      (destructuring-bind (first last end) (reverse seen)
        (true (search "1/2+" first) "~s" first)
        (true (search "4/4" last) "~s" last)
        (false (search "+" last))
        (true (search "first commit of the directory" (format nil "~a" end)) "~s" end)))))

(define-test (git rewind-directory-reads-git)
  ;; a directory as a commit left it is read from git, not the disk: its entries,
  ;; their kinds and sizes, and a file's text then, for the preview
  (with-test-directory (dir)
    (scratch-repository dir)
    (sb-posix:symlink "a.txt" (namestring (merge-pathnames "l" dir)))
    (git-output dir "add" "l")
    (git-output dir "commit" "-q" "-m" "Link")
    (alexandria:write-string-into-file (format nil "changed now~%") (merge-pathnames "a.txt" dir) :if-exists :supersede)
    (let* ((top (namestring dir))
           (hash (string-trim '(#\Newline) (git-output dir "rev-parse" "HEAD")))
           (listing (tuatara.git::rimu-read-at-commit top hash top))
           (names (map 'list #'tuatara.io:listed-name (tuatara.defaults::rimu-listing-entries listing)))
           (a (find "a.txt"
                    (tuatara.defaults::rimu-listing-entries listing)
                    :key #'tuatara.io:listed-name
                    :test #'string=))
           (read nil))
      (is equal '("." ".." "a.txt" "l") names)
      ;; where a link leads, read from git
      (is string= "a.txt" (tuatara.io:listed-target (find "l" (tuatara.defaults::rimu-listing-entries listing)
                                                          :key #'tuatara.io:listed-name :test #'string=)))
      (is = 4 (tuatara.io:stamp-size (tuatara.io:listed-stamp a)))
      (is eq :regular (tuatara.io:stamp-kind (tuatara.io:listed-stamp a)))
      (tuatara.defaults::rimu-source-call-with-entry (tuatara.git::make-git-rewound top hash) top
                                                     (tuatara.text:string-octets "a.txt")
                                                     (lambda (fd path size)
                                                       (declare (ignore path))
                                                       (setf read (tuatara.text:octets-string
                                                                   (tuatara.io:read-fd-start fd "a.txt" size 100)))))
      (is equal (format nil "one~%") read)
      (true (tuatara.defaults::rimu-listing-reason (tuatara.git::rimu-read-at-commit top hash (concatenate 'string top "gone/")))))))

(define-test (git rewind-log-read)
  ;; each commit of a file's log, with the name it had then; one naming none left out
  (flet ((record (hash short date author subject &optional name)
           (format nil "~c~{~a~^~c~}~@[~c~%~a~]"
                   (code-char 0)
                   (list hash (code-char 0) short (code-char 0) date (code-char 0) author (code-char 0) "2 days ago"
                         (code-char 0) "" (code-char 0) subject)
                   (and name (code-char 0)) name)))
    (let* ((h1 (make-string 40 :initial-element #\a)) (h3 (make-string 40 :initial-element #\c))
           (revisions (tuatara.git::git-file-history
                       (format nil "~a~c~a~c~a~c"
                               (record h1 "abcdef1" "2026-10-15" "Ann" "Four" "b.txt") (code-char 0)
                               (record (make-string 40 :initial-element #\b) "abcdef2" "2026-10-14" "Bo" "Merge")
                               (code-char 0) (record h3 "abcdef3" "2026-10-13" "Bo" "One" "a.txt") (code-char 0)))))
      (is = 2 (length revisions))
      (let ((first (svref revisions 0)))
        (is equal (list h1 "abcdef1" "2026-10-15" "Ann" "2 days ago" "Four" "b.txt")
            (list (tuatara.git::git-commit-hash first) (tuatara.git::git-commit-short first)
                  (tuatara.git::git-commit-date first) (tuatara.git::git-commit-author first)
                  (tuatara.git::git-commit-ago first) (tuatara.git::git-commit-subject first)
                  (tuatara.git::git-commit-path first))))
      (is equal "a.txt" (tuatara.git::git-commit-path (svref revisions 1)))))
  ;; one format for every log: a graph's lines kept, each commit's graph before it
  (let* ((hash (make-string 40 :initial-element #\e))
         (fields (format nil "~a~c~a~c2026-10-11~cAnn~c3 days ago~cHEAD -> main~cA subject" hash (code-char 0) "eeeeeee"
                         (code-char 0) (code-char 0) (code-char 0) (code-char 0) (code-char 0)))
         (commits (tuatara.git::parse-git-commits
                   (format nil "* ~c~a~%|\\~%| * ~c~a~%" (code-char 0) fields (code-char 0) fields))))
    (is = 3 (length commits))
    (is equal "* " (tuatara.git::git-commit-graph (first commits)))
    (is equal "HEAD -> main" (tuatara.git::git-commit-names (first commits)))
    (false (tuatara.git::git-commit-hash (second commits)))
    (is equal "|\\" (tuatara.git::git-commit-graph (second commits)))
    (is equal "| * " (tuatara.git::git-commit-graph (third commits)))
    (is equal "A subject" (tuatara.git::git-commit-subject (third commits)))))

(define-test (git rewind-binary-and-untracked)
  ;; a file that is not text, and one git does not keep, are said so, the
  ;; window left showing the file; one renamed in what is staged goes through
  ;; the history of the name it had
  (with-test-directory (dir)
    (scratch-repository dir)
    (with-open-file (out (merge-pathnames "bin.dat" dir) :direction :output :element-type '(unsigned-byte 8))
      (write-sequence #(1 0 2 0 3) out))
    (git-output dir "add" "bin.dat")
    (git-output dir "commit" "-q" "-m" "Binary")
    (alexandria:write-string-into-file (format nil "new~%") (merge-pathnames "new.txt" dir))
    (git-output dir "mv" "a.txt" "r ü.txt")
    (let ((tuatara.defaults::*modal-editing* nil)
          (tuatara-user:*untrusted-directories* '())
          (seen '()))
      (flet ((said () (or (tuatara.command:editor-message tuatara.command:*editor*) ""))
             (note () (push (list (tuatara.command:editor-message tuatara.command:*editor*)
                                  (tuatara.buffer:buffer-name (tuatara.command:current-buffer)))
                            seen)))
        (auto-save-session
         (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "bin.dat")))
               "M-x g i t - r e w i n d RET" (list :until (lambda () (search "not text" (said)))) #'note
               (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "new.txt")))
               "M-x g i t - r e w i n d RET" (list :until (lambda () (search "no history" (said)))) #'note
               (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "r ü.txt")))
               "M-x g i t - r e w i n d RET"
               (list :until (lambda () (let ((b (git-buffer-named "*git rewind: r ü.txt*")))
                                         (and b (tuatara.buffer:buffer-local b 'tuatara.git::git-rewind-revisions)))))
               (lambda () (push (tuatara.buffer:buffer-string (git-buffer-named "*git rewind: r ü.txt*")) seen)))
         :width 120 :height 30)
        (destructuring-bind (binary untracked renamed) (reverse seen)
          (true (search "bin.dat is not text: M-x git-log-file lists its commits" (first binary)))
          (is string= "bin.dat" (second binary))
          (true (search "new.txt has no history in git" (first untracked)))
          (is string= "new.txt" (second untracked))
          (false (git-buffer-named "*git rewind: bin.dat*"))
          (false (git-buffer-named "*git rewind: new.txt*"))
          (true (plusp (length renamed))))))))

(define-test (git output-capped)
  ;; what git prints is read up to the programs' limit, and saying so beyond it, a line at a time too
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((top (tuatara.io:native dir)))
      (is equal (format nil "one~%")
          (tuatara.text:lenient-string (tuatara.git:run-git top (list "show" "HEAD:a.txt"))))
      (let ((tuatara-user:*program-output-limit* 2))
        (is equal '(nil nil t) (multiple-value-list (tuatara.git:run-git top (list "show" "HEAD:a.txt"))))
        (is equal '(nil nil t) (multiple-value-list (tuatara.git:run-git top (list "show" "HEAD:a.txt")
                                                                               :line (lambda (line) (declare (ignore line)) nil))))))))

(define-test (git hunk-changes-counted-once)
  ;; the changes among the lines chosen of a hunk, each line looked at once
  (is = 2 (tuatara.git::hunk-changes-among '(" a" "+b" "-c" " d") '(0 1 2 3 9)))
  (flet ((seconds (n)
           (let ((hunk (loop for i below n collect (if (evenp i) "+x" " y")))
                 (numbers (loop for i below n collect i))
                 (start (monotonic-seconds)))
             (tuatara.git::hunk-changes-among hunk numbers)
             (- (monotonic-seconds) start))))
    (let ((each (/ (- (seconds 40000) (seconds 10000)) 30000)))
      (true (< each 0.000005) "~,2f µs for each more line" (* each 1000000)))))

(define-test (git settings-are-the-tests-own)
  ;; git run by the tests reads a settings file of their own, never the developer's
  ;; ~/.gitconfig or the system's
  (let ((origins (uiop:run-program (list "git" "config" "--list" "--show-origin" "--global")
                                   :output :lines :ignore-error-status t))
        (own (namestring *test-state-directory*)))
    (true origins)
    (dolist (line origins)
      (true (search own line) "~a" line))
    (is string= (namestring (merge-pathnames "gitconfig" *test-state-directory*)) (sb-posix:getenv "GIT_CONFIG_GLOBAL"))
    (is string= "1" (sb-posix:getenv "GIT_CONFIG_NOSYSTEM"))))

(define-test (git warnings-kept-apart)
  ;; git warns of a directory it cannot read on its error output: what it prints is read alone,
  ;; every file and the commit there, the warning taken for none of them
  (with-test-directory (dir)
    (scratch-repository dir)
    (dolist (name '("b.txt" "c.txt" "x/in.txt"))
      (ensure-directories-exist (merge-pathnames name dir))
      (alexandria:write-string-into-file (format nil "new~%") (merge-pathnames name dir)))
    (let ((locked (namestring (merge-pathnames "x/" dir))))
      (sb-posix:chmod locked 0)
      (unwind-protect
           (let* ((top (namestring dir))
                  (state (catch 'tuatara.git::git-failed
                           (tuatara.git::git-read-state (tuatara.defaults::%make-hash-job :what "git") top
                                                             (concatenate 'string top ".git/"))))
                  (untracked (mapcar #'first (tuatara.git::git-state-untracked state))))
             (true (member "b.txt" untracked :test #'string=))
             (true (member "c.txt" untracked :test #'string=))
             (false (find-if (lambda (path) (search "warning" path)) untracked))
             (true (tuatara.git:git-hash-p (tuatara.git::git-state-commit state)))
             (is equal "main" (tuatara.git::git-state-branch state)))
        (sb-posix:chmod locked #o700)))))

(define-test (git status-read-in-one-walk)
  ;; the repository read for its status walks its tree once, the files ignored found by that
  ;; same walk, and runs git no more than needed: no stash list with no stash
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames ".gitignore" dir) (format nil "*.log~%build/~%"))
    (git-output dir "add" ".gitignore")
    (git-output dir "commit" "-q" "-m" "Ignore")
    (put-file (merge-pathnames "debug.log" dir) "x")
    (ensure-directories-exist (merge-pathnames "build/deep/" dir))
    (put-file (merge-pathnames "build/deep/out.o" dir) "x")
    (let ((runs '()) (top (namestring dir)))
      (sb-int:encapsulate 'tuatara.git:run-git-program 'count-runs
                          (lambda (function git directory arguments &rest keys)
                            (push (first arguments) runs)
                            (apply function git directory arguments keys)))
      (unwind-protect
           (let ((state (catch 'tuatara.git::git-failed
                          (tuatara.git::git-read-state (tuatara.defaults::%make-hash-job :what "git") top
                                                            (concatenate 'string top ".git/")))))
             (is equal '("build/" "debug.log") (sort (mapcar #'first (tuatara.git::git-state-ignored state)) #'string<))
             (is equal 1 (count "status" runs :test #'string=))
             (true (<= (length runs) 3) "git ran ~d times: ~{~a~^, ~}" (length runs) (reverse runs)))
        (sb-int:unencapsulate 'tuatara.git:run-git-program 'count-runs)))))

(define-test (git ignored-walked-only-when-open)
  ;; while the files ignored are folded, a status read again walks no directory ignored and keeps them from the
  ;; reading before; once open, they are read again
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames ".gitignore" dir) (format nil "*.log~%"))
    (put-file (merge-pathnames "debug.log" dir) "x")
    (let ((statuses '()) (top (namestring dir)) (git (concatenate 'string (namestring dir) ".git/")))
      (sb-int:encapsulate 'tuatara.git:run-git-program 'statuses
                          (lambda (function program directory arguments &rest keys)
                            (when (member "status" arguments :test #'equal) (push arguments statuses))
                            (apply function program directory arguments keys)))
      (flet ((read-state (&rest keys)
               (catch 'tuatara.git::git-failed
                 (apply #'tuatara.git::git-read-state (tuatara.defaults::%make-hash-job :what "git") top git keys)))
             (walked () (and (member "--ignored=traditional" (first statuses) :test #'equal) t)))
        (unwind-protect
             (let ((first (read-state)))
               (true (walked))
               (put-file (merge-pathnames "more.log" dir) "x")
               (let ((again (read-state :previous first :ignored nil)))
                 (false (walked))
                 (is equal '("debug.log") (mapcar #'first (tuatara.git::git-state-ignored again)))
                 (false (tuatara.git::git-state-ignored-read again))
                 (let ((open (read-state :previous again :ignored t)))
                   (true (walked))
                   (is equal '("debug.log" "more.log") (mapcar #'first (tuatara.git::git-state-ignored open))))))
          (sb-int:unencapsulate 'tuatara.git:run-git-program 'statuses))))))

(define-test (git stage-hunk-without-a-file-says-so)
  ;; staging the hunk at point in a buffer of no file says so, not nothing
  (multiple-value-bind (f editor) (run-keys "M-x g i t - s t a g e - h u n k RET")
    (declare (ignore f))
    (is equal "No file here" (tuatara.command:editor-message editor))))

(define-test (git ignore-and-patch-written-in-the-background)
  ;; a pattern ignored and the changes saved as a patch are written by a job, never on the editor's thread
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "changed~%"))
    (let* ((threads '()) (editor-thread nil)
           (patch (native-in dir "changes.patch")) (ignore (native-in dir ".gitignore"))
           (names '(tuatara.io:replace-file tuatara.io:write-new-file)))
      (dolist (name names)
        (sb-int:encapsulate name 'thread (lambda (function path &rest more)
                                           (when (member path (list patch ignore) :test #'equal)
                                             (push sb-thread:*current-thread* threads))
                                           (apply function path more))))
      (unwind-protect
           (git-session dir "a.txt"
                        (list (lambda ()
                                (setf editor-thread sb-thread:*current-thread*)
                                (tuatara.git::git-add-ignore-pattern ignore "/x" (tuatara.io:native dir)))
                              (list :until (lambda () (probe-file ignore)))
                              (format nil "M-x g i t - s a v e - p a t c h RET C-a C-k ~a RET" (rimu-typed patch))
                              (list :until (lambda () (probe-file patch)))))
        (dolist (name names) (sb-int:unencapsulate name 'thread)))
      (is = 2 (length threads))
      (false (member editor-thread threads)))))

(define-test (git bisect-and-subtree-questions-short)
  ;; the command a bisection runs and a subtree's repository are asked for in a few words, what they mean beside
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((f (git-session dir "a.txt" (list "M-x g i t - b i s e c t - r u n RET" (list :wait 0.2)) :width 160)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Test command:"))
      (true (tuatara.frontend.fake:fake-frame-showing f "exits with 125")))
    (let ((f (git-session dir "a.txt" (list "M-x g i t - s u b t r e e - a d d RET l i b RET" (list :wait 0.2))
                          :width 160)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Repository to add:"))
      (true (tuatara.frontend.fake:fake-frame-showing f "the subtree lib")))))

(define-test (git rebase-list-comments-as-git-is-set)
  ;; a rebase's list is read with the comment git is set to use, and auto taken from git's own help lines
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((top (namestring dir))
          (todo (format nil "pick 1a2b3c One~%~%; Commands:~%; p, pick <commit> = use commit~%")))
      (flet ((comment ()
               (catch 'tuatara.git::git-failed
                 (tuatara.git::git-comment-string (tuatara.defaults::%make-hash-job :what "git") top todo))))
        (is equal "#" (comment))
        (git-output dir "config" "core.commentChar" ";")
        (is equal ";" (comment))
        (is equal '("pick 1a2b3c One") (tuatara.git::git-rebase-todo-lines todo (comment)))
        (git-output dir "config" "core.commentChar" "auto")
        (is equal ";" (comment))))))

(define-test (git merge-message-kept-with-auto-comments)
  ;; with core.commentChar auto, a merge stopped before its commit keeps its message: git writes the comments of a
  ;; message with #, and the message's own first letter is no comment
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "checkout" "-q" "-b" "topic")
    (git-commit-file dir "b.txt" "b" "Topic")
    (git-output dir "checkout" "-q" "main")
    (git-output dir "config" "core.commentChar" "auto")
    (git-output dir "merge" "-q" "--no-commit" "--no-ff" "topic")
    (is equal "Merge branch 'topic'"
        (catch 'tuatara.git::git-failed
          (tuatara.git::git-merge-message (tuatara.defaults::%make-hash-job :what "git") (namestring dir))))))

(define-test (git log-filtered-by-a-column)
  ;; the log is a table as the other lists are: a filter tries its pattern on one column
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
    (git-output dir "commit" "-q" "-am" "Second, after First")
    (flet ((log-buffer () (tuatara.buffer:find-buffer "*git log*"))
           (shown () (shown-lines (tuatara.buffer:find-buffer "*git log*"))))
      (when (log-buffer) (tuatara.buffer:kill-buffer (log-buffer)))
      (git-session dir "a.txt"
                   (list "~ L L"
                     (list :until
                           (lambda () (and (log-buffer) (search "Second" (tuatara.buffer:buffer-string (log-buffer))))))
                         "C-x / f S u b j e c t RET ^ F i r s t RET"
                         (list :until (lambda () (notany (lambda (line) (search "Second" line)) (shown))))))
      (is equal '("Commit" "Date" "Author" "Subject")
          (mapcar #'first (tuatara.defaults::list-table-columns (log-buffer))))
      (true (find-if (lambda (line) (search "First" line)) (shown)))
      (false (find-if (lambda (line) (search "Second" line)) (shown))))))

(define-test (git message-done-once-saved-in-the-background)
  ;; a key typed ahead while the message is saved does not leave git waiting: the buffer is
  ;; done with once the save is, however long it takes
  (with-test-directory (dir)
    (with-messages-said (said)
      (let ((file (namestring (merge-pathnames "COMMIT_EDITMSG" dir)))
            (f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 10)))
        (alexandria:write-string-into-file (format nil "~%# Please enter the commit message.~%") file)
        (setf (tuatara.frontend.fake:fake-pending f) t)
        (queue-test-keys f (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) "F i x C-c C-c"))
        (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.io:host-save-transform
                                                           (lambda (buffer path)
                                                             (declare (ignore buffer path))
                                                             (lambda (rope) (sleep 0.5) rope)))))
          (call-without-grammar-questions
           (lambda () (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults))))
        (is string= (format nil "Fix~%# Please enter the commit message.~%") (file-text file))
        (false (tuatara.buffer:find-buffer "COMMIT_EDITMSG") "the message's buffer is closed once saved")
        (true (search "Saved: git takes it" (said)))))))

(define-test (git message-git-asked-for)
  ;; Tuatara run by git commit as its editor: C-c C-c saves the message and ends
  ;; the editor, so that git goes on; C-c C-k ends it with 1, so that git makes nothing
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "COMMIT_EDITMSG" dir))))
      (alexandria:write-string-into-file (format nil "~%# Please enter the commit message.~%") file)
      (let ((editor (nth-value 1 (run-keys "F i r s t SPC c o m m i t C-c C-c x y z" :file file :width 80 :height 10))))
        (false (tuatara.command:editor-running editor))
        (is = 0 tuatara.command:*exit-code*)
        ;; the keys after it never ran
        (is string= (format nil "First commit~%# Please enter the commit message.~%") (file-text file)))
      (alexandria:write-string-into-file (format nil
                                                 "~%# Please enter the commit message.~%") file :if-exists :supersede)
      (forget-file-buffers)
      (let ((editor (nth-value 1 (run-keys "N o p e C-c C-k" :file file :width 80 :height 10))))
        (false (tuatara.command:editor-running editor))
        (is = 1 tuatara.command:*exit-code*)
        (is string= (format nil "~%# Please enter the commit message.~%") (file-text file))))))

(define-test (git inside-path-names-with-dots)
  ;; a name holding two dots is a place in the repository; a part that is .. goes up
  (true (tuatara.git::git-inside-path-p "v1..2.txt"))
  (true (tuatara.git::git-inside-path-p "dir/a..b"))
  (false (tuatara.git::git-inside-path-p "dir/../a"))
  (false (tuatara.git::git-inside-path-p ".."))
  (false (tuatara.git::git-inside-path-p "/a")))

(define-test (git submodule-path-with-a-space)
  (is equal '(("my lib" "at another commit") ("plain" "as recorded") ("gone" "not checked out"))
      (tuatara.git::parse-git-submodules
       (format nil "+0123456789abcdef my lib (heads/main)~% 0123456789abcdef plain (v1)~%-0123456789abcdef gone~%"))))

(define-test (git staged-file-named-with-a-newline)
  (let ((name (format nil "two~%lines.txt")))
    (is equal (list (list name "modified") (list "plain.txt" "new file"))
        (tuatara.git::parse-git-name-status (format nil "M~c~a~cA~cplain.txt~c" (code-char 0) name (code-char 0)
                                                    (code-char 0) (code-char 0))))))

(defun git-versions-of (version)
  "A table of the versions of gits (TUATARA.GIT::*GIT-VERSIONS*) where the git
on the PATH and the system's are both of VERSION."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (git (list (tuatara.io:find-program "git") (tuatara.io:sandbox-find-program "git")) table)
      (when git (setf (gethash git table) version)))))

(define-test (git version-numbers-of-git)
  (with-test-directory (dir)
    (let ((program (namestring (merge-pathnames "fake-git" dir))))
      (alexandria:write-string-into-file (format nil "#!/bin/sh~%echo git version 2.34.1~%") program)
      (sb-posix:chmod program #o700)
      (is equal '(2 34 1) (tuatara.git::git-version-numbers program))))
  ;; a git without the option is not given it
  (let ((tuatara.git::*git-versions* (git-versions-of '(2 34 1))))
    (false (member "--no-lazy-fetch" (tuatara.git::git-safety (list "log")) :test #'string=)))
  (let ((tuatara.git::*git-versions* (git-versions-of '(2 43 0))))
    (true (member "--no-lazy-fetch" (tuatara.git::git-safety (list "log")) :test #'string=)))
  (let ((tuatara.git::*git-versions* (git-versions-of '(3))))
    (true (tuatara.git::git-version-at-least-p '(2 41))))
  ;; a number missing counts as 0, every later one compared
  (let ((tuatara.git::*git-versions* (git-versions-of '(2))))
    (false (tuatara.git::git-version-at-least-p '(2 0 5)))
    (true (tuatara.git::git-version-at-least-p '(2 0 0)))))

(define-test (git rimu-column-subject-escaped)
  ;; a commit subject holding Escape is shown with it written out, as every other list shows one
  (with-test-directory (dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "a~%"))
    (true (git-in dir "init" "-q"))
    (true (git-in dir "add" "a.txt"))
    (true (git-in dir "commit" "-q" "-m" (format nil "Plain~c[31m red" (code-char 27))))
    (multiple-value-bind (f editor) (rimu-session dir "G")
      (declare (ignore f))
      (let ((line (find-if (lambda (l) (search "a.txt" l)) (rimu-lines editor))))
        (true (and line (search "Plain^[[31m red" line)))
        (false (and line (find (code-char 27) line)))))))

(define-test (git rewind-keys-while-its-history-is-read)
  ;; p, n and r in a history not read yet say so, and run nothing on what is not there
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((tuatara.defaults::*modal-editing* t) (start nil))
      (auto-save-session
       (list (lambda ()
               (setf start (messages-mark))
               (tuatara.git::git-rewind-buffer (tuatara.io:native dir) "*git rewind: a.txt*"
                                               'tuatara.modes:fundamental-mode))
             "p n r" (list :wait 0.2)))
      (let ((said (messages-since start)))
        (true (search "No commit shown yet: it is being read" said) "~a" said)
        (false (search "error" said :test #'char-equal))))))

(define-test (git lists-open-entries-one-way)
  ;; a log, a blame and a list of references open their lines with the keys of every list:
  ;; o shows the commit beside the log, which stays selected
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
    (git-output dir "commit" "-q" "-am" "Second")
    (flet ((log-text () (let ((b (tuatara.buffer:find-buffer "*git log*"))) (and b (tuatara.buffer:buffer-string b))))
           (key (mode text) (tuatara.command:lookup-key (tuatara.modes:mode-keymap mode)
                                                        (tuatara.frontend:parse-key-sequence text))))
      (let ((here nil))
        (git-session dir "a.txt"
                     (list "L L" (list :until (lambda () (search "Second" (or (log-text) ""))))
                           "M-< C-s S e c o n d RET o"
                           (list :until (lambda () (git-buffer-named "*git commit ")))
                           (lambda () (setf here (tuatara.buffer:buffer-name (tuatara.command:current-buffer))))))
        (is equal "*git log*" here))
      (dolist (mode '(tuatara.git::git-log-mode tuatara.git::git-blame-mode tuatara.git::git-refs-mode))
        (is eq 'tuatara.defaults::list-visit (key mode "RET") "~a" mode)
        (is eq 'tuatara.defaults::list-visit-other (key mode "o") "~a" mode)
        (is eq 'tuatara.defaults::list-next-entry (key mode "n") "~a" mode)))))

(define-test (git log-rows-not-forged-by-commits)
  ;; a subject and an author holding the octets other formats part records and fields by, and a whole record
  ;; written after them, make no row of their own: the log has as many rows as git has commits, and a file's
  ;; history names the commits that changed it
  (with-test-directory (dir)
    (scratch-repository dir)
    (let* ((top (namestring dir))
           (forged (format nil "~a~c1111111~c1999-01-01~cSomeone Else~c1 day ago~c~cFORGED ROW"
                           (make-string 40 :initial-element #\1) (code-char #x1f) (code-char #x1f) (code-char #x1f)
                           (code-char #x1f) (code-char #x1f) (code-char #x1f)))
           (subject (format nil "harmless~c~a~c~a" (code-char #x1e) forged (code-char 0) forged)))
      (alexandria:write-string-into-file (format nil "two~%") (merge-pathnames "a.txt" dir) :if-exists :supersede)
      (git-output dir "add" "a.txt")
      (git-output dir "-c" (format nil "user.name=Odd~c~a" (code-char #x1e) forged) "commit" "-q" "-m"
                  (remove (code-char 0) subject))
      (let* ((log (tuatara.git::parse-git-commits
                   (tuatara.text:lenient-string (tuatara.git:run-git top (tuatara.git::git-log-arguments 10)))))
             (history (tuatara.git::git-file-history
                       (tuatara.text:lenient-string
                        (tuatara.git:run-git top (list "log" "--follow" "--date=short" "--name-only" "-z"
                                                       tuatara.git::*git-commit-format* "--" "a.txt"))))))
        (is = 2 (length log))
        (false (find "FORGED ROW" log :key #'tuatara.git::git-commit-subject :test #'equal))
        (true (every (lambda (commit) (tuatara.git:git-hash-p (tuatara.git::git-commit-hash commit))) log))
        (is = 2 (length history))
        (is equal (string-trim '(#\Newline) (git-output dir "rev-parse" "HEAD"))
            (tuatara.git::git-commit-hash (svref history 0)))
        (is equal "a.txt" (tuatara.git::git-commit-path (svref history 0)))))))

(define-test (git git-places-read-past-values)
  ;; every option before the command is read, those after one taking its value in the next word too
  (is equal "/r/dir" (tuatara.git::git-places "/r/" '("-c" "k=v" "-C" "dir" "status") nil))
  (is equal "/r/a/b" (tuatara.git::git-places "/r/" '("-C" "a" "-C" "b" "status") nil))
  (is equal "/evidence/x"
      (nth-value 2 (tuatara.git::git-places "/r/" '("-C" "a" "--work-tree=/evidence/x" "commit") nil)))
  (is equal "/r/a/g" (nth-value 1 (tuatara.git::git-places "/r/" '("--git-dir" "g" "-C" "a" "log") nil))))

(define-test (git ended-in-time-with-what-it-started)
  ;; git ended for its time is ended with the programs it started, which hold its output open, and a git that
  ;; shut its output and went on is ended at its time too; asked its version first, it answers as git does
  (with-test-directory (dir)
    (dolist (script (mapcar (lambda (rest)
                              (format nil "#!/bin/sh~%[ \"$1\" = --version ] && echo 'git version 2.50.0' && exit~%~a"
                                      rest))
                            (list (format nil "sleep 12 &~%wait~%") (format nil "exec >&-~%sleep 12~%"))))
      (let ((program (namestring (merge-pathnames "fake-git" dir)))
            (start (get-internal-real-time))
            (timed-out (list nil)))
        (alexandria:write-string-into-file script program :if-exists :supersede)
        (sb-posix:chmod program #o700)
        (multiple-value-bind (octets ok)
            (tuatara.git::run-git-program program (namestring dir) (list "status") :seconds 1 :timed-out timed-out)
          (declare (ignore octets))
          (false ok)
          (true (car timed-out))
          (true (< (tuatara.runtime:seconds-since start) 5) "~s took ~,1f s" script
                (tuatara.runtime:seconds-since start)))))))

(define-test (git hunk-of-other-octets-staged-as-they-are)
  ;; a hunk adding a line that is not UTF-8 (Latin-1 é) is staged with the file's own octets, unstaged, and
  ;; reversed so that the file is as it was
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((path (merge-pathnames "a.txt" dir)) (staged nil))
      (flet ((latin (&rest arguments)
               (uiop:run-program (list* "git" "-C" (namestring dir) arguments) :output :string
                                                                               :external-format :latin-1
                                                                               :ignore-error-status t))
             (shows (text) (lambda () (search text (tuatara.buffer:buffer-string (git-status-here))))))
        (with-open-file (out path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
          (write-sequence (map 'vector #'char-code (format nil "one~%caf~c~%" (code-char #xE9))) out))
        (git-session dir "a.txt"
                     (list "M-< n n TAB" (list :until (shows "+caf"))
                           "n s" (list :until (lambda () (search "caf" (latin "diff" "--cached"))))
                           (lambda () (setf staged (latin "show" ":a.txt")))
                           (list :until (shows "Staged changes"))
                           "M-< C-s S t a g e d RET n TAB"
                           (list :until (lambda () (let ((text (tuatara.buffer:buffer-string (git-status-here))))
                                                     (search "+caf" text :start2 (search "Staged changes" text)))))
                           "n u" (list :until (lambda () (zerop (length (latin "diff" "--cached")))))
                           (list :until (lambda () (not (search "Staged changes" (tuatara.buffer:buffer-string
                                                                                  (git-status-here))))))
                           "M-< n n TAB" (list :until (shows "+caf"))
                           "n x y e s RET" (list :until (lambda () (zerop (length (latin "diff")))))))
        (is equal (format nil "one~%caf~c~%" (code-char #xE9)) staged)
        (is equal (format nil "one~%") (alexandria:read-file-into-string path :external-format :latin-1))))))

(define-test (git hunks-refused-in-a-safe-visit)
  ;; staging or unstaging a hunk changes what git keeps of the file: refused in a file opened safely, what is
  ;; staged left as it was
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%staged~%"))
    (git-output dir "add" "a.txt")
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%staged~%not staged~%"))
    (let ((staged (git-output dir "diff" "--cached"))
          (said '())
          (tuatara.defaults::*modal-editing* nil)
          (tuatara-user:*untrusted-directories* '()))
      (auto-save-session (list (format nil "C-u C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "a.txt")))
                               "M-> C-p M-x g i t - f i l e - m e n u RET S" (list :wait 0.3)
                               (lambda () (push (tuatara.command:editor-message tuatara.command:*editor*) said))
                               "C-g M-< C-n M-x g i t - f i l e - m e n u RET U" (list :wait 0.3)
                               (lambda () (push (tuatara.command:editor-message tuatara.command:*editor*) said))
                               "C-g")
                         :width 120)
      (is equal staged (git-output dir "diff" "--cached"))
      (is = 2 (length said))
      (loop for words in (reverse said)
            for command in '("git-stage-hunk" "git-unstage-hunk")
            do (true (search (format nil "~a changes files, and a.txt is opened safely" command)
                             (format nil "~a" words))
                     "~s" words)))))

(define-test (git unstage-hunk-past-changes-not-staged)
  ;; M-x git-unstage-hunk in a file's buffer finds the staged change at point with lines added above it
  ;; that are not staged
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (numbered-lines 20))
    (git-output dir "commit" "-q" "-am" "Twenty")
    (put-file (merge-pathnames "a.txt" dir) (numbered-lines 20 15))
    (git-output dir "add" "a.txt")
    (put-file (merge-pathnames "a.txt" dir) (format nil "new1~%new2~%new3~%~a" (numbered-lines 20 15)))
    (is equal 15 (tuatara.git::git-line-before-hunks
                  (rest (tuatara.git::git-parse-diff (git-output dir "diff" "--" "a.txt"))) 18))
    (let ((tuatara.defaults::*modal-editing* nil)
          (tuatara-user:*untrusted-directories* '()))
      (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "a.txt")))
                               "M-< C-s L 1 5 RET M-x g i t - u n s t a g e - h u n k RET"
                               (list :until (lambda () (zerop (length (git-output dir "diff" "--cached"))))))
                         :width 120)
      (is equal "" (git-output dir "diff" "--cached")))))

(define-test (git line-before-hunks-past-context)
  ;; a line a hunk shows as it was stands for that line of the text before, not for its change; a line just
  ;; before lines taken away is not moved by them
  (let ((added '("@@ -7,6 +7,11 @@" " c7" " c8" " c9" "+a" "+b" "+c" "+d" "+e" " c10" " c11" " c12"))
        (taken '("@@ -5,2 +4,0 @@" "-x" "-y")))
    (is equal '(6 7 9 10 10 10 12 13)
        (mapcar (lambda (line) (tuatara.git::git-line-before-hunks (list added) line)) '(6 7 9 10 14 15 17 18)))
    (is equal '(4 7) (mapcar (lambda (line) (tuatara.git::git-line-before-hunks (list taken) line)) '(4 5)))))

(define-test (git stashes-of-a-linked-worktree)
  ;; a linked worktree's status lists the stashes the repository keeps for all its worktrees, and follows them;
  ;; what a fetch writes is followed too
  (with-test-directory (dir)
    (let ((repository (merge-pathnames "repo/" dir)) (job (tuatara.defaults::%make-hash-job :what "git")))
      (ensure-directories-exist repository)
      (scratch-repository repository)
      (put-file (merge-pathnames "a.txt" repository) (format nil "changed~%"))
      (git-output repository "stash" "push" "-q" "-m" "put aside")
      (git-output repository "worktree" "add" "-q" "-b" "side" "../tree")
      (let ((tree (namestring (merge-pathnames "tree/" dir))))
        (multiple-value-bind (own common) (tuatara.git::git-directory job tree)
          (false (string= own common))
          (is equal (list (list "stash@{0}" "On main: put aside"
                                (string-trim '(#\Newline) (git-output repository "rev-parse" "stash@{0}"))))
              (tuatara.git::git-state-stashes (tuatara.git::git-read-state job tree own :common common)))
          (true (member (concatenate 'string common "logs/refs/stash") (tuatara.git::git-watched-paths own common)
                        :test #'string=))))))
  (let ((paths (tuatara.git::git-watched-paths "/r/.git/" "/r/.git/" "refs/remotes/origin/main")))
    (true (member "/r/.git/FETCH_HEAD" paths :test #'string=))
    (true (member "/r/.git/packed-refs" paths :test #'string=))
    (true (member "/r/.git/refs/remotes/origin/main" paths :test #'string=))))

(define-test (git status-change-while-read-followed)
  ;; what changes while the status is being read is read at the next look, never left behind
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((tuatara-user:*git-watch-seconds* 0.2) (once nil))
      (sb-int:encapsulate 'tuatara.git::git-read-state 'change-meanwhile
                          (lambda (function &rest arguments)
                            (multiple-value-prog1 (apply function arguments)
                              (unless once
                                (setf once t)
                                (put-file (merge-pathnames "b.txt" dir) "b")
                                (git-output dir "add" "b.txt")))))
      (unwind-protect
           (git-session dir "a.txt"
                        (list (list :until (lambda () (search "b.txt" (tuatara.buffer:buffer-string
                                                                       (git-status-here)))))))
        (sb-int:unencapsulate 'tuatara.git::git-read-state 'change-meanwhile))
      (true (search "b.txt" (tuatara.buffer:buffer-string (git-status-here)))))))

(define-test (git commit-keeps-lines-of-its-message)
  ;; a line of the message beginning with # is kept, what the buffer says of the commit below it left out
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
    (git-output dir "add" "a.txt")
    (git-session dir "a.txt"
                 (list "c c" (list :until (lambda () (tuatara.git::git-buffer-of (tuatara.git:repository-top
                                                                                   (namestring dir))
                                                                                  'tuatara.defaults::git-commit-mode)))
                       "S e c o n d RET RET # 1 2 3 SPC f i x e d C-c C-c"
                       (list :until (lambda () (equal "Second" (first (git-log-subjects dir)))))))
    (is equal (format nil "Second~%~%#123 fixed")
        (string-right-trim '(#\Newline) (git-output dir "log" "-1" "--format=%B")))))

(define-test (git merge-concluded-with-nothing-staged)
  ;; a merge put right by keeping this side of every file has nothing staged, and c c concludes it
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "checkout" "-q" "-b" "side")
    (git-commit-file dir "a.txt" (format nil "side~%") "Side")
    (git-output dir "checkout" "-q" "main")
    (git-commit-file dir "a.txt" (format nil "main~%") "Main")
    (git-output dir "merge" "side")
    (git-output dir "checkout" "--ours" "a.txt")
    (git-output dir "add" "a.txt")
    (git-session dir "a.txt"
                 (list "c c" (list :until (lambda () (tuatara.git::git-buffer-of (tuatara.git:repository-top
                                                                                   (namestring dir))
                                                                                  'tuatara.defaults::git-commit-mode)))
                       "C-c C-c" (list :until (lambda () (search "side" (first (git-log-subjects dir)))))))
    (is = 3 (length (tuatara.text:split-words (git-output dir "log" "-1" "--format=%H %P") '(#\Space #\Newline))))))

(define-test (git rebase-stopped-keeps-new-subjects)
  ;; a rebase as a list says that stops at a commit to edit before a reworded one keeps the new subject until it
  ;; is gone on with
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "a.txt" (format nil "one~%A~%") "Add A")
    (git-commit-file dir "b.txt" "b" "Add B")
    (git-commit-file dir "c.txt" "c" "Add C")
    (flet ((todo () (git-buffer-named "*git rebase:"))
           (set-word (subject word)
             (let* ((buffer (git-buffer-named "*git rebase:"))
                    (text (tuatara.buffer:buffer-string buffer))
                    (at (search subject text))
                    (start (1+ (or (position #\Newline text :end at :from-end t) -1)))
                    (end (position #\Space text :start start)))
               (tuatara.buffer:buffer-replace buffer start end word))))
      (git-session dir "a.txt"
                   (list "~ R i" (list :until (asking "Rebase the commits after")) "F i r s t RET"
                         (list :until #'todo)
                         (lambda () (set-word "Add B" "edit") (set-word "Add C" "reword"))
                         "C-c C-c" (list :until (asking "New subject of")) "C-a C-k C SPC a d d e d RET"
                         (list :until (asking-said "Stopped at a commit to edit")))
                   :width 120 :height 30)
      (uiop:run-program (list "env" "GIT_EDITOR=true" "git" "-C" (namestring dir) "rebase" "--continue")
                        :ignore-error-status t)
      (is equal '("C added" "Add B" "Add A" "First") (git-log-subjects dir)))))

(define-test (git rewind-unread-history-goes)
  ;; a file's history git could not read leaves no buffer saying it is being read
  (with-test-directory (dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%"))
    (let ((made nil))
      (auto-save-session
       (list (lambda () (tuatara.git::git-rewind-file (namestring dir) "a.txt")
               (setf made (git-buffer-named "*git rewind: a.txt*")))
             (list :until (lambda () (and made (not (tuatara.buffer:live-buffer-p made)))))))
      (true made)
      (false (tuatara.buffer:live-buffer-p made)))))

(define-test (git delete-refused-says-why)
  ;; a branch git will not delete for another reason than its commits says git's own reason
  (with-test-directory (dir)
    (let ((repository (merge-pathnames "repo/" dir)))
      (ensure-directories-exist repository)
      (scratch-repository repository)
      (git-output repository "worktree" "add" "-q" "-b" "side" "../tree")
      (git-session repository "a.txt"
                   (list "b d" (list :until (asking "Delete branch:")) "s i d e RET"
                         (list :until (asking "Delete the branch side?")) "y e s RET"
                         (list :until (asking-said "worktree"))))
      (true (search "side" (git-output repository "branch" "--list" "side"))))))

(define-test (git tag-opens-no-editor)
  ;; a tag the settings sign wants a message: no editor is opened for it, the tag is not made and git says why
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "config" "tag.gpgSign" "true")
    (let ((editor (namestring (merge-pathnames "editor" dir)))
          (marker (merge-pathnames "editor-ran" dir)))
      (put-file editor (format nil "#!/bin/sh~%touch '~a'~%echo message > \"$1\"~%" (namestring marker)))
      (sb-posix:chmod editor #o700)
      (with-environment-variable ("GIT_EDITOR" editor)
        (git-session dir "a.txt"
                     (list "t t" (list :until (asking "Tag name:")) "v 1 RET" (list :until (asking "Tag v1 at"))
                           "RET" (list :until (asking-said "git tag")))))
      (false (probe-file marker))
      (is equal "" (git-output dir "tag" "--list")))))

(define-test (git blame-dates-in-the-authors-zone)
  ;; a line's date is the author's day, as git log writes it, whatever zone the editor runs in
  (let ((hash (make-string 40 :initial-element #\a)))
    (is equal (list (list "aaaaaaaa" "Ann" "2026-11-28" "line"))
        (tuatara.git::parse-git-blame
         (format nil "~a 1 1 1~%author Ann~%author-time 1795928400~%author-tz -0800~%filename a.txt~%~cline~%"
                 hash #\Tab)))))

(define-test (git lazy-fetch-asked-for)
  ;; git is told not to fetch what a partial clone lacks, but where the caller lets it, as a package's own
  ;; scratch repository does
  (let ((tuatara.git::*git-versions* (git-versions-of '(2 43 0))))
    (true (member "--no-lazy-fetch" (tuatara.git::git-safety (list "log")) :test #'string=))
    (false (member "--no-lazy-fetch" (tuatara.git::git-safety (list "log") :lazy-fetch t) :test #'string=))))

(define-test (git diff-prefixes-of-its-own)
  ;; a global setting that changes the a/ and b/ of a diff neither hides a file's changes nor breaks staging a hunk
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((top (tuatara.git:repository-top (namestring dir)))
          (job (tuatara.git::make-git-job nil "Reading" nil nil t))
          (settings (native-in dir "gitconfig")))
      (dolist (setting '("mnemonicPrefix = true" "noprefix = true"))
        (put-file settings (format nil "[diff]~%	~a~%" setting))
        (git-output dir "reset" "-q")
        (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
        (with-environment-variable ("GIT_CONFIG_GLOBAL" settings)
          (destructuring-bind (header &rest hunks)
              (cdr (first (tuatara.git::git-read-diffs job top (list (list (list :unstaged "a.txt") "a.txt")))))
            (true hunks "~a: no changes read" setting)
            (true (nth-value 1 (tuatara.git::run-git top (tuatara.git::git-apply-arguments :stage)
                                                     :input (tuatara.git::git-patch header hunks)))
                  "~a: not staged" setting)
            (is string= (format nil "a.txt~%") (git-output dir "diff" "--cached" "--name-only"))))))))

(define-test (git name-not-utf-8-kept)
  ;; a file whose name is not UTF-8 is read from git with its octets kept, given back to git on its standard input
  ;; as those octets, and never asked for under another name in an argument
  (with-test-directory (dir)
    (scratch-repository dir)
    (uiop:run-program (list "sh" "-c" "printf x > \"$(printf 'a\\377b')\"") :directory (namestring dir))
    (unwind-protect
         (let* ((top (tuatara.git:repository-top (namestring dir)))
                (name (format nil "a~cb" (code-char #xDCFF))))
           (true (search name (tuatara.git::git-job-try nil top (list "status" "--porcelain=v2" "-z"))))
           (fail (tuatara.git::run-git top (list "diff" "--" name)) 'tuatara.git::git-refused)
           (true (nth-value 1 (tuatara.git::run-git top (list "add" "--pathspec-from-file=-" "--pathspec-file-nul")
                                                    :input (format nil "~a~c" name #\Nul))))
           (is equalp (coerce (list 97 255 98 0) '(vector (unsigned-byte 8)))
               (coerce (tuatara.git::run-git top (list "diff" "--cached" "--name-only" "-z"))
                       '(vector (unsigned-byte 8)))))
      ;; taken away here: the test directory's own cleaning reads names as UTF-8
      (uiop:run-program (list "sh" "-c" "rm -f \"$(printf 'a\\377b')\"") :directory (namestring dir)))))

(define-test (git untracked-told-whatever-their-names)
  ;; which files git does not track is told of a name that is not UTF-8 too, and of a file in a directory git
  ;; tracks nothing of
  (with-test-directory (dir)
    (scratch-repository dir)
    (uiop:run-program (list "sh" "-c" "printf x > \"$(printf 'a\\377b')\"; mkdir new; printf x > new/n.txt")
                      :directory (namestring dir))
    (unwind-protect
         (let* ((top (tuatara.git:repository-top (namestring dir)))
                (name (format nil "a~cb" (code-char #xDCFF)))
                (untracked (catch 'tuatara.git::git-failed
                             (tuatara.git::git-untracked-among nil top (list name "a.txt" "new/" "new/n.txt")))))
           (true (hash-table-p untracked) "~a" untracked)
           (when (hash-table-p untracked)
             (is equal (list name "new/" "new/n.txt")
                 (remove-if-not (lambda (path) (gethash path untracked)) (list name "a.txt" "new/" "new/n.txt")))))
      (uiop:run-program (list "sh" "-c" "rm -f \"$(printf 'a\\377b')\"") :directory (namestring dir)))))

(define-test (git read-again-when-after-fails)
  ;; a git job's repository is read again as it ends though what it does after failed
  (with-test-buffer (buffer "*git job ending*")
    (let ((job nil))
      (sb-int:encapsulate 'tuatara.runtime:start-job-thread 'held
                          (lambda (function job work &rest keys)
                            (declare (ignore function work keys))
                            job))
      (unwind-protect
           (setf job (tuatara.git::start-git-job "Trying" (lambda (job) (declare (ignore job)) nil)
                                                 (lambda (&rest values) (declare (ignore values)))
                                                 :after (lambda () (error "What came after failed"))
                                                 :refresh "/nowhere/" :buffer buffer))
        (sb-int:unencapsulate 'tuatara.runtime:start-job-thread 'held))
      (setf (tuatara.runtime:job-status job) :done)
      (is = 1 (nth-value 1 (counting-calls (tuatara.git::git-refresh-repository :stub nil)
                             (ignore-errors (tuatara.runtime:job-take-in job))))))))

(define-test (git untracked-asked-of-the-paths)
  ;; git is asked of the paths in question alone: a file in a repository inside, which git does not take, is not
  ;; called untracked for its directory being so, and a file of an untracked directory asked of with it is
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((inner (merge-pathnames "emb/" dir)))
      (ensure-directories-exist inner)
      (scratch-repository inner))
    (put-file (ensure-directories-exist (merge-pathnames "new/n.txt" dir)) "x")
    (let* ((top (tuatara.git:repository-top (namestring dir)))
           (paths (list "a.txt" "emb/" "emb/a.txt" "new/" "new/n.txt"))
           (asked '())
           (untracked (progn
                        (sb-int:encapsulate 'tuatara.git:run-git 'asked
                                            (lambda (function directory arguments &rest keys)
                                              (push arguments asked)
                                              (apply function directory arguments keys)))
                        (unwind-protect (catch 'tuatara.git::git-failed
                                          (tuatara.git::git-untracked-among nil top paths))
                          (sb-int:unencapsulate 'tuatara.git:run-git 'asked)))))
      (true (hash-table-p untracked) "~a" untracked)
      (when (hash-table-p untracked)
        (is equal (list "emb/" "new/" "new/n.txt") (remove-if-not (lambda (path) (gethash path untracked)) paths)))
      (true (every (lambda (arguments) (member "--" arguments :test #'string=)) asked) "~s" asked))))

(define-test (git untracked-asked-of-many-long-paths)
  ;; a thousand long paths are asked of in calls of git each within what a program may be given
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "new.txt" dir) "x")
    (let* ((top (tuatara.git:repository-top (namestring dir)))
           (long (format nil "~{~a~^/~}" (make-list 16 :initial-element (make-string 250 :initial-element #\d))))
           (paths (cons "new.txt" (loop for i below 1000 collect (format nil "~a/~d.txt" long i))))
           (untracked (catch 'tuatara.git::git-failed (tuatara.git::git-untracked-among nil top paths))))
      (true (hash-table-p untracked) "~a" untracked)
      (when (hash-table-p untracked)
        (true (gethash "new.txt" untracked))
        (is = 1 (hash-table-count untracked))))))

(define-test (git worktree-path-with-a-newline)
  ;; a worktree whose path holds a newline is one worktree, its path whole
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((top (tuatara.git:repository-top (namestring dir)))
          (other (native-in dir (format nil "two~%lines"))))
      (git-output dir "worktree" "add" "-q" "-b" "other" other)
      (is equal (list (list (string-right-trim "/" top) "main") (list other "other"))
          (catch 'tuatara.git::git-failed (tuatara.git::git-worktrees nil top))))))

(define-test (git changes-saved-with-new-files)
  ;; the changes saved as a patch hold the files git does not track, not those it ignores, and the index is left
  ;; as it was
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
    (put-file (merge-pathnames "new.txt" dir) (format nil "fresh~%"))
    (put-file (merge-pathnames ".gitignore" dir) (format nil "*.log~%"))
    (put-file (merge-pathnames "x.log" dir) (format nil "noise~%"))
    (let* ((top (tuatara.git:repository-top (namestring dir)))
           (index (git-output dir "ls-files" "--stage"))
           (octets (catch 'tuatara.git::git-failed (tuatara.git::git-changes-patch nil top)))
           (patch (if (stringp octets) octets (tuatara.text:octets-string octets))))
      (true (search "+two" patch) "~a" patch)
      (true (search "b/new.txt" patch))
      (true (search "b/.gitignore" patch))
      (false (search "x.log" patch))
      (is string= index (git-output dir "ls-files" "--stage")))))

(define-test (git changes-saved-without-repositories-inside)
  ;; a repository inside that git does not track is left out of the changes saved and named; with a split index,
  ;; nothing is written in the repository's own directory
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "update-index" "--split-index")
    (put-file (merge-pathnames "new.txt" dir) (format nil "fresh~%"))
    (let ((inner (merge-pathnames "emb/" dir)))
      (ensure-directories-exist inner)
      (scratch-repository inner))
    (flet ((own () (mapcar #'first (tuatara.io:directory-entries (native-in dir ".git")))))
      (let* ((top (tuatara.git:repository-top (namestring dir)))
             (before (own))
             (saved (multiple-value-list (catch 'tuatara.git::git-failed (tuatara.git::git-changes-patch nil top))))
             (patch (if (stringp (first saved)) (first saved) (tuatara.text:octets-string (first saved)))))
        (true (search "b/new.txt" patch) "~a" patch)
        (false (search "Subproject" patch))
        (false (search "emb" patch))
        (is equal '("emb/") (second saved))
        (is equal (sort (copy-list before) #'string<) (sort (own) #'string<))))))

(define-test (git file-not-utf-8-read-from-a-commit)
  ;; a committed file whose name is not UTF-8 is read as the commit left it, on a job's thread or not
  (with-test-directory (dir)
    (scratch-repository dir)
    (uiop:run-program (list "sh" "-c" "printf xyz > \"$(printf 'a\\377b')\"; git add -A; git commit -qm odd")
                      :directory (namestring dir))
    (unwind-protect
         (let ((top (tuatara.git:repository-top (namestring dir)))
               (name (format nil "a~cb" (code-char #xDCFF))))
           (multiple-value-bind (octets ok) (tuatara.git:git-blob-octets top "HEAD" name)
             (true ok)
             (is equalp (tuatara.text:string-octets "xyz") octets))
           (is equalp (tuatara.text:string-octets "xyz")
               (catch 'tuatara.git::git-failed (tuatara.git:git-blob-octets top "HEAD" name :job nil)))
           (true (nth-value 2 (tuatara.git:git-blob-octets top "HEAD" name :limit 2)))
           (false (nth-value 1 (tuatara.git:git-blob-octets top "HEAD" (format nil "z~cb" (code-char #xDCFF))))))
      (uiop:run-program (list "sh" "-c" "rm -f \"$(printf 'a\\377b')\"") :directory (namestring dir)))))

(define-test (git file-not-utf-8-read-by-its-whole-name)
  ;; a name that is not UTF-8 with a newline in it is read as that one file, never as the file named by its first
  ;; line; one too large for the limit is said to be so, not missing
  (with-test-directory (dir)
    (scratch-repository dir)
    (uiop:run-program (list "sh" "-c" (concatenate 'string "printf SECRET > a; printf odd > \"$(printf 'a\\n\\377')\"; "
                                                   "git add -A; git commit -qm odd"))
                      :directory (namestring dir))
    (unwind-protect
         (let ((top (tuatara.git:repository-top (namestring dir)))
               (name (format nil "a~%~c" (code-char #xDCFF))))
           (multiple-value-bind (octets ok) (tuatara.git:git-blob-octets top "HEAD" name)
             (true ok)
             (is equalp (tuatara.text:string-octets "odd") octets))
           (is equalp (tuatara.text:string-octets "odd")
               (catch 'tuatara.git::git-failed (tuatara.git:git-blob-octets top "HEAD" name :job nil)))
           (uiop:run-program (list "sh" "-c" "head -c 4096 /dev/zero > \"$(printf 'a\\n\\377')\"; git commit -qam big")
                             :directory (namestring dir))
           (is equal '(nil nil t) (multiple-value-list (tuatara.git:git-blob-octets top "HEAD" name :limit 2))))
      (uiop:run-program (list "sh" "-c" "rm -f \"$(printf 'a\\n\\377')\"") :directory (namestring dir)))))

(define-test (git file-not-utf-8-missing-forges-nothing)
  ;; a name that is not UTF-8 and not in the commit is not there, though the name, which git writes back as it is,
  ;; holds what looks like an answer of its own
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((top (tuatara.git:repository-top (namestring dir)))
          (name (format nil "x~%~a blob 4~%EVIL~%~c" (make-string 40 :initial-element #\a) (code-char #xDCFF))))
      (is equal '(nil nil nil) (multiple-value-list (tuatara.git:git-blob-octets top "HEAD" name))))))

(define-test (git changes-of-a-name-not-utf-8-left-out)
  ;; the changes shown of a file renamed to a name that is not UTF-8 are no longer shown, no git run for them
  (let* ((name (format nil "a~cb" (code-char #xDCFF)))
         (key (list :unstaged name)))
    (is equal (list (list key "")) (tuatara.git::git-read-diffs nil "/nowhere/" (list (list key name))))))

(define-test (git save-looks-for-no-repository-without-a-status)
  ;; a file saved while no status is open has its repository looked for not at all
  (with-test-directory (dir)
    (let ((tuatara.buffer:*buffers*
            (remove-if (lambda (b) (typep (tuatara.modes:buffer-major-mode b) 'tuatara.git::git-status-mode))
                       tuatara.buffer:*buffers*)))
      (with-test-buffer (buffer "*saved, no status*" :text "x")
        (setf (tuatara.buffer:buffer-file buffer) (namestring (merge-pathnames "a.txt" dir)))
        (is = 0 (nth-value 1 (counting-calls (tuatara.git::directory-repository-top)
                               (tuatara.git::git-after-save buffer))))))))

(define-test (git save-reads-a-new-repository-at-once)
  ;; a file saved in a repository made since its directory was last looked at has the status open of that
  ;; repository read again at once
  (with-test-directory (dir)
    (with-test-buffer (buffer "*saved, repository new*" :text "x")
      (setf (tuatara.buffer:buffer-file buffer) (namestring (merge-pathnames "a.txt" dir)))
      (let ((tuatara.buffer:*buffers*
              (remove-if (lambda (b) (typep (tuatara.modes:buffer-major-mode b) 'tuatara.git::git-status-mode))
                         tuatara.buffer:*buffers*))
            (status nil))
        (unwind-protect
             (progn
               (setf status (tuatara.buffer:make-buffer "*a status before*"))
               (tuatara.modes:set-major-mode status 'tuatara.git::git-status-mode)
               (false (nth-value 1 (tuatara.git::git-look-only-here buffer)))
               (scratch-repository dir)
               (tuatara.git::git-set-top status (tuatara.git:repository-top (namestring dir)))
               (is = 1 (nth-value 1 (counting-calls (tuatara.git::git-refresh-repository :stub nil)
                                      (tuatara.git::git-after-save buffer)))))
          (when status (tuatara.buffer:kill-buffer status)))))))

(define-test (git save-under-another-name-reads-the-status-again)
  ;; a buffer's file may be a pathname, as after it was written under another name, or its name
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((status (tuatara.buffer:make-buffer "*status of a save*")) (file (merge-pathnames "new.txt" dir)))
      (unwind-protect
           (with-test-buffer (buffer "*written elsewhere*" :text "x")
             (tuatara.modes:set-major-mode status 'tuatara.git::git-status-mode)
             (tuatara.git::git-set-top status (tuatara.git:repository-top (namestring dir)))
             (dolist (named (list file (namestring file)))
               (setf (tuatara.buffer:buffer-file buffer) named)
               (is = 1 (nth-value 1 (counting-calls (tuatara.git::git-refresh-repository :stub nil)
                                      (tuatara.git::git-after-save buffer)))
                   "~s" named)))
        (tuatara.buffer:kill-buffer status)))))

(define-test (git branches-of-a-remote-named-with-a-slash)
  ;; a remote whose name holds a slash lists its own branches by their names, and only its own
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "update-ref" "refs/remotes/team/kea/main" "HEAD")
    (git-output dir "update-ref" "refs/remotes/team/other" "HEAD")
    (let ((top (tuatara.git:repository-top (namestring dir))))
      (is equal '("main") (catch 'tuatara.git::git-failed (tuatara.git::git-remote-branches nil top "team/kea")))
      (is equal '("kea/main" "other")
          (catch 'tuatara.git::git-failed (tuatara.git::git-remote-branches nil top "team"))))))

(define-test (git upstream-names-escaped)
  ;; a remote's branch name with an invisible character in it shows it escaped, as every other name of a status
  (let ((state (tuatara.git::make-git-state))
        (name (format nil "origin/a~cb" (code-char #x202E))))
    (setf (tuatara.git::git-state-upstream state) name
          (tuatara.git::git-state-unpushed-to state) name
          (tuatara.git::git-state-ahead state) 0
          (tuatara.git::git-state-behind state) 0)
    (true (notany (lambda (line) (and (stringp line) (find (code-char #x202E) line)))
                  (tuatara.git::git-status-head-lines state)))
    (false (find (code-char #x202E) (tuatara.git::git-status-section-title state :unpushed)))))

(define-test (git directories-with-spaces-read)
  ;; a directory with a space in its name is given in quotes, one directory
  (sb-int:encapsulate 'tuatara.git::read-string 'typed (lambda (function prompt &rest keys)
                                                         (declare (ignore function prompt keys))
                                                         "src \"My files\""))
  (unwind-protect (is equal '("src" "My files") (tuatara.git::git-read-directories "Directories: "))
    (sb-int:unencapsulate 'tuatara.git::read-string 'typed)))

(define-test (git commit-asks-for-gits-directory-once)
  ;; beginning a commit asks git for its own directory once: the merge message is read from the one given
  (is = 0 (nth-value 1 (counting-calls (tuatara.git::git-directory :stub "/nowhere/")
                         (tuatara.git::git-merge-message nil "/nowhere/" "/nowhere/")))))

(define-test (git diffs-of-a-section-read-at-once)
  ;; the changes of the files of one section shown in a status are read by one git diff, as each by its own
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "b.txt" dir) (format nil "two~%"))
    (git-output dir "add" "b.txt")
    (git-output dir "commit" "-q" "-m" "Second")
    (put-file (merge-pathnames "a.txt" dir) (format nil "one changed~%"))
    (put-file (merge-pathnames "b.txt" dir) (format nil "two changed~%"))
    (let* ((top (tuatara.git:repository-top (namestring dir)))
           (job (tuatara.git::make-git-job nil "Reading" nil nil t))
           (shown (list (list (cons :unstaged "a.txt") "a.txt") (list (cons :unstaged "b.txt") "b.txt"))))
      (multiple-value-bind (diffs calls) (counting-calls (tuatara.git::run-git)
                                           (tuatara.git::git-read-diffs job top shown))
        (is = 1 calls)
        (dolist (entry shown)
          (is equal (tuatara.git::git-read-diff job top :unstaged (cdr entry))
              (cdr (assoc (car entry) diffs :test #'equal))))))))

(define-test (git reverse-of-a-file-in-conflict-is-refused)
  ;; x on a file in conflict says to put it right and stage it, with no question asked first
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "checkout" "-q" "-b" "side")
    (git-commit-file dir "a.txt" (format nil "side~%") "Side")
    (git-output dir "checkout" "-q" "main")
    (git-commit-file dir "a.txt" (format nil "mainline~%") "Main")
    (let ((merged nil))
      (let ((f (git-session dir "a.txt"
                            (list (list :until (lambda () (or merged (progn (git-output dir "merge" "-q" "side")
                                                                            (setf merged t)))))
                                  "C-x g"
                                  (list :until (lambda () (tuatara.git::git-state-unmerged (git-state-here))))
                                  "M-< C-s b o t h SPC c h RET x"
                                  (list :wait 0.3))
                            :width 140)))
        (true (tuatara.frontend.fake:fake-frame-showing f "a.txt is in conflict: put it right"))
        (false (tuatara.frontend.fake:fake-frame-showing f "Reverse the changes of"))))
    (kill-buffers-visiting dir)))

(define-test (git note-kept-on-its-commit)
  ;; a note begun on HEAD is written on that commit though another is made meanwhile, and the same commit
  ;; named by its hash finds the note begun, not a second one
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((first (string-trim '(#\Newline) (git-output dir "rev-parse" "HEAD")))
          (begun nil))
      (flet ((note-buffers ()
               (remove-if-not (lambda (b) (tuatara.buffer:buffer-local b 'tuatara.git::git-note-on))
                              tuatara.buffer:*buffers*)))
        (git-session dir "a.txt"
                     (list "T T" (list :until (asking "Note on"))
                           (format nil "~a RET" (key-string "HEAD"))
                           (list :until #'note-buffers)
                           "C-x o T T" (list :until (asking "Note on"))
                           (format nil "~a RET" (key-string first))
                           (list :until (asking-said "begun already"))
                           (lambda () (setf begun (length (note-buffers))))
                           (lambda () (git-output dir "commit" "-q" "--allow-empty" "-m" "Later"))
                           "O n e C-c C-c"
                           (list :until (lambda () (null (note-buffers))))))
        (is eql 1 begun)
        (is string= "One" (string-trim '(#\Newline) (git-output dir "notes" "show" first)))
        (is string= "" (git-output dir "notes" "show" "HEAD"))))))

(define-test (git note-written-in-a-buffer)
  ;; a note on a commit is written in a buffer of its own, as a commit's message is: C-c C-c writes it, its
  ;; note so far there when it is written again, and C-c C-k gives it up
  (with-test-directory (dir)
    (scratch-repository dir)
    (flet ((note-buffer ()
             (find-if (lambda (b) (tuatara.buffer:buffer-local b 'tuatara.git::git-note-on)) tuatara.buffer:*buffers*)))
      (let ((f (git-session dir "a.txt"
                            (list "T T" (list :until (asking "Note on"))
                                  (format nil "~a RET" (key-string "HEAD"))
                                  (list :until #'note-buffer)
                                  "C h e c k e d C-c C-c"
                                  (list :until (lambda () (null (note-buffer))))
                                  "T T" (list :until (asking "Note on"))
                                  (format nil "~a RET" (key-string "HEAD"))
                                  (list :until (lambda () (and (note-buffer)
                                                               (search "Checked"
                                                                       (tuatara.buffer:buffer-string (note-buffer))))))
                                  "M-< C-k C-c C-k"
                                  (list :until (lambda () (null (note-buffer))))))))
        (true (tuatara.frontend.fake:fake-frame-showing f "No note written"))
        (is string= "Checked" (string-trim '(#\Newline) (git-output dir "notes" "show" "HEAD")))))))

(defun git-applies-p (dir how header hunks)
  "True when git applies HOW (GIT-APPLY-ARGUMENTS) the patch of HEADER and HUNKS in the repository DIR; what git
said when not, as a second value."
  (multiple-value-bind (octets ok large said)
      (tuatara.git:run-git (namestring dir) (tuatara.git::git-apply-arguments how)
                           :input (tuatara.git::git-patch header hunks :reverse (not (eq how :stage))) :errors t)
    (declare (ignore octets large))
    (values ok said)))

(define-test (git patches-whatever-the-diff-settings)
  ;; a converter of a file's text (textconv), no lines round the changes, and blank lines written with no space
  ;; leave the patches git is given, and those saved, as they should be
  (let ((job (tuatara.git::make-git-job nil "Reading" nil nil t)))
    (loop for (key value old new) in `(("diff.up.textconv" "tr a-z A-Z <" ,(format nil "abc~%") ,(format nil "abd~%"))
                                       ("diff.context" "0" ,(numbered-lines 8) ,(numbered-lines 8 4))
                                       ("diff.suppressBlankEmpty" "true" ,(format nil "a~%b~%~%~%")
                                                                  ,(format nil "X~%b~%~%~%")))
          do (with-test-directory (dir)
               (scratch-repository dir)
               (git-commit-file dir ".gitattributes" (format nil "*.t diff=up~%") "Attributes")
               (git-commit-file dir "f.t" old "F")
               (put-file (merge-pathnames "f.t" dir) new)
               (git-output dir "config" key value)
               (let* ((top (tuatara.git:repository-top (namestring dir)))
                      (saved (catch 'tuatara.git::git-failed (tuatara.git::git-changes-patch job top)))
                      (diff (tuatara.git::git-read-diff job top :unstaged (list "f.t"))))
                 (multiple-value-bind (ok said) (git-applies-p dir :stage (first diff) (rest diff))
                   (true ok "~a: ~a" key said))
                 (is equal new (git-output dir "show" ":f.t"))
                 (git-output dir "reset" "-q" "--hard")
                 (put-file (merge-pathnames "saved.patch" dir) (tuatara.text:octets-string saved))
                 (git-output dir "apply" (namestring (merge-pathnames "saved.patch" dir)))
                 (is equal new (git-file-text dir "f.t") "~a" key))))))

(define-test (git some-lines-of-a-new-or-deleted-file)
  ;; any one line of a new file is unstaged by itself, and any one of a deletion staged, whatever the file's name
  (let ((job (tuatara.git::make-git-job nil "Reading" nil nil t)))
    (dolist (name (list "n.txt" "a name.txt" (format nil "tab~chere" #\Tab)))
      (dolist (line '(1 2 3))
        (with-test-directory (dir)
          (scratch-repository dir)
          (let ((path (sb-ext:parse-native-namestring (native-in dir name)))
                (top (tuatara.git:repository-top (namestring dir)))
                (rest (format nil "~{n~d~%~}" (remove line '(1 2 3)))))
            (flet ((one-line (section how)
                     (let ((diff (tuatara.git::git-read-diff job top section (list name))))
                       (multiple-value-bind (ok said)
                           (git-applies-p dir how (first diff)
                                          (list (tuatara.git::git-hunk-patch (second diff) :lines (list line)
                                                                                           :reverse (eq how :unstage))))
                         (true ok "~a, line ~d, ~a: ~a" name line how said)))
                     (is equal rest (git-output dir "show" (format nil ":~a" name)))))
              (put-file path (format nil "n1~%n2~%n3~%"))
              (git-output dir "add" name)
              (one-line :staged :unstage)
              (git-output dir "add" name)
              (git-output dir "commit" "-q" "-m" "N")
              (delete-file path)
              (one-line :unstaged :stage))))))))

(define-test (git file-of-another-type-shown-one-way)
  ;; a file that became a link is in two parts, shown the same read alone or with others, and changed whole
  (with-test-directory (dir)
    (scratch-repository dir)
    (delete-file (merge-pathnames "a.txt" dir))
    (sb-posix:symlink "there" (native-in dir "a.txt"))
    (put-file (merge-pathnames "b.txt" dir) "b")
    (let* ((top (tuatara.git:repository-top (namestring dir)))
           (job (tuatara.git::make-git-job nil "Reading" nil nil t))
           (alone (tuatara.git::git-read-diff job top :unstaged (list "a.txt"))))
      (is equal alone (cdr (first (tuatara.git::git-read-diffs job top '(((:unstaged . "a.txt") "a.txt"))))))
      (is equal '("@@ -1 +0,0 @@" "diff --git a/a.txt b/a.txt" "@@ -0,0 +1 @@") (mapcar #'first (rest alone)))
      (true (member "-one" (second alone) :test #'string=))
      (true (member "+there" (fourth alone) :test #'string=))
      (let ((f (git-session dir "b.txt"
                            (list "M-< C-s a . t x t RET TAB"
                                  (list :until (lambda () (search "+there" (tuatara.buffer:buffer-string
                                                                            (git-status-here)))))
                                  "n s" (list :until (asking-said "another type"))))))
        (true f)
        (is equal "" (git-output dir "diff" "--cached" "--name-only"))))))

(define-test (git hunk-in-conflict-refused-before-asking)
  ;; x on a hunk of a file in conflict says so at once, with nothing to answer first
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "checkout" "-q" "-b" "side")
    (git-commit-file dir "a.txt" (format nil "side~%") "Side")
    (git-output dir "checkout" "-q" "main")
    (git-commit-file dir "a.txt" (format nil "mainline~%") "Main")
    (git-output dir "merge" "-q" "side")
    (put-file (merge-pathnames "b.txt" dir) "b")
    (git-session dir "b.txt"
                 (list "M-< C-s b o t h SPC c h RET TAB"
                       (list :until (lambda () (search "@@@" (tuatara.buffer:buffer-string (git-status-here)))))
                       "n x" (list :until (asking-said "a.txt is in conflict"))))))

(defun git-file-text (dir name)
  "The text of the file NAME in the repository DIR, NIL when it is not there."
  (let ((path (merge-pathnames name dir)))
    (and (probe-file path) (alexandria:read-file-into-string path))))

(define-test (git file-git-was-only-told-of-goes-to-the-trash)
  ;; x on a file added with git add -N, or on its one hunk, moves it to the trash, its text kept: the index holds
  ;; none of it to put back
  (dolist (name '("plain.txt" "hunk.txt"))
    (with-test-directory (dir)
      (scratch-repository dir)
      (put-file (merge-pathnames name dir) (format nil "an hour's work~%"))
      (git-output dir "add" "-N" name)
      (git-session dir "a.txt"
                   (append (list (format nil "M-< C-s ~a RET" (key-string name)))
                           (when (string= name "hunk.txt")
                             (list "TAB" (list :until (lambda () (search "+an hour" (tuatara.buffer:buffer-string
                                                                                     (git-status-here)))))
                                   "n"))
                           (list "x" (list :until (asking (format nil "Move to the trash ~a?" name))) "y e s RET"
                                 (list :until (lambda () (null (git-file-text dir name)))))))
      (is equal (format nil "an hour's work~%")
          (git-file-text (concatenate 'string (tuatara.io:home-trash) "files/") name))
      (is equal (format nil "a.txt~%") (git-output dir "ls-files")))))

(define-test (git renamed-in-the-files-alone)
  ;; a file moved and told to git with add -N is a rename not staged: reversed, the new name goes to the trash
  ;; and the old one is back
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "old.txt" (numbered-lines 30) "Old")
    (rename-file (merge-pathnames "old.txt" dir) (merge-pathnames "new.txt" dir))
    (git-output dir "add" "-N" "new.txt")
    (let ((seen nil))
      (git-session dir "a.txt"
                   (list (lambda () (setf seen (tuatara.git::git-state-unstaged (git-state-here))))
                         "M-< C-s n e w . t RET x" (list :until (asking "Move to the trash new.txt?")) "y e s RET"
                         (list :until (lambda () (git-file-text dir "old.txt")))))
      (is equal '(("new.txt" "renamed" "old.txt")) seen)
      (is equal (numbered-lines 30) (git-file-text dir "old.txt"))
      (false (git-file-text dir "new.txt")))))

(define-test (git copy-leaves-its-original-alone)
  ;; x and u on a staged copy (status.renames=copies) leave the file it was copied from, and its changes, alone
  (dolist (key '("u" "x"))
    (with-test-directory (dir)
      (scratch-repository dir)
      (git-output dir "config" "status.renames" "copies")
      (git-commit-file dir "orig.txt" (numbered-lines 50) "Orig")
      (put-file (merge-pathnames "copy.txt" dir) (numbered-lines 50))
      (put-file (merge-pathnames "orig.txt" dir) (format nil "~amine~%" (numbered-lines 50)))
      (git-output dir "add" "copy.txt" "orig.txt")
      (put-file (merge-pathnames "orig.txt" dir) (format nil "~amine~%not staged~%" (numbered-lines 50)))
      (let ((staged nil))
        (git-session dir "a.txt"
                     (append (list (lambda () (setf staged (tuatara.git::git-state-staged (git-state-here))))
                                   (format nil "M-< C-s c o p y . t RET ~a" key))
                             (and (string= key "x")
                                  (list (list :until (asking "Move to the trash copy.txt?")) "y e s RET"))
                             (list (list :until (lambda () (not (search "copy.txt"
                                                                        (git-output dir "diff" "--cached"
                                                                                    "--name-only"))))))))
        (is equal '("copied" "orig.txt") (rest (assoc "copy.txt" staged :test #'string=))))
      (is equal (format nil "~amine~%not staged~%" (numbered-lines 50)) (git-file-text dir "orig.txt"))
      (is equal (format nil "orig.txt~%") (git-output dir "diff" "--cached" "--name-only")))))

(define-test (git staged-file-changed-since-taken-back)
  ;; a new file staged and changed since is unstaged in a repository with no commit yet, and reversed in one with
  (with-test-directory (dir)
    (git-output dir "init" "-q" "-b" "main")
    (trust-test-repository dir)
    (put-file (merge-pathnames "new.txt" dir) "new")
    (git-output dir "add" "new.txt")
    (put-file (merge-pathnames "new.txt" dir) "newer")
    (git-session dir "new.txt"
                 (list "M-< C-s S t a g e d RET u" (list :until (asking-said "nstag"))
                       (list :until (lambda () (string= "" (git-output dir "ls-files"))))))
    (is equal "newer" (git-file-text dir "new.txt")))
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "new.txt" dir) "new")
    (git-output dir "add" "new.txt")
    (put-file (merge-pathnames "new.txt" dir) "newer")
    (git-session dir "a.txt"
                 (list "M-< C-s S t a g e d RET x" (list :until (asking "Move to the trash new.txt?")) "y e s RET"
                       (list :until (lambda () (null (git-file-text dir "new.txt"))))))
    (is equal (format nil "a.txt~%") (git-output dir "ls-files"))))

(define-test (git mixed-reversal-asked-in-full)
  ;; reversing a section of new and changed files says beside the question how many go to the trash; the entries of
  ;; the status are left whole by reading the paths of several
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) "changed")
    (put-file (merge-pathnames "new.txt" dir) "new")
    (git-output dir "add" "a.txt" "new.txt")
    (git-session dir "a.txt"
                 (list "M-< C-s S t a g e d RET x"
                       (list :until (asking "Reverse the changes of 2 files, staged and in the file?"
                                            :details "1 of them is new and moved to the trash"))
                       "y e s RET" (list :until (lambda () (null (git-file-text dir "new.txt"))))
                       (list :until (lambda () (string= "" (git-output dir "status" "--short"))))))
    (is equal (format nil "one~%") (git-file-text dir "a.txt")))
  (let* ((file (list "to" "renamed" "from")) (files (list file (list "b" "modified"))))
    (is equal '("to" "from" "b") (mapcan #'tuatara.git::git-entry-paths files))
    (is equal '("to" "renamed" "from") file)))

(define-test (git file-menu-takes-a-name-not-utf-8)
  ;; the file menu stages and deletes a file whose name is not UTF-8, as the status does
  (with-test-directory (dir)
    (scratch-repository dir)
    (uiop:run-program (list "sh" "-c" "cd \"$1\" && echo x > \"$(printf 'caf\\351.txt')\"" "sh" (namestring dir)))
    (flet ((tracked () (length (remove "" (uiop:split-string (git-output dir "ls-files") :separator '(#\Newline))
                                       :test #'string=))))
      (git-session dir "a.txt"
                   (list "M-< C-s c a f RET M-x g i t - s t a g e - f i l e RET"
                         (list :until (lambda () (= 2 (tracked))))
                         (list :until (lambda () (tuatara.git::git-state-staged (git-state-here))))
                         "M-< C-s c a f RET M-x g i t - d e l e t e - f i l e RET" (list :until (asking "Delete"))
                         "y e s RET" (list :until (lambda () (= 1 (tracked))))))
      (is equal (format () "a.txt~%") (git-output dir "ls-files")))))

(define-test (git submodule-from-a-directory-not-taken)
  ;; a directory of this computer that a repository's .gitmodules names is not cloned, with pull too once its
  ;; settings have every command go into submodules; one you name yourself is
  (with-test-directory (dir)
    (let ((outer (merge-pathnames "outer/" dir)) (private (merge-pathnames "private/" dir)))
      (dolist (repo (list outer private))
        (ensure-directories-exist repo)
        (scratch-repository repo))
      (git-output outer "-c" "protocol.file.allow=always" "submodule" "add" "-q" (namestring private) "lib")
      (git-output outer "commit" "-q" "-m" "With lib")
      (let ((clone (merge-pathnames "clone/" dir)))
        (git-output dir "clone" "-q" (namestring outer) (namestring clone))
        (let ((top (tuatara.git:repository-top (namestring clone))))
          (flet ((run (&rest arguments)
                   (nth-value 1 (tuatara.git::call-with-git-environment
                                 '(:network) top arguments
                                 (lambda (environment)
                                   (tuatara.git::git-job-try nil top arguments :environment environment))))))
            (false (run "submodule" "update" "--init" "--recursive"))
            (false (probe-file (merge-pathnames "lib/a.txt" clone)))
            (true (run "fetch"))
            (true (run "submodule" "add" (namestring private) "mine"))
            (true (probe-file (merge-pathnames "mine/a.txt" clone)))
            (flet ((into-p (&rest words) (and (tuatara.git::git-into-submodules-p top words) t)))
              (is equal '(t t t nil nil nil nil)
                  (mapcar (lambda (words) (apply #'into-p words))
                          '(("submodule" "--quiet" "update") ("clone" "--recurse-submodules" "x")
                            ("-c" "submodule.recurse=true" "pull") ("pull") ("fetch" "--recurse-submodules=no")
                            ("submodule" "--quiet" "add" "x") ("clone" "--" "--recursive")))))))))))

(define-test (git typed-command-opens-no-editor)
  ;; a command typed that would open an editor fails at once, saying where a message is written, unless it names
  ;; the editor itself
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) "more")
    (with-environment-variable ("EDITOR" "sleep 20; true")
      (git-session dir "a.txt"
                   (list "M-x g i t - r u n - c o m m a n d RET" (list :until (asking "Run git"))
                         "c o m m i t SPC - a RET" (list :until (asking-said "no editor opens")))))
    (is equal '("First") (git-log-subjects dir)))
  (false (tuatara.git::git-no-editor-environment '("-c" "sequence.editor=true" "rebase" "-i" "main"))))

(define-test (git commands-reaching-a-server-with-options-before)
  (flet ((reaches (&rest words) (and (tuatara.git::git-reaches-server-p words) t)))
    (dolist (words '(("remote" "-v" "update") ("remote" "add" "-f" "x" "y") ("remote" "add" "--fetch" "x" "y")
                     ("archive" "--remote=x" "main") ("archive" "--remote" "x" "main") ("maintenance" "run")))
      (true (apply #'reaches words) "~s" words))
    (dolist (words '(("remote" "-v") ("remote" "add" "--no-tags" "x" "y") ("archive" "main")))
      (false (apply #'reaches words) "~s" words))))

(define-test (git commit-on-the-line-offered-whatever-its-branch)
  ;; A A in the log of another branch offers the commit on the line, not HEAD
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "checkout" "-q" "-b" "other")
    (git-commit-file dir "b.txt" "b" "Wanted")
    (git-output dir "checkout" "-q" "main")
    (git-commit-file dir "c.txt" "c" "Newest")
    (git-session dir "a.txt"
                 (list "M-x g i t - l o g - o t h e r RET" (list :until (asking "")) "C-a C-k o t h e r RET"
                       (list :until (lambda () (search "Wanted" (tuatara.buffer:buffer-string
                                                                 (tuatara.command:current-buffer)))))
                       "M-< C-s W a n t e d RET M-x g i t - c h e r r y - p i c k RET"
                       (list :until (asking "Wanted")) "RET"
                       (list :until (lambda () (equal "Wanted" (first (git-log-subjects dir)))))))
    (is equal '("Wanted" "Newest" "First") (git-log-subjects dir))))

(define-test (git revisions-on-a-branch-with-no-commit)
  ;; on a branch with no commit the other branches are offered, and no HEAD; a revision may hold spaces
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "checkout" "-q" "--orphan" "bare")
    (let ((job (tuatara.git::make-git-job nil "Reading" nil nil t))
          (top (tuatara.git:repository-top (namestring dir))))
      (multiple-value-bind (candidates default) (tuatara.git::git-revision-candidates job top nil nil)
        (is equal '("main") (mapcar #'tuatara.command:candidate-string candidates))
        (is equal "main" (tuatara.command:candidate-string default)))
      (is equal '() (tuatara.git::git-revision-candidates job top nil t))))
  (true (tuatara.git::git-revision-p "HEAD@{2 days ago}"))
  (true (tuatara.git::git-revision-p ":/a subject"))
  (dolist (text (list "" " " "-x" " -x" (format nil "a~%b")))
    (false (tuatara.git::git-revision-p text) "~s" text)))

(define-test (git revision-with-spaces-taken-whole)
  ;; what is typed for a revision is given to git as it was typed
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "b.txt" "b" "Add the b file")
    (git-commit-file dir "c.txt" "c" "Last")
    (git-session dir "a.txt"
                 (list "T T" (list :until (asking "Note on"))
                       (format nil "~a C-j" (key-string ":/Add the b"))
                       (list :until (lambda ()
                                      (find-if (lambda (b) (tuatara.buffer:buffer-local b 'tuatara.git::git-note-on))
                                               tuatara.buffer:*buffers*)))
                       "s e e n C-c C-c"
                       (list :until (lambda () (search "seen" (git-output dir "notes" "show" "HEAD~1"))))))
    (true (search "seen" (git-output dir "notes" "show" "HEAD~1")))
    ;; a name of no commit is said to be none
    (git-session dir "a.txt"
                 (list "T T" (list :until (asking "Note on")) "n o n e C-j" (list :until (asking-said "No commit none"))))))

(define-test (git rebase-list-carried-out-again)
  ;; a list git refused at first (changes in the files) is there to carry out once they are put away; one git
  ;; stopped at a conflict is gone, its rebase under way
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "b.txt" "b" "Add B")
    (git-commit-file dir "c.txt" "c" "Add C")
    (flet ((todo () (git-buffer-named "*git rebase:"))
           (drop-b ()
             (let* ((buffer (git-buffer-named "*git rebase:"))
                    (at (search "pick" (tuatara.buffer:buffer-string buffer))))
               (tuatara.buffer:buffer-replace buffer at (+ at 4) "drop"))))
      (git-session dir "a.txt"
                   (list "~ R i" (list :until (asking "Rebase the commits after")) "F i r s t RET"
                         (list :until #'todo) #'drop-b
                         (lambda () (put-file (merge-pathnames "c.txt" dir) "dirty"))
                         "C-c C-c" (list :until (asking-said "cannot rebase"))
                         (lambda () (true (todo)) (git-output dir "checkout" "-q" "c.txt"))
                         "C-c C-c" (list :until (asking-said "Rebased as the list said"))))
      (is equal '("Add C" "First") (git-log-subjects dir))
      (git-commit-file dir "c.txt" "c2" "Change C")
      (git-session dir "a.txt"
                   (list "~ R i" (list :until (asking "Rebase the commits after")) "F i r s t RET"
                         (list :until #'todo) #'drop-b
                         "C-c C-c" (list :until (asking-said "ould not apply"))
                         (lambda () (false (todo)))))
      (true (search "rebase in progress" (git-output dir "status"))))))

(define-test (git reword-to-nothing-refused)
  ;; a reworded commit given no subject is refused before git begins, the list kept
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "b.txt" "b" "Add B")
    (flet ((todo () (git-buffer-named "*git rebase:")))
      (git-session dir "a.txt"
                   (list "~ R i" (list :until (asking "Rebase the commits after")) "F i r s t RET"
                         (list :until #'todo)
                         (lambda ()
                           (let ((at (search "pick" (tuatara.buffer:buffer-string (todo)))))
                             (tuatara.buffer:buffer-replace (todo) at (+ at 4) "reword")))
                         "C-c C-c" (list :until (asking "New subject of")) "C-a C-k RET"
                         (list :until (asking-said "no subject: nothing was rebased"))
                         (lambda () (true (todo))))))
    (is equal '("Add B" "First") (git-log-subjects dir))
    (false (search "rebase in progress" (git-output dir "status")))))

(define-test (git stash-asked-about-the-one-dropped)
  ;; a stash made while the question to drop one is open takes its name: neither is dropped, which is said
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) "old")
    (git-output dir "stash" "push" "-q" "-m" "Old stash")
    (git-session dir "a.txt"
                 (list "M-x g i t - s t a s h - d r o p RET" (list :until (asking "Drop stash (default")) "RET"
                       (list :until (asking "Drop stash@"))
                       (lambda ()
                         (put-file (merge-pathnames "a.txt" dir) "new")
                         (git-output dir "stash" "push" "-q" "-m" "Newer stash"))
                       "y e s RET" (list :until (asking-said "another stash now"))))
    (is = 2 (length (remove "" (uiop:split-string (git-output dir "stash" "list") :separator '(#\Newline))
                            :test #'string=)))))

(define-test (git ended-in-time-once-git-itself-has-ended)
  ;; a program git started that holds its output open after git has ended is ended at git's time, and one that
  ;; left git's process group is read no longer
  (dolist (script '("sleep 8 & exit 0" "setsid sleep 8 & exit 0"))
    (let ((start (get-internal-real-time)) (timed-out (list nil)))
      (false (nth-value 1 (tuatara.git::run-git-process (list "/bin/sh" "-c" script) nil
                                                        :seconds 1 :timed-out timed-out :errors t)))
      (true (car timed-out) "~a" script)
      (true (< (tuatara.runtime:seconds-since start) 5) "~a took ~,1f s" script
            (tuatara.runtime:seconds-since start)))))

(define-test (git submodule-path-ending-in-brackets)
  ;; git says nothing after the path of one it cannot describe: brackets .gitmodules has are the path's own
  (is equal '(("lib (old)" "as recorded") ("plain" "as recorded") ("lib (old)" "as recorded"))
      (tuatara.git::parse-git-submodules
       (format nil " 0123456789abcdef lib (old)~% 0123456789abcdef plain (v1)~% 0123456789abcdef lib (old) (v2)~%")
       '("lib (old)" "plain"))))

(define-test (git changes-saved-write-no-object)
  ;; saving the changes as a patch puts nothing among the repository's objects
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "new.txt" dir) (format nil "fresh~%"))
    (let ((before (git-output dir "count-objects"))
          (patch (catch 'tuatara.git::git-failed
                   (tuatara.git::git-changes-patch nil (tuatara.git:repository-top (namestring dir))))))
      (true (search "+fresh" (tuatara.text:octets-string patch)))
      (is equal before (git-output dir "count-objects")))))

(define-test (git keys-said-as-bound)
  ;; the keys a status and the git menus speak of are those bound now
  (let ((map tuatara.git::*git-status-keymap*)
        (tuatara.command:*current-buffer* (tuatara.buffer:make-buffer "keys")))
    (flet ((moved (from to command)
             (tuatara.command:define-key map from nil)
             (tuatara.command:define-key map to command)))
      (unwind-protect
           (progn (moved "c" "<f9>" 'tuatara.git::git-commit-menu)
                  (moved "~" "<f8>" 'tuatara.git::git-toggle-full-menus)
                  (is equal "<f9> c" (tuatara.git::git-commit-keys))
                  (true (search "<f8> in the status" (tuatara.git::git-menu-note
                                                     (tuatara.command::menu-named 'tuatara.git::git-merge-menu)))))
        (moved "<f9>" "c" 'tuatara.git::git-commit-menu)
        (moved "<f8>" "~" 'tuatara.git::git-toggle-full-menus))
      (is equal "c c" (tuatara.git::git-commit-keys)))))

(defun git-text-lines (text)
  "The lines of TEXT, each with the newline ending it when it has one."
  (loop with start = 0
        while (< start (length text))
        collect (let ((end (position #\Newline text :start start)))
                  (prog1 (subseq text start (if end (1+ end) (length text)))
                    (setf start (if end (1+ end) (length text)))))))

(defun text-with-changes (text hunks chosen reverse)
  "TEXT, the one before HUNKS (after them with REVERSE), with the changes CHOSEN of them made (undone with REVERSE):
a list for each hunk of the numbers of its lines, :ALL for every one, NIL for none. A line that ends TEXT with no
newline has one put after it when another line follows it."
  (let ((rest (git-text-lines text)) (at 1) (out '()))
    (loop for hunk in hunks
          for lines in chosen
          do (multiple-value-bind (old-start old-count new-start new-count) (tuatara.git::git-hunk-range hunk)
               (let ((start (if reverse new-start old-start)) (count (if reverse new-count old-count)))
                 (loop repeat (- (if (zerop count) (1+ start) start) at) do (push (pop rest) out) (incf at))))
             (loop for (l next) on (rest hunk)
                   for i from 1
                   for sign = (char l 0)
                   for taken = (or (eq lines :all) (member i lines))
                   for line = (if (and next (char= (char next 0) #\\)) (subseq l 1) (format nil "~a~%" (subseq l 1)))
                   do (cond ((char= sign #\\))
                            ;; a line TEXT has: kept unless the change takes it away
                            ((or (char= sign #\Space) (char= sign (if reverse #\+ #\-)))
                             (pop rest)
                             (incf at)
                             (when (or (char= sign #\Space) (not taken)) (push line out)))
                            (taken (push line out)))))
    (loop for (line . more) on (append (nreverse out) rest)
          collect (if (and more (not (find #\Newline line))) (format nil "~a~%" line) line) into lines
          finally (return (format nil "~{~a~}" lines)))))

(define-test (git hunks-go-where-they-were-taken-from)
  ;; some hunks, or some of their lines, of a file whose text repeats are staged, unstaged and reversed in their own
  ;; place, not in another part that reads the same, a last line with no newline joined to none
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((*random-state* (sb-ext:seed-random-state 24))
          (job (tuatara.git::make-git-job nil "Reading" nil nil t))
          (top (tuatara.git:repository-top (namestring dir)))
          (path (merge-pathnames "r.txt" dir))
          (tried 0))
      (labels ((ended (lines)
                 (let ((text (format nil "~{~a~%~}" lines)))
                   (if (zerop (random 3)) (string-right-trim '(#\Newline) text) text)))
               (changed (lines rate)
                 (loop for line in lines
                       append (if (plusp (random rate))
                                  (list line)
                                  (ecase (random 4)
                                    (0 '())
                                    (1 (list line line))
                                    (2 (list "new" line))
                                    (3 (list line "  x" "end"))))))
               (some-lines (hunk)
                 (or (loop for l in (rest hunk)
                           for i from 1
                           when (and (find (char l 0) "+-") (zerop (random 2))) collect i)
                     :all))
               (try (old new how)
                 (put-file path old)
                 (git-output dir "add" "r.txt")
                 (git-output dir "commit" "-q" "--allow-empty" "-m" "Old")
                 (put-file path new)
                 (when (member how '(:unstage :reverse-staged)) (git-output dir "add" "r.txt"))
                 (let* ((reverse (not (eq how :stage)))
                        (diff (tuatara.git::git-read-diff job top (if (member how '(:stage :reverse)) :unstaged :staged)
                                                          (list "r.txt")))
                        (hunks (rest diff))
                        (chosen (loop for hunk in hunks
                                      collect (case (random 3) (0 nil) (1 :all) (t (some-lines hunk)))))
                        (patches (loop for hunk in hunks
                                       for lines in chosen
                                       when lines
                                         collect (tuatara.git::git-hunk-patch
                                                  hunk :lines (if (eq lines :all) '() lines) :reverse reverse))))
                   (when patches
                     (incf tried)
                     (multiple-value-bind (ok said) (git-applies-p dir how (first diff) patches)
                       (true ok "~a: ~a" how said))
                     (is string= (text-with-changes (if reverse new old) hunks chosen reverse)
                         (if (member how '(:stage :unstage))
                             (git-output dir "show" ":r.txt")
                             (git-file-text dir "r.txt"))
                         "~a ~s of ~s" how chosen hunks)))))
        (dolist (how '(:stage :unstage :reverse :reverse-staged))
          (dotimes (round 40)
            (let ((old (if (evenp round)
                           (loop repeat 25 append (list "begin" "  x" "end"))
                           (loop repeat (1+ (random 6)) collect (format nil "w~d" (random 3))))))
              (try (ended old) (ended (changed old (if (evenp round) 12 2))) how)))))
      (true (> tried 80) "only ~d tried" tried))))

(define-test (git hunk-alone-leaves-the-name-and-mode)
  ;; a hunk of a file renamed, or made executable, too is staged, unstaged or reversed without that
  (dolist (name '("new.txt" "a new name.txt"))
    (with-test-directory (dir)
      (scratch-repository dir)
      (git-commit-file dir "old.txt" (numbered-lines 40) "Old")
      (let ((job (tuatara.git::make-git-job nil "Reading" nil nil t))
            (top (tuatara.git:repository-top (namestring dir)))
            (new (numbered-lines 40 5 30)))
        (flet ((hunk-alone (section how &rest paths)
                 (let ((diff (tuatara.git::git-read-diff job top section paths)))
                   (is = 3 (length diff))
                   (multiple-value-bind (ok said) (git-applies-p dir how (first diff) (list (second diff)))
                     (true ok "~a: ~a" how said)))))
          (git-output dir "mv" "old.txt" name)
          (put-file (merge-pathnames name dir) new)
          (git-output dir "add" name)
          (hunk-alone :staged :unstage name "old.txt")
          (is string= (format nil "R  old.txt -> ~a~%" (if (find #\Space name) (format nil "~s" name) name))
              (substitute #\Space #\M (git-output dir "status" "--short")))
          (is string= (numbered-lines 40 30) (git-output dir "show" (format nil ":~a" name)))
          (git-output dir "add" name)
          (hunk-alone :staged :reverse-staged name "old.txt")
          (false (probe-file (merge-pathnames "old.txt" dir)))
          (is string= (numbered-lines 40 30) (git-file-text dir name))
          ;; and a mode
          (git-output dir "commit" "-q" "-m" "Renamed")
          (put-file (merge-pathnames name dir) (numbered-lines 40 5 20 30))
          (sb-posix:chmod (native-in dir name) #o755)
          (hunk-alone :unstaged :stage name)
          (true (search "100644" (git-output dir "ls-files" "-s" "--" name)))
          (git-output dir "reset" "-q")
          (hunk-alone :unstaged :reverse name)
          (is = #o755 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (native-in dir name))))))))))

(defun git-hash (dir revision)
  "The hash REVISION names in the repository DIR."
  (string-trim '(#\Newline) (git-output dir "rev-parse" revision)))

(defun git-rebased-by-list (dir base lines &key subjects (head (list "main" (git-hash dir "HEAD") '())))
  "What stopped a rebase of the repository DIR after BASE as LINES say, SUBJECTS and HEAD as GIT-REBASE-BY-LIST
takes them; NIL when it went through."
  (let ((said (catch 'tuatara.git::git-failed
                (nth-value 1 (tuatara.git::git-rebase-by-list
                              (tuatara.git::make-git-job nil "Rebasing" nil nil t)
                              (tuatara.git:repository-top (namestring dir)) lines subjects (list base) head)))))
    said))

(define-test (git rebase-list-of-another-head-refused)
  ;; a list carried out once a commit was made, or another branch checked out, is refused: what it does not name
  ;; would be lost
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "b.txt" "b" "Add B")
    (git-commit-file dir "c.txt" "c" "Add C")
    (flet ((todo () (git-buffer-named "*git rebase:")))
      (git-session dir "a.txt"
                   (list "~ R i" (list :until (asking "Rebase the commits after")) "F i r s t RET"
                         (list :until #'todo)
                         (lambda () (git-commit-file dir "d.txt" "d" "Made meanwhile"))
                         "C-c C-c" (list :until (asking-said "HEAD is at another commit now"))
                         (lambda ()
                           (true (todo))
                           (git-output dir "reset" "-q" "--hard" "HEAD~1")
                           (git-output dir "checkout" "-q" "-b" "other"))
                         "C-c C-c" (list :until (asking-said "main is no longer checked out"))
                         (lambda () (true (todo)) (git-output dir "checkout" "-q" "main"))
                         "C-c C-c" (list :until (asking-said "Rebased as the list said")))))
    (is equal '("Add C" "Add B" "First") (git-log-subjects dir))))

(define-test (git skipped-reword-changes-no-other-commit)
  ;; a commit to reword that conflicts and is skipped leaves the one before it its message; put right and gone on
  ;; with, it has the new one
  (dolist (step '("--skip" "--continue"))
    (with-test-directory (dir)
      (scratch-repository dir)
      (git-commit-file dir "x.txt" "base" "Base")
      (git-commit-file dir "keep.txt" "keep" "Keep me")
      (git-commit-file dir "x.txt" "two" "Two")
      (git-commit-file dir "x.txt" "three" "Three")
      (let ((three (git-hash dir "HEAD")))
        (true (git-rebased-by-list dir "HEAD~3"
                                   (list (format nil "pick ~a" (git-hash dir "HEAD~2")) (format nil "reword ~a" three))
                                   :subjects (list (list three "Said anew"))))
        (put-file (merge-pathnames "x.txt" dir) "three")
        (git-output dir "add" "x.txt")
        (uiop:run-program (list "env" "GIT_EDITOR=true" "git" "-C" (namestring dir) "rebase" step)
                          :ignore-error-status t)
        (is equal (append (and (string= step "--continue") (list "Said anew")) (list "Keep me" "Base" "First"))
            (git-log-subjects dir))
        (false (search "rebase in progress" (git-output dir "status")))))))

(define-test (git skip-asks-before-changes-are-lost)
  ;; skipping at a stop to edit asks when a file git tracks was changed, naming it, and with no leaves it
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "b.txt" "b" "Add B")
    (git-commit-file dir "c.txt" "c" "Add C")
    (git-rebased-by-list dir "HEAD~2" (list (format nil "edit ~a" (git-hash dir "HEAD~1"))
                                            (format nil "pick ~a" (git-hash dir "HEAD"))))
    (put-file (merge-pathnames "a.txt" dir) "an hour of work")
    (flet ((under-way-p () (search "rebase in progress" (git-output dir "status"))))
      (git-session dir "a.txt"
                   (list "~ R s" (list :until (asking "Skip this commit?"))
                         "n o RET" (list :wait 0.2)
                         (lambda ()
                           (true (under-way-p))
                           (is string= "an hour of work" (git-file-text dir "a.txt")))
                         "R s" (list :until (asking "Skip this commit?"))
                         "y e s RET" (list :until (lambda () (not (under-way-p)))))))
    (is equal '("Add C" "Add B" "First") (git-log-subjects dir))
    ;; what a cherry-pick's skip leaves alone is not named
    (put-file (merge-pathnames "b.txt" dir) "mine")
    (let ((job (tuatara.git::make-git-job nil "Reading" nil nil t))
          (top (tuatara.git:repository-top (namestring dir))))
      (is equal '("b.txt") (tuatara.git::git-files-skip-resets job top "rebase"))
      (is equal '() (tuatara.git::git-files-skip-resets job top "cherry-pick"))
      (git-output dir "add" "b.txt")
      (is equal '("b.txt") (tuatara.git::git-files-skip-resets job top "cherry-pick"))
      ;; what is staged alone is lost too: its file put back on disk, or gone there
      (put-file (merge-pathnames "b.txt" dir) "b")
      (put-file (merge-pathnames "gone.txt" dir) "gone")
      (git-output dir "add" "gone.txt")
      (delete-file (merge-pathnames "gone.txt" dir))
      (put-file (merge-pathnames "c.txt" dir) "mine")
      (is equal '("b.txt" "c.txt" "gone.txt") (tuatara.git::git-files-skip-resets job top "rebase")))))

(define-test (git rebase-list-moving-another-branch-refused)
  ;; a list that moves a branch below along (rebase.updateRefs) is refused once a commit was made on that branch
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "b.txt" "b" "Add B")
    (git-output dir "branch" "lower")
    (git-commit-file dir "c.txt" "c" "Add C")
    (git-output dir "config" "rebase.updateRefs" "true")
    (let ((was (git-hash dir "lower")) (work nil))
      (flet ((todo () (git-buffer-named "*git rebase:")))
        (git-session dir "a.txt"
                     (list "~ R i" (list :until (asking "Rebase the commits after")) "F i r s t RET"
                           (list :until #'todo)
                           (lambda ()
                             (true (search "update-ref refs/heads/lower" (tuatara.buffer:buffer-string (todo))))
                             (setf work (string-trim '(#\Newline) (git-output dir "commit-tree" "-m" "Work on lower"
                                                                               "-p" "lower" "lower^{tree}")))
                             (git-output dir "branch" "-f" "lower" work))
                           "C-c C-c" (list :until (asking-said "lower is at another commit now"))
                           (lambda ()
                             (true (todo))
                             (is string= work (git-hash dir "lower"))
                             (git-output dir "branch" "-f" "lower" was))
                           "C-c C-c" (list :until (asking-said "Rebased as the list said"))))))))

(define-test (git rebase-list-read-changes-nothing)
  ;; reading the list with changes to be put aside leaves what is staged staged, a file staged and changed again
  ;; both ways, and the subjects are the commits' own whatever rebase.instructionFormat says
  (dolist (setting '(nil "rebase.autoStash"))
    (with-test-directory (dir)
      (scratch-repository dir)
      (git-commit-file dir "b.txt" "b" "Add B")
      (git-commit-file dir "c.txt" "c" "Add C")
      (put-file (merge-pathnames "b.txt" dir) "staged")
      (git-output dir "add" "b.txt")
      (put-file (merge-pathnames "b.txt" dir) "staged and more")
      (git-output dir "config" "rebase.instructionFormat" "%an: %s")
      (when setting (git-output dir "config" setting "true"))
      (git-session dir "a.txt"
                   (list "~ R" (if setting "i" "- A i")
                         (list :until (asking "Rebase the commits after")) "F i r s t RET"
                         (list :until (lambda () (git-buffer-named "*git rebase:")))
                         (lambda ()
                           (let ((list (tuatara.buffer:buffer-string (git-buffer-named "*git rebase:"))))
                             (true (search "Add B" list))
                             (true (search "Add C" list))
                             (false (search "Test: " list))))
                         "C-c C-k"))
      (is string= "staged" (git-output dir "show" ":b.txt"))
      (is string= "staged and more" (git-file-text dir "b.txt"))
      (is string= (format nil "MM b.txt~%") (git-output dir "status" "--short"))
      (is string= "" (git-output dir "stash" "list")))))

(define-test (git amends-the-commit-it-was-begun-for)
  ;; an amend finished once another commit was made changes neither, its message kept
  (with-test-directory (dir)
    (scratch-repository dir)
    (flet ((message-buffer () (tuatara.git::git-buffer-of (tuatara.git:repository-top (namestring dir))
                                                          'tuatara.defaults::git-commit-mode)))
      (git-session dir "a.txt"
                   (list "c a" (list :until #'message-buffer)
                         "A n e w SPC" (lambda () (git-commit-file dir "b.txt" "b" "Made meanwhile"))
                         "C-c C-c" (list :until (asking-said "HEAD is at another commit now"))
                         (lambda () (true (message-buffer)) (git-output dir "reset" "-q" "--hard" "HEAD~1"))
                         "C-c C-c" (list :until (lambda () (null (message-buffer)))))))
    (is equal '("Anew First") (git-log-subjects dir))))

(define-test (git reset-moves-the-branch-asked-about)
  ;; a branch reset while another was checked out as the question waited: neither is moved
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-commit-file dir "b.txt" "b" "Add B")
    (git-output dir "tag" "start" "HEAD~1")
    (git-session dir "a.txt"
                 (list "M-x g i t - b r a n c h - r e s e t RET" (list :until (asking "Reset branch")) "RET"
                       (list :until (asking "Reset main to:")) (format nil "~a RET" (key-string "HEAD~1"))
                       (list :until (asking "Move main to"))
                       (lambda () (git-output dir "checkout" "-q" "-b" "other"))
                       "y e s RET" (list :until (asking-said "main is no longer checked out"))))
    (is string= (git-hash dir "main") (git-hash dir "other"))
    (is equal '("Add B" "First") (git-log-subjects dir))))

(define-test (git watched-directories-whatever-their-names)
  ;; the directories a repository is watched by are found where a directory's name holds [, a backslash, * or ?
  (with-test-directory (dir)
    (dolist (name (list "br[ack" "back\\slash" "st*r" "q?x"))
      (let ((directory (concatenate 'string (native-in dir name) "/.git/")))
        (tuatara.io:ensure-directories directory)
        (is equal (list directory)
            (tuatara.git::git-directories-of (list (concatenate 'string directory "HEAD")
                                                   (concatenate 'string directory "refs/heads"))))))))

(define-test (git point-in-a-log-is-on-no-file)
  ;; the commands that take point's file, stash or submodule find none on a log's line, and do not fail
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((seen '()))
      (git-session dir "a.txt"
                   (list "L L" (list :until (lambda ()
                                              (typep (tuatara.modes:buffer-major-mode (tuatara.command:current-buffer))
                                                     'tuatara.git::git-log-mode)))
                         (list :wait 0.2)
                         (lambda ()
                           (let ((top (tuatara.git::git-here)))
                             (setf seen (list (and (tuatara.git::git-commit-at-point) t)
                                              (tuatara.git::git-file-here top)
                                              (tuatara.git::git-stash-at-point)
                                              (tuatara.git::git-entry-at :submodule)))))))
      (is equal '(t nil nil nil) seen))))

(define-test (git one-list-of-references-a-repository)
  ;; y pressed twice shows the list there is, read again
  (with-test-directory (dir)
    (scratch-repository dir)
    (labels ((references-p (buffer)
               (typep (tuatara.modes:buffer-major-mode buffer) 'tuatara.git::git-refs-mode))
             (lists () (remove-if-not #'references-p (test-buffers)))
             (says (words)
               (lambda ()
                 (let ((buffer (tuatara.command:current-buffer)))
                   (and (references-p buffer) (search words (tuatara.buffer:buffer-string buffer)))))))
      (git-session dir "a.txt"
                   (list "~ y" (list :until (says "main"))
                         (lambda () (git-output dir "branch" "kakapo"))
                         "M-x g i t - s h o w - r e f s RET" (list :until (says "kakapo"))
                         (lambda () (is = 1 (length (lists)))))))))

(define-test (git nothing-ignored-where-only-looked-at)
  ;; a repository answered look only as the command asks has no pattern written into it, by git or by the editor
  (with-test-directory (dir)
    (scratch-repository dir :trusted nil)
    (let ((tuatara.defaults::*modal-editing* nil))
      (with-untrusted-directories ('("/"))
        (unwind-protect
             (auto-save-session
              (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "a.txt")))
                    "M-x g i t - i g n o r e - s h a r e d RET"
                    (list :until (lambda () (asking-p "Trust"))) (list :wait 0.1) "l"
                    (list :until (asking-said "git-ignore-shared is not run"))
                    (lambda ()
                      (tuatara.git::git-add-ignore-pattern (native-in dir ".gitignore") "x"
                                                           (tuatara.git:repository-top (namestring dir))))
                    (list :until (asking-said "nothing written")))
              :width 160)
          (tuatara.defaults::state-list-drop tuatara.defaults::*look-only*
                                             (list (tuatara.defaults::real-directory (namestring dir)))))))
    (false (probe-file (merge-pathnames ".gitignore" dir)))))

(define-test (git stash-shown-is-the-one-on-the-line)
  ;; RET on a stash shows that one, though another was made since the status was read and has its name
  (with-test-directory (dir)
    (scratch-repository dir)
    (flet ((stash (text)
             (put-file (merge-pathnames "a.txt" dir) (format nil "~a~%" text))
             (git-output dir "stash" "push" "-q" "-m" text)))
      (stash "older")
      (let ((tuatara-user:*git-watch-seconds* nil))
        (git-session dir "a.txt"
                     (list "M-< C-s s t a s h @ RET" (lambda () (stash "newer")) "RET"
                           (list :until (lambda () (git-buffer-named "*git stash@{0}*")))
                           (lambda ()
                             (true (search "+older" (tuatara.buffer:buffer-string
                                                     (git-buffer-named "*git stash@{0}*")))))))))))

(define-test (git submodule-removed-whole-or-not)
  ;; a submodule git refuses to remove, .gitmodules being changed, keeps its files; once that is staged it goes
  (with-test-directory (outside)
    (with-test-directory (dir)
      (scratch-repository outside)
      (scratch-repository dir)
      (git-output dir "-c" "protocol.file.allow=always" "submodule" "add" "-q" (namestring outside) "lib")
      (git-output dir "commit" "-q" "-m" "Lib")
      (with-open-file (out (merge-pathnames ".gitmodules" dir) :direction :output :if-exists :append)
        (format out "# mine~%"))
      (flet ((remove-it (until)
               (list "M-x g i t - s u b m o d u l e - r e m o v e RET" (list :until (asking "Remove submodule")) "RET"
                     (list :until (asking "Remove the submodule lib")) "y e s RET" (list :until until))))
        (git-session dir "a.txt"
                     (append (remove-it (asking-said "stage your changes to .gitmodules"))
                             (list (lambda ()
                                     (true (probe-file (merge-pathnames "lib/a.txt" dir)))
                                     (git-output dir "add" ".gitmodules")))
                             (remove-it (asking-said "Removed the submodule lib")))))
      (false (probe-file (merge-pathnames "lib/a.txt" dir))))))

(define-test (git directory-history-pages-meet)
  ;; a commit made between two pages of a directory's history is in neither, and none is given twice
  (with-test-directory (dir)
    (scratch-repository dir)
    (dolist (name '("B" "C" "D")) (git-commit-file dir "a.txt" name name))
    (let ((job (tuatara.git::make-git-job nil "Reading" nil nil t))
          (top (tuatara.git:repository-top (namestring dir))))
      (flet ((subjects (revisions) (map 'list #'tuatara.git::git-commit-subject revisions)))
        (multiple-value-bind (first from) (tuatara.git::git-directory-history-page job top "." 0 2)
          (is equal '("D" "C") (subjects first))
          (git-commit-file dir "a.txt" "E" "E")
          (multiple-value-bind (second more) (tuatara.git::git-directory-history-page job top "." 2 2 from)
            (is equal '("B" "First") (subjects second))
            (false more)))))))

;; what a play of recorded keys does in the status

(defun changed-files-played (keys &key first-line others (count 4) new branches)
  "Play KEYS in the status of a repository whose files p1 to pN, COUNT of them, are
changed (or, with NEW, not tracked), and which has BRANCHES too, point on the first;
the git command OTHERS, a list, is run in it by another program once git has begun with
the first work. Returns the files whose change is still there, what is staged, and what
was said."
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((names (loop for i from 1 to count collect (format nil "p~d" i))) (said nil) (status nil) (playing nil))
      (dolist (name names) (put-file (merge-pathnames name dir) (format nil "first~%")))
      (unless new
        (git-output dir "add" ".")
        (git-output dir "commit" "-q" "-m" "Files")
        (dolist (branch branches) (git-output dir "branch" branch))
        (dolist (name names) (put-file (merge-pathnames name dir) (format nil "changed~%"))))
      (sb-int:encapsulate 'tuatara.git::git-job-octets 'others
                          (lambda (inner job top arguments &rest more)
                            (when (and others playing)
                              (apply #'git-output dir (shiftf others nil)))
                            (apply inner job top arguments more)))
      (unwind-protect
           (git-session dir "a.txt"
                        (list (format nil "M-< C-s ~a RET C-a" (or first-line "p 1"))
                              (lambda ()
                                (setf playing t)
                                (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-status keys))
                              (format nil "M-x ~a RET" (rimu-typed "test-recorded-status"))
                              (lambda () (setf said (session-message tuatara.command:*editor*)))
                              (list :until (lambda ()
                                             (notany #'tuatara.git::git-job-p tuatara.runtime:*jobs*)))))
        (sb-int:unencapsulate 'tuatara.git::git-job-octets 'others))
      (setf status (uiop:split-string (string-right-trim '(#\Newline) (git-output dir "status" "--porcelain"))
                                      :separator '(#\Newline)))
      (values (loop for name in names when (equal (git-file-text dir name) (format nil "changed~%")) collect name)
              (loop for line in status
                    when (and (> (length line) 3) (find (char line 0) "MAD")) collect (subseq line 3))
              said))))

(define-test (git recorded-keys-wait-for-git)
  ;; each key of a play acts on the status as git left it: what is changed for good is what was when they were recorded
  (multiple-value-bind (changed staged said) (changed-files-played "x y e s RET n x y e s RET")
    (is equal '("p2" "p4") changed "~a" said)
    (is equal '() staged "~a" said))
  (multiple-value-bind (changed staged said) (changed-files-played "s n s")
    (is equal '("p1" "p2" "p3" "p4") changed)
    (is equal '("p1" "p3") staged "~a" said))
  ;; files git does not track go to the trash, and are staged, one after the other
  (is equal '("p1" "p2") (nth-value 1 (changed-files-played "s s" :new t)))
  ;; a question that comes once git has read what it offers is answered by the keys after it
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "branch" "side")
    (git-session dir "a.txt"
                 (list (lambda ()
                         (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-status
                                                            "M-x g i t - c h e c k o u t RET s i d e RET"))
                       (format nil "M-x ~a RET" (rimu-typed "test-recorded-status"))))
    (is string= "side" (string-trim '(#\Newline) (git-output dir "branch" "--show-current")))))

(define-test (git recorded-keys-go-on-where-the-status-is-the-same)
  ;; the status read again with the line of the cursor still there: the keys after it act, whatever had it read
  (loop for (keys changed) in '(("g r x y e s RET" ("p2" "p3" "p4"))
                                ("M-x g i t - c h e c k o u t RET s i d e RET x y e s RET" ("p2" "p3" "p4"))
                                ("M-x g i t - b r a n c h - r e n a m e RET s i d e RET n e w RET x y e s RET"
                                 ("p2" "p3" "p4")))
        do (multiple-value-bind (left staged said) (changed-files-played keys :branches '("side"))
             (declare (ignore staged))
             (is equal changed left "~a: ~a" keys said)
             (false (search "topped" said) "~a: ~a" keys said)))
  ;; a commit of each file, by a count
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((names '("p1" "p2" "p3" "p4")))
      (dolist (name names) (put-file (merge-pathnames name dir) "x"))
      (git-output dir "add" ".")
      (git-output dir "commit" "-q" "-m" "Files")
      (dolist (name names) (put-file (merge-pathnames name dir) "changed")))
    (git-session dir "a.txt"
                 (list "M-< C-s p 1 RET C-a"
                       (lambda ()
                         (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-status
                                                            "s c c M o r e C-c C-c"))
                       (format nil "C-u 3 M-x ~a RET" (rimu-typed "test-recorded-status"))))
    (is equal '("More" "More" "More" "Files" "First") (git-log-subjects dir))
    (is string= (format nil " M p4~%") (git-output dir "status" "--porcelain")))
  ;; stashes dropped, one after the other
  (with-test-directory (dir)
    (scratch-repository dir)
    (dotimes (i 3)
      (put-file (merge-pathnames "a.txt" dir) (format nil "stash ~d~%" i))
      (git-output dir "stash" "push" "-q"))
    (put-file (merge-pathnames "p1" dir) "x")
    (git-session dir "a.txt"
                 (list "M-< C-s p 1 RET C-a"
                       (lambda ()
                         (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-status
                                                            "M-x g i t - s t a s h - d r o p RET RET y e s RET"))
                       (format nil "C-u 2 M-x ~a RET" (rimu-typed "test-recorded-status"))))
    (is = 1 (count #\Newline (git-output dir "stash" "list")))))

(define-test (git recorded-keys-answer-no-question-of-what-git-found)
  ;; a question that comes only when git refuses, or finds changes to be lost, was none of those the keys were recorded
  ;; for: the play stops, nothing is lost, and the question is put after it
  (flet ((played (dir keys question)
           (git-session dir "a.txt"
                        (list (lambda ()
                                (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-status keys))
                              (format nil "M-x ~a RET" (rimu-typed "test-recorded-status"))
                              (list :until (asking question)) "n o RET"))))
    (with-test-directory (dir)
      (scratch-repository dir)
      (git-output dir "branch" "other")
      (git-output dir "checkout" "-q" "-b" "side")
      (git-commit-file dir "side.txt" "side" "Side")
      (git-output dir "checkout" "-q" "main")
      (let ((f (played dir (format nil "~{M-x g i t - b r a n c h - d e l e t e RET ~a RET y e s RET~^ ~}"
                                   '("s i d e" "o t h e r"))
                       "Delete side all the same?")))
        (true (tuatara.frontend.fake:fake-frame-showing f "topped: side kept"))
        (is equal '("main" "other" "side") (sort (git-branch-names dir) #'string<))))
    (with-test-directory (dir)
      (let ((here (merge-pathnames "here/" dir)) (tree (merge-pathnames "wt/" dir)))
        (ensure-directories-exist here)
        (scratch-repository here)
        (git-output here "worktree" "add" "-q" "-b" "side" (namestring tree))
        (put-file (merge-pathnames "a.txt" tree) "an hour of work")
        (played here "M-x g i t - w o r k t r e e - d e l e t e RET RET y e s RET y e s RET" "all the same?")
        (is string= "an hour of work" (git-file-text tree "a.txt"))))
    (with-test-directory (dir)
      (scratch-repository dir)
      (git-commit-file dir "b.txt" "b" "Add B")
      (git-commit-file dir "c.txt" "c" "Add C")
      (git-rebased-by-list dir "HEAD~2" (list (format nil "edit ~a" (git-hash dir "HEAD~1"))
                                              (format nil "pick ~a" (git-hash dir "HEAD"))))
      (put-file (merge-pathnames "a.txt" dir) "an hour of work")
      (played dir "M-x g i t - r e b a s e - s k i p RET y e s RET" "Skip this commit?")
      (is string= "an hour of work" (git-file-text dir "a.txt")))))

(define-test (git recorded-keys-stop-where-git-does-nothing)
  ;; what a command only says, having done nothing, stops a play; typed by hand it is said as before
  (loop for (keys words) in '(("s c c C-c C-c" "No message: not committed")
                              ("M-x g i t - b r a n c h - d e l e t e RET m a i n RET" "main is checked out")
                              ("M-x g i t - s t a s h - d r o p RET" "No stash"))
        do (let ((said (nth-value 2 (changed-files-played keys))))
             (true (search (format nil "topped: ~a" words) said) "~a: ~a" keys said)))
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((f (git-session dir "a.txt" (list "M-x g i t - b r a n c h - d e l e t e RET"
                                            (list :until (asking "Delete branch:")) "m a i n RET" (list :wait 0.2)
                                            "M-x g i t - s t a s h - d r o p RET" (list :wait 0.5)))))
      (true (tuatara.frontend.fake:fake-frame-showing f "main is checked out: check out another first"))
      (true (tuatara.frontend.fake:fake-frame-showing f "No stash")))))

(define-test (git recorded-keys-stage-some-lines)
  ;; s on lines selected in a hunk: the lines staged stand unchanged among the rest, and the play goes on
  (with-test-directory (dir)
    (scratch-repository dir)
    (flet ((text (&rest changed)
             (format nil "~{~a~%~}" (loop for i from 1 to 40
                                          collect (if (member i changed) (format nil "new ~d" i) i)))))
      (put-file (merge-pathnames "h.txt" dir) (text))
      (git-output dir "add" "h.txt")
      (git-output dir "commit" "-q" "-m" "Lines")
      (put-file (merge-pathnames "h.txt" dir) (text 5 8 35))
      (let ((said nil))
        (git-session dir "a.txt"
                     (list "M-< C-s h . t x t RET C-a TAB"
                           (list :until (lambda () (notany #'tuatara.git::git-job-p tuatara.runtime:*jobs*)))
                           "C-s n e w SPC 5 RET C-a C-p"
                           (lambda ()
                             (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-status "C-SPC C-n C-n s"))
                           (format nil "M-x ~a RET" (rimu-typed "test-recorded-status"))
                           (lambda () (setf said (session-message tuatara.command:*editor*)))))
        (let ((staged (git-output dir "diff" "--cached")))
          (true (search "+new 5" staged) "~a" said)
          (false (search "+new 8" staged) "~a" said)
          (false (search "topped" said) "~a" said))))))

(define-test (git changes-of-a-file-compared)
  (flet ((left-p (old new &rest taken) (tuatara.git::git-changes-left-p (list* "" old) (list* "" new) taken)))
    (true (left-p '(("@@ 1" " a" "-b" "+c" " d" "+e")) '(("@@ 2" " a" " c" " d" "+e")) "-b" "+c"))
    (false (left-p '(("@@ 1" "+e")) '(("@@ 1" "+e" "+f"))))
    (false (left-p '(("@@ 1" "+e")) '(("@@ 1" "+e") ("@@ 9" "+e"))) "the same line once more")
    (false (left-p '(("@@ 1" "+e") ("@@ 9" "+e")) '(("@@ 1" "+e"))) "the same line once less")
    (true (left-p '(("@@ 1" "+e") ("@@ 9" "+e")) '(("@@ 1" "+e")) "+e"))
    (false (left-p '(("@@ 1" "+e") ("@@ 9" "+f") ("@@ 20" "+e")) '(("@@ 1" "+e")) "+e") "one not taken is gone")
    (true (left-p '(("@@ 1" "+e")) '() "+e"))
    (false (left-p '(("@@ 1" "+e")) '()))))

(defun hunks-played (keys &key others (times 1) (at "h . t x t") staged)
  "Play KEYS, TIMES times, on the first hunk of the file h.txt, or of the one AT, keys,
names, in the status of a repository where h.txt and k.txt have each the lines 5, 20, 35
and 50 of 60 changed, the third as the first (or all staged, with STAGED), and are shown
with their changes. OTHERS, a function of the directory, is called as another program's
work once git first is to change something. Returns the changes staged, those not
staged, each as git diff prints them, and what was said."
  (with-test-directory (dir)
    (scratch-repository dir)
    (flet ((busy-p () (find-if #'tuatara.git::git-job-p tuatara.runtime:*jobs*)))
      (dolist (name '("h.txt" "k.txt")) (put-file (merge-pathnames name dir) (hunks-text)))
      (git-output dir "add" ".")
      (git-output dir "commit" "-q" "-m" "Lines")
      (dolist (name '("h.txt" "k.txt")) (put-file (merge-pathnames name dir) (hunks-text 5 20 35 50)))
      (when staged (git-output dir "add" "."))
      (let ((said nil))
        (sb-int:encapsulate 'tuatara.git::git-apply-arguments 'meanwhile
                            (lambda (inner &rest arguments)
                              (when others (funcall (shiftf others nil) dir))
                              (apply inner arguments)))
        (unwind-protect
             (git-session dir "a.txt"
                          (list "M-< C-s k . t x t RET C-a TAB" (list :until (lambda () (not (busy-p))))
                                "M-< C-s h . t x t RET C-a TAB" (list :until (lambda () (not (busy-p))))
                                (format nil "M-< C-s ~a RET C-a C-n" at)
                                (lambda ()
                                  (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-status keys))
                                (format nil "C-u ~d M-x ~a RET" times (rimu-typed "test-recorded-status"))
                                (lambda () (setf said (session-message tuatara.command:*editor*)))))
          (sb-int:unencapsulate 'tuatara.git::git-apply-arguments 'meanwhile))
        (values (git-output dir "diff" "--cached") (git-output dir "diff") said)))))

(defun hunks-text (&rest changed)
  "Sixty lines, the numbers, those of CHANGED another text, 5 and 35 the same one."
  (format nil "~{~a~%~}" (loop for i from 1 to 60
                               collect (cond ((not (member i changed)) i)
                                             ((member i '(5 35)) "new again")
                                             (t (format nil "new ~d" i))))))

(define-test (git recorded-keys-stop-where-a-change-vanished)
  ;; another program puts lines back while git works: what is under the cursor then is another hunk, and is not reversed
  (loop for (at . left) in '(("h . t x t" 5 35 50)
                             ("h . t x t" 5 20 50) ; one of two lines that are the same
                             ("k . t x t" 5 35 50)) ; in the file shown above
        do (multiple-value-bind (staged changed said)
               (hunks-played "s x y e s RET" :at at :others (lambda (dir)
                                                              (put-file (merge-pathnames "h.txt" dir)
                                                                        (apply #'hunks-text left))))
             (declare (ignore staged))
             (is = 6 (count-matches "+new" changed) "~a ~a: ~a" at left said)
             (true (search "changed otherwise" said) "~a ~a: ~a" at left said))))

(define-test (git recorded-keys-go-on-through-hunks)
  ;; s, u and x on hunks, some lines and files, by a count, go on when nothing else changed, equal lines among them
  (loop for (keys times staged in-index in-files)
          in '(("s" 3 nil 3 5) ("u" 3 t 5 3) ("x y e s RET" 3 nil 0 5) ("x y e s RET" 3 t 5 0)
               ("C-n C-n C-n C-n C-SPC C-n C-n s M-< C-s h . t x t RET C-a C-n" 2 nil 2 6)
               ("C-p s M-< C-s k . t x t RET C-a C-n" 1 nil 4 4))
        do (multiple-value-bind (index files said) (hunks-played keys :times times :staged staged)
             (is = in-index (count-matches "+new" index) "~a ~a: ~a" keys staged said)
             (is = in-files (count-matches "+new" files) "~a ~a: ~a" keys staged said)
             (false (search "topped" said) "~a ~a: ~a" keys staged said))))

(define-test (git recorded-keys-stop-where-the-status-is-another)
  ;; another program changes the repository while git works: the cursor may be on another file than when the keys were
  ;; recorded, and nothing more is changed
  (multiple-value-bind (changed staged said)
      (changed-files-played "x y e s RET x y e s RET" :others '("checkout" "--" "p2"))
    (declare (ignore staged))
    (is equal '("p3" "p4") changed "~a" said)
    (true (search "changed otherwise" said) "~a" said))
  ;; read again by g r, with the file the cursor was on changed no more
  (multiple-value-bind (changed staged said)
      (changed-files-played "g r x y e s RET" :others '("checkout" "--" "p1"))
    (declare (ignore staged))
    (is equal '("p2" "p3" "p4") changed "~a" said)
    (true (search "changed otherwise" said) "~a" said))
  ;; work of git that fails
  (sb-int:encapsulate 'tuatara.git::git-reverse-work 'failing
                      (lambda (inner &rest arguments)
                        (declare (ignore inner arguments))
                        (lambda (job) (declare (ignore job)) (throw 'tuatara.git::git-failed "git restore: no"))))
  (unwind-protect
       (let ((said (nth-value 2 (changed-files-played "x y e s RET n s"))))
         (true (search "topped" said) "~a" said))
    (sb-int:unencapsulate 'tuatara.git::git-reverse-work 'failing)))

(define-test (git recorded-keys-on-hunks)
  ;; s on a hunk, then on the one that took its place; a hunk of the file written meanwhile stops the play
  (dolist (meanwhile '(nil t))
    (with-test-directory (dir)
      (scratch-repository dir)
      (flet ((text (&rest changed)
               (format nil "~{~a~%~}" (loop for i from 1 to 40
                                            collect (if (member i changed) (format nil "new ~d" i) i)))))
        (put-file (merge-pathnames "h.txt" dir) (text))
        (git-output dir "add" "h.txt")
        (git-output dir "commit" "-q" "-m" "Lines")
        (put-file (merge-pathnames "h.txt" dir) (text 5 20 35))
        (let ((said nil))
          (sb-int:encapsulate 'tuatara.git::git-apply-arguments 'meanwhile
                              (lambda (inner &rest arguments)
                                (when meanwhile (put-file (merge-pathnames "h.txt" dir) (text 5 12 20 35)))
                                (apply inner arguments)))
          (unwind-protect
               (git-session dir "a.txt"
                            (list "M-< C-s h . t x t RET C-a TAB"
                                  (list :until (lambda ()
                                                 (notany #'tuatara.git::git-job-p tuatara.runtime:*jobs*)))
                                  "C-n"
                                  (lambda ()
                                    (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-status "s s"))
                                  (format nil "M-x ~a RET" (rimu-typed "test-recorded-status"))
                                  (lambda () (setf said (session-message tuatara.command:*editor*)))))
            (sb-int:unencapsulate 'tuatara.git::git-apply-arguments 'meanwhile))
          (let ((staged (git-output dir "diff" "--cached")))
            (true (search "+new 5" staged) "~a" said)
            (is eq (not meanwhile) (and (search "+new 20" staged) t) "~a" said)
            (false (search "+new 12" staged) "~a" said)))))))

(define-test (git recorded-keys-stop-where-the-status-does-nothing)
  ;; a command of the status that has nothing to act on stops the play, the keys after it not played
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "new.txt" dir) "x")
    (loop for (keys words) in '(("M-< n u" "Not staged") ("M-> n" "No more below"))
          do (let ((said nil))
               (git-session dir "new.txt"
                            (list (lambda () (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-status keys))
                                  (format nil "C-u 9 M-x ~a RET" (rimu-typed "test-recorded-status"))
                                  (lambda () (setf said (session-message tuatara.command:*editor*)))))
               (true (search "topped" said) "~a: ~a" keys said)
               (true (search words said) "~a: ~a" keys said)))))
