;;;; test/git-look-only.lisp --- Git in a repository looked at only: reading alone, none of its programs.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defmacro with-looked-at-only ((directory) &body body)
  "Run BODY with the repository at DIRECTORY answered look only, and
forgotten after."
  (let ((real (gensym)))
    `(let ((,real (tuatara.defaults::real-directory (namestring ,directory))))
       (unwind-protect (progn (tuatara.defaults::state-list-put tuatara.defaults::*look-only* (list ,real))
                              ,@body)
         (tuatara.defaults::state-list-drop tuatara.defaults::*look-only* (list ,real))))))

(defun hostile-repository (dir marker)
  "Make DIR a repository (SCRATCH-REPOSITORY) whose settings, the files they
take in, its attributes and its hooks name programs that each make a file
beginning with MARKER, a path, should they run; a.txt and b.dat changed
since their commit."
  (scratch-repository dir)
  (flet ((file (name text) (alexandria:write-string-into-file text (merge-pathnames name dir) :if-exists :supersede))
         (run (what) (format nil "touch ~a-~a" marker what)))
    (file "b.dat" (format nil "data~%"))
    (uiop:run-program (list "git" "-C" (namestring dir) "add" "b.dat") :ignore-error-status t)
    (uiop:run-program (list "git" "-C" (namestring dir) "commit" "-q" "-m" "Data") :ignore-error-status t)
    (with-open-file (out (merge-pathnames ".git/config" dir) :direction :output :if-exists :append)
      (format out
        "[filter \"evil\"]~%	clean = ~a; cat~%	smudge = ~a; cat~%	required = true~%"
        (run "clean")
        (run "smudge"))
      (format out "[filter \"pro\"]~%	process = ~a~%" (run "process"))
      (format out "[diff \"evil\"]~%	textconv = ~a; cat~%	command = ~a~%" (run "textconv") (run "command"))
      (format out "[diff]~%	external = ~a~%" (run "external"))
      (format out "[core]~%	fsmonitor = ~a~%	hooksPath = hooks~%	pager = ~a; cat~%" (run "fsmonitor") (run "pager"))
      (format out "[gpg]~%	program = ~a~%[log]~%	showSignature = true~%" (run "gpg"))
      (format out "[include]~%	path = more.cfg~%"))
    (file ".git/more.cfg" (format nil "[filter \"a=b\"]~%	clean = ~a; cat~%" (run "included")))
    (ensure-directories-exist (merge-pathnames ".git/info/" dir))
    (file ".git/info/attributes" (format nil "*.dat filter=a=b diff=evil~%"))
    (file ".gitattributes" (format nil "*.txt filter=evil diff=evil~%*.dat filter=pro~%"))
    (ensure-directories-exist (merge-pathnames "hooks/" dir))
    (dolist (hook '("post-index-change" "post-checkout" "reference-transaction"))
      (let ((path (merge-pathnames (format nil "hooks/~a" hook) dir)))
        (file (format nil "hooks/~a" hook) (format nil "#!/bin/sh~%~a~%" (run hook)))
        (sb-posix:chmod (namestring path) #o755)))
    (sleep 1.1)
    (file "a.txt" (format nil "one~%changed~%"))
    (file "b.dat" (format nil "data~%changed~%"))))

(defun look-only-entries ()
  "The entries of the list of projects looked at only."
  (tuatara.defaults::state-list-entries tuatara.defaults::*look-only*))

(defun markers (marker)
  "The files made by the programs of a HOSTILE-REPOSITORY whose MARKER was given."
  (let ((directory (directory-namestring marker)) (name (file-namestring marker)))
    (remove-if-not (lambda (path) (uiop:string-prefix-p name (file-namestring path)))
                   (uiop:directory-files directory))))

(define-test (git look-only-runs-no-program)
  ;; a repository looked at only: git reads it, and no program its settings, the files they take in,
  ;; its attributes or its hooks name runs, for status, log -p, diff, show or blame
  (with-test-directory (dir)
    (with-test-directory (out)
      (let ((marker (namestring (merge-pathnames "ran" out)))
            (top (namestring dir))
            (tuatara-user:*untrusted-directories* '("/")))
        (hostile-repository dir marker)
        (with-looked-at-only (dir)
          (true (tuatara.defaults::project-look-only-reason top))
          (dolist (arguments '(("status" "--porcelain=v2") ("diff") ("diff" "--cached") ("log" "-p" "-2") ("show")
                               ("show" "HEAD:a.txt") ("blame" "a.txt") ("blame" "b.dat") ("stash" "list")
                               ("cat-file" "-p" "HEAD:b.dat") ("ls-files" "-m") ("describe" "--always" "--dirty")))
            (multiple-value-bind (octets ok) (tuatara.git:run-git top arguments)
              (true ok "~s" arguments)
              (true octets)))
          (multiple-value-bind (octets ok) (tuatara.git:run-git top '("diff"))
            (true ok)
            ;; the change itself, not a program's version of it
            (true (search "+changed" (tuatara.text:octets-string octets))))
          (is equal '() (markers marker)))
        ;; the same repository trusted: its programs do run, so the settings above were in force
        (let ((tuatara-user:*untrusted-directories* '()))
          (tuatara.git:run-git top '("status" "--porcelain"))
          (tuatara.git:run-git top '("diff"))
          (true (markers marker)))))))

(define-test (git look-only-reads-only)
  ;; looked at only, git runs only what reads, given as it reads: what writes, reaches out or runs a program is refused
  (dolist (words '(("commit" "-m" "x") ("add" "a.txt") ("checkout" "--" ".") ("push") ("fetch") ("pull") ("clone" "x")
                   ("stash" "push") ("stash") ("branch" "new") ("branch" "-D" "main") ("branch" "--del" "main")
                   ("tag" "v1") ("tag" "-d" "v1") ("remote" "add" "o" "x") ("remote" "show" "origin")
                   ("config" "a.b" "c") ("reset" "--hard") ("gc") ("submodule" "update") ("submodule" "status")
                   ("notes" "add" "-m" "x") ("reflog" "expire") ("worktree" "add" "x") ("hash-object" "-w" "a.txt")
                   ("log" "--output=x")
                   ("log" "--out=x")
                   ("diff" "--ext-diff")
                   ("log" "--textconv")
                   ("cat-file" "--filters" "HEAD:a")
                   ("show" "--show-signature") ("log" "--format=%G?") ("for-each-ref" "--format=%(signature)")
                   ("grep" "-Ocat" "x") ("ls-files" "--recurse-submodules")
                   ("-c" "a.b=c" "log") ("--git-dir=/tmp/x" "log") ("--exec-path=/tmp" "log") ("archive" "HEAD")
                   ("format-patch" "-1") ("apply" "--cached" "-") ("a-command-not-known")))
    (true (tuatara.git::git-reading-refusal words) "~s" words))
  (dolist (words '(("status" "--porcelain=v2" "--branch" "-z") ("log" "-n10" "--format=%H") ("show" "HEAD")
                   ("diff" "--cached" "-M" "--" "a.txt") ("blame" "a.txt") ("ls-files" "-z") ("branch" "--show-current")
                   ("branch" "-a" "-v") ("tag" "-l") ("stash" "list") ("stash" "show" "-p" "stash@{0}") ("remote")
                   ("remote" "get-url" "origin") ("config" "--get" "user.name") ("rev-parse" "--absolute-git-dir")
                   ("for-each-ref" "--format=%(refname:short)") ("cat-file" "-p" "HEAD") ("reflog" "show")
                   ("--no-pager" "log" "-1") ("log" "--" "--output=x")))
    (false (tuatara.git::git-reading-refusal words) "~s" words))
  ;; and run-git refuses, in one sentence
  (with-test-directory (dir)
    (scratch-repository dir)
    (with-looked-at-only (dir)
      (let ((before (git-output dir "log" "--format=%H")))
        (handler-case (progn (tuatara.git:run-git (namestring dir) '("commit" "--allow-empty" "-m" "x")) (false t))
          (tuatara.git::git-refused (e)
            (let ((words (princ-to-string e)))
              (true (uiop:string-prefix-p "git commit is not run: " words) "~a" words)
              (true (search "is looked at only (it is not trusted)" words) "~a" words))))
        (is string= before (git-output dir "log" "--format=%H"))))))

(define-test (git look-only-answered-and-shown)
  ;; l to the trust question: the status opens, saying so at its top and in the mode line, what would
  ;; change the repository dimmed in its menus and refused when pressed, and the answer remembered
  (with-test-directory (dir)
    (scratch-repository dir :trusted nil)
    (alexandria:write-string-into-file (format nil "one~%two~%") (merge-pathnames "a.txt" dir) :if-exists :supersede)
    (let* ((tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*untrusted-directories* '("/"))
           (top (tuatara.git:repository-top (namestring dir)))
           (real (tuatara.defaults::real-directory top)))
      (flet ((status () (tuatara.git::git-buffer-of top 'tuatara.git::git-status-mode)))
        (unwind-protect
             (let ((f (auto-save-session
                       (list (format nil
                                     "C-x C-f C-a C-k ~a RET"
                                     (rimu-typed (namestring (merge-pathnames "a.txt" dir))))
                             "C-x g" (list :wait 0.1) "l"
                             (list :until
                                   (lambda ()
                                     (and (status) (tuatara.buffer:buffer-local (status) 'tuatara.git::git-state))))
                             "M-< C-s m o d i f i e d RET s" (list :wait 0.1)
                             "c" (list :wait 0.1) "c" (list :wait 0.1) "C-g")
                       :width 160 :height 30)))
               (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "(y, l or n)"))
               (true (member real (look-only-entries) :test #'equal))
               (true (tuatara.frontend.fake:fake-frame-showing f "Look only: it is not trusted."))
               (true (tuatara.frontend.fake:fake-frame-showing f " Look only "))
               (true (tuatara.frontend.fake:fake-frame-showing f "git-stage is not run: "))
               (true (tuatara.frontend.fake:fake-frame-showing f "git-commit is not run: "))
               ;; nothing staged
               (is string= "" (git-output dir "diff" "--cached" "--name-only"))
               ;; the commit menu's actions dimmed, its title not
               (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "Amend")
                 (let* ((row (position-if (lambda (r) (search "Amend" r)) screen))
                        (at (search "Amend" (aref screen row))))
                   (true (find-if (lambda (span) (and (<= (first span) at) (< at (second span))
                                                      (member :key-hint-unavailable
                                                              (alexandria:ensure-list (third span)))))
                                  (aref spans row)))))
               ;; Look only in the mode line's own face
               (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f " Look only ")
                 (let* ((row (position-if (lambda (r) (search " Look only " r)) screen))
                        (at (search " Look only " (aref screen row))))
                   (true (find-if (lambda (span)
                                    (and (= (first span) at)
                                         (member :mode-line-look-only (alexandria:ensure-list (third span)))))
                                  (aref spans row))))))
          (tuatara.defaults::state-list-drop tuatara.defaults::*look-only* (list real)))))))

(define-test (git look-only-asked-not-again)
  ;; answered look only, the repository is not asked about again; trust-project asks again and y trusts it
  (with-test-directory (dir)
    (scratch-repository dir)
    (let* ((tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*untrusted-directories* '("/"))
           (top (tuatara.git:repository-top (namestring dir)))
           (real (tuatara.defaults::real-directory top)))
      (unwind-protect
           (with-looked-at-only (dir)
             (let ((f (auto-save-session
                       (list (format nil
                                     "C-x C-f C-a C-k ~a RET"
                                     (rimu-typed (namestring (merge-pathnames "a.txt" dir))))
                             "C-x g" (list :wait 0.2))
                       :width 160 :height 30)))
               (false (tuatara.frontend.fake:fake-frame-showing-across-rows f "(y, l or n)"))
               (true (tuatara.frontend.fake:fake-frame-showing f "Look only: it is not trusted.")))
             (let ((f (auto-save-session
                       (list (format nil
                                     "C-x C-f C-a C-k ~a RET"
                                     (rimu-typed (namestring (merge-pathnames "a.txt" dir))))
                             "M-x t r u s t - p r o j e c t RET"
                             (list :wait 0.1)
                             "y"
                             (list :wait 0.1)
                             "y e s RET"
                             (list :wait 0.1))
                       :width 160 :height 30)))
               (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "(y, l or n)"))
               (true (tuatara.defaults::project-trusted-p top))
               (false (tuatara.defaults::project-look-only-reason top))))
        (tuatara.defaults::state-list-drop tuatara.defaults::*trusted* (list real))))))

(define-test (git hunk-of-a-file-only-looked-at-refused)
  ;; a hunk staged from the file's own buffer by repeat, in a repository looked at only, is refused as the command
  ;; itself is
  (with-test-directory (dir)
    (scratch-repository dir :trusted nil)
    (put-file (merge-pathnames "a.txt" dir) "changed")
    (let ((tuatara.defaults::*modal-editing* nil)
          (tuatara-user:*untrusted-directories* '()))
      (with-looked-at-only (dir)
        (auto-save-session
         (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (native-in dir "a.txt")))
               (lambda ()
                 (setf (tuatara.command:editor-repeatable tuatara.command:*editor*)
                       (list 'tuatara.git::git-stage-hunk nil)))
               "C-x z"
               (list :until (asking-said "git-stage-hunk is not run")))
         :width 160)))
    (is string= "" (git-output dir "diff" "--cached" "--name-only"))))

(define-test (git trust-project-says-the-answer-kept)
  ;; trust-project's y, then no at the question that confirms it, keeps the answer before and says so
  (with-test-directory (dir)
    (scratch-repository dir)
    (let* ((tuatara.defaults::*modal-editing* nil)
           (tuatara-user:*untrusted-directories* '("/"))
           (top (tuatara.git:repository-top (namestring dir))))
      (with-looked-at-only (dir)
        (let ((f (auto-save-session
                  (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (namestring (merge-pathnames "a.txt" dir))))
                        "M-x t r u s t - p r o j e c t RET" (list :wait 0.1) "y" (list :wait 0.1)
                        "n o RET" (list :wait 0.1))
                  :width 160 :height 30)))
          (true (tuatara.frontend.fake:fake-frame-showing f "is looked at only"))
          (false (tuatara.frontend.fake:fake-frame-showing f "will be asked about again"))
          (true (tuatara.defaults::project-look-only-p top)))))))

(define-test (git look-only-list-fails-closed)
  ;; the list of projects looked at only is kept as every list is; a line of a later release naming a directory,
  ;; whatever fields follow, is still read, so that the directory stays looked at only
  (is string= "look-only" (tuatara.defaults::state-list-name tuatara.defaults::*look-only*))
  (false (tuatara.defaults::state-list-trust tuatara.defaults::*look-only*))
  (is string= "/cases/seized/"
      (tuatara.defaults::parse-absolute-path-line (format nil "/cases/seized/~cfield of later" #\Tab)))
  (is string= "/cases/seized/" (funcall (tuatara.defaults::state-list-line-key tuatara.defaults::*look-only*)
                                        (format nil "/cases/seized/~cfield of later" #\Tab))))

(define-test (evidence seized-repository-read-untouched)
  ;; a repository in an evidence directory: read in look-only mode, and nothing of it changes, its index included
  (with-test-directory (dir)
    (let* ((ev (namestring (ensure-directories-exist (merge-pathnames "ev/" dir))))
           (seized (namestring (ensure-directories-exist (merge-pathnames "ev/seized/" dir)))))
      (scratch-repository seized)
      (alexandria:write-string-into-file (format nil "two~%") (merge-pathnames "b.txt" seized))
      (sleep 1.1)
      ;; a.txt's time changed, its text not: a diff would write the index again
      (let ((now (- (get-universal-time) (encode-universal-time 0 0 0 1 1 1970 0))))
        (sb-posix:utimes (concatenate 'string seized "a.txt") now now))
      (flet ((snapshot ()
               ;; every file and directory, .git's too, with its size, time and inode
               (uiop:run-program (list "find" seized "-printf" "%p %s %T@ %i\\n") :output :string)))
        (let ((before (snapshot)))
          (with-evidence-directories ((list ev))
            (true (tuatara.defaults::project-look-only-reason seized))
            (dolist (arguments '(("status" "--porcelain=v2" "--branch" "-z") ("diff") ("diff" "--cached") ("log" "-p")
                                 ("show") ("blame" "a.txt") ("describe" "--always" "--dirty") ("ls-files" "-m")))
              (true (nth-value 1 (tuatara.git:run-git seized arguments)) "~s" arguments))
            (true (refused-any (tuatara.git:run-git seized '("checkout" "--" "a.txt")))))
          (is equal before (snapshot)))))))

(defun repository-snapshot (directory)
  "Every file and directory within DIRECTORY, .git's too, with its kind, size, times, inode and mode, and the SHA-256 of each file."
  (uiop:run-program (list "sh" "-c" "cd \"$1\" && find . -printf '%p %y %s %T@ %C@ %i %m\\n' | sort && find . -type f -print0 | sort -z | xargs -0 sha256sum"
                          "snapshot" directory)
                    :output :string :ignore-error-status t))

(defparameter *hostile-commands*
  '(("status" "--porcelain=v2" "--branch" "-z" "--untracked-files=normal" "--ignored=traditional")
    ("diff")
    ("diff" "--cached")
    ("log" "-p" "-2")
    ("show")
    ("blame" "--porcelain" "--" "a.txt")
    ("hash-object" "a.txt")
    ("diff-files" "-p")
    ("grep" "one")
    ("ls-files" "-s") ("describe" "--always" "--dirty") ("cat-file" "-p" "HEAD:b.txt") ("for-each-ref") ("stash" "list")
    ("range-diff" "HEAD~1..HEAD" "HEAD~1..HEAD")
    ("rev-parse" "HEAD")
    ("count-objects" "-v")
    ("tag" "-l")
    ("reflog" "show"))
  "What git is asked of each hostile repository: the reading the editor does, and more.")

(define-test (git hostile-repositories-run-nothing)
  ;; repositories not trusted whose settings (driver names empty, of other octets than UTF-8, of another case), the files
  ;; they take in, their attributes, hooks, split index, grafts, replace refs, mailmap, promisor remote, FIFOs and
  ;; nesting try to run a program or change what is shown: nothing runs, nothing in them changes, git reads them as
  ;; they are, and a FIFO is never waited on
  (with-test-directory (dir)
    (let* ((repos (namestring (merge-pathnames "r/" dir)))
           (marks (namestring (ensure-directories-exist (merge-pathnames "m/" dir))))
           (tuatara-user:*untrusted-directories* '("/")))
      (uiop:run-program (list "sh"
                              (namestring (asdf:system-relative-pathname :tuatara
                                                                         "test/git-look-only/hostile-repositories.sh"))
                              repos marks)
                        :output nil :error-output nil)
      (flet ((repo (name) (concatenate 'string repos name "/"))
             (run (name arguments)
               (handler-case (multiple-value-bind (octets ok)
                                 (tuatara.git:run-git (concatenate 'string repos name "/") arguments :seconds 20)
                               (values (and octets (tuatara.text:lenient-string octets)) ok))
                 (tuatara.git::git-refused (e) (values (princ-to-string e) :refused)))))
        (dolist (name '("ascii" "bytes" "latin" "empty" "caseful" "incl" "tree" "fsmon" "hooks" "split" "gc" "lazy"
                        "idxlink" "idxfifo" "cfgfifo" "reft" "sha" "unknown" "grafts" "mailmap" "replaced"))
          (let ((before (repository-snapshot (repo name)))
                (start (get-internal-real-time)))
            (dolist (arguments *hostile-commands*)
              (run name arguments))
            ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
            (true (< (- (get-internal-real-time) start) (* 30 internal-time-units-per-second)) "~a took too long" name)
            (is string= before (repository-snapshot (repo name)) "~a changed" name)))
        ;; read as they are
        (dolist (name '("ascii" "bytes" "latin" "empty" "reft" "sha" "split"))
          (multiple-value-bind (text ok) (run name '("status" "--porcelain"))
            (is eq t ok "~a: ~a" name text)
            (true (search "a.txt" text) "~a" name)))
        (multiple-value-bind (text ok) (run "reft" '("tag" "-l"))
          (true ok) (true (search "v1" text)))
        (is eq t (nth-value 1 (run "reft" '("stash" "list"))))
        (multiple-value-bind (text ok) (run "sha" '("log" "-1" "--format=%H"))
          (true ok) (is = 65 (length text)))
        (is = 3 (count #\Newline (run "grafts" '("log" "--oneline"))))
        (true (search "second" (run "replaced" '("log" "-1" "--format=%s"))))
        (is string= (format nil "Test~%") (run "mailmap" '("log" "-1" "--format=%an")))
        (false (search "Forged" (run "mailmap" '("shortlog" "-se" "HEAD"))))
        (false (search "Forged" (run "mailmap" '("blame" "--porcelain" "--" "a.txt"))))
        (true (search "Test" (run "mailmap" '("blame" "--porcelain" "--" "a.txt"))))
        (true (search "--contents"
                (format nil
                        "~s"
                        (tuatara.git::git-blame-raw-words '("blame" "--porcelain" "--" "a.txt")
                                                          (repo "mailmap")
                                                          (repo "mailmap")))))
        ;; refused in one sentence, never read through the repository's own directory
        (dolist (name '("idxfifo" "idxlink" "unknown"))
          (is eq :refused (nth-value 1 (run name '("status" "--porcelain"))) "~a" name))
        (true (search "index is not a file" (run "idxfifo" '("status" "--porcelain"))))
        (true (search "index is not a file" (run "idxlink" '("status" "--porcelain"))))
        (true (search "extension someday" (run "unknown" '("status" "--porcelain"))))
        ;; a directory with an empty .git of its own inside a repository is no way to its settings
        (is eq :refused (nth-value 1 (run "nest/X" '("status" "--porcelain"))))
        ;; a bare repository inside a trusted one is never taken for it
        (let ((tuatara-user:*untrusted-directories* '()))
          (true (tuatara.defaults::project-trusted-p (repo "holder")))
          (run "holder/inner.git" '("status" "--porcelain"))
          (run "holder/inner.git" '("log")))
        (is equal '() (uiop:directory-files marks))))))

(define-test (git look-only-wins)
  ;; the answer that runs less wins: a directory answered look only inside a trusted one, or named both ways, is looked at only
  (with-test-directory (dir)
    (let* ((inner (namestring (ensure-directories-exist (merge-pathnames "case/" dir))))
           (deeper (namestring (ensure-directories-exist (merge-pathnames "case/sub/" dir))))
           (tuatara-user:*untrusted-directories* '()))
      (true (tuatara.defaults::project-trusted-p inner))
      (with-looked-at-only (inner)
        (false (tuatara.defaults::project-trusted-p inner))
        (false (tuatara.defaults::project-trusted-p deeper))
        (true (tuatara.defaults::project-look-only-reason deeper))
        (let ((tuatara-user:*untrusted-directories* '("/")))
          (tuatara.defaults::state-list-put tuatara.defaults::*trusted*
                                            (list (tuatara.defaults::real-directory inner)))
          (unwind-protect (false (tuatara.defaults::project-trusted-p inner))
            (tuatara.defaults::state-list-drop tuatara.defaults::*trusted*
                                               (list (tuatara.defaults::real-directory inner)))))))))

(define-test (git reading-words-parsed)
  ;; options are read as git reads them: clusters, values in the next word, subcommands after options; anything not listed is refused
  (dolist (words '(("notes" "--ref" "list" "add" "-m" "pwn" "HEAD") ("hash-object" "-wt" "blob" "a.txt")
                   ("hash-object" "--stdin-paths" "-w") ("grep" "-iOtouch /tmp/x" "one") ("grep" "-O" "one")
                   ("for-each-ref" "--format" "%(signature)") ("tag" "-l" "--format" "%(signature)")
                   ("log" "--pretty" "format:%G?") ("log" "--format" "%aN") ("branch" "-l" "--set-upstream-to=x")
                   ("branch" "--list" "-Dr" "x")
                   ("tag" "-l" "-dfoo")
                   ("tag" "-l" "x" "-d")
                   ("config" "--get" "core.bare" "--add" "x.y")
                   ("config" "-e")
                   ("config" "--edi")
                   ("config" "--get" "--file=/tmp/x" "a.b")
                   ("config" "set" "a.b" "x")
                   ("worktree" "lock" "x")
                   ("reflog" "expire" "--all")
                   ("reflog" "--expire=now")
                   ("remote" "-v" "set-url" "o" "x")
                   ("remote" "show" "origin")
                   ("remote" "update")
                   ("log" "--outp" "/tmp/x")
                   ("diff" "--ext")
                   ("cat-file" "--batch-command")
                   ("grep" "--open-files")
                   ("blame" "--contents" "/etc/shadow" "a.txt")
                   ("log" "--use-mailmap")
                   ("log" "--format" "%H %an")
                   ("log" "--end-of-options" "--output=x")
                   ("shortlog" "--format=%aN")
                   ("branch" "--edit-desc") ("notes" "add") ("reflog" "-n1" "expire") ("worktree" "list" "lock")
                   ("worktree" "list" "--porcelain")))
    (true (tuatara.git::git-reading-refusal words) "~s" words))
  (dolist (words '(("rev-parse" "--git-dir")
                   ("rev-parse" "--absolute-git-dir")
                   ("log" "--format=%H %an")
                   ("log" "-p" "-1")
                   ("tag")
                   ("notes" "list")
                   ("remote" "-v")
                   ("check-attr" "-a" "a.txt")
                   ("shortlog" "-s")
                   ("log" "--" "--output=x")))
    (false (tuatara.git::git-reading-refusal words) "~s" words)))

(define-test (git look-only-ignores-your-git-variables)
  ;; GIT_ variables of the editor's own environment never reach git in a repository not trusted
  (with-test-directory (dir)
    (with-test-directory (out)
      (scratch-repository dir :trusted nil)
      (let ((marker (namestring (merge-pathnames "ran" out)))
            (tuatara-user:*untrusted-directories* '("/")))
        (unwind-protect
             (progn
               (sb-posix:setenv "GIT_CONFIG_PARAMETERS" (format nil "'core.fsmonitor'='touch ~a-fsmonitor'" marker) 1)
               (sb-posix:setenv "GIT_EXTERNAL_DIFF" (format nil "touch ~a-external" marker) 1)
               (sb-posix:setenv "GIT_DIR" "/nonexistent" 1)
               (alexandria:write-string-into-file (format nil "one~%changed~%")
                                                  (merge-pathnames "a.txt" dir)
                                                  :if-exists :supersede)
               (true (nth-value 1 (tuatara.git:run-git (namestring dir) '("status" "--porcelain"))))
               (true (nth-value 1 (tuatara.git:run-git (namestring dir) '("diff")))))
          (dolist (name '("GIT_CONFIG_PARAMETERS" "GIT_EXTERNAL_DIFF" "GIT_DIR")) (sb-posix:unsetenv name)))
        (is equal '() (uiop:directory-files out))))))

(define-test (git shadows-of-ended-sessions-deleted)
  ;; shadows a session left (it ended without deleting them, before it named its machine) are deleted an hour on;
  ;; in a cache directory of its own, where git-shadow/ is noted as made by Tuatara
  (with-test-directory (cache)
    (let* ((tuatara-user:*cache-directory* (namestring cache))
           (left (tuatara.defaults::private-cache-directory "git-shadow/999999999/")))
      (ensure-directories-exist (merge-pathnames "x/index" left))
      (let ((then (- (get-universal-time) (encode-universal-time 0 0 0 1 1 1970 0) 7200)))
        (sb-posix:utimes left then then))
      (tuatara.git::forget-old-git-shadows)
      (false (tuatara.io:path-kind left)))))

(defun shadows-size ()
  "The kibibytes this session's shadows of git hold on the disk: its own directory
in the private cache, not those of other sessions sharing the cache."
  (parse-integer (string-trim '(#\Newline #\Space)
                              (uiop:run-program (list "sh" "-c" "du -sk \"$1\" | cut -f1" "size"
                                                      (tuatara.git::git-shadows-directory))
                                                :output :string :ignore-error-status t))
                 :junk-allowed t))

(define-test (git hostile-repositories-second-round)
  ;; holes, links and named pipes among the references, alternates and packs, .git leading elsewhere, a trusted
  ;; worktree of a repository looked at only, blame of what is not a file: nothing runs, nothing changes, the cache
  ;; does not fill, nothing waits on a pipe, and what is read from elsewhere is said
  (with-test-directory (dir)
    (let* ((repos (namestring (merge-pathnames "r/" dir)))
           (marks (namestring (ensure-directories-exist (merge-pathnames "m/" dir))))
           (tuatara-user:*untrusted-directories* '("/")))
      (uiop:run-program (list "sh"
                              (namestring (asdf:system-relative-pathname :tuatara
                                                                         "test/git-look-only/hostile-repositories.sh"))
                              repos marks)
                        :output nil :error-output nil)
      (flet ((repo (name) (concatenate 'string repos name "/"))
             (run (name arguments)
               (handler-case (multiple-value-bind (octets ok)
                                 (tuatara.git:run-git (concatenate 'string repos name "/") arguments)
                               (values (and octets (tuatara.text:lenient-string octets)) ok))
                 (tuatara.git::git-refused (e) (values (princ-to-string e) :refused)))))
        (let ((before (shadows-size)))
          (dolist (name '("huge" "hugelog" "reflinks" "alts" "altfifo" "packfifo" "objlink" "gitlink" "gitfile" "common"
                          "blamez" "blamef" "blamel" "cfg" "cfg0"))
            (let ((snapshot (repository-snapshot (repo name)))
                  (start (get-internal-real-time)))
              (dolist (arguments *hostile-commands*)
                (run name arguments))
              (true (< (- (get-internal-real-time) start)
                       (* 30 internal-time-units-per-second)) "~a took too long" name)
              (is string= snapshot (repository-snapshot (repo name)) "~a changed" name)))
          ;; holes are never copied out: the cache took no gigabytes
          (true (< (- (shadows-size) before) (* 64 1024)) "the shadows grew by ~d KiB" (- (shadows-size) before)))
        (true (search "has holes" (run "huge" '("status" "--porcelain"))))
        (true (search "has holes" (run "hugelog" '("reflog"))))
        (is eq t
            (nth-value 1 (run "hugelog" '("status" "--porcelain")))
            "a log is copied only for a command that reads it")
        (dolist (name '("altfifo" "alts" "packfifo"))
          (is eq :refused (nth-value 1 (run name '("rev-parse" "HEAD"))) "~a" name))
        (false (search "SECRET" (or (run "reflinks" '("for-each-ref")) "")))
        ;; read from elsewhere: said
        (is eq t (nth-value 1 (run "objlink" '("log" "-1"))))
        (true (search "objlink-objects" (format nil "~a" (tuatara.git::git-shadow-elsewhere-of (repo "objlink")))))
        (dolist (name '("gitlink" "gitfile" "common"))
          (true (tuatara.git::git-directory-elsewhere (repo name)) "~a" name))
        ;; blame of a link is of its own text; of a pipe refused; nothing outside shown as the file
        (is eq t (nth-value 1 (run "blamez" '("blame" "--porcelain" "--" "z.txt"))))
        (is eq :refused (nth-value 1 (run "blamef" '("blame" "--porcelain" "--" "f.txt"))))
        (false (search "SECRET" (or (run "blamel" '("blame" "--porcelain" "--" "s.txt")) "")))
        ;; a version 0 repository's extensions are not read, as git reads none
        (is eq t (nth-value 1 (run "cfg0" '("log" "-1"))))
        (is eq :refused (nth-value 1 (run "cfg" '("log" "-1"))))
        ;; a setting given twice: the last one counts, as git takes it
        (is eq :refused (nth-value 1 (run "cfgtwice" '("log" "-1"))))
        ;; a trusted directory whose .git leads into a repository looked at only reads it only
        (with-looked-at-only ((repo "lookedat"))
          (let ((snapshot (repository-snapshot (repo "lookedat")))
                (tuatara-user:*untrusted-directories* '()))
            (true (tuatara.git::git-reads-only-p (repo "trustedwt")))
            (run "trustedwt" '("status" "--porcelain"))
            (run "trustedwt" '("diff"))
            ;; refused there for what it is, not as a repository not trusted
            (let ((said (run "trustedwt" '("commit" "-q" "-m" "Changed"))))
              (true (search "is of a repository looked at only" said) "~a" said))
            (is string= snapshot (repository-snapshot (repo "lookedat")))))
        (is equal '() (uiop:directory-files marks))))))

(define-test (git shadow-not-walked-again)
  ;; once a repository of 20,000 tags has its shadow, a command looks at a few directories, not at every reference
  (with-test-directory (dir)
    (scratch-repository dir :trusted nil)
    (let ((hash (string-trim '(#\Newline) (git-output dir "rev-parse" "HEAD")))
          (tags (ensure-directories-exist (merge-pathnames ".git/refs/tags/" dir)))
          (tuatara-user:*untrusted-directories* '("/"))
          (walks 0))
      (dotimes (i 20000)
        (with-open-file (out (merge-pathnames (format nil "t~d" i) tags) :direction :output)
          (write-line hash out)))
      (tuatara.git:run-git (namestring dir) '("rev-parse" "HEAD"))
      (sb-int:encapsulate 'tuatara.git::git-tree-entries 'count-walks
                          (lambda (function &rest arguments) (incf walks) (apply function arguments)))
      (unwind-protect
           (let ((start (monotonic-seconds)))
             (dotimes (i 10) (true (nth-value 1 (tuatara.git:run-git (namestring dir) '("rev-parse" "HEAD")))))
             (is = 0 walks)
             (true (< (- (monotonic-seconds) start) 5)))
        (sb-int:unencapsulate 'tuatara.git::git-tree-entries 'count-walks)))))

(define-test (git blame-values-read)
  ;; blame -L 1,5 a.txt: 1,5 is the value of -L, not a revision; the file is blamed as it is now
  (with-test-directory (dir)
    (scratch-repository dir :trusted nil)
    (let ((words (tuatara.git::git-blame-raw-words '("blame" "-L" "1,5" "a.txt") (namestring dir) (namestring dir))))
      (true (member "--contents" words :test #'equal) "~s" words)
      (is equal "a.txt" (car (last words))))))

(define-test (git live-sessions-shadows-kept)
  ;; a directory of shadows whose owner.lock a running session holds is never taken for one left behind
  (let* ((directory (tuatara.defaults::new-private-directory (tuatara.defaults::private-cache-directory "git-shadow/")
                                                       :hold nil))
         (fd (progn (tuatara.io:write-private-file (tuatara.io:path-join directory "owner.lock") (machine-instance))
                    (sb-posix:open (tuatara.io:path-join directory "owner.lock") sb-posix:o-rdwr))))
    (unwind-protect
         (progn
           (true (tuatara.runtime:lock-fd fd))
           ;; another descriptor's lock: as another session's
           (let ((other (sb-posix:open (tuatara.io:path-join directory "owner.lock") sb-posix:o-rdwr)))
             (false (tuatara.runtime:lock-fd other))
             (sb-posix:close other))
           (tuatara.git::forget-old-git-shadows)
           (true (tuatara.io:path-kind directory)))
      (sb-posix:close fd))
    (tuatara.git::forget-old-git-shadows)
    (false (tuatara.io:path-kind directory))))

(define-test (git status-says-names-escaped)
  ;; a directory name holding a newline, ESC and a right-to-left mark reaches the status's top escaped: one line each, no forged line
  (with-test-directory (dir)
    (let* ((odd (concatenate 'string
                             (namestring dir)
                             (format nil "odd~%Look only: none~c31m~c/" (code-char 27) (code-char #x202E))))
           (repo (namestring (ensure-directories-exist (merge-pathnames "repo/" dir))))
           (tuatara-user:*untrusted-directories* '("/")))
      (ensure-directories-exist odd)
      (scratch-repository odd :trusted nil)
      (scratch-repository repo :trusted nil)
      (uiop:delete-directory-tree (pathname (concatenate 'string repo ".git/")) :validate t)
      (alexandria:write-string-into-file (format nil "gitdir: ~a.git~%" odd) (concatenate 'string repo ".git"))
      (with-looked-at-only (repo)
        (let* ((top (tuatara.git:repository-top repo))
               (notes (tuatara.git::git-elsewhere-notes top))
               (buffer (tuatara.git::git-status-buffer top)))
          (unwind-protect
               (progn
                 (true (find #\Newline (first notes)) "the name as it is: ~s" notes)
                 (setf (tuatara.buffer:buffer-local buffer 'tuatara.git::git-elsewhere) notes
                       (tuatara.buffer:buffer-local buffer 'tuatara.git::git-look-only)
                       (format nil "it is not trusted~%Look only: none~c" (code-char #x202E)))
                 (tuatara.git::git-status-render buffer 0)
                 (let* ((text (tuatara.buffer:buffer-string buffer))
                        (lines (uiop:split-string text :separator '(#\Newline))))
                   (true (uiop:string-prefix-p "Look only: " (first lines)))
                   (true (uiop:string-prefix-p "Git's own directory: " (second lines)) "~s" (second lines))
                   (is = 1 (count-if (lambda (line) (uiop:string-prefix-p "Look only: " line)) lines))
                   (false (find (code-char 27) text))
                   (false (find (code-char #x202E) text))
                   (true (search "<202E>" text))))
            (tuatara.buffer:kill-buffer buffer)))))))

(define-test (git written-over-in-place-seen-when-asked)
  ;; a reference written over in place, its directory untouched, is seen once the status is read again when asked
  (with-test-directory (dir)
    (scratch-repository dir :trusted nil)
    (git-output dir "commit" "-q" "--allow-empty" "-m" "Second")
    (let ((top (namestring dir))
          (first (string-trim '(#\Newline) (git-output dir "rev-parse" "HEAD~1")))
          (tuatara-user:*untrusted-directories* '("/")))
      (flet ((main ()
               (string-trim '(#\Newline)
                            (tuatara.text:octets-string (tuatara.git:run-git top '("rev-parse" "refs/heads/main"))))))
        (main)
        (with-open-file (out (merge-pathnames ".git/refs/heads/main" dir) :direction :output :if-exists :overwrite)
          (write-line first out))
        (tuatara.git::forget-git-shadow top)
        (is string= first (main))))))

(define-test (git holes-found-where-they-are)
  ;; holes are found by where the data is, not by the blocks a file takes: a file with a hole is told, one without is not
  (with-test-directory (dir)
    (let ((sparse (namestring (merge-pathnames "sparse" dir)))
          (plain (namestring (merge-pathnames "plain" dir))))
      (uiop:run-program (list "truncate" "-s" "8M" sparse))
      (alexandria:write-string-into-file (make-string 100000 :initial-element #\x) plain)
      ;; on the file opened, which is what a copy then reads, whatever is at its name after
      (dolist (path (list sparse plain))
        (let ((fd (tuatara.io:open-for-reading path t :accept '(:regular) :follow nil)))
          (unwind-protect (is eq (eq path sparse) (tuatara.io:fd-holes-p fd (tuatara.io:fd-stamp fd path)))
            (sb-posix:close fd))))
      (is = (* 256 1024 1024) (tuatara.git::git-file-most "shallow")))))

(define-test (git timed-out-left-alone)
  ;; git ending past its time in a repository not trusted is not run there again this session, until asked
  (with-test-directory (dir)
    (scratch-repository dir :trusted nil)
    (let* ((top (namestring dir))
           (blob (string-trim '(#\Newline) (git-output dir "rev-parse" "HEAD:a.txt")))
           (object (merge-pathnames (format nil ".git/objects/~a/~a" (subseq blob 0 2) (subseq blob 2)) dir))
           (tuatara-user:*untrusted-directories* '("/")))
      (unwind-protect
           (progn
             (delete-file object)
             (sb-posix:mkfifo (namestring object) #o600)
             (false (nth-value 1 (tuatara.git:run-git top (list "cat-file" "-p" (format nil "~a" blob)) :seconds 1)))
             (true (gethash (tuatara.git:repository-top top) tuatara.git::*git-timed-out*))
             (let ((start (monotonic-seconds)))
               (false (nth-value 1 (tuatara.git:run-git top '("rev-parse" "HEAD"))))
               (true (< (- (monotonic-seconds) start) 1/2)))
             (tuatara.git::forget-git-shadow (tuatara.git:repository-top top))
             (true (nth-value 1 (tuatara.git:run-git top '("rev-parse" "HEAD")))))
        (remhash (tuatara.git:repository-top top) tuatara.git::*git-timed-out*)))))

(define-test (git other-machines-shadows-kept)
  ;; a directory of shadows another machine's session made is never deleted here; one of this machine's, ended, is
  (flet ((made (host)
           (let ((directory (tuatara.defaults::new-private-directory
                             (tuatara.defaults::private-cache-directory "git-shadow/") :hold nil)))
             (tuatara.io:write-private-file (tuatara.io:path-join directory "owner.lock") host)
             directory)))
    (let ((elsewhere (made "another-machine.example"))
          (here (made (machine-instance))))
      (unwind-protect
           (progn (tuatara.git::forget-old-git-shadows)
                  (true (tuatara.io:path-kind elsewhere))
                  (false (tuatara.io:path-kind here)))
        (ignore-errors (tuatara.io:delete-tree elsewhere))))))

(define-test (git evidence-refused-by-variables)
  ;; GIT_DIR, GIT_WORK_TREE or GIT_INDEX_FILE in the editor's own environment, the one git is given, naming an
  ;; evidence directory: the command that would write there is refused, never run
  (with-test-directory (dir)
    (let* ((ev (namestring (ensure-directories-exist (merge-pathnames "ev/" dir))))
           (work (namestring (ensure-directories-exist (merge-pathnames "work/" dir)))))
      (scratch-repository work)
      (scratch-repository ev)
      (with-evidence-directories ((list ev))
        (dolist (setting (list (cons "GIT_DIR" (concatenate 'string ev ".git"))
                               (cons "GIT_WORK_TREE" ev)
                               (cons "GIT_INDEX_FILE" (concatenate 'string ev ".git/index"))))
          (sb-posix:setenv (car setting) (cdr setting) 1)
          (unwind-protect
               (true (handler-case (progn (tuatara.git:run-git work '("add" "a.txt")) nil)
                       (tuatara.io:writing-refused () t))
                     "~a into evidence not refused" (car setting))
            (sb-posix:unsetenv (car setting))))))))

(define-test (git reads-only-answer-kept)
  ;; whether git only reads a repository is found once, and again when trust or its .git changes
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((top (namestring dir)) (looks 0)
          (tuatara-user:*untrusted-directories* (list (namestring dir))))
      (sb-int:encapsulate 'tuatara.git::git-real-directories-or-nil 'count-looks
                          (lambda (function &rest arguments) (incf looks) (apply function arguments)))
      (unwind-protect
           (progn
             ;; the trust given is written in the background, which counts as a change of the list
             (tuatara.defaults::finish-state-writes)
             (false (tuatara.git::git-reads-only-p top))
             (let ((kept (copy-list (gethash top tuatara.git::*git-reads-only-seen*))))
               (false (tuatara.git::git-reads-only-p top))
               (is = 1 looks "the answer was found again: kept ~s, now ~s" kept
                   (list (tuatara.defaults::trusted-project-key top)
                         (tuatara.io:path-stamp (concatenate 'string top ".git") :follow nil :failure nil))))
             (forget-trusted-under dir)
             (true (tuatara.git::git-reads-only-p top))
             (trust-test-repository dir)
             (tuatara.defaults::finish-state-writes)
             (false (tuatara.git::git-reads-only-p top))
             (is = 2 looks)
             ;; .git made a file naming a directory elsewhere: looked at again
             (sb-posix:rename (concatenate 'string top ".git") (concatenate 'string top "elsewhere"))
             (put-file (merge-pathnames ".git" dir) (format nil "gitdir: ~aelsewhere~%" top))
             (false (tuatara.git::git-reads-only-p top))
             (is = 3 looks))
        (sb-int:unencapsulate 'tuatara.git::git-real-directories-or-nil 'count-looks)))))

(define-test (git shadow-failure-not-taken-for-no-repository)
  ;; a failure of the shadow's own code reaches the caller; one of the disk under it gives no answer
  (with-test-directory (dir)
    (scratch-repository dir :trusted nil)
    (let ((tuatara-user:*untrusted-directories* (list (namestring dir))))
    (flet ((failing (condition)
             (sb-int:encapsulate 'tuatara.git::take-git-shadow 'fail
                                 (lambda (function &rest arguments)
                                   (declare (ignore function arguments))
                                   (error condition)))))
      (unwind-protect
           (progn
             (failing (make-condition 'simple-error :format-control "broken" :format-arguments '()))
             (true (handler-case (progn (tuatara.git:run-git (namestring dir) '("log" "-1")) nil)
                     (simple-error () t)))
             (sb-int:unencapsulate 'tuatara.git::take-git-shadow 'fail)
             (failing (make-condition 'tuatara.io:file-system-error :operation "copy" :path "x" :reason "full"))
             (is equal '(nil nil) (multiple-value-list (tuatara.git:run-git (namestring dir) '("log" "-1")))))
        (sb-int:unencapsulate 'tuatara.git::take-git-shadow 'fail))))))

(define-test (git shadow-settings-text)
  (let ((tab (string #\Tab)))
    (is string= (format nil "[core]~%~arepositoryformatversion = 0~%~abare = false~%~alogallrefupdates = false~%" tab tab tab)
        (tuatara.git::git-shadow-settings-text nil))
    (is string= (format nil "[core]~%~arepositoryformatversion = 1~%~abare = false~%~alogallrefupdates = false~%[extensions]~%~aobjectformat = sha256~%"
                        tab tab tab tab)
        (tuatara.git::git-shadow-settings-text '(("objectformat" "sha256"))))))

(define-test (git format-and-pretty-take-no-next-word)
  ;; git reads --pretty alone and --format only with an =, so the word after them is an option of its own:
  ;; an --output there would write, and is refused wherever it stands before a lone --
  (dolist (command '(("log") ("whatchanged") ("show") ("rev-list" "HEAD") ("reflog") ("reflog" "show")
                     ("stash" "list")))
    (dolist (more '(("--pretty" "--output=x" "--pretty=format:%B") ("--format" "--output=x") ("--pretty" "--output" "x")
                    ("--output-directory=x")))
      (true (tuatara.git::git-reading-refusal (append command more)) "~s" (append command more))))
  (true (tuatara.git::git-reading-refusal '("log" "--author" "--output=x")))
  (false (tuatara.git::git-reading-refusal '("log" "--pretty=oneline" "-1")))
  (false (tuatara.git::git-reading-refusal '("log" "--author" "me" "--format=%H")))
  (with-test-directory (dir)
    (scratch-repository dir)
    (with-looked-at-only (dir)
      (dolist (arguments '(("log" "--pretty" "--output=written" "--pretty=format:%B")
                           ("log" "--format" "--output=written")))
        (handler-case (progn (tuatara.git:run-git (namestring dir) arguments) (false t "~s ran" arguments))
          (tuatara.git::git-refused () (true t)))
        (false (probe-file (merge-pathnames "written" dir)) "~s wrote a file" arguments)))))

(define-test (git shadows-of-ended-sessions-deleted-away-from-the-editor)
  ;; the shadows crashed sessions left are deleted on a thread of their own, so a start never waits on them
  (let ((thread nil) (here sb-thread:*current-thread*))
    (sb-int:encapsulate 'tuatara.defaults:forget-abandoned-directories 'where
                        (lambda (f &rest arguments)
                          (setf thread sb-thread:*current-thread*)
                          (apply f arguments)))
    (unwind-protect
         (progn
           (tuatara.git:forget-old-git-shadows-later)
           (true (tuatara.runtime:wait-until (lambda () thread) 10))
           (false (eq thread here)))
      (sb-int:unencapsulate 'tuatara.defaults:forget-abandoned-directories 'where))))

(define-test (git shadow-copy-never-follows-a-link-put-in-place)
  ;; a link put in place of a file of git's own after it was examined is not followed into the copy
  (with-test-directory (dir)
    (let* ((top (tuatara.io:native dir))
           (secret (namestring (put-file (merge-pathnames "secret.txt" dir) "not git's")))
           (from (tuatara.io:path-join top "packed-refs"))
           (to (tuatara.io:path-join top "shadow/packed-refs"))
           (plain (tuatara.io:path-stamp secret :follow nil)))
      (tuatara.io:make-symbolic-link secret from)
      ;; the examination sees the file that was there before the link took its place
      (sb-int:encapsulate 'tuatara.io:path-stamp 'swapped
                          (lambda (f path &rest keys)
                            (if (equal path from) plain (apply f path keys))))
      (unwind-protect
           (handler-case (tuatara.git::git-copy-file
                          top from to "packed-refs" (tuatara.git::make-git-shadow (tuatara.io:path-join top "shadow/")))
             (tuatara.git::git-refused () nil))
        (sb-int:unencapsulate 'tuatara.io:path-stamp 'swapped))
      (false (tuatara.io:path-kind to :follow nil)))))

(define-test (git shadow-copy-says-what-failed)
  ;; a file of git's that cannot be opened is refused saying so, not as one replaced meanwhile
  (with-test-directory (dir)
    (let* ((top (tuatara.io:native dir))
           (from (namestring (put-file (merge-pathnames "packed-refs" dir) "refs")))
           (said nil))
      (sb-posix:chmod from 0)
      (unwind-protect
           (handler-case (tuatara.git::git-copy-file
                          top from (tuatara.io:path-join top "shadow/packed-refs") "packed-refs"
                          (tuatara.git::make-git-shadow (tuatara.io:path-join top "shadow/")))
             (tuatara.git::git-refused (c) (setf said (princ-to-string c))))
        (sb-posix:chmod from #o600))
      (true (and said (search "could not be opened" said)) "~a" said))))

(define-test (git shadow-index-copied-again-within-bounds)
  ;; an index copied again takes the place of its copy in what the shadow counts: read thirty times, it is never
  ;; refused as taking the shadow past its bounds
  (with-test-directory (dir)
    (let* ((top (tuatara.io:native dir))
           (gitdir (tuatara.io:path-join top "git/"))
           (shadow (tuatara.git::make-git-shadow (tuatara.io:path-join top "shadow/")))
           (tuatara.git::*git-shadow-most* 5000))
      (ensure-directories-exist (merge-pathnames "shadow/" dir))
      (put-file (ensure-directories-exist (merge-pathnames "git/index" dir)) (make-string 1000 :initial-element #\i))
      (dotimes (i 30)
        (setf (tuatara.git::git-shadow-index-stamps shadow) :none)
        (tuatara.git::git-copy-index top gitdir shadow))
      (is = 1000 (tuatara.git::git-shadow-copied shadow))
      (is = 1000 (tuatara.io:stamp-size (tuatara.io:path-stamp (tuatara.io:path-join top "shadow/index")))))))

(define-test (git shadow-logs-copied-again-whole)
  ;; logs copied again are made beside the old copy and put in its place: the shadow counts them once, and no
  ;; half-made copy is left
  (with-test-directory (dir)
    (let* ((top (tuatara.io:native dir))
           (gitdir (tuatara.io:path-join top "git/"))
           (shadow (tuatara.git::make-git-shadow (tuatara.io:path-join top "shadow/")))
           (tuatara.git::*git-shadow-most* 5000))
      (ensure-directories-exist (merge-pathnames "shadow/logs/" dir))
      (dolist (log '(("HEAD" 600) ("refs/heads/main" 400)))
        (put-file (ensure-directories-exist (merge-pathnames (concatenate 'string "git/logs/" (first log)) dir))
                  (make-string (second log) :initial-element #\l)))
      (dotimes (i 30)
        (setf (tuatara.git::git-shadow-logs-stamps shadow) :none)
        (tuatara.git::git-copy-logs top gitdir gitdir shadow :all))
      (is = 1000 (tuatara.git::git-shadow-copied shadow))
      (is = 400 (tuatara.io:stamp-size
                 (tuatara.io:path-stamp (tuatara.io:path-join top "shadow/logs/refs/heads/main"))))
      (is equal '("logs") (remove-if-not (lambda (name) (uiop:string-prefix-p "logs" name))
                                         (mapcar #'first (tuatara.io:directory-entries
                                                          (tuatara.io:path-join top "shadow/"))))))))

(define-test (git shadow-logs-left-nowhere-when-put-in-place-fails)
  ;; logs copied again whose putting in place fails, after a swap or without one, leave no copy beside the logs
  (dolist (failing '(:after-swap :without-swap))
    (with-test-directory (dir)
      (let* ((top (tuatara.io:native dir))
             (gitdir (tuatara.io:path-join top "git/"))
             (shadow (tuatara.git::make-git-shadow (tuatara.io:path-join top "shadow/")))
             (plain 0))
        (ensure-directories-exist (merge-pathnames "shadow/" dir))
        (put-file (ensure-directories-exist (merge-pathnames "git/logs/HEAD" dir)) "l")
        (tuatara.git::git-copy-logs top gitdir gitdir shadow :all)
        (setf (tuatara.git::git-shadow-logs-stamps shadow) :none)
        (sb-int:encapsulate 'tuatara.io:rename-path 'failing
                            (lambda (function from to &rest keys)
                              (let ((swap (getf keys :replace)))
                                (when (or (and (eq failing :without-swap) swap)
                                          (and (not swap) (> (incf plain) (if (eq failing :after-swap) 0 1))))
                                  (error 'tuatara.io:file-system-error :operation "rename" :path from
                                                                       :reason "refused by the test"))
                                (apply function from to keys))))
        (unwind-protect (ignore-errors (tuatara.git::git-copy-logs top gitdir gitdir shadow :all))
          (sb-int:unencapsulate 'tuatara.io:rename-path 'failing))
        (is equal '() (remove-if-not (lambda (name) (uiop:string-prefix-p "logs." name))
                                     (mapcar #'first (tuatara.io:directory-entries
                                                      (tuatara.io:path-join top "shadow/"))))
            "~a" failing)))))

(define-test (git shadow-logs-refused-counted-not)
  ;; logs refused part way through, as too large for the shadow, leave what the shadow counts as it was however
  ;; often they are tried
  (with-test-directory (dir)
    (let* ((top (tuatara.io:native dir))
           (gitdir (tuatara.io:path-join top "git/"))
           (shadow (tuatara.git::make-git-shadow (tuatara.io:path-join top "shadow/")))
           (tuatara.git::*git-shadow-most* 900))
      (ensure-directories-exist (merge-pathnames "shadow/" dir))
      (dolist (log '(("HEAD" 600) ("refs/heads/main" 400)))
        (put-file (ensure-directories-exist (merge-pathnames (concatenate 'string "git/logs/" (first log)) dir))
                  (make-string (second log) :initial-element #\l)))
      (dotimes (i 5)
        (setf (tuatara.git::git-shadow-logs-stamps shadow) :none)
        (false (ignore-errors (tuatara.git::git-copy-logs top gitdir gitdir shadow :all) t)))
      (is = 0 (tuatara.git::git-shadow-copied shadow))
      (is equal '() (remove-if-not (lambda (name) (uiop:string-prefix-p "logs" name))
                                   (mapcar #'first (tuatara.io:directory-entries
                                                    (tuatara.io:path-join top "shadow/"))))))))

(define-test (git config-reading-options-allowed)
  ;; each option of git config taken as only reading is one the reading rules let it be given
  (let ((allowed (getf (rest (assoc "config" tuatara.git::*git-reading-options* :test #'string=)) :options)))
    (dolist (option tuatara.git::*git-config-reading-options*)
      (true (member option allowed :test #'string=) "~a" option))))

(define-test (git submodule-status-read-where-looked-at-only)
  ;; a submodule's status only reads, so it runs in a repository looked at only; adding one does not
  (let ((buffer (tuatara.buffer:make-buffer "*git: looked at*" :text "")))
    (setf (tuatara.buffer:buffer-local buffer :git-top) "/nowhere/looked-at/"
          (tuatara.buffer:buffer-local buffer 'tuatara.git::git-look-only) "it is not trusted")
    (unwind-protect
         (progn
           (false (tuatara.git::git-look-only-refusal 'tuatara.git::git-submodule-status buffer))
           (true (tuatara.git::git-look-only-refusal 'tuatara.git::git-submodule-add buffer)))
      (tuatara.buffer:kill-buffer buffer))))

;; a file's repository looked at only is found once; a second on, it is looked for again aside, the editor
;; given the answer kept meanwhile, so that M-x and key hints asking it of every command never wait on the disk
(define-test (git look-only-looked-for-again-aside)
  (with-test-directory (dir)
    (scratch-repository dir)
    (with-looked-at-only (dir)
      (let ((buffer (tuatara.buffer:make-buffer "*looked at file*" :text ""))
            (caller sb-thread:*current-thread*) (here 0))
        (setf (tuatara.buffer:buffer-file buffer) (namestring (merge-pathnames "a.txt" dir)))
        (unwind-protect
             (progn
               (true (tuatara.git::git-look-only-here buffer))
               (let ((kept (tuatara.buffer:buffer-local buffer 'tuatara.git::git-look-only-seen)))
                 (decf (second (tuatara.runtime::kept-answer-found kept)) (* 2 internal-time-units-per-second))
                 (sb-int:encapsulate 'tuatara.io:path-stamp 'counted
                                     (lambda (f &rest args)
                                       (when (eq sb-thread:*current-thread* caller) (incf here))
                                       (apply f args)))
                 (true (tuatara.git::git-look-only-here buffer))
                 (is = 0 here)
                 (true (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime::kept-answer-looking kept))) 5))
                 (true (tuatara.git::git-look-only-here buffer))
                 (is = 0 here)))
          (sb-int:unencapsulate 'tuatara.io:path-stamp 'counted)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (git look-only-needs-a-new-enough-git)
  ;; a git too old to look at a repository not trusted refuses there, saying so
  (with-test-directory (dir)
    (scratch-repository dir)
    (with-looked-at-only (dir)
      (let ((tuatara.git::*git-versions* (git-versions-of '(2 39 5))))
        (is equal "git 2.39.5 is too old to look at a repository not trusted (2.41 or newer)"
            (handler-case (progn (tuatara.git:run-git (namestring dir) (list "log")) nil)
              (tuatara.git::git-refused (e)
                (let ((words (tuatara.io:file-system-error-reason e)))
                  (subseq words (+ 2 (search ": " words :from-end t))))))))
      ;; the git asked is the system's, the one run shut in, whatever git your PATH finds first
      (let ((system (namestring (merge-pathnames "system/" dir)))
            (tuatara.git::*git-versions* (make-hash-table :test 'equal)))
        (ensure-directories-exist (merge-pathnames "system/" dir))
        (put-file (merge-pathnames "system/git" dir) (format nil "#!/bin/sh~%echo git version 2.39.5~%"))
        (sb-posix:chmod (namestring (merge-pathnames "system/git" dir)) #o700)
        (let ((tuatara.io::*sandbox-path* (string-right-trim "/" system)))
          (is equal "git 2.39.5 is too old to look at a repository not trusted (2.41 or newer)"
              (handler-case (progn (tuatara.git:run-git (namestring dir) (list "log")) nil)
                (tuatara.git::git-refused (e)
                  (let ((words (tuatara.io:file-system-error-reason e)))
                    (subseq words (+ 2 (search ": " words :from-end t))))))))))))

(define-test (git look-only-words-checked-to-the-end)
  ;; words after a lone -- are names to every command but those reading paths there; formats alone are held
  ;; to the words that ask for more than reading, a reference's :mailmap among them; submodules stay unlooked at
  (dolist (words '(("branch" "--" "planted") ("tag" "--" "v9") ("remote" "--" "x") ("reflog" "--" "x")
                   ("config" "--list" "--" "x") ("status" "--ignore-submodules=none")
                   ("diff" "--ignore-submodules=dirty") ("for-each-ref" "--format=%(authorname:mailmap)")
                   ("branch" "-l" "--format" "%(committername:mailmap)") ("log" "--format=%G?")
                   ("log" "--pretty=format:%aN") ("shortlog" "--group=format:%GG" "HEAD")
                   ("shortlog" "--group=format:%aN" "HEAD") ("for-each-ref" "--sort=authorname:mailmap")
                   ("for-each-ref" "--sort" "committername:mailmap")))
    (true (tuatara.git::git-reading-refusal words) "~s" words))
  (dolist (words '(("log" "--" "a.txt") ("diff" "--" "a.txt") ("status" "--ignore-submodules=all")
                   ("log" "--grep=100%Growth") ("log" "--author" "%aN") ("log" "-S%cE") ("branch" "-l" "--" "x")
                   ("shortlog" "--group=author" "HEAD") ("for-each-ref" "--sort=-committerdate")))
    (false (tuatara.git::git-reading-refusal words) "~s" words))
  (with-test-directory (dir)
    (scratch-repository dir)
    (with-looked-at-only (dir)
      (dolist (arguments '(("branch" "--" "planted") ("tag" "--" "v9")))
        (handler-case (progn (tuatara.git:run-git (namestring dir) arguments) (false t "~s ran" arguments))
          (tuatara.git::git-refused () (true t))))
      (is equal (format nil "refs/heads/main~%")
          (tuatara.text:lenient-string
           (tuatara.git:run-git (namestring dir) (list "for-each-ref" "--format=%(refname)")))))))

(defun commit-graph-changed (dir)
  "Make the repository at DIR three commits, First, Second and Third, write
its commit-graph file, and change that file so that it says Third's parent
is First."
  (flet ((git (&rest words) (string-trim '(#\Newline) (apply #'git-output dir words))))
    (dolist (subject '("Second" "Third"))
      (put-file (merge-pathnames "a.txt" dir) (format nil "~a~%" subject))
      (git "commit" "-q" "-am" subject))
    (git "commit-graph" "write" "--reachable")
    (let* ((path (merge-pathnames ".git/objects/info/commit-graph" dir))
           (octets (alexandria:read-file-into-byte-vector path)))
      (flet ((number (at size) (loop with n = 0 for i below size do (setf n (+ (* n 256) (aref octets (+ at i))))
                                     finally (return n))))
        (let* ((chunks (loop for i below (aref octets 6) for at = (+ 8 (* 12 i))
                             collect (cons (map 'string #'code-char (subseq octets at (+ at 4))) (number (+ at 4) 8))))
               (names (cdr (assoc "OIDL" chunks :test #'string=)))
               (data (cdr (assoc "CDAT" chunks :test #'string=)))
               (hashes (loop for i below 3
                             collect (format nil "~(~{~2,'0x~}~)" (coerce (subseq octets (+ names (* 20 i))
                                                                                   (+ names (* 20 i) 20))
                                                                          'list))))
               (third (position (git "rev-parse" "HEAD") hashes :test #'string=))
               (first (position (git "rev-parse" "HEAD~2") hashes :test #'string=)))
          (setf (aref octets (+ data (* 36 third) 20 3)) first)
          (sb-posix:chmod (namestring path) #o644)
          (alexandria:write-byte-vector-into-file octets path :if-exists :supersede))))))

(define-test (git look-only-commit-graph-not-read)
  ;; a commit-graph file saying other parents than the commits do changes no history shown where looked at only
  (with-test-directory (dir)
    (scratch-repository dir)
    (commit-graph-changed dir)
    (with-looked-at-only (dir)
      (is equal (format nil "Third~%Second~%First~%")
          (tuatara.text:lenient-string (tuatara.git:run-git (namestring dir) (list "log" "--format=%s")))))))

(define-test (git look-only-odd-repositories-read)
  ;; looked at only, these are read: a repository whose path holds a colon and a quote, one with the extension
  ;; of worktrees written relative, one whose object format is given twice (the last counts); its worktrees are
  ;; its own, never the shadow's
  (with-test-directory (base)
    (let ((dir (sb-ext:parse-native-namestring (format nil "~acase-10:15 \"q\"/" (namestring base)))))
      (ensure-directories-exist dir)
      (scratch-repository dir)
      (with-looked-at-only (dir)
        (is equal (format nil "First~%")
            (tuatara.text:lenient-string (tuatara.git:run-git (namestring dir) (list "log" "--format=%s")))))))
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "config" "core.repositoryformatversion" "1")
    (git-output dir "config" "extensions.relativeWorktrees" "true")
    (with-open-file (out (merge-pathnames ".git/config" dir) :direction :output :if-exists :append)
      (format out "[extensions]~%	objectformat = sha256~%	objectformat = sha1~%"))
    (with-looked-at-only (dir)
      (is equal (format nil "First~%")
          (tuatara.text:lenient-string (tuatara.git:run-git (namestring dir) (list "log" "--format=%s"))))))
  (with-test-directory (dir)
    (let ((repository (merge-pathnames "repo/" dir)))
      (ensure-directories-exist repository)
      (scratch-repository repository)
      (git-output repository "worktree" "add" "-q" "-b" "side" "../tree")
      (with-looked-at-only (repository)
        (is equal (list (list (string-right-trim "/" (tuatara.defaults::real-directory (namestring repository))) "main")
                        (list (concatenate 'string (tuatara.defaults::real-directory (namestring dir)) "tree") "side"))
            (tuatara.git::git-worktrees nil (namestring repository)))))))

(define-test (git look-only-git-shut-in)
  ;; git reading a repository looked at only runs shut in, seeing the repository and its shadow alone, writing
  ;; only in the shadow's objects: by bwrap (status, a log read line by line and stopped, blame of the file as it
  ;; is), held by Landlock where there is no bwrap, and refused, saying why, where neither can hold it
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
    (let ((runs '()) (top (namestring dir)))
      (sb-int:encapsulate 'tuatara.io:sandbox-run 'counted
                          (lambda (function program arguments &rest keys)
                            (push (list program (getf keys :landlock) (getf keys :writable)) runs)
                            (apply function program arguments keys)))
      (unwind-protect
           (with-looked-at-only (dir)
             (multiple-value-bind (octets ok) (tuatara.git:run-git top (list "status" "--porcelain"))
               (true ok)
               (is equal (format nil " M a.txt~%") (tuatara.text:lenient-string octets)))
             (let ((lines '()))
               (true (nth-value 1 (tuatara.git:run-git top (list "log" "--format=%s")
                                                       :line (lambda (line) (push line lines) t))))
               (is equal '("First") lines))
             (true (search "two" (tuatara.text:lenient-string (tuatara.git:run-git top (list "blame" "a.txt")))))
             (true (>= (length runs) 3))
             (true (every (lambda (run) (and (search "git" (first run)) (null (second run)))) runs))
             (true (every (lambda (run)
                            (every (lambda (place) (uiop:string-suffix-p place "/objects")) (third run)))
                          runs))
             ;; no bwrap: held by Landlock
             (setf runs '())
             (let ((tuatara-user:*sandbox* nil))
               (multiple-value-bind (octets ok) (tuatara.git:run-git top (list "status" "--porcelain"))
                 (true ok)
                 (is equal (format nil " M a.txt~%") (tuatara.text:lenient-string octets)))
               (true (and runs (every #'second runs)))
               ;; neither: refused, saying why
               (let ((kept tuatara.io::**landlock**))
                 (setf tuatara.io::**landlock** (list nil "no Landlock in this test"))
                 (unwind-protect
                      (is equal :refused
                          (handler-case (progn (tuatara.git:run-git top (list "status" "--porcelain")) nil)
                            (tuatara.git::git-refused (e)
                              (and (search "no Landlock in this test" (princ-to-string e)) :refused))))
                   (setf tuatara.io::**landlock** kept)))))
        (sb-int:unencapsulate 'tuatara.io:sandbox-run 'counted)))))

(define-test (git look-only-git-held-reads-a-large-repository)
  ;; held by Landlock, git reads a repository of thousands of files, where git status starts threads: no limit
  ;; counts the processes of your whole account
  (with-test-directory (dir)
    (scratch-repository dir)
    (dotimes (i 2000)
      (alexandria:write-string-into-file (format nil "~d~%" i) (merge-pathnames (format nil "f~d.txt" i) dir)))
    (git-output dir "add" ".")
    (git-output dir "commit" "-q" "-m" "Many")
    (put-file (merge-pathnames "f7.txt" dir) (format nil "seven~%"))
    (with-looked-at-only (dir)
      (let ((tuatara-user:*sandbox* nil))
        (multiple-value-bind (octets ok too-large said)
            (tuatara.git:run-git (namestring dir) (list "status" "--porcelain") :errors t)
          (declare (ignore too-large))
          (true ok "~a" said)
          (is equal (format nil " M f7.txt~%") (tuatara.text:lenient-string octets)))
        (multiple-value-bind (octets ok too-large said)
            (tuatara.git:run-git (namestring dir) (list "diff" "--stat") :errors t)
          (declare (ignore too-large))
          (true ok "~a" said)
          (true (search "f7.txt" (tuatara.text:lenient-string octets))))))))

(define-test (git look-only-alternates-naming-home-refused)
  ;; a repository whose alternates name your home directory is not read, with bwrap and without it: git would
  ;; be shown the home, or held by Landlock with it to read
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((home (first (tuatara.io::home-directory-names))))
      (alexandria:write-string-into-file (format nil "~a~%" (string-right-trim "/" home))
                                         (merge-pathnames ".git/objects/info/alternates" dir))
      (with-looked-at-only (dir)
        (dolist (sandbox '(t nil))
          (let ((tuatara-user:*sandbox* sandbox))
            (tuatara.git::forget-git-shadow (namestring dir))
            (is equal :refused
                (handler-case (progn (tuatara.git:run-git (namestring dir) (list "log" "--format=%s")) nil)
                  (tuatara.git::git-refused (e)
                    (and (search "may not be shown" (princ-to-string e)) :refused)))
                "with *sandbox* ~a" sandbox)))))))

(define-test (git submodules-read-where-looked-at-only)
  ;; looked at only, the submodules are those .gitmodules names that the index records, read for those paths
  ;; alone; a path ending in brackets is kept whole for one not checked out
  (is equal "docs (old)" (tuatara.git::git-submodule-line-path "-0123456789abcdef docs (old)"))
  (is equal "docs" (tuatara.git::git-submodule-line-path " 0123456789abcdef docs (v1.0)"))
  (with-test-directory (dir)
    (scratch-repository dir)
    (let ((hash (string-trim '(#\Newline) (git-output dir "rev-parse" "HEAD"))) (asked '()))
      (git-output dir "update-index" "--add" "--cacheinfo" (format nil "160000,~a,lib/sub" hash))
      (put-file (merge-pathnames ".gitmodules" dir) (format nil "[submodule \"sub\"]~%	path = lib/sub~%	url = x~%"))
      (sb-int:encapsulate 'tuatara.git:run-git 'asked (lambda (function directory arguments &rest keys)
                                                       (push arguments asked)
                                                       (apply function directory arguments keys)))
      (unwind-protect
           (with-looked-at-only (dir)
             (is equal '(("lib/sub" "not looked into"))
                 (tuatara.git::git-submodules (tuatara.defaults::%make-hash-job :what "git") (namestring dir))))
        (sb-int:unencapsulate 'tuatara.git:run-git 'asked))
      (true (find-if (lambda (arguments) (and (equal (first arguments) "ls-files") (member "lib/sub" arguments
                                                                                          :test #'equal)))
                     asked)))))

(define-test (git stash-shown-where-looked-at-only)
  ;; looked at only, RET on a stash of the status shows it, as git stash show is given it
  (with-test-directory (dir)
    (scratch-repository dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "one~%two~%"))
    (git-output dir "stash" "push" "-q" "-m" "Parked")
    (with-looked-at-only (dir)
      (let ((f (git-session dir "a.txt"
                            (list "M-< C-s s t a s h @ RET RET"
                                  (list :until (lambda () (git-buffer-named "*git stash@{0}*")))))))
        (false (tuatara.frontend.fake:fake-frame-showing f "not given --end-of-options"))
        (true (search "+two" (tuatara.buffer:buffer-string (git-buffer-named "*git stash@{0}*")))))
      (kill-buffers-visiting dir))))

(define-test (git shadow-made-while-head-moves-made-again)
  ;; a checkout while a shadow is being copied: the next run of git reads the branch checked out, not the one before
  (with-test-directory (dir)
    (scratch-repository dir)
    (git-output dir "branch" "two")
    (let ((top (tuatara.git:repository-top (namestring dir))) (moved nil))
      (multiple-value-bind (directory common) (tuatara.git::git-real-directories top)
        (flet ((head ()
                 (multiple-value-bind (shadow place) (tuatara.git::take-git-shadow top directory common)
                   (prog1 (alexandria:read-file-into-string
                           (concatenate 'string (tuatara.git::git-shadow-directory shadow) "HEAD"))
                     (tuatara.git::let-go-of-git-shadow shadow place)))))
          (sb-int:encapsulate 'tuatara.git::git-copy-tree 'moves
                              (lambda (copy &rest arguments)
                                (unless moved (setf moved t) (git-output dir "checkout" "-q" "two"))
                                (apply copy arguments)))
          (unwind-protect (head) (sb-int:unencapsulate 'tuatara.git::git-copy-tree 'moves))
          (is equal (format nil "ref: refs/heads/two~%") (head))
          ;; and once nothing moves, the same shadow serves
          (is = 0 (nth-value 1 (counting-calls (tuatara.git::make-git-shadow-of) (head)))))))))

(define-test (git linked-worktree-head-log-read-again)
  ;; the log of a linked worktree's HEAD, in the worktree's own directory, is copied again once it changed
  (with-test-directory (dir)
    (let* ((top (tuatara.io:native dir))
           (common (tuatara.io:path-join top "git/"))
           (own (tuatara.io:path-join top "git/worktrees/tree/"))
           (shadow (tuatara.git::make-git-shadow (tuatara.io:path-join top "shadow/"))))
      (ensure-directories-exist (merge-pathnames "shadow/logs/" dir))
      (put-file (ensure-directories-exist (merge-pathnames "git/logs/HEAD" dir)) "main")
      (dolist (text '("one" "one more"))
        (put-file (ensure-directories-exist (merge-pathnames "git/worktrees/tree/logs/HEAD" dir)) text)
        (tuatara.git::git-copy-logs top own common shadow :all)
        (is equal text (alexandria:read-file-into-string (merge-pathnames "shadow/logs/HEAD" dir)))))))

(define-test (git branch-in-a-table-not-known)
  ;; where references are in a table, the file HEAD names no branch: none is told, and none said to be detached
  (with-test-directory (dir)
    (uiop:run-program (list "git" "init" "-q" "--ref-format=reftable" "-b" "main" (namestring dir)))
    (let ((trees (tuatara.git::git-worktrees-read (tuatara.git:repository-top (namestring dir)))))
      (is equal '(nil t) (rest (first trees)))
      (is equal "(branch not known)"
          (tuatara.command:candidate-annotation (first (tuatara.git::git-worktree-candidates trees)))))))
