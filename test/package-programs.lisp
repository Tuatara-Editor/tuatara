;;;; test/package-programs.lisp --- The programs a package runs: found by its setting, too old refused, behind said.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test package-programs
  :description "A package says which program it runs and which version of it; too old is refused, else behind said.")

(defvar tuatara-user::*demo-program* "demo-tool"
  "The setting of the test's package naming its program.")

(defun put-demo-program (path version)
  "Write at PATH a program that says VERSION for --version."
  (tuatara.io:ensure-directories path)
  (tuatara.io:replace-file path (format nil "#!/bin/sh~%[ \"$1\" = --version ] && echo 'demo-tool ~a (built 2026.11)'~%"
                                        version))
  (sb-posix:chmod path #o700))

(defmacro with-demo-package ((path &rest options) &body body)
  "Run BODY with a package called demo that declared a program by the setting
*DEMO-PROGRAM* and OPTIONS, the setting naming PATH, a file in a new directory,
and no program's version asked yet. Skipped where there is no sandbox."
  (alexandria:with-gensyms (dir)
    `(with-test-directory (,dir)
       (unless (eq :ready (tuatara.io:sandbox-status)) (skip "no sandbox here"))
       (let* ((,path (concatenate 'string (tuatara.io:native ,dir) "bin/demo-tool"))
              (tuatara-user::*demo-program* ,path)
              (tuatara.packages::*program-versions* (make-hash-table :test #'equal :synchronized t))
              (tuatara.packages:*package-needs* '()))
         (let ((tuatara.packages::*loading-package-name* "demo"))
           (tuatara.packages:declare-package-needs
            (list "demo-tool" "tries things" :setting 'tuatara-user::*demo-program* ,@options)))
         ,@body))))

(defun said-on-a-job (function)
  "What FUNCTION, called on a job's thread, returned, or the words of its refusal."
  (let* ((said nil)
         (needs tuatara.packages:*package-needs*) (versions tuatara.packages::*program-versions*)
         (program tuatara-user::*demo-program*)
         (job (tuatara.defaults::work-later nil "asking"
                                            (lambda ()
                                              (let ((tuatara.packages:*package-needs* needs)
                                                    (tuatara.packages::*program-versions* versions)
                                                    (tuatara-user::*demo-program* program))
                                                (setf said (handler-case (funcall function)
                                                             (tuatara.runtime:refusal (r) (princ-to-string r))))))
                                            #'identity)))
    (wait-for-status (lambda () (tuatara.runtime:job-status job)))
    (tuatara.runtime:forget-job job)
    said))

(define-test (package-programs too-old-refused)
  (with-demo-package (path :oldest "1.2.0" :newest "1.4.0" :install "get it from example.org")
    (flet ((asked () (said-on-a-job (lambda () (tuatara.packages:package-program 'tuatara-user::*demo-program*)))))
      (true (search "Cannot find" (asked)) "no such program")
      (put-demo-program path "1.10.0")
      (is equal path (asked) "each number is compared, not its first figure")
      (put-demo-program path "1.3.9")
      (is equal path (asked) "behind is no reason to refuse")
      (put-demo-program path "1.1.9")
      (let ((said (asked)))
        (true (search "The package demo needs demo-tool 1.2.0 or later, and " said) "~a" said)
        (true (search " is 1.1.9: get it from example.org" said) "~a" said))
      ;; a program that does not say is let pass
      (tuatara.io:replace-file path (format nil "#!/bin/sh~%exit 3~%"))
      (is equal path (asked)))))

(define-test (package-programs never-asked-on-the-editor-thread)
  ;; not known yet, it is let pass and not run; asked in the background, it is refused at once from then on
  (with-demo-package (path :oldest "1.2.0")
    (put-demo-program path "1.0.0")
    (is equal path (tuatara.packages:package-program 'tuatara-user::*demo-program*))
    (is = 0 (hash-table-count tuatara.packages::*program-versions*))
    (said-on-a-job (lambda () (tuatara.packages:package-program 'tuatara-user::*demo-program*)))
    (fail (tuatara.packages:package-program 'tuatara-user::*demo-program*) 'tuatara.runtime:refusal)))

(define-test (package-programs asked-once-for-each-file)
  (with-demo-package (path :oldest "1.0")
    (put-demo-program path "1.5.0")
    (let ((asked 0))
      (sb-int:encapsulate 'tuatara.packages::ask-program-version 'counted
                          (lambda (function path name) (incf asked) (funcall function path name)))
      (unwind-protect
           (flet ((ask () (said-on-a-job (lambda () (tuatara.packages:package-program 'tuatara-user::*demo-program*)))))
             (dotimes (i 3) (ask))
             (is = 1 asked)
             (put-demo-program path "1.5.10")
             (ask)
             (is = 2 asked))
        (sb-int:unencapsulate 'tuatara.packages::ask-program-version 'counted)))))

(define-test (package-programs large-program-says-its-version)
  ;; one whose libraries take more than *SANDBOX-MEMORY* as it starts (facematch) is asked all the same
  (with-demo-package (path :oldest "1.0")
    (put-demo-program path "1.5.0")
    (tuatara.io:replace-file path (format nil "#!/bin/sh~%limit=$(ulimit -v)~%~
                                               [ \"$limit\" = unlimited ] || [ \"$limit\" -ge 3000000 ] || exit 1~%~
                                               echo demo-tool 1.5.0~%"))
    (is equal "1.5.0" (said-on-a-job (lambda () (tuatara.packages::program-version path "demo-tool"))))))

(define-test (package-programs behind-said-in-words)
  (with-demo-package (path :oldest "1.2.0" :newest "1.4.0" :install "get it from example.org")
    (flet ((words ()
             (said-on-a-job (lambda ()
                              (let ((need (second (first tuatara.packages:*package-needs*))))
                                (multiple-value-bind (path version state) (tuatara.packages:package-need-state need)
                                  (and state
                                       (tuatara.packages::package-need-words "demo" need path version state))))))))
      (put-demo-program path "1.4.0")
      (is eq nil (words))
      (put-demo-program path "1.3.0")
      (let ((said (words)))
        (true (search "The package demo was released with demo-tool 1.4.0, and " said) "~a" said)
        (true (search " is 1.3.0: get it from example.org" said) "~a" said)))))

(define-test (package-programs in-self-check)
  (with-demo-package (path :required t :oldest "1.2.0" :newest "1.4.0" :install "get it from example.org")
    (flet ((report ()
             (let ((rows (said-on-a-job
                          (lambda ()
                            (cdr (assoc "Package demo" (tuatara.defaults::self-check-programs) :test #'string=)))))
                   (tuatara.defaults::*self-check-pieces* '()))
               (tuatara.defaults::write-self-check-programs (list (cons "Package demo" rows)))
               (tuatara.defaults::pieces-text (reverse tuatara.defaults::*self-check-pieces*)))))
      (let ((text (report)))
        (true (search "✘ demo-tool: tries things (not found: " text) "~a" text))
      (put-demo-program path "1.4.0")
      (let ((text (report)))
        (true (search "✓ demo-tool: tries things (" text) "~a" text)
        (true (search "demo-tool 1.4.0)" text) "~a" text))
      (put-demo-program path "1.3.0")
      (let ((text (report)))
        (true (search "✓ demo-tool" text) "~a" text)
        (true (search "demo-tool 1.3.0; 1.4.0 is out: get it from example.org)" text) "~a" text))
      (put-demo-program path "1.1.0")
      (let ((text (report)))
        (true (search "✘ demo-tool" text) "~a" text)
        (true (search "demo-tool 1.1.0; 1.2.0 or later is needed: get it from example.org)" text) "~a" text))
      (tuatara.io:replace-file path (format nil "#!/bin/sh~%exit 3~%"))
      (let ((text (report)))
        (true (search "demo-tool, version not known)" text) "~a" text))
      ;; a setting that holds no name is said in its row, the rest of the report still made
      (dolist (wrong (list 12 'foo #p"/bin/sh"))
        (setf tuatara-user::*demo-program* wrong)
        (let ((text (report)))
          (true (search "✘ demo-tool" text) "~a" text)
          (true (search "not the name of a program" text) "~a" text))))))

(define-test (package-programs version-read-from-what-is-printed)
  (loop for (text version) in '(("csvdt 1.4.3" "1.4.3") ("demo-tool 2" "2") ("demo-tool, version 3.1 (2026)" "3.1")
                                ("Python 3.12.1
demo-tool 1.0.0" "1.0.0")
                                ("Version: ImageMagick 7.1.1-47" "7.1.1") ("demo-tool 1.2.0-rc1" "1.2.0-rc1")
                                ("built in 2026" nil) ("" nil))
        do (is equal version (tuatara.packages::version-in text (if (search "csvdt" text) "csvdt" "demo-tool"))
               "~s" text))
  (true (tuatara.packages::older-version-p "1.2.0-rc1" "1.2.0") "a release candidate comes before its release"))

(define-test (package-programs not-asked-is-asked-again)
  ;; the sandbox away for once: not known then, and asked again, the program too old refused
  (with-demo-package (path :oldest "1.2.0")
    (put-demo-program path "1.0.0")
    (flet ((ask () (said-on-a-job (lambda () (tuatara.packages:package-program 'tuatara-user::*demo-program*)))))
      (sb-int:encapsulate 'tuatara.io:sandbox-run 'away
                          (lambda (function &rest arguments)
                            (declare (ignore function arguments))
                            (values (make-array 0 :element-type '(unsigned-byte 8)) :unavailable "")))
      (unwind-protect (is equal path (ask))
        (sb-int:unencapsulate 'tuatara.io:sandbox-run 'away))
      (true (search "needs demo-tool 1.2.0 or later" (ask))))))

(define-test (package-programs newest-alone-asks-nothing)
  ;; a version that can refuse nothing is not asked for when the program is about to run
  (with-demo-package (path :newest "1.4.0")
    (put-demo-program path "1.0.0")
    (is equal path (said-on-a-job (lambda () (tuatara.packages:package-program 'tuatara-user::*demo-program*))))
    (is = 0 (hash-table-count tuatara.packages::*program-versions*))))

(define-test (package-programs declared-wrongly)
  (let ((tuatara.packages::*loading-package-name* "demo") (tuatara.packages:*package-needs* '()))
    (fail (tuatara.packages:declare-package-needs '("x" "y" :olddest "1.0")) 'tuatara.runtime:refusal)
    (dolist (options (list '(:oldest "1.0") '(:setting tuatara-user::*demo-program* :oldest 1.2)
                           '(:setting tuatara-user::*demo-program* :newest "v-two")
                           (list :setting (make-symbol "*NOT-YET*")) '(:setting "demo-tool")))
      (fail (tuatara.packages:declare-package-needs (list* "x" "y" options)) 'tuatara.runtime:refusal "~s" options))
    (fail (tuatara.packages:package-program 'tuatara-user::*demo-program*) 'tuatara.runtime:refusal)))

(defun said-after-update (packages pattern)
  "What *Messages* says that matches the regular expression PATTERN once
package-update is done with PACKAGES, names of WITH-PACKAGE-REPOSITORY's, the
first of which needs a newer demo-tool than is here."
  (let ((was tuatara-user::*demo-program*) (name (first packages)) (tuatara-user:*package-ask-before-loading* nil)
        (said nil))
    (with-test-directory (programs)
      (with-package-repository (dir where)
        (let ((path (concatenate 'string (tuatara.io:native programs) "bin/demo-tool")))
          (put-demo-program path "1.3.0")
          (unwind-protect
               (progn
                 (setf tuatara-user::*demo-program* path)
                 (auto-save-session
                  (append
                   (loop for package in packages
                         collect (let ((package package))
                                   (list :until (lambda () (tuatara-user:load-package package :source where) t))))
                   (list (list :until (lambda () (every #'tuatara.packages::package-loaded-p packages)))
                         (list :until (lambda () (null tuatara.packages::*packages-in-hand*)))
                         (list :until (lambda ()
                                        (let ((tuatara.packages::*loading-package-name* name))
                                          (tuatara.packages:declare-package-needs
                                           '("demo-tool" "tries things" :setting tuatara-user::*demo-program*
                                             :newest "1.4.0" :install "get it from example.org")))
                                        t))
                         "M-x p a c k a g e - u p d a t e RET"
                         (list :until (lambda ()
                                        (let ((messages (tuatara.buffer:find-buffer "*Messages*")))
                                          (setf said (and messages
                                                          (cl-ppcre:scan-to-strings
                                                           pattern (tuatara.buffer:buffer-string messages)))))))))))
            (setf tuatara-user::*demo-program* was
                  tuatara.packages:*package-needs*
                  (tuatara.packages::alist-without name tuatara.packages:*package-needs*))))))
    said))

(define-test (package-programs behind-said-after-the-update)
  ;; package-update, the packages themselves up to date: a program older than one was released with is said
  (unless (eq :ready (tuatara.io:sandbox-status)) (skip "no sandbox here"))
  (true (said-after-update '("pkgone")
                           "(?m)^\\S+  The package pkgone was released with demo-tool 1.4.0, and .* is 1.3.0: get"))
  ;; with several, in one message with the end of the update, neither taking the other's place
  (true (said-after-update '("pkgone" "pkgtwo")
                           "packages are loaded\\. The package pkgone was released with demo-tool 1.4.0, and ")))

;;; Fetched on a yes

(defun demo-program-file (path version)
  "A file at PATH holding a program that says VERSION, and the :FETCH of a need
that names it for this computer's processor."
  (put-demo-program path version)
  (list (list (if (string= (machine-type) "ARM64") "aarch64" "x86_64") "https://example.org/demo-tool"
              (tuatara.io:stamp-size (tuatara.io:path-stamp path)) (tuatara.defaults::file-sha256 path))))

(defmacro with-program-to-fetch ((need served &key (version "1.4.0")) &body body)
  "Run BODY with the package demo, fetched from a repository, loaded: its program
demo-tool is not on the PATH, and NEED says it can be fetched, of VERSION. What
is fetched is the file at SERVED, read in place of the address."
  (alexandria:with-gensyms (dir)
    `(with-test-directory (,dir)
       (let* ((,served (concatenate 'string (tuatara.io:native ,dir) "served"))
              (tuatara-user::*demo-program* "demo-tool")
              (tuatara-user:*packages-directory* (tuatara.io:ensure-private-directory
                                                  (concatenate 'string (tuatara.io:native ,dir) "packages/")))
              (tuatara.packages::*declared-packages* '(("demo" "https://example.org/demo.git" nil nil nil)))
              (tuatara.packages::*programs-declined* '())
              (tuatara.packages::*programs-in-hand* '())
              (tuatara.packages:*package-needs* '()))
         (declare-demo-program ,served ,version)
         (sb-int:encapsulate 'tuatara.packages::curl-command 'served
                             (lambda (function address size)
                               (declare (ignore function address size))
                               (list "/bin/cat" ,served)))
         (unwind-protect
              (symbol-macrolet ((,need (second (first tuatara.packages:*package-needs*))))
                ,@body)
           (sb-int:unencapsulate 'tuatara.packages::curl-command 'served))))))

(defun declare-demo-program (served version &key oldest)
  "Have the package demo declare that demo-tool of VERSION, written at SERVED, can
be fetched, and that it works with OLDEST and later."
  (let ((tuatara.packages::*loading-package-name* "demo"))
    (tuatara.packages:declare-package-needs
     (list "demo-tool" "tries things" :setting 'tuatara-user::*demo-program* :newest version :oldest oldest
                                      :install "get it from example.org"
                                      :fetch (demo-program-file served version)))))

(defun fetch-demo-program (need)
  "Fetch NEED's program as a yes does; the words of its refusal, or NIL when it is fetched."
  (let ((job (tuatara.packages::make-program-fetch need (tuatara.packages::need-file-path need)
                                                   (tuatara.packages::need-file need))))
    (handler-case (progn (tuatara.packages::fetch-program job) nil)
      (tuatara.runtime:refusal (r) (princ-to-string r)))))

(define-test (package-programs fetched-and-found)
  (with-program-to-fetch (need served)
    (let ((path (tuatara.packages::need-file-path need)))
      (true (tuatara.packages::need-to-fetch-p need))
      (true (search "M-x package-fetch-program fetches 1.4.0" (tuatara.packages::need-remedy need)))
      (is eq nil (fetch-demo-program need))
      (is equal path (tuatara.packages:package-program 'tuatara-user::*demo-program*))
      (is = #o500 (logand #o777 (tuatara.io:stamp-mode (tuatara.io:path-stamp path))))
      (false (tuatara.packages::need-to-fetch-p need))
      ;; the package's next version: the one fetched serves until the new one is, and goes then
      (declare-demo-program served "1.5.0")
      (is equal path (tuatara.packages:package-program 'tuatara-user::*demo-program*))
      (true (tuatara.packages::need-to-fetch-p need))
      (is eq nil (fetch-demo-program need))
      (is equal (tuatara.packages::need-file-path need)
          (tuatara.packages:package-program 'tuatara-user::*demo-program*))
      (is eq nil (tuatara.io:path-kind path)))))

(define-test (package-programs another-file-is-not-kept)
  (with-program-to-fetch (need served)
    (let ((whole (alexandria:read-file-into-string served)))
      (loop for (text words) in (list (list (substitute #\x #\o whole) "its SHA-256 is")
                                      (list (concatenate 'string whole "#") "is larger than")
                                      (list (subseq whole 1) "octets, not the")
                                      (list "" "0 octets"))
            do (tuatara.io:replace-file served text)
               (let ((said (fetch-demo-program need)))
                 (true (search words said) "~a" said))
               ;; nothing of it is left, whole or in part
               (is equal '() (tuatara.packages::own-entries (tuatara.packages::need-programs-directory need)
                                                            :directory))
               (fail (tuatara.packages:package-program 'tuatara-user::*demo-program*) 'tuatara.runtime:refusal)))))

(define-test (package-programs curl-failing-is-said)
  (with-program-to-fetch (need served)
    (delete-file served)
    (true (search "No such file" (fetch-demo-program need)))))

(define-test (package-programs own-program-is-never-replaced)
  (with-program-to-fetch (need served)
    ;; a path in the setting, there or not, and a program of another name: put right by hand
    (dolist (named (list served "/nowhere/demo-tool" "other-tool"))
      (let ((tuatara-user::*demo-program* named))
        (false (tuatara.packages::need-to-fetch-p need) "~a" named)))
    (fetch-demo-program need)
    (let ((tuatara-user::*demo-program* served))
      (is equal served (tuatara.packages:package-program 'tuatara-user::*demo-program*)))
    (let ((tuatara-user::*demo-program* "other-tool"))
      (fail (tuatara.packages:package-program 'tuatara-user::*demo-program*) 'tuatara.runtime:refusal))
    ;; one on the PATH is used before the one fetched
    (sb-int:encapsulate 'tuatara.packages::user-program-path 'on-the-path
                        (lambda (function name &key setting)
                          (declare (ignore function name setting))
                          served))
    (unwind-protect (is equal served (tuatara.packages:package-program 'tuatara-user::*demo-program*))
      (sb-int:unencapsulate 'tuatara.packages::user-program-path 'on-the-path))))

(define-test (package-programs fetched-only-for-a-fetched-package)
  (with-program-to-fetch (need served)
    (let ((tuatara.packages::*declared-packages* '(("demo" "/srv/demo/" nil nil nil))))
      (false (tuatara.packages::need-to-fetch-p need))
      (is equal "get it from example.org" (tuatara.packages::need-remedy need)))))

(define-test (package-programs fetched-over-https-alone)
  (let ((command (tuatara.packages::curl-command "https://example.org/x" 12)))
    (loop for (option value) in '(("--proto" "=https") ("--proto-redir" "=https") ("--max-filesize" "12"))
          do (is equal value (second (member option command :test #'string=))))
    ;; first, or curl reads your own settings; the address after --, or it could be an option
    (is equal "--disable" (second command))
    (is equal '("--" "https://example.org/x") (last command 2)))
  (let ((tuatara.packages::*loading-package-name* "demo") (tuatara.packages:*package-needs* '())
        (sum (make-string 64 :initial-element #\a)))
    (flet ((declared (&rest file)
             (tuatara.packages:declare-package-needs
              (list "x" "y" :setting 'tuatara-user::*demo-program* :newest "1.0" :fetch (list file)))))
      (true (declared "x86_64" "https://example.org/x" 12 sum))
      (loop for file in `(("x86_64" "http://example.org/x" 12 ,sum) ("x86_64" "file:///etc/passwd" 12 ,sum)
                          ("x86_64" "https://example.org/a b" 12 ,sum)
                          ("x86_64" "https://github.com@example.org/x" 12 ,sum)
                          ("x86_64" "https://example.org/x" 0 ,sum)
                          ("x86_64" ,(format nil "https://example.org/x~%") 12 ,sum)
                          ("x86_64" "https://example.org/x" 12 "abc") ("x86_64" "https://example.org/x" 12))
            do (fail (apply #'declared file) 'tuatara.runtime:refusal "~s" file)))
    (fail (tuatara.packages:declare-package-needs
           `("x" "y" :setting tuatara-user::*demo-program* :fetch (("x86_64" "https://example.org/x" 12 ,sum))))
        'tuatara.runtime:refusal)))

(define-test (package-programs asked-once-the-command-ends)
  ;; a command that needs the program is refused, then asks; no is kept to for the session, and the command asks again
  (with-program-to-fetch (need served)
    ;; with no editor to ask in, nothing is left waiting for an answer
    (let ((tuatara.command:*editor* nil))
      (fail (tuatara.packages:package-program 'tuatara-user::*demo-program*) 'tuatara.runtime:refusal)
      (is equal '() tuatara.packages::*programs-in-hand*))
    (let ((asked 0) (deferred '()) (answer nil))
      (sb-int:encapsulate 'tuatara.command:defer-action 'kept
                          (lambda (function action &rest keys)
                            (declare (ignore function keys))
                            (push action deferred)))
      (sb-int:encapsulate 'tuatara.command:y-or-n-p* 'answered
                          (lambda (function prompt &key details &allow-other-keys)
                            (declare (ignore function))
                            (incf asked)
                            (true (search "Fetch demo-tool 1.4.0 (" prompt) "~a" prompt)
                            (true (search "https://example.org/demo-tool" details))
                            answer))
      (unwind-protect
           (flet ((run ()
                    (sb-int:encapsulate 'tuatara.command:running-editor 'here
                                        (lambda (function) (declare (ignore function)) t))
                    (unwind-protect
                         (let ((tuatara.command:*command-running* t))
                           (is eq nil (tuatara.packages:package-program 'tuatara-user::*demo-program* :quietly t))
                           (is equal '() deferred "asked quietly, nothing is offered")
                           (fail (tuatara.packages:package-program 'tuatara-user::*demo-program*)
                               'tuatara.runtime:refusal))
                      (sb-int:unencapsulate 'tuatara.command:running-editor 'here))
                    (loop while deferred do (funcall (pop deferred)))))
             (run)
             (is = 1 asked)
             (run)
             (is = 1 asked "said no to")
             (setf answer t)
             (tuatara.packages::package-fetch-program)
             (loop while deferred do (funcall (pop deferred)))
             (is = 2 asked)
             (wait-for-status (lambda ()
                                (if (tuatara.packages::fetched-program-path need) :done :running))))
        (sb-int:unencapsulate 'tuatara.command:defer-action 'kept)
        (sb-int:unencapsulate 'tuatara.command:y-or-n-p* 'answered))
      (is equal (tuatara.packages::need-file-path need)
          (tuatara.packages:package-program 'tuatara-user::*demo-program*)))))

(define-test (package-programs second-program-leaves-the-first)
  (with-program-to-fetch (need served)
    (fetch-demo-program need)
    (let ((first need))
      (let ((tuatara.packages::*loading-package-name* "demo"))
        (tuatara.packages:declare-package-needs
         (list "demo-two" "tries more" :setting 'tuatara-user::*demo-program* :newest "2.0"
                                       :fetch (demo-program-file served "2.0"))))
      (is eq nil (fetch-demo-program need))
      (true (tuatara.packages::fetched-program-path need))
      (true (tuatara.packages::fetched-program-path first)))))

(define-test (package-programs fetched-one-on-the-path-is-still-fetched)
  ;; its directory on the PATH, as for a terminal: still no program of your own, so the newer one is offered
  (with-program-to-fetch (need served)
    (fetch-demo-program need)
    (let ((path (tuatara.packages::fetched-program-path need)))
      (sb-int:encapsulate 'tuatara.packages::user-program-path 'on-the-path
                          (lambda (function name &key setting)
                            (declare (ignore function name setting))
                            path))
      (unwind-protect
           (progn
             (false (tuatara.packages::need-to-fetch-p need))
             (declare-demo-program served "1.5.0")
             (is equal path (tuatara.packages:package-program 'tuatara-user::*demo-program*))
             (true (tuatara.packages::need-to-fetch-p need)))
        (sb-int:unencapsulate 'tuatara.packages::user-program-path 'on-the-path)))))

(define-test (package-programs nothing-deleted-through-a-link)
  (with-program-to-fetch (need served)
    (let* ((programs (string-right-trim "/" (tuatara.packages::need-programs-directory need)))
           (elsewhere (concatenate 'string (tuatara.io:parent-path served) "elsewhere/"))
           (precious (concatenate 'string elsewhere "precious/file")))
      (tuatara.io:ensure-directories precious)
      (tuatara.io:replace-file precious "kept")
      (tuatara.io:ensure-private-directory (tuatara.io:parent-path programs))
      (sb-posix:symlink elsewhere programs)
      (true (search "leads out of the packages directory" (fetch-demo-program need)))
      (is equal '("precious") (mapcar #'first (tuatara.io:directory-entries elsewhere)) "nothing made there either")
      (is eq :regular (tuatara.io:path-kind precious)))))

(define-test (package-programs one-come-meanwhile-is-kept)
  ;; another session fetched it while this one asked: not fetched again, nor lost when it cannot be
  (with-program-to-fetch (need served)
    (fetch-demo-program need)
    (delete-file served)
    (is eq nil (fetch-demo-program need))
    (true (tuatara.packages::fetched-program-path need))))

(define-test (package-programs fetched-one-too-old-is-refused-at-once)
  ;; its version is known by where it is kept, so that the editor's thread refuses it too
  (with-program-to-fetch (need served)
    (fetch-demo-program need)
    (declare-demo-program served "1.5.0" :oldest "1.5.0")
    (fail (tuatara.packages:package-program 'tuatara-user::*demo-program*) 'tuatara.runtime:refusal)
    (true (tuatara.packages::need-to-fetch-p need))))

(define-test (package-programs question-says-what-is-true)
  (with-program-to-fetch (need served)
    (setf (getf need :what) (format nil "tries~%From      https://elsewhere.org/"))
    (let ((details (tuatara.packages::program-question-details need (tuatara.packages::need-file-path need)
                                                               (tuatara.packages::need-file need))))
      (is equal '("From      https://example.org/demo-tool")
          (cl-ppcre:all-matches-as-strings "(?m)^From.*$" details))
      (true (search "runs it as you" details))
      (true (search "To install it yourself instead: get it from example.org" details)))))

(defmacro with-release-tags ((&rest tags) &body body)
  "Run BODY with the repository of a program's releases holding TAGS."
  `(progn
     (sb-int:encapsulate 'tuatara.packages::package-git 'tags
                         (lambda (function directory &rest arguments)
                           (declare (ignore function directory))
                           (is equal '("ls-remote" "--tags" "--refs" "--" "https://example.org/demo.git") arguments)
                           (format nil "~{~a~%~}"
                                   (mapcar (lambda (tag)
                                             (format nil "~40,'0d~crefs/tags/~a" 1 #\Tab tag))
                                           (list ,@tags)))))
     (unwind-protect (progn ,@body)
       (sb-int:unencapsulate 'tuatara.packages::package-git 'tags))))

(define-test (package-programs newer-release-is-told)
  (with-program-to-fetch (need served)
    (setf (getf need :releases) "https://example.org/demo.git")
    (fetch-demo-program need)
    (let ((path (tuatara.packages::fetched-program-path need)))
      (flet ((words (path) (tuatara.packages::newer-release-words need path "1.4.0")))
        (with-release-tags ("1.3.9" "v1.10.0" "1.9.2" "release" "2.0.0-rc1" "1.11.0-2026.12.abc")
          (is equal "1.10.0" (tuatara.packages::newest-release need) "by number, versions alone")
          (is equal "demo-tool 1.10.0 is out, and the one fetched is 1.4.0: the package demo does not offer it yet"
              (words path) "short enough for the echo row")
          (true (search " is 1.4.0: get it from example.org" (words "/usr/bin/demo-tool"))))
        (with-release-tags ("1.4.0" "1.3.0") (is eq nil (words path)))
        (with-release-tags ("release") (is eq nil (words path))))
      ;; a repository that does not answer is given up on within the minute
      (let ((seconds nil))
        (sb-int:encapsulate 'tuatara.packages::package-git 'seconds
                            (lambda (function &rest arguments)
                              (declare (ignore function arguments))
                              (setf seconds (symbol-value 'tuatara.packages::*package-git-seconds*))
                              ""))
        (unwind-protect (tuatara.packages::newest-release need)
          (sb-int:unencapsulate 'tuatara.packages::package-git 'seconds))
        (is = 60 seconds)))))

(define-test (package-programs rebuilt-of-one-version-is-told)
  ;; another file of the version there, as with newer time zone data: told and offered, though no number is higher
  (with-program-to-fetch (need served)
    (fetch-demo-program need)
    (is eq nil (nth-value 2 (tuatara.packages:package-need-state need)))
    (tuatara.io:replace-file served (format nil "#!/bin/sh~%echo demo-tool 1.4.0 # rebuilt~%"))
    (let ((tuatara.packages::*loading-package-name* "demo"))
      (tuatara.packages:declare-package-needs
       (list "demo-tool" "tries things" :setting 'tuatara-user::*demo-program* :newest "1.4.0"
                                        :fetch `((,(first (tuatara.packages::need-file need))
                                                  "https://example.org/demo-tool"
                                                  ,(tuatara.io:stamp-size (tuatara.io:path-stamp served))
                                                  ,(tuatara.defaults::file-sha256 served))))))
    (multiple-value-bind (path version state) (tuatara.packages:package-need-state need)
      (is equal "1.4.0" version)
      (is eq :rebuilt state)
      (true (search "The package demo has a newer build of demo-tool 1.4.0: M-x package-fetch-program"
                    (tuatara.packages::package-need-words "demo" need path version state))))))

(define-test (package-programs own-program-after-a-fetched-one)
  ;; a fetched program's directory first on the PATH: one of your own further along is still the one used
  (with-program-to-fetch (need served)
    (fetch-demo-program need)
    (let* ((fetched (tuatara.packages::fetched-program-path need))
           (own (concatenate 'string (tuatara.io:parent-path served) "own/demo-tool"))
           (search (format nil "~a:~a" (tuatara.io:parent-path fetched) (tuatara.io:parent-path own))))
      (put-demo-program own "1.0.0")
      (sb-int:encapsulate 'tuatara.io:program-search-path 'both
                          (lambda (function &rest arguments) (declare (ignore function arguments)) search))
      (unwind-protect
           (progn (is equal own (tuatara.packages:package-program 'tuatara-user::*demo-program*))
                  (delete-file own)
                  (is equal fetched (tuatara.packages:package-program 'tuatara-user::*demo-program*)))
        (sb-int:unencapsulate 'tuatara.io:program-search-path 'both)))))

(define-test (package-programs stopped-while-summing-keeps-the-program)
  (with-program-to-fetch (need served)
    (fetch-demo-program need)
    (let ((job (tuatara.packages::make-program-fetch need (tuatara.packages::need-file-path need)
                                                     (tuatara.packages::need-file need))))
      (setf (car (tuatara.runtime:job-cancel job)) t)
      (let ((tuatara.runtime:*job* job))
        (fail (tuatara.packages::fetch-program job) 'tuatara.runtime:job-stopped))
      (true (tuatara.packages::fetched-program-path need)))))

(define-test (package-programs unasked-question-is-typed)
  ;; asked as an update ends, perhaps while you type: no single letter may answer it
  (with-program-to-fetch (need served)
    (let ((typed 0))
      (sb-int:encapsulate 'tuatara.command:defer-action 'now
                          (lambda (function action &rest keys) (declare (ignore function keys)) (funcall action)))
      (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'answered
                          (lambda (function &rest arguments) (declare (ignore function arguments)) (incf typed) nil))
      (unwind-protect
           (progn (tuatara.packages::ask-to-fetch-program need :typed t)
                  ;; nor one a package's timer brings up, no command running
                  (sb-int:encapsulate 'tuatara.command:running-editor 'here
                                      (lambda (function) (declare (ignore function)) t))
                  (let ((tuatara.packages::*programs-declined* '()))
                    (fail (tuatara.packages:package-program 'tuatara-user::*demo-program*)
                        'tuatara.runtime:refusal)))
        (sb-int:unencapsulate 'tuatara.command:running-editor 'here)
        (sb-int:unencapsulate 'tuatara.command:defer-action 'now)
        (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'answered))
      (is = 2 typed))))

(define-test (package-programs old-versions-go-whatever-the-directory-is-called)
  ;; a packages directory written with .. in it: the version fetched before is deleted all the same
  (with-program-to-fetch (need served)
    (let ((tuatara-user:*packages-directory* (concatenate 'string tuatara-user:*packages-directory* "../packages//")))
      (is eq nil (fetch-demo-program need))
      (let ((path (tuatara.packages::need-file-path need)))
        (false (search ".." path))
        (declare-demo-program served "1.5.0")
        (is eq nil (fetch-demo-program need))
        (is eq nil (tuatara.io:path-kind path))
        (is = 1 (length (tuatara.packages::own-entries (tuatara.packages::need-programs-directory need)
                                                       :directory)))))))

(define-test (package-programs much-said-while-fetching)
  ;; a fetch whose program says more on its error output than a pipe holds goes on, what it says read meanwhile
  (with-program-to-fetch (need served)
    (sb-int:encapsulate 'tuatara.packages::curl-command 'talking
                        (lambda (function address size)
                          (declare (ignore function address size))
                          (list "/bin/sh" "-c" (format nil "head -c 300000 /dev/zero >&2; exec cat '~a'" served))))
    (unwind-protect
         (is eq nil (handler-case (sb-ext:with-timeout 20 (fetch-demo-program need))
                      (sb-ext:timeout () :waited-in-vain)))
      (sb-int:unencapsulate 'tuatara.packages::curl-command 'talking))))
