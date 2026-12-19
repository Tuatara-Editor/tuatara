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

(define-test (package-programs in-check-health)
  (with-demo-package (path :required t :oldest "1.2.0" :newest "1.4.0" :install "get it from example.org")
    (flet ((report ()
             (let ((rows (said-on-a-job
                          (lambda ()
                            (cdr (assoc "Package demo" (tuatara.defaults::health-needs) :test #'string=)))))
                   (tuatara.defaults::*health-pieces* '()))
               (tuatara.defaults::write-health-needs (list (cons "Package demo" rows)))
               (tuatara.defaults::pieces-text (reverse tuatara.defaults::*health-pieces*)))))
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
                           "(?m)^The package pkgone was released with demo-tool 1.4.0, and .* is 1.3.0: get"))
  ;; with several, in one message with the end of the update, neither taking the other's place
  (true (said-after-update '("pkgone" "pkgtwo")
                           "packages are loaded\\. The package pkgone was released with demo-tool 1.4.0, and ")))
