;;;; test/package-trust.lisp --- Packages kept to what this Tuatara supports, and to whom their source is trusted by.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test package-trust
  :description "A package's version that needs a newer Tuatara (;;;; Needs: Tuatara X in its entry's header) is never taken, the newest that fits in its place; one that fails to load gives way to the version before it; the version taken and the one before are all that is kept. Who signed a source's first version (SSH or GPG) is remembered: later versions by that key are taken, others refused until package-trust-again; unsigned sources stay usable; :signers names the only keys taken; http:// and git:// only with :plain t.")

(defvar *trust-gnupg-home* nil
  "The GnuPG directory TRUST-GIT signs with, when not the tests' own keyring.")

(defun trust-git (dir &rest arguments)
  "Run git with ARGUMENTS in DIR, a test repository, signing with the keys of
*TRUST-GNUPG-HOME* when it is set; what it printed."
  (uiop:run-program (append (and *trust-gnupg-home* (list "env" (format nil "GNUPGHOME=~a" *trust-gnupg-home*)))
                            (list* "git" "-C" (namestring dir) arguments))
                    :output :string :error-output :string :ignore-error-status t))

(defun trust-repository (dir)
  "Make DIR an empty git repository packages can be fetched from."
  (trust-git dir "init" "-q" "-b" "main")
  (trust-git dir "config" "uploadpack.allowFilter" "true")
  (trust-git dir "config" "tag.gpgsign" "false"))

(defun trust-version (dir name &key needs signer gpg tag
                                 (body (format nil "(defparameter *package-trust-version* ~s)~%" name)))
  "Commit to the repository DIR a version NAME of the package pkgv, which
sets *PACKAGE-TRUST-VERSION* to NAME (or holds BODY): NEEDS the Tuatara its
header says it needs; SIGNER an SSH key's file to sign it with, or GPG a GPG
key's ID; TAG a tag made for it, signed as it is. Returns its commit."
  (alexandria:write-string-into-file
   (format nil ";;;; pkgv.lisp --- A package for the tests.~%~@[;;;; Needs: Tuatara ~a~%~]~%~a" needs body)
   (ensure-directories-exist (merge-pathnames "pkgv/pkgv.lisp" dir)) :if-exists :supersede)
  (trust-git dir "add" ".")
  (let ((signing (cond (signer (list "-c" "gpg.format=ssh" "-c" (format nil "user.signingkey=~a" signer)))
                       (gpg (list "-c" (format nil "user.signingkey=~a" gpg))))))
    (apply #'trust-git dir (append signing (list "commit" "-q" "-m" name)
                                   (if (or signer gpg) (list "-S") (list "--no-gpg-sign"))))
    (when tag
      (apply #'trust-git dir (append signing (list "tag" (if (or signer gpg) "-s" "-a") tag "-m" tag)))))
  (string-trim '(#\Newline) (trust-git dir "rev-parse" "HEAD")))

(defun trust-ssh-key (dir name)
  "Make a throwaway SSH key NAME in DIR, with no passphrase: its private key's
file and its fingerprint (SHA256:...)."
  (let ((file (namestring (merge-pathnames name dir))))
    (uiop:run-program (list "ssh-keygen" "-q" "-t" "ed25519" "-N" "" "-C" name "-f" file))
    (values file
            (second (uiop:split-string (uiop:run-program (list "ssh-keygen" "-lf" (concatenate 'string file ".pub"))
                                                         :output :string)
                                       :separator " ")))))

(defmacro with-trust-repository ((dir where) &body body)
  "Run BODY with DIR a new empty repository (TRUST-REPOSITORY) and WHERE its
file:// address, everything remembered of it forgotten afterwards."
  `(with-test-directory (,dir)
     (trust-repository ,dir)
     (let ((,where (format nil "file://~a" (string-right-trim "/" (namestring ,dir))))
           (tuatara.defaults::*package-sources* '())
           (*until-bound* *package-until-bound*)
           (tuatara.packages::*package-signers* '())
           (tuatara.packages::*package-plain-allowed* '())
           (tuatara.packages::*loaded-package-directories* '()))
       (unwind-protect (progn ,@body)
         (tuatara.defaults::state-list-drop tuatara.packages::*package-trust* (list ,where))
         (forget-test-packages ,dir)
         (makunbound 'tuatara-user::*package-trust-version*)))))

(defun trust-version-loaded ()
  "The version of pkgv loaded, or NIL."
  (and (boundp 'tuatara-user::*package-trust-version*) (symbol-value 'tuatara-user::*package-trust-version*)))

(defun echo-says (text)
  "True when the echo row says TEXT now, or a message said it since the step
before the one waited on began (*SESSION-MESSAGES-START*): a message soon
followed by another is not missed."
  (or (search text (or (tuatara.command:editor-message tuatara.command:*editor*) ""))
      (said-in-session text)))

(defun said-in-session (text)
  "True when a message said TEXT since the step before the one
AUTO-SAVE-SESSION waits on began (*SESSION-MESSAGES-START*); after the
session, since its last step but one began."
  (search text (messages-since-step)))

(defun declare-test-package (name where)
  "Name the package NAME from WHERE, its newest commit, as an init file's load-package does; true."
  (tuatara.packages::declare-package name :source where :version "latest")
  t)

(defun packages-settled-p ()
  "True when no package is being fetched, checked or loaded, nor waits to be
decided on."
  (and (null tuatara.packages::*packages-in-hand*)
       (notany #'tuatara.packages::package-job-p tuatara.runtime:*jobs*)))

(defun kept-versions (where)
  "The commits of pkgv from WHERE kept on disk."
  (remove-if-not (lambda (directory) (tuatara.git:git-hash-p (car (last (pathname-directory directory))) :short t))
                 (ignore-errors (uiop:subdirectories (tuatara.packages::package-kept-directory where "pkgv")))))

(define-test (package-trust needs-read-from-the-header)
  (is equal "0.91.0" (tuatara.packages::needed-version-in (format nil ";;;; a.lisp --- A.~%;;;; Needs: Tuatara 0.91.0~%(defpackage x)")))
  (is equal "1.2" (tuatara.packages::needed-version-in (format nil ";;; Needs: tuatara 1.2 or later.~%")))
  ;; only the comments at the top: a line of code ends them
  (false (tuatara.packages::needed-version-in (format nil "(defpackage x)~%;;;; Needs: Tuatara 9.0~%")))
  (false (tuatara.packages::needed-version-in (format nil ";;;; a.lisp --- A.~%")))
  (true (tuatara.packages::tuatara-fits-p "0.1"))
  (true (tuatara.packages::tuatara-fits-p (tuatara:version)))
  (false (tuatara.packages::tuatara-fits-p "9.0"))
  (false (tuatara.packages::tuatara-fits-p (format nil "~a.1" (tuatara:version)))))

(define-test (package-trust plain-transport-only-when-asked)
  ;; git for packages goes over http:// only with :plain t, and over git:// never without it; 127.0.0.1 port 1,
  ;; where nothing listens, so nothing leaves this machine
  (with-test-directory (dir)
    (let ((probe (namestring dir)))
      (tuatara.packages::package-git probe "init" "--quiet")
      (flet ((said (plain address)
               (handler-case (let ((tuatara.packages::*package-plain-transport* plain)
                                   (tuatara.packages::*package-git-seconds* 20))
                               (tuatara.packages::package-git probe "ls-remote" address "HEAD")
                               "answered")
                 (error (condition) (princ-to-string condition)))))
        (false (search "not allowed" (said t "http://127.0.0.1:1/x.git")))
        (false (search "not allowed" (said t "git://127.0.0.1:1/x.git")))
        (true (search "not allowed" (said nil "git://127.0.0.1:1/x.git")))
        (true (search "not allowed" (said nil "http://127.0.0.1:1/x.git")))
        (true (search "not allowed" (said t "ftp://127.0.0.1:1/x.git")))))))

(define-test (package-trust newer-tuatara-passed-over)
  ;; the newest commits need a newer Tuatara: the newest that fits is taken; saying nothing fits
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      (trust-version dir "one")
      (let ((two (trust-version dir "two" :needs "0.1.0")))
        (trust-version dir "three" :needs "9.0")
        (trust-version dir "four" :needs "9.0")
        (let ((f (auto-save-session
                  (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                        (list :until (lambda () (trust-version-loaded))))
                  :width 240)))
          (is equal "two" (trust-version-loaded))
          (true (tuatara.frontend.fake:fake-frame-showing f "needs Tuatara 9.0 or later"))
          (is equal two (second (tuatara.packages::package-state "pkgv" where "latest")))
          (is = 1 (length (kept-versions where)))))))
  ;; the newest tag needs a newer one: the tag before it is taken
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      (trust-version dir "old" :tag "v1")
      (sleep 1.1)
      (trust-version dir "new" :needs "9.0" :tag "v2")
      (auto-save-session
       (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where) t))
             (list :until (lambda () (trust-version-loaded)))))
      (is equal "old" (trust-version-loaded))
      (is equal "v1" (third (tuatara.packages::package-state "pkgv" where nil))))))

(define-test (package-trust nothing-fits-keeps-what-is-loaded)
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      ;; nothing fits at all: not loaded, said
      (trust-version dir "far" :needs "9.0")
      (let ((f (auto-save-session
                (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                      (list :until (lambda () (echo-says "no older version tried fits"))))
                :width 240)))
        (true (tuatara.frontend.fake:fake-frame-showing f "it is not loaded"))
        (false (trust-version-loaded)))))
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      ;; loaded, then updated to a repository whose new versions all need more: kept
      (let ((one (trust-version dir "one")))
        (auto-save-session
         (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
               (list :until (lambda () (trust-version-loaded)))
               (list :until (lambda () (trust-version dir "two" :needs "9.0") t))
               (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
               (list :until (lambda () (echo-says "up to date")))))
        (is equal "one" (trust-version-loaded))
        (is equal one (second (tuatara.packages::package-state "pkgv" where "latest")))))))

(define-test (package-trust update-waits-for-a-package-in-hand)
  ;; an update asked for while the package is still being fetched or loaded, as at the start, fetches it once
  ;; that is done, said, instead of passing it over
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil) (holder nil))
      (trust-version dir "one")
      (auto-save-session
       (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
             (list :until (lambda () (and (equal "one" (trust-version-loaded)) (packages-settled-p))))
             (list :until (lambda () (trust-version dir "two") t))
             (list :until (lambda ()
                            (setf holder (tuatara.packages::make-package-fetch
                                          "pkgv" where "latest" nil
                                          (tuatara.packages::package-key "pkgv" where "latest")))
                            ;; held as a fetch running is held
                            (tuatara.packages::take-package-in-hand holder :quiet t)
                            (push "pkgv" tuatara.packages::*fetching-packages*)
                            (tuatara.packages::update-packages (list "pkgv"))
                            t))
             (list :until (lambda () (echo-says "fetched again once that is done")))
             (list :until (lambda ()
                            (setf tuatara.packages::*fetching-packages*
                                  (remove "pkgv" tuatara.packages::*fetching-packages* :test #'string=))
                            (tuatara.packages::let-package-go holder)
                            t))
             (list :until (lambda () (and (equal "two" (trust-version-loaded)) (packages-settled-p)))))
       :width 240)
      (is equal "two" (trust-version-loaded))
      (false tuatara.packages::*package-fetches-waiting*))))

(define-test (package-trust failed-version-falls-back)
  ;; a new version that cannot be compiled, or uses a name Tuatara lacks: the one before is loaded again
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      (let ((one (trust-version dir "one")) (screens '()))
        (dolist (body (list (format nil "(defparameter *package-trust-version* \"broken\")~%(defun broken (~%")
                            (format nil "(defparameter *package-trust-version* \"lacking\")~%(tuatara::no-such-function-anywhere-at-all)~%")))
          (auto-save-session
           (list (list :until (lambda () (unless (trust-version-loaded)
                                           (tuatara-user:load-package "pkgv" :source where :version "latest"))
                                t))
                 (list :until (lambda () (trust-version-loaded)))
                 (list :until (lambda () (trust-version dir "next" :body body) t))
                 (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                 (list :until (lambda () (and (echo-says "is loaded in its place")
                                              (push (echo-says "the version before it") screens))))
                 ;; the version before checked and loaded again
                 (list :until (lambda ()
                                (and (packages-settled-p) (or (echo-says "up to date") (echo-says "pkgv is loaded"))))))
           :width 240)
          (is equal "one" (trust-version-loaded))
          (is equal one (second (tuatara.packages::package-state "pkgv" where "latest")))
          ;; what failed is not kept
          (is = 1 (length (kept-versions where))))
        (true (every #'identity screens))))))

(define-test (package-trust two-versions-kept)
  ;; three updates in a row leave the version taken and the one before; a failed fourth the same two
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil) (commits '()))
      (push (trust-version dir "v0") commits)
      (auto-save-session
       (append (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                     (list :until (lambda () (equal "v0" (trust-version-loaded)))))
               (loop for n from 1 to 3
                     for name = (format nil "v~d" n)
                     append (let ((name name))
                              (list (list :until (lambda () (push (trust-version dir name) commits) t))
                                    (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                                    (list :until (lambda () (equal name (trust-version-loaded)))))))))
      (flet ((kept () (sort (mapcar (lambda (f) (car (last (pathname-directory f)))) (kept-versions where)) #'string<)))
        (is equal (sort (list (first commits) (second commits)) #'string<) (kept))
        ;; those set aside are deleted in the background, gone from where they were at once
        (let* ((kept (tuatara.packages::package-kept-directory where "pkgv"))
               (place (directory-namestring (tuatara.packages::package-fasl (merge-pathnames "x" kept))))
               (compiled (remove-if (lambda (fasl)
                                      (some (lambda (part) (and (stringp part) (tuatara.packages::set-aside-p part)))
                                            (pathname-directory fasl)))
                                    (directory (merge-pathnames "**/*.fasl" place)))))
          (is = 2 (length compiled)))
        (auto-save-session
         (list (list :until (lambda () (trust-version dir "v4" :body (format nil "(defun broken (~%")) t))
               (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
               (list :until (lambda () (echo-says "is loaded in its place")))
               (list :until (lambda ()
                              (and (packages-settled-p) (or (echo-says "up to date") (echo-says "pkgv is loaded")))))))
        (is equal "v3" (trust-version-loaded))
        (is equal (sort (list (first commits) (second commits)) #'string<) (kept))))))

(define-test (package-trust first-signer-remembered)
  ;; trust on first use: the signer asked about with the version, remembered; the same key taken
  ;; later; another key refused, the version loaded kept, until package-trust-again
  (with-trust-repository (dir where)
    (multiple-value-bind (alice alice-print) (trust-ssh-key dir "alice")
      (multiple-value-bind (bob bob-print) (trust-ssh-key dir "bob")
        (trust-version dir "one" :signer alice)
        (let ((tuatara-user:*package-ask-before-loading* t))
          (auto-save-session
           (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                 (list :until #'package-question-shown)
                 "y"
                 (list :until (lambda () (trust-version-loaded))))
           :width 240)
          (true (search (format nil "signed by the key ~a" alice-print) *package-question-details*))
          (is equal alice-print (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where))))
        (let ((tuatara-user:*package-ask-before-loading* nil))
          ;; the same key: taken
          (auto-save-session
           (list (list :until (lambda () (trust-version dir "two" :signer alice) t))
                 (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                 (list :until (lambda () (equal "two" (trust-version-loaded))))))
          (is equal "two" (trust-version-loaded))
          ;; another key: refused, saying how to take it
          (let ((f (auto-save-session
                    (list (list :until (lambda () (trust-version dir "three" :signer bob) t))
                          (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                          (list :until (lambda () (echo-says "is refused"))))
                    :width 700)))
            (true (tuatara.frontend.fake:fake-frame-showing f "the versions taken before were signed by"))
            (true (tuatara.frontend.fake:fake-frame-showing f "The version loaded now is kept"))
            (true (tuatara.frontend.fake:fake-frame-showing f "package-trust-again")))
          (is equal "two" (trust-version-loaded))
          (is = 2 (length (kept-versions where)))
          ;; trusted anew: bob's version taken and bob remembered
          (auto-save-session
           (list "M-x p a c k a g e - t r u s t - a g a i n RET" "p k g v RET"
                 (list :until (lambda () (equal "three" (trust-version-loaded))))))
          (is equal "three" (trust-version-loaded))
          (is equal bob-print (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where))))))))

(define-test (package-trust unsigned-stays-usable)
  ;; an unsigned source: its updates taken, the list saying unsigned; a signed one later is
  ;; taken and its signer remembered, and unsigned after that is refused
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil) (screen nil))
      (multiple-value-bind (alice alice-print) (trust-ssh-key dir "alice")
        (trust-version dir "one")
        (auto-save-session
         (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
               (list :until (lambda () (trust-version-loaded)))
               (list :until (lambda () (trust-version dir "two") t))
               (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
               (list :until (lambda () (equal "two" (trust-version-loaded))))
               "M-x p a c k a g e - m a n a g e r RET" (list :wait 0.2)
               (list :until (lambda () (setf screen (format nil "~{~a~%~}"
                                                            (loop with f = (tuatara.command:editor-frontend tuatara.command:*editor*)
                                                                  for row below 20 collect (tuatara.frontend.fake:fake-screen-line f row))))))
               (list :until (lambda () (trust-version dir "three" :signer alice) t))
               (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
               (list :until (lambda () (equal "three" (trust-version-loaded))))
               (list :until (lambda () (trust-version dir "four") t))
               (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
               (list :until (lambda () (echo-says "is refused"))))
         :width 240)
        (true (search "unsigned" screen) "~a" screen)
        (is equal alice-print (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where)))
        (is equal "three" (trust-version-loaded))))))

(define-test (package-trust expired-signatures-refused)
  ;; a commit signed by a key that has expired, or with a signature that has: refused, saying which,
  ;; even when :signers names the key
  (let ((object (format nil "tree 0~%gpgsig -----BEGIN PGP SIGNATURE-----~% x~% -----END PGP SIGNATURE-----~%~%m~%"))
        (fingerprint "D647C771761F736B31ED8A2E42C0A0291C34DD19"))
    (is eq :good (getf (tuatara.packages::commit-signature (list "G" fingerprint fingerprint "Ana" "") object) :status))
    (loop for (grade words) in '(("X" "the signature has expired") ("Y" "that key has expired"))
          do (let ((signature (tuatara.packages::commit-signature (list grade fingerprint fingerprint "Ana" "")
                                                                  object)))
               (is eq :expired (getf signature :status) "~a" grade)
               (true (search words (tuatara.packages::signer-words signature)) "~a" grade)
               (sb-int:encapsulate 'tuatara.packages::package-signers-named 'expired
                                   (lambda (function where) (declare (ignore function where)) (list fingerprint)))
               (unwind-protect
                    (is eq :refuse (tuatara.packages::package-trust-verdict "https://example.org/x" signature))
                 (sb-int:unencapsulate 'tuatara.packages::package-signers-named 'expired))))))

(define-test (package-trust signers-named-strict)
  ;; :signers: only those keys, from the first version
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      (multiple-value-bind (alice) (trust-ssh-key dir "alice")
        (multiple-value-bind (bob bob-print) (trust-ssh-key dir "bob")
          (declare (ignore bob))
          (trust-version dir "one" :signer alice)
          (tuatara-user:package-source "strict" where :signers (list bob-print))
          (let ((f (auto-save-session
                    (list (list :until (lambda ()
                                         (tuatara-user:load-package "pkgv" :source "strict" :version "latest") t))
                          (list :until (lambda () (echo-says "is refused"))))
                    :width 400)))
            (true (tuatara.frontend.fake:fake-frame-showing f "by none of the signers its :signers name"))
            (false (trust-version-loaded))
            (is = 0 (length (kept-versions where)))))))
    (fail (tuatara-user:package-source "bad" where :signers (list "not a key")))))

(define-test (package-trust gpg-signed-tag)
  ;; a tag signed with GPG (the tests' own keyring): its signer's name and fingerprint remembered
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-trust-repository (dir where)
        (let ((tuatara-user:*package-ask-before-loading* nil)
              (key (gpg-test-key)))
          (trust-version dir "one" :gpg key :tag "v1")
          (auto-save-session
           (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where) t))
                 (list :until (lambda () (trust-version-loaded)))))
          (is equal "one" (trust-version-loaded))
          (let ((trusted (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where)))
            (true (search "Kea Taranaki" (or (third trusted) "")))
            (true (cl-ppcre:scan "^[0-9A-F]{40}$" (second trusted))))))))

(define-test (package-trust plain-transport-allowed-by-name)
  ;; http:// and git:// refused, saying how to allow it; :plain t on its load-package allows it
  (let ((tuatara-user:*package-ask-before-loading* nil)
        (tuatara.packages::*package-plain-allowed* '())
        (tuatara.packages::*declared-packages* '())
        (tuatara.packages::*package-failures* '()))
    (dolist (where '("http://127.0.0.1:9/pkgv.git" "git://127.0.0.1:9/pkgv.git"))
      (let ((f (auto-save-session
                (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where) t))
                      (list :until (lambda () (echo-says "is not fetched from"))))
                :width 400)))
        (true (tuatara.frontend.fake:fake-frame-showing f "adding :plain t to its load-package"))))
    (let ((f (auto-save-session
              (list (list :until (lambda ()
                                   (tuatara-user:load-package "pkgv" :source "http://127.0.0.1:9/pkgv.git" :plain t) t))
                    (list :until (lambda () (echo-says "was not fetched"))))
              :width 400)))
      ;; allowed: fetched, and failing only for there being no server
      (false (tuatara.frontend.fake:fake-frame-showing f "adding :plain t")))
    ;; and the package list says it is unencrypted
    (is equal "unencrypted" (tuatara.packages::package-signed-words "http://127.0.0.1:9/pkgv.git"))
    (setf tuatara.packages::*declared-packages* '())))

(defun other-gnupg-key (dir)
  "Make in DIR a GnuPG directory of its own with a key, Tasman Kaikoura's, that
the tests' own keyring lacks: the directory and the key's fingerprint."
  (let ((home (namestring (ensure-directories-exist (merge-pathnames "other-gnupg/" dir)))))
    (sb-posix:chmod home #o700)
    (uiop:run-program (list "gpg" "--homedir" home "--batch" "--passphrase" "" "--quick-gen-key"
                            "Tasman Kaikoura <tasman@example.org>" "ed25519" "sign" "never")
                      :ignore-error-status t :error-output nil)
    (values home
            (let ((line (find-if (lambda (l) (uiop:string-prefix-p "fpr:" l))
                                 (uiop:split-string (uiop:run-program (list "gpg" "--homedir" home "--list-keys" "--with-colons")
                                                                      :output :string)
                                                    :separator '(#\Newline)))))
              (tenth (uiop:split-string line :separator ":"))))))

(defun stop-gnupg (home)
  "Stop the gpg-agent of the GnuPG directory HOME."
  (uiop:run-program (list "gpgconf" "--homedir" home "--kill" "gpg-agent") :ignore-error-status t))

(define-test (package-trust asked-again-with-its-signer)
  ;; a version left unanswered (v) is asked about again at the next start, who signed it shown;
  ;; y then remembers that signer and keeps the version before it to fall back on
  (with-trust-repository (dir where)
    (multiple-value-bind (alice alice-print) (trust-ssh-key dir "alice")
      (let ((one (trust-version dir "one" :signer alice)))
        (let ((tuatara-user:*package-ask-before-loading* nil))
          (auto-save-session
           (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                 (list :until (lambda () (trust-version-loaded))))))
        (trust-version dir "two" :signer alice)
        (tuatara.defaults::state-list-drop tuatara.packages::*package-trust* (list where))
        (let ((tuatara-user:*package-ask-before-loading* t))
          (auto-save-session
           (list (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                 (list :until #'package-question-shown)
                 "v" (list :until (lambda () (echo-says "is shown")))))
          (false (fourth (tuatara.packages::package-state "pkgv" where "latest")))
          ;; the next start
          (setf tuatara.packages::*loaded-packages* '())
          (makunbound 'tuatara-user::*package-trust-version*)
          (auto-save-session
           (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                 (list :until #'package-question-shown)
                 "y" (list :until (lambda () (trust-version-loaded))))
           :width 240)
          (true (search (format nil "signed by the key ~a" alice-print) *package-question-details*))
          (is equal "two" (trust-version-loaded))
          (is equal alice-print (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where)))
          (let ((entry (tuatara.packages::package-state "pkgv" where "latest")))
            (true (fourth entry))
            (is equal one (fifth entry))))))))

(define-test (package-trust declined-update-keeps-the-version-let-load)
  ;; n to an update keeps the version let load before, said, and it loads at the next start with no question; n at
  ;; a start to an update left unanswered loads it too
  (with-trust-repository (dir where)
    (let ((one (trust-version dir "one")))
      (flet ((start (&rest steps)
               (setf tuatara.packages::*loaded-packages* '())
               (makunbound 'tuatara-user::*package-trust-version*)
               (auto-save-session
                (list* (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                       steps)
                :width 240))
             (update (&rest steps)
               (auto-save-session
                (list* (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                       (list :until #'package-question-shown)
                       steps)
                :width 240))
             (state () (tuatara.packages::package-state "pkgv" where "latest"))
             (loaded () (list :until (lambda () (equal "one" (trust-version-loaded))))))
        (let ((tuatara-user:*package-ask-before-loading* t))
          (start (list :until #'package-question-shown) "y" (loaded))
          (trust-version dir "two")
          (update "n" (list :until (lambda () (echo-says "is kept at"))))
          (is equal one (second (state)))
          (true (fourth (state)))
          (start (loaded))
          (is equal "one" (trust-version-loaded))
          ;; left unanswered: asked at the next start, where n loads the version before it
          (update "C-g" (list :until (lambda () (echo-says "asks again"))))
          (false (fourth (state)))
          (start (list :until #'package-question-shown) "n" (loaded))
          (is equal "one" (trust-version-loaded))
          (is equal one (second (state)))
          (true (fourth (state))))))))

(define-test (package-trust tag-taken-before-a-branch-of-its-name)
  ;; a plain tag and a branch called the same: the tag is the version asked for, whichever git lists first
  (with-trust-repository (dir where)
    (let ((one (trust-version dir "one"))
          (scratch (ensure-directories-exist (merge-pathnames "work/" dir))))
      (trust-git dir "tag" "v1")
      (let ((two (trust-version dir "two")))
        (trust-git dir "branch" "v1")
        (trust-git dir "branch" "topic")
        (trust-git scratch "init" "-q")
        (flet ((found (version)
                 (multiple-value-list (tuatara.packages::package-commit (tuatara.io:native scratch) where version))))
          (is equal (list one "v1") (found "v1"))
          (is equal (list two nil) (found "topic")))))))

(define-test (package-trust never-walks-below-what-is-taken)
  ;; an unsigned newest version needing a newer Tuatara, from a source signed before: nothing
  ;; older is looked for
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      (multiple-value-bind (alice) (trust-ssh-key dir "alice")
        (trust-version dir "one" :signer alice)
        (let ((two (trust-version dir "two" :signer alice)))
          (let ((f (auto-save-session
                    (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                          (list :until (lambda () (equal "two" (trust-version-loaded))))
                          (list :until (lambda () (trust-version dir "three" :needs "99") t))
                          (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                          (list :until (lambda () (echo-says "no older version is looked for"))))
                    :width 300)))
            (true (tuatara.frontend.fake:fake-frame-showing f "the versions taken before were signed by")))
          (is equal two (second (tuatara.packages::package-state "pkgv" where "latest")))))))
  ;; history rewritten under the version taken: an older version is never taken in its place
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      (let ((one (trust-version dir "one")))
        (let ((two (trust-version dir "two")))
          (auto-save-session
           (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                 (list :until (lambda () (equal "two" (trust-version-loaded))))
                 (list :until (lambda ()
                                (trust-git dir "reset" "-q" "--hard" one)
                                (trust-version dir "three" :needs "99") t))
                 (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                 (list :until (lambda () (echo-says "no older version tried fits")))))
          (is equal "two" (trust-version-loaded))
          (is equal two (second (tuatara.packages::package-state "pkgv" where "latest"))))))))

(define-test (package-trust unchecked-key-kept-until-imported)
  ;; a first version signed by a GPG key the keyring lacks is refused, its key's fingerprint remembered,
  ;; never taken as unsigned; once the key is imported, that key's versions are taken
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-trust-repository (dir where)
        (multiple-value-bind (home print) (other-gnupg-key dir)
          (unwind-protect
               (let ((tuatara-user:*package-ask-before-loading* nil))
                 (let ((*trust-gnupg-home* home))
                   (trust-version dir "one" :gpg print))
                 (let ((f (auto-save-session
                           (list (list :until (lambda ()
                                                (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                                 (list :until (lambda () (echo-says "is refused"))))
                           :width 400)))
                   (true (tuatara.frontend.fake:fake-frame-showing f "which your keyring lacks")))
                 (false (trust-version-loaded))
                 (is equal (format nil "key:~a" print)
                     (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where)))
                 ;; an unsigned version is not taken in its place
                 (trust-version dir "unsigned")
                 (auto-save-session
                  (list (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                        (list :until (lambda () (echo-says "is refused")))))
                 (false (trust-version-loaded))
                 ;; the key imported: its version is taken, and its whole fingerprint remembered
                 (let ((*trust-gnupg-home* home))
                   (trust-version dir "two" :gpg print))
                 (give-key home print)
                 (auto-save-session
                  (list (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                        (list :until (lambda () (trust-version-loaded)))))
                 (is equal "two" (trust-version-loaded))
                 (is equal print (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where))))
            (stop-gnupg home))))))

(define-test (package-trust start-checks-current-rules)
  ;; at a start, a version kept from a source whose :signers do not name its signer is refused,
  ;; said, not loaded; one whose source is trusted anew is asked about again
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      (multiple-value-bind (bob bob-print) (trust-ssh-key dir "bob")
        (declare (ignore bob))
        (trust-version dir "one")
        (auto-save-session
         (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
               (list :until (lambda () (trust-version-loaded)))))
        (setf tuatara.packages::*loaded-packages* '())
        (makunbound 'tuatara-user::*package-trust-version*)
        (tuatara-user:package-source "strict" where :signers (list bob-print))
        (let ((f (auto-save-session
                  (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source "strict" :version "latest") t))
                        (list :until (lambda () (echo-says "is refused"))))
                  :width 400)))
          (true (tuatara.frontend.fake:fake-frame-showing f "by none of the signers its :signers name")))
        (false (trust-version-loaded))
        ;; trusted anew, no :signers: asked again, its signer shown
        (setf tuatara.packages::*package-signers* '())
        (tuatara.defaults::state-list-drop tuatara.packages::*package-trust* (list where))
        (let ((tuatara-user:*package-ask-before-loading* t))
          (let ((f (auto-save-session
                    (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                          (list :until #'package-question-shown)
                          "y" (list :until (lambda () (trust-version-loaded))))
                    :width 240)))
            (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "from"))
            (true (search ", unsigned." *package-question-details*))))
        (is equal "unsigned" (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where)))))))

(define-test (package-trust plain-and-ftp-kept-out)
  ;; git is told never to follow a server to http:// or git:// unless :plain t allows it; ftp never
  (flet ((setting (name)
           (let* ((environment (tuatara.packages::package-git-environment))
                  (key (find-if (lambda (e) (search (format nil "=~a" name) e)) environment)))
             (and key (let ((n (subseq key (length "GIT_CONFIG_KEY_") (position #\= key))))
                        (let ((value (find-if (lambda (e) (uiop:string-prefix-p (format nil "GIT_CONFIG_VALUE_~a=" n) e)) environment)))
                          (subseq value (1+ (position #\= value)))))))))
    (flet ((protocols ()
             (find-if (lambda (e) (uiop:string-prefix-p "GIT_ALLOW_PROTOCOL=" e))
                      (tuatara.packages::package-git-environment))))
      ;; git holds to GIT_ALLOW_PROTOCOL whatever its configuration says
      (let ((tuatara.packages::*package-plain-transport* nil))
        (is equal "GIT_ALLOW_PROTOCOL=https:ssh:file" (protocols))
        (is equal "/dev/null" (setting "core.hooksPath")))
      (let ((tuatara.packages::*package-plain-transport* t))
        (is equal "GIT_ALLOW_PROTOCOL=https:ssh:file:http:git" (protocols)))))
  (fail (tuatara-user:package-source "ftp" "ftp://example.org/pkgv.git"))
  (fail (tuatara-user:load-package "pkgv" :source "ftps://example.org/pkgv.git")))

(define-test (package-trust own-git-programs-never-run)
  ;; a filter program and a hook of the person's own git settings never run on a package
  (with-trust-repository (dir where)
    (let* ((marker (merge-pathnames "filtered" dir))
           (hooked (merge-pathnames "hooked" dir))
           (hooks (ensure-directories-exist (merge-pathnames "hooks/" dir)))
           (settings (merge-pathnames "own-gitconfig" dir))
           (before (uiop:getenv "GIT_CONFIG_GLOBAL"))
           (tuatara-user:*package-ask-before-loading* nil))
      (dolist (hook '("post-checkout" "reference-transaction"))
        (put-program (merge-pathnames hook hooks) (format nil "#!/bin/sh~%touch ~a~%" (namestring hooked))))
      (alexandria:write-string-into-file
       (format nil "[user]~%	name = Test~%	email = test@example.invalid~%[commit]~%	gpgsign = false~%[filter \"own\"]~%	smudge = sh -c 'touch ~a; cat'~%	required = true~%[core]~%	hooksPath = ~a~%"
               (namestring marker) (namestring hooks))
       settings)
      (dolist (place '(".gitattributes" "pkgv/.gitattributes"))
        (alexandria:write-string-into-file (format nil "* filter=own~%")
                                           (ensure-directories-exist (merge-pathnames place dir))))
      (trust-version dir "one")
      (ignore-errors (delete-file marker))
      (ignore-errors (delete-file hooked))
      (sb-posix:setenv "GIT_CONFIG_GLOBAL" (namestring settings) 1)
      (unwind-protect
           (auto-save-session
            (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                  (list :until (lambda () (or (trust-version-loaded) (echo-says "not"))))))
        (sb-posix:setenv "GIT_CONFIG_GLOBAL" before 1))
      (is equal "one" (trust-version-loaded))
      (false (probe-file marker))
      (false (probe-file hooked)))))

(define-test (package-trust tag-checked-is-the-one-fetched)
  ;; a commit kept before, tagged anew by a signed tag: the new tag's signature is checked
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      (multiple-value-bind (bob bob-print) (trust-ssh-key dir "bob")
        (trust-version dir "one" :tag "v1")
        (auto-save-session
         (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where) t))
               (list :until (lambda () (trust-version-loaded)))))
        (let* ((kept (first (kept-versions where)))
               (fetch-head (merge-pathnames ".git/FETCH_HEAD" kept))
               (before (alexandria:read-file-into-string fetch-head)))
        (is equal "unsigned" (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where)))
        (sleep 1.1)
        (trust-git dir "-c" "gpg.format=ssh" "-c" (format nil "user.signingkey=~a" bob) "tag" "-s" "v2" "-m" "v2")
        (auto-save-session
         (list (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
               (list :until (lambda () (echo-says "up to date")))))
        (is equal bob-print (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where)))
        ;; the tag was fetched apart: nothing written into the directory kept
        (is equal before (alexandria:read-file-into-string fetch-head)))))))

(define-test (package-trust tag-not-fetched-not-read-as-unsigned)
  ;; a directory fetched by its commit, checked for a signed tag: never taken for the commit, unsigned
  (with-trust-repository (dir where)
    (let* ((bob (trust-ssh-key dir "bob"))
           (commit (trust-version dir "one"))
           (kept (namestring (merge-pathnames "kept/" dir))))
      (trust-git dir "-c" "gpg.format=ssh" "-c" (format nil "user.signingkey=~a" bob) "tag" "-s" "v1" "-m" "v1")
      (tuatara.io:ensure-private-directory kept)
      (tuatara.packages::package-git kept "init" "--quiet")
      (tuatara.packages::package-git kept "fetch" "--quiet" "--depth=1" where commit)
      (let ((signature (tuatara.packages::package-signature kept commit "v1" where)))
        (is eq :error (getf signature :status))
        (true (search "not fetched by its tag" (tuatara.packages::signer-words signature))))
      ;; fetched by the tag, its signature is the one read
      (tuatara.packages::package-git kept "fetch" "--quiet" "--depth=1" where "refs/tags/v1")
      (false (eq :none (getf (tuatara.packages::package-signature kept commit "v1" where) :status))))))

(define-test (package-trust signatures-read-strictly)
  ;; a tag's signature is its last block, not one written in its message
  (let ((object (format nil "object 0123~%type commit~%tag v1~%~%v1~%-----BEGIN SSH SIGNATURE-----~%AAAA~%-----END SSH SIGNATURE-----~%~
                             -----BEGIN PGP SIGNATURE-----~%BBBB~%-----END PGP SIGNATURE-----~%")))
    (false (tuatara.packages::ssh-signature-p object :tag))
    (is = (search "-----BEGIN PGP" object) (tuatara.packages::signature-block object :tag)))
  ;; a commit's is in its header only
  (false (tuatara.packages::signature-block (format nil "tree 0~%author A~%~%-----BEGIN PGP SIGNATURE-----~%x~%-----END PGP SIGNATURE-----~%") :commit))
  ;; gpg's status lines read only at the start of a line
  (false (tuatara.defaults::gpg-status-lines (format nil "Name [GNUPG:] GOODSIG 1 x~%")))
  (is equal '("NEWSIG" "GOODSIG 1 x")
      (tuatara.defaults::gpg-status-lines (format nil "[GNUPG:] NEWSIG~%[GNUPG:] GOODSIG 1 x~%")))
  ;; an expired signature, or one made by an expired key, is expired, as for a commit
  (loop for (line which) in '(("EXPSIG" :signature) ("EXPKEYSIG" :key))
        do (let ((signature (tuatara.packages::tag-signature
                             (format nil "[GNUPG:] ~a 42C0A0291C34DD19 Ana~%~
                                          [GNUPG:] VALIDSIG D647C771761F736B31ED8A2E42C0A0291C34DD19 x~%"
                                     line)
                             (format nil "tag v1~%~%-----BEGIN PGP SIGNATURE-----~%x~%-----END PGP SIGNATURE-----~%"))))
             (is eq :expired (getf signature :status))
             (is eq which (getf signature :expired))))
  ;; a tag holds one signature: with a second, one failing makes it bad, and two good ones are not taken
  (flet ((status (&rest lines)
           (getf (tuatara.packages::tag-signature
                  (format nil "~{[GNUPG:] ~a~%~}" lines)
                  (format nil "tag v1~%~%-----BEGIN PGP SIGNATURE-----~%x~%-----END PGP SIGNATURE-----~%"))
                 :status)))
    (let ((good (list "NEWSIG" "GOODSIG 42C0A0291C34DD19 Ana" "VALIDSIG D647C771761F736B31ED8A2E42C0A0291C34DD19 x")))
      (is eq :good (apply #'status good))
      (is eq :bad (apply #'status (append good '("NEWSIG" "BADSIG 1C34DD1942C0A029 Bo"))))
      (is eq :bad (apply #'status (append '("NEWSIG" "REVKEYSIG 1C34DD1942C0A029 Bo") good)))
      (is eq :error (apply #'status (append good good)))
      (is eq :error (apply #'status (append good '("NEWSIG" "ERRSIG 1C34DD1942C0A029 22 10 00 1795651200 9 -")))))
    (is eq :unchecked (status "NEWSIG" (concatenate 'string "ERRSIG 1C34DD1942C0A029 22 10 00 1795651200 9 "
                                                    "D647C771761F736B31ED8A2E42C0A0291C34DD19"))))
  ;; a signed commit git could not check is no unsigned one
  (is eq :error (getf (tuatara.packages::commit-signature (list "N" "" "" "" "")
                                                          (format nil "tree 0~%gpgsig -----BEGIN PGP SIGNATURE-----~% x~% -----END PGP SIGNATURE-----~%~%m~%"))
                      :status))
  (is eq :none (getf (tuatara.packages::commit-signature (list "N" "" "" "" "") (format nil "tree 0~%~%m~%")) :status))
  ;; key IDs refused in :signers, saying to name the whole fingerprint
  (true (search "whole fingerprint"
                (handler-case (progn
                                (tuatara.packages::note-package-source-terms "https://example.org/x"
                                                                             (list "42C0A0291C34DD19")) "")
                  (error (e) (princ-to-string e)))))
  ;; names shown as they are, no right-to-left override
  (is equal "Ana evil" (tuatara.packages::plain-name (format nil "Ana ~cevil" (code-char #x202E)))))

(define-test (package-trust gpg-subkey-kept-until-imported)
  ;; the usual GPG key, a primary key and a subkey that signs: the subkey's whole fingerprint is
  ;; remembered while the keyring lacks it, and the key is taken once imported
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-trust-repository (dir where)
        (let ((home (namestring (ensure-directories-exist (merge-pathnames "subkey-gnupg/" dir)))))
          (sb-posix:chmod home #o700)
          (unwind-protect
               (flet ((gpg (&rest arguments)
                        (uiop:run-program (list* "gpg" "--homedir" home "--batch" "--passphrase" "" arguments)
                                          :output :string :error-output nil :ignore-error-status t))
                      (fingerprints (text)
                        (loop for line in (uiop:split-string text :separator '(#\Newline))
                              when (uiop:string-prefix-p "fpr:" line)
                              collect (tenth (uiop:split-string line :separator ":")))))
                 (gpg "--quick-gen-key" "Rangi Waitaki <rangi@example.org>" "ed25519" "cert" "never")
                 (let ((primary (first (fingerprints (gpg "--list-keys" "--with-colons")))))
                   (gpg "--quick-add-key" primary "ed25519" "sign" "never")
                   (let ((subkey (second (fingerprints (gpg "--list-keys" "--with-colons"))))
                         (tuatara-user:*package-ask-before-loading* nil))
                     (let ((*trust-gnupg-home* home))
                       (trust-version dir "one" :gpg primary))
                     (auto-save-session
                      (list (list :until (lambda ()
                                           (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                            ;; fetched, checked and refused
                            (list :until (lambda () (echo-says "is refused")))))
                     (is equal (format nil "key:~a" subkey)
                         (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where)))
                     (give-key home primary)
                     (let ((*trust-gnupg-home* home))
                       (trust-version dir "two" :gpg primary))
                     (auto-save-session
                      (list (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                            ;; fetched, checked, compiled apart and loaded
                            (list :until (lambda () (trust-version-loaded)))))
                     (is equal "two" (trust-version-loaded))
                     (is equal primary
                         (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where))))))
            (stop-gnupg home))))))

(define-test (package-trust signature-headers-read-strictly)
  ;; a merged tag's signature in a commit's header is not the commit's own
  (false (tuatara.packages::signature-block
          (format nil "tree 0~%parent 1~%mergetag object 2~% type commit~% tag v1~% -----BEGIN PGP SIGNATURE-----~% x~% -----END PGP SIGNATURE-----~%author A~%~%m~%")
          :commit))
  (true (tuatara.packages::signature-block
         (format nil "tree 0~%author A~%gpgsig -----BEGIN SSH SIGNATURE-----~% x~% -----END SSH SIGNATURE-----~%~%m~%")
         :commit))
  ;; a tag's name read from its header, not from its message
  (false (tuatara.packages::tag-object-names-p (format nil "object 0~%type commit~%tag v1~%~%tag v2~%") "v2"))
  (true (tuatara.packages::tag-object-names-p (format nil "object 0~%type commit~%tag v2~%~%notes~%") "v2")))

(define-test (package-trust key-check-files-apart)
  ;; each check of an SSH key writes a file of its own, so that two at once never share one
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil) (names '()))
      (multiple-value-bind (alice) (trust-ssh-key dir "alice")
        (trust-version dir "one" :signer alice)
        (sb-int:encapsulate 'tuatara.io:write-private-file 'key-check-files-apart
                            (lambda (function path text)
                              (when (search ".allowed-signers-check" (namestring path)) (push (namestring path) names))
                              (funcall function path text)))
        (unwind-protect
             (auto-save-session
              (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                    (list :until (lambda () (trust-version-loaded)))
                    (list :until (lambda () (trust-version dir "two" :signer alice) t))
                    (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                    (list :until (lambda () (equal "two" (trust-version-loaded))))))
          (sb-int:unencapsulate 'tuatara.io:write-private-file 'key-check-files-apart))
        (true (>= (length names) 2))
        (is = (length names) (length (remove-duplicates names :test #'string=)))))))

(define-test (package-trust fallback-checked-and-one-job)
  ;; the version before one that failed is checked against the rules in force: refused when the
  ;; init file's :signers no longer name its signer, and not loaded at a start
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      (multiple-value-bind (alice alice-print) (trust-ssh-key dir "alice")
        (multiple-value-bind (bob bob-print) (trust-ssh-key dir "bob")
          (tuatara-user:package-source "signed" where :signers (list alice-print))
          (trust-version dir "one" :signer alice)
          (auto-save-session
           (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source "signed" :version "latest") t))
                 (list :until (lambda () (equal "one" (trust-version-loaded))))
                 (list :until (lambda () (trust-version dir "two" :signer alice) t))
                 (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                 (list :until (lambda () (equal "two" (trust-version-loaded))))))
          (tuatara-user:package-source "signed" where :signers (list bob-print))
          (let ((f (auto-save-session
                    (list (list :until (lambda () (trust-version dir "three" :signer bob :body (format nil "(defun broken (~%")) t))
                          (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
                          (list :until (lambda () (echo-says "is refused"))))
                    :width 1000)))
            (true (tuatara.frontend.fake:fake-frame-showing f "the version before it"))
            (true (tuatara.frontend.fake:fake-frame-showing f "by none of the signers its :signers name")))
          (false (fourth (tuatara.packages::package-state "pkgv" where "latest")))))))
  ;; one fetch at a time for a package, however often it is asked for
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil) (jobs nil))
      (trust-version dir "one")
      (auto-save-session
       (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
             (list :until (lambda () (trust-version-loaded)))
             (list :until (lambda () (trust-version dir "two") t))
             (list :until (lambda ()
                            (tuatara.packages::update-packages (list "pkgv"))
                            (tuatara.packages::update-packages (list "pkgv"))
                            (setf jobs (count-if (lambda (job) (and (tuatara.packages::package-fetch-p job)
                                                                    (equal "pkgv"
                                                                           (tuatara.packages::package-fetch-name job))))
                                                 tuatara.runtime:*jobs*))
                            t))
             (list :until (lambda () (equal "two" (trust-version-loaded))))))
      (is = 1 jobs))))

(define-test (package-trust guard-let-go-and-said)
  ;; a fetch that cannot be started leaves its package free to be fetched later
  (with-trust-repository (dir where)
    (trust-version dir "one")
    (sb-int:encapsulate 'tuatara.runtime:start-job-thread 'guard-let-go-and-said
                        (lambda (function &rest arguments) (declare (ignore function arguments)) (error "no thread")))
    (unwind-protect
         (handler-case (tuatara.packages::start-package-fetch "pkgv" where "latest" nil
                                                              (format nil "pkgv ~a latest" where))
           (error () nil))
      (sb-int:unencapsulate 'tuatara.runtime:start-job-thread 'guard-let-go-and-said))
    (false (member "pkgv" tuatara.packages::*fetching-packages* :test #'string=))
    (false (assoc "pkgv" (ignore-errors (symbol-value 'tuatara.packages::*packages-in-hand*)) :test #'string=))
    ;; asked for again while its question waits: said, and no second fetch started
    (let ((tuatara-user:*package-ask-before-loading* t) (jobs nil) (said nil))
      (let ((f (auto-save-session
                (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                      (list :until #'package-question-shown)
                      (list :until (lambda ()
                                     (tuatara.packages::update-packages (list "pkgv"))
                                     (setf jobs (count-if #'tuatara.packages::package-fetch-p tuatara.runtime:*jobs*))
                                     t))
                      (list :until (lambda () (setf said (echo-says "pkgv: a fetch or check of it is already running"))))
                      "n" (list :until (lambda () (echo-says "is not loaded"))))
                :width 240)))
        (true said)
        (true (tuatara.frontend.fake:fake-frame-showing f "is not loaded"))
        (is = 0 jobs)
        ;; answered: free again
        (false (assoc "pkgv" tuatara.packages::*packages-in-hand* :test #'string=))))))

(define-test (package-trust key-check-file-gone-on-error)
  ;; the file a key is checked against goes even when the check ends in an error
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil) (calls 0))
      (multiple-value-bind (alice) (trust-ssh-key dir "alice")
        (trust-version dir "one" :signer alice)
        (sb-int:encapsulate 'tuatara.packages::commit-signature 'key-check-file-gone-on-error
                            (lambda (function &rest arguments)
                              (if (= 2 (incf calls)) (error "checking failed") (apply function arguments))))
        (unwind-protect
             (auto-save-session
              (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                    (list :until (lambda () (echo-says "was not fetched")))))
          (sb-int:unencapsulate 'tuatara.packages::commit-signature 'key-check-file-gone-on-error))
        (is = 2 calls)
        (false (directory (merge-pathnames "*.allowed-signers-check-*"
                                           (directory-namestring (tuatara.packages::package-signers-file where)))))
        (false (directory (merge-pathnames ".allowed-signers-check-*"
                                           (directory-namestring (tuatara.packages::package-signers-file where)))))))))

(define-test (package-trust start-judges-the-kept-version)
  ;; the version kept is judged by who signed it, not by the source's signer: an unsigned one put
  ;; back (a fallback ended by quitting) is refused at the next start once the source is signed
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil) (key (format nil "pkgv ~a latest" where)) (first-entry nil))
      (multiple-value-bind (alice) (trust-ssh-key dir "alice")
        (trust-version dir "one")
        (auto-save-session
         (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
               (list :until (lambda () (trust-version-loaded)))
               (list :until (lambda () (setf first-entry (tuatara.packages::fetched-package key))))
               (list :until (lambda () (trust-version dir "two" :signer alice) t))
               (list :until (lambda () (tuatara.packages::update-packages (list "pkgv")) t))
               (list :until (lambda () (equal "two" (trust-version-loaded))))))
        (is equal "unsigned" (seventh first-entry))
        (tuatara.defaults::state-list-put tuatara.packages::*fetched-packages* (list first-entry))
        (setf tuatara.packages::*loaded-packages* '())
        (makunbound 'tuatara-user::*package-trust-version*)
        (let ((f (auto-save-session
                  (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                        (list :until (lambda () (echo-says "is refused"))))
                  :width 400)))
          (true (tuatara.frontend.fake:fake-frame-showing f "the versions taken before were signed by")))
        (false (trust-version-loaded))))))

(define-test (package-trust signer-remembered-after-loading)
  ;; a version taken before whose load fails does not make its signer the one remembered
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil) (key (format nil "pkgv ~a latest" where)))
      (multiple-value-bind (alice alice-print) (trust-ssh-key dir "alice")
        (tuatara-user:package-source "signed" where :signers (list alice-print))
        (let ((one (trust-version dir "one" :signer alice)))
          (auto-save-session
           (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source "signed" :version "latest") t))
                 (list :until (lambda () (trust-version-loaded)))))
          ;; the source remembered as unsigned (its :signers decide), the version kept broken, who signed it not known
          (tuatara.defaults::state-list-put tuatara.packages::*package-trust* (list (list where "unsigned" nil nil)))
          (tuatara.defaults::state-list-put tuatara.packages::*fetched-packages* (list (list key one nil t)))
          (alexandria:write-string-into-file (format nil "(defun broken (~%")
                                             (merge-pathnames "pkgv/pkgv.lisp"
                                                              (tuatara.packages::package-directory-for
                                                               where "pkgv" one))
                                             :if-exists :supersede)
          (setf tuatara.packages::*loaded-packages* '())
          (makunbound 'tuatara-user::*package-trust-version*)
          (auto-save-session
           (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source "signed" :version "latest") t))
                 (list :until (lambda () (echo-says "failed")))))
          (false (trust-version-loaded))
          (is equal "unsigned" (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where))))))))

(define-test (package-trust signature-checks-off)
  ;; with *package-check-signatures* NIL every version is taken, whoever signed it, and nothing is
  ;; remembered; self-check says so
  (flet ((verdict (signature)
           (multiple-value-list (tuatara.packages::package-trust-verdict "https://example.org/x.git" signature))))
    (let ((signatures (list '(:status :none) '(:status :bad) '(:status :error)
                            '(:status :unchecked :key-id "ABCD") '(:status :good :fingerprint "SHA256:abc"))))
      (dolist (signature (rest signatures))
        (isnt eq :take (first (verdict signature)) "checked: ~s" signature))
      (let ((tuatara-user:*package-check-signatures* nil))
        (dolist (signature signatures)
          (is eq :take (first (verdict signature)) "unchecked: ~s" signature)
          (false (third (verdict signature))))
        (false (tuatara.packages::kept-version-check-needed-p "https://example.org/x.git"
                                                              (list nil nil nil nil nil nil nil)))
        (with-self-check-waited
          (true (tuatara.frontend.fake:fake-frame-showing
                 (run-keys "M-x s e l f - c h e c k RET" :width 130 :height 50) "signatures are not checked")))))
    (true (tuatara.packages::kept-version-check-needed-p "https://example.org/x.git" (list nil nil nil nil nil nil nil)))))

(define-test (package-trust update-said-done)
  ;; package-update of several packages says when all of them are done, and which are not loaded
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      (flet ((second-package (version)
               (alexandria:write-string-into-file
                (format nil ";;;; pkgw.lisp --- A second package for the tests.~%~%(defparameter *package-trust-w* ~s)~%"
                        version)
                (ensure-directories-exist (merge-pathnames "pkgw/pkgw.lisp" dir)) :if-exists :supersede)
               (trust-git dir "add" ".")
               (trust-git dir "commit" "-q" "--no-gpg-sign" "-m" version)))
        (unwind-protect
             (progn
               (trust-version dir "one")
               (second-package "w1")
               (auto-save-session
                (list (list :until (lambda ()
                                     (tuatara-user:load-package "pkgv" :source where :version "latest")
                                     (tuatara-user:load-package "pkgw" :source where :version "latest")
                                     t))
                      (list :until (lambda () (and (trust-version-loaded) (boundp 'tuatara-user::*package-trust-w*))))
                      (list :until (lambda () (trust-version dir "two") (second-package "w2") t))
                      (list :until (lambda () (tuatara.packages::update-packages (list "pkgv" "pkgw")) t))
                      (list :until (lambda () (echo-says "The package update is done: the 2 packages are loaded"))))
                :width 240)
               (is equal "two" (trust-version-loaded))
               (is equal "w2" (symbol-value 'tuatara-user::*package-trust-w*))
               (false tuatara.packages::*package-update-round*))
          (makunbound 'tuatara-user::*package-trust-w*))))))

(define-test (package-trust question-short-details-below)
  ;; the question whether to load a package is short; where it is from, who signed it and what each key does
  ;; are shown below it while it waits, and go with it
  (with-trust-repository (dir where)
    (multiple-value-bind (alice alice-print) (trust-ssh-key dir "alice")
      (trust-version dir "one" :signer alice)
      (let ((tuatara-user:*package-ask-before-loading* t) (asked nil) (details nil))
        (auto-save-session
         (list (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
               (list :until #'package-question-shown)
               (list :until (lambda ()
                              (setf asked (tuatara.command:editor-message tuatara.command:*editor*)
                                    details (let ((buffer (tuatara.buffer:find-buffer "*Question*")))
                                              (and buffer (tuatara.buffer:buffer-string buffer))))
                              t))
               "y"
               (list :until (lambda () (trust-version-loaded)))))
        (is string= "Compile and load the package pkgv? (y, n or v) " asked)
        (true (search where details) "~s" details)
        (true (search (format nil "signed by the key ~a" alice-print) details) "~s" details)
        (true (search "v  shows its source" details))
        (false (tuatara.buffer:find-buffer "*Question*"))))))

(define-test (package-trust fetched-by-tag-read-by-native-name)
  ;; a packages directory whose name holds * or [ is read by its name as it is, not as a pattern
  (with-test-directory (dir)
    (let ((directory (concatenate 'string (tuatara.io:native dir) "odd*[name]/")))
      (sb-posix:mkdir directory #o700)
      (sb-posix:mkdir (concatenate 'string directory ".git") #o700)
      (put-file (sb-ext:parse-native-namestring (concatenate 'string directory ".git/FETCH_HEAD"))
                (format nil "0123~c~ctag 'v1' of https://example.invalid/p~%" #\Tab #\Tab))
      (true (tuatara.packages::fetched-by-tag-p directory "v1"))
      (false (tuatara.packages::fetched-by-tag-p directory "v2"))
      (false (tuatara.packages::fetched-by-tag-p (concatenate 'string (tuatara.io:native dir) "none*/") "v1")))))

(define-test (package-trust signer-named-as-vouched-for)
  ;; the name of a key is its owner's choice: one gpg holds valid is told, another only as what the key calls itself
  (flet ((words (&rest names)
           (sb-int:encapsulate 'tuatara.defaults::gpg-vouched-names 'known
                               (lambda (function &rest more) (declare (ignore function more)) names))
           (unwind-protect
                (tuatara.packages::signer-words
                 (tuatara.packages::signature-with-vouched-name (list :status :good :fingerprint "AB" :name "Kea")))
             (sb-int:unencapsulate 'tuatara.defaults::gpg-vouched-names 'known))))
    (is string= "signed by Kea (key AB)" (words '(:fully . "Moa") '(:fully . "Kea")))
    (is string= "signed by Moa (key AB)" (words '(:fully . "Moa")))
    (is string= "signed by a key that calls itself Kea, a name nobody vouches for (key AB)" (words))))

(define-test (package-trust remembered-name-told-only-when-vouched-for)
  ;; a name kept with the key trusted for a source is told as the signer's only while gpg holds it valid
  (let ((where "https://example.org/remembered.git") (old (make-string 40 :initial-element #\A))
        (new (make-string 40 :initial-element #\B)))
    (flet ((words (&rest names)
             (sb-int:encapsulate 'tuatara.defaults::gpg-vouched-names 'known
                                 (lambda (function fingerprint &rest more)
                                   (declare (ignore function more))
                                   (and (string= fingerprint old) names)))
             (unwind-protect
                  (let ((trusted (list where old "Kea" nil)))
                    (tuatara.defaults::state-list-put tuatara.packages::*package-trust* (list trusted))
                    (false (search "Kea" (tuatara.packages::package-signed-words where)))
                    (nth-value 1 (tuatara.packages::package-trust-verdict
                                  where (tuatara.packages::signature-with-vouched-name
                                         (list :status :good :fingerprint new :name "Bo") trusted))))
               (sb-int:unencapsulate 'tuatara.defaults::gpg-vouched-names 'known)
               (tuatara.defaults::state-list-drop tuatara.packages::*package-trust* (list where)))))
      (let ((said (words)))
        (false (search "Kea" said) "~a" said)
        (true (search (format nil "taken before were signed by the key ~a" old) said) "~a" said))
      (let ((said (words '(:fully . "Kea"))))
        (true (search (format nil "taken before were signed by Kea (key ~a)" old) said) "~a" said)))))

;;; The key that signs the Tuatara-Editor packages

(define-test (package-trust carried-key-is-the-published-one)
  ;; the key built in is the one its fingerprint names, public, alone and not run out
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-gpg-home (home)
        (is equal nil (tuatara.packages::carried-key-refusal)))))

(define-test (package-trust tuatara-editor-source-matched-strictly)
  (dolist (where '("https://github.com/Tuatara-Editor/tuatara-themes"
                   "https://github.com/Tuatara-Editor/tuatara-themes.git"
                   "https://github.com/Tuatara-Editor/x/"))
    (true (tuatara.packages::tuatara-editor-source-p where) "~a" where))
  (dolist (where (list "https://github.com/Tuatara-Editor-x/tuatara-themes" "https://github.com/xTuatara-Editor/themes"
                       "https://github.com.example.org/Tuatara-Editor/themes"
                       "https://example.org/github.com/Tuatara-Editor/x"
                       "https://github.com@example.org/Tuatara-Editor/x"
                       "https://example.org/?https://github.com/Tuatara-Editor/x"
                       "https://github.com:444/Tuatara-Editor/x" "https://githubxcom/Tuatara-Editor/x"
                       "http://github.com/Tuatara-Editor/x" "git://github.com/Tuatara-Editor/x"
                       "https://github.com/Tuatara-Editor/../evil/x" "https://github.com/Tuatara-Editor/.."
                       "https://github.com/Tuatara-Editor/x/../../evil/y" "https://github.com/Tuatara-Editor/"
                       "https://github.com/Tuatara-Editor/%2e%2e" "https://github.com/Tuatara-Editor/x?y"
                       "/Tuatara-Editor/x"
                       (format nil "https://github.com/Tuatara-Editor/x~%")
                       (format nil "~%https://github.com/Tuatara-Editor/x")
                       (format nil "https://github.com/Tuatara-Editor/~a" (code-char #x445))))
    (false (tuatara.packages::tuatara-editor-source-p where) "~s" where)))

(define-test (package-trust missing-key-says-what-to-do)
  (let ((ours "https://github.com/Tuatara-Editor/tuatara-themes") (theirs "https://example.org/tally.git")
        (key "9938B239826B86238AF8FCD8174D492DDF3F6B9D") (other (make-string 40 :initial-element #\B)))
    (flet ((steps (where print) (tuatara.packages::missing-key-steps where print))
           (line-p (line text)
             (find line (uiop:split-string text :separator '(#\Newline))
                   :key (lambda (l) (string-left-trim " " l)) :test #'string=))
           (remembered (where print)
             (third (multiple-value-list (tuatara.packages::package-trust-verdict
                                          where (list :status :unchecked :key-id print))))))
      (let ((text (steps ours key)))
        (true (line-p "curl -fsS https://github.com/YardQuit.gpg -o ~/yardquit.asc" text) "~a" text)
        (true (line-p "gpg --show-keys ~/yardquit.asc" text))
        (true (line-p key text))
        (true (search "M-x gpg-keys-import" text))
        (true (search "M-x package-update" text)))
      (dolist (where (list theirs "https://github.com/Tuatara-Editor-x/tuatara-themes"
                           "https://github.com.example.org/Tuatara-Editor/themes"))
        (let ((text (steps where key)))
          (true (search "comes from the package's author" text) "~a" text)
          (false (search "YardQuit" text))
          (true (line-p key text))
          (true (line-p "gpg --show-keys --with-subkey-fingerprint ~/author.asc" text))
          (true (search "M-x gpg-keys-import" text))))
      ;; another key on the packages' own source is not to be imported, and their own is remembered in its place
      (let ((text (steps ours other)))
        (true (search "do not import it" text) "~a" text)
        (true (line-p key text))
        (false (search "gpg-keys-import" text)))
      (is equal (format nil "key:~a" key) (second (remembered ours other)))
      (is equal (format nil "key:~a" key) (second (remembered ours key)))
      (is equal (format nil "key:~a" other) (second (remembered theirs other)))
      ;; one your keyring has, but expired: where the newest is
      (flet ((expired (print)
               (tuatara.packages::signer-words (list :status :expired :expired :key :fingerprint print))))
        (true (search "https://github.com/YardQuit.gpg" (expired key)))
        (false (search "https://github.com/YardQuit.gpg" (expired other)))
        (true (search "gpg-keys-import" (expired other))))
      ;; offered only for that source and that key
      (true (tuatara.packages::key-import-helps-p ours key))
      (false (tuatara.packages::key-import-helps-p ours other))
      (false (tuatara.packages::key-import-helps-p theirs key)))))

(define-test (package-trust remembered-signer-decides)
  ;; every signature against everything that may be remembered: taken, asked about or refused, and which key is
  ;; said to be missing, none when importing it would not help
  (let* ((ours "https://github.com/Tuatara-Editor/verdicts") (theirs "https://example.org/verdicts.git")
         (key tuatara.packages::*tuatara-editor-key-fingerprint*) (other (make-string 40 :initial-element #\B))
         (signatures (list (list :status :good :fingerprint key) (list :status :good :fingerprint other)
                           (list :status :none) (list :status :unchecked :key-id key)
                           (list :status :unchecked :key-id other))))
    (dolist (where (list ours theirs))
      (loop for (remembered kinds missing)
              in `((nil (:ask :ask :ask :refuse :refuse) (,key ,other))
                   ("unsigned" (:take :take :take :refuse :refuse) (,key ,other))
                   (,key (:take :refuse :refuse :refuse :refuse) (,key nil))
                   (,other (:refuse :take :refuse :refuse :refuse) (nil ,other))
                   (,(format nil "key:~a" key) (:take :refuse :refuse :refuse :refuse)
                    ;; on the packages' own source that another key signed is told as such
                    (,key ,(and (string= where ours) other)))
                   (,(format nil "key:~a" other) (:refuse :take :refuse :refuse :refuse) (nil ,other)))
            do (tuatara.defaults::state-list-drop tuatara.packages::*package-trust* (list where))
               (when remembered
                 (tuatara.defaults::state-list-put tuatara.packages::*package-trust*
                                                   (list (list where remembered nil nil))))
               (unwind-protect
                    (let ((verdicts (loop for signature in signatures
                                          collect (multiple-value-list
                                                   (tuatara.packages::package-trust-verdict where signature)))))
                      (is equal kinds (mapcar #'first verdicts) "~a ~a" where remembered)
                      (is equal (list* nil nil nil missing) (mapcar #'fourth verdicts) "~a ~a" where remembered))
                 (tuatara.defaults::state-list-drop tuatara.packages::*package-trust* (list where)))))
    ;; an unknown key first and an unsigned version then: refused, not asked about
    (dolist (where (list ours theirs))
      (dolist (first-key (list key other))
        (unwind-protect
             (progn
               (tuatara.defaults::state-list-put
                tuatara.packages::*package-trust*
                (list (third (multiple-value-list (tuatara.packages::package-trust-verdict
                                                   where (list :status :unchecked :key-id first-key))))))
               (is eq :refuse (tuatara.packages::package-trust-verdict where (list :status :none))))
          (tuatara.defaults::state-list-drop tuatara.packages::*package-trust* (list where)))))
    ;; the signers named come before what is remembered
    (flet ((verdict (named signature)
             (let ((tuatara.packages::*package-signers* (list (list ours named))))
               (multiple-value-list (tuatara.packages::package-trust-verdict ours signature)))))
      (is equal (list :refuse key) (let ((said (verdict key (fourth signatures)))) (list (first said) (fourth said))))
      (let ((said (verdict other (fourth signatures))))
        (is equal '(:refuse nil nil) (list (first said) (third said) (fourth said)))
        (true (search "by none of the signers its :signers name" (second said)) "~a" said)))))

(defun gpg-text (home &rest arguments)
  "What gpg prints, run with ARGUMENTS on the GnuPG directory HOME, no passphrase asked."
  (uiop:run-program (list* "gpg" "--homedir" home "--batch" "--yes" "--pinentry-mode" "loopback"
                           "--passphrase" "" arguments)
                    :output :string :error-output nil :ignore-error-status t))

(defun gpg-held-p (fingerprint)
  "True when the keyring in force holds the key FINGERPRINT."
  (search fingerprint (uiop:run-program (list "gpg" "--homedir" (sb-posix:getenv "GNUPGHOME") "--batch" "--with-colons"
                                              "--list-keys")
                                        :output :string :ignore-error-status t)))

(defmacro with-carried-key ((dir print home) &body body)
  "Run BODY with an empty keyring in force and Tuatara carrying a made-up key,
PRINT its fingerprint and HOME the GnuPG directory in DIR it signs from."
  (alexandria:with-gensyms (mine)
    `(with-gpg-home (,mine)
       (multiple-value-bind (,home ,print) (other-gnupg-key ,dir)
         (let ((fingerprint tuatara.packages::*tuatara-editor-key-fingerprint*)
               (key tuatara.packages::*tuatara-editor-key*))
           ;; set, not bound: threads of the background read them
           (unwind-protect
                (progn (setf tuatara.packages::*tuatara-editor-key-fingerprint* ,print
                             tuatara.packages::*tuatara-editor-key* (gpg-text ,home "--armor" "--export" ,print))
                       ,@body)
             (setf tuatara.packages::*tuatara-editor-key-fingerprint* fingerprint
                   tuatara.packages::*tuatara-editor-key* key)
             (stop-gnupg ,home)))))))

(define-test (package-trust carried-key-imported-alone)
  ;; whatever the file carried holds, only the one key goes in: another, one more, a secret one, a revoked or
  ;; expired one leaves the keyring as it was
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-test-directory (dir)
        (with-carried-key (dir print home)
          (let ((good tuatara.packages::*tuatara-editor-key*))
            (flet ((refused (text words)
                     (setf tuatara.packages::*tuatara-editor-key* text)
                     (let ((said (handler-case (progn (tuatara.packages::import-carried-key (list nil))
                                                      "taken")
                                   (error (e) (princ-to-string e)))))
                       (true (search words said) "~a: ~a" words said))
                     (false (gpg-held-p "pub:") "~a" words)))
              (gpg-text home "--quick-gen-key" "Moa <moa@example.org>" "ed25519" "sign" "never")
              (refused (gpg-text home "--armor" "--export") "alone")
              (refused (gpg-text home "--armor" "--export" "moa@example.org") "alone")
              (refused (gpg-text home "--armor" "--export-secret-keys" print) "alone")
              (refused "no key at all" "")
              (refused "" "")
              (gpg-text home "--quick-set-expire" print "seconds=1")
              (sleep 2.1)
              (refused (gpg-text home "--armor" "--export" print) "expired on")
              (gpg-text home "--quick-set-expire" print "never")
              (let ((revocation (merge-pathnames (format nil "openpgp-revocs.d/~a.rev" print) home))
                    (ready (namestring (merge-pathnames "ready.rev" dir))))
                (alexandria:write-string-into-file
                 (cl-ppcre:regex-replace "(?m)^:-----BEGIN" (uiop:read-file-string revocation) "-----BEGIN") ready)
                (gpg-text home "--import" ready)
                (refused (gpg-text home "--armor" "--export" print) "revoked"))
              (setf tuatara.packages::*tuatara-editor-key* good)
              (tuatara.packages::import-carried-key (list nil))
              (true (gpg-held-p print))
              ;; once more changes nothing
              (tuatara.packages::import-carried-key (list nil))
              (true (gpg-held-p print))))))))

(define-test (package-trust keyring-not-written-said)
  ;; a keyring that cannot be written: said, not taken for done
  (if (or (null (tuatara.defaults::gpg-path)) (zerop (sb-posix:geteuid)))
      (skip "gpg is not installed here, or this is root, whom no mode stops" (true nil))
      (with-test-directory (dir)
        (with-carried-key (dir print home)
          (let ((mine (sb-posix:getenv "GNUPGHOME")))
            (gpg-held-p "pub:")
            (sb-posix:chmod mine #o500)
            (unwind-protect (true (search "did not take the key"
                                          (handler-case (progn (tuatara.packages::import-carried-key (list nil))
                                                               "taken")
                                            (error (e) (princ-to-string e)))))
              (sb-posix:chmod mine #o700))
            (false (gpg-held-p print)))))))

(defun import-question-shown ()
  "True while the question whether to import the key of the Tuatara-Editor packages waits for its key."
  (and tuatara.command::*key-question*
       (search "Import the key that signs" (or (tuatara.command:editor-message tuatara.command:*editor*) ""))))

(defmacro with-tuatara-editor-repository ((dir names where) &body body)
  "Run BODY with git taking the address of each of NAMES, repositories of
github.com/Tuatara-Editor, for the test repository DIR; WHERE a function giving a
name's address."
  (alexandria:with-gensyms (own real)
    `(with-trust-repository (,dir ,real)
       (flet ((,where (name) (format nil "https://github.com/Tuatara-Editor/~a" name)))
         (let ((,own (namestring (merge-pathnames "editor.gitconfig" ,dir))))
           (alexandria:write-string-into-file
            (format nil "[include]~%  path = ~a~%[url \"~a\"]~%~{  insteadOf = ~a~%~}"
                    (sb-posix:getenv "GIT_CONFIG_GLOBAL") ,real (mapcar #',where ,names))
            ,own)
           (with-environment-variable ("GIT_CONFIG_GLOBAL" ,own)
             (unwind-protect (progn ,@body)
               (dolist (name ,names)
                 (tuatara.defaults::state-list-drop tuatara.packages::*package-trust* (list (,where name)))
                 (tuatara.packages::delete-package-directories-later
                  (remove-if-not #'probe-file
                                 (list (tuatara.packages::package-source-directory (,where name)))))
                 (tuatara.defaults::state-list-drop
                  tuatara.packages::*fetched-packages*
                  (remove-if-not (lambda (key) (search (,where name) key))
                                 (mapcar #'first (tuatara.defaults::state-list-entries
                                                  tuatara.packages::*fetched-packages*))))))))))))

(defun lacking-key-p (&rest names)
  "True when each of NAMES was refused for want of a key, and nothing is under way."
  (and (packages-settled-p)
       (every (lambda (name) (assoc name tuatara.packages::*packages-lacking-key* :test #'string=)) names)))

(define-test (package-trust carried-key-offered-once-and-imported)
  ;; two packages refused at one start for want of the key: one question; n changes nothing and says how; from
  ;; package-trust-again, which fetches nothing, y imports it and both are fetched again and load
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-tuatara-editor-repository (dir '("pkgv" "pkgw") address)
        (with-carried-key (dir print home)
          (let ((tuatara-user:*package-ask-before-loading* nil) (questions 0) (details nil) (state nil) (trust nil))
            (let ((*trust-gnupg-home* home))
              (alexandria:write-string-into-file (format nil "(defparameter *package-trust-other* t)~%")
                                                 (ensure-directories-exist (merge-pathnames "pkgw/pkgw.lisp" dir)))
              (trust-version dir "one" :gpg print))
            (sb-int:encapsulate 'tuatara.packages::carried-key-question-details 'counted
                                (lambda (function)
                                  (incf questions)
                                  (let ((made (funcall function)))
                                    (setf details (details-text made))
                                    made)))
            (unwind-protect
                 (progn
                   (auto-save-session
                    (list (list :until (lambda ()
                                         (dolist (name '("pkgv" "pkgw") t)
                                           (declare-test-package name (address name)))))
                          (list :until #'import-question-shown)
                          "n"
                          (list :until (lambda () (and (lacking-key-p "pkgv" "pkgw")
                                                       (said-in-session "3. Import it: M-x gpg-keys-import"))))
                          (list :until (lambda ()
                                         (setf state (tuatara.packages::declared-package-condition "pkgv")
                                               trust (tuatara.defaults::state-list-find
                                                      tuatara.packages::*package-trust* (address "pkgv")))
                                         t)))
                    :width 240)
                   (is = 1 questions)
                   (true (search print details))
                   (true (search "https://github.com/YardQuit.gpg" details))
                   (true (search "adds the key to your own GnuPG keyring" details))
                   (is equal "no key" state)
                   (is equal (format nil "key:~a" print) (second trust))
                   (false (gpg-held-p print))
                   (false (trust-version-loaded))
                   (auto-save-session
                    (list "M-x p a c k a g e - t r u s t - a g a i n RET" "p k g v RET"
                          (list :until #'import-question-shown)
                          (list :until (lambda () (setf state (said-in-session "Fetching the package")) t))
                          "y"
                          (list :until (lambda ()
                                         (and (trust-version-loaded) (boundp 'tuatara-user::*package-trust-other*)
                                              (packages-settled-p)))))
                    :width 240)
                   (false state)
                   (true (gpg-held-p print))
                   (is = 2 questions)
                   (is equal print (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust*
                                                                              (address "pkgv")))))
              (sb-int:unencapsulate 'tuatara.packages::carried-key-question-details 'counted)
              (makunbound 'tuatara-user::*package-trust-other*)))))))

(define-test (package-trust carried-key-only-told-in-a-safe-visit)
  ;; with a file opened safely before you nothing is asked, only told
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-tuatara-editor-repository (dir '("pkgv") address)
        (with-carried-key (dir print home)
          (let ((asked nil))
            (let ((*trust-gnupg-home* home)) (trust-version dir "one" :gpg print))
            (auto-save-session
             (list (list :until (lambda ()
                                  (setf (tuatara.io:safe-visit-p (tuatara.command:current-buffer)) t)
                                  (declare-test-package "pkgv" (address "pkgv"))))
                   (list :until (lambda ()
                                  (when (import-question-shown) (setf asked t))
                                  (or asked (said-in-session "3. Import it: M-x gpg-keys-import")))))
             :width 240)
            (false asked)
            (false (gpg-held-p print)))))))

(define-test (package-trust trust-again-says-the-key-is-missing)
  ;; another source's key: trusting anew says that it does not help, and fetches nothing
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-trust-repository (dir where)
        (multiple-value-bind (home print) (other-gnupg-key dir)
          (unwind-protect
               (let ((preview nil) (fetched nil))
                 (let ((*trust-gnupg-home* home)) (trust-version dir "one" :gpg print))
                 (auto-save-session
                  (list (list :until (lambda () (declare-test-package "pkgv" where)))
                        (list :until (lambda () (and (lacking-key-p "pkgv") (echo-says "says what to do"))))
                        (list :until (lambda ()
                                       (setf preview (tuatara.buffer:buffer-string
                                                      (tuatara.packages::package-preview-buffer
                                                       (tuatara.packages::declared-package "pkgv"))))
                                       t))))
                 (true (search "comes from the package's author" preview) "~a" preview)
                 (true (search print preview))
                 (auto-save-session
                  (list "M-x p a c k a g e - t r u s t - a g a i n RET" "p k g v RET"
                        (list :until (lambda () (echo-says "anew does not help")))
                        (list :until (lambda () (setf fetched (said-in-session "Fetching the package")) t)))
                  :width 240)
                 (false fetched)
                 (is equal (format nil "key:~a" print)
                     (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where))))
            (stop-gnupg home))))))

(defmacro with-refused-package ((dir where print home) &body body)
  "Run BODY with a package pkgv at WHERE, an address of github.com/Tuatara-Editor
\(WITH-TUATARA-EDITOR-REPOSITORY, DIR its repository), its one version signed by the
key PRINT, made in HOME, which Tuatara carries and the keyring in force lacks. A
version is loaded unasked, and versions signed later are signed from HOME."
  `(if (null (tuatara.defaults::gpg-path))
       (skip "gpg is not installed here" (true nil))
       (with-tuatara-editor-repository (,dir '("pkgv") address)
         (with-carried-key (,dir ,print ,home)
           (let ((,where (address "pkgv")) (*trust-gnupg-home* ,home) (tuatara-user:*package-ask-before-loading* nil))
             (trust-version ,dir "one" :gpg ,print)
             ,@body)))))

(defun gpg-settled-p ()
  "True when no package is under way and gpg does nothing in the background."
  (and (packages-settled-p)
       (notany (lambda (job) (typep job 'tuatara.defaults::gpg-job)) tuatara.runtime:*jobs*)))

(defun give-key (home print)
  "Import the public key PRINT of the GnuPG directory HOME into the keyring in force, as in a terminal."
  (with-input-from-string (key (gpg-text home "--armor" "--export" print))
    (uiop:run-program (list "gpg" "--homedir" (sb-posix:getenv "GNUPGHOME") "--batch" "--import")
                      :input key :error-output nil))
  (gpg-held-p print))

(defun gpg-script (dir &rest lines)
  "A program in DIR for gpg's, a shell script of LINES; its file."
  (let ((file (namestring (merge-pathnames "gpg-script" dir))))
    (alexandria:write-string-into-file (format nil "#!/bin/sh~%~{~a~%~}" lines) file :if-exists :supersede)
    (sb-posix:chmod file #o755)
    file))

(defun messages-of (function)
  "What *Messages* got while FUNCTION, of no arguments, ran."
  (let* ((tuatara.command:*messages-kept* most-positive-fixnum)
         (start (tuatara.buffer:buffer-size (tuatara.command::messages-buffer))))
    (funcall function)
    (tuatara.buffer:buffer-string (tuatara.command::messages-buffer) :start start)))

(define-test (package-trust new-signer-not-led-to-an-import)
  ;; versions taken were signed by one key and the next by another, unknown: that the signer changed is said, the
  ;; version loaded kept, and no step leads to importing the new key
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-trust-repository (dir where)
        (with-gpg-home (mine)
          (multiple-value-bind (home print) (other-gnupg-key dir)
            (unwind-protect
                 (let ((*trust-gnupg-home* home) (tuatara-user:*package-ask-before-loading* nil))
                   (trust-version dir "one" :gpg print)
                   (give-key home print)
                   (auto-save-session (list (list :until (lambda () (declare-test-package "pkgv" where)))
                                            (list :until #'trust-version-loaded)
                                            (list :until #'packages-settled-p)))
                   (gpg-text home "--quick-gen-key" "Moa <moa@example.org>" "ed25519" "sign" "never")
                   (trust-version dir "two" :gpg "moa@example.org")
                   (let ((said (messages-of
                                (lambda ()
                                  (auto-save-session
                                   (list (list :until (lambda () (tuatara.packages::update-packages '("pkgv")) t))
                                         (list :until (lambda ()
                                                        (and (gpg-settled-p) (said-in-session "is refused"))))))))))
                     (true (search (format nil "the versions taken before were signed by the key ~a" print) said)
                           "~a" said)
                     (true (search "The version loaded now is kept" said) "~a" said)
                     (false (search "3. Import it" said) "~a" said))
                   (is equal "one" (trust-version-loaded)))
              (stop-gnupg home)))))))

(define-test (package-trust signers-named-others-no-import-offered)
  ;; the init file names another signer: that is said, and no import offered, which would not help
  (with-refused-package (dir where print home)
    (let* ((asked nil)
           (said (unwind-protect
                      (messages-of
                       (lambda ()
                         (auto-save-session
                          (list (list :until (lambda ()
                                               (tuatara.packages::declare-package
                                                "pkgv" :source where :version "latest"
                                                       :signers (list (make-string 40 :initial-element #\C)))
                                               t))
                                (list :until (lambda ()
                                               (when (import-question-shown) (setf asked t))
                                               (or asked (and (gpg-settled-p) (said-in-session "is refused")))))))))
                   (setf tuatara.packages::*package-signers* '()))))
      (false asked)
      (true (search "its :signers in the init file say whose versions are taken" said) "~a" said)
      (false (search "3. Import it" said) "~a" said)
      (false (gpg-held-p print)))))

(define-test (package-trust key-offered-when-the-newest-needs-a-newer-tuatara)
  ;; the newest version needs a newer Tuatara and the key is missing: the import is offered all the same, and after y
  ;; the older version that fits is taken, and which Tuatara the newest needs is said
  (with-refused-package (dir where print home)
    (trust-version dir "two" :gpg print :needs "99.5")
    (let ((said (messages-of
                 (lambda ()
                   (auto-save-session (list (list :until (lambda () (declare-test-package "pkgv" where)))
                                            (list :until #'import-question-shown)
                                            "y"
                                            (list :until #'trust-version-loaded)
                                            (list :until #'gpg-settled-p)))))))
      (is equal "one" (trust-version-loaded))
      (true (cl-ppcre:scan "(?s)Keys imported.*needs Tuatara 99.5 or later" said) "~a" said))))

(define-test (package-trust older-version-taken-is-checked)
  ;; the older version taken for a newest that needs a newer Tuatara is checked by its own signature: one by another
  ;; key, held in the keyring, and an unsigned one are refused after the import, as the newest was the packages' own
  (dolist (signer '("moa@example.org" nil))
    (with-refused-package (dir where print home)
      (gpg-text home "--quick-gen-key" "Moa <moa@example.org>" "ed25519" "sign" "never")
      (give-key home "moa@example.org")
      (trust-version dir "older" :gpg signer)
      (trust-version dir "newest" :gpg print :needs "99.5")
      (auto-save-session
       (list (list :until (lambda () (declare-test-package "pkgv" where)))
             (list :until #'import-question-shown)
             "y"
             (list :until (lambda ()
                            (or (trust-version-loaded)
                                (said-in-session "and the Tuatara-Editor packages are signed by"))))
             (list :until #'gpg-settled-p)))
      (true (gpg-held-p print))
      (false (trust-version-loaded) "~a" signer)
      (is equal (format nil "key:~a" print)
          (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where))))))

(define-test (package-trust trust-dropped-as-a-refused-fetch-ends)
  ;; package-trust-again is answered between the fetch that refused the newest version and the telling of it: the
  ;; signer refused is not remembered, and the older version's signer is still the one taken
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* nil))
      (multiple-value-bind (alice alice-print) (trust-ssh-key dir "alice")
        (trust-version dir "one" :signer alice)
        (auto-save-session
         (list (list :until (lambda () (declare-test-package "pkgv" where)))
               (list :until (lambda () (and (trust-version-loaded) (packages-settled-p))))
               (list :until (lambda ()
                              (trust-version dir "two" :signer (trust-ssh-key dir "bob") :needs "99.5")
                              (tuatara.packages::update-packages '("pkgv"))
                              t))
               "M-x p a c k a g e - t r u s t - a g a i n RET"
               "p k g v"
               ;; the fetch has looked at who signed the version; what it found is told once the prompt is answered
               (list :until (lambda ()
                              (let ((job (cdr (assoc "pkgv" tuatara.packages::*packages-in-hand* :test #'string=))))
                                (and job (not (tuatara.runtime:job-running-p job))))))
               "RET"
               (list :until (lambda () (and (said-in-session "is trusted anew") (packages-settled-p)))))
         :width 300)
        (is equal "one" (trust-version-loaded))
        (is equal alice-print (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where)))))))

(defmacro with-compiling-held ((release) &body body)
  "Run BODY with each package let load waiting, in the background, before it is
compiled, until RELEASE, a function, is called with its name, or with none for all
of them: true, as a step wants it."
  (alexandria:with-gensyms (gate)
    `(let ((,gate (list '())))
       (sb-int:encapsulate 'tuatara.packages::compile-package-apart 'held
                           (lambda (function &rest arguments)
                             (loop repeat 6000 until (or (member t (car ,gate))
                                                             (member (third arguments) (car ,gate) :test #'equal))
                                   do (sleep 0.01))
                             (apply function arguments)))
       (unwind-protect (flet ((,release (&optional (name t)) (push name (car ,gate)) t)) ,@body)
         (push t (car ,gate))
         (sb-int:unencapsulate 'tuatara.packages::compile-package-apart 'held)))))

(defun package-loading-p (name)
  "True when the package NAME was let load and is not loaded yet."
  (tuatara.packages::package-load-p (cdr (assoc name tuatara.packages::*packages-in-hand* :test #'string=))))

(defun second-trust-package (dir &optional (body (format nil "(defparameter *package-trust-other* t)~%")))
  "Write the package pkgw, holding BODY, into the repository DIR, for the next commit
there (TRUST-VERSION)."
  (alexandria:write-string-into-file body
                                     (ensure-directories-exist (merge-pathnames "pkgw/pkgw.lisp" dir))
                                     :if-exists :supersede))

(defun trusted-signer (where)
  "Who is remembered as the signer of the source WHERE, or NIL."
  (second (tuatara.defaults::state-list-find tuatara.packages::*package-trust* where)))

(define-test (package-trust packages-of-one-source-loaded-together)
  ;; two packages of a source not known before, the second's version by another signer and its fetch ending while the
  ;; first still loads: the second is judged by the first's signer, asked or not
  (dolist (asks '(nil t))
    (with-trust-repository (dir where)
      (let ((tuatara-user:*package-ask-before-loading* asks) (questions 0))
        (multiple-value-bind (alice alice-print) (trust-ssh-key dir "alice")
          (second-trust-package dir)
          (trust-version dir "one" :signer alice)
          (unwind-protect
               (with-compiling-held (release)
                 (auto-save-session
                  (append
                   (list (list :until (lambda () (declare-test-package "pkgv" where))))
                   (when asks (list (list :until #'package-question-shown) "y"))
                   (list (list :until (lambda () (package-loading-p "pkgv")))
                         (list :until (lambda ()
                                        (trust-version dir "two" :signer (trust-ssh-key dir "bob"))
                                        (declare-test-package "pkgw" where)))
                         (list :until (lambda ()
                                        (when (package-question-shown) (incf questions))
                                        (or (plusp questions) (package-loading-p "pkgw")
                                            (said-in-session "pkgw from"))))
                         (list :until (lambda () (or (plusp questions) (said-in-session "is refused")
                                                     (package-loading-p "pkgw")))))
                   (when asks (list "y"))
                   (list (list :until #'release)
                         (list :until (lambda () (and (trust-version-loaded) (packages-settled-p))))))
                  :width 300)
                 (is = 0 questions)
                 (is equal "one" (trust-version-loaded))
                 (false (boundp 'tuatara-user::*package-trust-other*))
                 (is equal alice-print (trusted-signer where)))
            (makunbound 'tuatara-user::*package-trust-other*)))))))

(define-test (package-trust source-held-to-the-signer-being-loaded)
  ;; a signer being loaded counts until one is remembered, before unsigned versions and a key not held yet
  (let* ((where "https://example.org/held.git") (alice (list where "SHA256:alice" nil nil))
         (unsigned (list where "unsigned" nil nil)) (bob (list where "SHA256:bob" nil nil))
         (pinned (list where (format nil "key:~a" (make-string 40 :initial-element #\A)) nil nil)))
    (flet ((held-to (remembered &rest loading)
             (let ((tuatara.packages::*signers-loading* (loop for entry in loading for n from 1
                                                              collect (cons (princ-to-string n) entry))))
               (unwind-protect
                    (progn
                      (when remembered
                        (tuatara.defaults::state-list-put tuatara.packages::*package-trust* (list remembered)))
                      (tuatara.packages::trusted-of-source where))
                 (tuatara.defaults::state-list-drop tuatara.packages::*package-trust* (list where))))))
      (is equal nil (held-to nil))
      (is equal nil (held-to nil (list "https://example.org/other.git" "SHA256:alice" nil nil)))
      (is equal unsigned (held-to nil unsigned))
      (is equal alice (held-to nil unsigned alice))
      (is equal alice (held-to unsigned alice))
      (is equal alice (held-to pinned alice))
      (is equal pinned (held-to pinned))
      (is equal bob (held-to bob alice)))))

(define-test (package-trust trust-changed-while-the-question-stands)
  ;; the trust in the source changed, as by another session, while a new version is asked about: dropped, the y, which
  ;; saw the signer, has it remembered; another signer there by then, the version is refused, the one before still taken
  (dolist (change '(:dropped :another))
    (with-trust-repository (dir where)
      (multiple-value-bind (alice alice-print) (trust-ssh-key dir "alice")
        (let ((tuatara-user:*package-ask-before-loading* t)
              (one (trust-version dir "one" :signer alice)) (questions 0) (other "SHA256:another"))
          (auto-save-session
           (list (list :until (lambda () (declare-test-package "pkgv" where)))
                 (list :until #'package-question-shown)
                 "y"
                 (list :until (lambda () (and (trust-version-loaded) (packages-settled-p))))
                 (list :until (lambda ()
                                (trust-version dir "two" :signer alice)
                                (tuatara.packages::update-packages '("pkgv"))
                                t))
                 (list :until #'package-question-shown)
                 (list :until (lambda ()
                                (tuatara.defaults::state-list-drop tuatara.packages::*package-trust* (list where))
                                (when (eq change :another)
                                  (tuatara.defaults::state-list-put tuatara.packages::*package-trust*
                                                                    (list (list where other nil nil))))
                                t))
                 "y"
                 (list :until (lambda ()
                                (when (package-question-shown) (incf questions))
                                (packages-settled-p))))
           :width 300)
          (is = 0 questions)
          (is equal (if (eq change :dropped) "two" "one") (trust-version-loaded))
          (is equal (if (eq change :dropped) alice-print other) (trusted-signer where))
          (when (eq change :another)
            (let ((entry (tuatara.packages::package-state "pkgv" where "latest")))
              (is equal one (second entry))
              (true (fourth entry))))))))
  ;; the first version refused so: nothing remembered of the package
  (with-trust-repository (dir where)
    (let ((tuatara-user:*package-ask-before-loading* t))
      (trust-version dir "one" :signer (trust-ssh-key dir "alice"))
      (auto-save-session
       (list (list :until (lambda () (declare-test-package "pkgv" where)))
             (list :until #'package-question-shown)
             (list :until (lambda ()
                            (tuatara.defaults::state-list-put tuatara.packages::*package-trust*
                                                              (list (list where "SHA256:another" nil nil)))
                            t))
             "y"
             (list :until (lambda () (and (said-in-session "is refused") (packages-settled-p)))))
       :width 300)
      (false (trust-version-loaded))
      (is equal nil (tuatara.packages::package-state "pkgv" where "latest")))))

(define-test (package-trust trust-dropped-while-a-package-loads)
  ;; nothing is remembered on disk while the first version is compiled, so that a start after an end there asks again;
  ;; package-trust-again meanwhile: what was dropped is not written as it has loaded, nor by the fetch that follows,
  ;; and the next start asks
  (with-trust-repository (dir where)
    (let ((alice (trust-ssh-key dir "alice")) (tuatara-user:*package-ask-before-loading* t) (during :unseen)
          (checked nil))
      (trust-version dir "one" :signer alice)
      (with-compiling-held (release)
        (auto-save-session
         (list (list :until (lambda () (declare-test-package "pkgv" where)))
               (list :until #'package-question-shown)
               "y"
               (list :until (lambda () (package-loading-p "pkgv")))
               (list :until (lambda () 
                                (setf during (trusted-signer where)
                                      checked (let ((tuatara.packages::*signers-loading* '())) ; as a new start has it
                                                (tuatara.packages::kept-version-check-needed-p
                                                 where (tuatara.packages::package-state "pkgv" where "latest"))))
                                t))
               "M-x p a c k a g e - t r u s t - a g a i n RET" "p k g v RET"
               (list :until (lambda () (said-in-session "is trusted anew")))
               (list :until #'release)
               (list :until (lambda () (and (trust-version-loaded) (said-in-session "is up to date")
                                            (packages-settled-p)))))
         :width 300))
      (is equal nil during)
      (true checked)
      (is equal nil (trusted-signer where))
      ;; the next start
      (makunbound 'tuatara-user::*package-trust-version*)
      (setf tuatara.packages::*loaded-packages* (remove "pkgv" tuatara.packages::*loaded-packages* :test #'equal))
      (let ((asked nil))
        (auto-save-session
         (list (list :until (lambda () (declare-test-package "pkgv" where)))
               (list :until (lambda ()
                              (setf asked (package-question-shown))
                              (or asked (and (trust-version-loaded) (packages-settled-p)))))
               "n"))
        (true asked)))))

(define-test (package-trust signer-not-remembered-of-a-version-that-fails)
  ;; a version that does not load leaves the source trusted as before it: not at all, or for its unsigned versions,
  ;; the one before then loaded; but not when another package of the source was let load by that signer
  (let ((tuatara-user:*package-ask-before-loading* nil) (broken (format nil "(error \"broken\")~%")))
    (with-trust-repository (dir where)
      (trust-version dir "one" :signer (trust-ssh-key dir "alice") :body broken)
      (auto-save-session (list (list :until (lambda () (declare-test-package "pkgv" where)))
                               (list :until (lambda ()
                                              (and (assoc "pkgv" tuatara.packages::*package-failures* :test #'string=)
                                                   (packages-settled-p))))))
      (is equal nil (trusted-signer where)))
    ;; dropped while it loads, the trust before it does not come back
    (dolist (dropped '(nil t))
      (with-trust-repository (dir where)
        (let ((one (trust-version dir "one")))
          (auto-save-session (list (list :until (lambda () (declare-test-package "pkgv" where)))
                                   (list :until (lambda () (and (trust-version-loaded) (packages-settled-p))))))
          (with-compiling-held (release)
            (auto-save-session
             (list (list :until (lambda ()
                                  (trust-version dir "two" :signer (trust-ssh-key dir "alice") :body broken)
                                  (tuatara.packages::update-packages '("pkgv"))
                                  t))
                   (list :until (lambda () (package-loading-p "pkgv")))
                   (list :until (lambda ()
                                  (when dropped
                                    (tuatara.defaults::state-list-drop tuatara.packages::*package-trust*
                                                                       (list where)))
                                  (release)))
                   (list :until (lambda () (and (said-in-session "failed part of the way") (packages-settled-p)))))
             :width 300))
          (setf tuatara.packages::*packages-mixed* '())
          (is equal (if dropped nil "unsigned") (trusted-signer where))
          (is equal one (second (tuatara.packages::package-state "pkgv" where "latest"))))))
    (with-trust-repository (dir where)
      (multiple-value-bind (alice alice-print) (trust-ssh-key dir "alice")
        (second-trust-package dir)
        (trust-version dir "one" :signer alice :body broken)
        (unwind-protect
             (with-compiling-held (release)
               (auto-save-session
                (list (list :until (lambda () (declare-test-package "pkgv" where)))
                      (list :until (lambda () (package-loading-p "pkgv")))
                      (list :until (lambda () (declare-test-package "pkgw" where)))
                      (list :until (lambda () (package-loading-p "pkgw")))
                      (list :until #'release)
                      (list :until (lambda ()
                                     (and (assoc "pkgv" tuatara.packages::*package-failures* :test #'string=)
                                          (boundp 'tuatara-user::*package-trust-other*)
                                          (packages-settled-p))))))
               (is equal alice-print (trusted-signer where)))
          (makunbound 'tuatara-user::*package-trust-other*))))))

(defun package-failed-p (name)
  "True when the package NAME failed to load, as the package manager has it."
  (and (assoc name tuatara.packages::*package-failures* :test #'string=) t))

(define-test (package-trust signer-of-a-running-package-stays)
  ;; pkgv still loads, pkgw by the same signer is loaded and its own update left unanswered; pkgv failing then takes
  ;; nothing away: a version of pkgw by another signer is refused
  (with-trust-repository (dir where)
    (multiple-value-bind (alice alice-print) (trust-ssh-key dir "alice")
      (let ((tuatara-user:*package-ask-before-loading* t))
        (second-trust-package dir)
        (trust-version dir "one" :signer alice :body (format nil "(error \"broken\")~%"))
        (unwind-protect
             (with-compiling-held (release)
               (auto-save-session
                (list (list :until (lambda () (declare-test-package "pkgv" where)))
                      (list :until #'package-question-shown)
                      "y"
                      (list :until (lambda () (package-loading-p "pkgv")))
                      (list :until (lambda () (declare-test-package "pkgw" where)))
                      (list :until #'package-question-shown)
                      "y"
                      (list :until (lambda () (package-loading-p "pkgw")))
                      (list :until (lambda () (release "pkgw")))
                      (list :until (lambda () (and (boundp 'tuatara-user::*package-trust-other*)
                                                   (not (package-loading-p "pkgw")))))
                      (list :until (lambda ()
                                     (trust-version dir "two" :signer alice)
                                     (tuatara.packages::update-packages '("pkgw"))
                                     t))
                      (list :until #'package-question-shown)
                      "C-g"
                      (list :until (lambda () (release "pkgv")))
                      (list :until (lambda () (and (package-failed-p "pkgv") (packages-settled-p))))
                      (list :until (lambda ()
                                     (trust-version dir "three" :signer (trust-ssh-key dir "bob"))
                                     (tuatara.packages::update-packages '("pkgw"))
                                     t))
                      (list :until (lambda () (or (package-question-shown) (said-in-session "is refused")))))
                :width 300)
               (true (said-in-session "is refused"))
               (is equal alice-print (trusted-signer where)))
          (makunbound 'tuatara-user::*package-trust-other*))))))

(define-test (package-trust kept-version-starting-while-another-loads)
  ;; pkgv was let load, its signer not remembered, as when Tuatara ended meanwhile; it starts while pkgw by the same
  ;; signer loads, unasked, and pkgw fails: the signer of pkgv, which runs, is remembered all the same
  (with-trust-repository (dir where)
    (multiple-value-bind (alice alice-print) (trust-ssh-key dir "alice")
      (second-trust-package dir (format nil "(error \"broken\")~%"))
      (trust-version dir "one" :signer alice)
      (let ((tuatara-user:*package-ask-before-loading* nil))
        (auto-save-session (list (list :until (lambda () (declare-test-package "pkgv" where)))
                                 (list :until (lambda () (and (trust-version-loaded) (packages-settled-p)))))))
      (tuatara.defaults::state-list-drop tuatara.packages::*package-trust* (list where))
      (setf tuatara.packages::*loaded-packages* (remove "pkgv" tuatara.packages::*loaded-packages* :test #'equal))
      (makunbound 'tuatara-user::*package-trust-version*)
      (let ((tuatara-user:*package-ask-before-loading* t) (asked nil))
        (with-compiling-held (release)
          (auto-save-session
           (list (list :until (lambda () (declare-test-package "pkgw" where)))
                 (list :until #'package-question-shown)
                 "y"
                 (list :until (lambda () (package-loading-p "pkgw")))
                 (list :until (lambda () (release "pkgv")))
                 (list :until (lambda () (tuatara-user:load-package "pkgv" :source where :version "latest") t))
                 (list :until (lambda ()
                                (when (package-question-shown) (setf asked t))
                                (or asked (and (trust-version-loaded) (not (package-loading-p "pkgv"))))))
                 (list :until (lambda () (release "pkgw")))
                 (list :until (lambda () (and (package-failed-p "pkgw") (packages-settled-p)))))
           :width 300))
        (false asked)
        (is equal "one" (trust-version-loaded))
        (is equal alice-print (trusted-signer where))))))

(define-test (package-trust nothing-remembered-of-packages-that-fail)
  (let ((tuatara-user:*package-ask-before-loading* nil) (broken (format nil "(error \"broken\")~%")))
    ;; two of a source fail one after the other: a version mended by another signer is a first one still
    (with-trust-repository (dir where)
      (second-trust-package dir broken)
      (trust-version dir "one" :signer (trust-ssh-key dir "alice") :body broken)
      (auto-save-session
       (loop for name in '("pkgv" "pkgw")
             collect (let ((name name)) (list :until (lambda () (declare-test-package name where))))
             collect (let ((name name))
                       (list :until (lambda () (and (package-failed-p name) (packages-settled-p)))))))
      (is equal nil (trusted-signer where))
      (multiple-value-bind (bob bob-print) (trust-ssh-key dir "bob")
        (trust-version dir "two" :signer bob)
        (auto-save-session
         (list (list :until (lambda () (tuatara.packages::update-packages '("pkgv")) t))
               (list :until (lambda () (and (or (trust-version-loaded) (package-failed-p "pkgv"))
                                            (packages-settled-p))))))
        (is equal "two" (trust-version-loaded))
        (is equal bob-print (trusted-signer where))))
    ;; unsigned versions, then pkgw signed; package-trust-again while it loads, pkgv signed too, and both fail: the
    ;; trust in unsigned versions, dropped, does not come back
    (with-trust-repository (dir where)
      (trust-version dir "one")
      (auto-save-session (list (list :until (lambda () (declare-test-package "pkgv" where)))
                               (list :until (lambda () (and (trust-version-loaded) (packages-settled-p))))))
      (is equal "unsigned" (trusted-signer where))
      (second-trust-package dir broken)
      (trust-version dir "two" :signer (trust-ssh-key dir "alice") :body broken)
      (with-compiling-held (release)
        (auto-save-session
         (list (list :until (lambda () (declare-test-package "pkgw" where)))
               (list :until (lambda () (package-loading-p "pkgw")))
               "M-x p a c k a g e - t r u s t - a g a i n RET" "p k g v RET"
               (list :until (lambda () (package-loading-p "pkgv")))
               (list :until (lambda () (release "pkgv")))
               (list :until (lambda () (and (package-failed-p "pkgv") (not (package-loading-p "pkgv")))))
               (list :until (lambda () (release "pkgw")))
               (list :until (lambda () (and (package-failed-p "pkgw") (packages-settled-p)))))
         :width 300))
      (setf tuatara.packages::*packages-mixed* '())
      (is equal nil (trusted-signer where)))))

(defun questions-asked (start answers version)
  "Call START in a session, answer y to ANSWERS questions about packages and keys, and
wait until VERSION of pkgv and any of pkgw are loaded: how many were asked, those
about the import of a key and those about loading a package."
  (let ((imports 0) (loads 0))
    (sb-int:encapsulate 'tuatara.packages::carried-key-question-details 'counted
                        (lambda (function) (incf imports) (funcall function)))
    (sb-int:encapsulate 'tuatara.packages::read-key-choice 'counted
                        (lambda (function prompt &rest more)
                          (when (search "Compile and load" prompt) (incf loads))
                          (apply function prompt more)))
    (unwind-protect
         (auto-save-session
          (append (list (list :until (lambda () (funcall start) t)))
                  (loop repeat answers
                        collect (list :until (lambda () (or (import-question-shown) (package-question-shown))))
                        collect "y")
                  (list (list :until (lambda ()
                                       (and (equal version (trust-version-loaded))
                                            (boundp 'tuatara-user::*package-trust-other*)
                                            (packages-settled-p))))))
          :width 240)
      (sb-int:unencapsulate 'tuatara.packages::carried-key-question-details 'counted)
      (sb-int:unencapsulate 'tuatara.packages::read-key-choice 'counted))
    (list imports loads)))

(define-test (package-trust questions-of-an-ordinary-install)
  ;; two packages of Tuatara's own: one question for the key when it is missing and one for each package, one for each
  ;; at an update, and none at the next start
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (dolist (held '(nil t))
        (with-tuatara-editor-repository (dir '("pkgv" "pkgw") address)
          (with-carried-key (dir print home)
            (let ((*trust-gnupg-home* home) (tuatara-user:*package-ask-before-loading* t))
              (flet ((declared ()
                       (dolist (name '("pkgv" "pkgw")) (declare-test-package name (address name)))))
                (when held (give-key home print))
                (second-trust-package dir)
                (trust-version dir "one" :gpg print)
                (unwind-protect
                     (progn
                       (is equal (if held '(0 2) '(1 2)) (questions-asked #'declared (if held 2 3) "one"))
                       (trust-version dir "two" :gpg print)
                       (is equal '(0 2)
                           (questions-asked (lambda () (tuatara.packages::update-packages '("pkgv" "pkgw"))) 2 "two"))
                       (makunbound 'tuatara-user::*package-trust-version*)
                       (makunbound 'tuatara-user::*package-trust-other*)
                       (setf tuatara.packages::*loaded-packages*
                             (set-difference tuatara.packages::*loaded-packages* '("pkgv" "pkgw") :test #'equal))
                       (is equal '(0 0) (questions-asked #'declared 0 "two")))
                  (makunbound 'tuatara-user::*package-trust-other*)))))))))

(define-test (package-trust import-names-the-machine-for-a-far-client)
  ;; the keyring written is the one of the machine the editor runs on: a client on another is told which that is
  (let ((machine (format nil " on ~a, and fetches" (machine-instance))))
    (false (search machine (details-text (tuatara.packages::carried-key-question-details))))
    (sb-int:encapsulate 'tuatara.command:current-client 'far (constantly t))
    (sb-int:encapsulate 'tuatara.command:client-far-p 'far (constantly t))
    (unwind-protect (true (search machine (details-text (tuatara.packages::carried-key-question-details))))
      (sb-int:unencapsulate 'tuatara.command:client-far-p 'far)
      (sb-int:unencapsulate 'tuatara.command:current-client 'far))))

(define-test (package-trust trust-again-looks-in-the-keyring-anew)
  ;; the key imported some other way since: trusting anew fetches the package, and its source is remembered still
  (if (null (tuatara.defaults::gpg-path))
      (skip "gpg is not installed here" (true nil))
      (with-trust-repository (dir where)
        (with-gpg-home (mine)
          (multiple-value-bind (home print) (other-gnupg-key dir)
            (unwind-protect
                 (let ((*trust-gnupg-home* home) (tuatara-user:*package-ask-before-loading* nil))
                   (trust-version dir "one" :gpg print)
                   (auto-save-session (list (list :until (lambda () (declare-test-package "pkgv" where)))
                                            (list :until (lambda () (lacking-key-p "pkgv")))))
                   (true (give-key home print))
                   (let ((said (messages-of
                                (lambda ()
                                  (auto-save-session
                                   (list "M-x p a c k a g e - t r u s t - a g a i n RET" "p k g v RET"
                                         (list :until (lambda ()
                                                        (or (trust-version-loaded)
                                                            (said-in-session "anew does not help")))))
                                   :width 240)))))
                     (false (search "is trusted anew" said))
                     (true (search "who signs its source is remembered as before" said) "~a" said)
                     (is equal "one" (trust-version-loaded))))
              (stop-gnupg home)))))))

(define-test (package-trust import-not-answered-by-keys-typed-ahead)
  ;; y typed before the question is seen does not answer it, and C-g is a no
  (with-refused-package (dir where print home)
    (let ((frontend nil) (waits nil) (imported nil))
      (sb-int:encapsulate 'tuatara.packages::carried-key-question-details 'typed
                          (lambda (function)
                            (queue-test-keys frontend (list "y"))
                            ;; a key queued is typed ahead, a step of the session is not
                            (setf (tuatara.frontend.fake:fake-pending frontend)
                                  (lambda (f) (find-if-not #'functionp (tuatara.frontend.fake::fake-events f))))
                            (funcall function)))
      (sb-int:encapsulate 'tuatara.command:discard-typed-ahead 'done
                          (lambda (function editor)
                            (funcall function editor)
                            (when (import-question-shown) (setf waits t))))
      (sb-int:encapsulate 'tuatara.packages::start-carried-key-import 'seen
                          (lambda (function) (declare (ignore function)) (setf imported t)))
      (unwind-protect
           (let ((said (messages-of
                        (lambda ()
                          (auto-save-session
                           (list (list :until (lambda ()
                                                (setf frontend (tuatara.command:editor-frontend
                                                                tuatara.command:*editor*))
                                                (declare-test-package "pkgv" where)))
                                 (list :until (lambda () (or waits imported)))
                                 "C-g"
                                 (list :until (lambda ()
                                                (or imported (said-in-session "packages is not imported"))))))))))
             (true waits)
             (false imported)
             (true (search "3. Import it" said) "~a" said))
        (sb-int:unencapsulate 'tuatara.packages::start-carried-key-import 'seen)
        (sb-int:unencapsulate 'tuatara.command:discard-typed-ahead 'done)
        (sb-int:unencapsulate 'tuatara.packages::carried-key-question-details 'typed)))))

(define-test (package-trust package-fetched-during-the-import-fetched-again)
  ;; one whose fetch began before the key was there, and is not refused yet, is among those fetched again
  (with-refused-package (dir where print home)
    (let ((names nil))
      (sb-int:encapsulate 'tuatara.packages::import-carried-key 'none
                          (lambda (function cancel) (declare (ignore function cancel)) (values nil nil t nil)))
      (sb-int:encapsulate 'tuatara.packages::update-packages 'seen
                          (lambda (function given) (declare (ignore function)) (setf names given)))
      (unwind-protect
           (auto-save-session
            (list (list :until (lambda () (declare-test-package "pkgv" where)))
                  (list :until #'import-question-shown)
                  (list :until (lambda ()
                                 (dolist (package '(("pkgw" "https://github.com/Tuatara-Editor/pkgw")
                                                    ("pkgx" "https://example.org/pkgx"))
                                                  t)
                                   (setf tuatara.packages::*declared-packages*
                                         (append tuatara.packages::*declared-packages*
                                                 (list (list* (first package) (second package) '("latest" nil)))))
                                   (push (first package) tuatara.packages::*fetching-packages*))))
                  "y"
                  (list :until (lambda () names))))
        (setf tuatara.packages::*fetching-packages* '())
        (sb-int:unencapsulate 'tuatara.packages::update-packages 'seen)
        (sb-int:unencapsulate 'tuatara.packages::import-carried-key 'none))
      (is equal '("pkgv" "pkgw") names))))

(define-test (package-trust refused-while-fetched-again-not-advised)
  ;; one refused for want of the key while its next fetch waits: neither offered an import nor told what to do
  (let ((where "https://github.com/Tuatara-Editor/pkgv") (offered nil))
    (sb-int:encapsulate 'tuatara.packages::offer-carried-key 'seen
                        (lambda (function) (declare (ignore function)) (setf offered t)))
    (unwind-protect
         (let ((said (messages-of
                      (lambda ()
                        (auto-save-session
                         (list (list :until (lambda ()
                                              (let ((tuatara.packages::*package-fetches-waiting*
                                                      (list (cons "pkgv" (constantly nil)))))
                                                (tuatara.packages::tell-missing-key
                                                 "pkgv" where tuatara.packages::*tuatara-editor-key-fingerprint*
                                                 "why in full"))
                                              t))))))))
           (true (search "why in full" said))
           (false (search "The package pkgv is refused" said) "~a" said)
           (false offered))
      (setf tuatara.packages::*packages-lacking-key* '())
      (sb-int:unencapsulate 'tuatara.packages::offer-carried-key 'seen))))

(define-test (package-trust git-checking-with-another-gpg-said)
  ;; git's gpg.program looks in another keyring: once the key is in yours that is said, and it is not offered again
  (with-refused-package (dir where print home)
    (let ((elsewhere (namestring (ensure-directories-exist (merge-pathnames "elsewhere/" dir)))) (questions 0))
      (sb-posix:chmod elsewhere #o700)
      (with-open-file (config (sb-posix:getenv "GIT_CONFIG_GLOBAL") :direction :output :if-exists :append)
        (format config "~%[gpg]~%  program = ~a~%"
                (gpg-script dir (format nil "exec gpg --homedir '~a' \"$@\"" elsewhere))))
      (sb-int:encapsulate 'tuatara.packages::carried-key-question-details 'counted
                          (lambda (function) (incf questions) (funcall function)))
      (unwind-protect
           (auto-save-session (list (list :until (lambda () (declare-test-package "pkgv" where)))
                                    (list :until #'import-question-shown)
                                    "y"
                                    (list :until (lambda ()
                                                   (or (import-question-shown)
                                                       (said-in-session "but git does not find it"))))))
        (sb-int:unencapsulate 'tuatara.packages::carried-key-question-details 'counted)
        (stop-gnupg elsewhere))
      (is = 1 questions)
      (true (gpg-held-p print))
      (false (trust-version-loaded)))))

(define-test (package-trust import-stopped-says-what-is-known)
  ;; stopped with gpg at work: that the keyring may hold the key, never that it is not imported; stopped once gpg has
  ;; said that the key is in: as done, the package fetched again
  (dolist (taken '(nil t))
    (with-refused-package (dir where print home)
      (let ((gpg tuatara-user:*gpg-program*) (real (tuatara.defaults::gpg-path)))
        (flet ((import-job ()
                 (find-if (lambda (job)
                            (and (typep job 'tuatara.defaults::gpg-job)
                                 (search "importing" (tuatara.defaults::gpg-job-words job))))
                          tuatara.runtime:*jobs*)))
          (unwind-protect
               (let ((said (messages-of
                            (lambda ()
                              (setf tuatara-user:*gpg-program*
                                    (gpg-script dir "case \"$*\" in"
                                                (format nil "*--import*) ~:[~;'~a' \"$@\";~] exec sleep 60;;"
                                                        taken real)
                                                (format nil "*) exec '~a' \"$@\";;" real) "esac"))
                              (auto-save-session
                               (list (list :until (lambda () (declare-test-package "pkgv" where)))
                                     (list :until #'import-question-shown)
                                     "y"
                                     (list :until (lambda () (and (import-job) (or (not taken) (gpg-held-p print)))))
                                     (list :until (lambda () (tuatara.runtime:job-stop (import-job)) t))
                                     (list :until (if taken
                                                      #'trust-version-loaded
                                                      (lambda () (said-in-session "Stopped:"))))
                                     (list :until #'gpg-settled-p)))))))
                 (unless taken
                   (true (search "your keyring may hold the key; M-x package-update" said) "~a" said))
                 (false (search "is not imported" said) "~a" said))
            (setf tuatara-user:*gpg-program* gpg)))))))

(define-test (package-trust key-not-looked-at-says-why)
  ;; gpg that cannot be run: the last message says why, and the steps have a way without Tuatara
  (with-refused-package (dir where print home)
    (with-environment-variable ("GNUPGHOME" (namestring (merge-pathnames "nowhere/" dir)))
      (let ((said (messages-of
                   (lambda ()
                     (auto-save-session (list (list :until (lambda () (declare-test-package "pkgv" where)))
                                              (list :until (lambda ()
                                                             (said-in-session "packages is not imported")))))))))
        (true (cl-ppcre:scan "packages is not imported: [^;]*nowhere" said) "~a" said)
        (true (search "gpg --import ~/yardquit.asc" said))))))

(define-test (package-trust package-update-asks-where-it-was-given)
  ;; package-update given in a file opened safely may ask there; one opened safely after it was given has nothing asked
  (with-refused-package (dir where print home)
    (flet ((asked (&rest steps)
             (let ((asked nil))
               (auto-save-session
                (append (list (list :until (lambda ()
                                             (setf (tuatara.io:safe-visit-p (tuatara.command:current-buffer)) t))))
                        steps
                        (list (list :until (lambda ()
                                             (when (import-question-shown) (setf asked t))
                                             (or asked (said-in-session "packages is not imported"))))
                              "n"
                              (list :until #'gpg-settled-p)))
                :width 200)
               asked)))
      (false (asked (list :until (lambda () (declare-test-package "pkgv" where)))))
      (true (asked "M-x p a c k a g e - u p d a t e RET"))
      (false (asked (list :until (lambda ()
                                   (setf tuatara.packages::*carried-key-offer* "another buffer")
                                   (tuatara.packages::update-packages '("pkgv"))
                                   t)))))))
