;;;; test/self-check.lisp --- M-x self-check: what each language and mode has here.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test self-check
  :description "M-x self-check shows *Self-check*: where the init file and grammars are, each language's
grammar and rules checked (a missing grammar or rules that do not compile said, and why), each major
mode's language, comments, tabs and files; the rules are compiled in the background when that takes
a moment.")

(defun self-check-text ()
  "The text of *Self-check*, or NIL when there is none."
  (let ((b (tuatara.buffer:find-buffer "*Self-check*")))
    (and b (tuatara.buffer:buffer-string b))))

(defun self-check-line (text start)
  "The line of TEXT that begins with START, or NIL."
  (find-if (lambda (line) (uiop:string-prefix-p start line))
           (uiop:split-string text :separator '(#\Newline))))

(define-test (self-check languages-and-modes)
  (with-self-check-waited
    (multiple-value-bind (f editor) (run-keys "M-x s e l f - c h e c k RET" :width 120 :height 50)
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "Tuatara self-check"))
      (let ((text (self-check-text)))
        (true (search "Init file" text))
        ;; the sandbox, found and working in the container the tests run in
        (true (search "bubblewrap" (self-check-line text "Sandbox")))
        (true (search "no network" (self-check-line text "Sandbox")))
        (true (search "(seccomp)" (self-check-line text "Sandbox")))
        ;; and what decodes PDFs: poppler, installed in the container the tests run in
        (true (search "PDF text by pdftotext and pdfinfo (poppler)" (self-check-line text "Decoders")))
        (true (search "the program that runs them and" text))
        ;; every language's grammar found and its rules working
        (dolist (language '("bash" "c" "containerfile" "lisp" "rust"))
          (let ((line (self-check-line text (format nil "~a " language))))
            (true line)
            (false (search "✘" line))
            (true (search "✓ rich" line))))
        ;; Lisp indents by its own rules, and has definitions by brackets
        (let ((line (self-check-line text "lisp ")))
          (true (search "Lisp" line :start2 5))
          (true (search "brackets" line)))
        (true (search "✓" (self-check-line text "rust ") :start2 20))
        ;; the modes, their language, comments, tabs and files
        (let ((line (self-check-line text "rust-mode ")))
          (true (search "rust" line :start2 9))
          (true (search "//" line))
          (true (search "4 spaces" line))
          (true (search ".rs" line))
          (true (search "#!rust-script" line)))
        (true (search "4 tabs" (self-check-line text "tsv-mode ")))
        (true (search ";;" (self-check-line text "lisp-mode ")))
        (true (search "The editor's own buffers:" text))
        (true (search "help-mode" text))
        (true (search "None found." text))))))

(define-test (self-check problems-said)
  (unwind-protect
       (progn
         (tuatara.defaults::register-language 'self-check-broken "Rules that do not compile." "rust" '()
                                              :definitions "(no_such_node) @definition")
         (tuatara.defaults::register-language 'self-check-missing "A grammar that is not there." "no-such-grammar" '())
         (let* ((check (tuatara.defaults::start-self-check)))
           (sb-thread:join-thread (tuatara.runtime:job-thread check))
           (tuatara.runtime:forget-job check)
           (let ((text (tuatara.defaults::self-check-report check)))
             ;; the broken rules: ✘ in their column, and why among the problems
             (let ((line (self-check-line text "self-check-broken ")))
               (true (search "✘" line))
               (true (search "✓" line)))
             (true (search "self-check-broken: its defuns rules do not compile:" text))
             ;; no grammar: ✘ for it, its rules not checked
             (let ((line (self-check-line text "self-check-missing ")))
               (true (search "✘" line)))
             (true (search "self-check-missing (no-such-grammar.so)" text))
             (is = 1 (count-matches "No grammar in " text))
             (false (search "None found." text)))))
    (setf tuatara.defaults::*languages*
          (remove-if (lambda (l) (member (tuatara.defaults::language-name l) '(self-check-broken self-check-missing)))
                     tuatara.defaults::*languages*))))

(define-test (self-check checked-in-the-background)
  ;; not ready at once: said so, and shown by the tick when it is
  (let ((tuatara.defaults::*self-check-wait* 0))
    (let ((scratch (tuatara.buffer:find-buffer "*Self-check*")))
      (when scratch (tuatara.buffer:kill-buffer scratch)))
    (multiple-value-bind (f editor)
        (labels ((settle ()
                   ;; waits, the editor taking jobs in between, until the check is taken in
                   (when (some #'tuatara.defaults::self-check-p tuatara.runtime:*jobs*)
                     (sleep 0.02)
                     (tuatara.frontend.fake:fake-queue-event (tuatara.command::editor-frontend tuatara.command::*editor*) #'settle))))
          (with-jobs-held-past-their-wait (tuatara.defaults::self-check)
            (run-keys (list "M-x s e l f - c h e c k RET" #'settle) :width 120 :height 40)))
      (declare (ignore editor))
      (true (tuatara.frontend.fake:fake-frame-showing f "Checking the languages' rules in the background"))
      (true (tuatara.frontend.fake:fake-frame-showing f "the report comes when it is ready"))
      (false (tuatara.defaults::self-check-running))
      (true (search "Tuatara self-check" (self-check-text))))))

(define-test (self-check check-stops-between-languages)
  ;; a check asked to stop ends at the next language, without compiling its rules or finding its grammar
  (let* ((job (tuatara.defaults::make-self-check '()))
         (tuatara.runtime::*job* job)
         (language (first tuatara.defaults::*languages*)))
    (setf (car (tuatara.runtime:job-cancel job)) t)
    (is eq :stopped (handler-case (progn (tuatara.defaults::check-language-rules language nil) :ended)
                      (tuatara.runtime:job-stopped () :stopped)))
    (is eq :stopped (handler-case (progn (tuatara.defaults::self-check-grammar
                                          (tuatara.defaults::language-grammar language))
                                         :ended)
                      (tuatara.runtime:job-stopped () :stopped)))))

(define-test (self-check report-keeps-its-columns)
  ;; its tables are laid out in columns, so its lines never wrap, soft wrapping on or off
  (unwind-protect
       (progn
         (sb-int:encapsulate 'tuatara.defaults::self-check-pieces 'plain
                             (lambda (function check) (declare (ignore function check)) (list "x")))
         (let ((editor (nth-value 1 (run-keys (list (lambda () (tuatara.defaults::show-self-check-report nil)))))))
           (declare (ignorable editor))
           (let ((report (tuatara.buffer:find-buffer "*Self-check*")))
             (true report)
             (true (typep (tuatara.modes:buffer-major-mode report) 'tuatara.defaults::self-check-mode))
             (false (tuatara.modes:mode-wraps-p (tuatara.modes:buffer-major-mode report))))))
    (sb-int:unencapsulate 'tuatara.defaults::self-check-pieces 'plain)
    (let ((report (tuatara.buffer:find-buffer "*Self-check*"))) (when report (tuatara.buffer:kill-buffer report)))))

(define-test (self-check report-keys)
  (with-self-check-waited
    ;; q in the report closes its window; r checks again
    (multiple-value-bind (f editor) (run-keys "M-x s e l f - c h e c k RET C-x o r q" :width 120 :height 40)
      (is string= "*scratch*" (current-name editor))
      (is = 1 (length (tuatara.command:editor-windows editor)))
      (false (loop for row from 0 below (length (tuatara.frontend.fake:fake-screen f))
                   thereis (search "Tuatara self-check" (tuatara.frontend.fake:fake-screen-line f row))))
      (true (self-check-text)))))

(define-test (self-check facts-from-elsewhere)
  (multiple-value-bind (extensions names interpreters patterns)
      (tuatara.modes:mode-file-rules 'tuatara.defaults::rust-mode)
    (is equal '("rs") extensions)
    (is equal '() names)
    (is equal '("cargo" "rust-script") interpreters)
    (is equal '() patterns))
  (let ((facts (tuatara.frontend:frontend-self-check (tuatara.frontend.tui:make-tui-frontend))))
    (true (assoc "Display" facts :test #'string=))
    (true (assoc "Clipboard" facts :test #'string=)))
  (is equal '() (tuatara.frontend:frontend-self-check (tuatara.frontend.fake:make-fake-frontend))))

(define-test (self-check desktop-style-in-the-report)
  ;; what the frontend says of the desktop's style, and whether the theme follows it
  (with-self-check-waited
    (with-theme-restored
      (themed-session :style :light :words "the desktop is light" :keys "M-x s e l f - c h e c k RET")
      ;; the line is broken at the window's edge
      (let ((words (format nil "~{~a~^ ~}" (remove "" (uiop:split-string (self-check-text) :separator '(#\Space #\Newline))
                                                   :test #'string=))))
        (true (search "Style the desktop is light; the theme follows it" words) "~s" words)))))

(define-test (self-check appimage-said)
  ;; which libraries the AppImage brings, and the system's glibc
  (true (search "Ubuntu 26.04's libraries" (tuatara.defaults::appimage-words '(2 43))))
  (true (search "glibc is 2.43" (tuatara.defaults::appimage-words '(2 43))))
  (is = 2 (first (tuatara.defaults::glibc-version))))

(define-test (self-check latex-shut-in-said)
  ;; self-check says whether LaTeX runs shut in by the sandbox, where an engine is found
  (when (tuatara.export::latex-engines-found)
    (if (eq :ready (tuatara.io:sandbox-status))
        (true (search "shut in by the sandbox" (tuatara.export:latex-export-words)))
        (true (or (search "unconfined" (tuatara.export:latex-export-words))
                  (search "held by Landlock" (tuatara.export:latex-export-words)))))
    ;; no sandbox program: held by Landlock where it can be, else unconfined, and said so
    (unwind-protect
         (let ((tuatara-user:*sandbox* nil))
           (tuatara.io:sandbox-status :again t)
           (call-with-landlock-as
            nil (lambda () (true (search "unconfined" (tuatara.export:latex-export-words)))))
           (call-with-landlock-as
            t (lambda () (true (search "held by Landlock" (tuatara.export:latex-export-words))))))
      (tuatara.io:sandbox-status :again t))))

(define-test (self-check drawing-recommended)
  ;; the window's way of drawing to use, from what each way measured: GL, the
  ;; standard, unless another shows clearly more of the keys held, or as many sooner
  (flet ((figures (frames median) (list :renderer "r" :keys 180 :frames frames :median median :slowest (* 2 median))))
    (is eq :gl
        (tuatara.defaults::drawing-choice (list (cons :gl (figures 180 15.0)) (cons :vulkan (figures 178 14.0)))))
    (is eq :gl
        (tuatara.defaults::drawing-choice (list (cons :gl (figures 180 15.0)) (cons :vulkan (figures 180 14.0)))))
    (is eq :vulkan
        (tuatara.defaults::drawing-choice (list (cons :gl (figures 150 23.0)) (cons :vulkan (figures 180 25.0)))))
    (is eq :vulkan
        (tuatara.defaults::drawing-choice (list (cons :gl (figures 180 15.0)) (cons :vulkan (figures 180 12.0)))))
    ;; a millisecond sooner as a rule but slower at the slowest of twenty: alike, the standard kept
    (flet ((with (frames median slowest) (list :renderer "r" :keys 180 :frames frames :median median :slowest slowest)))
      (is eq :gl
        (tuatara.defaults::drawing-choice (list (cons :gl (with 179 6.0 7.0)) (cons :vulkan (with 180 5.0 9.0)))))
      (is eq :gl
        (tuatara.defaults::drawing-choice (list (cons :gl (with 180 3.0 4.0)) (cons :vulkan (with 180 2.5 3.0))))))
    ;; one not measured: the other; none: the standard
    (is eq :vulkan (tuatara.defaults::drawing-choice (list (cons :gl nil) (cons :vulkan (figures 120 30.0)))))
    (is eq :gl (tuatara.defaults::drawing-choice (list (cons :gl nil) (cons :vulkan nil))))
    ;; the report: each way's figures, then which to use, and how when it is not the one in use
    (let ((words (tuatara.defaults::drawing-words (list (cons :gl (figures 150 23.0))
                                                        (cons :vulkan (figures 180 25.0))) :gl)))
      (is = 3 (length words))
      (true (search "GL: 23.0 ms" (first words)))
      (true (search "150 frames for 180 keys" (first words)))
      (true (search "(setf *gui-renderer* :vulkan)" (third words))))
    (true (search "the one in use"
            (third (tuatara.defaults::drawing-words (list (cons :gl (figures 180 15.0)) (cons :vulkan nil)) :gl))))
    (false (tuatara.defaults::drawing-words '() :gl))))

(define-test (self-check far-window-not-measured)
  ;; a window of a client on another machine has none opened on its desktop to be measured, and the report says why
  (let ((asked 0) (text nil))
    (flet ((far-window ()
             (sb-int:encapsulate 'tuatara.command:current-client 'far (lambda (real &rest a) (declare (ignore real a)) :kea))
             (sb-int:encapsulate 'tuatara.command:client-far-p 'far (lambda (real client) (declare (ignore real client)) t))
             (unwind-protect
                  (let ((check (tuatara.defaults::start-self-check)))
                    (sb-thread:join-thread (tuatara.runtime:job-thread check))
                    (tuatara.runtime:forget-job check)
                    (setf text (tuatara.defaults::self-check-report check)))
               (sb-int:unencapsulate 'tuatara.command:current-client 'far)
               (sb-int:unencapsulate 'tuatara.command:client-far-p 'far))))
      (sb-int:encapsulate 'tuatara.frontend:frontend-renderers 'far
                          (lambda (real frontend) (declare (ignore real frontend)) (values '(:gl :vulkan) nil)))
      (sb-int:encapsulate 'tuatara.frontend:frontend-measure-drawing 'far
                          (lambda (real frontend renderer) (declare (ignore real frontend renderer)) (incf asked) nil))
      (unwind-protect (run-keys (list #'far-window))
        (sb-int:unencapsulate 'tuatara.frontend:frontend-renderers 'far)
        (sb-int:unencapsulate 'tuatara.frontend:frontend-measure-drawing 'far)))
    (is = 0 asked)
    (true (search "Not measured: the editor runs on another machine" (or text "")) "~a" text)
    (false (search "could not be measured" (or text "")))))

(define-test (self-check drawing-fallen-back)
  ;; a way GTK could not draw with, falling back to another, is said to have fallen back, its
  ;; figures never those of the way asked for, and never called the one in use
  (flet ((figures (renderer frames median &optional instead)
           (list* :renderer renderer :keys 180 :frames frames :median median :slowest (* 2 median)
                  (and instead (list :instead renderer)))))
    (let ((words (tuatara.defaults::drawing-words (list (cons :gl (figures "GskBroadwayRenderer" 180 10.5 t))
                                                        (cons :vulkan (figures "GskBroadwayRenderer" 180 9.1 t)))
                                                  :gl)))
      (true (search "GL: not to be had here, GTK drew with GskBroadwayRenderer instead" (first words)))
      (true (search "Vulkan: not to be had here" (second words)))
      (false (search "in use" (third words))))
    ;; one fell back, the other drew as asked: the other is chosen
    (is eq :vulkan (tuatara.defaults::drawing-choice (list (cons :gl (figures "GskCairoRenderer" 180 5.0 t))
                                                           (cons :vulkan (figures "GskVulkanRenderer" 150 20.0)))))
    ;; both as asked, under their own names
    (is eq :gl (tuatara.defaults::drawing-choice (list (cons :gl (figures "GskGLRenderer" 180 15.0))
                                                       (cons :vulkan (figures "GskVulkanRenderer" 178 14.0)))))))

(define-test (self-check outside-programs-agree)
  ;; the software from outside, one table: the distribution packages recommend and suggest
  ;; what it names, and M-x self-check says what to install from it, git among them, of the version
  ;; looking at a repository not trusted needs
  (let* ((lines (uiop:read-file-lines (merge-pathnames "tools/distro-packages.sh"
                                                       (asdf:system-source-directory :tuatara))))
         (version (format nil "~{~d~^.~}" tuatara.git::*git-reading-version*))
         (script (mapcar (lambda (line)
                           (cl-ppcre:regex-replace-all "\\s*(\\([<>=]+\\s*[0-9][0-9.:]*\\)|[<>=]+\\s*[0-9]+(?::[0-9][0-9.]*|[0-9.]*))" line ""))
                         lines))
         (programs tuatara.defaults::*outside-programs*))
    (dolist (constraint (list (format nil "git-core >= ~a" version) (format nil "git (>= 1:~a)" version)
                              (format nil "'git>=~a:" version)))
      (true (find-if (lambda (line) (search constraint line)) lines) "~a" constraint))
    ;; the rpm's, for Fedora and openSUSE, takes several lines, a package the two systems name apart as (A or B)
    (flet ((field (prefix commas)
             ;; the packages of the line beginning with PREFIX, with commas between them or not, and of the
             ;; lines after it that begin with a space, the field folded
             (let* ((start (member-if (lambda (line)
                                        (and (uiop:string-prefix-p prefix line)
                                             (eq commas (and (find #\, line) t))))
                                      script))
                    (line (and start
                               (format nil "~{~a~^ ~}"
                                       (cons (first start)
                                             (loop for more in (rest start)
                                                   while (uiop:string-prefix-p " " more)
                                                   collect more))))))
               (and line (sort (mapcar (lambda (word) (string-trim ", " word))
                                       (tuatara.text:split-words (subseq line (length prefix))))
                               #'string<))))
           (rpm-field (prefix pick)
             ;; the packages of every line of the spec beginning with PREFIX, of (A or B) the one PICK takes
             (let ((found '()))
               (dolist (line script)
                 (when (and (uiop:string-prefix-p prefix line) (not (find #\, line)))
                   (cl-ppcre:do-matches-as-strings (word "\\([^()]* or [^()]*\\)|[^ ]+" (subseq line (length prefix)))
                     (let ((names (tuatara.text:split-words (string-trim "()" word))))
                       (push (funcall pick (remove "or" names :test #'string=)) found)))))
               (sort found #'string<)))
           (table (system weight)
             (sort (loop for (nil . entry) in programs
                         when (or (null weight) (eq weight (getf entry :weight)))
                           append (copy-list (getf entry system)))
                   #'string<)))
      (flet ((first-name (names) (first names))
             (last-name (names) (first (last names))))
        (is equal (table :fedora :recommends) (rpm-field "Recommends: " #'first-name))
        (is equal (table :fedora :suggests) (rpm-field "Suggests: " #'first-name))
        (is equal (table :opensuse :recommends) (rpm-field "Recommends: " #'last-name))
        (is equal (table :opensuse :suggests) (rpm-field "Suggests: " #'last-name)))
      (is equal (table :debian :recommends) (field "Recommends: " t))
      (is equal (table :debian :suggests) (field "Suggests: " t))
      ;; Arch's optional packages, each with what it is for
      (is equal (sort (loop for (nil . entry) in programs
                            append (mapcar (lambda (package) (format nil "~a: ~a" package (getf entry :what)))
                                           (getf entry :arch)))
                      #'string<)
          (sort (loop for line in script
                      for start = (position #\' line)
                      for end = (and start (position #\' line :start (1+ start)))
                      when (and end (or (search "optdepends=(" line) (uiop:string-prefix-p "            '" line)))
                        collect (subseq line (1+ start) end))
                #'string<))))
  ;; Arch's ImageMagick reads most pictures only with their libraries beside it: each is named with it
  (dolist (entry tuatara.defaults::*image-format-libraries*)
    (true (member (third entry) (getf (tuatara.defaults::outside-program :pictures) :arch) :test #'string=)
          "~a for ~a" (third entry) (first entry)))
  (true (search "Arch: imagemagick libjpeg-turbo libtiff libwebp libheif librsvg libraw openjpeg2 libjxl"
                (tuatara.defaults::outside-program-install-words :pictures nil)))
  (is string= "install GnuPG (Fedora: gnupg2)" (tuatara.defaults::outside-program-install-words :gpg :fedora))
  (is string= "install GnuPG (openSUSE: gpg2)" (tuatara.defaults::outside-program-install-words :gpg :opensuse))
  (true (search "openSUSE: gpg2; Debian and Ubuntu: gnupg; Arch: gnupg"
                (tuatara.defaults::outside-program-install-words :gpg nil)))
  (let ((words (tuatara.defaults::git-self-check-words)))
    (true (or (search "by /" words) (search "install git" words)) "~a" words)))

(define-test (self-check system-package-family-told)
  ;; which packages a system takes, by what its /etc/os-release says, each as that system writes it
  (loop for (family . lines) in '((:fedora "ID=fedora")
                                  (:opensuse "ID=\"opensuse-tumbleweed\"" "ID_LIKE=\"opensuse suse\"")
                                  (:opensuse "ID=\"opensuse-leap\"" "ID_LIKE=\"suse opensuse\"")
                                  (:debian "ID=ubuntu" "ID_LIKE=debian")
                                  (:arch "ID=omarchy" "ID_LIKE=arch")
                                  (nil "ID=nixos"))
        do (is eq family (tuatara.defaults::system-package-family (format nil "~{~a~%~}" lines)) "~a" lines)))

(define-test (self-check archives-program-said)
  ;; bsdtar, which reads archives other than tar ones, named where it is found,
  ;; or what to install for it, on each system; an archive it would read is
  ;; refused in the same words
  (true (search "archives by /usr/bin/bsdtar, shut in" (tuatara.defaults::archive-self-check-words)))
  ;; 7-Zip named for the best of them, found or not; one older than 25.00 said worth updating
  (true (search "7-Zip" (tuatara.defaults::archive-self-check-words)))
  (let ((found (tuatara.defaults::seven-zip)))
    (when found
      (false (search "older than 25.00" (tuatara.defaults::archive-self-check-words)))
      (unwind-protect
           (progn (setf tuatara.defaults::**seven-zip** (list (first found) '(23 1) (third found)))
                  (true (search "7-Zip 23.01, shut in: older than 25.00, it lacks fixes"
                                (tuatara.defaults::archive-self-check-words))))
        (setf tuatara.defaults::**seven-zip** found))))
  (let ((tuatara.defaults::*seven-zip-names* '()))
    (true (search "7-Zip for the best of them, not found: encrypted 7z and rar, more zip methods: install 7-Zip ("
                  (tuatara.defaults::archive-self-check-words))))
  (is string= "install bsdtar (Fedora: bsdtar; openSUSE: bsdtar; Debian and Ubuntu: libarchive-tools; Arch: libarchive)"
      (tuatara.defaults::outside-program-install-words :archives nil))
  (let ((tuatara.io:*sandbox-path* "/nonexistent"))
    (true (search "archives by none: install bsdtar (" (tuatara.defaults::archive-self-check-words)))
    (with-test-directory (dir)
      (alexandria:write-byte-vector-into-file (tuatara.io:zip-octets '(("a.txt" . "alpha")))
                                              (merge-pathnames "a.zip" dir))
      (true (search "bsdtar is not installed: install bsdtar"
                    (handler-case (progn (tuatara.defaults::extract-archive (namestring (merge-pathnames "a.zip" dir))
                                                                            (namestring (merge-pathnames "out/" dir)))
                                         "")
                      (error (e) (princ-to-string e))))))))

(define-test (self-check grammar-asked-again)
  ;; a grammar that could not be had at first, the program loading grammars having ended (as when the
  ;; sandboxes were ended by something before), is asked for again, not said to be missing
  (let ((refused 0))
    (remhash "ada" tuatara.syntax::**grammars**)
    (sb-int:encapsulate 'tuatara.syntax:find-grammar 'ended-once
                        (lambda (function name)
                          (if (and (equal name "ada") (< refused 1))
                              (progn (incf refused) nil)
                              (funcall function name))))
    (unwind-protect
         (with-self-check-waited
           (run-keys "M-x s e l f - c h e c k RET" :width 120 :height 50)
           (is = 1 refused)
           (let ((line (self-check-line (self-check-text) "ada ")))
             (true line)
             (false (search "✘" line) "~a" line)))
      (sb-int:unencapsulate 'tuatara.syntax:find-grammar 'ended-once))))

(define-test (self-check programs-wanted)
  ;; Tuatara's programs and each package's, found or missing, the required and the suggested apart
  (let ((tuatara.packages:*package-needs* '())
        (rows nil))
    (let ((tuatara.packages::*loading-package-name* "demo"))
      (tuatara.packages:declare-package-needs
       '("sh" "running scripts" :required t)
       '("no-such-program-anywhere" "making pictures" :required t :install "install Pictures")
       '(("no-such-program-anywhere" "sh") "a choice" :install "install either")
       '("no-such-suggested" "a nicety" :install "install Nice")))
    (fail (tuatara.packages:declare-package-needs '("sh" "again")) 'tuatara.runtime:refusal)
    (let* ((sections (tuatara.defaults::self-check-programs))
           (core (cdr (assoc "Tuatara" sections :test #'string=)))
           (demo (cdr (assoc "Package demo" sections :test #'string=))))
      (is = 2 (length sections))
      (is equal '(:required :required :suggested :suggested) (mapcar #'third demo))
      (is equal '(nil ("no-such-program-anywhere") nil ("no-such-suggested")) (mapcar #'fourth demo))
      ;; remote work wants ssh and setpriv; archives 7zz and bsdtar
      (dolist (name '("OpenSSH and setpriv" "bsdtar" "7-Zip"))
        (true (find name core :key #'first :test #'string=) "~a" name))
      (setf rows demo))
    ;; the report names each, the missing with what to install
    (let ((tuatara.defaults::*self-check-pieces* '()))
      (tuatara.defaults::write-self-check-programs (list (cons "Package demo" rows)))
      (let ((text (tuatara.defaults::pieces-text (reverse tuatara.defaults::*self-check-pieces*))))
        (true (search "Required" text))
        (true (search "✓ sh: running scripts" text))
        (true (search "✘ no-such-program-anywhere: making pictures (not found: no-such-program-anywhere; install Pictures)" text)
              "~a" text)
        (true (search "no-such-program-anywhere or sh: a choice" text))
        (true (< (search "Required" text) (search "Suggested" text))))))
  ;; a package taken out leaves no needs behind
  (let ((tuatara.packages:*package-needs* (list (cons "gone" (list (list :programs "sh" :what "x"))))))
    (tuatara.packages::unload-package "gone")
    (false tuatara.packages:*package-needs*)))

(define-test (self-check setting-outside-its-values)
  ;; a setting holding a value it does not take, a list changed where it stands, is named among
  ;; the problems with its value and what it takes, and keeps its value
  (let ((tuatara-user:*gui-padding* (list 4 12)))
    (setf (second tuatara-user:*gui-padding*) "wide")
    (let ((problems (tuatara.defaults::self-check-problems (tuatara.defaults::make-self-check '()))))
      (true (find-if (lambda (problem) (search "*gui-padding* is (4 \"wide\"), but it takes" problem)) problems)
            "~s" problems))
    (is equal '(4 "wide") tuatara-user:*gui-padding*))
  (false (find-if (lambda (problem) (search "*gui-padding*" problem))
                  (tuatara.defaults::self-check-problems (tuatara.defaults::make-self-check '())))))

(define-test (self-check grammars-looked-for-on-the-check-thread)
  ;; the report is written without looking for the grammars' program and directories again on the editor's
  ;; thread, once for each language
  (let* ((check (tuatara.defaults::start-self-check))
         (here 0))
    (sb-thread:join-thread (tuatara.runtime:job-thread check))
    (tuatara.runtime:forget-job check)
    (let ((thread sb-thread:*current-thread*))
      (dolist (name '(tuatara.syntax:syntax-helper-program tuatara.syntax:grammar-directories))
        (sb-int:encapsulate name 'counted (lambda (function &rest arguments)
                                            (when (eq sb-thread:*current-thread* thread) (incf here))
                                            (apply function arguments)))))
    (unwind-protect (true (search "Problems" (tuatara.defaults::self-check-report check)))
      (dolist (name '(tuatara.syntax:syntax-helper-program tuatara.syntax:grammar-directories))
        (sb-int:unencapsulate name 'counted)))
    (is = 0 here)))

;; what decodes files is said by each part itself: the report keeps its order, a package's lines last
(define-test (self-check decoders-in-their-order)
  ;; set, not bound: the check's thread reads it
  (let ((packages tuatara.defaults::*self-check-decoder-functions*))
    (unwind-protect
         (progn
           (setf tuatara.defaults::*self-check-decoder-functions* (list (lambda () "a package's line")))
           (let ((check (tuatara.defaults::start-self-check)))
             (sb-thread:join-thread (tuatara.runtime:job-thread check))
             (tuatara.runtime:forget-job check)
             (is equal
                 (remove nil (list (tuatara.defaults::pdf-decoder-words) (tuatara.defaults::office-page-words)
                                   (tuatara.defaults::image-decoder-words) (tuatara.defaults::external-program-words)
                                   (tuatara.defaults::notify-self-check-words)
                                   (tuatara.defaults::encrypted-self-check-words)
                                   (tuatara.defaults::git-self-check-words) (tuatara.defaults::man-self-check-words)
                                   (tuatara.defaults::archive-self-check-words)
                                   (tuatara.defaults::org-notify-sound-self-check-words) "a package's line"))
                 (tuatara.defaults::self-check-decoders check))))
      (setf tuatara.defaults::*self-check-decoder-functions* packages))))

(define-test (self-check old-bubblewrap-said)
  ;; a bubblewrap older than the one with the fix of a known hole is said to be worth updating, a later one is not
  (flet ((words (version)
           (sb-int:encapsulate 'tuatara.io::bwrap-version-text 'said
                               (lambda (function program) (declare (ignore function program)) version))
           (unwind-protect (tuatara.defaults::sandbox-self-check-words version)
             (sb-int:unencapsulate 'tuatara.io::bwrap-version-text 'said))))
    (true (search "CVE-2026-87766" (words "bubblewrap 0.11.0")))
    (true (search "no network" (words "bubblewrap 0.11.0")))
    (false (search "CVE" (words "bubblewrap 0.12.0")))))

;; The table of modes says the width a tab has in their buffers, a setting that is none taken as 4 there too.
(define-test (self-check tab-width-that-is-none)
  (let ((tuatara-user:*tab-width* 0)
        (tuatara-user:*tab-width-modes* '())
        (tuatara-user:*indent-with-tabs* nil)
        (tuatara-user:*indent-with-tabs-modes* '()))
    (is string= "4 spaces" (tuatara.defaults::mode-tab-words 'tuatara.defaults::text-mode))))
