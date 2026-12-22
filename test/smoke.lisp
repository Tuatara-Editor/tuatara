;;;; test/smoke.lisp --- Smoke tests: the image loads and the harness works.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test smoke
  :description "The core loads, reports a version, and the benchmark harness measures.")

(define-test (smoke version-is-a-string)
  (of-type string (tuatara:version))
  (true (plusp (length (tuatara:version)))))

(define-test (smoke harness-measures-time-and-bytes)
  (multiple-value-bind (result seconds bytes) (measuring (make-array 100000 :element-type '(unsigned-byte 8)))
    (of-type (simple-array (unsigned-byte 8) (*)) result)
    (true (>= seconds 0d0))
    (true (>= bytes 100000) "expected at least 100000 bytes consed, got ~a" bytes)))

(define-test (smoke harness-reports-budget)
  (let ((tuatara.bench:*benchmarks* '())
        (tuatara.bench::*budgets-reported-only* nil)
        (tuatara.bench::*benchmark-passes* 2))
    (define-benchmark within (:budget-ms 1000 :reps 1) (+ 1 1))
    (true (run-benchmarks :stream (make-broadcast-stream)))
    (define-benchmark over (:budget-ms 0 :reps 1) (sleep 0.002))
    (false (run-benchmarks :stream (make-broadcast-stream)))))

(define-test (smoke harness-runs-over-budget-again)
  ;; over budget once, as under a moment of load, then within: run again, within budget; over every time: over
  (let ((tuatara.bench:*benchmarks* '())
        (tuatara.bench::*budgets-reported-only* nil)
        (tuatara.bench::*benchmark-passes* 2)
        (calls 0))
    (define-benchmark slow-once (:budget-ms 20 :reps 1) (when (= 1 (incf calls)) (sleep 0.05)))
    (true (run-benchmarks :stream (make-broadcast-stream)))
    (true (search "(run again)" (with-output-to-string (out) (setf calls 0) (run-benchmarks :stream out))))
    (define-benchmark slow-always (:budget-ms 20 :reps 1) (sleep 0.05))
    (false (run-benchmarks :stream (make-broadcast-stream)))))

(define-test (smoke harness-holds-to-most-bytes)
  ;; a benchmark within its time but consing past its most bytes is over
  (let ((tuatara.bench:*benchmarks* '())
        (tuatara.bench::*budgets-reported-only* nil))
    (define-benchmark small (:most-bytes 1000000 :reps 1) (make-array 1000 :element-type '(unsigned-byte 8)))
    (true (run-benchmarks :stream (make-broadcast-stream)))
    (define-benchmark large (:most-bytes 1000 :reps 1) (make-array 100000 :element-type '(unsigned-byte 8)))
    (true (search "OVER ITS BYTES" (with-output-to-string (out) (run-benchmarks :stream out))))
    (false (run-benchmarks :stream (make-broadcast-stream)))))

(define-test (smoke program-options)
  ;; the program's own options, as build/tuatara and tools/tui.lisp take them
  (let ((out (with-output-to-string (*standard-output*)
               (is = 0 (tuatara.program:main '("--version"))))))
    ;; the line M-x version says, without where it shows
    (is string= (format nil "~a~%" (tuatara:version-line)) out)
    (true (search (format nil "Tuatara ~a (" (tuatara:version)) out)))
  (let ((out (with-output-to-string (*standard-output*)
               (is = 0 (tuatara.program:main '("--help"))))))
    ;; every way of starting it, the first after Usage:, the others under it
    (true (search (format nil "Usage: ~a~%" (first tuatara.program:*usage-forms*)) out))
    (dolist (form (rest tuatara.program:*usage-forms*))
      (true (search (format nil "       ~a~%" form) out) "~a is not shown" form))
    (true (search "Usage: tuatara [--gui] [--frames N] [-Q] [-c INIT-FILE] [--safe] [--hex] [[+LINE[:COLUMN]] FILE...]" out))
    (true (search "tuatara --client[=NAME] [--gui] [--start]" out))
    (true (search "tuatara --stop[=NAME]" out))
    (true (search "--diff OLD NEW" out))
    (true (search "~/.config/tuatara/init.lisp" out))
    (true (search "--generate-config" out))
    (true (search "--dynamic-space-size SIZE" out))
    (true (search "Michael A Jones" out))))

(define-test (smoke help-lists-real-options)
  ;; every option --help lists is one the program takes, or one the AppImage's launcher takes
  (let ((out (with-output-to-string (*standard-output*)
               (tuatara.program:main '("--help"))))
        (launcher '("--install-desktop" "--remove-desktop" "--dynamic-space-size")))
    (loop with start = 0
          for at = (search "  -" out :start2 start)
          while at
          do (let* ((end (or (position-if (lambda (c) (member c '(#\Space #\, #\Newline))) out :start (+ at 2))
                             (length out)))
                    (option (subseq out (+ at 2) end)))
               (true (or (tuatara.program::option-p (tuatara.program::bare-flag option))
                         (member option launcher :test #'string=))
                     "~a is listed but not taken" option)
               (setf start end)))))

(define-test (smoke no-title-bar-style-options)
  ;; --dark and --light went with the legacy AppImage: --help and bash completion do not list them
  (let ((help (with-output-to-string (*standard-output*)
                (tuatara.program:main '("--help")))))
    (false (search "--dark" help))
    (false (search "--light" help))
    (true (search "--install-desktop" help)))
  (false (assoc "--dark" (tuatara.program::completion-options) :test #'string=))
  (true (assoc "--gui" (tuatara.program::completion-options) :test #'string=))
  ;; the options of the AppImage's launcher alone are not offered where the program would refuse them
  (false (assoc "--install-desktop" (tuatara.program::completion-options) :test #'string=))
  (false (assoc "--remove-desktop" (tuatara.program::completion-options) :test #'string=))
  (true (assoc "--dynamic-space-size" (tuatara.program::completion-options) :test #'string=)))

(define-test (smoke init-file-options)
  ;; -c names the init file, anywhere among the options; -- ends them
  (flet ((options (&rest arguments) (tuatara.program::read-options arguments)))
    (let ((read (options "--gui" "-c" "other.lisp" "notes.org")))
      (is equal "other.lisp" (getf read :config))
      (true (getf read :gui))
      (is equal '("notes.org") (getf read :files)))
    (is equal "other.lisp" (getf (options "--config=other.lisp") :config))
    (is equal "other.lisp" (getf (options "--config" "other.lisp" "--gui") :config))
    (is equal '("-c" "x") (getf (options "--" "-c" "x") :files))
    (true (getf (options "-c") :error))
    (true (getf (options "--generate-config") :generate-config)))
  ;; a file named as an option, as * gives one in a directory holding it, is never read as one
  (let ((directory (merge-pathnames (format nil "tuatara-options-~d/" (sb-posix:getpid)) (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (ensure-directories-exist directory)
           (dolist (name '("-c" "evidence.txt"))
             (with-open-file (out (merge-pathnames name directory) :direction :output) (write-string "x" out)))
           (let ((read (tuatara.program::read-options '("-c" "evidence.txt") :directory (namestring directory))))
             (true (search "-c is a file here too" (getf read :error)))
             (false (getf read :config)))
           ;; written with ./ or after --, it is a file to edit
           (is equal '("./-c") (getf (tuatara.program::read-options '("./-c") :directory (namestring directory))
                                     :files))
           (is equal '("-c") (getf (tuatara.program::read-options '("--" "-c") :directory (namestring directory)) :files)))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))
  ;; an init file named with characters a pattern would take, or a directory: said as not there
  (let ((said (make-string-output-stream)))
    (let ((*error-output* said))
      (is = 2 (tuatara.program:main '("-c" "/nonexistent/init[*].lisp")))
      (is = 2 (tuatara.program:main '("-c" "/tmp/"))))
    (is = 2 (count-matches "no init file at" (get-output-stream-string said))))
  ;; an init file named that is not there: said, and Tuatara does not start
  (let ((said (make-string-output-stream)))
    (let ((*error-output* said))
      (is = 2 (tuatara.program:main '("-c" "/nonexistent/tuatara-init.lisp"))))
    (true (search "no init file at /nonexistent/tuatara-init.lisp" (get-output-stream-string said))))
  ;; --generate-config writes the starter as generated-init.lisp, never over a file there,
  ;; in a configuration directory of the test's own
  (let ((home (merge-pathnames (format nil "tuatara-config-~d/" (sb-posix:getpid)) (uiop:temporary-directory)))
        (was (uiop:getenv "XDG_CONFIG_HOME")))
    (unwind-protect
         (progn
           (sb-posix:setenv "XDG_CONFIG_HOME" (namestring home) 1)
           (let ((file (merge-pathnames "tuatara/generated-init.lisp" home)))
             (with-output-to-string (*standard-output*)
               (is = 0 (tuatara.program:main '("--generate-config")))
               (is string= tuatara.defaults::*starter-config* (uiop:read-file-string file))
               (with-open-file (out file :direction :output :if-exists :supersede) (write-string "mine" out))
               (let ((*error-output* (make-broadcast-stream)))
                 (is = 1 (tuatara.program:main '("--generate-config"))))
               (is string= "mine" (uiop:read-file-string file)))
             (false (probe-file (merge-pathnames "tuatara/init.lisp" home)))
             ;; a link there, even one leading nowhere, is never written through
             (delete-file file)
             (sb-posix:symlink (namestring (merge-pathnames "elsewhere.lisp" home)) (namestring file))
             (let ((*error-output* (make-broadcast-stream)))
               (with-output-to-string (*standard-output*)
                 (is = 1 (tuatara.program:main '("--generate-config")))))
             (false (probe-file (merge-pathnames "elsewhere.lisp" home)))))
      (if was (sb-posix:setenv "XDG_CONFIG_HOME" was 1) (sb-posix:unsetenv "XDG_CONFIG_HOME"))
      (uiop:delete-directory-tree home :validate t :if-does-not-exist :ignore))))

(define-test (smoke heap-decided-at-start)
  ;; half the machine's memory, from 2 GB to 16 GB, or TUATARA_HEAP_MB megabytes
  (flet ((wanted (setting memory-kb) (tuatara.program::wanted-heap-mb :setting setting :memory memory-kb)))
    (is = 3906 (wanted nil 8000000))
    (is = 16384 (wanted nil 128000000))
    (is = 2048 (wanted nil 2000000))
    (is = 3000 (wanted "3000" 128000000))
    (is = 3906 (wanted "lots" 8000000))
    (is = 3906 (wanted "0" 8000000))
    ;; less than the least heap Tuatara starts in is taken as that, and said to be; more is kept as given
    (is = 64 (wanted "20" 8000000))
    (true (nth-value 1 (tuatara.program::wanted-heap-mb :setting "20" :memory 8000000)))
    (is = 64 (wanted "64" 8000000))
    (is = 100 (wanted "100" 8000000))
    (is = 256 (wanted "256" 8000000))
    (false (nth-value 1 (tuatara.program::wanted-heap-mb :setting "256" :memory 8000000)))
    (false (wanted nil nil)))
  (true (plusp (tuatara.program::memory-kb)))
  ;; a memory limit on the process's control group, or one above it, counts too
  (let ((root (merge-pathnames (format nil "tuatara-cgroup-~d/" (sb-posix:getpid)) (uiop:temporary-directory))))
    (flet ((limit (group &rest limits)
             (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)
             (loop for (path max) on limits by #'cddr
                   do (let ((file (merge-pathnames "memory.max" (merge-pathnames path root))))
                        (ensure-directories-exist file)
                        (with-open-file (out file :direction :output) (format out "~a~%" max))))
             (tuatara.program::memory-limit-kb :root (string-right-trim "/" (namestring root)) :group group)))
      (unwind-protect
           (progn
             (is = 8388608 (limit "/user.slice/app.scope" "user.slice/app.scope/" "8589934592" "user.slice/" "max"))
             (is = 4194304 (limit "/user.slice/app.scope" "user.slice/app.scope/" "max" "user.slice/" "4294967296"))
             (is = 2097152 (limit "/a/b" "a/b/" "4294967296" "a/" "2147483648"))
             (false (limit "/user.slice/app.scope" "user.slice/app.scope/" "max"))
             (false (limit "/nowhere/at/all"))
             (false (limit "no-slash"))
             (false (limit nil)))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))
  ;; a restart only for the heap saved in the executable, when the machine wants one
  ;; more than a tenth larger or smaller, and never twice
  (flet ((restart (now built wanted &optional restarted)
           (tuatara.program::heap-to-restart-with :now (* now 1024 1024) :built (and built (* built 1024 1024))
                                                   :wanted wanted :restarted restarted)))
    (is = 3906 (restart 16384 16384 3906))
    (is = 16384 (restart 2048 2048 16384))
    (false (restart 16384 16384 15000))
    (false (restart 6144 16384 3906))
    (false (restart 16384 16384 3906 "1"))
    (false (restart 16384 nil 3906))
    (false (restart 16384 16384 nil))))

(define-test (smoke heap-raised-said-once)
  ;; TUATARA_HEAP_MB below the least heap Tuatara starts in is said to be raised, once, on the first start; not on
  ;; the start with the heap fitted, nor for a setting large enough
  (flet ((said (setting decided)
           (with-environment-variable ("TUATARA_HEAP_MB" setting)
             (with-environment-variable ("TUATARA_HEAP_DECIDED" decided)
               (let ((tuatara.program::*built-heap* nil))
                 (with-output-to-string (*error-output*) (tuatara.program::fit-editor-heap)))))))
    (is = 1 (count-matches "TUATARA_HEAP_MB is less than the 64 megabytes" (said "20" nil)))
    (is string= "" (said "20" "1"))
    (is string= "" (said "256" nil))))

(define-test (smoke heap-fitted-only-for-an-editor)
  ;; the program is started again for its heap only when it runs an editor here: --version, --help, the generated
  ;; files, the start of a daemon and a client keep the heap they were saved with
  (let ((fitted nil))
    (sb-int:encapsulate 'tuatara.program::fit-editor-heap 'counted
                        (lambda (function) (declare (ignore function)) (setf fitted t)))
    (sb-int:encapsulate 'tuatara.defaults:set-collection-policy 'kept
                        (lambda (function &optional octets) (declare (ignore function octets))))
    ;; nothing of the directory the tests run in is looked at
    (sb-int:encapsulate 'tuatara.program::file-here-p 'none
                        (lambda (function argument directory) (declare (ignore function argument directory)) nil))
    (unwind-protect
         (flet ((fitted-p (&rest arguments)
                  (setf fitted nil)
                  (tuatara.program::fit-heap arguments)
                  fitted))
           (dolist (line '(("--version") ("-V") ("--help") ("-h") ("--generate-config") ("--generate-autostart")
                           ("--daemon") ("--daemon=work") ("--client") ("--stop") ("--daemons") ("--daemon-socket")))
             (false (apply #'fitted-p line) "~{~a~^ ~}" line))
           (true (fitted-p) "an editor with no files")
           (true (fitted-p "--gui") "an editor in a window")
           (true (fitted-p "--" "--version") "a file called --version"))
      (sb-int:unencapsulate 'tuatara.program::fit-editor-heap 'counted)
      (sb-int:unencapsulate 'tuatara.defaults:set-collection-policy 'kept)
      (sb-int:unencapsulate 'tuatara.program::file-here-p 'none))))
