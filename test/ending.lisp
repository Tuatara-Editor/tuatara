;;;; test/ending.lisp --- The editor ended by the system, in a terminal of its own: the changes kept.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test ending
  :description "An editor in a terminal of its own, sent a signal as at logout whatever it is doing, keeps the
changes not saved in auto-saved copies, says what it could not keep, gives its terminal back and ends in time.")

(defun loaded-program-files ()
  "The compiled files of tuatara/program and what it needs, in the order they are
loaded, each a native name."
  (loop for component in (asdf:required-components "tuatara/program" :other-systems t :goal-operation 'asdf:load-op
                                                                     :keep-operation 'asdf:load-op)
        when (typep component 'asdf:cl-source-file)
          collect (sb-ext:native-namestring (first (asdf:output-files 'asdf:compile-op component)))))

(defun make-editor-image (directory)
  "Make in DIRECTORY an image of the program as this process has it compiled, whose
start evaluates the forms of the file forms.lisp beside its home directory, then
goes on as the program does; its native name."
  (let ((image (namestring (merge-pathnames "editor.core" directory)))
        (script (namestring (merge-pathnames "image.lisp" directory))))
    (with-open-file (out script :direction :output)
      (with-standard-io-syntax
        (let ((*package* (find-package :keyword)))
          (format out "~s~%" '(cl:require :asdf))
          ;; what Steel Bank Common Lisp brings with it, loaded here
          (dolist (name (reverse *modules*))
            (format out "~s~%" `(cl:ignore-errors (cl:require ,name))))
          (format out "~s~%" `(cl:push ,(uiop:ensure-directory-pathname (asdf:system-source-directory "tuatara"))
                                       asdf:*central-registry*))
          (dolist (file (loaded-program-files))
            (format out "~s~%" `(cl:handler-bind ((cl:warning (cl:function cl:muffle-warning)))
                                  (cl:load ,file))))
          (format out "~a~%" "(sb-ext:save-lisp-and-die (second sb-ext:*posix-argv*) :executable t
  :toplevel (lambda ()
              (sb-ext:disable-debugger)
              (load (concatenate 'string (sb-posix:getenv \"HOME\") \"/../forms.lisp\"))
              (tuatara.program:image-toplevel)))"))))
    (sb-ext:run-program sb-ext:*runtime-pathname*
                        (list "--noinform" "--no-sysinit" "--no-userinit" "--disable-debugger" "--load" script image)
                        :input nil :output nil :error nil)
    (and (probe-file image) image)))

(tuatara.runtime:define-record (editor-in-terminal (:constructor make-editor-in-terminal (process directory))
                                                   (:copier nil))
  "An editor running in a terminal of its own, started by a test."
  (process nil :documentation "The process of EDITOR-IN-TERMINAL, with its terminal.")
  (directory nil :documentation "Where the files of EDITOR-IN-TERMINAL are, a native name.")
  (reader nil :documentation "The thread reading what EDITOR-IN-TERMINAL writes on its terminal.")
  (shown (make-string-output-stream)
         :documentation "What EDITOR-IN-TERMINAL wrote on its terminal and is not read yet.")
  (text "" :documentation "What it wrote on its terminal so far.")
  (lock (sb-thread:make-mutex) :documentation "Held while SHOWN changes."))

(defun start-editor-in-terminal (image directory &rest forms)
  "Start IMAGE (MAKE-EDITOR-IMAGE) on DIRECTORY/kept.txt in a terminal of its own,
its files all in DIRECTORY and FORMS evaluated first; an EDITOR-IN-TERMINAL
once it is shown, NIL and a failure when it is not."
  (start-client-in-terminal image directory '() forms))

(defun start-client-in-terminal (image directory options forms &key meanwhile)
  "As START-EDITOR-IN-TERMINAL, with OPTIONS, a list of strings, before the file,
and MEANWHILE, a function of the EDITOR-IN-TERMINAL, called on a thread of its own
as it starts."
  (flet ((place (name) (concatenate 'string directory name)))
    (dolist (name '("state/" "cache/" "config/" "data/" "home/" "gnupg/" "run/" "tmp/"))
      (ensure-directories-exist (place name))
      (sb-posix:chmod (string-right-trim "/" (place name)) #o700))
    (put-file (place "kept.txt") "kept")
    (with-open-file (out (place "forms.lisp") :direction :output :if-exists :supersede)
      (with-standard-io-syntax
        (let ((*package* (find-package :keyword)))
          ;; the image knows no tests: the names the forms bind
          (format out "~s~%" `(cl:defpackage ,(package-name :tuatara.tests) (:use)))
          (dolist (form (append '((setf tuatara-user:*auto-save-idle* 1000 tuatara-user:*auto-save-interval* 1000
                                        tuatara-user:*untrusted-directories* '()
                                        tuatara.defaults:*config-file* #p"/nonexistent/init.lisp"))
                                forms))
            (format out "~s~%" form)))))
    (let* ((process (sb-ext:run-program
                     image (append options (list (place "kept.txt"))) :pty t :wait nil :external-format :utf-8
                     :environment (list* "TUATARA_HEAP_DECIDED=1"
                                         "TERM=xterm-256color" "LANG=C.UTF-8" "LINES=24" "COLUMNS=80"
                                         (format nil "PATH=~a" (sb-posix:getenv "PATH"))
                                         (loop for (name at) in '(("HOME" "home") ("GNUPGHOME" "gnupg")
                                                                  ("XDG_STATE_HOME" "state") ("XDG_CACHE_HOME" "cache")
                                                                  ("XDG_CONFIG_HOME" "config") ("XDG_DATA_HOME" "data")
                                                                  ("XDG_RUNTIME_DIR" "run") ("TMPDIR" "tmp/"))
                                               collect (format nil "~a=~a" name (place at))))))
           (editor (make-editor-in-terminal process directory)))
      (setf (editor-in-terminal-reader editor)
            (sb-thread:make-thread
             (lambda ()
               (ignore-errors
                (loop for char = (read-char (sb-ext:process-pty process) nil)
                      while char
                      do (sb-thread:with-mutex ((editor-in-terminal-lock editor))
                           (write-char char (editor-in-terminal-shown editor))))))
             :name "a test's terminal"))
      (when meanwhile
        (sb-thread:make-thread (lambda () (ignore-errors (funcall meanwhile editor))) :name "a test's typing"))
      (if (wait-until (lambda () (search "TUATARA[" (editor-text editor))) 30)
          editor
          (progn (true nil "not started: ~a" (editor-text editor))
                 (when (sb-ext:process-alive-p process) (sb-ext:process-kill process sb-unix:sigkill))
                 nil)))))

(defun editor-text (editor)
  "All EDITOR wrote on its terminal so far."
  (sb-thread:with-mutex ((editor-in-terminal-lock editor))
    (setf (editor-in-terminal-text editor)
          (concatenate 'string (editor-in-terminal-text editor)
                       (get-output-stream-string (editor-in-terminal-shown editor))))))

(defun type-in-terminal (editor text)
  "Type TEXT in EDITOR's terminal."
  (let ((pty (sb-ext:process-pty (editor-in-terminal-process editor))))
    (write-string text pty)
    (finish-output pty)))

(defun ended-by (editor signal)
  "Send EDITOR SIGNAL and wait until it has ended; three values: its exit code, or
NIL when it was ended by a signal or not in thirty seconds, the text of its
auto-saved copy, NIL for none, and all it wrote on its terminal after."
  (let* ((process (editor-in-terminal-process editor)) (before (length (editor-text editor))) (ended nil))
    (sb-ext:process-kill process signal)
    (setf ended (wait-until (lambda () (not (sb-ext:process-alive-p process))) 30))
    (unless ended (sb-ext:process-kill process sb-unix:sigkill))
    ;; what it wrote last is read, then the terminal is closed, by this thread alone
    (sb-thread:join-thread (editor-in-terminal-reader editor) :timeout 10 :default nil)
    (sb-ext:process-close process)
    (let ((copies (directory (concatenate 'string (editor-in-terminal-directory editor)
                                          "state/tuatara/auto-save/*.*"))))
      (values (and ended (eq :exited (sb-ext:process-status process)) (sb-ext:process-exit-code process))
              (and copies (file-text (first copies)))
              (subseq (editor-text editor) before)))))

(defun typed-on-and-on (editor)
  "Type x in EDITOR's terminal every fiftieth of a second, on a thread, until it
is gone."
  (sb-thread:make-thread
   (lambda () (ignore-errors (loop repeat 1500 do (type-in-terminal editor "x") (sleep 1/50))))
   :name "typing in a test's terminal"))

(defun changes-shown-form (form)
  "A form that has an editor evaluate FORM once, between two commands, a second
after a buffer of it has changes not saved."
  `(let ((since nil))
     (push (lambda (editor)
             (declare (ignore editor))
             (when (and (null since) (some #'tuatara.defaults::leaving-loses-p tuatara.buffer:*buffers*))
               (setf since (get-internal-real-time)))
             (when (and (integerp since) (> (- (get-internal-real-time) since) internal-time-units-per-second))
               (setf since :done)
               ,form)
             (if (eq since :done) nil 1/10))
           tuatara.command:*tick-functions*)))

(define-test (ending signals-keep-the-changes)
  ;; SIGTERM as at logout, to an editor at rest, with keys being typed, in a question, with work in the background,
  ;; and with its thread stuck; SIGHUP and SIGINT; and with changes no copy may keep: each ends in time, its terminal
  ;; given back, the changes in the copy or said to be lost
  (with-test-directory (dir)
    (let ((image (make-editor-image dir)) (count 0))
      (true image "the image made")
      (when image
        (flet ((try (words signal type check &rest forms)
                 (let* ((place (namestring (ensure-directories-exist
                                            (merge-pathnames (format nil "e~d/" (incf count)) dir))))
                        (editor (apply #'start-editor-in-terminal image place forms)))
                   (when editor
                     (type-in-terminal editor "itext ")
                     (true (wait-until (lambda () (search "text" (editor-text editor))) 10) "~a: typed" words)
                     (sleep 3/2)
                     (if (functionp type) (funcall type editor) (type-in-terminal editor type))
                     (sleep 1/2)
                     (multiple-value-bind (code copy text) (ended-by editor signal)
                       (true (search (format nil "~c[?1049l" (code-char 27)) text) "~a: the terminal given back" words)
                       (funcall check words code copy text)))))
               (kept (words code copy text)
                 (is eql 0 code "~a" words)
                 (is equal "text kept" copy "~a" words)
                 (true (search "1 buffer with changes auto-saved" text) "~a: said ~s" words text)))
          (try "at rest" sb-unix:sigterm "" #'kept)
          (try "hung up" sb-unix:sighup "" #'kept)
          (try "interrupted" sb-unix:sigint "" #'kept)
          (try "in a question" sb-unix:sigterm (format nil "~c~cabc" (code-char 24) (code-char 6)) #'kept)
          (try "being typed in" sb-unix:sigterm #'typed-on-and-on
               (lambda (words code copy text)
                 (declare (ignore text))
                 (is eql 0 code "~a" words)
                 (true (and copy (uiop:string-prefix-p "text x" copy) (uiop:string-suffix-p copy "xkept"))
                       "~a: ~s" words copy)))
          (try "with work in the background" sb-unix:sigterm "" #'kept
               (changes-shown-form '(tuatara.defaults::work-later nil "sleeping" (lambda () (sleep 100)) #'identity
                                     :at-exit :stop)))
          (try "with a report to file" sb-unix:sigterm ""
               (lambda (words code copy text)
                 (kept words code copy text)
                 (let ((report (merge-pathnames (format nil "e~d/report" count) dir)))
                   (is equal "filed" (and (probe-file report) (file-text report)) "~a" words)))
               (changes-shown-form
                `(progn
                   (defmethod tuatara.runtime:job-at-exit ((job tuatara.defaults::later-job)) :finish)
                   (tuatara.defaults::work-later
                    nil "filing"
                    (lambda ()
                      ;; only when it is told to stop, not when its thread is ended with the program
                      (handler-case (loop (tuatara.runtime:job-check-stop) (sleep 1/20))
                        (tuatara.runtime:job-stopped ()
                          (sleep 1)
                          (alexandria:write-string-into-file
                           "filed" ,(namestring (merge-pathnames (format nil "e~d/report" (1+ count)) dir))))))
                    #'identity))))
          (try "stuck" sb-unix:sigterm ""
               (lambda (words code copy text)
                 (is eql 1 code "~a" words)
                 (is equal "text kept" copy "~a" words)
                 (true (search "could not be heard: 1 buffer with changes auto-saved" text) "~a: said ~s" words text)
                 (true (search "ran out of time and is ended" text) "~a: said ~s" words text))
               '(setf tuatara.defaults::*unheard-seconds* 1 tuatara.defaults::*leaving-seconds* 6)
               (changes-shown-form '(sb-thread:wait-on-semaphore (sb-thread:make-semaphore))))
          (try "not copied" sb-unix:sigterm ""
               (lambda (words code copy text)
                 (is eql 0 code "~a" words)
                 (is equal nil copy "~a" words)
                 (true (search "kept.txt: they are lost" text) "~a: said ~s" words text))
               '(setf tuatara-user:*auto-save* nil)))))))

(defun files-as-they-are (directory names)
  "What is in the directories NAMES of DIRECTORY, a native name ending in /, those
directories too: a line each, its path, inode, size and time, in order."
  (sort (loop for name in names
              append (loop for path in (uiop:run-program (list "find" (concatenate 'string directory name))
                                                         :output :lines)
                           for stat = (sb-posix:lstat path)
                           collect (format nil "~a ~d ~d ~d" path (sb-posix:stat-ino stat) (sb-posix:stat-size stat)
                                           (sb-posix:stat-mtime stat))))
        #'string<))

(define-test (ending start-writes-nothing-in-evidence)
  ;; the standard state and cache directories are evidence, as the init file says, with logs of old in them: nothing
  ;; there is made, moved or deleted from the first moment to the last, the logs in memory or in the cache directory
  ;; the init file chose; where they are no evidence, the log has all that was written before
  (with-test-directory (dir)
    (let ((image (make-editor-image dir)) (count 0) (names '("state" "cache")))
      (when (true (and image t) "the image made")
        (flet ((try (words init check)
                 (let ((place (namestring (ensure-directories-exist
                                           (merge-pathnames (format nil "s~d/" (incf count)) dir)))))
                   (flet ((place (name) (concatenate 'string place name)))
                     (dolist (name '("state/tuatara/" "cache/tuatara/" "chosen/"))
                       (ensure-directories-exist (place name)))
                     (dolist (name '("stderr.log" "stderr.log.1" "debug.log"))
                       (put-file (place (concatenate 'string "cache/tuatara/" name)) "of old"))
                     (put-file (place "init.lisp") (funcall init #'place))
                     (let* ((before (progn (loop for name in '("state/" "cache/" "state/tuatara/" "cache/tuatara/")
                                                 do (sb-posix:chmod (place name) #o700))
                                           (files-as-they-are place names)))
                            (editor (start-editor-in-terminal
                                     image place `(setf tuatara.defaults:*config-file* ,(place "init.lisp")))))
                       (when editor
                         (type-in-terminal editor "itext ")
                         (sleep 1)
                         (multiple-value-bind (code copy text) (ended-by editor sb-unix:sigterm)
                           (declare (ignore copy))
                           (is eql 0 code "~a: ~a" words text)
                           (funcall check words #'place before (files-as-they-are place names) text))))))))
          (let ((evidence "(setf *evidence-directories* (list ~s ~s))~%"))
            (try "evidence"
                 (lambda (place) (format nil evidence (funcall place "state/") (funcall place "cache/")))
                 (lambda (words place before after text)
                   (declare (ignore place text))
                   (is equal before after "~a" words)))
            (try "evidence, the cache elsewhere"
                 (lambda (place)
                   (format nil "(setf *cache-directory* ~s)~%~@?" (funcall place "chosen/")
                           evidence (funcall place "state/") (funcall place "cache/")))
                 (lambda (words place before after text)
                   (declare (ignore text))
                   (is equal before after "~a" words)
                   (true (search "the terminal, process" (file-text (funcall place "chosen/stderr.log"))) "~a" words)))
            (try "evidence by an entry with a *"
                 (lambda (place) (format nil evidence (funcall place "st*te/") (funcall place "c[a]che/")))
                 (lambda (words place before after text)
                   (declare (ignore place text))
                   (is equal before after "~a" words)))
            (try "evidence a link leads to"
                 (lambda (place)
                   (ensure-directories-exist (funcall place "cases/1/"))
                   (sb-posix:symlink (funcall place "state") (funcall place "cases/1/state"))
                   (sb-posix:symlink (funcall place "cache") (funcall place "cases/1/cache"))
                   (format nil evidence (funcall place "cases/*/state/") (funcall place "cases/*/cache/")))
                 (lambda (words place before after text)
                   (declare (ignore place))
                   (is equal before after "~a" words)
                   ;; the text no copy may keep is said to be lost, once
                   (is = 1 (cl-ppcre:count-matches "(?m)^Tuatara stopped.*they are lost" text) "~a: ~a" words text)))
            (try "no evidence"
                 (lambda (place) (declare (ignore place)) (format nil "(print 1 *error-output*)~%"))
                 (lambda (words place before after text)
                   (declare (ignore before after text))
                   (let ((log (file-text (funcall place "cache/tuatara/stderr.log"))))
                     (true (search "the terminal, process" log) "~a: ~a" words log)
                     (true (search "Tuatara stopped with no one to ask" log) "~a: ~a" words log))
                   (is equal "of old" (file-text (funcall place "cache/tuatara/stderr.log.1")) "~a" words)))))))))

(define-test (ending ended-while-evidence-is-looked-for)
  ;; SIGTERM as a save looks for the file's other names in evidence, as a directory is looked through before it is
  ;; deleted, in a job too, and as a silent drive is asked about: the editor ends in time, the changes in the copy, the
  ;; file and the directory as they were
  (with-test-directory (dir)
    (let ((image (make-editor-image dir)) (count 0) (save (format nil "~c~c" (code-char 24) (code-char 19))))
      (when (true (and image t) "the image made")
        (flet ((try (words shown keys &key link entry far forms)
                 (let* ((place (namestring (ensure-directories-exist
                                            (merge-pathnames (format nil "l~d/" (incf count)) dir))))
                        (table (concatenate 'string place "mounts")))
                   (flet ((place (name) (concatenate 'string place name)))
                     (dotimes (i 60)
                       (ensure-directories-exist (place (format nil "ev/~d/" i)))
                       (ensure-directories-exist (place (format nil "gone/~d/" i))))
                     (ensure-directories-exist (place "far/1/evidence/"))
                     (put-file (place "kept.txt") "kept")
                     (when link (sb-posix:link (place "kept.txt") (place "second.txt")))
                     (mounts-with-far (and far (list (list (place "far/")))) table)
                     (let ((editor (apply #'start-editor-in-terminal
                                          image place
                                          `(setf tuatara-user:*evidence-directories* (list ,(place entry))
                                                 tuatara.defaults::*mounts-info-file* ,table)
                                          '(sb-int:encapsulate 'tuatara.defaults::path-answers-p 'silent
                                            (lambda (function path) (declare (ignore function path)) nil))
                                          ;; once the text is typed each directory takes its time, as on a slow drive
                                          '(sb-int:encapsulate 'tuatara.io:directory-entries 'slow
                                            (lambda (function directory &rest more)
                                              (when (and (some #'tuatara.buffer:buffer-modified-p
                                                               tuatara.buffer:*buffers*)
                                                         (or (search "/ev/" directory) (search "/gone/" directory)))
                                                (sleep 1))
                                              (apply function directory more)))
                                          (funcall forms #'place))))
                       (when editor
                         (type-in-terminal editor "itext ")
                         (true (wait-until (lambda () (search "text" (editor-text editor))) 10) "~a: typed" words)
                         (sleep 3/2)
                         (type-in-terminal editor keys)
                         (when shown
                           (true (wait-until (lambda () (search shown (editor-text editor))) 15) "~a: shown, not ~a" words
                                 (editor-text editor)))
                         (sleep 1/2)
                         (let ((start (get-internal-real-time)))
                           (multiple-value-bind (code copy text) (ended-by editor sb-unix:sigterm)
                             (true (< (tuatara.runtime:seconds-since start) 15) "~a: in time" words)
                             (is eql 0 code "~a: ~a" words text)
                             (is equal "text kept" copy "~a" words)))
                         (is string= "kept" (file-text (place "kept.txt")) "~a" words)
                         (is = 60 (length (uiop:subdirectories (place "gone/"))) "~a" words)))))))
          (try "a save" nil save :link t :entry "e*/" :forms (constantly '()))
          (try "a deletion" "Looking through" "" :entry "e*/"
               :forms (lambda (place)
                        (list (changes-shown-form `(tuatara.io:delete-tree ,(funcall place "gone"))))))
          (try "a job" nil "" :entry "e*/"
               :forms (lambda (place)
                        (list (changes-shown-form
                               `(tuatara.defaults::work-later nil "deleting"
                                                              (lambda () (tuatara.io:delete-tree ,(funcall place "gone")))
                                                              #'identity :at-exit :stop)))))
          (try "a question" "not answering?" save :entry "far/*/evidence/" :far t :forms (constantly '())))))))

(define-test (ending ends-at-once-with-no-copy-kept)
  ;; the state directory in evidence, named by a setting or the standard one with nothing made in it, and an error
  ;; as the copies are written: it ends at once, what is lost said, in the log too, and the exit functions run
  (with-test-directory (dir)
    (let ((image (make-editor-image dir)) (count 0))
      (when (true (and image t) "the image made")
        (flet ((try (words init &rest forms)
                 (let* ((place (namestring (ensure-directories-exist
                                            (merge-pathnames (format nil "l~d/" (incf count)) dir))))
                        (state (concatenate 'string place "state/"))
                        (init-file (namestring (ensure-directories-exist
                                                (concatenate 'string place "init/init.lisp"))))
                        (left (concatenate 'string place "left")))
                   (put-file init-file (format nil "(in-package :tuatara-user)~%~@?" init state))
                   (let ((editor (apply #'start-editor-in-terminal
                                        image place
                                        `(setf tuatara.defaults:*config-file* ,init-file)
                                        `(push (lambda (editor)
                                                 (declare (ignore editor))
                                                 (with-open-file (out ,left :direction :output) (print t out)))
                                               tuatara.command:*exit-functions*)
                                        forms)))
                     (when editor
                       (type-in-terminal editor "itext ")
                       (true (wait-until (lambda () (search "text" (editor-text editor))) 10) "~a: typed" words)
                       (sleep 1)
                       (let ((began (get-internal-real-time)))
                         (multiple-value-bind (code copy text) (ended-by editor sb-unix:sigterm)
                           (is eql 0 code "~a: ~a" words text)
                           (true (< (- (get-internal-real-time) began) (* 10 internal-time-units-per-second))
                                 "~a: at once" words)
                           (is equal nil copy "~a" words)
                           (true (search "kept.txt: they are lost" text) "~a: said ~a" words text)
                           (true (search "kept.txt: they are lost"
                                         (file-text (concatenate 'string place "cache/tuatara/stderr.log")))
                                 "~a: in the log" words)
                           (true (probe-file left) "~a: the exit functions run" words)))
                       (unless (string= init "")
                         (is equal '() (tuatara.io:directory-entries state) "~a: written there" words)))))))
          (try "named by a setting"
               "(setf *evidence-directories* (list ~s) *state-directory* (first *evidence-directories*))")
          (try "the standard one" "(setf *evidence-directories* (list ~s))")
          (try "an error" ""
               '(sb-int:encapsulate 'tuatara.defaults::auto-save-every-change 'fails
                                    (lambda (function &rest options)
                                      (declare (ignore function options))
                                      (error "No copies today.")))))))))

(defun write-start-packages (place count)
  "Write COUNT packages, probe-0 and on, in PLACE/packages/, each adding its name
to PLACE/loaded as it loads; the forms of an init file loading them."
  (format nil "~{~a~%~}"
          (loop for i below count
                for name = (format nil "probe-~d" i)
                for directory = (format nil "~apackages/~a/" place name)
                do (ensure-directories-exist directory)
                   (put-file (format nil "~a~a.lisp" directory name)
                             (format nil "(in-package :tuatara-user)~%(defun ~a () ~s)~%~
                                          (with-open-file (out ~s :direction :output :if-exists :append ~
                                                                  :if-does-not-exist :create)~%~
                                          (write-line (~a) out))~%"
                                     name name (concatenate 'string place "loaded") name))
                   ;; no newer than what is compiled of it in the same second
                   (let ((before (- (get-universal-time) 3600 (encode-universal-time 0 0 0 1 1 1970 0))))
                     (sb-posix:utime (format nil "~a~a.lisp" directory name) before before))
                collect (format nil "(load-package ~s :source ~s)" name directory))))

(defun left-in-memory (place)
  "The directories the editors started on PLACE have in memory now for what is
written as the init file is read."
  (remove "start" (uiop:run-program (list "find" (concatenate 'string place "run/tuatara") "-mindepth" "1" "-type" "d")
                                    :output :lines :ignore-error-status t :error-output nil)
          :key #'tuatara.io:native-file-name :test #'string=))

(define-test (ending packages-load-though-memory-is-full)
  ;; a directory in memory that can be made but not written in, as with no room left: the package is compiled in the
  ;; next, or loaded as it is where there is none, a definition of a name of Tuatara's refused then as ever
  (with-test-directory (dir)
    (let ((image (make-editor-image dir)) (count 0))
      (when (true (and image t) "the image made")
        (flet ((try (words full kept &key (form "") (loaded t))
                 (let* ((place (namestring (ensure-directories-exist
                                            (merge-pathnames (format nil "m~d/" (incf count)) dir))))
                        (init (concatenate 'string place "init.lisp"))
                        (bases (loop for name in '("run/tuatara/" "second/")
                                     collect (concatenate 'string place name))))
                   (put-file init (format nil "(in-package :tuatara-user)~%~a" (write-start-packages place 1)))
                   (when (string/= form "")
                     (let ((file (concatenate 'string place "packages/probe-0/probe-0.lisp")))
                       (put-file file (concatenate 'string form (file-text file)))))
                   (let ((editor (start-editor-in-terminal
                                  image place
                                  `(setf tuatara.defaults:*config-file* ,init
                                         tuatara-user:*package-ask-before-loading* nil)
                                  `(when (fboundp 'tuatara.defaults::memory-bases)
                                     (sb-int:encapsulate 'tuatara.defaults::memory-bases 'invented
                                                         (lambda (function) (declare (ignore function)) ',bases)))
                                  `(sb-int:encapsulate
                                    'tuatara.packages::compile-package-file 'full
                                    (lambda (function file fasl)
                                      (if (some (lambda (base) (uiop:string-prefix-p base fasl))
                                                ',(subseq bases 0 full))
                                          (error 'tuatara.io:file-system-error :operation "write" :path fasl
                                                                               :reason "No space left on device")
                                          (funcall function file fasl)))))))
                     (when editor
                       (sleep 1)
                       (is eql 0 (ended-by editor sb-unix:sigterm) "~a" words)
                       (is eq loaded (and (probe-file (concatenate 'string place "loaded")) t) "~a: loaded" words)
                       (is = kept (count-if (lambda (line) (search ".fasl " line)) (files-as-they-are place '("cache")))
                           "~a: kept in the cache" words)
                       (is equal '() (left-in-memory place) "~a: left" words))))))
          (try "the first full" 1 1)
          (try "both full" 2 0)
          (try "both full, a name of Tuatara's defined" 2 0 :loaded nil
               :form (format nil "(defun tuatara.io:native (path) path)~%")))))))

(define-test (ending memory-of-sessions-that-ended-is-cleared)
  ;; what a session keeps in memory as it reads its init file stays while it lives, another starting beside it, and
  ;; goes as it ends; what one that was killed left goes at the next start
  (with-test-directory (dir)
    (let ((image (make-editor-image dir)) (place (namestring (ensure-directories-exist (merge-pathnames "two/" dir)))))
      (when (true (and image t) "the image made")
        (flet ((config (name &optional (format "") &rest arguments)
                 (let ((file (concatenate 'string place name)))
                   (put-file file (format nil "(in-package :tuatara-user)~%~?" format arguments))
                   `(setf tuatara.defaults:*config-file* ,file tuatara-user:*package-ask-before-loading* nil)))
               (own-form () "(tuatara:new-private-directory (tuatara:private-cache-directory \"probe/\"))"))
          (let* ((go-on (concatenate 'string place "go-on"))
                 (seen '())             ; what a thread of its own saw, told here once it is over
                 (first (start-client-in-terminal
                         image place '()
                         (list (config "first.lisp" "~a~a~%(loop until (probe-file ~s) do (sleep 1/10))"
                                       (write-start-packages place 1) (own-form) go-on))
                         :meanwhile
                         (lambda (editor)
                           (declare (ignore editor))
                           (wait-until (lambda () (= 2 (length (left-in-memory place)))) 20)
                           (let ((before (sort (left-in-memory place) #'string<))
                                 (second (start-editor-in-terminal image place (config "second.lisp"))))
                             (when second
                               (sleep 1)
                               (let ((code (ended-by second sb-unix:sigterm)))
                                 (setf seen (list code before (sort (left-in-memory place) #'string<))))))
                           (put-file go-on "")))))
            (destructuring-bind (&optional code before after) seen
              (is eql 0 code "the second")
              (is = 2 (length before) "made by the first")
              (is equal before after "those of the living stay"))
            (when first
              (true (wait-until (lambda () (= 1 (length (left-in-memory place)))) 10) "the package's kept in the cache")
              (is eql 0 (ended-by first sb-unix:sigterm) "the first")
              (is equal '() (left-in-memory place) "left by the first")))
          (let ((killed (start-editor-in-terminal image place (config "killed.lisp" (own-form)))))
            (when killed
              (ended-by killed sb-unix:sigkill)
              (is = 1 (length (left-in-memory place)) "left by the one killed")))
          (let ((next (start-editor-in-terminal image place (config "second.lisp"))))
            (when next
              (true (wait-until (lambda () (null (left-in-memory place))) 10) "cleared at the next start")
              (is eql 0 (ended-by next sb-unix:sigterm) "the next"))))))))

(define-test (ending packages-load-though-nothing-is-written-yet)
  ;; packages to be compiled as the init file is read load whatever stands after them, the first time and with
  ;; another Tuatara, and are in the cache for the next start; where the cache is evidence, named anywhere, they load
  ;; and nothing is written there
  (with-test-directory (dir)
    (let ((image (make-editor-image dir)) (count 0))
      (when (true (and image t) "the image made")
        (labels ((compiled (place)
                   (remove-if-not (lambda (path) (uiop:string-suffix-p path ".fasl"))
                                  (uiop:run-program (list "find" (concatenate 'string place "cache"))
                                                    :output :lines :ignore-error-status t)))
                 (start (place words &rest forms)
                   (let ((editor (apply #'start-editor-in-terminal image place
                                        `(setf tuatara.defaults:*config-file* ,(concatenate 'string place "init.lisp")
                                               tuatara-user:*package-ask-before-loading* nil)
                                        forms)))
                     (when editor
                       (sleep 1)
                       (multiple-value-bind (code copy text) (ended-by editor sb-unix:sigterm)
                         (declare (ignore copy))
                         (is eql 0 code "~a: ~a" words text)
                         (false (search "Cannot write" text) "~a: ~a" words text)))))
                 (fasls (place)
                   (remove-if-not (lambda (line) (search ".fasl " line))
                                  (files-as-they-are place '("cache/tuatara/packages"))))
                 (loaded (place) (length (uiop:read-file-lines (concatenate 'string place "loaded"))))
                 (try (words packages after &key evidence)
                   (let ((place (namestring (ensure-directories-exist
                                             (merge-pathnames (format nil "p~d/" (incf count)) dir)))))
                     (dolist (name '("state/tuatara/" "cache/tuatara/"))
                       (ensure-directories-exist (concatenate 'string place name)))
                     (dolist (name '("state" "cache" "state/tuatara" "cache/tuatara"))
                       (sb-posix:chmod (concatenate 'string place name) #o700))
                     (let ((loads (write-start-packages place packages))
                           (setting (format nil "(setf *evidence-directories* (list ~s ~s))"
                                            (concatenate 'string place "state/") (concatenate 'string place "cache/"))))
                       (put-file (concatenate 'string place "more.lisp")
                                 (format nil "(in-package :tuatara-user)~%~:[~;~a~]~%" evidence setting))
                       (put-file (concatenate 'string place "packages.lisp")
                                 (format nil "(in-package :tuatara-user)~%~a" loads))
                       (put-file (concatenate 'string place "init.lisp")
                                 (format nil "(in-package :tuatara-user)~%~a~%"
                                         (funcall after loads setting
                                                  (lambda (name) (format nil "~s" (concatenate 'string place name)))))))
                     (let ((before (files-as-they-are place '("state" "cache"))))
                       (start place words)
                       (is = packages (loaded place) "~a: loaded" words)
                       (cond (evidence
                              (is equal before (files-as-they-are place '("state" "cache")) "~a" words))
                             (t (is = packages (length (compiled place)) "~a: kept in the cache~%~a" words
                                    (let ((log (concatenate 'string place "cache/tuatara/debug.log")))
                                      (if (probe-file log) (file-text log) "no log")))
                                (let ((kept (fasls place)))
                                  (start place words)
                                  (is = (* 2 packages) (loaded place) "~a: loaded again" words)
                                  (is equal kept (fasls place)
                                      "~a: not compiled again" words))
                                (start place words '(setf tuatara.packages::*tuatara-identity* "another"))
                                (is = (* 3 packages) (loaded place) "~a: loaded by another Tuatara" words)
                                (is = (* 2 packages) (length (compiled place)) "~a: and kept" words))))
                     (is equal '() (left-in-memory place) "~a: left" words))))
          (try "packages alone" 1 (lambda (loads setting name) (declare (ignore setting name)) loads))
          (try "ten, then a file loaded" 10
               (lambda (loads setting name) (declare (ignore setting))
                 (format nil "~a(load ~a)" loads (funcall name "more.lisp"))))
          (try "only a file loading them" 1
               (lambda (loads setting name) (declare (ignore loads setting))
                 (format nil "(load ~a)" (funcall name "packages.lisp"))))
          (try "then evidence" 1 (lambda (loads setting name) (declare (ignore name)) (format nil "~a~a" loads setting))
               :evidence t)
          (try "evidence first" 1
               (lambda (loads setting name) (declare (ignore name)) (format nil "~a~%~a" setting loads))
               :evidence t)
          (try "evidence in a file loaded by mapc" 1
               (lambda (loads setting name) (declare (ignore setting))
                 (format nil "~a(mapc #'load (list ~a))" loads (funcall name "more.lisp")))
               :evidence t)
          (try "evidence in the package's own :config" 1
               (lambda (loads setting name) (declare (ignore name))
                 (format nil "~a :config ~a)" (string-right-trim (list #\) #\Newline) loads) setting))
               :evidence t))))))

(define-test (ending writing-begins-however-the-init-file-ends)
  ;; the init file read, none there, a line failed, not closed, not readable and given up with C-g: what waited is
  ;; written, nothing is locked, and *Init file* tells what went wrong, a package compiled meanwhile not among it. With
  ;; an entry of *evidence-directories* that cannot be read the file is locked, and only Tuatara's own files are written
  (with-test-directory (dir)
    (let ((image (make-editor-image dir)) (count 0))
      (when (true (and image t) "the image made")
        (flet ((try (words after report &key (package t) mode meanwhile locked)
                 (let* ((place (namestring (ensure-directories-exist
                                            (merge-pathnames (format nil "i~d/" (incf count)) dir))))
                        ;; its directory is never evidence, whatever is wrong
                        (init (namestring (ensure-directories-exist (concatenate 'string place "init/init.lisp"))))
                        (told (concatenate 'string place "told")))
                   (when after
                     (put-file init (format nil "(in-package :tuatara-user)~%~a~a~%" (write-start-packages place 1)
                                            after)))
                   (when mode (sb-posix:chmod init mode))
                   (dolist (name '("state/tuatara/" "cache/tuatara/"))
                     (ensure-directories-exist (concatenate 'string place name))
                     (sb-posix:chmod (concatenate 'string place name) #o700))
                   (dolist (name '("state" "cache"))
                     (sb-posix:chmod (concatenate 'string place name) #o700))
                   (let ((editor (start-client-in-terminal
                                  image place '()
                                  `((setf tuatara.defaults:*config-file* ,init
                                          tuatara-user:*package-ask-before-loading* nil)
                                    (push (lambda (editor)
                                            (declare (ignore editor))
                                            (with-open-file (out ,told :direction :output :if-exists :supersede)
                                              (write-string (or (tuatara.defaults::init-file-report-text) "") out))
                                            nil)
                                          tuatara.command:*tick-functions*))
                                  :meanwhile meanwhile)))
                     (when editor
                       (sleep 1)
                       (let ((said (substitute #\Space #\Newline (file-text told))))
                         (if report
                             (true (search report said) "~a: ~a" words said)
                             (is string= "" said "~a" words))
                         (false (search "was not loaded" said) "~a: ~a" words said)
                         (when report
                           (true (search "*Init file*" (editor-text editor)) "~a: in front" words)
                           (type-in-terminal editor "q")
                           (sleep 1/2)))
                       (unless locked (type-in-terminal editor "itext ") (sleep 1))
                       (multiple-value-bind (code copy text) (ended-by editor sb-unix:sigterm)
                         (is eql 0 code "~a: ~a" words text)
                         (is equal (if locked nil "text kept") copy "~a: ~:[not ~;~]locked" words locked))
                       (when package
                         (true (probe-file (concatenate 'string place "loaded")) "~a: the package loaded" words))
                       (true (probe-file (concatenate 'string place "cache/tuatara/stderr.log")) "~a: the log" words)
                       (is eql (if package 1 0)
                           (count-if (lambda (line) (search ".fasl " line)) (files-as-they-are place '("cache")))
                           "~a: in the cache" words))))))
          (try "read" "" nil)
          (try "none there" nil nil :package nil)
          (try "a line failed" "(car 1)" "line 3 failed. The rest of it holds.")
          (try "not closed" "(list 1" "was read only to line 3")
          (try "not readable" "" "NOTHING is treated as evidence" :package nil :mode 0)
          (try "given up" "(loop)" "you gave it up"
               :meanwhile (lambda (editor)
                            ;; the line is named first, its words cut off by the long name of the file
                            (when (wait-until (lambda ()
                                                (search (subseq (tuatara.io:native dir) 0 30) (editor-text editor)))
                                              20)
                              (loop repeat 40
                                    until (search "TUATARA[" (editor-text editor))
                                    do (sleep 1/2)
                                       (type-in-terminal editor (string (code-char 7)))))))
          (try "an entry not read" "(setf *evidence-directories* '(\"relative/evidence/\"))"
               "EVERY file counts as evidence" :locked t))))))

(define-test (ending daemon-tells-of-its-init-file)
  ;; tuatara --daemon says on its error output what went wrong with the init file, and runs all the same
  (with-test-directory (dir)
    (let ((image (make-editor-image dir)) (place (concatenate 'string (tuatara.io:native dir) "d/")))
      (when (true (and image t) "the image made")
        (dolist (name '("home/" "state/" "cache/" "config/" "data/" "run/" "gnupg/" "tmp/"))
          (ensure-directories-exist (concatenate 'string place name))
          (sb-posix:chmod (concatenate 'string place name) #o700))
        (put-file (concatenate 'string place "forms.lisp") "")
        (put-file (concatenate 'string place "init.lisp") (format nil "(in-package :tuatara-user)~%(car 1)~%"))
        (flet ((run (&rest arguments)
                 (multiple-value-list
                  (uiop:run-program
                   (append (list "env" "-i" "TUATARA_HEAP_DECIDED=1" "LANG=C.UTF-8"
                                 (format nil "PATH=~a" (sb-posix:getenv "PATH")))
                           (loop for (name at) in '(("HOME" "home") ("GNUPGHOME" "gnupg") ("XDG_STATE_HOME" "state")
                                                    ("XDG_CACHE_HOME" "cache") ("XDG_CONFIG_HOME" "config")
                                                    ("XDG_DATA_HOME" "data") ("XDG_RUNTIME_DIR" "run") ("TMPDIR" "tmp"))
                                 collect (format nil "~a=~a~a" name place at))
                           (cons image arguments))
                   :output :string :error-output :string :ignore-error-status t))))
          (destructuring-bind (out said code) (run "--daemon=k" "-c" (concatenate 'string place "init.lisp"))
            (is eql 0 code "~a" said)
            (true (search "The Tuatara daemon k runs" out) "~a" out)
            (true (search "line 2 failed" said) "~a" said)
            (false (search "ready" said) "~a" said))
          (is eql 0 (third (run "--stop=k"))))))))

(defun pinentry-curses-path ()
  "Where the pinentry asking in a terminal is, here or on the machine a container
runs on, or NIL."
  (find-if #'probe-file '("/usr/bin/pinentry-curses" "/run/host/usr/bin/pinentry-curses")))

(define-test (ending terminal-lent-to-pinentry)
  ;; SIGTERM while gpg-agent's pinentry asks in the terminal lent to it, for a passphrase: the editor ends at once,
  ;; and a daemon and its client too, the changes in the copy, the terminal given back once
  (if (not (and (tuatara.defaults::gpg-path) (pinentry-curses-path)))
      (skip "gpg or pinentry-curses is not installed here" (true nil))
      (with-test-directory (dir)
        (let ((image (make-editor-image dir)))
          (when (true (and image t) "the image made")
            (loop for (words name . options) in '(("an editor" "a/")
                                                  ("a daemon" "b/" "--client=k" "--start"))
                  do (lent-to-pinentry-and-ended words image (concatenate 'string (tuatara.io:native dir) name)
                                                 options)))))))

(defun lent-to-pinentry-and-ended (words image place options)
  "Test that the editor WORDS names, IMAGE started with OPTIONS on files in PLACE,
its terminal lent to a pinentry, ends well by SIGTERM."
  (let ((gnupg (concatenate 'string place "gnupg/")) (secret (concatenate 'string place "secret.gpg"))
        (pid (concatenate 'string place "pid")))
    (ensure-directories-exist gnupg)
    (sb-posix:chmod gnupg #o700)
    (put-file (concatenate 'string gnupg "gpg-agent.conf")
              (format nil "pinentry-program ~a~%" (pinentry-curses-path)))
    (with-environment-variable ("GNUPGHOME" gnupg)
      (unwind-protect
           (progn
             (uiop:run-program (list (tuatara.defaults::gpg-path) "--homedir" gnupg "--batch" "--pinentry-mode" "loopback"
                                     "--passphrase" "kea" "--output" secret
                                     "-c" (put-file (concatenate 'string place "s") "secret"))
                               :ignore-error-status t :error-output nil)
             (true (probe-file secret) "~a: encrypted" words)
             ;; the passphrase just given is not kept
             (uiop:run-program (list (tuatara.defaults::gpgconf-path) "--homedir" gnupg "--kill" "all")
                               :ignore-error-status t)
             (let ((editor (start-client-in-terminal
                            image place options
                            `((setf tuatara-user:*gpg-passphrase-from* :terminal)
                              ,(changes-shown-form
                                `(with-open-file (out ,pid :direction :output :if-exists :supersede)
                                   (print (sb-posix:getpid) out)))))))
               (when editor
                 (type-in-terminal editor "itext ")
                 (true (wait-until (lambda () (probe-file pid)) 20) "~a: typed" words)
                 (type-in-terminal editor (format nil "~c~c~a~c" (code-char 24) (code-char 6) secret #\Return))
                 (true (wait-until (lambda () (search "Passphrase" (editor-text editor))) 20)
                       "~a: asked by the pinentry: ~a" words (editor-text editor))
                 (sleep 1)
                 (let ((editor-pid (parse-integer (string-trim '(#\Space #\Newline) (file-text pid))))
                       (began (get-internal-real-time)))
                   (when options (sb-posix:kill editor-pid sb-unix:sigterm))
                   (multiple-value-bind (code copy text) (ended-by editor (if options 0 sb-unix:sigterm))
                     (is eql (if options 1 0) code "~a: ~a" words text)
                     (is equal "text kept" copy "~a" words)
                     (true (search (format nil "~c[?1049l" #\Esc) text) "~a: the terminal given back" words))
                   (true (wait-until (lambda () (not (probe-file (format nil "/proc/~d" editor-pid)))) 20)
                         "~a: gone" words)
                   (true (< (/ (- (get-internal-real-time) began) internal-time-units-per-second) 10)
                         "~a: at once" words)))))
        (dolist (what '("--kill" "--remove-socketdir"))
          (uiop:run-program (list* (tuatara.defaults::gpgconf-path) "--homedir" gnupg what
                                   (when (string= what "--kill") '("all")))
                            :ignore-error-status t))))))

(defun terminal-closed (editor)
  "Close EDITOR's terminal, as a terminal's window does when it is closed, and wait
until it has ended; its exit code, NIL when it did not in thirty seconds, the text
of its auto-saved copy, and the errors of its log."
  (let* ((process (editor-in-terminal-process editor)) (reader (editor-in-terminal-reader editor))
         (place (editor-in-terminal-directory editor)) (log (concatenate 'string place "cache/tuatara/stderr.log")))
    ;; a terminal still being read stays open
    (sb-thread:terminate-thread reader)
    (sb-thread:join-thread reader :timeout 10 :default nil)
    (close (sb-ext:process-pty process))
    (let ((ended (wait-until (lambda () (not (sb-ext:process-alive-p process))) 30)))
      (unless ended (sb-ext:process-kill process sb-unix:sigkill))
      (values (and ended (sb-ext:process-exit-code process))
              (let ((copies (directory (concatenate 'string place "state/tuatara/auto-save/*.*"))))
                (and copies (file-text (first copies))))
              (if (probe-file log)
                  (remove-if-not (lambda (line) (cl-ppcre:scan "(?i)unhandled|input/output error|^ *[0-9]+: \\(" line))
                                 (uiop:split-string (file-text log) :separator '(#\Newline)))
                  :no-log)))))

(define-test (ending terminal-closed-quietly)
  ;; the terminal's window is closed: the changes in the copy, exit code 0 as for a hang-up, and no error in the log
  (with-test-directory (dir)
    (let ((image (make-editor-image dir)))
      (true image "the image made")
      (when image
        (let ((editor (start-editor-in-terminal
                       image (namestring (ensure-directories-exist (merge-pathnames "e/" dir))))))
          (when editor
            (type-in-terminal editor "itext ")
            (true (wait-until (lambda () (search "text" (editor-text editor))) 10) "typed")
            (sleep 3/2)
            (multiple-value-bind (code copy errors) (terminal-closed editor)
              (is eql 0 code)
              (is equal "text kept" copy)
              (is equal '() errors))))))))

(define-test (ending output-that-fails-is-told)
  ;; what was said and cannot be written is told, and gives exit code 1, but where the terminal is gone
  (flet ((ended (path code)
           (let ((said (make-string-output-stream)) (out (open path :direction :output :if-exists :append)))
             (unwind-protect
                  (progn (write-string "said" out)
                         (list (let ((*error-output* said))
                                 (tuatara.program::code-once-said code :stream out :fd (sb-sys:fd-stream-fd out)))
                               (plusp (length (get-output-stream-string said)))))
               (ignore-errors (close out :abort t))))))
    (is equal '(1 t) (ended "/dev/full" 0))
    (is equal '(3 t) (ended "/dev/full" 3))
    (is equal '(0 nil) (ended "/dev/null" 0))))

(define-test (ending every-question-is-given-up-as-the-editor-ends)
  ;; whatever asks: given up at once with the keys that would answer it typed already; asked as ever before
  (flet ((asked (ending)
           (let ((answers '()))
             (loop for (ask . keys) in `((,(lambda () (tuatara.command:read-string "Name: ")) . "a RET")
                                         (,(lambda () (tuatara.command:read-password "Passphrase: ")) . "a RET")
                                         (,(lambda () (tuatara.command:yes-or-no-p* "Write it?")) . "y e s RET")
                                         (,(lambda () (tuatara.command:y-or-n-p* "Stop it?")) . "y")
                                         (,(lambda () (tuatara.command:read-key "A key: ")) . "y"))
                   do (auto-save-session
                       (list (let ((ask ask))
                               (lambda ()
                                 (push (handler-case (let ((tuatara.command:*ending-under-way* ending))
                                                       (and (funcall ask) t))
                                         (tuatara.runtime:quit () :given-up))
                                       answers)))
                             keys)))
             answers)))
    (is equal '(t t t t t) (asked nil))
    (is equal '(:given-up :given-up :given-up :given-up :given-up) (asked t))))

(define-test (ending copies-leave-time-for-the-saves)
  ;; at a closed terminal the copies get half of the time for copies and saves at most, less when little is left of
  ;; the whole; as long as ever while there is no time to end by
  (let ((given '()) (tuatara.defaults::*changes-answered-for* nil))
    (flet ((given-with (left)
             (let ((tuatara.defaults::*editor-end* (and left (tuatara.defaults::make-editor-end))))
               (with-functions-replaced ((tuatara.defaults::guard-leaving
                                          (lambda (end &rest rest)
                                            (declare (ignore rest))
                                            (setf (tuatara.defaults::editor-end-until end)
                                                  (tuatara.runtime:deadline-in left))))
                                         (tuatara.defaults::auto-save-at-exit
                                          (lambda (editor &key seconds)
                                            (declare (ignore editor))
                                            (push seconds given)
                                            '()))
                                         (tuatara.defaults::end-saves-unasked (constantly nil))
                                         (tuatara.defaults::say-changes-lost (constantly nil)))
                 (tuatara.defaults::changes-at-exit nil)
                 (first given)))))
      (is = 11 (given-with 35))
      (true (<= 1 (given-with 10) 2))
      (is = 1/2 (given-with 3))
      (is eql tuatara.defaults::*auto-save-wait* (given-with nil)))))

(define-test (ending nothing-asked-from-a-thread-is-waited-for-as-the-editor-ends)
  ;; what ssh asks, or any thread, gives NIL at once: no one will answer
  (with-functions-replaced ((tuatara.command:defer-action (constantly nil)))
    (let* ((end (tuatara.defaults::make-editor-end)) (before tuatara.defaults::*editor-end*)
           (thread nil))
      (setf (tuatara.defaults::editor-end-begun end) t)
      (unwind-protect
           (progn
             ;; for every thread
             (setf (sb-ext:symbol-global-value 'tuatara.defaults::*editor-end*) end
                   thread (sb-thread:make-thread
                           (lambda ()
                             (let ((tuatara.command::*running-editor* (cons nil (sb-thread:main-thread))))
                               (list :gave (tuatara.defaults::ask-on-editor (constantly :answer)))))))
             (is equal '(:gave nil) (sb-thread:join-thread thread :timeout 5 :default :still-waiting)))
        (setf (sb-ext:symbol-global-value 'tuatara.defaults::*editor-end*) before)
        (ignore-errors (sb-thread:terminate-thread thread))))))

(define-test (ending an-exit-function-cannot-ask)
  ;; its question is given up with no key read for it, and those after it run
  (let* ((ran '())
         (tuatara.command:*exit-functions*
           (list (lambda (editor)
                   (declare (ignore editor))
                   (setf ran '())
                   (tuatara.command:y-or-n-p* "Leave this?")
                   (push :answered ran))
                 (lambda (editor) (declare (ignore editor)) (push :last ran)))))
    (sb-int:encapsulate 'tuatara.frontend:frontend-read-event 'noted
                        (lambda (read frontend) (push :read ran) (funcall read frontend)))
    (unwind-protect (tuatara.command:run-editor (tuatara.frontend.fake:make-fake-frontend :width 80 :height 10))
      (sb-int:unencapsulate 'tuatara.frontend:frontend-read-event 'noted))
    (is equal '(:last) ran)))

(define-test (ending cut-short-says-what-is-not-done)
  ;; what the editor was at, and the saves that still ran, one of another machine's file told apart
  (let ((end (tuatara.defaults::make-editor-end)) (tuatara.defaults::*daemon* nil))
    (is string= "Tuatara ran out of time and is ended; what follows that is not done"
        (tuatara.defaults::time-up-words end))
    (let ((tuatara.defaults::*editor-end* end)) (tuatara.defaults::note-ending "waiting for the saves"))
    (with-functions-replaced ((tuatara.defaults::saves-running-words (constantly "a.txt")))
      (is string= (format nil "Tuatara ran out of time and is ended while waiting for the saves; what follows that is ~
                               not done. Cut short: a.txt")
          (tuatara.defaults::time-up-words end)))))

(define-test (ending terminal-refused-when-it-cannot-show)
  ;; a terminal whose type is not set, not known here, or that cannot move its cursor: exit code 2, and what to do
  (flet ((ended (term &rest arguments)
           (with-environment-variable ("TERM" term)
             (with-functions-replaced ((tuatara.program::keyboard-available-p (constantly t))
                                       (tuatara.program::window-wanted-p (constantly nil))
                                       (tuatara.program::run-instance (constantly :shown)))
               (let* ((said (make-string-output-stream))
                      (code (let ((*error-output* said)) (tuatara.program:main arguments))))
                 (list code (get-output-stream-string said)))))))
    (loop for (term why) in '(("dumb" "this terminal cannot move its cursor (TERM is dumb)")
                              ("" "TERM is not set")
                              ("no-such-terminal" "no description of this terminal is installed"))
          do (destructuring-bind (code said) (ended term)
               (is eql 2 code term)
               (true (search why said) "~a: ~a" term said)
               (true (search "TERM=xterm-256color tuatara" said) "~a: ~a" term said)))
    (is equal '(:shown "") (ended "xterm-256color"))
    (with-environment-variable ("TERM" "dumb")
      (false (tuatara.program::terminal-refused-p '(:gui t)) "a window needs no terminal"))))
