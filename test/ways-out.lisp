;;;; test/ways-out.lisp --- A secret is in nothing the editor keeps, whatever fails while it is at hand.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; An editor of its own, in a terminal, with debug mode on, holds a made-up
;;;; secret: the value of a variable marked secret, a passphrase typed, or the
;;;; text of a decrypted buffer. Its init file (*WAYS-OUT-FORMS*) makes things
;;;; fail all over the editor with the secret in the error's words and in what
;;;; the calls were given. Then every buffer and every file it left is
;;;; searched: the secret is in none, and each failure was told, so that the
;;;; test does not pass by nothing having happened. A new place that keeps
;;;; something is searched without being named here; a new kind of work that
;;;; can fail is added to *WAYS-OUT-FORMS* and *WAYS-OUT-PLACES*.

(in-package #:tuatara.tests)

(define-test ways-out
  :description "A secret at hand (a marked variable's value, a passphrase, a decrypted text) is in no buffer, log or file the
editor keeps, though a command, a job, a thread, a hook, the drawing, a window's callback, the init file, a package, a
program, Lisp evaluated and the ending fail with it, each failure told.")

(defparameter *ways-out-secret* "kea-nest under the moss 4417"
  "The secret looked for: made up, long enough to be looked for, with a blank in it.")

(defparameter *ways-out-forms* "
;; the probes: each a kind of error of its own, its words and its call holding the secret
(define-condition probe-met (error) ((text :initarg :text :reader probe-text))
  (:report (lambda (condition stream)
             (format stream \"~(~a~) met ~a\" (type-of condition) (probe-text condition)))))
(macrolet ((kinds (&rest names)
             `(progn ,@(loop for name in names collect `(define-condition ,name (probe-met) ())))))
  (kinds probe-init probe-package probe-command probe-job probe-thread probe-hook probe-drawing probe-callback
         probe-eval probe-exit probe-unhandled))
(declaim (notinline probe-fail))
(defun probe-fail (kind text)
  (error kind :text text)
  (length text))

(defvar *probe-buffer* nil)
(defvar *probe-draw* nil)
(defvar *probe-jobs* '())

(defun probe-hook-function (text) (probe-fail 'probe-hook text))
(sb-int:encapsulate 'tuatara.command:redisplay 'probe
                    (lambda (function &rest arguments)
                      (if (shiftf *probe-draw* nil)
                          ;; as REDISPLAY has it at hand itself
                          (let ((tuatara.runtime:*secret-at-hand* (or tuatara.runtime:*secret-at-hand*
                                                                      (and (eq *probe-kind* :buffer) t))))
                            (probe-fail 'probe-drawing *probe-text*))
                          (apply function arguments))))
(tuatara.frontend.gtk::define-callback probe-window-callback :boolean ((data :pointer))
  (declare (ignore data))
  (probe-fail 'probe-callback *probe-text*))

(defun probe-everywhere (buffer)
  (let ((text (copy-seq *probe-text*)))
    (setf *probe-draw* (not (eq *probe-kind* :passphrase)))
    (tuatara.runtime:run-hook (list 'probe-hook-function) text)
    (sb-thread:join-thread (tuatara.runtime:make-guarded-thread (lambda () (probe-fail 'probe-thread text))
                                                                :name (format nil \"probe ~a\" text))
                           :default nil)
    (tuatara.defaults::work-later buffer (format nil \"looking for ~a\" text)
                                  (lambda () (probe-fail 'probe-job text)) #'identity)
    ;; one that goes on, for the list of jobs
    (tuatara.defaults::work-later buffer (format nil \"waiting for ~a\" text) (lambda () (sleep 15)) #'identity)
    (sb-alien:alien-funcall
     (sb-alien:sap-alien (tuatara.gtk:callback probe-window-callback)
                         (function (sb-alien:boolean 32) sb-sys:system-area-pointer))
     (sb-sys:int-sap 0))
    (multiple-value-bind (output outcome said)
        (tuatara.io:sandbox-run \"sh\" (list \"-c\" \"echo \\\"$1\\\" >&2; exit 3\" \"sh\" text))
      (declare (ignore output))
      (message \"probe-program ~a: ~a\" outcome said)
      (tuatara.runtime:debug-report :probe \"probe-program-ran ~(~a~)\" outcome))
    (tuatara.runtime:debug-report :probe \"probe-report ~a ~s ~{~a~}\" text (list text) (list text text))
    (message \"probe-message ~a\" text)
    (message \"probe-lines ~a\" (format nil \"~a~%~a\" text text))
    (tuatara.command:log-message (format nil \"probe-log ~a\" text))
    (when (eq *probe-kind* :variable)
      ;; what is never said of a passphrase or a decrypted text
      (tuatara.defaults::notify \"probe-note\" text :desktop nil)
      (tuatara.defaults::say-ending \"probe-ending ~a\" text))
    (tuatara.defaults::evaluate-and-report buffer \"(probe-fail 'probe-eval (copy-seq *probe-text*))\")
    (probe-fail 'probe-command text)))

(define-command probe-open ()
  \"Go to the buffer the probes work in.\"
  (setf *probe-buffer* (make-buffer \"probed\" :text (if (eq *probe-kind* :buffer) *probe-text* \"plain\")))
  (when (eq *probe-kind* :buffer)
    (setf (tuatara.io:buffer-plaintext-p *probe-buffer*) t))
  (tuatara.command:show-buffer *probe-buffer*))

(define-command probe-run ()
  \"Fail everywhere.\"
  (if (eq *probe-kind* :passphrase)
      ;; drawn as the question is shown
      (let ((typed (progn (setf *probe-draw* t)
                          (tuatara.command:read-password \"Probe: \"))))
        (unless (string= typed *probe-text*) (error \"The passphrase was not typed whole\"))
        (let ((tuatara.runtime:*secret-at-hand* t))
          (probe-everywhere *probe-buffer*)))
      (probe-everywhere *probe-buffer*)))

(define-command probe-keep ()
  \"Write every buffer but the one probed in the directory kept/, then go back there.\"
  (dolist (buffer tuatara.buffer:*buffers*)
    (unless (eq buffer *probe-buffer*)
      (with-open-file (out (format nil \"~akept/~a\" *probe-place*
                                   (substitute #\\- #\\/ (remove #\\* (tuatara.buffer:buffer-name buffer))))
                           :direction :output :if-exists :append :if-does-not-exist :create)
        (write-line (tuatara.buffer:buffer-string buffer) out))))
  (with-open-file (out (format nil \"~akept/keys\" *probe-place*) :direction :output :if-exists :supersede)
    (write-line (tuatara.defaults::recorded-keys-text tuatara.defaults::*last-recorded-keys*) out))
  (tuatara.command:show-buffer *probe-buffer*)
  (with-open-file (out (format nil \"~akept/done\" *probe-place*) :direction :output :if-exists :supersede)
    (write-line \"done\" out)))

(define-command probe-unhandled ()
  \"End the editor by an error on a thread nothing guards.\"
  (let ((secret tuatara.runtime:*secret-at-hand*) (text (copy-seq *probe-text*)))
    (sb-thread:make-thread (lambda ()
                             (let ((tuatara.runtime:*secret-at-hand* (or secret (eq *probe-kind* :passphrase))))
                               (probe-fail 'probe-unhandled text)))
                           :name \"probe unguarded\")))

(define-command probe-stuck ()
  \"Hold the editor's thread for good.\"
  (sb-thread:make-thread (lambda () (sleep 100)) :name (format nil \"probe-stuck ~a\" *probe-text*))
  (labels ((held (text) (sleep 100) (length text)))
    (declare (notinline held))
    (held (copy-seq *probe-text*))))

(push (lambda (editor) (declare (ignore editor)) (probe-fail 'probe-exit (copy-seq *probe-text*)))
      tuatara.command:*exit-functions*)
"
  "What the init file of an editor probed for ways out holds, after the kind of
secret (*PROBE-KIND*), its text (*PROBE-TEXT*) and where the editor's files are
\(*PROBE-PLACE*).")

(defparameter *ways-out-places*
  '("probe-command" "probe-job" "probe-thread" "probe-hook" "probe-drawing" "probe-eval")
  "The kinds of error that are told whatever the secret is, of those *WAYS-OUT-FORMS* makes.")

(defun ways-out-init (place kind)
  "The text of the init file of an editor whose files are in PLACE, a native name, holding a secret of KIND, :VARIABLE,
:PASSPHRASE or :BUFFER. The secret stands in it backwards, so that what quotes the file does not hold it."
  (format nil "(in-package :tuatara-user)
~{~s~%~}~a
~@[~a~]"
          `((defvar *probe-place* ,place)
            (defvar *probe-kind* ,kind)
            (defvar *probe-text* (reverse ,(reverse *ways-out-secret*)))
            (defvar *probe-value* nil)
            (setf *debug-mode* t *backtrace-on-error* t *package-ask-before-loading* nil))
          *ways-out-forms*
          ;; what an init file and a package hold is in a variable: a passphrase or a decrypted text is not there yet
          (when (eq kind :variable)
            (format nil "(mark-secret '*probe-value*)~%(setf *probe-value* *probe-text*)~%~
                         (load-package \"probe-package\" :source ~s)~%(probe-fail 'probe-init (copy-seq *probe-text*))~%"
                    (concatenate 'string place "packages/probe-package/")))))

(defun files-under (directories)
  "The files in DIRECTORIES, native names, and in those in them."
  (remove-if-not (lambda (path) (uiop:file-exists-p (sb-ext:parse-native-namestring path)))
                 (uiop:run-program (list* "find" (append directories '("-type" "f"))) :output :lines
                                                                                    :ignore-error-status t)))

(defun ways-out-leaks (directories)
  "The lines holding the secret in the files of DIRECTORIES (FILES-UNDER), or
half of it, as where it was cut short: each with the file's name before it."
  (loop with parts = (list "kea-nest" "the moss")
        for path in (files-under directories)
        append (loop for line in (uiop:split-string
                                  (alexandria:read-file-into-string (sb-ext:parse-native-namestring path)
                                                                    :external-format :latin-1)
                                  :separator '(#\Newline))
                     when (some (lambda (part) (search part line)) parts)
                       collect (format nil "~a: ~a" path (subseq line 0 (min 300 (length line)))))))

(defun ways-out-run (image place kind end)
  "Start IMAGE (MAKE-EDITOR-IMAGE) in PLACE, a new directory, as an editor holding a secret of KIND (WAYS-OUT-INIT),
have it fail everywhere and end by END, a function of the EDITOR-IN-TERMINAL; what it wrote on its terminal, or NIL and a
failure when it did not go through."
  (dolist (name '("kept/" "packages/probe-package/"))
    (ensure-directories-exist (concatenate 'string place name)))
  (put-file (concatenate 'string place "packages/probe-package/probe-package.lisp")
            (format nil "(in-package :tuatara-user)~%(probe-fail 'probe-package (copy-seq *probe-text*))~%"))
  (put-file (concatenate 'string place "init.lisp") (ways-out-init place kind))
  (let ((editor (start-editor-in-terminal
                 image place `(setf tuatara.defaults:*config-file* ,(concatenate 'string place "init.lisp")
                                    tuatara.defaults::*unheard-seconds* 1 tuatara.defaults::*leaving-seconds* 6))))
    (when editor
      (flet ((command (name) (type-in-terminal editor (format nil "~cx~a~c" (code-char 27) name #\Return))
               (sleep 1/2))
             (shown (text) (wait-until (lambda () (search text (editor-text editor))) 20)))
        (sleep 1)
        (command "probe-open")
        (command "start-recording-keys")
        (command "probe-run")
        (when (eq kind :passphrase)
          (true (shown "Probe: ") "the passphrase asked for")
          (type-in-terminal editor (format nil "~a~c" *ways-out-secret* #\Return)))
        ;; the job that fails is taken in
        (sleep 2)
        (command "stop-recording-keys")
        (command "jobs-manager")
        (command "probe-keep")
        (prog1 (true (wait-until (lambda () (probe-file (concatenate 'string place "kept/done"))) 20)
                     "~(~a~): gone through: ~a" kind (editor-text editor))
          (funcall end editor))))))

(defun check-ways-out (image dir kind end &rest more)
  "Have IMAGE hold a secret of KIND and fail everywhere (WAYS-OUT-RUN) in a directory of DIR, ending by END: the secret is
in no file it left and no buffer, and each failure, those of MORE too, is told in the logs: with (secret) in its place when
it is a variable's, else by its kind alone."
  (let ((place (namestring (ensure-directories-exist (merge-pathnames (format nil "~(~a~)/" kind) dir)))))
    (when (ways-out-run image place kind end)
      (flet ((place (name) (concatenate 'string place name)))
        (is equal '() (ways-out-leaks (mapcar #'place '("kept" "state" "cache" "data" "home" "run" "tmp"))) "~(~a~)" kind)
        (let ((told (format nil "~{~a~%~}" (mapcar (lambda (path)
                                                     (file-text (sb-ext:parse-native-namestring path)))
                                                   (files-under (list (place "kept") (place "cache/tuatara/debug.log")
                                                                      (place "cache/tuatara/stderr.log")))))))
          (dolist (name (append *ways-out-places* more))
            (true (cl-ppcre:scan (if (eq kind :variable)
                                     (format nil "~a[^\\n]{0,20}\\(secret\\)" name)
                                     (format nil "(?m)~a$|~:*~a[^-a-z]" name))
                                 told)
                  "~(~a~): ~a told" kind name))
          (true (probe-file (place "cache/tuatara/debug.log")) "~(~a~): a debug log" kind)
          (true (search "the window's probe-window-callback failed: a probe-callback" (file-text (place "cache/tuatara/stderr.log")))
                "~(~a~): the callback in the error log" kind)
          (values told (file-text (place "cache/tuatara/stderr.log"))))))))

(define-test (ways-out secret-cut-short-is-not-told)
  ;; a passphrase of several words in a text that is cut, to a width, a number of characters or its first line, before
  ;; it is said: none of its words is left, wherever in it the cut falls
  (let* ((*shown-probe* "kea nest under the moss and behind the old rain barrel, where nobody looks")
         (tuatara.runtime::*secret-variables* '(*shown-probe*)) (lines (format nil "kea nest ~%under the moss")))
    (flet ((padded (most cut)
             (concatenate 'string (make-string (max 0 (- most cut)) :initial-element #\x) " " *shown-probe*)))
      (loop
        for (name most tell) in
        `(("what was evaluated" 60 tuatara.defaults::expression-summary)
          ("a value" 201 ,(lambda (text) (tuatara.defaults::format-values (list text) :told t)))
          ("a value, in a list" 201
           ,(lambda (text) (tuatara.defaults::format-values (list (list 1 text) text) :told t)))
          ("a value beside a completion" 60 tuatara.defaults::lisp-completion-value-preview)
          ("the calls of a backtrace" 220 ; its function's name is before it
           ,(lambda (text)
              (labels ((held (text)
                         (prog1 (format nil "~{~a~%~}" (tuatara.runtime:backtrace-lines :count 4)) (length text))))
                (declare (notinline held))
                (held text))))
          ("a notification" ,tuatara.defaults::*notification-columns* tuatara.defaults::notification-text)
          ("a program that failed" 300
           ,(lambda (text) (tuatara.command:sandbox-outcome-words :failed text :label "sort")))
          ("a server's program" 200 tuatara.defaults::server-said-shown)
          ("a language server" 300 tuatara.lsp::short-failure-words)
          ("compiling a package" 240
           ,(lambda (text) (tuatara.packages::compile-failure-words (format nil "; caught ERROR:~%;   ~a" text))))
          ("a line of a sort" 60
           ,(lambda (text) (tuatara.defaults::line-preview (tuatara.text:string-octets text) 0 (length text))))
          ("a server's line" 300
           ,(lambda (text) (with-input-from-string (stream text) (tuatara.lsp::lsp-read-said-line stream))))
          ("a signer's name" 60 tuatara.defaults::signer-shown)
          ("a part of an evidence directory's entry" 150 tuatara.defaults::shortened-in-entry)
          ("any line said" 40 ,(lambda (text) (tuatara.display:shorten-told text 40))))
        do (loop for cut in '(0 5 12 24 40 70)
                 for told = (funcall tell (padded most cut))
                 do (false (cl-ppcre:scan "kea|nest|under|moss" told) "~a, cut after ~d: ~a" name cut told)
                    (true (plusp (length told)) "~a" name))
           (let ((told (funcall tell (format nil "xxxx ~a" *shown-probe*))))
             (true (search "xxxx" told) "~a, not cut: ~a" name told)
             (false (search "kea" told) "~a, not cut: ~a" name told))))
    ;; one of several lines, where the first line alone is said, or the lines are joined or trimmed
    (let ((*shown-probe* lines))
      (loop for (name tell) in
            `(("a program that failed"
               ,(lambda (text) (tuatara.command:sandbox-outcome-words :failed text :label "sort")))
              ("a language server" tuatara.lsp::short-failure-words)
              ("a server's program" tuatara.defaults::server-said-shown)
              ("what was evaluated" tuatara.defaults::expression-summary)
              ("an archive's program" tuatara.defaults::archive-said-words))
            for told = (funcall tell (format nil "bad key ~a here" lines))
            do (false (cl-ppcre:scan "kea|under" told) "~a: ~a" name told)))
    ;; with a control character in it, written out before it is looked for
    (let ((*shown-probe* (format nil "kea nest~cunder the moss" #\Tab)))
      (is string= "(secret)" (tuatara.display:shorten-told (tuatara.display:escape-controls *shown-probe*) 40)))
    ;; with a quote in it too, printed and then written out
    (let ((*shown-probe* (format nil "kea \"nest~cunder the moss" #\Tab)))
      (is string= "\"(secret)\"" (tuatara.display:shorten-told (tuatara.display:escape-controls
                                                               (prin1-to-string *shown-probe*))
                                                              40)))
    ;; longer than all of what is read of a line to be shown
    (let* ((*shown-probe* (format nil "~{kea~d~^ ~}" (alexandria:iota 60))) (line (format nil "1 ~a" *shown-probe*)))
      (is string= "1 (secret)" (tuatara.defaults::line-preview (tuatara.text:string-octets line) 0 (length line))))
    ;; two secrets in one text, both long, the second across the cut: no start of the second is left
    (let ((*shown-probe* (list (format nil "~{pukeko~d~^ ~}" (alexandria:iota 30))
                               (format nil "kea nest under the moss~{ ~d~}" (alexandria:iota 60 :start 10)))))
      (flet ((told (text most)
               (tuatara.runtime:told-start most (lambda (most) (subseq text 0 (min most (length text)))))))
        (loop with text = (format nil "~a and ~{~a ~}" (first *shown-probe*)
                                     (loop repeat 5 collect (second *shown-probe*)))
              for most from 1 to 400
              for told = (told text most)
              do (when (cl-ppcre:scan "ke|ne|un|mo|puk|[0-9]" (cl-ppcre:regex-replace-all "\\(secret\\)" told ""))
                   (false told "first ~d characters" most)))
        ;; and what is no secret is there when it fits
        (is string= "bad (secret) here" (told (format nil "bad ~a here" (second *shown-probe*)) 40))))
    ;; put in a text, a value is as it is
    (is string= (prin1-to-string *shown-probe*) (tuatara.defaults::format-values (list *shown-probe*)))))

(define-test (ways-out secret-cut-short-is-not-kept)
  ;; given to its variable at M-:, stepped to in a list of places: *Messages* has none of its words
  (let* ((*shown-probe* "kea nest under the moss and behind the old rain barrel, where nobody looks")
         (tuatara.runtime::*secret-variables* '(*shown-probe*))
         (messages (tuatara.buffer:find-buffer "*Messages*"))
         (before (sb-ext:symbol-global-value '*shown-probe*)))
    (when messages (tuatara.buffer:kill-buffer messages))
    (run-keys (list (lambda ()
                      (let ((buffer (tuatara.command:current-buffer)))
                        (tuatara.defaults::evaluate-and-report
                         buffer (format nil "(setf tuatara.tests::*shown-probe* ~s)" *shown-probe*) :typed t)
                        (tuatara.defaults::evaluate-and-report
                         buffer "(list (make-string 150 :initial-element #\\x) tuatara.tests::*shown-probe*)"
                         :typed t))))
              :width 200)
    ;; set by the thread the evaluation ran on
    (setf (sb-ext:symbol-global-value '*shown-probe*) before)
    (let* ((buffer (tuatara.buffer:find-buffer "*Messages*")) (text (tuatara.buffer:buffer-string buffer)))
      (is = 2 (cl-ppcre:count-matches "=>" text) "~a" text)
      (true (search "(secret)" text))
      (false (cl-ppcre:scan "kea|nest|under|moss" text) "~a" text))))

(define-test (ways-out secret-said-in-part-line-by-line)
  ;; a secret kept with blanks and line ends around it, and one of several lines said without some of them, set in, or
  ;; after a word on each line: not told, while what every key has stays as it is
  (flet ((said (text) (tuatara.runtime:secrets-hidden text)))
    (let* ((*shown-probe* (format nil " kea-nest-under-moss~c~%" #\Return))
           (tuatara.runtime::*secret-variables* '(*shown-probe*)))
      (is string= "the password (secret) is wrong" (said "the password kea-nest-under-moss is wrong"))
      ;; nor shown by the variables that keep what is looked for
      (do-symbols (symbol :tuatara.runtime)
        (when (and (boundp symbol) (eq (symbol-package symbol) (find-package :tuatara.runtime))
                   (search "kea-nest" (let ((*print-circle* t)) (prin1-to-string (symbol-value symbol)))))
          (false symbol "~a shows it" symbol)))
      (is string= "the password (secret) is wrong"
          (tuatara.display:shorten-told "the password kea-nest-under-moss is wrong" 60))
      ;; changed in place, looked for as it is now
      (replace *shown-probe* " tui-nest")
      (is string= "the password (secret) is wrong" (said "the password tui-nest-under-moss is wrong")))
    (let* ((begin "-----BEGIN PRIVATE KEY-----") (end "-----END PRIVATE KEY-----")
           (lines (loop for i below 50 collect (format nil "kea~2,'0dnest~a" i (make-string 55 :initial-element #\Q))))
           (*shown-probe* (format nil "~a~%~{  ~a~%~}~a~%" begin lines end))
           (tuatara.runtime::*secret-variables* '(*shown-probe*)))
      (is string= "(secret)" (string-trim '(#\Newline) (said *shown-probe*)))
      ;; its start fallen off, its blanks gone, a word before each
      (is string= (format nil "~{~a~%~}~a" (loop repeat 20 collect "remote: (secret)") end)
          (said (format nil "~{remote: ~a~%~}~a" (last lines 20) end)))
      ;; what every key has, by itself
      (is string= (format nil "no ~a in it" begin) (said (format nil "no ~a in it" begin)))
      (is string= "Reading a private key" (said "Reading a private key"))
      ;; a language server's last lines, fewer than the key has
      (let ((server (tuatara.lsp::make-lsp-server "kea" '("true") "/tmp/" 'python nil nil)))
        (with-input-from-string (stream *shown-probe*)
          (loop for line = (tuatara.lsp::lsp-read-said-line stream)
                while line
                do (setf (values (tuatara.lsp::lsp-server-said server) (tuatara.lsp::lsp-server-said-count server))
                         (tuatara.lsp::push-capped line (tuatara.lsp::lsp-server-said server)
                                                   (tuatara.lsp::lsp-server-said-count server) 20))))
        (true (plusp (length (tuatara.lsp::lsp-said server))))
        (false (find-if (lambda (line) (search "nest" line)) (tuatara.lsp::lsp-said server)))))))

(define-test (ways-out secret-in-a-report-of-sums)
  ;; a report has a file's name whole, as evidence; what an error said of the file is without the secret, and so is what
  ;; is said of the work itself
  (with-test-directory (dir)
    (let* ((*shown-probe* *ways-out-secret*) (tuatara.runtime::*secret-variables* '(*shown-probe*))
           (path (tuatara.io:native (put-file (merge-pathnames *ways-out-secret* dir) "x")))
           (job (tuatara.defaults::file-sums-job-for nil (list path))))
      (sb-posix:chmod path 0)
      (tuatara.defaults::work-out-file-sums job)
      (let ((lines (uiop:split-string (report-text (tuatara.defaults::file-sums-job-report job))
                                      :separator '(#\Newline))))
        (true (member (format nil "Name: ~a" *ways-out-secret*) lines :test #'string=))
        (let ((note (find-if (lambda (line) (uiop:string-prefix-p "  Note: " line)) lines)))
          (true (search "(secret)" note) "~a" note)
          (false (search "kea" note) "~a" note))))
    (let* ((*shown-probe* "the evidence") (tuatara.runtime::*secret-variables* '(*shown-probe*))
           (job (start-filing-job (tuatara.io:native dir))))
      (is equal '("summing (secret)")
          (mapcar (lambda (words) (subseq words (search "summing" words)))
                  (said-at-the-end (lambda ()
                                     (setf tuatara.defaults::*jobs-not-waited-for* (list job))
                                     (tuatara.defaults::say-jobs-not-waited-for)))))
      (tuatara.runtime:job-stop job)
      (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil)
      (tuatara.runtime:forget-job job)
      (forget-reports-not-shown))))

(define-test (ways-out secret-of-several-lines-is-not-told)
  ;; a key of several lines, in what a program or an evaluation wrote, taken line by line: none of its lines is told
  (let* ((*shown-probe* (format nil "a key: kea~%nest under~%the moss~%its end, kea"))
         (tuatara.runtime::*secret-variables* '(*shown-probe*))
         (said (format nil "error: bad key ~a here~%corrupt, last" *shown-probe*))
         (messages (tuatara.buffer:find-buffer "*Messages*")))
    (flet ((told-without-it (name told)
             (true (plusp (length told)) "~a" name)
             (false (cl-ppcre:scan "kea|nest|moss" told) "~a: ~a" name told)))
      (told-without-it "git" (tuatara.git:git-failure-words "push" said))
      (told-without-it "a picture's program"
                       (tuatara.defaults::picture-damage-words (format nil "~a corrupt" *shown-probe*)))
      (with-test-directory (dir)
        (let ((script (format nil "printf '%s\\n' '~a' >&2; exit 1" said)))
          (with-functions-replaced ((tuatara.defaults::gpg-path (constantly "/bin/sh"))
                                    (tuatara.defaults::refuse-gpg-options (constantly nil))
                                    (tuatara.defaults::gpg-command
                                     (lambda (&rest more) (declare (ignore more)) (list "/bin/sh" "-c" script)))
                                    (tuatara.packages::package-cache
                                     (lambda (&rest more) (declare (ignore more)) (namestring dir)))
                                    (tuatara.packages::package-compiler-command
                                     (lambda () (list "/bin/sh" "-c" script))))
            (told-without-it "gpg" (nth-value 3 (tuatara.defaults::gpg-run '("--version") :asker :agent)))
            (with-functions-replaced ((tuatara.packages::carried-key-refusal (constantly nil)))
              (told-without-it "the import of the packages' key"
                               (handler-case (progn (tuatara.packages::import-carried-key (list nil)) "")
                                 (tuatara.runtime:refusal (e) (tuatara.runtime:failure-words e :said t)))))
            (with-messages-said (told)
              (tuatara.packages::compile-package-apart (tuatara.packages::make-program-fetch nil nil nil)
                                                       (namestring dir) "probe" nil)
              (told-without-it "a package compiled apart" (told))))))
      (when messages (tuatara.buffer:kill-buffer messages))
      (run-keys (list (lambda ()
                        (tuatara.defaults::evaluate-and-report
                         (tuatara.command:current-buffer)
                         ;; evaluated on a thread of its own, which does not see the value bound here
                         (format nil "(progn (format t \"one~~%~~a~~%two\" ~s) 1)" *shown-probe*) :typed t)))
                :width 200)
      (let ((text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))))
        (true (search "(secret)" text) "~a" text)
        (told-without-it "what an evaluation printed" text)))))

(define-test (ways-out job-waiting-its-turn-tells-no-secret)
  ;; what the list of jobs and the debug log say of it: in a decrypted buffer its kind alone, elsewhere its words
  ;; without what a marked variable holds
  (let ((*shown-probe* *ways-out-secret*) (tuatara.runtime::*secret-variables* '(*shown-probe*)))
    (with-test-buffer (buffer "queued")
      (let ((job (tuatara.defaults::make-queued-job buffer (format nil "Replacing ~a with x" *ways-out-secret*)
                                                    (lambda (&rest offsets) offsets) '() (constantly '()) nil nil)))
        (is string= "Replacing (secret) with x" (tuatara.defaults::queued-job-told job))
        (setf (tuatara.io:buffer-plaintext-p buffer) t)
        (is string= "Work on secret text" (tuatara.defaults::queued-job-told job))))))

(define-test (ways-out work-on-files-with-a-password-tells-no-secret)
  ;; a file that could not be done while the password of an archive is at hand is told with the kind of the error alone,
  ;; one without a password with its words, a marked variable's text left out of the message; a refusal says why
  (flet ((left (passwords text)
           (with-functions-replaced ((tuatara.defaults::rimu-work-on-pair
                                      (lambda (&rest more) (declare (ignore more)) (error "bad password ~a" text))))
             (let ((operation (tuatara.defaults::make-rimu-operation :extract '(("/nowhere/a.zip" . "/nowhere/a"))
                                                                    nil nil)))
               (tuatara.defaults::rimu-operate operation '(("/nowhere/a.zip" . "/nowhere/a")) :passwords passwords)
               (format nil "~{~a~}" (tuatara.defaults::rimu-operation-failed operation))))))
    (is string= "a.zip: a simple-error" (left (list (cons "/nowhere/a.zip" *ways-out-secret*)) *ways-out-secret*))
    (is string= "a.zip: bad password moss" (left '() "moss"))
    (let ((*shown-probe* *ways-out-secret*) (tuatara.runtime::*secret-variables* '(*shown-probe*)))
      (with-messages-said (said)
        (tuatara.command:message "~a" (left '() *ways-out-secret*))
        (true (search "a.zip: bad password (secret)" (said)))
        (false (search *ways-out-secret* (said)))))))

(define-test (ways-out ending-tells-the-terminal-no-secret)
  ;; one with a control character in it too, which the terminal is given written out
  (let* ((*shown-probe* (format nil "~a~c~a" *ways-out-secret* (code-char 27) *ways-out-secret*))
         (tuatara.runtime::*secret-variables* '(*shown-probe*))
         (tuatara.defaults::*daemon* nil)
         (tuatara.defaults::*editor-end* (tuatara.defaults::make-editor-end))
         (written (with-output-to-string (*error-output*)
                    (tuatara.defaults::say-ending "Ended with ~a" *shown-probe*)
                    (tuatara.defaults::say-ending-in-terminal tuatara.defaults::*editor-end*))))
    (is = 2 (cl-ppcre:count-matches "Ended with \\(secret\\)" written))
    (false (search *ways-out-secret* written))))

(defmacro with-marked-secret (() &body body)
  "Run BODY with *WAYS-OUT-SECRET* the value of a variable marked secret."
  `(let ((*shown-probe* *ways-out-secret*) (tuatara.runtime::*secret-variables* '(*shown-probe*)))
     ,@body))

(define-test (ways-out thread-named-with-a-secret)
  ;; the thread's name is cut to its column in the debug log: the secret is looked for in it first
  (with-marked-secret ()
    (let ((line (tuatara.runtime:debug-report-line
                 (list tuatara.runtime::*debug-start* (format nil "tuatara p ~a" *ways-out-secret*) :probe "kiwi" 0))))
      (true (search " p (secret) " line) "~a" line)
      (true (search "kiwi" line) "~a" line))))

(define-test (ways-out question-shows-no-secret)
  ;; in the prompt, however it is asked and however long, and beside it; what is typed is seen and given back as it is
  (with-marked-secret ()
    (flet ((asked (ask keys)
             (multiple-value-bind (f editor answer)
                 (waiting-session (lambda (editor) (declare (ignore editor)) (funcall ask)) keys :width 100 :height 20)
               (declare (ignore editor))
               (true (tuatara.frontend.fake:fake-frame-showing f "(secret)"))
               (false (tuatara.frontend.fake:fake-frame-showing f "kea-nest"))
               (false (tuatara.frontend.fake:fake-frame-showing f "the moss"))
               answer))
           (words (control) (format nil control *ways-out-secret*)))
      (is eq t (asked (lambda () (tuatara.command:yes-or-no-p* (words "Kill ~a?"))) "y RET"))
      (is eq t (asked (lambda () (tuatara.command:y-or-n-p* (words "Kill ~a?"))) "y"))
      (is eq t (asked (lambda () (tuatara.command:yes-or-no-p* "Kill?" :details (list "One:" (words "  ~a, changed"))))
                      "y RET"))
      (is eq t (asked (lambda () (tuatara.command:yes-or-no-p* "Kill?" :details (words "~a, changed"))) "y RET"))
      ;; so long that it is cut
      (is string= "tui" (asked (lambda () (tuatara.command:read-string
                                           (format nil "Name for ~a~a: " *ways-out-secret*
                                                   (make-string 90 :initial-element #\x))))
                               "t u i RET")))
    (is string= *ways-out-secret*
        (nth-value 2 (waiting-session (lambda (editor)
                                        (declare (ignore editor))
                                        (tuatara.command:read-string "Name: "))
                                      (format nil "~a RET" (key-string *ways-out-secret*)))))))

(define-test (ways-out client-ends-with-no-secret)
  ;; the words a client is given as it ends, for the terminal it was started in
  (with-marked-secret ()
    (let ((given '()))
      (with-functions-replaced ((tuatara.frontend::put-text (lambda (box text most)
                                                              (declare (ignore box most))
                                                              (push text given))))
        (tuatara.frontend::put-exit (tuatara.frontend::make-outbox) 1 (format nil "Changed: ~a" *ways-out-secret*)))
      (is equal '("Changed: (secret)") given))))

(define-test (ways-out jobs-asked-about-tell-no-secret)
  ;; the jobs named in the question before a kill or an exit, and in the list of jobs, their buffer's name too
  (with-marked-secret ()
    (with-test-buffer (buffer *ways-out-secret*)
      (let* ((go-on (sb-thread:make-semaphore))
             (job (tuatara.defaults::work-later buffer (format nil "looking for ~a" *ways-out-secret*)
                                                (lambda () (sb-thread:wait-on-semaphore go-on :timeout 60))
                                                #'identity)))
        (unwind-protect
             (let ((told (format nil "~{~a~%~}" (tuatara.defaults::jobs-question-words (list job) 0))))
               (false (search "kea-nest" told) "~a" told)
               (true (search "looking for (secret)" told) "~a" told)
               (true (search "(secret):" told) "~a" told)
               ;; the job let go once the list is drawn, as the session waits for it
               (let ((f (run-keys (list "M-x j o b s - m a n a g e r RET" :tick
                                        (lambda () (sb-thread:signal-semaphore go-on)))
                                  :width 100 :height 20)))
                 (true (tuatara.frontend.fake:fake-frame-showing f "looking for (secret)"))
                 (false (tuatara.frontend.fake:fake-frame-showing f "kea-nest"))))
          (sb-thread:signal-semaphore go-on)
          (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil)
          (tuatara.runtime:forget-job job))))))

(define-test (ways-out encrypted-files-counted-as-the-editor-ends)
  ;; what every client may read, *Messages* and a daemon's log, counts encrypted files and names the others, whichever
  ;; way their saves ended
  (let ((plain (tuatara.buffer:make-buffer "notes.txt")) (kea (tuatara.buffer:make-buffer "kea-nest.gpg"))
        (moss (tuatara.buffer:make-buffer "the moss.gpg")))
    (unwind-protect
         (progn
           (dolist (buffer (list kea moss))
             (setf (tuatara.buffer:buffer-local buffer :encrypted) (list :symmetric t)))
           (is string= "notes.txt" (tuatara.defaults::buffers-told-to-all (list plain)))
           (is string= "an encrypted file" (tuatara.defaults::buffers-told-to-all (list kea)))
           (is string= "notes.txt and 2 encrypted files" (tuatara.defaults::buffers-told-to-all (list kea plain moss)))
           (is eq nil (tuatara.defaults::buffers-told-to-all '()))
           (let* ((tuatara.defaults::*waiting-save-functions* (list 'tuatara.defaults::save-given-up))
                  (tuatara.buffer:*buffers* (list plain kea moss))
                  (tuatara.runtime:*jobs* (list (make-saving-job plain) (make-saving-job kea)))
                  (said (with-functions-replaced ((tuatara.defaults::wait-for-saving (constantly t))
                                                  (tuatara.defaults::wait-for-copies-deleted (constantly nil))
                                                  (tuatara.defaults::saved-not-sent (constantly (list kea plain))))
                          (said-at-the-end (lambda () (tuatara.defaults::end-saves-unasked 0))))))
             (is = 3 (length said) "~s" said)
             (true (search "cut short: notes.txt and an encrypted file" (first said)) "~s" said)
             (true (search ": notes.txt and 2 encrypted files not saved as asked" (second said)) "~s" said)
             (true (search ": notes.txt and an encrypted file saved here but not sent" (third said)) "~s" said))
           (is string= "an encrypted file not saved as asked; *Messages* says why"
               (tuatara.defaults::saves-left-words (list kea))))
      (mapc #'tuatara.buffer:kill-buffer (list plain kea moss)))))

(define-test (ways-out encrypted-files-not-named-in-messages-of-several)
  ;; what is said, and kept in *Messages* and the debug log, of files changed on disk and of files saved together
  (let ((plain (tuatara.buffer:make-buffer "notes.txt")) (kea (tuatara.buffer:make-buffer "kea-nest.gpg"))
        (moss (tuatara.buffer:make-buffer "the moss.gpg")) (logged '()))
    (unwind-protect
         (with-editor-session (editor)
           (dolist (buffer (list kea moss))
             (setf (tuatara.buffer:buffer-local buffer :encrypted) (list :symmetric t)))
           (is string= "notes.txt, an encrypted file and 4 more"
               (tuatara.defaults::buffers-told-to-all (list kea plain moss moss moss moss) :most 2))
           (with-messages-said (said)
             (with-functions-replaced ((tuatara.io:file-disk-state (constantly :changed))
                                       (tuatara.io:take-file-looks (let ((looks (list (list kea plain moss))))
                                                                     (lambda (&rest ignored)
                                                                       (declare (ignore ignored))
                                                                       (values (shiftf (car looks) nil) nil))))
                                       (tuatara.runtime::queue-debug-report
                                        (lambda (topic text) (when (eq topic :file) (push text logged)))))
               (let ((tuatara.runtime:*debug-on* t))
                 (tuatara.defaults::files-tick editor)))
             (true (search "notes.txt and 2 encrypted files changed on disk" (said)) "~a" (said))
             ;; saved together, one of them to be made ready first, and then not
             (dolist (buffer (list plain kea moss))
               (setf (tuatara.buffer:buffer-file buffer)
                     (tuatara.io:expand-path (format nil "/nonexistent/~a" (tuatara.buffer:buffer-name buffer)))))
             (with-functions-replaced ((tuatara.defaults::save-lands (lambda (file) file))
                                       (tuatara.defaults::save-refusal (constantly nil))
                                       (tuatara.defaults::save-agreed-p (constantly t))
                                       (tuatara.io:new-copy-refusal (constantly nil))
                                       (tuatara.defaults::before-save-answer
                                        (lambda (buffer) (and (eq buffer kea) :later))))
               (tuatara.defaults::save-buffers-together (list plain kea)))
             (true (search "notes.txt and an encrypted file are saved together once an encrypted file is ready" (said))
                   "~a" (said))
             (tuatara.defaults::save-given-up kea)
             (true (search "notes.txt and an encrypted file are not saved, as an encrypted file was not" (said))
                   "~a" (said))
             (false (cl-ppcre:scan "kea-nest|the moss" (said)) "~a" (said)))
           (true (find-if (lambda (line) (search "notes.txt" line)) logged) "~s" logged)
           (false (find-if (lambda (line) (cl-ppcre:scan "kea-nest|the moss" line)) logged) "~s" logged))
      (dolist (buffer (list plain kea moss))
        (setf (tuatara.buffer:buffer-file buffer) nil)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (ways-out secret-kept-nowhere)
  ;; three editors, each holding the secret in its own way and ending in another: stuck and ended by force, by an
  ;; error nothing handles, and asked to end with a decrypted text not saved
  (with-test-directory (dir)
    (let ((image (make-editor-image dir)))
      (when (true (and image t) "the image made")
        (multiple-value-bind (told log)
            (check-ways-out image dir :variable
                            (lambda (editor)
                              (type-in-terminal editor (format nil "~cxprobe-stuck~c" (code-char 27) #\Return))
                              (sleep 1)
                              (is eql 1 (ended-by editor sb-unix:sigterm) "ended by force")
                              (false (search "kea-nest" (editor-text editor)) "on the screen"))
                            "probe-init" "probe-package" "probe-message" "probe-lines" "probe-log" "probe-report"
                            "probe-program" "probe-note" "probe-ending")
          (when told
            (true (search "Its editor's thread waits in:" log) "~a" log)
            (true (search "probe-stuck (secret)" log) "~a" log)
            (true (search "(secret) (secret)" (substitute #\Space #\J (remove #\^ told))) "the lines told")
            (true (search "waiting for (secret)" (file-text (merge-pathnames "variable/kept/Jobs" dir)))
                  "the list of jobs")))
        (multiple-value-bind (told log)
            (check-ways-out image dir :passphrase
                            (lambda (editor)
                              (type-in-terminal editor (format nil "~cxprobe-unhandled~c" (code-char 27) #\Return))
                              (true (wait-until (lambda () (not (sb-ext:process-alive-p
                                                                 (editor-in-terminal-process editor))))
                                                40)
                                    "ended by the error")
                              (ended-by editor sb-unix:sigkill))
                            "probe-report" "probe-program-ran")
          (when told
            (true (cl-ppcre:scan "ended by an unhandled error on the thread probe unguarded: a \\S*probe-unhandled" log)
                  "~a" log)
            (true (search "<secret>" (file-text (merge-pathnames "passphrase/kept/keys" dir))) "the keys recorded")))
        (multiple-value-bind (told log)
            (check-ways-out image dir :buffer
                            (lambda (editor)
                              (type-in-terminal editor "ix")
                              (sleep 1)
                              (is eql 0 (ended-by editor sb-unix:sigterm) "asked to end"))
                            "probe-report" "probe-program-ran" "probe-exit")
          (when told
            (true (search "Tuatara stopped with no one to ask" log) "~a" log)
            (true (search "Work on secret text" (file-text (merge-pathnames "buffer/kept/Jobs" dir)))
                  "the list of jobs")))))))
