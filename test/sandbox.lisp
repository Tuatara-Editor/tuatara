;;;; test/sandbox.lisp --- Programs decoding files, shut in by bwrap.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test sandbox
  :description "A program run on a file with TUATARA.IO:SANDBOX-RUN sees the system's programs and
nothing else, read only: not the file's directory, the home directory, the network or other
processes. It reads the file on its standard input, the file's access time left alone, and is
ended, with all it started, when its time is up, when it prints too much or is stopped; its memory
is limited. Without bwrap it is not run, and says why. The container the tests run in has bwrap.")

(defun sandbox-text (output)
  "OUTPUT, the octets a program printed, as text."
  (sb-ext:octets-to-string output :external-format :utf-8))

(defun sandbox-shell (script &rest keys)
  "Run the shell SCRIPT in the sandbox (KEYS for SANDBOX-RUN): what it printed
as text, how it went, and what it said on its error output."
  (multiple-value-bind (output outcome said) (apply #'tuatara.io:sandbox-run "sh" (list "-c" script) keys)
    (values (sandbox-text output) outcome said)))

(defun processes-running (mark)
  "How many processes have MARK in their command line."
  (count-if (lambda (directory)
              (let ((line (and (every #'digit-char-p (car (last (pathname-directory directory))))
                               (ignore-errors (alexandria:read-file-into-string
                                               (merge-pathnames "cmdline" directory) :external-format :latin-1)))))
                (and line (search mark line))))
            (uiop:subdirectories #p"/proc/")))

(define-test (sandbox programs-run-one-way)
  ;; every program run for a job is started, tied to its job and ended the one way (call-with-program)
  (let ((printf (tuatara.io:find-program "printf")) (sleep (tuatara.io:find-program "sleep")))
    ;; FUNCTION's values; what the program writes read through its pipe
    (is string= "hi"
        (tuatara.io:call-with-program (list printf "hi")
                                      (lambda (p) (read-line (sb-ext:process-output p)))
                                      :output :stream))
    ;; a program still running when FUNCTION returns, or signals, is ended, not left behind
    (let ((process nil) (start (get-internal-real-time)))
      (flet ((ended (process) (tuatara.runtime:wait-until (lambda () (not (sb-ext:process-alive-p process))) 10)))
        (tuatara.io:call-with-program (list sleep "30") (lambda (p) (setf process p)))
        (true (ended process))
        (ignore-errors
          (tuatara.io:call-with-program (list sleep "30") (lambda (p) (setf process p) (error "gone wrong"))))
        (true (ended process)))
      ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
      (true (< (- (get-internal-real-time) start) (* 15 internal-time-units-per-second))))
    ;; the program of a job: stopping the job ends it
    (let ((job (tuatara.defaults::make-vc-job nil 0)) (start (get-internal-real-time)))
      (is eq :signaled
          (tuatara.io:call-with-program (list sleep "30")
                                        (lambda (p)
                                          (is eq p (tuatara.runtime:job-process job))
                                          (tuatara.runtime:job-stop job)
                                          (sb-ext:process-wait p)
                                          (sb-ext:process-status p))
                                        :job job))
      (true (< (- (get-internal-real-time) start) (* 15 internal-time-units-per-second))))))

(define-test (sandbox program-waited-for-from-two-threads)
  ;; a job's thread and the thread ending its program both wait for it to end: each wait returns, neither spoils
  ;; the other's, however their turns fall
  (let ((sleep (tuatara.io:find-program "sleep")))
    (dotimes (round 20)
      (let* ((process (tuatara.io:start-program (list sleep "30")))
             (first-waiter (sb-thread:make-thread
                            (lambda ()
                              (handler-case (progn (tuatara.io:wait-for-program process) :ended)
                                (error (e) (princ-to-string e)))))))
        (sleep 1/100)
        (sb-ext:process-kill process sb-unix:sigterm)
        (let ((second-waiter (sb-thread:make-thread
                              (lambda ()
                                ;; reaped here, then waited for while the first may not yet have woken
                                (loop while (sb-ext:process-alive-p process))
                                (handler-case (progn (tuatara.io:wait-for-program process) :ended)
                                  (error (e) (princ-to-string e)))))))
          (is eq :ended (sb-thread:join-thread second-waiter :timeout 10 :default :hung) "round ~d" round)
          (is eq :ended (sb-thread:join-thread first-waiter :timeout 10 :default :hung) "round ~d" round))
        (tuatara.io:done-with-program process)))))

(define-test (sandbox programs-started-one-way)
  ;; every program is started by START-PROGRAM: the environment programs get, a session of its own, a terminal
  (flet ((said (command &rest keys)
           (let ((process (apply #'tuatara.io:start-program command :output :stream keys)))
             (unwind-protect (string-trim '(#\Newline #\Space)
                                          (uiop:slurp-stream-string (sb-ext:process-output process)))
               (tuatara.io:done-with-program process))))
         (own-session ()
           (nth-value 1 (tuatara.io::process-group-and-session (sb-posix:getpid)
                                                               (make-array 1024 :element-type '(unsigned-byte 8))))))
    (let ((sh (tuatara.io:find-program "sh"))
          (session "cut -d' ' -f6 /proc/$$/stat"))
      ;; the variables the editor keeps for itself are not given
      (flet ((path-given-p ()
               (some (lambda (line) (uiop:string-prefix-p "PATH=" line))
                     (uiop:split-string (said (list (tuatara.io:find-program "env"))) :separator '(#\Newline)))))
        (true (path-given-p))
        (let ((tuatara.io:*own-variables* '("PATH")))
          (false (path-given-p))))
      (is string= "A=1" (said (list (tuatara.io:find-program "env")) :environment '("A=1")))
      (is = (own-session) (parse-integer (said (list sh "-c" session))))
      (when (tuatara.io:find-program "setsid")
        (isnt = (own-session) (parse-integer (said (list sh "-c" session) :session t)))
        ;; a terminal's program leads its session on its pseudo-terminal, and the process ends when it ends
        (let ((process (tuatara.io:start-program
                        (list sh "-c" (concatenate 'string "[ \"$(cut -d' ' -f6 /proc/$$/stat)\" = $$ ] && "
                                                   "[ \"$(cut -d' ' -f7 /proc/$$/stat)\" != 0 ] && exit 3"))
                        :session :terminal :pty t)))
          (unwind-protect (progn (sb-ext:process-wait process)
                                 (is eql 3 (sb-ext:process-exit-code process)))
            (tuatara.io:done-with-program process)))))))

(define-test (sandbox process-line-cut-short)
  ;; a /proc stat line cut short before its name ends gives no fields, not the wrong ones
  (sb-int:encapsulate 'tuatara.io::proc-text 'cut (lambda (f path) (declare (ignore f path)) "1234 (cut"))
  (unwind-protect
       (progn (false (tuatara.io::process-stat 1234))
              (false (tuatara.io::process-parent 1234)))
    (sb-int:unencapsulate 'tuatara.io::proc-text 'cut))
  (is eql (sb-posix:getppid) (tuatara.io::process-parent (sb-posix:getpid))))

(define-test (sandbox program-refusing-to-end-killed)
  ;; a program that will not end when asked is killed, with what it started,
  ;; once its time to end is up; the one done with it does not wait for that
  (let ((mark (format nil "31.~d" (+ 100000 (random 900000))))
        (start (get-internal-real-time)))
    (tuatara.io:call-with-program (list (tuatara.io:find-program "sh") "-c"
                                        (format nil "trap '' TERM; sleep ~a & wait" mark))
                                  (lambda (process) (declare (ignore process)) (sleep 0.2)))
    (true (< (- (get-internal-real-time) start) (* 1/2 internal-time-units-per-second)))
    (true (plusp (processes-running mark)) "still there within its time to end")
    (true (gone-within mark 4))))

(define-test (sandbox program-ended-with-what-it-started)
  ;; a program no longer wanted that ends as soon as it is asked is ended with
  ;; what it started, its children not left behind; so is one run in a
  ;; session of its own (as a compile is), with all of that session
  (dolist (in-session '(nil t))
    (let* ((mark (format nil "31.~d" (+ 100000 (random 900000))))
           (command (list (tuatara.io:find-program "sh") "-c" (format nil "sleep ~a & wait" mark)))
           (start (get-internal-real-time)))
      (tuatara.io:call-with-program (if in-session (tuatara.io:session-command command) command)
                                    (lambda (process)
                                      (declare (ignore process))
                                      (true (loop repeat 200 thereis (>= (processes-running mark) (if in-session 3 2))
                                                  do (sleep 0.01))
                                            "the program and what it started running")))
      (true (< (- (get-internal-real-time) start) (* 3 internal-time-units-per-second)))
      (true (gone-within mark 3) "~:[in its group~;in a session of its own~]" in-session))))

(define-test (sandbox found)
  (multiple-value-bind (status detail path) (tuatara.io:sandbox-status :again t)
    (is eq :ready status)
    (true (search "bubblewrap" detail))
    (true (search "/bwrap" path)))
  ;; turned off, or not there: nothing runs, and why is said
  (let ((tuatara.io::*sandbox* nil))
    (is eq :off (tuatara.io:sandbox-status))
    (is eq :unavailable (nth-value 1 (tuatara.io:sandbox-run "true" '()))))
  (let ((tuatara.io::*bwrap-name* "no-such-sandbox-program"))
    (multiple-value-bind (status detail) (tuatara.io:sandbox-status)
      (is eq :missing status)
      (true (search "no-such-sandbox-program not found" detail)))
    (multiple-value-bind (output outcome said) (tuatara.io:sandbox-run "true" '())
      (is = 0 (length output))
      (is eq :unavailable outcome)
      (true (search "not found" said))))
  ;; and back to bwrap
  (is eq :ready (tuatara.io:sandbox-status)))

(define-test (sandbox setting-changed-while-tried)
  ;; the setting changed while the sandbox is tried, as an init file read meanwhile does: what was tried is kept
  (let ((tuatara.io::*sandbox* t))
    (sb-int:encapsulate 'tuatara.io::bwrap-version-text 'changed-meanwhile
                        (lambda (function &rest arguments)
                          (setf tuatara.io::*sandbox* nil)
                          (apply function arguments)))
    (unwind-protect (tuatara.io:sandbox-status :again t)
      (sb-int:unencapsulate 'tuatara.io::bwrap-version-text 'changed-meanwhile))
    (is eq nil tuatara.io::*sandbox*)
    (is eq :off (tuatara.io:sandbox-status))
    (is eq :off (tuatara.io:sandbox-status-now))
    (is eq :unavailable (nth-value 1 (tuatara.io:sandbox-run "true" '()))))
  (is eq :ready (tuatara.io:sandbox-status)))

(define-test (sandbox reads-the-file-only)
  (uiop:with-temporary-file (:pathname path :type "txt")
    (alexandria:write-string-into-file (format nil "evidence~%") path :if-exists :supersede)
    (sb-posix:utimes (namestring path) 946681200 946681200)
    (multiple-value-bind (output outcome said) (tuatara.io:sandbox-run-on-file path "cat" '())
      (is string= (format nil "evidence~%") (sandbox-text output))
      (is eq :done outcome)
      (is string= "" said))
    ;; read as a safe visit reads: the access time as it was
    (is = 946681200 (sb-posix:stat-atime (sb-posix:stat (namestring path))))
    ;; its name and directory are nowhere to be found
    (is string=
        (format nil "no~%")
        (sandbox-shell (format nil "test -e '~a' && echo yes || echo no" (namestring path)))))
  ;; what is not a regular file is refused unread
  (fail (tuatara.io:sandbox-run-on-file (uiop:temporary-directory) "cat" '()) tuatara.io:file-system-error))

(define-test (sandbox programs-found-from-the-root)
  ;; a program is looked for only in directories of the PATH named from the root: an empty
  ;; entry, . or a relative one would find a program in whatever directory the editor is in
  (with-test-directory (dir)
    (let* ((name (format nil "tuatara-test-program-~36r" (random (expt 36 6))))
           (program (namestring (merge-pathnames name dir)))
           (absolute (string-right-trim "/" (namestring dir)))
           ;; the same directory, named from the current one
           (relative (format nil "~{~a~}~a"
                             (loop repeat (count #\/ (string-right-trim "/" (namestring (uiop:getcwd)))) collect "../")
                             (subseq absolute 1))))
      (alexandria:write-string-into-file (format nil "#!/bin/sh~%") program)
      (sb-posix:chmod program #o700)
      (is string= program (tuatara.io:find-program name absolute))
      (true (eql 0 (ignore-errors (sb-posix:access (format nil "~a/~a" relative name) sb-posix:x-ok))))
      (false (tuatara.io:find-program name relative))
      (false (tuatara.io:find-program name (format nil ":~a" relative)))
      ;; nor taken by a path with a slash not from the root, found from wherever the editor is
      (false (tuatara.io:find-program (format nil "~a/~a" relative name)))
      (is string= program (tuatara.io:find-program program))))
  ;; a program started in a session of its own: through setsid when it is there, its flags before the program
  (multiple-value-bind (run arguments) (tuatara.io:setsid-command "true" '("x") "-w")
    (if (tuatara.io:find-program "setsid")
        (progn (is string= (tuatara.io:find-program "setsid") run)
               (is equal (list "-w" (tuatara.io:find-program "true") "x") arguments))
        (progn (is string= (tuatara.io:find-program "true") run)
               (is equal '("x") arguments)))))

(define-test (sandbox cannot-change-the-file)
  ;; a program turned against the editor by the file it reads writes through
  ;; its standard input, changes its permissions and times: none of it reaches the file
  (uiop:with-temporary-file (:pathname path :type "txt")
    (alexandria:write-string-into-file (format nil "evidence~%") path :if-exists :supersede)
    (sb-posix:chmod (namestring path) #o644)
    (sb-posix:utimes (namestring path) 946681200 946681200)
    (tuatara.io:sandbox-run-on-file
     path "sh" (list "-c" "echo changed > /proc/self/fd/0; echo changed >> /proc/self/fd/0; chmod 777 /proc/self/fd/0; touch /proc/self/fd/0; touch -d 2001-01-01 /proc/self/fd/0; cat /proc/self/fd/0"))
    (let ((stat (sb-posix:stat (namestring path))))
      (is = #o644 (logand #o7777 (sb-posix:stat-mode stat)))
      (is = 946681200 (sb-posix:stat-mtime stat))
      (is = 946681200 (sb-posix:stat-atime stat)))
    (is string= (format nil "evidence~%") (alexandria:read-file-into-string path))
    ;; and the program still reads it whole
    (is string= (format nil "evidence~%") (sandbox-text (tuatara.io:sandbox-run-on-file path "cat" '())))))

(define-test (sandbox one-copy-for-many)
  ;; a sealed copy given as the input is read as it is, by many programs at once, each from its start
  (uiop:with-temporary-file (:pathname path :type "txt")
    (alexandria:write-string-into-file (format nil "evidence~%") path :if-exists :supersede)
    (let ((copy (tuatara.io:call-with-file (namestring path)
                                           (lambda (fd p size) (declare (ignore p size)) (tuatara.io:sealed-copy fd)))))
      (unwind-protect
           (let* ((results (make-array 4))
                  (threads (loop for i below 4
                                 collect (let ((i i))
                                           (sb-thread:make-thread
                                            (lambda () (setf (aref results i)
                                                             (sandbox-text (tuatara.io:sandbox-run "cat"
                                                                                                   '()
                                                                                                   :input copy)))))))))
             (mapc #'sb-thread:join-thread threads)
             (is equal (make-list 4 :initial-element (format nil "evidence~%")) (coerce results 'list))
             (true (tuatara.io::sealed-p copy)))
        (sb-posix:close copy)))))

(define-test (sandbox file-limit)
  ;; a file larger than *sandbox-input-limit*, or claiming a huge size with nothing in it, is not copied into memory
  (uiop:with-temporary-file (:pathname path :type "pdf")
    (with-open-file (out path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence (tuatara.text:string-octets "%PDF-1.4") out)
      (file-position out (* 64 1024 1024))
      (write-byte 0 out))
    (let ((tuatara.io::*sandbox-input-limit* (* 1024 1024)))
      (let ((error (handler-case (tuatara.io:call-with-file (namestring path)
                                                            (lambda (fd p size)
                                                              (declare (ignore p size))
                                                              (tuatara.io:sealed-copy fd)))
                     (tuatara.io:file-system-error (e) e))))
        (true (typep error 'tuatara.io:file-system-error))
        (true (search "*sandbox-input-limit*" (princ-to-string error)))))))

(define-test (sandbox file-past-its-limit-said)
  ;; a program stopped writing a file larger than it may is said so, not said to have failed
  (multiple-value-bind (output outcome) (sandbox-shell "exec dd if=/dev/zero of=/tmp/large bs=1024 count=3000"
                                                       :file-limit (* 1024 1024))
    (declare (ignore output))
    (is eq :file-limit outcome))
  (true (search "wrote a file larger than it may" (tuatara.command::sandbox-outcome-words :file-limit "" :label "dd"))))

(define-test (sandbox limit-not-a-number-refused)
  ;; a limit that is no number refuses the run rather than lifting it to the most there may be
  (let ((tuatara.io::*sandbox-process-limit* -1))
    (is eq :failed (nth-value 1 (tuatara.io:sandbox-run "true" '()))))
  (is eq :done (nth-value 1 (tuatara.io:sandbox-run "true" '()))))

(define-test (sandbox shut-in-without-filter-broken)
  ;; shut in already, on a processor the system call filter of programs started there does not know,
  ;; nothing is started: the sandbox says it is broken, and why
  (let ((landlock tuatara.io::**landlock**))
    (unwind-protect
         (progn
           (sb-int:encapsulate 'tuatara.io::seccomp-cpu 'unknown-processor
                               (lambda (original) (declare (ignore original))))
           (setf tuatara.io::**landlock** nil
                 tuatara.io::**shut-in** t)
           (multiple-value-bind (status why) (tuatara.io:sandbox-status)
             (is eq :broken status)
             (true (search "system calls" why) "~a" why)))
      (sb-int:unencapsulate 'tuatara.io::seccomp-cpu 'unknown-processor)
      (setf tuatara.io::**shut-in** nil
            tuatara.io::**landlock** landlock))))

(define-test (sandbox shut-in-with-links-unavailable)
  ;; a program to be given symbolic links is not started in a process shut in already, which cannot make them:
  ;; that is said, rather than the program run without them
  (unwind-protect
       (progn
         (sb-int:encapsulate 'tuatara.io::sandbox-run-status 'ready
                             (lambda (original landlock) (declare (ignore original landlock)) (values :ready nil nil)))
         (sb-int:encapsulate 'tuatara.io::sandbox-run-given 'given
                             (lambda (original &rest arguments)
                               (declare (ignore original arguments))
                               (values #() :done "")))
         (setf tuatara.io::**shut-in** t)
         (multiple-value-bind (output outcome said) (tuatara.io:sandbox-run "true" '() :links '(("/tmp/a" . "b")))
           (declare (ignore output))
           (is eq :unavailable outcome)
           (true (search "symbolic links" said) "~a" said))
         (is eq :done (nth-value 1 (tuatara.io:sandbox-run "true" '()))))
    (setf tuatara.io::**shut-in** nil)
    (sb-int:unencapsulate 'tuatara.io::sandbox-run-status 'ready)
    (sb-int:unencapsulate 'tuatara.io::sandbox-run-given 'given)))

;;; Copies of large files made on the drive

(defun plain-evidence-text (lines)
  "LINES lines of made-up evidence, as one text of ASCII characters alone, so
that its length is its length in octets."
  (format nil "~{line ~d of the evidence~%~}" (loop for i below lines collect i)))

(defun entries-in (directory)
  "The files and directories in DIRECTORY, by name; NIL when it is empty."
  (append (uiop:directory-files directory) (uiop:subdirectories directory)))

(defmacro with-copies-on-the-drive ((cache path text) &body body)
  "Run BODY with CACHE a new empty directory standing for the cache directory
\(*CACHE-DIRECTORY*), PATH the name of a file beside it holding TEXT, 2000
lines of evidence, and every file over 1024 octets copied to the drive for a
decoder (*SANDBOX-MEMORY-COPY-LIMIT*)."
  (let ((dir (gensym "DIR")))
    `(with-test-directory (,dir :in-cache t)
       (let* ((,cache (ensure-directories-exist (merge-pathnames "cache/" ,dir)))
              (,path (namestring (merge-pathnames "mailbox.pst" ,dir)))
              (,text (plain-evidence-text 2000))
              (tuatara-user:*cache-directory* (namestring ,cache))
              (tuatara-user:*sandbox-memory-copy-limit* 1024))
         (alexandria:write-string-into-file ,text ,path)
         ,@body))))

(defun copy-of-file (path)
  "A sealed copy for decoders of the file at PATH (TUATARA.IO:SEALED-COPY)."
  (tuatara.io:call-with-file path (lambda (fd p size) (declare (ignore p size)) (tuatara.io:sealed-copy fd))))

(define-test (sandbox large-file-copied-to-the-drive)
  ;; a file over *sandbox-memory-copy-limit* is copied into the cache directory, not memory: a file with no
  ;; name there, read only, given only to read; the decoder reads it whole and cannot write it; nothing is
  ;; left once it is closed. A small file is still copied into memory.
  (with-copies-on-the-drive (cache path text)
    (let ((copy (copy-of-file path)))
      (unwind-protect
           (let ((stat (sb-posix:fstat copy)))
             (false (tuatara.io::sealed-p copy))
             (true (tuatara.io::disk-copy-p copy))
             (is = #o400 (logand #o7777 (sb-posix:stat-mode stat)))
             (is = 0 (sb-posix:stat-nlink stat))
             (is = (length text) (sb-posix:stat-size stat))
             (is = (sb-posix:stat-dev (sb-posix:stat (namestring cache))) (sb-posix:stat-dev stat))
             (is = sb-posix:o-rdonly (logand 3 (sb-posix:fcntl copy sb-posix:f-getfl)))
             (is equal '() (entries-in cache))
             (is string= text (sandbox-text (tuatara.io:sandbox-run "cat" '() :input copy)))
             (multiple-value-bind (out outcome said)
                 (sandbox-shell (concatenate 'string "echo x >> /proc/self/fd/0 2>/dev/null && echo written; "
                                             "echo x >&0 2>/dev/null && echo written; true")
                                :input copy)
               (is eq :done outcome "~a" said)
               (false (search "written" out) "~a" out))
             (is string= text (sandbox-text (tuatara.io:sandbox-run "cat" '() :input copy))))
        (tuatara.io:close-sealed-copy copy)))
    (is equal '() (entries-in cache))
    (alexandria:write-string-into-file "small" path :if-exists :supersede)
    (let ((copy (copy-of-file path)))
      (unwind-protect (progn (true (tuatara.io::sealed-p copy))
                             (false (tuatara.io::disk-copy-p copy)))
        (tuatara.io:close-sealed-copy copy)))))

;; Regression: a copy stopped with its job left its file in memory open until the editor ended.
(define-test (sandbox stopped-copy-closed)
  ;; a copy for decoders whose job is stopped while it copies leaves no descriptor open, in memory or on the drive
  (with-copies-on-the-drive (cache path text)
    ;; copied to the drive under the first limit, into memory under the second
    (true (< 1024 (length text) 1000000))
    (sb-int:encapsulate 'tuatara.io::copy-for-decoder 'stopped
                        (lambda (original &rest arguments)
                          (apply original arguments)
                          (error 'tuatara.runtime:job-stopped)))
    (unwind-protect
         (dolist (limit '(1024 1000000))
           (let ((tuatara-user:*sandbox-memory-copy-limit* limit)
                 (before (open-descriptors)))
             (dotimes (i 3)
               (handler-case (copy-of-file path) (tuatara.runtime:job-stopped () nil)))
             (is = before (open-descriptors) "copy limit ~d" limit)))
      (sb-int:unencapsulate 'tuatara.io::copy-for-decoder 'stopped))
    (is equal '() (entries-in cache))))

(define-test (sandbox refused-disk-copy-forgotten)
  ;; a copy on the drive refused as changed while it was copied is closed and forgotten, as every copy closed is
  (with-copies-on-the-drive (cache path text)
    (let ((before (hash-table-count tuatara.io::**disk-copies**)))
      (sb-int:encapsulate 'tuatara.io::fd-size 'shorter (lambda (function fd &optional default)
                                                         (declare (ignore function fd default))
                                                         -1))
      (unwind-protect (fail (copy-of-file path) 'tuatara.io:file-system-error)
        (sb-int:unencapsulate 'tuatara.io::fd-size 'shorter))
      (is = before (hash-table-count tuatara.io::**disk-copies**)))
    (is equal '() (entries-in cache))))

(define-test (sandbox disk-copy-kept-from-its-decoder)
  ;; a decoder given a copy on the drive cannot make it writable again: changing permissions is refused it
  ;; (chmod, and access lists through setxattr), so it reads what was copied, and so does the next. A copy
  ;; changed all the same, as here from outside, is never given to a program again. A program given no
  ;; such copy, as one unpacking an archive, may still set the permissions of what it writes.
  (with-copies-on-the-drive (cache path text)
    (let ((copy (copy-of-file path)))
      (unwind-protect
           (multiple-value-bind (out outcome said)
               (sandbox-shell (concatenate 'string "chmod 600 /proc/self/fd/0 2>/dev/null && echo made-writable; "
                                           "chmod 600 /dev/stdin 2>/dev/null && echo made-writable; "
                                           "echo changed >> /proc/self/fd/0 2>/dev/null && echo written; true")
                              :input copy)
             (is eq :done outcome "~a" said)
             (false (search "made-writable" out) "~a" out)
             (false (search "written" out) "~a" out)
             (is = #o400 (logand #o7777 (sb-posix:stat-mode (sb-posix:fstat copy))))
             (is string= text (sandbox-text (tuatara.io:sandbox-run "cat" '() :input copy))))
        (tuatara.io:close-sealed-copy copy)))
    (let ((copy (copy-of-file path)))
      (unwind-protect
           (progn
             (sb-posix:fchmod copy #o600)
             (false (tuatara.io:sealed-copy-intact-p copy))
             (fail (tuatara.io:sandbox-run "cat" '() :input copy) 'tuatara.io:file-system-error)
             (fail (tuatara.io:sandbox-run "cat" '() :input copy) 'tuatara.io:file-system-error))
        (tuatara.io:close-sealed-copy copy)))
    (is equal '() (entries-in cache))
    (is string= (format nil "ok~%") (sandbox-shell "touch /tmp/a && chmod 600 /tmp/a && echo ok"))
    (let ((guarded (tuatara.io::seccomp-program :guarded t)) (plain (tuatara.io::seccomp-program)))
      (when plain
        (true (> (length guarded) (length plain)))))))

(define-test (sandbox pdf-copy-made-again-when-changed)
  ;; a PDF view whose copy on the drive was found changed makes a new copy from the file, checked against
  ;; it as every copy is, rather than refusing every page until the file changes
  (with-copies-on-the-drive (cache path text)
    (let ((view (tuatara.defaults::make-pdf-view path)))
      (unwind-protect
           (let* ((read (lambda (fd) (sandbox-text (tuatara.io:sandbox-run "cat" '() :input fd))))
                  (first-text (tuatara.defaults::call-with-pdf-copy view read))
                  (first (tuatara.defaults::pdf-view-copy view)))
             (is string= text first-text)
             (true (tuatara.io::disk-copy-p (tuatara.defaults::pdf-copy-fd first)))
             (sb-posix:fchmod (tuatara.defaults::pdf-copy-fd first) #o600)
             (is string= text (tuatara.defaults::call-with-pdf-copy view read))
             (let ((second (tuatara.defaults::pdf-view-copy view)))
               (isnt eq first second)
               (true (tuatara.io:sealed-copy-intact-p (tuatara.defaults::pdf-copy-fd second))))
             (is string= text (tuatara.defaults::call-with-pdf-copy view read)))
        (tuatara.defaults::pdf-copy-drop view)))
    (is equal '() (entries-in cache))))

(define-test (sandbox disk-copy-never-in-memory-for-a-missing-drive)
  ;; with *cache-directory* naming a directory that is not there, one in memory stands in for it; a copy
  ;; for a decoder is then refused, naming the directory missing, never put in memory
  (with-copies-on-the-drive (cache path text)
    (let* ((missing (format nil "~adrive-not-mounted/" (namestring cache)))
           (memory (ensure-directories-exist (merge-pathnames "runtime/" cache)))
           (runtime (sb-posix:getenv "XDG_RUNTIME_DIR"))
           (tuatara-user:*cache-directory* missing))
      ;; the memory standing in is the test's own, never the session's
      (sb-posix:chmod (namestring memory) #o700)
      (sb-posix:setenv "XDG_RUNTIME_DIR" (string-right-trim "/" (namestring memory)) 1)
      (unwind-protect
           (let ((error (handler-case (progn (tuatara.io:close-sealed-copy (copy-of-file path)) nil)
                          (tuatara.io:file-system-error (e) (princ-to-string e)))))
             (true (tuatara.io::directory-in-memory-p 'tuatara-user:*cache-directory*))
             (true (and error (search (format nil "~a (*cache-directory*), which is not there" missing) error))
                   "~a" error)
             (true (search "which is not there" (tuatara.io:sandbox-input-refusal (length text)))))
        (if runtime (sb-posix:setenv "XDG_RUNTIME_DIR" runtime 1) (sb-posix:unsetenv "XDG_RUNTIME_DIR"))
        (setf tuatara.io::*directories-in-memory*
              (remove 'tuatara-user:*cache-directory* tuatara.io::*directories-in-memory* :key #'first))))))

(define-test (sandbox disk-copy-leaves-nothing)
  ;; a copy on the drive that fails part way, or is refused for want of room, leaves nothing in the cache
  ;; directory and no descriptor open; the refusal says how much is needed, where, and which setting moves it
  (with-copies-on-the-drive (cache path text)
    (flet ((open-descriptors () (length (directory "/proc/self/fd/*" :resolve-symlinks nil))))
      (let ((before (open-descriptors))
            (unreadable (sb-posix:open path sb-posix:o-wronly)))
        (unwind-protect (fail (tuatara.io:sealed-copy unreadable) 'tuatara.io:file-system-error)
          (sb-posix:close unreadable))
        (is = before (open-descriptors))
        (is equal '() (entries-in cache))
        (let* ((tuatara.io::*snapshot-free-margin* (expt 2 62))
               (refusal (tuatara.io:sandbox-input-refusal (length text)))
               (error (handler-case (progn (copy-of-file path) nil)
                        (tuatara.io:file-system-error (e) (princ-to-string e)))))
          (true (search "free in" refusal) "~a" refusal)
          (true (search (string-right-trim "/" (namestring cache)) refusal) "~a" refusal)
          (true (search "set *cache-directory* to a directory on a drive with room" refusal) "~a" refusal)
          (true (and error (search refusal error)) "~a" error))
        (is = before (open-descriptors))
        (is equal '() (entries-in cache))))))

(define-test (sandbox disk-copy-only-unnamed)
  ;; a copy on the drive is a file with no name that can never be given one; where the cache directory
  ;; cannot hold such a file, the copy is refused, saying what to set, never made with a name instead
  (with-copies-on-the-drive (cache path text)
    (let ((copy (copy-of-file path)))
      (unwind-protect
           (false (tuatara.io::call-with-directory
                   (namestring cache)
                   (lambda (dirfd) (tuatara.io::link-unnamed-at copy dirfd "named"))
                   "name a file in"))
        (tuatara.io:close-sealed-copy copy)))
    (is equal '() (entries-in cache))
    (sb-posix:chmod (namestring cache) #o500)
    (unwind-protect
         (let ((error (handler-case (progn (tuatara.io:close-sealed-copy (copy-of-file path)) nil)
                        (tuatara.io:file-system-error (e) (princ-to-string e)))))
           (true (and error (search "cannot hold a copy with no name" error)) "~a" error)
           (true (and error (search "(LUKS, fscrypt)" error)) "~a" error))
      (sb-posix:chmod (namestring cache) #o700))
    (is equal '() (entries-in cache))))

(define-test (sandbox disk-copy-checked-once-decided)
  ;; whether a program was given a copy on the drive is decided once, before it runs: a copy no longer
  ;; known as such once it is done is refused, not let by; a copy closed the one way is forgotten
  (with-copies-on-the-drive (cache path text)
    (let ((copy (copy-of-file path)))
      (unwind-protect
           (let ((forget (sb-thread:make-thread (lambda () (sleep 0.3) (remhash copy tuatara.io::**disk-copies**)))))
             (fail (tuatara.io:sandbox-run "sh" '("-c" "sleep 1; cat") :input copy) 'tuatara.io:file-system-error)
             (sb-thread:join-thread forget))
        (tuatara.io:close-sealed-copy copy)))
    (let ((copy (copy-of-file path)))
      (true (gethash copy tuatara.io::**disk-copies**))
      (tuatara.io:close-sealed-copy copy)
      (false (gethash copy tuatara.io::**disk-copies**)))
    (is equal '() (entries-in cache))))

(define-test (sandbox copies-bounded-together)
  ;; copies being made at once share the room: one reserved is counted against the next; a copy kept in
  ;; memory whatever its size is still held to *sandbox-memory*
  (with-copies-on-the-drive (cache path text)
    (let* ((free (tuatara.io:free-octets (namestring cache)))
           (taken (and free (- free tuatara.io::*snapshot-free-margin* 1000))))
      (when (and taken (plusp taken))
        (false (tuatara.io:sandbox-input-refusal 5000))
        (tuatara.io::reserve-copy-room taken (namestring cache))
        (unwind-protect
             (let ((refusal (tuatara.io:sandbox-input-refusal 5000)))
               (true (and refusal (search "being copied" refusal)) "~a" refusal))
          (tuatara.io::release-copy-room taken))
        (false (tuatara.io:sandbox-input-refusal 5000))))
    (let ((tuatara-user:*sandbox-memory-copy-limit* nil)
          (tuatara-user:*sandbox-input-limit* nil)
          (tuatara-user:*sandbox-memory* 1000))
      (let ((refusal (tuatara.io:sandbox-input-refusal 5000)))
        (true (and refusal (search "*sandbox-memory*" refusal)) "~a" refusal))
      (fail (copy-of-file path) 'tuatara.io:file-system-error))))

(define-test (sandbox disk-copy-on-local-file-systems-only)
  ;; a copy for decoders is made only on ext4, XFS, btrfs, F2FS or bcachefs; elsewhere, tmpfs (memory)
  ;; among them, it is refused, naming the file system and what to set. When the system does not say how
  ;; much memory there is, a copy kept in memory is held to *sandbox-memory*'s standard.
  (dolist (magic (list #xef53 #x58465342 #x9123683e #xf2f52010 #xca451a4e))
    (false (tuatara.io::copy-file-system-refusal magic "/cache/")))
  (loop for (magic words) in '((#x01021994 "it is tmpfs") (#x6969 "it is NFS") (#x65735546 "it is FUSE")
                               (#x12345678 "#x12345678") (nil "its kind cannot be told"))
        for refusal = (tuatara.io::copy-file-system-refusal magic "/cache/")
        do (true (and refusal (search words refusal) (search "(LUKS, fscrypt)" refusal)) "~a" refusal))
  (uiop:with-temporary-file (:pathname meminfo)
    (alexandria:write-string-into-file (format nil "MemTotal: 100 kB~%MemAvailable:       kB~%") meminfo
                                       :if-exists :supersede)
    (false (tuatara.io::available-memory (namestring meminfo)))
    (alexandria:write-string-into-file (format nil "MemAvailable: 2048 kB~%") meminfo :if-exists :supersede)
    (is = (* 2048 1024) (tuatara.io::available-memory (namestring meminfo))))
  (sb-int:encapsulate 'tuatara.io::available-memory 'unknown (lambda (f &rest arguments)
                                                               (declare (ignore f arguments))
                                                               nil))
  (unwind-protect
       (let ((tuatara-user:*sandbox-memory-copy-limit* nil)
             (tuatara-user:*sandbox-input-limit* nil)
             (tuatara-user:*sandbox-memory* nil))
         (let ((refusal (tuatara.io:sandbox-input-refusal (* 2 (tuatara.runtime:setting-standard-value
                                                                  'tuatara-user:*sandbox-memory*)))))
           (true (and refusal (search "*sandbox-memory*" refusal)) "~a" refusal))
         (false (tuatara.io:sandbox-input-refusal 5000)))
    (sb-int:unencapsulate 'tuatara.io::available-memory 'unknown)))

(define-test (sandbox scratch-held)
  ;; the scratch /tmp, which is memory, held to the memory a program may take
  (when (tuatara.io::bwrap-version-at-least-p 0 10)
    (multiple-value-bind (text outcome) (sandbox-shell "grep ' /tmp ' /proc/mounts" :memory (* 64 1024 1024))
      (is eq :done outcome)
      (true (search "size=65536k" text) "~a" text))))

(define-test (sandbox shut-in)
  (multiple-value-bind (text outcome)
      (sandbox-shell "echo $HOME; env | wc -l; test -e /home && echo home; test -e /var && echo var;
touch /usr/tuatara-test 2>/dev/null && echo wrote; echo made > /tmp/scratch && cat /tmp/scratch;
grep -c : /proc/net/dev; ls /proc | grep -c '^[0-9]'")
    (is eq :done outcome)
    (destructuring-bind (home environment network processes &rest rest)
        (remove "made" (uiop:split-string (string-trim '(#\Newline) text) :separator '(#\Newline)) :test #'string=)
      ;; a scratch home, and nothing in the environment but PATH, HOME, LC_ALL and the shell's own
      (is string= "/tmp" home)
      (true (<= (parse-integer environment) 6))
      ;; no network but its own loopback, and only its own few processes
      (is = 1 (parse-integer network))
      (true (<= (parse-integer processes) 6))
      ;; no home, no /var, /usr not written; its scratch /tmp written
      (is equal '() rest))
    (true (search "made" text))))

(define-test (sandbox ended-and-limited)
  ;; its time up: ended, with what it started
  (let ((start (get-internal-real-time))
        (mark (format nil "31.~d" (+ 100000 (random 900000)))))
    (is eq :timeout (nth-value 1 (sandbox-shell (format nil "sleep ~a & sleep ~a" mark mark) :seconds 0.5)))
    (true (< (- (get-internal-real-time) start) (* 3 internal-time-units-per-second)))
    (true (loop repeat 100 thereis (zerop (processes-running mark)) do (sleep 0.02))))
  ;; printing too much
  (is eq :too-much (nth-value 1 (tuatara.io:sandbox-run "head" '("-c" "100000" "/dev/zero") :output-limit 1000)))
  ;; a program run outside the sandbox that writes without end is stopped and its output not taken
  (multiple-value-bind (output ok)
      (tuatara.io:program-output (list (tuatara.io:find-program "yes")) :seconds 10 :most 100000)
    (false output)
    (false ok))
  (is string= "abcd" (tuatara.io:program-output (list (tuatara.io:find-program "printf") "abcd") :seconds 5 :most 4)
      "within the limit, all of it is taken")
  ;; text given to it with a raw byte (from a file not all UTF-8) reaches it as that byte, not as ?
  (let ((text (format nil "a~cb" (code-char #xDC80))))
    (is string= text (tuatara.io:program-output (list (tuatara.io:find-program "cat")) :input text :seconds 5)))
  ;; out of memory: it fails, and says so
  (multiple-value-bind (output outcome said)
      (tuatara.io:sandbox-run "awk" '("BEGIN { s = \"a\"; while (1) s = s s }") :memory (* 64 1024 1024))
    (declare (ignore output))
    (is eq :failed outcome)
    (true (search "memory" said)))
  ;; no more than *SANDBOX-PROCESS-LIMIT* processes at once, threads counted
  (is string= (format nil "~d~%" tuatara.io::*sandbox-process-limit*) (sandbox-shell "ulimit -u"))
  ;; all its processes together held to *sandbox-total-memory*, where systemd-run can (as here)
  (true tuatara.io::**sandbox-scope**)
  (true (search "together held to 2.0 GB of memory" (nth-value 1 (tuatara.io:sandbox-status))))
  (flet ((three-at-once ()
           (count-if (lambda (line) (string= line "ok"))
                     (uiop:split-string (sandbox-shell "for i in 1 2 3; do awk 'BEGIN { s = \"a\"; while (length(s) < 40000000) s = s s; system(\"sleep 1\"); print \"ok\" }' & done; wait")
                                        :separator '(#\Newline)))))
    (is = 3 (three-at-once))
    (let ((tuatara-user:*sandbox-total-memory* (* 96 1024 1024)))
      (true (< (three-at-once) 3))))
  ;; stopped by the one waiting
  (let ((cancel (list nil)) (start (get-internal-real-time)))
    (sb-thread:make-thread (lambda () (sleep 0.2) (setf (car cancel) t)))
    (is eq :cancelled (nth-value 1 (tuatara.io:sandbox-run "sleep" '("30") :cancel cancel)))
    (true (< (- (get-internal-real-time) start) (* 3 internal-time-units-per-second))))
  ;; a program that fails says why
  (multiple-value-bind (output outcome said) (tuatara.io:sandbox-run "no-such-decoder" '())
    (declare (ignore output))
    (is eq :failed outcome)
    (true (search "no-such-decoder" said))))

(define-test (sandbox untimed-run-ended-otherwise)
  ;; no seconds given: no limit on its time, and it is still stopped by the one waiting
  (multiple-value-bind (output outcome said) (sandbox-shell "ulimit -t; echo ran" :seconds nil)
    (is eq :done outcome "~a" said)
    (is string= (format nil "unlimited~%ran~%") output))
  (let ((cancel (list nil)) (start (get-internal-real-time)))
    (sb-thread:make-thread (lambda () (sleep 0.2) (setf (car cancel) t)))
    (is eq :cancelled (nth-value 1 (tuatara.io:sandbox-run "sleep" '("30") :seconds nil :cancel cancel)))
    (true (< (- (get-internal-real-time) start) (* 3 internal-time-units-per-second)))))

(defmacro with-room-left ((octets &key on) &body body)
  "Run BODY with every drive, or the one of the places whose name holds ON,
said to have what OCTETS, evaluated each time, gives free (TUATARA.IO:FREE-OCTETS)."
  `(progn
     (sb-int:encapsulate 'tuatara.io:free-octets 'room
                         (lambda (original path)
                           (if (search ,(or on "") (namestring path)) ,octets (funcall original path))))
     (unwind-protect (progn ,@body)
       (sb-int:unencapsulate 'tuatara.io:free-octets 'room))))

(define-test (sandbox drive-written-to-watched)
  ;; a program that writes is ended once a drive it writes on has too little room left: while it prints, after it
  ;; shut its outputs, beside a caller's own watch; what others write there ends none; one that has filled it by the
  ;; time it ends is said to have
  (with-test-directory (dir)
    ;; an overlay's writes kept on a file system that can hold them
    (with-test-directory (cached :in-cache t)
      (let* ((into (namestring (merge-pathnames "into/" dir)))
             (upper (namestring (merge-pathnames "upper/" cached)))
             (work (namestring (merge-pathnames "work/" cached)))
             (standard tuatara.io::*sandbox-least-free*) (looks 0)
             (write (format nil "echo x > '~asub/file'; " into)))
        (dolist (place (list (concatenate 'string into "sub/") upper work)) (ensure-directories-exist place))
        (labels ((falling (from to)
                   ;; what is free as the program starts, then ever after
                   (if (= 1 (incf looks)) from to))
                 (run (script keys)
                   (setf looks 0)
                   (multiple-value-bind (output outcome said)
                       (apply #'tuatara.io:sandbox-run "sh" (list "-c" script) :seconds 20 keys)
                     (declare (ignore output))
                     (when (eq outcome :full) (true (search "less than the " said) "~a" said))
                     outcome))
                 (outcome (script &rest keys) (run script (list* :writable (list into) keys))))
          (with-room-left ((falling (* 4 standard) (1- standard)))
            (is eq :full (outcome (format nil "~asleep 15" write)))
            (is eq :full (outcome (format nil "exec >&- 2>&-; ~asleep 15" write)))
            (is eq :full (outcome (format nil "~asleep 15" write) :watch (constantly nil)))
            (is eq :full (outcome (format nil "echo x > '~agone'; rm '~:*~agone'; sleep 15" into))
                "a file deleted since")
            (is eq :full (outcome write :least-free standard) "it ended before the next look")
            (is eq :done (outcome write) "written whole, under the limit as it ended")
            (is eq :full (outcome (format nil "~aexit 3" write)))
            (is eq :full (outcome (format nil "~asleep 15" write) :least-free nil) "nil is the standard limit")
            (is eq :done (outcome (format nil "~asleep 1.5" write) :least-free 0) "0 is none")
            (is eq :done (outcome "sleep 1.5") "others write there")
            (is eq :done (run "sleep 1.5" '()) "writing on no drive")
            (is eq :full (outcome "sleep 15" :least-free standard) "a figure the caller gives stays as given")
            (is eq :done (outcome "sleep 1.5" :least-free (1- standard))))
          ;; one that ended well may have ignored a write that failed only when next to nothing is free
          (with-room-left ((falling (* 4 standard) (1- (expt 2 20))))
            (is eq :full (outcome write)))
          (with-room-left ((falling (* 4 standard) (expt 2 20)))
            (is eq :done (outcome write)))
          ;; a single file it may write in counts by its own stamp alone
          (let ((file (concatenate 'string into "single")))
            (alexandria:write-string-into-file "x" file)
            (with-room-left ((falling (* 4 standard) 1))
              (is eq :done (run "sleep 1.5" (list :writable (list file))) "others write there")
              (is eq :full (run (format nil "echo x > '~a'; sleep 15" file) (list :writable (list file))))))
          ;; a drive nearly full from the start is written on still, to half of what was free
          (with-room-left ((falling 1000 500))
            (is eq :done (outcome (format nil "~asleep 1.5" write))))
          (with-room-left ((falling 1000 499))
            (is eq :full (outcome (format nil "~asleep 15" write))))
          (with-room-left ((falling (* 4 standard) 1) :on "upper")
            (when (tuatara.io::bwrap-version-at-least-p 0 11)
              (is eq :full (run (format nil "echo x > '~afile'; sleep 15" into)
                                (list :overlays (list (list into upper work))))))
            (is eq :done (run "sleep 1.5" (list :overlays (list (list into upper work))))))
          (when (tuatara.io::landlock-program)
            (with-room-left ((falling (* 4 standard) 1) :on "/held/")
              (is eq :full (run "echo x > ~/file; sleep 15" (list :landlock t)) "its home in the cache")
              (is eq :done (run "sleep 1.5" (list :landlock t)))))
          ;; a drive that does not say ends nothing
          (with-room-left (nil)
            (is eq :done (outcome (format nil "~asleep 1.5" write)))
            (is eq :enough (outcome "sleep 15" :watch (constantly :enough)))))
        (when (probe-file (concatenate 'string work "work/"))
          (sb-posix:chmod (concatenate 'string work "work") #o700))))))

(define-test (sandbox memory-held-together-or-not-run)
  ;; a run whose programs are to be held together is, no process alone, and is not started where they cannot be
  (let ((ate "for i in 1 2 3; do awk 'BEGIN { s = \"a\"; while (length(s) < 40000000) s = s s; system(\"sleep 1\"); print \"ok\" }' & done; wait"))
    (flet ((run (memory &rest keys)
             (apply #'tuatara.io:sandbox-run "sh" (list "-c" (format nil "ulimit -v; ~a" ate)) :memory memory keys))
           (ok (output) (count #\k (map 'string #'code-char output))))
      (multiple-value-bind (output outcome) (run :together)
        (is eq :done outcome)
        (true (uiop:string-prefix-p "unlimited" (map 'string #'code-char output)))
        (is = 3 (ok output)))
      (true (< (ok (run (list :together (* 96 1024 1024)))) 3))
      (fail (run '(:together)))
      (fail (run :apart))))
  (with-test-directory (dir)
    (let ((mark (namestring (merge-pathnames "started" dir)))
          (scope tuatara.io::**sandbox-scope**) (held tuatara.io::**held-scope**)
          (seen tuatara.io::**scope-holds-memory**))
      (flet ((refused (memory why &rest keys)
               (multiple-value-bind (output outcome said)
                   (apply #'tuatara.io:sandbox-run "touch" (list mark) :writable (list (namestring dir)) :memory memory
                          keys)
                 (is = 0 (length output))
                 (is eq :unavailable outcome)
                 (true (search why said) "~a" said)
                 (false (tuatara.io:path-kind mark) "nothing started"))))
        (unwind-protect
             (progn
               (let ((tuatara-user:*sandbox-total-memory* nil))
                 (refused :together "*sandbox-total-memory*"))
               (refused (list :together 1) "too little memory")
               (setf tuatara.io::**scope-holds-memory** nil)
               (refused :together "is not kept here")
               ;; tried again with the sandbox, and by the next run when a try did not come to its end
               (tuatara.io:sandbox-status :again t)
               (is eq :done (nth-value 1 (tuatara.io:sandbox-run "true" '() :memory :together)))
               (setf tuatara.io::**scope-holds-memory** :untried)
               (sb-int:encapsulate 'tuatara.io:program-output 'late (constantly nil))
               (unwind-protect (refused :together "is not kept here")
                 (sb-int:unencapsulate 'tuatara.io:program-output 'late))
               (is eq :done (nth-value 1 (tuatara.io:sandbox-run "true" '() :memory (list :together (expt 2 24)))))
               (setf tuatara.io::**scope-holds-memory** seen
                     tuatara.io::**sandbox-scope** nil
                     tuatara.io::**held-scope** nil)
               (refused :together "cannot be held together")
               (refused (list :together (* 512 1024 1024)) "cannot be held together")
               (when (tuatara.io::landlock-program)
                 (refused :together "cannot be held together" :landlock t))
               ;; without it asked for, each process is held alone, as before
               (is eq :done (nth-value 1 (tuatara.io:sandbox-run "true" '()))))
          (setf tuatara.io::**sandbox-scope** scope
                tuatara.io::**held-scope** held
                tuatara.io::**scope-holds-memory** seen))))))

(define-test (sandbox shut-outputs-waited-for-without-waking)
  ;; a program that shuts its outputs and runs on is waited for until it ends, not looked at many times a second
  (let ((looks 0) (here sb-thread:*current-thread*))
    (sb-int:encapsulate 'sb-ext:process-alive-p 'counted
                        (lambda (function process)
                          (when (eq sb-thread:*current-thread* here) (incf looks))
                          (funcall function process)))
    (unwind-protect
         ;; held by Landlock, where nothing else holds its outputs open, and in bwrap
         (dolist (landlock (if (tuatara.io::landlock-program) '(t nil) '(nil)))
           (multiple-value-bind (output outcome said)
               (sandbox-shell "exec >&- 2>&-; sleep 1" :seconds 20 :landlock landlock)
             (declare (ignore output))
             (is eq :done outcome "~a" said)))
      (sb-int:unencapsulate 'sb-ext:process-alive-p 'counted))
    (true (< looks 10) "looked ~d times" looks)))

(define-test (sandbox saved-image-keeps-nothing-found-here)
  ;; what was found of the sandbox on this machine is forgotten as an image is saved, to be found again where it runs
  (let ((state tuatara.io::**sandbox-state**) (scope tuatara.io::**sandbox-scope**))
    (unwind-protect
         (progn
           (setf tuatara.io::**sandbox-state** (list :ready "found here" nil "/usr/bin/bwrap")
                 tuatara.io::**sandbox-scope** (list "/usr/bin/systemd-run")
                 (gethash "/found-here/bwrap" tuatara.io::*bwrap-versions*) "bubblewrap 0.1.0"
                 (gethash "/found-here/bwrap" tuatara.io::*bwrap-descriptor-binds*) t)
           (tuatara.io::forget-sandboxes)
           (false tuatara.io::**sandbox-state**)
           (false tuatara.io::**sandbox-scope**)
           (is = 0 (hash-table-count tuatara.io::*bwrap-versions*))
           (is = 0 (hash-table-count tuatara.io::*bwrap-descriptor-binds*)))
      (remhash "/found-here/bwrap" tuatara.io::*bwrap-versions*)
      (remhash "/found-here/bwrap" tuatara.io::*bwrap-descriptor-binds*)
      (setf tuatara.io::**sandbox-state** state
            tuatara.io::**sandbox-scope** scope))))

(define-test (sandbox calls-that-mount-refused)
  ;; every call that makes or changes a mount is refused on both processors, open_tree_attr, the newest, among them
  (dolist (entry tuatara.io::*seccomp-refused*)
    (dolist (call '(428 429 430 431 432 433 442 467))
      (true (member call (cddr entry)) "~a ~d" (first entry) call))))

(defun gone-within (mark seconds)
  "True once no process has MARK in its command line, looked for over SECONDS
of the clock, however long each look takes on a busy machine."
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop thereis (zerop (processes-running mark))
          while (< (get-internal-real-time) deadline)
          do (sleep 0.02))))

(defun kill-marked (mark)
  "Kill (SIGKILL) every process with MARK in its command line."
  (dolist (directory (uiop:subdirectories #p"/proc/"))
    (let* ((name (car (last (pathname-directory directory))))
           (line (and (every #'digit-char-p name)
                      (ignore-errors (alexandria:read-file-into-string (merge-pathnames "cmdline" directory)
                                                                       :external-format :latin-1)))))
      (when (and line (search mark line))
        (ignore-errors (sb-posix:kill (parse-integer name) sb-unix:sigkill))))))

(defun call-with-sandbox-held (mark function &key environment)
  "Start bwrap as the editor starts a sandbox, on sleep with MARK, held just
before it lets the sandbox's first process go on (its --info-fd a full pipe),
that process made and waiting; call FUNCTION with bwrap's process. Every
process with MARK is killed after, whatever FUNCTION did."
  (multiple-value-bind (in out) (sb-posix:pipe)
    (unwind-protect
         (progn
           ;; F_SETPIPE_SZ: one page, filled, so that bwrap's first write waits
           (let ((size (tuatara.io::%fcntl out 1031 4096)))
             (tuatara.io::write-octets out (make-array size :element-type '(unsigned-byte 8)) :path "a pipe"))
           (let ((process (sb-ext:run-program
                           (nth-value 2 (tuatara.io:sandbox-status))
                           (append (list "--info-fd" (princ-to-string out))
                                   (tuatara.io::sandbox-arguments (tuatara.io:sandbox-find-program "sleep")
                                                                  (list mark) nil nil
                                                                  :scratch nil))
                           :search nil :wait nil :input nil :output nil :error nil :preserve-fds (list out)
                           :environment environment)))
             (true (loop repeat 200
                         thereis (tuatara.io:session-leader process)
                         do (sleep 0.01))
                   "bwrap made the sandbox's first process")
             (sleep 0.05)
             (funcall function process)))
      (kill-marked mark)
      (sb-posix:close in)
      (sb-posix:close out))))

(define-test (sandbox ended-while-it-starts)
  ;; a helper ended while bwrap still makes its sandbox leaves nothing behind:
  ;; not the sandbox's first process, made and waiting for a go-ahead that
  ;; would never come, which no signal but SIGKILL ends
  (let ((mark (format nil "31.~d" (+ 100000 (random 900000)))))
    (call-with-sandbox-held
     mark
     (lambda (process)
       (multiple-value-bind (fd other) (sb-posix:pipe)
         (sb-posix:close other)
         (tuatara.syntax::stop-helper (tuatara.syntax::%make-helper process fd '() :own)))
       (true (gone-within mark 2))))))

(define-test (sandbox left-behind-ended)
  ;; a sandbox's first process left behind by an editor killed while bwrap
  ;; made it is ended when the sandbox is next tried; the editor's own
  ;; sandboxes are not
  (let ((mark (format nil "31.~d" (+ 100000 (random 900000))))
        (running (format nil "31.~d" (+ 100000 (random 900000))))
        (cancel (list nil)))
    (sb-thread:make-thread (lambda () (tuatara.io:sandbox-run "sleep" (list running) :cancel cancel)))
    (call-with-sandbox-held
     mark
     (lambda (process)
       (sb-ext:process-kill process sb-unix:sigkill)
       (sb-ext:process-wait process)
       (true (loop repeat 50 thereis (= 1 (processes-running mark)) do (sleep 0.02))
             "its first process left behind")
       (true (loop repeat 100 thereis (plusp (processes-running running)) do (sleep 0.02)))
       (tuatara.io:sandbox-status :again t)
       (true (gone-within mark 2))
       (true (plusp (processes-running running)) "the editor's own running sandbox kept"))
     :environment (list (tuatara.io::sandbox-mark)))
    (setf (car cancel) t)
    (true (gone-within running 3))))

(defun systemctl-output (&rest arguments)
  "What systemctl, given ARGUMENTS after --user, prints of your own service manager."
  (tuatara.io:program-output (list* (tuatara.io:find-program "systemctl") "--user" arguments)
                             :seconds 10 :environment (tuatara.io::scope-environment)))

(defun scopes-with (text)
  "The names of the scopes of your own service manager whose line in its
list, the command run in them included, has TEXT."
  (loop for line in (uiop:split-string (or (systemctl-output "list-units" "--all" "--plain" "--no-legend" "--full"
                                                             "*.scope")
                                           "")
                                       :separator '(#\Newline))
        when (search text line)
          collect (find-if (lambda (word) (search ".scope" word))
                           (remove "" (uiop:split-string line :separator " ") :test #'string=))))

(define-test (sandbox scopes-let-go)
  ;; no scope systemd-run made is left once its sandbox has ended, even one ended
  ;; while systemd-run still had the scope made, which the service manager would
  ;; otherwise keep, empty, for good
  (let ((mark (format nil "31.~d" (+ 100000 (random 900000))))
        (sleep (tuatara.io:sandbox-find-program "sleep"))
        (memory (* 256 1024 1024)))
    (true tuatara.io::**sandbox-scope**)
    (unwind-protect
         (progn
           (let ((process (tuatara.io:sandbox-start sleep (list mark) nil :memory memory)))
             (true (loop repeat 200 thereis (scopes-with mark) do (sleep 0.05)) "a sandbox started in a scope")
             (tuatara.io:end-sandbox process))
           ;; ended at every moment of their start, systemd-run's request on its way included
           (dotimes (i 160)
             (let ((process (tuatara.io:sandbox-start sleep (list mark) nil :memory memory)))
               (sleep (* (mod i 40) 0.001))
               (tuatara.io:end-sandbox process)))
           (dotimes (i 5)
             (is eq :done (nth-value 1 (tuatara.io:sandbox-run "sh" (list "-c" "true" mark)))))
           (true (loop repeat 200 thereis (null (scopes-with mark)) do (sleep 0.05))
                 "no scope left of those sandboxes"))
      (let ((left (remove nil (scopes-with mark))))
        (when left (apply #'systemctl-output "stop" "--no-block" left))))))

(define-test (sandbox scopes-left-stopped)
  ;; the scopes of an editor that has ended are stopped when the sandbox is next
  ;; tried; those of an editor running, of another namespace of processes, and
  ;; any not named by an editor are kept
  (let* ((mark (format nil "31.~d" (+ 100000 (random 900000))))
         (number (+ 1000000000 (random 1000000000)))
         (namespace (tuatara.io::pid-namespace))
         (gone (let ((process (sb-ext:run-program (tuatara.io:find-program "sleep") '("30") :wait nil)))
                 (prog1 (format nil "~d-~a" (sb-ext:process-pid process)
                                (tuatara.io::process-start-time (sb-ext:process-pid process)))
                   (sb-ext:process-kill process sb-unix:sigkill)
                   (sb-ext:process-wait process)
                   (sb-ext:process-close process))))
         (left (format nil "tuatara-sandbox-~a-~a-~d.scope" namespace gone number))
         (kept (list (format nil "tuatara-sandbox-~a-~d.scope" (tuatara.io::scope-owner) number)
                     (format nil "tuatara-sandbox-1-~a-~d.scope" gone number)
                     (format nil "tuatara-sandbox-test-~d.scope" number)))
         (processes '()))
    (unwind-protect
         (progn
           (dolist (name (cons left kept))
             (push (sb-ext:run-program (tuatara.io:find-program "systemd-run")
                                       (list "--user" "--scope" "--quiet" "--collect" "--unit" name
                                             "--" (tuatara.io:find-program "sleep") mark)
                                       :wait nil :environment (tuatara.io::scope-environment))
                   processes))
           (true (loop repeat 200 thereis (= 4 (length (scopes-with mark))) do (sleep 0.05))
                 "the four scopes made")
           (tuatara.io:sandbox-status :again t)
           (true (loop repeat 200 thereis (not (find left (scopes-with mark) :test #'equal)) do (sleep 0.05))
                 "the scope of the editor gone stopped")
           (sleep 0.5)
           (let ((there (scopes-with mark)))
             (dolist (name kept)
               (true (find name there :test #'equal) "~a kept" name))))
      (let ((there (remove nil (scopes-with mark))))
        (when there (apply #'systemctl-output "stop" there)))
      (dolist (process processes)
        (sb-ext:process-kill process sb-unix:sigkill)
        (sb-ext:process-wait process)
        (sb-ext:process-close process)))))

(define-test (sandbox ended-with-their-thread)
  ;; the sandboxes a thread started are ended before it ends, and every one
  ;; as the editor does when it ends
  (let ((mark (format nil "31.~d" (+ 100000 (random 900000)))))
    (flet ((start ()
             (multiple-value-bind (in out) (sb-posix:pipe)
               (sb-posix:close out)
               (let ((stream (sb-sys:make-fd-stream in :input t :auto-close nil)))
                 (prog1 (tuatara.io:sandbox-start (tuatara.io:sandbox-find-program "sleep") (list mark) stream)
                   (sb-posix:close in))))))
      (let* ((process nil)
             (thread (sb-thread:make-thread
                      (lambda ()
                        (setf process (start))
                        (unwind-protect (sleep 30)
                          (tuatara.io::end-sandboxes :thread sb-thread:*current-thread*))))))
        (true (loop repeat 200 thereis (= 3 (processes-running mark)) do (sleep 0.01)))
        (true (find process tuatara.io::**sandboxes** :key #'car))
        (sb-thread:terminate-thread thread)
        (sb-thread:join-thread thread :default nil)
        (true (gone-within mark 2))
        (false (find process tuatara.io::**sandboxes** :key #'car)))
      (let ((process (start)))
        (true (loop repeat 200 thereis (= 3 (processes-running mark)) do (sleep 0.01)))
        ;; the helpers parsing for the editor ended first, as the editor ends them, so that
        ;; none is left looking alive with its program gone, for the tests after this one
        (tuatara.syntax:stop-helpers)
        (tuatara.io::end-sandboxes)
        (true (gone-within mark 2))
        (false (sb-ext:process-alive-p process))))))

(define-test (sandbox outcome-said)
  ;; how a run ended badly, said one way wherever a program is run shut in
  (is eq nil (tuatara.command:sandbox-outcome-words :done ""))
  (let ((tuatara-user:*sandbox-seconds* 7))
    (is string= "magick was stopped after 7 seconds (*sandbox-seconds*)"
        (tuatara.command:sandbox-outcome-words :timeout "" :label "magick"))
    ;; a run given other seconds than the setting's says those, and names no setting
    (is string= "magick was stopped after 3 seconds"
        (tuatara.command:sandbox-outcome-words :timeout "" :label "magick" :seconds 3)))
  ;; an archive's program has the archives' own time, and is named by its own name
  (let ((tuatara-user:*archive-seconds* 3600))
    (is string= "tar was stopped after 3600 seconds (*archive-seconds*)"
        (tuatara.defaults::archive-failure-words :tar nil :timeout "" "pw")))
  (is string= "pdftotext failed: Syntax Error: no xref"
      (tuatara.command:sandbox-outcome-words :failed (format nil "Syntax Error: no xref~%more~%") :label "pdftotext"))
  (is string= "the program failed" (tuatara.command:sandbox-outcome-words :failed ""))
  (is string= "It is not run here: bwrap is not installed"
      (tuatara.command:sandbox-outcome-words :unavailable "bwrap is not installed" :label "It"))
  (is string= "It was stopped" (tuatara.command:sandbox-outcome-words :cancelled "" :label "It"))
  (is string= "It printed more than it may" (tuatara.command:sandbox-outcome-words :too-much "" :label "It"))
  (is string= "It had too little room to write in" (tuatara.command:sandbox-outcome-words :full "" :label "It"))
  (is string= "It had too little room to write in: the drive of /x/ has 1 B free"
      (tuatara.command:sandbox-outcome-words :full "the drive of /x/ has 1 B free" :label "It"))
  ;; what it said cut short on one line
  (is = (+ (length "It failed: ") 300)
      (length (tuatara.command:sandbox-outcome-words :failed (make-string 1000 :initial-element #\x) :label "It"))))

(define-test (sandbox system-calls-refused)
  ;; the seccomp filter: one more than the sandbox had without it
  (flet ((filters () (parse-integer (string-trim '(#\Newline) (sandbox-shell "sed -n 's/^Seccomp_filters:[[:space:]]*//p' /proc/self/status")))))
    (is = (1+ (let ((tuatara.io::*sandbox-seccomp* nil)) (filters))) (filters)))
  ;; no namespace made, by unshare or clone
  (multiple-value-bind (text outcome said) (sandbox-shell "unshare -U true")
    (declare (ignore text))
    (is eq :failed outcome)
    (true (search "not permitted" said) "~a" said))
  ;; sockets: local ones only
  (when (tuatara.io:sandbox-find-program "python3")
    (is string= (format nil "unix~%97~%")
        (sandbox-shell "python3 -c 'import socket
socket.socket(socket.AF_UNIX); print(\"unix\")
try: socket.socket(socket.AF_INET)
except OSError as e: print(e.errno)'")))
  ;; threads still made, through clone when clone3 is refused
  (is string= (format nil "4~%") (sandbox-shell "for i in 1 2 3 4; do sleep 0.01 & done; wait; echo 4")))

(define-test (sandbox secret-given)
  ;; a secret read on standard input, a new line after it; read past it, the
  ;; program is answered at once that there is no more, never left waiting
  (multiple-value-bind (text outcome said) (sandbox-shell "cat; echo \"ended $?\"" :secret "open sesame" :seconds 10)
    (is eq :done outcome)
    (is string= (format nil "open sesame~%ended 1~%") text)
    (true (search "temporarily unavailable" said) "~a" said))
  ;; an empty one: nothing at all, not even a new line
  (is string= (format nil "ended 1~%") (sandbox-shell "cat; echo \"ended $?\"" :secret "" :seconds 10))
  ;; one longer than the pipe holds is refused, never left to block
  (true (search "it is longer than"
                (handler-case (progn (sandbox-shell "cat" :secret (make-string 100000 :initial-element #\x)) "")
                  (tuatara.io:file-system-error (e) (princ-to-string e)))))
  ;; never among the arguments of what runs
  (false (search "hidden" (sandbox-shell "cat /proc/[0-9]*/cmdline </dev/null; true" :secret "hidden"))))

(define-test (sandbox no-special-files-made)
  ;; a program shut in makes no named pipe and no device
  (multiple-value-bind (text outcome said) (sandbox-shell "mkfifo /tmp/pipe && echo made")
    (is eq :failed outcome)
    (false (search "made" text))
    (true (search "not permitted" said) "~a" said)))

(define-test (sandbox files-given)
  ;; files shown read only, and what is in the environment besides
  (multiple-value-bind (text outcome)
      (sandbox-shell "cat /etc/tuatara/given.txt; echo \" $GIVEN\"; echo x > /etc/tuatara/given.txt 2>/dev/null && echo written; true"
                     :files '(("/etc/tuatara/given.txt" . "given text"))
                     :environment '(("GIVEN" "value")))
    (is eq :done outcome)
    (is string= (format nil "given text value~%") text)))

(define-test (sandbox file-given-where-one-is-left-alone)
  ;; a file to be given at a path where another file is already: refused, and the file there is left as it was,
  ;; not taken away as if it had been made for the program
  (let ((path (format nil "/tmp/tuatara-test-given-~a" (tuatara.io::random-name))))
    (alexandria:write-string-into-file "another program's" path)
    (unwind-protect
         (progn
           (fail (tuatara.io::make-shut-in-run (list (cons path "given text")) nil) 'tuatara.io:file-system-error)
           (true (probe-file path) "the file there is kept")
           (is string= "another program's" (alexandria:read-file-into-string path)))
      (when (probe-file path) (delete-file path)))))

(define-test (sandbox file-given-as-a-sealed-copy)
  ;; a file given by its descriptor: the program reads and seeks in a copy at the path given, never the file, its
  ;; name or what is beside it, and the file's access time stays as it was
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "archive.bin" dir)))
          (beside (namestring (merge-pathnames "beside.txt" dir))))
      (alexandria:write-string-into-file "0123456789" path)
      (alexandria:write-string-into-file "other evidence" beside)
      (sb-posix:utimes path 946681200 946681200)
      (let ((fd (tuatara.io:open-for-reading path t)))
        (unwind-protect
             (multiple-value-bind (text outcome said)
                 (sandbox-shell (format nil "tail -c 3 /tmp/archive.bin; echo; echo x >> /tmp/archive.bin 2>/dev/null ~
                                             && echo written; ls '~a' 2>/dev/null || echo unseen"
                                        (namestring dir))
                                :files (list (cons "/tmp/archive.bin" fd)))
               (is eq :done outcome "~a" said)
               (is equal '("789" "unseen") (remove "" (uiop:split-string text :separator '(#\Newline)) :test #'string=)))
          (sb-posix:close fd)))
      (is = 946681200 (sb-posix:stat-atime (sb-posix:stat path)))
      (is string= "0123456789" (alexandria:read-file-into-string path)))))

(define-test (sandbox held-reaches-no-socket-nor-signal)
  ;; a program held by Landlock from the editor makes no socket, so reaches none of yours (one listening here
  ;; in the test's directory), and signals no process, the editor among them; its home and its filter are in
  ;; no shared /tmp
  (when (tuatara.io::landlock-program)
    (with-test-directory (dir)
      (let ((path (namestring (merge-pathnames "bus" dir)))
            (listener (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
        (unwind-protect
             (progn
               (sb-bsd-sockets:socket-bind listener path)
               (sb-bsd-sockets:socket-listen listener 1)
               (when (tuatara.io:sandbox-find-program "python3")
                 (multiple-value-bind (text outcome)
                     (sandbox-shell (format nil "python3 -c 'import socket~%s = socket.socket(socket.AF_UNIX)~%~
                                                 s.connect(\"~a\")~%print(\"connected\")'" path)
                                    :landlock t)
                   (false (search "connected" text))
                   (is eq :failed outcome)))
               (multiple-value-bind (text outcome)
                   (sandbox-shell (format nil "kill -0 ~d && echo signalled" (sb-posix:getpid)) :landlock t)
                 (false (search "signalled" text))
                 (is eq :failed outcome)))
          (sb-bsd-sockets:socket-close listener))))
    (flet ((filters-in-tmp ()
             (count-if (lambda (entry) (uiop:string-prefix-p "tuatara-filter-" (first entry)))
                       (tuatara.io:directory-entries "/tmp/"))))
      (let ((before (filters-in-tmp)) (kept tuatara.io::**landlock**))
        (setf tuatara.io::**landlock** nil)
        (unwind-protect
             (multiple-value-bind (text outcome) (sandbox-shell "echo \"$HOME\"" :landlock t)
               (is eq :done outcome)
               (true (uiop:string-prefix-p (tuatara.io::held-runs-directory) text) "~a" text))
          (setf tuatara.io::**landlock** kept))
        (is = before (filters-in-tmp))))))

(define-test (sandbox held-reads-only-what-it-needs-of-etc)
  ;; a program held by Landlock reads where libraries are found, as one shut in does, not the rest of /etc
  (when (tuatara.io::landlock-program)
    (multiple-value-bind (text outcome said)
        (sandbox-shell (format nil "head -c 1 /etc/ld.so.cache >/dev/null && echo cache; ~
                                    cat /etc/passwd >/dev/null 2>&1 || echo refused")
                       :landlock t)
      (is eq :done outcome "~a" said)
      (is equal '("cache" "refused") (remove "" (uiop:split-string text :separator '(#\Newline)) :test #'string=)))))

(define-test (sandbox places-reaching-outside-refused)
  ;; /tmp and the sandbox's other own directories, and the directory of your programs' sockets or one holding
  ;; it, are never shown: through a socket there a program outside the sandbox would act for the one shut in
  (let ((sockets (format nil "/run/user/~d" (sb-posix:getuid))))
    (dolist (place (list "/tmp/" "/tmp" "/etc" "/dev" sockets "/run" "/run/user"))
      (fail (tuatara.io::mount-arguments (list place) '() '()) tuatara.io:file-system-error "~a" place)
      (fail (tuatara.io::mount-arguments '() (list place) '()) tuatara.io:file-system-error "~a to write" place))
    (fail (tuatara.io::mount-arguments (list (cons "/tmp" "/shown")) '() '()) tuatara.io:file-system-error)
    (fail (tuatara.io:sandbox-run "true" '() :directories '("/tmp/")) tuatara.io:file-system-error))
  ;; the system's sockets neither, under /run however it is written, but where drives are mounted
  (dolist (place '("/run/dbus" "/run/dbus/system_bus_socket" "/var/run/dbus" "/run/podman"))
    (true (tuatara.io::place-unshown-why place) "~a" place))
  (false (tuatara.io::place-unshown-why "/run/media/someone/stick"))
  ;; a directory within /tmp, a single file, and the root (never shown, and no error) are let by
  (true (search '("--ro-bind-try" "/tmp/tuatara-test-dir" "/tmp/tuatara-test-dir")
                (tuatara.io::mount-arguments '("/tmp/tuatara-test-dir") '() '()) :test #'equal))
  (true (search '("--ro-bind-try" "/etc/hostname" "/etc/hostname")
                (tuatara.io::mount-arguments '("/etc/hostname") '() '()) :test #'equal))
  (is equal '() (tuatara.io::mount-arguments '("/") '() '())))

(define-test (sandbox imagemagick-policy)
  ;; ImageMagick reads the image formats it is told and nothing else, and starts no program
  (when (tuatara.io:sandbox-find-program "magick")
    (with-test-directory (dir)
      (let ((ps (merge-pathnames "page.ps" dir)) (mvg (merge-pathnames "draw.mvg" dir)))
        (alexandria:write-string-into-file (format nil "%!PS~%10 10 moveto (hi) show showpage~%") ps)
        (alexandria:write-string-into-file (format nil "viewbox 0 0 10 10~%rectangle 0 0 5 5~%") mvg)
        (dolist (case (list (list ps "PS") (list mvg "MVG") (list mvg "TXT")))
          (destructuring-bind (path format) case
            (multiple-value-bind (output outcome said)
                (apply #'tuatara.io:sandbox-run-on-file
                       (namestring path) "magick"
                       (list (format nil "~a:-[0]" format) "PAM:-")
                       (tuatara.defaults::magick-sandbox))
              (declare (ignore output))
              (is eq :failed outcome "~a" format)
              (true (search "security policy" said) "~a: ~a" format said))))
        ;; the same MVG read without the policy is drawn: the policy is what refuses it
        (is eq :done (nth-value 1 (tuatara.io:sandbox-run-on-file (namestring mvg) "magick" (list "MVG:-[0]" "PAM:-"))))))))

(define-test (sandbox directories-shown)
  ;; a directory shown read only where it is, one to write in, one whose writes go elsewhere, and where it starts;
  ;; the writes kept in the tests' cache, on a file system that can hold them, as the editor's own are
  (with-test-directory (dir)
    (with-test-directory (cached :in-cache t)
      (let* ((root (string-right-trim "/" (namestring dir)))
             (shown (format nil "~a/shown" root)) (written (format nil "~a/written" root))
             (lower (format nil "~a/lower" root)) (upper (format nil "~aupper" (namestring cached)))
             (work (format nil "~awork" (namestring cached))) (hidden (format nil "~a/hidden" root)))
        (dolist (d (list shown written lower upper work hidden)) (ensure-directories-exist (format nil "~a/" d)))
        (alexandria:write-string-into-file "shown" (format nil "~a/a.txt" shown))
        (alexandria:write-string-into-file "lower" (format nil "~a/l.txt" lower))
        (alexandria:write-string-into-file "hidden" (format nil "~a/h.txt" hidden))
        (multiple-value-bind (text outcome said)
            (sandbox-shell (format nil "pwd; cat ~a/a.txt; echo; echo x > ~a/b.txt || echo refused;
echo made > made.txt; cat ~a/l.txt; echo; echo new > ~a/n.txt && cat ~a/n.txt; cat ~a/h.txt 2>/dev/null || echo unseen"
                                   shown shown lower lower lower hidden)
                           :directories (list shown) :writable (list written) :overlays (list (list lower upper work))
                           :directory written :output-limit 4096)
          (is eq :done outcome "~a" said)
          (is equal (list written "shown" "refused" "lower" "new" "unseen")
              (remove "" (uiop:split-string text :separator '(#\Newline)) :test #'string=)))
        ;; written where it may, the directory seemingly written in as it was, its writes kept apart
        (is string= (format nil "made~%") (alexandria:read-file-into-string (format nil "~a/made.txt" written)))
        (false (probe-file (format nil "~a/b.txt" shown)))
        (false (probe-file (format nil "~a/n.txt" lower)))
        (when (tuatara.io::bwrap-version-at-least-p 0 11)
          (is string= (format nil "new~%") (alexandria:read-file-into-string (format nil "~a/n.txt" upper))))
        ;; the system's own directory in WORK, left unreadable, made removable
        (when (probe-file (format nil "~a/work/" work)) (sb-posix:chmod (format nil "~a/work" work) #o700))
        ;; writes kept where they cannot be (a container's own directories, overlayfs): the directory shown read
        ;; only, the program run all the same
        (let ((elsewhere (format nil "~a/upper-on-overlayfs" root)))
          (ensure-directories-exist (format nil "~a/" elsewhere))
          (ensure-directories-exist (format nil "~a-work/" elsewhere))
          (sb-int:encapsulate 'tuatara.io::path-file-system 'overlayfs
                              (lambda (function path &rest arguments)
                                (if (equal path elsewhere) #x794c7630 (apply function path arguments))))
          (unwind-protect
               (multiple-value-bind (text outcome said)
                   (sandbox-shell (format nil "cat ~a/l.txt; echo; echo new > ~a/m.txt || echo refused" lower lower)
                                  :overlays (list (list lower elsewhere (format nil "~a-work" elsewhere))))
                 (is eq :done outcome "~a" said)
                 (is equal '("lower" "refused")
                     (remove "" (uiop:split-string text :separator '(#\Newline)) :test #'string=)))
            ;; shown read only by a descriptor opened where it was checked, never by its name
            (let* ((opened (list '()))
                   (arguments (tuatara.io::mount-arguments
                               '() '() (list (list lower elsewhere (format nil "~a-work" elsewhere))) :opened opened)))
              (unwind-protect
                   (progn (true (find "--ro-bind-fd" arguments :test #'string=))
                          (false (find "--ro-bind-try" arguments :test #'string=)))
                (mapc #'sb-posix:close (car opened))))
            (sb-int:unencapsulate 'tuatara.io::path-file-system 'overlayfs))
          (false (probe-file (format nil "~a/m.txt" lower)))
          ;; but kept on any other file system, ZFS say, where the system takes them
          (when (tuatara.io::bwrap-version-at-least-p 0 11)
            (sb-int:encapsulate 'tuatara.io::path-file-system 'zfs
                                (lambda (function path &rest arguments)
                                  (if (equal path elsewhere) tuatara.io::+zfs-magic+ (apply function path arguments))))
            (unwind-protect
                 (true (find "--overlay" (tuatara.io::mount-arguments '() '() (list (list lower elsewhere work)))
                             :test #'string=))
              (sb-int:unencapsulate 'tuatara.io::path-file-system 'zfs)))))))
  ;; a directory reached through a link at the root (/home to /var/home) is found either way; a home that is no
  ;; one's is named, as the tests' own lies elsewhere and the developer's is not to be looked in
  (let ((arguments (tuatara.io::mount-arguments (list (format nil "/home/tuatara-test-nobody-~d/projects"
                                                              (sb-posix:getpid)))
                                                '() '())))
    (when (ignore-errors (sb-posix:readlink "/home"))
      (true (search (list "--symlink" (sb-posix:readlink "/home") "/home") arguments :test #'equal))))
  ;; a directory reached through a link into /tmp (~/scratch to /tmp/scratch): found by the path through the link
  (with-test-directory (dir)
    (let* ((real (namestring (ensure-directories-exist (format nil
                                                               "/tmp/tuatara-test-~d-~36r/"
                                                               (sb-posix:getpid)
                                                               (random (expt 36 8))))))
           (link (format nil "~alinked" (namestring dir))))
      (unwind-protect
           (progn
             (alexandria:write-string-into-file "found" (format nil "~an.txt" real))
             (sb-posix:symlink (string-right-trim "/" real) link)
             (is string= "found"
                 (sandbox-shell (format nil "cat ~a/n.txt" link) :directories (list link) :directory link)))
        (uiop:delete-directory-tree (pathname real) :validate (lambda (p) (search "/tmp/tuatara-test-" (namestring p)))))))
  ;; a directory in another is shown after it, so that it is seen
  (let ((arguments (tuatara.io::mount-arguments '(("/x/a/b" . "/x/a/b")) '(("/x/a" . "/x/a")) '())))
    (true (< (position "/x/a" arguments :test #'string=) (position "/x/a/b" arguments :test #'string=))))
  ;; what it prints let go when no limit is given; no limit on the files it writes
  (multiple-value-bind (output outcome) (tuatara.io:sandbox-run "head" '("-c" "100000" "/dev/zero") :output-limit nil)
    (is = 0 (length output))
    (is eq :done outcome))
  (is string= (format nil "unlimited~%") (sandbox-shell "ulimit -f" :file-limit nil)))

;; bwrap 0.11 and later: an overlay's source is followed from a descriptor opened where it was checked
(define-test (sandbox overlay-source-given-by-descriptor)
  (when (tuatara.io::bwrap-version-at-least-p 0 11)
    (with-test-directory (dir)
      (let* ((root (string-right-trim "/" (namestring dir)))
             (lower (format nil "~a/lower" root)) (upper (format nil "~a/upper" root))
             (work (format nil "~a/work" root))
             (opened (list '())))
        (dolist (d (list lower upper work)) (ensure-directories-exist (format nil "~a/" d)))
        (sb-int:encapsulate 'tuatara.io::path-file-system 'zfs
                            (lambda (function path &rest arguments)
                              (if (equal path upper) tuatara.io::+zfs-magic+ (apply function path arguments))))
        (unwind-protect
             (let* ((arguments (tuatara.io::mount-arguments '() '() (list (list lower upper work)) :opened opened))
                    (source (second (member "--overlay-src" arguments :test #'string=))))
               (is = 1 (length (car opened)))
               (is string= (format nil "/proc/self/fd/~d" (first (car opened))) source))
          (sb-int:unencapsulate 'tuatara.io::path-file-system 'zfs)
          (mapc #'sb-posix:close (car opened)))))))

(define-test (sandbox links-out-of-directories-not-yet-made)
  ;; a path is within a directory only where it really leads, however much of it is not there yet
  (with-test-directory (dir)
    (let* ((top (tuatara.io:real-path (namestring dir)))
           (safe (concatenate 'string top "/safe"))
           (outside (concatenate 'string top "/outside")))
      (ensure-directories-exist (concatenate 'string safe "/"))
      (ensure-directories-exist (concatenate 'string outside "/"))
      (sb-posix:symlink outside (concatenate 'string safe "/link"))
      (true (tuatara.io:really-within-p (concatenate 'string safe "/new/deeper/file") safe))
      (false (tuatara.io:really-within-p (concatenate 'string safe "/link/new/file") safe) "two levels not there")
      (false (tuatara.io:really-within-p (concatenate 'string safe "/link/file") safe) "one level not there")
      (false (tuatara.io:really-within-p (concatenate 'string safe "/new/../link/file") safe) "back into the link")
      (is string= (concatenate 'string outside "/new/file")
          (tuatara.io::real-path-so-far (concatenate 'string safe "/link/new/file")))
      (is string= (concatenate 'string outside "/file")
          (tuatara.io::real-path-so-far (concatenate 'string safe "/new/../link/file")))
      ;; links to what is not there yet, one by way of another, from the root and from beside them
      (flet ((link (target name) (sb-posix:symlink target (concatenate 'string safe "/" name))))
        (link (concatenate 'string outside "/later") "whole")
        (link "../outside/later/on" "beside")
        (link "whole/deeper" "two")
        (link "new/file" "inside")
        (link "round" "round"))
      (loop for (name real) in '(("whole" "outside/later") ("whole/x" "outside/later/x") ("beside/x" "outside/later/on/x")
                                 ("two/x" "outside/later/deeper/x") ("new/../two/x" "outside/later/deeper/x")
                                 ("inside" "safe/new/file") ("inside/x" "safe/new/file/x") ("round" "safe/round"))
            for path = (concatenate 'string safe "/" name)
            do (is string= (concatenate 'string top "/" real) (tuatara.io::real-path-so-far path))
               (is eq (uiop:string-prefix-p "safe/" real) (tuatara.io:really-within-p path safe) "~a" name)))))

(define-test (sandbox program-not-started-reported)
  ;; a program that cannot be started gives no output and no success, and debug mode keeps why
  (drain-debug-reports)
  (unwind-protect
       (progn
         (tuatara.runtime:set-debug t)
         (multiple-value-bind (output ok) (tuatara.io:program-output (list "/nonexistent-tuatara-program") :seconds 5)
           (false output)
           (false ok))
         (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                            while report collect (princ-to-string (fourth report)))))
           (true (find-if (lambda (text) (search "running /nonexistent-tuatara-program failed" text)) texts)
                 "~s" texts)))
    (drain-debug-reports)))

(define-test (sandbox program-output-read-in-blocks)
  ;; a program's output read a block at a time: little made besides the text given back
  ;; (4 octets a character); 9 octets a character when it was read a character at a time
  (let* ((size (* 8 1024 1024))
         (consed (loop repeat 3
                       minimize (let ((before (bytes-consed)))
                                  (let ((text (tuatara.io:program-output (list (tuatara.io:find-program "head") "-c"
                                                                               (princ-to-string size) "/dev/zero")
                                                                         :seconds 30)))
                                    (is = size (length text)))
                                  (- (bytes-consed) before)))))
    (true (< (- consed (* 4 size)) (* 3 size)) "~,1f octets made for each octet of output" (/ consed size))))

(define-test (sandbox output-in-small-reads-kept-small)
  ;; a program that prints an octet at a time costs little more than what it printed, or one shut in could fill
  ;; the editor's memory long before its limit
  (let ((text (tuatara.text:string-octets (format nil "~{~d ~}" (alexandria:iota 5000)))) (gathered '()))
    (sb-int:encapsulate 'tuatara.io::read-fd-into 'one
                        (lambda (function fd octets &rest keys &key (start 0) &allow-other-keys)
                          (apply function fd octets :end (1+ start) keys)))
    (sb-int:encapsulate 'tuatara.io::wipe-octet-pieces 'kept
                        (lambda (function pieces) (push pieces gathered) (funcall function pieces)))
    (unwind-protect
         (multiple-value-bind (read write) (sb-posix:pipe)
           ;; written as it is read, as a program writes: a pipe may hold as little as one page (F_SETPIPE_SZ
           ;; here, the system for an account with many pipes open), less than the text
           (tuatara.io::%fcntl write 1031 4096)
           (let ((writer (sb-thread:make-thread
                          (lambda ()
                            (unwind-protect (ignore-errors (tuatara.io:write-octets write text :path "test"))
                              (sb-posix:close write))))))
             (unwind-protect
                  (is equalp text (first (tuatara.io::read-outputs (list read) '(nil) '(nil) :wipe t)))
               ;; closed first: a writer still waiting then gives up
               (sb-posix:close read)
               (sb-thread:join-thread writer :default nil))))
      (sb-int:unencapsulate 'tuatara.io::read-fd-into 'one)
      (sb-int:unencapsulate 'tuatara.io::wipe-octet-pieces 'kept))
    (let ((vectors (mapcar #'first (tuatara.io::octet-pieces-pieces (first gathered)))))
      (true (< (length vectors) 20) "~d vectors for ~d octets" (length vectors) (length text))
      (true (<= (reduce #'+ vectors :key #'length) (* 2 (length text))))
      ;; what was gathered in them is wiped as well
      (true (every (lambda (vector) (every #'zerop vector)) vectors)))))

(define-test (sandbox octets-gathered-in-order)
  ;; octets copied in and vectors kept as they are, mixed, are joined in the order they came, and a vector kept
  ;; is never written in
  (let* ((random (sb-ext:seed-random-state 24)) (pieces (tuatara.io:make-octet-pieces)) (all '()) (kept '()))
    (loop repeat 400
          do (let* ((n (random (if (zerop (random 20 random)) 90000 40) random))
                    (octets (make-array (+ n (random 9 random)) :element-type '(unsigned-byte 8))))
               (map-into octets (lambda () (random 256 random)))
               (push (subseq octets 0 n) all)
               (cond ((zerop (random 3 random))
                      (push (cons octets (copy-seq octets)) kept)
                      (tuatara.io:add-octet-piece pieces octets n))
                     (t (tuatara.io::gather-octets pieces octets n)
                        ;; its octets are copied: the vector is free for the next
                        (fill octets 0)))))
    (is equalp (apply #'concatenate '(vector (unsigned-byte 8)) (reverse all)) (tuatara.io:joined-octets pieces))
    (true (every (lambda (pair) (equalp (car pair) (cdr pair))) kept))))

(define-test (sandbox command-words)
  ;; a command line split as a shell splits it, no shell running; with :escapes a backslash
  ;; outside quotes is itself, and within double quotes begins one of a few escapes
  (is equal
      '("-H" "-a" "1,0" " " "#" "'" "\"")
      (tuatara.text:command-words "-H -a 1,0 \" \" '#' \"'\" '\"'" :backslash :escapes))
  (is equal (list (string #\Tab)) (tuatara.text:command-words "\"\\t\"" :backslash :escapes))
  (is equal '("C:\\data") (tuatara.text:command-words "'C:\\data'" :backslash :escapes))
  (is equal '("C:\\Users\\x") (tuatara.text:command-words "C:\\Users\\x" :backslash :escapes))
  (false (nth-value 1 (tuatara.text:command-words "\"C:\\data\"" :backslash :escapes)))
  (true (search "\\d" (nth-value 2 (tuatara.text:command-words "\"C:\\data\"" :backslash :escapes))))
  (is equal '("-H" "--arr") (tuatara.text:command-words (format nil "-H~%--arr~%")))
  (is equal '("") (tuatara.text:command-words "''"))
  (false (nth-value 1 (tuatara.text:command-words "-H \"open" :backslash :escapes))))

(define-test (sandbox filtered-through-a-program)
  ;; text written to a program a piece at a time, what it prints and says read meanwhile
  (let ((text (tuatara.text:string-octets (with-output-to-string (out) (dotimes (i 50000) (format out "line ~d~%" i))))))
    (multiple-value-bind (output said exit too-much)
        (tuatara.io:filter-through-program
         (list (tuatara.io:find-program "sh") "-c" "tr a-z A-Z; echo done >&2")
         (lambda (fd) (loop for at from 0 below (length text) by 4096
                            do (tuatara.io:write-octets fd text
                                                        :start at
                                                        :end (min (length text) (+ at 4096))
                                                        :path "a test"))))
      (is = (length text) (length output))
      (true (search "LINE 49999" (tuatara.text:octets-string output)))
      (is string= "done" (string-trim '(#\Newline) said))
      (is eql 0 exit)
      (false too-much)))
  ;; printing more than the limit: ended, nothing taken
  (multiple-value-bind (output said exit too-much)
      (tuatara.io:filter-through-program (list (tuatara.io:find-program "yes"))
                                         (lambda (fd) (declare (ignore fd)))
                                         :limit 100000)
    (declare (ignore said))
    (false output)
    (false exit)
    (true too-much))
  ;; one that prints more than the limit and pays no heed to SIGTERM is killed, not waited on without end (it
  ;; kills itself after half a minute, should it be left)
  (let* ((script "trap '' TERM; (sleep 30; kill -9 $$) & while :; do echo xxxxxxxxxxxxxxxxxxxxxxxxxxxxxx; done")
         (thread (sb-thread:make-thread
                  (lambda ()
                    (multiple-value-list
                     (tuatara.io:filter-through-program (list (tuatara.io:find-program "sh") "-c" script) nil
                                                        :limit 1000))))))
    (destructuring-bind (&optional output said exit too-much)
        (sb-thread:join-thread thread :timeout (+ 10 tuatara.io::*program-end-grace*) :default '(:waiting))
      (declare (ignore said))
      (false output)
      (false exit)
      (true (eq too-much t) "ended once it printed too much, though it took no heed of SIGTERM"))))

(define-test (sandbox program-given-seconds)
  ;; a program given seconds is ended with what it started once they pass, though it pays no heed to SIGTERM,
  ;; what it printed so far kept and no exit code given
  (let ((began (get-internal-real-time)))
    (multiple-value-bind (output said exit too-much)
        (tuatara.io:filter-through-program
         (list (tuatara.io:find-program "sh") "-c" "trap '' TERM; sleep 60 & echo $!; echo $$; wait")
         nil :seconds 1)
      (declare (ignore said))
      ;; far short of the minute its sleep would last, a busy machine starting and ending programs slowly
      (true (< (tuatara.runtime:seconds-since began) (+ 20 tuatara.io::*program-end-grace*))
            "waited for no longer than its seconds and its ending")
      (false exit)
      (false too-much)
      (let ((pids (uiop:split-string (string-trim '(#\Newline) (tuatara.text:octets-string output))
                                     :separator '(#\Newline))))
        (is = 2 (length pids))
        (dolist (pid pids)
          (true (wait-until (lambda () (not (probe-file (format nil "/proc/~a/" pid)))) 10)
                "~a is ended, killed once it did not end when asked" pid)))))
  ;; printing more than the limit with TRUNCATE: the first octets kept, the rest read and let go
  (multiple-value-bind (output said exit too-much)
      (tuatara.io:filter-through-program (list (tuatara.io:find-program "head") "-c" "100000" "/dev/zero") nil
                                         :limit 1000 :truncate t :seconds 10)
    (declare (ignore said))
    (is = 1000 (length output))
    (is eql 0 exit)
    (true too-much))
  ;; what it reads given as a file in place of WRITE
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "kea.txt" dir) "kea seen")))
      (is string= "kea seen" (tuatara.text:octets-string
                              (tuatara.io:filter-through-program (list (tuatara.io:find-program "cat")) nil
                                                                 :input path :seconds 10))))))

(define-test (sandbox program-ended-once)
  ;; a program kept on the editor's own terminal (:INPUT T, as ssh asking for a password is) is ended at its
  ;; deadline too, by one ending; one whose output cannot be read is ended, not waited for without end
  (let ((endings 0))
    (sb-int:encapsulate 'tuatara.io::end-unwanted-program 'counted
                        (lambda (function &rest arguments) (incf endings) (apply function arguments)))
    (unwind-protect
         (multiple-value-bind (output said exit)
             (tuatara.io:filter-through-program
              (list (tuatara.io:find-program "sh") "-c" "trap '' TERM; echo $$; sleep 60") nil :input t :seconds 1)
           (declare (ignore said))
           (false exit)
           (let ((pid (string-trim '(#\Newline) (tuatara.text:octets-string output))))
             (true (wait-until (lambda () (not (probe-file (format nil "/proc/~a/" pid)))) 10) "~a is ended" pid))
           (is = 1 endings "ended once"))
      (sb-int:unencapsulate 'tuatara.io::end-unwanted-program 'counted)))
  (sb-int:encapsulate 'tuatara.io::read-outputs 'failing
                      (lambda (function &rest arguments)
                        (declare (ignore function arguments))
                        (error "the pipes cannot be read")))
  (unwind-protect
       (let ((began (get-internal-real-time)))
         (false (nth-value 2 (tuatara.io:filter-through-program (list (tuatara.io:find-program "sleep") "60") nil)))
         (true (< (tuatara.runtime:seconds-since began) 10) "ended, not waited for"))
    (sb-int:unencapsulate 'tuatara.io::read-outputs 'failing)
    (drain-debug-reports)))

(define-test (sandbox later-setting-taken)
  ;; of two settings of one variable, the later is the one a program is given
  (let ((environment (tuatara.io:restricted-environment '() "PATH=/usr/bin" "TZ=Pacific/Auckland" "PATH=/kept")))
    (is equal '("PATH=/kept") (remove-if-not (lambda (setting) (uiop:string-prefix-p "PATH=" setting)) environment))
    (true (member "TZ=Pacific/Auckland" environment :test #'string=))))

(define-test (sandbox lowercase-hex-told)
  ;; one test for the lower-case hex of a SHA-256 sum
  (let ((sum (make-string 64 :initial-element #\a)))
    (true (tuatara.text:lowercase-hex-p sum 64))
    (true (tuatara.text:lowercase-hex-p "0123456789abcdef"))
    (false (tuatara.text:lowercase-hex-p sum 40))
    (false (tuatara.text:lowercase-hex-p (concatenate 'string "A" (subseq sum 1)) 64))
    (false (tuatara.text:lowercase-hex-p (concatenate 'string "g" (subseq sum 1)) 64))
    (false (tuatara.text:lowercase-hex-p ""))))

(define-test (sandbox versions-compared)
  ;; one reading of a version for bwrap and OpenSSH, and one comparison
  (is equal '(0 11 0) (tuatara.text:software-version-numbers (format nil "bubblewrap 0.11.0~%")))
  (is equal '(9 9) (tuatara.text:software-version-numbers "OpenSSH_9.9p1, OpenSSL 3.2.2 4 Jun 2024" "OpenSSH_"))
  (is equal '(10 2) (tuatara.text:software-version-numbers "OpenSSH_10.2p1 Debian" "OpenSSH_"))
  (false (tuatara.text:software-version-numbers "no version here"))
  (false (tuatara.text:software-version-numbers "OpenSSL 3.2.2" "OpenSSH_"))
  (true (tuatara.text:software-version-at-least-p '(8 9) '(8 9)))
  (true (tuatara.text:software-version-at-least-p '(10 0) '(8 9)))
  (true (tuatara.text:software-version-at-least-p '(0 11 0) '(0 11)))
  (false (tuatara.text:software-version-at-least-p '(8 8) '(8 9)))
  (false (tuatara.text:software-version-at-least-p '(0 9) '(0 10)))
  (true (tuatara.text:software-version-at-least-p '(1) '(0 99)))
  (false (tuatara.text:software-version-at-least-p '(0) '(0 1)))
  ;; a pre-release comes before its release, alpha before beta before rc
  (is equal '(0 90 13 -1 1) (tuatara.text:software-version-numbers "0.90.13-rc1"))
  (false (tuatara.text:software-version-at-least-p (tuatara.text:software-version-numbers "0.90.13-rc1") '(0 90 13)))
  (true (tuatara.text:software-version-at-least-p (tuatara.text:software-version-numbers "0.90.13-rc1") '(0 90 12)))
  (true (tuatara.text:software-version-at-least-p (tuatara.text:software-version-numbers "0.90.13")
                                       (tuatara.text:software-version-numbers "0.90.13-rc2")))
  (false (tuatara.text:software-version-at-least-p (tuatara.text:software-version-numbers "0.90.13-beta.3")
                                        (tuatara.text:software-version-numbers "0.90.13-rc1")))
  (true (tuatara.text:software-version-at-least-p (tuatara.text:software-version-numbers "0.90.13-rc2")
                                       (tuatara.text:software-version-numbers "0.90.13-rc1"))))

(define-test (sandbox limits-set-by-every-shell)
  ;; the limits are set by the system's /bin/sh, which on Debian and Ubuntu is dash: its ulimit names
  ;; the process limit -p, not -u. Run here by bash made to answer as dash does, the limits are set
  ;; all the same and the program run
  (let* ((arguments (tuatara.io::sandbox-arguments "/bin/bash"
                                                   '("-c" "ulimit -u; ulimit -t") 7 nil
                                                   :file-limit nil
                                                   :processes 77))
         (shell (member "/bin/sh" arguments :test #'equal))
         (as-dash "ulimit() { case \"$1\" in -u) echo \"ulimit: Illegal option -u\" >&2; return 2;; -p) shift; builtin ulimit -u \"$@\";; *) builtin ulimit \"$@\";; esac; }; "))
    (true shell)
    (is equal "-c" (second shell))
    (is equal (format nil "77~%7~%")
        (uiop:run-program (list* "bash" "-c" (concatenate 'string as-dash (third shell)) (nthcdr 3 shell))
                          :output :string :ignore-error-status t))))

(define-test (sandbox processes-as-many-as-asked-for)
  ;; a program may be given more processes than *SANDBOX-PROCESS-LIMIT*, or fewer, and is held to them
  (is string= (format nil "300~%") (sandbox-shell "ulimit -u" :processes 300))
  (is string= (format nil "~d~%" tuatara.io::*sandbox-process-limit*) (sandbox-shell "ulimit -u"))
  ;; a shell refused a process says so, and may wait and try again: how its script ends tells nothing
  (flet ((refused-one-of-a-hundred-p (processes)
           (let ((said (nth-value 2 (sandbox-shell "i=0; while [ $i -lt 100 ]; do sleep 2 & i=$((i+1)); done; wait"
                                                   :processes processes))))
             (and said (search "fork" said) t))))
    (false (refused-one-of-a-hundred-p 300))
    (true (refused-one-of-a-hundred-p 64)))
  ;; held by Landlock, its scope counts them
  (when (and (tuatara.io::landlock-program) (tuatara.io::held-scope))
    (let ((scoped '()))
      (sb-int:encapsulate 'tuatara.io::scope-arguments 'tasks-seen
                          (lambda (function total unit &rest keys)
                            (push (getf keys :tasks) scoped)
                            (apply function total unit keys)))
      (unwind-protect (sandbox-shell "true" :landlock t :processes 300)
        (sb-int:unencapsulate 'tuatara.io::scope-arguments 'tasks-seen))
      (is equal '(300) scoped))))

(define-test (sandbox starting-thread-never-waited-for-forever)
  ;; a start that ends with a condition no error, or takes too long, is
  ;; given up with that said, and the next start goes on as before
  (multiple-value-bind (result condition) (tuatara.io:in-starter (lambda () (error 'storage-condition)))
    (false result)
    (true (typep condition 'storage-condition)))
  (let ((tuatara.io::*starter-wait* 0.5)
        (began (get-internal-real-time)))
    (multiple-value-bind (result condition) (tuatara.io:in-starter (lambda () (sleep 3) :late))
      (false result)
      (true condition)
      (true (< (tuatara.runtime:seconds-since began) 2))))
  (is eq :fine (tuatara.io:in-starter (lambda () :fine))))

(define-test (sandbox program-in-the-editors-group-ended)
  ;; a program left in the editor's own process group, to keep its terminal, is ended all the same, and its end
  ;; waited for no longer than that takes
  (let* ((process (sb-ext:run-program (tuatara.io:find-program "sleep") '("20") :wait nil :input t))
         (ender (sb-thread:make-thread (lambda () (tuatara.io:end-sandbox process) :ended) :name "test ender")))
    (unwind-protect
         (progn (is eq :ended (sb-thread:join-thread ender :default :waiting :timeout 5))
                (false (sb-ext:process-alive-p process)))
      (ignore-errors (sb-ext:process-kill process sb-unix:sigkill)))))

(define-test (sandbox start-given-up-ends-its-program-elsewhere)
  ;; a program started for a start given up on is ended from the starting thread without waiting there for its
  ;; end, which would hold up every start after it
  (let ((waits '()) (process nil) (tuatara.io::*at-once-wait* 0.05))
    (sb-int:encapsulate 'tuatara.io:end-sandbox 'noted
                        (lambda (function process &rest keys)
                          (push (getf keys :wait t) waits)
                          (apply function process keys)))
    (unwind-protect
         (progn
           (is eq :busy (tuatara.io:in-starter (lambda ()
                                                 (sleep 0.3)
                                                 (setf process (sb-ext:run-program (tuatara.io:find-program "sleep")
                                                                                   '("20") :wait nil)))
                                               :at-once t))
           (true (tuatara.runtime:wait-until (lambda () waits) 5))
           (is equal '(nil) waits)
           (true (tuatara.runtime:wait-until (lambda () (not (sb-ext:process-alive-p process))) 5)))
      (sb-int:unencapsulate 'tuatara.io:end-sandbox 'noted)
      (when process (ignore-errors (sb-ext:process-kill process sb-unix:sigkill))))))

(define-test (sandbox given-up-starting-thread-takes-no-more)
  ;; a starting thread given up on takes no more work, its late answer
  ;; taken for no other start, and every starting thread ends with the rest
  (let ((tuatara.io::*starter-wait* 0.3))
    (multiple-value-bind (result condition) (tuatara.io:in-starter (lambda () (sleep 1) :old))
      (false result)
      (true condition)))
  (is eq :new (tuatara.io:in-starter (lambda () :new)))
  (sleep 1)
  (is eq :newer (tuatara.io:in-starter (lambda () :newer)))
  (true (>= (length tuatara.io::**starters**) 2))
  (let ((starters (copy-list tuatara.io::**starters**)))
    (tuatara.io::end-starters)
    (true (notany #'sb-thread:thread-alive-p starters))))

(define-test (sandbox programs-with-the-editor-outlive-their-thread)
  ;; a program set to end with the editor is started from the thread kept for that, so the thread asking may
  ;; end and the program go on; started so from the asking thread itself, it ends with that thread
  (let ((sleep (tuatara.io:find-program "sleep")))
    (if (null (tuatara.io:setpriv-command sleep '()))
        (skip "no setpriv here" (true nil))
        (flet ((started-from-a-thread (function)
                 ;; the thread ends once setpriv has done its work and become sleep
                 (let ((process nil))
                   (sb-thread:join-thread
                    (sb-thread:make-thread
                     (lambda ()
                       (setf process (funcall function))
                       (tuatara.runtime:wait-until
                        (lambda () (string= "sleep" (tuatara.io::process-name (sb-ext:process-pid process)))) 5))))
                   process)))
          (let ((kept (started-from-a-thread
                       (lambda () (tuatara.io:start-program (list sleep "30") :with-editor t))))
                (lost (started-from-a-thread
                       (lambda () (tuatara.io:start-program (tuatara.io:setpriv-command sleep '("30")))))))
            (unwind-protect
                 (progn
                   (true (tuatara.runtime:wait-until (lambda () (not (sb-ext:process-alive-p lost))) 5)
                         "the control: ended with the thread that started it")
                   (true (sb-ext:process-alive-p kept)))
              (tuatara.io:done-with-program kept)
              (tuatara.io:done-with-program lost)))))))

(define-test (sandbox handed-descriptors-closed-by-the-start)
  ;; descriptors handed over with a start are closed by the thread starting the program, even when the start
  ;; is given up on while under way, so that the asker never closes one the start may still use
  (let ((true-program (tuatara.io:find-program "true")))
    (if (null (tuatara.io:setpriv-command true-program '()))
        (skip "no setpriv here" (true nil))
        (multiple-value-bind (in out) (sb-posix:pipe)
          (unwind-protect
               (let ((stream (sb-sys:make-fd-stream out :output t :buffering :none :auto-close nil)))
                 (let ((tuatara.io::*starter-wait* 0))
                   (handler-case
                       (let ((process (tuatara.io:start-program (list true-program) :output stream :with-editor t
                                                                                    :close-fds (list out))))
                         (when (sb-ext:process-p process) (tuatara.io:done-with-program process)))
                     (error () nil)))
                 ;; the pipe ends once every writing end is closed: the program's, and the one handed over
                 (true (let ((buffer (make-array 64 :element-type '(unsigned-byte 8)))
                             (deadline (tuatara.runtime:deadline-in 10)))
                         (loop until (tuatara.runtime:deadline-passed-p deadline)
                               thereis (and (sb-sys:wait-until-fd-usable in :input 0.2)
                                            (zerop (sb-sys:with-pinned-objects (buffer)
                                                     (sb-posix:read in (sb-sys:vector-sap buffer) 64))))))))
            (sb-posix:close in))))))

(define-test (sandbox scope-named-when-proc-says-little)
  ;; where /proc does not give the namespace of process ids, the scopes' names still read back,
  ;; and their editor is never taken for gone, as that cannot be told
  (let ((saved tuatara.io::**scope-owner**))
    (setf tuatara.io::**scope-owner** nil)
    (unwind-protect
         (with-functions-replaced ((tuatara.io::pid-namespace (lambda () nil)))
           (let ((name (tuatara.io::scope-name)))
             (true (tuatara.io::scope-name-owner name) "~a" name)
             (false (tuatara.io::scope-left-p name))))
      (setf tuatara.io::**scope-owner** saved))))

(define-test (sandbox signal-sent-when-pidfd-refused)
  ;; a process descriptor refused (a filter answering EPERM) still lets the signal go, by number
  (let ((process (sb-ext:run-program (tuatara.io:find-program "sleep") '("30") :wait nil)))
    (unwind-protect
         (with-functions-replaced ((tuatara.io::open-pidfd (lambda (pid)
                                                              (declare (ignore pid))
                                                              (values nil sb-posix:eperm))))
           (true (tuatara.io::signal-process-if (sb-ext:process-pid process) (constantly t) sb-unix:sigterm))
           (sb-ext:process-wait process)
           (false (sb-ext:process-alive-p process)))
      (when (sb-ext:process-alive-p process)
        (sb-ext:process-kill process sb-unix:sigkill)
        (sb-ext:process-wait process))
      (sb-ext:process-close process))))

(define-test (sandbox untaken-work-let-go-when-replaced)
  ;; work handed to the starting thread by an asker gone without waiting, never taken, lets go of what it
  ;; holds when the next start takes its place
  (is eq :first (tuatara.io:in-starter (lambda () :first)))
  (let ((let-go nil))
    (sb-thread:with-mutex (tuatara.io::**starter-lock**)
      (setf tuatara.io::**starter-work** (list* (list :work) (lambda () :left) (lambda () (setf let-go t)))))
    (is eq :next (tuatara.io:in-starter (lambda () :next)))
    (true let-go)))

(defun fd-open-p (fd)
  "True when file descriptor (FD) is open in this process."
  (handler-case (progn (sb-posix:fcntl fd sb-posix:f-getfd) t)
    (sb-posix:syscall-error () nil)))

(define-test (sandbox call-with-memory-file-closes-the-file)
  ;; the function reads the octets from the start; the descriptor is closed after it returns and after it fails
  (let ((seen nil))
    (is equal "alpha" (tuatara.io:call-with-memory-file
                       "test file" (sb-ext:string-to-octets "alpha")
                       (lambda (fd)
                         (setf seen fd)
                         (let ((octets (make-array 5 :element-type '(unsigned-byte 8))))
                           (sb-unix:unix-read fd (sb-sys:vector-sap octets) 5)
                           (sandbox-text octets)))))
    (false (fd-open-p seen)))
  (let ((seen nil))
    (fail (tuatara.io:call-with-memory-file "test file" (sb-ext:string-to-octets "alpha")
                                            (lambda (fd) (setf seen fd) (error "stop")))
          'error)
    (false (fd-open-p seen))))

(defun call-with-descriptor-3-free (function)
  "Call FUNCTION with file descriptor 3 closed, as in a Lisp that has nothing open
but its standard input and outputs, and put back what was open there after."
  (let ((saved (and (ignore-errors (sb-posix:fcntl 3 sb-posix:f-getfd)) (tuatara.runtime:duplicate-fd 3 :lowest 10))))
    (when saved (sb-posix:close 3))
    (unwind-protect (funcall function)
      (when saved
        (sb-posix:dup2 saved 3)
        (sb-posix:close saved)))))

(define-test (sandbox descriptor-3-handed-over)
  ;; SBCL's run-program never hands a program descriptor 3, whatever it keeps: bwrap is given its system call
  ;; filter, the files it shows and the places it binds though 3 is free
  (with-test-directory (dir)
    (let ((shown (namestring (merge-pathnames "shown.txt" dir))))
      (alexandria:write-string-into-file "shown" shown)
      (flet ((run (&rest keys)
               (call-with-descriptor-3-free
                (lambda () (apply #'sandbox-shell "cat /tmp/shown.txt; cat /etc/given.txt 2>/dev/null; true"
                                  :directories (list (cons shown "/tmp/shown.txt")) keys)))))
        (multiple-value-bind (text outcome said) (run :files '(("/etc/given.txt" . " given")))
          (is eq :done outcome "~a" said)
          (is string= "shown given" text))
        (let ((tuatara.io::*sandbox-seccomp* nil))
          (multiple-value-bind (text outcome said) (run :files '(("/etc/given.txt" . " given")))
            (is eq :done outcome "~a" said)
            (is string= "shown given" text))
          (multiple-value-bind (text outcome said) (run)
            (is eq :done outcome "~a" said)
            (is string= "shown" text))))))
  (call-with-descriptor-3-free
   (lambda ()
     (let ((fd (tuatara.runtime:fd-for-program (sb-posix:open "/dev/null" sb-posix:o-rdonly))))
       (unwind-protect (progn (isnt = 3 fd) (false (fd-open-p 3)))
         (sb-posix:close fd)))))
  ;; a program told to keep descriptor 3 is refused before it starts
  (fail (tuatara.io::start-program '("/bin/true") :preserve-fds '(3)) 'error))

(define-test (sandbox starting-thread-stands-alike)
  ;; the thread programs are started from stands where background work stands, whichever thread
  ;; made it, so that the programs started from it stand alike in every session
  (flet ((starter-niceness ()
           (tuatara.io:in-starter (lambda () (tuatara.runtime::%getpriority 0 (tuatara.runtime::%gettid))))))
    (let ((wanted (min 19 (+ (tuatara.runtime::%getpriority 0 (sb-posix:getpid))
                             tuatara.runtime::*background-niceness*))))
      (unwind-protect
           (progn
             (tuatara.io::end-starters)
             (is = wanted (starter-niceness) "made from this thread")
             (tuatara.io::end-starters)
             (is = wanted (sb-thread:join-thread (tuatara.runtime:make-guarded-thread #'starter-niceness
                                                                                    :name "tuatara test asker"))
                 "made from work in the background"))
        (tuatara.io::end-starters)))))

(define-test (sandbox total-memory-raised-one-way)
  ;; the memory all of one run's programs may take is raised to one's own, never dropped for a program held to none
  (let ((tuatara-user:*sandbox-total-memory* 100))
    (is = 100 (tuatara.io:total-memory-for nil))
    (is = 100 (tuatara.io:total-memory-for 50))
    (is = 200 (tuatara.io:total-memory-for 200))
    (is = 100 (tuatara.io:total-memory-for :together)))
  (let ((tuatara-user:*sandbox-total-memory* nil))
    (false (tuatara.io:total-memory-for 200))))

(define-test (sandbox ending-said-in-words)
  ;; one second is a second, and the reason is the first line that says something
  (is equal "It was stopped after 1 second" (tuatara.command:sandbox-outcome-words :timeout "" :label "It" :seconds 1))
  (is equal "It was stopped after 2 seconds" (tuatara.command:sandbox-outcome-words :timeout "" :label "It" :seconds 2))
  (dolist (said (list (format nil "~%  ~%error: no such page~%more~%") (format nil "error: no such page ~c~%" #\Return)
                      "error: no such page"))
    (is equal "It failed: error: no such page" (tuatara.command:sandbox-outcome-words :failed said :label "It")))
  (dolist (said (list nil "" (format nil " ~%~%")))
    (is equal "It failed" (tuatara.command:sandbox-outcome-words :failed said :label "It"))))

(define-test (sandbox exit-code-told)
  ;; how a program ended is told with its exit code, among those it ends well with or not
  (is = 3 (nth-value 3 (tuatara.io:sandbox-run "sh" '("-c" "exit 3") :ended-well '(0 3))))
  (is = 4 (nth-value 3 (tuatara.io:sandbox-run "sh" '("-c" "exit 4"))))
  (is = 0 (nth-value 3 (tuatara.io:sandbox-run "true" '()))))
