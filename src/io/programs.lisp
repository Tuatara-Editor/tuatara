;;;; src/io/programs.lisp --- Finding, starting, reading and ending the programs of the system.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A program is found on the PATH (FIND-PROGRAM), started with the
;;;; environment it is to have (START-PROGRAM, CALL-WITH-PROGRAM), its output
;;;; read within limits (PROGRAM-OUTPUT, READ-OUTPUTS), text filtered through
;;;; it (FILTER-THROUGH-PROGRAM), and ended with all it started when it is no
;;;; longer wanted (END-UNWANTED-PROGRAM). Programs that are to end with the
;;;; editor are started from one thread kept for that.

(in-package #:tuatara.io)

(defparameter *default-program-path* "/usr/bin:/bin"
  "Where programs are looked for when the editor was started with no PATH.")

(defun program-search-path ()
  "The directories programs are looked for in, as the PATH lists them:
the editor's own PATH, or *DEFAULT-PROGRAM-PATH* when it has none."
  (or (own-variable "PATH") *default-program-path*))

(defun find-program (name &optional (search (program-search-path)))
  "The full path of the program NAME in the directories SEARCH lists (the
PATH), or NAME itself when it is a path from the root (starting with /) and
can be run; NIL when there is no such program. Only directories named from
the root are looked in, and a path not from the root (./tool, bin/tool) is
never taken: either would mean wherever the editor happens to be, which may
be a directory of files not to be trusted."
  (flet ((runnable (path) (and (handler-case (sb-posix:access path sb-posix:x-ok) (sb-posix:syscall-error () nil))
                               (eq :regular (path-kind path))
                               path)))
    (if (find #\/ name)
        (and (char= #\/ (char name 0)) (runnable name))
        (loop for directory in (uiop:split-string search :separator ":")
              thereis (and (plusp (length directory)) (char= #\/ (char directory 0))
                           (runnable (path-join directory name)))))))

(defun program-missing (name &key install why)
  "Signal that the program NAME is not installed, saying how to install it
\(INSTALL, \"Fedora: sudo dnf install gnupg2\") and what is not done without it
\(WHY), each when given, as in (or (find-program \"git\") (program-missing \"git\"))."
  (refuse "~a is not installed~@[ (~a)~]~@[: ~a~]" name install why))

(defun setsid-command (program arguments &rest setsid-flags)
  "How to start PROGRAM with ARGUMENTS in a session of its own (setsid), so
that it stays when the editor or its terminal goes, as two values: the full
path of the program to run and its arguments. That is setsid, given
SETSID-FLAGS (\"-w\" to wait for PROGRAM, \"-c\" to give it its terminal)
before PROGRAM and ARGUMENTS, when setsid is there; else PROGRAM itself.
Each is found as FIND-PROGRAM finds it, so the result is run as it is, never
looked for again; PROGRAM is left as it is when it is not found."
  (let ((setsid (find-program "setsid"))
        (program (or (find-program program) program)))
    (if setsid
        (values setsid (append setsid-flags (cons program arguments)))
        (values program arguments))))

(defun setpriv-command (program arguments)
  "How to start PROGRAM, by its full path, with ARGUMENTS so that it is
killed when the editor ends, killed or not (setpriv --pdeathsig KILL), as
a list of the program to run and its arguments; NIL when setpriv is not in
the system's own directories of programs (SANDBOX-FIND-PROGRAM)."
  (let ((setpriv (sandbox-find-program "setpriv")))
    (and setpriv (list* setpriv "--pdeathsig" "KILL" "--" program arguments))))

(define-setting *program-output-limit* (* 64 1024 1024)
  "The most octets PROGRAM-OUTPUT takes of what a program writes.
A program that writes more, a clipboard of a huge copy or a program gone
wrong, is stopped and its output not taken, so that it cannot fill memory.
Raise it to take more through such a program, at the cost of that memory;
lower it on a small machine.
- a size, 1 octet or more: a whole number of octets, or words such as \"128M\";
  64 MB as standard."
  :values (octets 1 *))

(defparameter *program-end-grace* 2
  "The seconds a program no longer wanted has to end once asked to (SIGTERM),
before it is killed (END-UNWANTED-PROGRAM).")

(defun signal-group (group signal)
  "Send SIGNAL (0 only to look) to every process of the process GROUP; true
while one of them is there to take it."
  (handler-case (progn (sb-posix:kill (- group) signal) t)
    (sb-posix:syscall-error (condition) (/= (sb-posix:syscall-errno condition) sb-posix:esrch))))

(defun end-unwanted-program (process &key (close t) (signal sb-unix:sigterm) session then wait)
  "End PROCESS, a program started and no longer wanted, with every program in
its process group and in the sessions its children lead (as the program
SESSION-COMMAND starts leads one), and in SESSION, the number of one known
to be its own, which a program it started may still be in after it ended:
asked to end with SIGNAL (SIGTERM; a terminal's programs are told it is gone
with SIGHUP) and woken if stopped (SIGCONT), then those not ended within
*PROGRAM-END-GRACE* seconds killed (SIGKILL), PROCESS waited for and closed,
or with CLOSE NIL left for whoever reads its pipes to close, and THEN, a
function of no arguments, called. PROCESS itself is signalled too, for one
started in the editor's own group to keep its terminal (SB-EXT:RUN-PROGRAM's
:INPUT T). Returns the thread doing the waiting, which kills what is left if
it is itself ended first: at once, or with WAIT once that thread is done, two
seconds past the grace at most."
  (let* ((groups (and (process-unreaped-p process) (list (sb-ext:process-pid process))))
         (buffer (make-array 1024 :element-type '(unsigned-byte 8)))
         (sessions (loop for child in (process-children process)
                         when (eql child (nth-value 1 (process-group-and-session child buffer)))
                           collect child)))
    (when (and session (not (member session sessions)))
      (push session sessions))
    ;; its group's number is its own while it is not reaped
    (when (process-unreaped-p process)
      (dolist (signal (list signal sb-unix:sigcont))
        (tuatara.runtime:ignoring-errors-reported ("ending ~a" process)
          (sb-ext:process-kill process signal :process-group))
        (tuatara.runtime:ignoring-errors-reported ("ending ~a" process)
          (sb-ext:process-kill process signal :pid))))
    (flet ((end-what-is-left ()
             (let ((buffer (make-array 1024 :element-type '(unsigned-byte 8)))
                   (group-gone (null groups)))
               (labels ((group-signalled-p (signal)
                          ;; its group alone, told by the system: true while a process of it is there; once it
                          ;; is found empty it is never signalled again, its number then free for another group
                          (unless group-gone
                            (or (signal-group (first groups) signal)
                                (progn (setf group-gone t) nil))))
                        (left-p ()
                          (if sessions (processes-in groups sessions buffer) (group-signalled-p 0)))
                        (ours-p (pid)
                          (multiple-value-bind (group session) (process-group-and-session pid buffer)
                            (and group (or (member group groups) (member session sessions)))))
                        (signal-all (signal)
                          (tuatara.runtime:ignoring-errors-reported ("ending ~a" process)
                            (when (sb-ext:process-alive-p process)
                              (sb-ext:process-kill process signal :pid)))
                          (if sessions
                              (dolist (pid (processes-in groups sessions buffer))
                                (signal-process-if pid (lambda () (ours-p pid)) signal))
                              (group-signalled-p signal))))
                 (unwind-protect
                      (progn
                        (when sessions
                          (signal-all signal)
                          (signal-all sb-unix:sigcont))
                        (tuatara.runtime:wait-until (lambda ()
                                                      (and (not (sb-ext:process-alive-p process)) (not (left-p))))
                                                    *program-end-grace* :interval 1/20))
                   (signal-all sb-unix:sigkill)
                   (tuatara.runtime:ignoring-errors-reported ("waiting for ~a to end" process)
                     (wait-for-program process))
                   (when close
                     (tuatara.runtime:ignoring-errors-reported ("closing ~a" process) (sb-ext:process-close process)))
                   (when then
                     (tuatara.runtime:ignoring-errors-reported ("ending ~a" process) (funcall then))))))))
      (let ((thread (tuatara.runtime:make-guarded-thread #'end-what-is-left :name "program ending")))
        (when wait
          (sb-thread:join-thread thread :timeout (+ *program-end-grace* 2) :default nil))
        thread))))

(defmethod tuatara.runtime:host-end-program ((host tuatara.runtime:host) process)
  "End a job's PROCESS as any program no longer wanted is ended
\(END-UNWANTED-PROGRAM), its pipes left to the job."
  (end-unwanted-program process :close nil))

(defun done-with-program (process)
  "Let go of PROCESS, a program started: ended with what it started when it
still runs, without waiting for it (END-UNWANTED-PROGRAM), so that none is
left behind; else waited for and closed."
  (if (sb-ext:process-alive-p process)
      (end-unwanted-program process)
      (progn (tuatara.runtime:ignoring-errors-reported ("waiting for ~a to end" process)
               (wait-for-program process))
             (tuatara.runtime:ignoring-errors-reported ("closing ~a" process) (sb-ext:process-close process)))))

(defun end-programs-in-time (processes seconds)
  "Wait until PROCESSES, programs started and asked to end, have, all of them
together, for when Tuatara ends too and no thread is left to see to them. SECONDS,
a number, or a function of a process giving one, asked again all the while, is what
each has from now. One still running near the end of that, a quarter of a second
before it or halfway, whichever is later, is ended by signal with what it started
\(END-UNWANTED-PROGRAM), and killed when its time is out."
  (let ((start (get-internal-real-time)) (endings '()) (killed '()))
    (flet ((over-p (process passed)
             (let ((ending (rest (assoc process endings)))
                   (given (if (functionp seconds) (funcall seconds process) seconds)))
               (cond ((and ending (not (sb-thread:thread-alive-p ending))) t)
                     ((and (null ending) (not (sb-ext:process-alive-p process))) t)
                     ((null ending)
                      (when (>= passed (max (/ given 2) (- given 1/4)))
                        (push (cons process (end-unwanted-program process)) endings))
                      nil)
                     ((< passed given) nil)
                     ((member process killed) (>= passed (+ given 1/4)))
                     ;; it kills what is left as it is ended
                     (t (push process killed)
                        (handler-case (sb-thread:terminate-thread ending)
                          (sb-thread:interrupt-thread-error () nil))
                        nil)))))
      (tuatara.runtime:wait-until (lambda ()
                                    (let ((passed (tuatara.runtime:seconds-since start)) (over t))
                                      (dolist (process processes over)
                                        (unless (over-p process passed) (setf over nil)))))
                                  nil :interval 1/100))))

(defgeneric host-program-environment (host)
  (:documentation "The variables a program started now is given when it is given none of its
own, as NAME=VALUE strings: the editor's, with those of whom the work is for laid over
them. The core's own host gives the editor's.")
  (:method ((host tuatara.runtime:host))
    (sb-ext:posix-environ)))

(defun variable-setting-name (setting)
  "The name of the environment variable SETTING, NAME=VALUE, sets."
  (subseq setting 0 (position #\= setting)))

(defvar *own-variables* '()
  "The names of the environment variables Tuatara set for itself alone, as
the window's GSK_RENDERER, kept for as long as it runs: no program it starts
is given them.")

(defun program-environment ()
  "The variables a program started now is given, as NAME=VALUE strings,
when it is given none of its own (HOST-PROGRAM-ENVIRONMENT), but those
Tuatara set for itself (*OWN-VARIABLES*)."
  (let ((environment (host-program-environment tuatara.runtime:*host*)))
    (if *own-variables*
        (remove-if (lambda (setting) (member (variable-setting-name setting) *own-variables* :test #'string=))
                   environment)
        environment)))

(defun program-variable (name)
  "The value of the environment variable NAME as a program started now has
it (PROGRAM-ENVIRONMENT), or NIL when it has none. Working through a daemon,
that is as the client you work from has it: its display, its terminal's
variables. Read with it what belongs to where you are working; the editor's
own directories and settings with OWN-VARIABLE."
  (let ((prefix (concatenate 'string name "=")))
    (loop for setting in (program-environment)
          when (uiop:string-prefix-p prefix setting) return (subseq setting (length prefix)))))

(defun terminal-p (fd)
  "True when the file descriptor (FD) FD is a terminal."
  (eql 1 (sb-unix:unix-isatty fd)))

(defun desktop-p ()
  "True when a program started now has a desktop to show a window on: its
DISPLAY or WAYLAND_DISPLAY names one (PROGRAM-VARIABLE)."
  (and (or (plusp (length (program-variable "DISPLAY")))
           (plusp (length (program-variable "WAYLAND_DISPLAY"))))
       t))

(defparameter *askpass-programs*
  '("/usr/libexec/openssh/ssh-askpass" "/usr/lib/ssh/ssh-askpass" "/usr/lib/openssh/ssh-askpass" "/usr/bin/ssh-askpass")
  "Where the program OpenSSH asks for a passphrase or a confirmation in a
window with is looked for when SSH_ASKPASS names none: where the systems
put the one OpenSSH comes with.")

(defun askpass-program ()
  "The program ssh and ssh-agent ask in a window with, by its full path: the
one SSH_ASKPASS names (PROGRAM-VARIABLE), as gnome-ssh-askpass or
ksshaskpass, else the first of *ASKPASS-PROGRAMS* there; NIL when there is
none."
  (let ((named (program-variable "SSH_ASKPASS")))
    (if (plusp (length named))
        (find-program named)
        (some #'find-program *askpass-programs*))))

(defun variable-listed-p (name names)
  "True when the environment variable NAME is one of NAMES, a * at the end of
one standing for any ending (LC_* for LC_ALL, LC_TIME and the rest)."
  (some (lambda (listed)
          (if (char= #\* (char listed (1- (length listed))))
              (uiop:string-prefix-p (subseq listed 0 (1- (length listed))) name)
              (string= listed name)))
        names))

(defun listed-environment (environment names)
  "Those of ENVIRONMENT, NAME=VALUE strings, whose names are among NAMES (VARIABLE-LISTED-P)."
  (remove-if-not (lambda (setting) (variable-listed-p (variable-setting-name setting) names)) environment))

(defparameter *restricted-variables* '("HOME" "USER" "LOGNAME" "LANG" "LANGUAGE" "LC_*" "TZ" "TMPDIR")
  "The environment variables every program run with only some of the
editor's keeps (RESTRICTED-ENVIRONMENT): who you are and where your home
is, your language and time zone, and where scratch files go.")

(defun restricted-environment (names &rest settings)
  "The environment of a program given only some of the variables a program
started now has (PROGRAM-ENVIRONMENT), as NAME=VALUE strings: those named
in *RESTRICTED-VARIABLES* or NAMES, a * at the end of a name standing for
any ending; each of SETTINGS, NAME=VALUE strings, in place of the variable
of its name, a later one in place of an earlier one."
  (setf settings (remove-duplicates settings :key #'variable-setting-name :test #'string=))
  (append settings
          (remove-if (lambda (setting)
                       (member (variable-setting-name setting) settings :key #'variable-setting-name :test #'string=))
                     (listed-environment (program-environment) (append *restricted-variables* names)))))

(sb-ext:defglobal **program-started** (sb-thread:make-mutex :name "tuatara program started")
  "Held by the thread starting a program. SBCL starts them one at a time: waited for here, a
program is no start that threads wait for (STARTING-ALONE) before its own turn has come.")

(defun start-program (command &key input output error if-error-exists directory (environment nil environment-p)
                                     preserve-fds pty session with-editor close-fds
                                     (external-format '(:utf-8 :replacement #\?)))
  "Start COMMAND, a program's full name and its arguments (never through a
shell and never looked for), left running. Returns its process, for the caller
to end (END-UNWANTED-PROGRAM, DONE-WITH-PROGRAM) or to close.
INPUT, OUTPUT and ERROR say what it reads and writes, as SB-EXT:RUN-PROGRAM
takes them. NIL is for nothing, :STREAM for a pipe, T for the editor's own
\(INPUT T keeps the terminal, for a program that asks for a password on it).
They may also be a stream on a descriptor, or a path (IF-ERROR-EXISTS saying
what is done with a file ERROR names that is there already). :OUTPUT as ERROR
joins its errors to what it writes.
With PTY, it runs on a new pseudo-terminal, its process's
SB-EXT:PROCESS-PTY. DIRECTORY is where it runs. ENVIRONMENT, when given, is all
it sees of one, NAME=VALUE strings (else PROGRAM-ENVIRONMENT). PRESERVE-FDS is
descriptors it is given besides.
SESSION NIL leaves it in a process group of its own. T starts it in a session
of its own (setsid), so that it stays when the editor or its terminal goes,
the process given back being setsid's, which may end at once. :WAIT does the
same but gives back a process that ends when it ends, with its exit status
\(setsid -w). :TERMINAL as well makes its pseudo-terminal its controlling
terminal and gives back a process that ends when it ends (setsid -w -c).
WITH-EDITOR true has it killed when the editor ends, killed or not
\(SETPRIV-COMMAND). It is started from the one thread kept for that
\(IN-STARTER), since it would be killed when the thread starting it ends. It is
refused when setpriv is not there.
CLOSE-FDS is file descriptors (FDs) handed over with the start, such as the
program's end of a socket. They are closed by the thread that starts it once
it is started or its start failed, so that a start given up on while under way
never finds them closed, or reused, under it. EXTERNAL-FORMAT is that of its
pipes."
  (flet ((close-handed ()
           (dolist (fd close-fds)
             (tuatara.runtime:close-fd-quietly fd "a descriptor handed to a program"))))
    (when (member 3 preserve-fds)
      (close-handed)
      (error "Descriptor 3 cannot be handed to ~a: SBCL never hands it over (FD-FOR-PROGRAM)"
             (native-file-name (first command))))
    (when with-editor
      (let ((tied (setpriv-command (first command) (rest command))))
        (unless tied
          (close-handed)
          (program-missing "setpriv" :install "util-linux"
                                     :why (format nil "~a would outlive the editor"
                                                  (native-file-name (first command)))))
        (multiple-value-bind (process failure)
            ;; whom the program is for is known on this thread, not on the starter
            (let ((environment (if environment-p environment (program-environment))))
              (in-starter (lambda ()
                            (start-program tied
                                           :input input :output output :error error :if-error-exists if-error-exists
                                           :directory directory :preserve-fds preserve-fds :pty pty :session session
                                           :close-fds close-fds :external-format external-format
                                           :environment environment))
                          :untaken #'close-handed))
          (when failure (error failure))
          (return-from start-program process))))
    (unwind-protect
         (multiple-value-bind (program arguments)
             (if session
                 (apply #'setsid-command (first command) (rest command)
                        (case session (:terminal '("-w" "-c")) (:wait '("-w"))))
                 (values (first command) (rest command)))
           (let ((process
                   (sb-thread:with-mutex (**program-started**)
                     (tuatara.runtime:starting-alone
                       (apply #'sb-ext:run-program program arguments
                              :wait nil :search nil :input input :output output :error error :pty pty
                              :external-format external-format
                              :environment (if environment-p environment (program-environment))
                              (append (and if-error-exists (list :if-error-exists if-error-exists))
                                      (and directory (list :directory directory))
                                      (and preserve-fds (list :preserve-fds preserve-fds))))))))
             ;; SBCL makes the editor's ends of the pipes and the terminal so that every program would hold them
             (dolist (end (list (sb-ext:process-input process) (sb-ext:process-output process)
                                (sb-ext:process-error process) (sb-ext:process-pty process)))
               (when (typep end 'sb-sys:fd-stream)
                 (keep-from-programs (sb-sys:fd-stream-fd end))))
             process))
      (close-handed))))

(defun call-with-program (command function &key job input output error directory (environment nil environment-p)
                                               preserve-fds (external-format '(:utf-8 :replacement #\?)))
  "Start COMMAND, a program's full name and its arguments (never through a
shell), and call FUNCTION with its process, returning what FUNCTION returns.
INPUT, OUTPUT and ERROR say what the program reads and writes, as
SB-EXT:RUN-PROGRAM takes them (:STREAM for a pipe FUNCTION uses, NIL for
none, :OUTPUT for its errors with what it writes). DIRECTORY is where it
runs. ENVIRONMENT, when given, is all it sees of one (else
PROGRAM-ENVIRONMENT). PRESERVE-FDS is descriptors it is given besides (pipes
of its own, named in its arguments).
With JOB, it is the program the job runs (TUATARA.RUNTIME:JOB-PROGRAM-STARTED):
stopping the job ends it.
However FUNCTION ends, the program is ended when it still runs, with what it
started (END-UNWANTED-PROGRAM), without waiting for it, so that none is left
behind. One ended already is waited for and closed."
  (let ((process (apply #'start-program command
                        :input input :output output :error error :external-format external-format
                        :directory directory :preserve-fds preserve-fds
                        (and environment-p (list :environment environment)))))
    (when job (tuatara.runtime:job-program-started job process))
    (unwind-protect (funcall function process)
      (done-with-program process))))

;;; Programs that end with the editor

(sb-ext:defglobal **starter** nil
  "The thread programs that end with the editor are started from, made on
first use and kept as long as the editor runs: setpriv --pdeathsig
\(PR_SET_PDEATHSIG) and bwrap --die-with-parent end a program when the
thread that started it ends, not the editor, so none such is started from a
thread that may end first.")

(sb-ext:defglobal **starter-lock** (sb-thread:make-mutex :name "program starting")
  "Held while work is handed to the starting thread, or taken from it.")

(sb-ext:defglobal **starter-wake** (sb-thread:make-waitqueue :name "program starting")
  "Signalled when the starting thread is given work, and when it has done it.")

(sb-ext:defglobal **starter-work** nil
  "The work handed to the starting thread, (TOKEN FUNCTION . UNTAKEN),
FUNCTION of no arguments, until it takes it; UNTAKEN, a function or NIL,
called should the work be dropped before it is taken.")

(sb-ext:defglobal **starter-done** (make-hash-table :test 'eq)
  "What each work given to a starting thread returned, by its token, as
\(RESULT CONDITION), until it is taken; under **STARTER-LOCK**.")

(sb-ext:defglobal **starters** '()
  "Every thread programs have been started from, the one in use and those
given up on (RETIRED), which take no more work and are left to end their
programs' lives with the editor's; under **STARTER-LOCK**.")

(sb-ext:defglobal **retired** '()
  "The starting threads given up on, as one that did not answer in time.")

(defun starter-loop ()
  "What the starting thread does: run each function handed to it, keeping what
it returns, or the condition that stopped it, by the work's token, unless
that work was given up on; once itself given up on, nothing more, waiting
to be ended with the rest. The sandboxes it started are ended before it
ends: a sandbox ends with the thread that started it, and ended so it may
leave a process behind (END-SANDBOXES)."
  (unwind-protect (starter-work-loop)
    (end-sandboxes :thread sb-thread:*current-thread*)))

(defun starter-work-loop ()
  "The loop of STARTER-LOOP: each function handed to the starting thread run in turn."
  (loop
    (let ((work (sb-thread:with-mutex (**starter-lock**)
                  (loop until (and **starter-work** (not (member sb-thread:*current-thread* **retired**)))
                        do (sb-thread:condition-wait **starter-wake** **starter-lock**))
                  (shiftf **starter-work** nil))))
      (let ((result (handler-case (list (funcall (second work))) (serious-condition (e) (list nil e)))))
        (sb-thread:with-mutex (**starter-lock**)
          (if (eq (car (car work)) :abandoned)
              ;; given up on: a program it started meanwhile is ended, not left behind, its end waited for
              ;; elsewhere, not under the lock; what goes wrong in that costs this work alone, never the thread
              (when (sb-ext:process-p (first result))
                (tuatara.runtime:ignoring-errors-reported ("ending a program started for work given up on")
                  (end-sandbox (first result) :wait nil)))
              (setf (gethash (car work) **starter-done**) result))
          (sb-thread:condition-broadcast **starter-wake**))))))

(defparameter *starter-wait* 30
  "The seconds a start on the starting thread may take, a sandbox looked for
first, before it is given up and another thread made to start programs from.")

(defparameter *at-once-wait* 0.05
  "The seconds a start on a thread that must not wait may take, past which
it is left to finish in the background (IN-STARTER :AT-ONCE).")

(sb-ext:defglobal **starting** (sb-thread:make-mutex :name "program start")
  "Held by the thread having a program started on the starting thread, so that one is started at a time.")

(defun in-starter (function &key at-once held untaken)
  "What FUNCTION returns, called in the thread programs that end with the
editor are started from (made the first time, and again when it has died or
not done its last work within *STARTER-WAIT*, that one then retired, its
programs left running), and the condition that stopped it, if one did, as a
second value. That thread, and so what it starts, stands below the editor as
background work does, whichever thread made it. FUNCTION owns what it opens:
given up on, it may still run later. AT-ONCE: when another start is under way,
:BUSY at once, FUNCTION not called; and given up on after *AT-ONCE-WAIT*
\(:BUSY), the thread not retired, what FUNCTION started then ended. HELD when
the caller holds the start already (HOLDING-STARTER). UNTAKEN, a function, is
called when FUNCTION was given up on before it was ever called. START-PROGRAM
with :WITH-EDITOR starts one program so; this is for a start that does more
around it, as a sandbox's (SANDBOX-START)."
  (unless (or held (sb-thread:grab-mutex **starting** :waitp (not at-once)))
    (when untaken
      (tuatara.runtime:ignoring-errors-reported ("letting go of a start not taken") (funcall untaken)))
    (return-from in-starter :busy))
  (unwind-protect (in-starter-now function (if at-once *at-once-wait* *starter-wait*) (not at-once) untaken)
    (unless held (sb-thread:release-mutex **starting**))))

(defun in-starter-now (function wait retire untaken)
  "The work of IN-STARTER, the start held: FUNCTION waited for WAIT
seconds; the starting thread RETIRE'd when it did not answer in them. Work
an earlier asker left there untaken, gone without waiting, is let go of in
its place, its UNTAKEN called."
  (sb-thread:with-mutex (**starter-lock**)
    (unless (and **starter** (sb-thread:thread-alive-p **starter**))
      ;; guarded, and standing below the editor as background work does whichever thread makes
      ;; it, so that the programs started from it stand alike in every session
      (setf **starter** (tuatara.runtime:make-guarded-thread #'starter-loop :name "tuatara program starting"
                                                                            :kept t))
      (push **starter** **starters**))
    (let ((token (list :work))
          (starter **starter**)
          (deadline (tuatara.runtime:deadline-in wait)))
      ;; work its asker left untaken, gone without waiting for it, lets go of what it holds
      (let ((left (shiftf **starter-work** (list* token function untaken))))
        (when (and left (cddr left))
          (setf (car (car left)) :abandoned)
          (tuatara.runtime:ignoring-errors-reported ("letting go of a start not taken")
            (funcall (cddr left)))))
      (sb-thread:condition-broadcast **starter-wake**)
      (loop until (or (nth-value 1 (gethash token **starter-done**))
                      (not (sb-thread:thread-alive-p starter))
                      (tuatara.runtime:deadline-passed-p deadline))
            do (tuatara.runtime:wait-on **starter-wake** **starter-lock**
                                        (max 0.005 (min 1 (tuatara.runtime:seconds-left deadline)))))
      (multiple-value-bind (result done) (gethash token **starter-done**)
        (remhash token **starter-done**)
        (cond (done (values-list result))
              (t
               (setf (car token) :abandoned)
               ;; never taken: what it would have closed is closed here
               (when (eq (car **starter-work**) token)
                 (setf **starter-work** nil)
                 (when untaken
                   (tuatara.runtime:ignoring-errors-reported ("letting go of a start not taken")
                     (funcall untaken))))
               (cond (retire
                      ;; dead or stuck: retired, the next start made from another
                      (push starter **retired**)
                      (setf **starter** nil)
                      (values nil (make-condition 'simple-error
                                                  :format-control "the thread starting programs did not answer")))
                     (t :busy))))))))

(defun holding-starter (function)
  "What FUNCTION returns, called holding the one start at a time on the
starting thread, for it to start there with IN-STARTER :HELD, so that no
other start comes first; :BUSY at once, FUNCTION not called, when another
start is under way."
  (if (sb-thread:grab-mutex **starting** :waitp nil)
      (unwind-protect (funcall function) (sb-thread:release-mutex **starting**))
      :busy))

(defun end-starters ()
  "End every thread programs that end with the editor were started from, and
with them those programs, as the editor ends and before a saved image is made."
  (dolist (starter (sb-thread:with-mutex (**starter-lock**)
                     (prog1 **starters** (setf **starters** '() **retired** '() **starter** nil))))
    (when (sb-thread:thread-alive-p starter)
      (tuatara.runtime:ignoring-errors-reported ("ending the thread starting programs")
        (sb-thread:terminate-thread starter))
      (tuatara.runtime:ignoring-errors-reported ("waiting for the thread starting programs to end")
        (sb-thread:join-thread starter :default nil :timeout 2)))))

(pushnew 'end-starters sb-ext:*exit-hooks*)
(pushnew 'end-starters sb-ext:*save-hooks*)

;;; Programs in a session of their own

(defun user-shell ()
  "The shell a command typed is run with (a compile's, a terminal's): $SHELL, else /bin/sh."
  (let ((shell (own-variable "SHELL")))
    (if (plusp (length shell)) shell "/bin/sh")))

(defun session-command (command)
  "COMMAND, a program's full name and its arguments, run in a session of its
own with no terminal (setsid -w, which waits for it and gives its exit code):
a program in it that asks for a password (sudo, ssh, gpg) cannot reach the
terminal the editor runs in, and SIGNAL-SESSION reaches every program it
starts. COMMAND as it is when setsid is not there."
  (multiple-value-bind (program arguments) (setsid-command (first command) (rest command) "-w")
    (cons program arguments)))

(defun end-pipe-readers (fd)
  "End every process still reading the pipe whose writing end is open here as
file descriptor (FD) FD (PIPE-READERS), wherever it has gone since it was
started: asked to (SIGTERM), then those left after *PROGRAM-END-GRACE* seconds
killed. Returns once none reads it, a second after that at most."
  (flet ((unread-p () (logtest +pollerr+ (poll-fd fd 0 0)))
         (signal-readers (signal)
           (dolist (pid (pipe-readers fd))
             (signal-process-if pid (lambda () (member pid (pipe-readers fd))) signal))))
    (loop for (signal seconds) in (list (list sb-unix:sigterm *program-end-grace*) (list sb-unix:sigkill 1))
          until (unread-p)
          do (signal-readers signal)
             (tuatara.runtime:wait-until #'unread-p seconds :interval 1/20))))

(defun call-giving-input (process stopped-p function)
  "Call FUNCTION with the descriptor of the standard input of PROCESS, a
program started with a pipe there, to write there what it reads, and return
what it returns, the pipe closed after. Once STOPPED-P, a function of no
arguments, returns true, no more is written (CALL-WITH-STOPPABLE-WRITING).
A program never takes a part of its input for the whole: when the writing was
stopped, or FUNCTION left before its end, the program is ended first with all
it started (END-UNWANTED-PROGRAM, END-PIPE-READERS), unless none of them reads
the pipe any more, and the pipe closed once they have ended. That holds for
every program reading this pipe. A later one of a pipeline (cat | sort) reads
what the one before it writes, and may take a part for the whole when it goes
on after SIGTERM, or is in a session of its own that nothing tells of."
  (let* ((stream (sb-ext:process-input process))
         (fd (sb-sys:fd-stream-fd stream))
         (whole nil))
    (unwind-protect
         (multiple-value-prog1 (call-with-stoppable-writing fd stopped-p (lambda () (funcall function fd)))
           (setf whole (not (funcall stopped-p))))
      (unless (or whole (logtest +pollerr+ (poll-fd fd 0 0)))
        (tuatara.runtime:ignoring-errors-and-stops ("ending ~a, given a part of its input" process)
          (end-unwanted-program process :close nil :wait t)
          (end-pipe-readers fd)))
      (tuatara.runtime:ignoring-errors-reported ("closing a program's input") (close stream)))))

(defun give-program-input (process input stopped-p)
  "Write INPUT, a string, to the standard input of PROCESS, a program started
with a pipe there, as UTF-8, a raw byte's character as that byte, and close it.
Once STOPPED-P, a function of no arguments, returns true, no more is written,
and the program is ended before its input is closed (CALL-GIVING-INPUT)."
  (call-giving-input process stopped-p
                     (lambda (fd) (write-octets fd (tuatara.text:string-octets input) :path "a program's input"))))

(defun program-output (command &key input (capture t) (seconds 1) wait (environment nil environment-p) directory
                                    (most *program-output-limit*) preserve-fds)
  "Run COMMAND, a program's full name and its arguments (never through a
shell), giving it INPUT (a string, through a pipe: never written to a file;
written while what it writes is read, so that a program answering as it reads
never waits on its own output), as UTF-8, a raw byte's character as that
byte.
With CAPTURE, it takes what the program writes, as UTF-8 text (an octet that
is not UTF-8 as its raw byte's character), MOST octets of it at most (a
program writing more is stopped, its output not taken). SECONDS is the most it
may take, then it is stopped; one still being started then is ended as it
starts. WAIT, when given, does the waiting instead of this thread blocking: a
function of the thread doing the work and SECONDS (the editor's interruptible
wait, say). ENVIRONMENT, when given, is all the program sees of one.
DIRECTORY is where it runs. PRESERVE-FDS is descriptors it is given besides,
at their own numbers.
Two values: its output (with CAPTURE) and true when it ended well. A program
that stays behind (wl-copy, serving the clipboard) is not waited for: only the
one started. One that has not read all of INPUT a second after the one started
has ended is ended too, as is a program stopped before it was given all of it:
none reading INPUT takes a part for the whole (CALL-GIVING-INPUT, which says
what holds in a pipeline)."
  (let* ((started (list nil))
         ;; its car true once no more of INPUT is to be written
         (stopped (list nil))
         ;; whom the program is for is known here, not on the thread running it
         (environment (if environment-p environment (program-environment)))
         (worker (tuatara.runtime:make-guarded-thread
                  (lambda ()
                    (block program-worker
                      (tuatara.runtime:ignoring-errors-reported ("running ~a" (first command))
                       (call-with-program
                        command
                        (lambda (process)
                          ;; one started after the caller stopped waiting is ended at once
                          (when (eq (sb-ext:compare-and-swap (car started) nil process) :abandoned)
                            (return-from program-worker nil))
                          (let ((writer
                                  (and input
                                       (flet ((give ()
                                                (tuatara.runtime:ignoring-errors-reported
                                                    ("giving ~a its input" (first command))
                                                  (give-program-input process input (lambda () (car stopped))))))
                                         ;; written beside the reading and the waiting, so that none waits on
                                         ;; another
                                         (tuatara.runtime:make-guarded-thread #'give :name "program input")))))
                            (unwind-protect
                                 (multiple-value-bind (octets too-much)
                                     (and capture
                                          (tuatara.runtime:ignoring-errors-reported
                                              ("reading what ~a writes" (first command))
                                            (read-stream-octets (sb-ext:process-output process) :limit most)))
                                   (unless too-much
                                     (wait-for-program process)
                                     ;; once it has ended, its input is written or refused at once, unless a
                                     ;; program it left behind holds it
                                     (when writer (tuatara.runtime:join-within writer 1)))
                                   (list (and octets (tuatara.text:octets-string octets))
                                         (and (not too-much) (eql 0 (sb-ext:process-exit-code process)))))
                              ;; the input is closed only once nothing writes to it: its descriptor's number is
                              ;; then free for the next file opened
                              (setf (car stopped) t)
                              (when writer (sb-thread:join-thread writer :default nil)))))
                        :input (and input :stream) :output (and capture :stream)
                        :directory directory :preserve-fds preserve-fds
                        :environment environment))))
                  :name "program")))
    (if wait
        (funcall wait worker seconds)
        (sb-thread:join-thread worker :timeout seconds :default nil))
    (if (sb-thread:thread-alive-p worker)
        ;; a program not yet started when the time is up is ended as it starts
        (let ((process (sb-ext:compare-and-swap (car started) nil :abandoned)))
          (setf (car stopped) t)
          (when process (end-unwanted-program process :close nil))
          (values nil nil))
        (values-list (sb-thread:join-thread worker :default nil)))))

(defparameter *program-said-limit* (* 64 1024)
  "The most octets kept of what a program says on its error output
\(FILTER-THROUGH-PROGRAM); the rest is read and let go.")

(defun read-outputs (fds limits drains &key deadline too-much cancel (kept t) wipe each watch)
  "Read FDS, pipes open for reading, each to its end, on this thread alone,
waiting on them all at once so that none waits on another. Of each, the first
octets up to its limit in LIMITS (NIL: all) are kept, or only counted when its
flag in KEPT (T: all kept) is false. Past it, the rest is read and let go when
its flag in DRAINS is true, else that pipe is no longer read and TOO-MUCH, a
function of no arguments, is called; when it returns :STOP, no pipe is read any
more. Reading stops at DEADLINE (TUATARA.RUNTIME:DEADLINE-IN) when one is
given, and when CANCEL, a cons, has a true car. With WIPE, every octet read is
filled with zeros once it is joined into what is given, or let go, or the
reading ends by an error. EACH, when given, is called with the index of a pipe
in FDS, a vector of octets just read from it and how many of them were read,
before they are kept or counted; the vector is filled again after the call.
WATCH, when given, is called with no arguments at least once a second; when it
returns true, no pipe is read any more, and that value is the fifth. Five
values. The first is a list of what each gave, as octets, NIL for one that gave
more than its limit and was not drained, or whose octets were only counted. The
second is a list of true for each that gave more than its limit. The third is
true when DEADLINE came, or CANCEL, before every pipe ended; the fourth is true
when CANCEL did; the fifth is what WATCH returned, or NIL."
  (let* ((count (length fds))
         (pieces (loop repeat count collect (make-octet-pieces)))
         (read (make-list count :initial-element 0))
         (over (make-list count))
         (kept (if (eq kept t) (make-list count :initial-element t) kept))
         (open (copy-list fds))
         (cancelled nil) (watched nil)
         (buffer (make-array 65536 :element-type '(unsigned-byte 8))))
    (unwind-protect
         (progn
           (loop named reading
                 while open
                 until (or (and deadline (tuatara.runtime:deadline-passed-p deadline))
                           (and cancel (car cancel) (setf cancelled t))
                           (and watch (setf watched (funcall watch))))
                 do (let ((ready (wait-for-fds open (min (if cancel 0.1 1)
                                                         (if deadline
                                                             (max 0 (tuatara.runtime:seconds-left deadline))
                                                             1)))))
                      (when (consp ready)
                        (dolist (fd ready)
                          (let* ((i (position fd fds))
                                 (into (nth i pieces))
                                 (limit (nth i limits))
                                 (got (read-fd-into fd buffer :path "a program's output")))
                            (when (and each (plusp got)) (funcall each i buffer got))
                            (cond ((zerop got) (setf open (remove fd open)))
                                  ((nth i over))
                                  (t (incf (nth i read) got)
                                     (when (nth i kept)
                                       (let ((n (if limit (min got (max 0 (- limit (octet-pieces-size into)))) got)))
                                         (when (plusp n) (gather-octets into buffer n))))
                                     (when (and limit (> (nth i read) limit))
                                       (setf (nth i over) t)
                                       (unless (nth i drains)
                                         (setf open (remove fd open))
                                         (when (and too-much (eq (funcall too-much) :stop))
                                           (return-from reading)))))))))))
           (values (loop for into in pieces
                         for past in over
                         for drain in drains
                         for keep in kept
                         collect (and keep (or (not past) drain) (joined-octets into)))
                   over
                   (and open t)
                   cancelled
                   watched))
      ;; however the reading ends, an error from EACH or the pipe too
      (when wipe
        (fill buffer 0)
        (mapc #'wipe-octet-pieces pieces)))))

(defun program-ended-by (process deadline)
  "Wait until PROCESS, a program started, has ended, true then, or until
DEADLINE (TUATARA.RUNTIME:DEADLINE-IN) has passed, NIL then; with DEADLINE NIL
as long as it takes."
  (if deadline
      (tuatara.runtime:wait-until (lambda () (not (sb-ext:process-alive-p process)))
                                  (max 0 (tuatara.runtime:seconds-left deadline)))
      (wait-for-program process)))

(defun filter-through-program (command write &key job directory (environment nil environment-p)
                                                 (limit *program-output-limit*) truncate input seconds)
  "Run COMMAND, a program's full name and its arguments (never through a
shell), calling WRITE with the descriptor of its standard input to give it
what it reads, a piece at a time (WRITE-OCTETS; a buffer's text from
BUFFER-TEXT, say), its input closed once WRITE returns; when WRITE is left
before that, or stopped, the program is ended first, so that it never takes a
part for the whole (CALL-GIVING-INPUT, which says what holds in a pipeline).
What it prints and what it says on its error output are read meanwhile on a
thread of their own, so that none waits on another. A program that ends before
it has read all makes WRITE's next write fail (FILE-SYSTEM-ERROR), which WRITE
may take as the end.
With WRITE NIL, INPUT is what it reads instead, as SB-EXT:RUN-PROGRAM takes
it. T is the editor's own standard input, so that a program asking for a
password on the terminal (ssh, ssh-add) can. It may also be a file stream or
path; NIL is nothing.
With JOB, it is the program the job runs: stopping the job ends it, and ends
the giving and the reading too, though a program it left behind holds its
pipes (WRITE's next write then fails). DIRECTORY is where it runs.
ENVIRONMENT, when given, is all it sees of one. With SECONDS, it is given that
long, then ended with every program it started (END-UNWANTED-PROGRAM), waited
for while it ends: *PROGRAM-END-GRACE* seconds and a little more, or twice
that when a program it left in another session is still reading its input.
Four values. The first is what it printed, as octets. It is NIL when it
printed more than LIMIT octets, and it is ended then, as at the end of
SECONDS. With TRUNCATE, it is the first LIMIT octets, the rest read and let go
while it runs on. A LIMIT of NIL takes all it prints. The second is what it
said, as text, its first *PROGRAM-SAID-LIMIT* octets. The third is its exit
code, NIL when it did not exit of itself or was ended for taking too long. The
fourth is true when it printed more than LIMIT."
  (apply #'call-with-program command
         (lambda (process)
           (let* ((deadline (and seconds (tuatara.runtime:deadline-in seconds)))
                  (cancel (and job (tuatara.runtime:job-cancel job)))
                  ;; its car true once what the program prints is wanted no more
                  (left (list nil))
                  (reader (tuatara.runtime:make-guarded-thread
                           (lambda (&aux ended)
                             (destructuring-bind (&optional said over (late t) &rest cancelled)
                                 (tuatara.runtime:ignoring-errors-reported ("reading what ~a writes" (first command))
                                   (multiple-value-list
                                    (read-outputs (list (sb-sys:fd-stream-fd (sb-ext:process-output process))
                                                        (sb-sys:fd-stream-fd (sb-ext:process-error process)))
                                                  (list limit *program-said-limit*) (list truncate t)
                                                  :deadline deadline :cancel cancel
                                                  :watch (lambda () (car left))
                                                  ;; ended, so that it waits on no one reading what it prints
                                                  :too-much (lambda ()
                                                              (setf ended (end-unwanted-program process :close nil))
                                                              nil))))
                               (declare (ignore cancelled))
                               ;; ended at its deadline, with its job, or when its pipes could not be read
                               (list said over late (or ended (and late (end-unwanted-program process :close nil))))))
                           :name "program output")))
             (unwind-protect
                  (progn
                    (when write
                      (call-giving-input process
                                         (lambda ()
                                           (or (car cancel)
                                               (and deadline (tuatara.runtime:deadline-passed-p deadline))))
                                         write))
                    (destructuring-bind (&optional said over late ending) (sb-thread:join-thread reader :default nil)
                      (when ending
                        (tuatara.runtime:join-within ending (1+ *program-end-grace*)))
                      (let ((exited (and (not late) (program-ended-by process deadline))))
                        (values (and (or truncate (not (first over))) (first said))
                                (if (second said) (tuatara.text:lenient-string (second said)) "")
                                (and exited (eq (sb-ext:process-status process) :exited)
                                     (sb-ext:process-exit-code process))
                                (first over)))))
               ;; left early, by an error in WRITE say: the pipes are closed only once nothing reads them
               (setf (car left) t)
               (sb-thread:join-thread reader :default nil))))
         :job job :input (if write :stream input) :output :stream :error :stream :directory directory
         (and environment-p (list :environment environment))))

(defun said-text (octets)
  "OCTETS a program wrote to say something, as text, trimmed, octets that are
not UTF-8 shown as ?."
  (string-trim '(#\Space #\Newline #\Return #\Tab)
               (tuatara.text:lenient-string octets)))

(defun version-text (program)
  "What PROGRAM says of its version (--version), its environment empty,
trimmed as SAID-TEXT trims; an empty string when it says nothing within five
seconds."
  (said-text (tuatara.text:string-octets
              (or (program-output (list program "--version") :seconds 5 :environment '()) ""))))

;;; This program run again

(defun environment-without (prefixes &rest added)
  "The environment of this process, as NAME=VALUE strings, without those that
begin with one of PREFIXES (\"GSK_RENDERER=\", \"TUATARA_\"), ADDED first:
the environment for a program started with settings of its own."
  (append added (remove-if (lambda (setting) (some (lambda (prefix) (uiop:string-prefix-p prefix setting)) prefixes))
                           (sb-ext:posix-environ))))

(defvar *saved-program* nil
  "The path of the saved Tuatara program this process runs as, or NIL when it
runs from the sources inside Steel Bank Common Lisp (SBCL): what
RUN-PROGRAM-AGAIN runs, and what a copy of Tuatara started for a moment is
started as.")

(defvar *appimage* nil
  "True when this process runs from Tuatara's AppImage, as its launcher says
\(the value it gives TUATARA_APPIMAGE); NIL when it runs from none.")

(defun argument-vector (strings)
  "STRINGS as the system takes a program's arguments: foreign memory holding
a pointer to each one's octets, ended by a zero octet, and a null pointer
after the last. Each is written as every name handed to the system is, a raw
byte's character (U+DC80..U+DCFF) as the octet it stands for and the rest as
UTF-8. Freed with FREE-ARGUMENT-VECTOR."
  (let ((argv (sb-alien:make-alien (* sb-alien:char) (1+ (length strings)))))
    (loop for string in strings
          for i from 0
          do (let* ((octets (tuatara.text:string-octets string))
                    (alien (sb-alien:make-alien (sb-alien:unsigned 8) (1+ (length octets))))
                    (sap (sb-alien:alien-sap alien)))
               (loop for octet across octets
                     for at from 0
                     do (setf (sb-sys:sap-ref-8 sap at) octet))
               (setf (sb-sys:sap-ref-8 sap (length octets)) 0)
               (setf (sb-alien:deref argv i) (sb-alien:sap-alien sap (* sb-alien:char)))))
    (setf (sb-alien:deref argv (length strings)) (sb-alien:sap-alien (null-pointer) (* sb-alien:char)))
    argv))

(defun free-argument-vector (argv)
  "Free ARGV, an ARGUMENT-VECTOR, and the strings it points at."
  (loop for i from 0
        for string = (sb-alien:deref argv i)
        until (null-pointer-p (sb-alien:alien-sap string))
        do (sb-alien:free-alien string))
  (sb-alien:free-alien argv))

(defun run-program-again (arguments &key (environment nil environment-p) heap)
  "Run this program again in place of this process: *SAVED-PROGRAM* with
ARGUMENTS, strings, after its name, in ENVIRONMENT, NAME=VALUE strings, or
the environment as it is now; names that are not UTF-8 among them are handed
on as the octets they were read from. HEAP, a number of megabytes, is the
size of the memory it starts with. Returns only when that fails, or at once
when Tuatara runs from the sources."
  (unless *saved-program* (return-from run-program-again nil))
  (let ((argv (argument-vector (cons (first sb-ext:*posix-argv*)
                                     (if heap
                                         (list* "--dynamic-space-size" (format nil "~dMB" heap) arguments)
                                         arguments))))
        (envp (and environment-p (argument-vector environment))))
    (unwind-protect
         (if envp
             (%execve *saved-program* (sb-alien:alien-sap argv) (sb-alien:alien-sap envp))
             (%execv *saved-program* (sb-alien:alien-sap argv)))
      (when envp (free-argument-vector envp))
      (free-argument-vector argv))))
