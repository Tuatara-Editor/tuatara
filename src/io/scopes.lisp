;;;; src/io/scopes.lisp --- Programs held together in a systemd scope of their own.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; systemd-run puts the sandboxes of one editor in scopes of your own
;;;; service manager, their memory together held to *SANDBOX-TOTAL-MEMORY*.
;;;; Each scope is named for the run of the editor that made it, so that the
;;;; scopes of an editor that ended without letting them go are found and
;;;; stopped (END-SCOPES-LEFT).

(in-package #:tuatara.io)

(defun user-manager-runtime-directory ()
  "The runtime directory through which your own service manager is reached:
$XDG_RUNTIME_DIR when its bus or the manager's own socket is there, else the
system's /run/user/UID when that is; NIL when neither is."
  (flet ((reached-p (directory)
           (and directory
                (or (path-kind (path-join directory "bus"))
                    (path-kind (path-join directory "systemd/private"))))))
    (let ((own (own-variable "XDG_RUNTIME_DIR"))
          (system (format nil "/run/user/~d" (sb-posix:getuid))))
      (cond ((reached-p own) own)
            ((reached-p system) system)))))

(defun scope-environment ()
  "What systemd-run needs of the environment to reach your own service
manager, and nothing else: the runtime directory it is reached through
\(USER-MANAGER-RUNTIME-DIRECTORY), and the bus's address when one is set."
  (let ((runtime (user-manager-runtime-directory))
        (bus (own-variable "DBUS_SESSION_BUS_ADDRESS")))
    (append (and runtime (list (format nil "XDG_RUNTIME_DIR=~a" runtime)))
            (and bus (list (format nil "DBUS_SESSION_BUS_ADDRESS=~a" bus))))))

(defun scope-arguments (total unit &key tasks)
  "systemd-run's arguments putting what follows them in a scope of its own
named UNIT (SCOPE-NAME), its processes together held to TOTAL octets of
memory, none of it swapped, and with TASKS to that many processes and
threads, the scope let go once they have all ended."
  (append (list "--user" "--scope" "--quiet" "--collect" "--unit" unit
                "-p" (format nil "MemoryMax=~d" total) "-p" "MemorySwapMax=0")
          (and tasks (list "-p" (format nil "TasksMax=~d" tasks)))
          (list "--")))

(defun try-scope ()
  "systemd-run's path when it can put a program in a scope of your own here, else NIL."
  (let ((path (find-program "systemd-run")))
    (and path
         (nth-value 1 (program-output (append (list path) (scope-arguments (* 64 1024 1024) (scope-name))
                                              (list "/bin/true"))
                                      :capture nil :seconds 10 :environment (scope-environment)))
         path)))

(sb-ext:defglobal **scope-holds-memory** :untried
  "Whether the memory of a scope is seen to be held (SCOPE-HOLDS-MEMORY-P): T
or NIL, or :UNTRIED before it is first needed.")

(defun scope-holds-memory-p (path)
  "True when a program put in a scope by systemd-run at PATH (TRY-SCOPE) reads
in its control group the limit of memory the scope was given. NIL when it reads
another or none, as where the service manager may not hold memory and says
nothing of it. Tried the first time it is needed; a try that read no limit at
all, as one that took too long, is made again the next time."
  (if (not (eq **scope-holds-memory** :untried))
      **scope-holds-memory**
      (let* ((total (* 64 1024 1024))
             (read (program-output
                    (append (list path) (scope-arguments total (scope-name))
                            '("/bin/sh" "-c"
                              "IFS=: read -r _ _ group < /proc/self/cgroup && cat \"/sys/fs/cgroup$group/memory.max\""))
                    :seconds 10 :environment (scope-environment)))
             (held (equal (format nil "~d~%" total) read)))
        (when (plusp (length read))
          (setf **scope-holds-memory** held))
        held)))

;;; Scopes named for the editor that made them

(defparameter *scope-prefix* "tuatara-sandbox-"
  "How the name of every scope Tuatara has systemd-run make begins (SCOPE-NAME).")

(sb-ext:defglobal **scope-owner** nil
  "This run of the editor as the names of its scopes hold it (SCOPE-OWNER),
made when first needed; NIL until then.")

(sb-ext:defglobal **scope-counter** (list 0)
  "Numbers the scopes this run of the editor has made.")

(defun scope-owner ()
  "This run of the editor, as the names of its scopes hold it: its namespace
of process ids (PID), its process id and its start time (PROCESS-START-TIME),
joined by dashes, 0 for one that cannot be read; no other process has all
three while it runs."
  (or **scope-owner**
      (let ((pid (sb-posix:getpid)))
        (setf **scope-owner** (format nil "~a-~d-~a" (or (pid-namespace) 0) pid (or (process-start-time pid) 0))))))

(defun scope-name ()
  "A new name for a scope of this run of the editor: *SCOPE-PREFIX*, its
owner (SCOPE-OWNER) and a number, as tuatara-sandbox-4026531836-4242-1785-7.scope."
  (format nil "~a~a-~d.scope" *scope-prefix* (scope-owner) (sb-ext:atomic-incf (car **scope-counter**))))

(defun scope-name-owner (name)
  "The namespace of process ids (PID), process id and start time of the
editor that made the scope called NAME, as three strings; NIL when NAME is
not one SCOPE-NAME makes."
  (let ((end (- (length name) (length ".scope"))))
    (when (and (uiop:string-prefix-p *scope-prefix* name) (uiop:string-suffix-p name ".scope")
               (< (length *scope-prefix*) end))
      (let ((parts (uiop:split-string (subseq name (length *scope-prefix*) end) :separator "-")))
        (when (and (= 4 (length parts))
                   (every (lambda (part) (tuatara.text:whole-number part :digits-only t :most-digits 20)) parts))
          (values-list (butlast parts)))))))

(defun scope-left-p (name)
  "True when the scope called NAME is one an editor made (SCOPE-NAME) that
has ended: an editor of this namespace of process ids (PID) whose process
is gone, or whose number is another's now. A scope of an editor running,
of another namespace, of one whose namespace or start time could not be
read (0 in the name: it cannot be told), or not made by an editor at all, is
never left."
  (multiple-value-bind (namespace pid start) (scope-name-owner name)
    (and namespace (owner-parts-ended-p namespace pid start))))

(defun owner-parts-ended-p (namespace pid start)
  "True when the run of an editor whose namespace of process ids (PID),
process id and start time are NAMESPACE, PID and START, strings of digits as
SCOPE-OWNER joins them, has ended: it is of this namespace, and its process
is gone or its number is another's now. NIL for a run still going, of
another namespace, or with 0 for its namespace or start time (it cannot be
told)."
  (and (string/= namespace "0")
       (string/= start "0")
       (equal namespace (pid-namespace))
       (not (equal start (process-start-time (parse-integer pid))))))

(defun owner-ended-p (owner)
  "True when OWNER, a run of an editor as SCOPE-OWNER writes it, has ended
\(OWNER-PARTS-ENDED-P); NIL for any other text."
  (let ((parts (uiop:split-string owner :separator "-")))
    (and (= 3 (length parts))
         (every (lambda (part) (tuatara.text:whole-number part :digits-only t :most-digits 20)) parts)
         (apply #'owner-parts-ended-p parts))))

(defun stop-scopes (names)
  "Have the service manager stop the scopes NAMES, ending any process left
in them, without waiting for it; true when it took the request."
  (let ((systemctl (find-program "systemctl")))
    (and systemctl names
         (nth-value 1 (program-output (list* systemctl "--user" "stop" "--no-block" names)
                                      :capture nil :seconds 10 :environment (scope-environment))))))

(defun end-scopes-left ()
  "Stop the scopes left by editors that ended before theirs were let go
\(SCOPE-LEFT-P); how many."
  (let* ((systemctl (find-program "systemctl"))
         (listed (and systemctl
                      (program-output (list systemctl "--user" "list-units" "--all" "--plain" "--no-legend"
                                            (format nil "~a*" *scope-prefix*))
                                      :seconds 10 :environment (scope-environment))))
         (left (loop for line in (and listed (uiop:split-string listed :separator '(#\Newline)))
                     for words = (tuatara.text:split-words line '(#\Space))
                     ;; the name first, after a mark when the unit is in trouble
                     for name = (find-if #'scope-name-owner words :end (min 2 (length words)))
                     when (and name (scope-left-p name)) collect name)))
    (if (and left (stop-scopes left)) (length left) 0)))
