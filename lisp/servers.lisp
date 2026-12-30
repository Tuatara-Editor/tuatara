;;;; lisp/servers.lisp --- The machines whose daemons you trust with more than keys and a screen.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A client of a daemon on another machine (tuatara --client=HOST) gives
;;;; that machine nothing of the desk but the keys typed and the size of the
;;;; screen. A machine on the list of trusted servers may be given more, each
;;;; thing turned on by itself and off until it is: the ssh agent, gpg-agent,
;;;; the clipboard and files dropped on the window. The list is kept between
;;;; sessions (a list of trust: a line not understood gives nothing) and
;;;; changed only by the commands of M-x server-manager; the client reads it
;;;; before it runs ssh, so nothing on the other machine can turn one on.

(in-package #:tuatara.defaults)

(defun host-refusal (host)
  "Why HOST cannot name a machine for ssh, in words, or NIL when it can: one
to 255 ASCII letters, digits, ., -, _ and at most one @, the account's name
before it and the machine's after it each there and neither starting with -
\(which ssh could read as an option)."
  (let ((parts (uiop:split-string host :separator "@")))
    (unless (and (<= 1 (length host) 255) (<= (length parts) 2)
                 (every (lambda (c) (and (< (char-code c) 128) (or (alphanumericp c) (find c ".-_@")))) host)
                 (every (lambda (part) (and (plusp (length part)) (char/= (char part 0) #\-))) parts))
      (format nil "~a cannot name a machine for ssh: letters, digits, \".\", \"-\" and \"_\", a user@ before it if ~
                   you like, and no \"-\" first" host))))

(defun plain-path-p (path &key relative)
  "True when PATH is from the root, or with RELATIVE may be from a home
directory instead, and holds only ASCII letters, digits, /, ., _ and -, no part
of it .. and none starting with -: nothing ssh or a shell reads as a token
to expand (%u, ~), a separator (:), a space or an option."
  (and (stringp path) (plusp (length path))
       (or relative (char= (char path 0) #\/))
       (every (lambda (c) (or (and (< (char-code c) 128) (alphanumericp c)) (find c "/._-"))) path)
       (notany (lambda (part) (or (string= part "..") (and (plusp (length part)) (char= (char part 0) #\-))))
               (uiop:split-string path :separator "/"))))

(defun forwardable-path-p (path)
  "True when PATH can be named to ssh as a socket to forward: a plain path
\(PLAIN-PATH-P), short enough for a socket."
  (and (plain-path-p path) (< (length path) tuatara.io:+most-socket-path+)))

;;; Running ssh and the programs beside it

(defparameter *ssh-program* "ssh"
  "The ssh program run to reach another machine, as TUATARA.IO:SYSTEM-PROGRAM finds it.")

(defun system-ssh ()
  "The full path of the ssh run to reach another machine (*SSH-PROGRAM*), found
only in the system's own directories of programs (TUATARA.IO:SYSTEM-PROGRAM);
NIL when there is none."
  (tuatara.io:system-program *ssh-program*))

(defparameter *ssh-options*
  '("StrictHostKeyChecking=yes" "ForwardAgent=no" "ForwardX11=no" "GSSAPIDelegateCredentials=no"
    "ClearAllForwardings=yes" "PermitLocalCommand=no" "RemoteCommand=none" "RequestTTY=no"
    "ExitOnForwardFailure=yes" "ConnectTimeout=30" "ServerAliveInterval=15" "ServerAliveCountMax=4"
    "ForkAfterAuthentication=no" "Tunnel=no" "StdinNull=no")
  "The ssh options a connection to another machine is opened with, a
daemon's or the files there: on the command line, they win over the ssh
configuration's. Only machines whose host key is known already are reached;
no agent, display, Kerberos ticket, local command, remote command, forward
or tunnel of the configuration's goes with the connection, and ssh neither
goes into the background nor stops reading its input. What the
configuration runs to reach a machine (ProxyCommand, KnownHostsCommand, a
Match exec) still runs, as it does for ssh typed by hand.")

(defun ssh-option-arguments (&optional agent-option)
  "The arguments giving ssh *SSH-OPTIONS*, each after -o, with AGENT-OPTION,
when given, in place of ForwardAgent=no."
  (loop for option in *ssh-options*
        append (list "-o" (if (and agent-option (string= option "ForwardAgent=no")) agent-option option))))

(defparameter *ssh-variables*
  '("TERM" "SSH_AUTH_SOCK" "SSH_ASKPASS" "SSH_ASKPASS_REQUIRE" "DISPLAY" "WAYLAND_DISPLAY" "XAUTHORITY"
    "DBUS_SESSION_BUS_ADDRESS" "XDG_RUNTIME_DIR" "KRB5CCNAME")
  "The environment variables ssh is given, of those programs started here
have, besides TUATARA.IO:*RESTRICTED-VARIABLES*: your terminal, the agent
holding your keys and the program asking for a passphrase on the desktop,
and your Kerberos ticket, so that you log in to the other machine as you
would yourself. Its PATH is the system's own directories of programs, and
nothing else reaches it.")

(defun ssh-environment (&rest settings)
  "The environment ssh, and the programs beside it, run with, as NAME=VALUE
strings: the variables of *SSH-VARIABLES* programs started here have
\(TUATARA.IO:RESTRICTED-ENVIRONMENT), and PATH the system's own directories of
programs (TUATARA.IO:*SANDBOX-PATH*); each of SETTINGS, NAME=VALUE strings,
in place of the variable of its name."
  (apply #'tuatara.io:restricted-environment *ssh-variables* (format nil "PATH=~a" tuatara.io:*sandbox-path*)
         settings))

(defun ssh-window-askpass ()
  "The program ssh can ask for a passphrase in a window with, when a desktop
is running (TUATARA.IO:DESKTOP-P): the one SSH_ASKPASS names, as
gnome-ssh-askpass or ksshaskpass, else OpenSSH's own
\(TUATARA.IO:ASKPASS-PROGRAM); NIL when there is none or no desktop."
  (and (tuatara.io:desktop-p) (tuatara.io:askpass-program)))

(defun run-bounded (program arguments &key ask (seconds 30) (environment (ssh-environment)) input)
  "Run PROGRAM, by its full path, with ARGUMENTS in ENVIRONMENT, never
through a shell, SECONDS at most (TUATARA.IO:FILTER-THROUGH-PROGRAM). With
ASK, it has the editor's standard input, so that ssh or ssh-add can ask for
a password or passphrase on the terminal, as they do; INPUT, a file stream
or path, or octets, is its standard input, else it reads nothing. Three
values: its exit code, or NIL when it was ended for taking too long, and
what it wrote on its standard output and on its error output, the first
TUATARA.IO:*PROGRAM-SAID-LIMIT* octets of each, never to be shown raw."
  (let ((octets (and (typep input '(vector (unsigned-byte 8))) input)))
    (multiple-value-bind (output said code)
        (tuatara.io:filter-through-program
         (cons program arguments)
         (and octets (lambda (fd)
                       (handler-case (tuatara.io:write-octets fd octets :path program)
                         (tuatara.io:file-system-error () nil))))
         :input (cond (octets nil) (input) (ask t)) :seconds seconds :environment environment
         :limit tuatara.io:*program-said-limit* :truncate t)
      (values code (if output (tuatara.text:lenient-string output) "") said))))

(defun openssh-version (program)
  "The version of OpenSSH whose ssh is PROGRAM, as a list of numbers, 10.2
as (10 2) (TUATARA.TEXT:SOFTWARE-VERSION-NUMBERS); NIL when it does not say
one."
  (tuatara.text:software-version-numbers (nth-value 2 (run-bounded program '("-V") :seconds 10)) "OpenSSH_"))

(defun ssh-settings (program host)
  "What ssh, PROGRAM, makes of its configuration for HOST (ssh -G), as a
list of (KEY . VALUE), the keys in lower case, in the order it says them."
  (multiple-value-bind (code said) (run-bounded program (list "-G" "--" host) :seconds 10)
    (and (eql code 0)
         (loop for line in (uiop:split-string said :separator '(#\Newline))
               for space = (position #\Space line)
               when space collect (cons (string-downcase (subseq line 0 space)) (subseq line (1+ space)))))))

(sb-ext:defglobal **ssh-host-settings** (make-hash-table :test 'equal :synchronized t)
  "What ssh makes of its configuration for each host name asked of
SSH-HOST-SETTINGS, as (SETTINGS . WHEN), WHEN the internal real time it was
asked.")

(defparameter *ssh-settings-seconds* 60
  "The seconds what ssh makes of a host name (SSH-HOST-SETTINGS) is kept before ssh is asked again.")

(defun ssh-host-settings (host)
  "What ssh makes of its configuration for HOST ([user@]machine, or an alias
of it), as SSH-SETTINGS gives it, kept *SSH-SETTINGS-SECONDS* for each HOST;
NIL when HOST cannot name a machine (HOST-REFUSAL), ssh is not installed or
says nothing. ssh -G reaches no machine, but is a program run on the thread
asking: not for the editor's own thread."
  (let ((kept (gethash host **ssh-host-settings**)) (now (get-internal-real-time)))
    (if (and kept (< (- now (cdr kept)) (* *ssh-settings-seconds* internal-time-units-per-second)))
        (car kept)
        (let ((settings (ssh-own-settings host)))
          (setf (gethash host **ssh-host-settings**) (cons settings now))
          settings))))

(defun ssh-own-settings (host)
  "What ssh makes of its configuration for HOST ([user@]machine, or an alias of
it) now, as SSH-SETTINGS gives it, asked anew each time and kept nowhere; NIL as
SSH-HOST-SETTINGS gives it. Not for the editor's own thread."
  (let ((program (and (not (host-refusal host)) (system-ssh))))
    (and program (ssh-settings program host))))

(defun ssh-known-name (host &optional (settings (ssh-own-settings host)))
  "The name ssh keeps the key of HOST ([user@]machine, or an alias of its
configuration) under in its known hosts, from what ssh makes of its
configuration, SETTINGS as SSH-SETTINGS gives them, asked of ssh unless given
\(SSH-OWN-SETTINGS), which is not for the editor's own thread: the machine's,
[machine]:port for a port of its own, or the one HostKeyAlias gives; HOST's
machine when ssh says none."
  (let* ((alias (cdr (assoc "hostkeyalias" settings :test #'string=)))
         (name (or (cdr (assoc "hostname" settings :test #'string=)) (subseq host (1+ (or (position #\@ host) -1)))))
         (port (or (cdr (assoc "port" settings :test #'string=)) "22")))
    (cond ((and alias (string/= alias "none")) alias)
          ((string= port "22") name)
          (t (format nil "[~a]:~a" name port)))))

(defun ssh-jump (host)
  "The machines ssh goes through to reach HOST (ProxyJump), as its
configuration has them, with commas between, their signs %h, %n, %p, %r and %%
written out as ssh does; or NIL. Not for the editor's own thread
\(SSH-OWN-SETTINGS)."
  (let* ((settings (ssh-own-settings host))
         (jump (cdr (assoc "proxyjump" settings :test #'string=))))
    (flet ((setting (key) (or (cdr (assoc key settings :test #'string=)) "")))
      (and jump
           (string/= jump "none")
           (cl-ppcre:regex-replace-all "%[hnpr%]" jump
                                       (lambda (sign)
                                         (ecase (char sign 1)
                                           (#\h (setting "hostname"))
                                           (#\n (subseq host (1+ (or (position #\@ host) -1))))
                                           (#\p (setting "port"))
                                           (#\r (setting "user"))
                                           (#\% "%")))
                                       :simple-calls t)))))

;;; What ssh writes: its own log apart from a server's words

(defun ssh-log-path (directory &optional part)
  "Where the ssh whose private directory is DIRECTORY keeps its own log
\(SSH-LOG-ARGUMENTS); with PART, a string, that of one ssh of several."
  (tuatara.io:path-join directory (format nil "log~@[.~a~]" part)))

(defun ssh-error-path (directory &optional part)
  "Where what the ssh whose private directory is DIRECTORY writes on its error
output is kept: a server's banner, and what programs there and a jump host's
ssh say. PART is as SSH-LOG-PATH takes it."
  (tuatara.io:path-join directory (format nil "e~@[.~a~]" part)))

(defun ssh-log-arguments (directory)
  "The arguments having ssh write its own messages to a log in DIRECTORY, a
private directory, so that a server's banner, which goes to its error output
all the same, is never taken for them; how much it writes is told here, so that
a LogLevel of its configuration changes nothing. The ssh that ssh itself runs to
a machine on the way (ProxyJump) writes on the error output."
  (list "-E" (ssh-log-path directory) "-o" "LogLevel=INFO"))

(defun ssh-written-octets (path)
  "What ssh wrote in the file at PATH, the first
TUATARA.IO:*PROGRAM-SAID-LIMIT* octets at most; NIL when there is none or it
cannot be read."
  (ignoring-errors-reported ("reading what ssh said")
                            (and (tuatara.io:path-kind path :follow nil)
                                 (tuatara.io:file-octets path :limit tuatara.io:*program-said-limit*))))

(defun ssh-parts (directory)
  "The parts of what was written in DIRECTORY, a private directory of ssh's: NIL
for the one ssh's (SSH-LOG-PATH), or a string for each of several."
  (or (remove-duplicates (loop for name in (tuatara.io:directory-names directory)
                               for dot = (position #\. name)
                               when (member (subseq name 0 dot) '("log" "e") :test #'string=)
                                 collect (and dot (subseq name (1+ dot))))
                         :test #'equal)
      (list nil)))

(defun ssh-written (directory)
  "What each ssh whose private directory is DIRECTORY wrote, a list of (PART
LOG SAID): PART as SSH-PARTS gives it, and as text its log and its error
output, each \"\" when there is nothing."
  (flet ((text (path) (tuatara.text:lenient-string (or (ssh-written-octets path) (tuatara.text:make-octets 0)))))
    (loop for part in (ssh-parts directory)
          collect (list part (text (ssh-log-path directory part)) (text (ssh-error-path directory part))))))

(defun ssh-log-lines (log)
  "The lines of LOG, ssh's log, that are not empty, the spaces at their ends taken off."
  (remove "" (mapcar (lambda (line) (string-trim '(#\Space #\Tab #\Return) line))
                     (uiop:split-string log :separator '(#\Newline)))
          :test #'string=))

(defun ssh-key-trouble (log)
  "What LOG, one ssh's own log, says of a host key: :CHANGED, not the one known,
:REVOKED, marked so in the known hosts, :UNKNOWN, not known yet and not
accepted; NIL for nothing.
A server can write lines of its own there: ssh quotes its parting message and
its lists of what it offers, and cuts a long one short, so that the last line of
all may be the server's. It never writes the first, as ssh begins each of
those with words of its own. So the first line counts, after those ssh writes
before it has met the server (of its configuration's lines, and of an address
that did not answer), and with it the last and the one before it."
  (let* ((lines (member-if-not (lambda (line)
                                 (cl-ppcre:scan (concatenate 'string "\\A(?:(?:(?!: ).)+ line \\d+: "
                                                             "|connect to address [\\w.:%]+ port \\d+: [A-Za-z ]+\\z)")
                                                line))
                               (ssh-log-lines log)))
         (boxed (cl-ppcre:scan "\\A@{20,}\\z" (or (first lines) "")))
         (before-last (or (car (last lines 2)) "")))
    (when (equal (car (last lines)) "Host key verification failed.")
      (cond ((and boxed (cl-ppcre:scan "\\AHost key for .* has changed and you have requested strict checking\\.\\z"
                                       before-last))
             :changed)
            ((and boxed (cl-ppcre:scan "\\A\\S+ host key for .* was revoked and you have requested strict checking"
                                       before-last))
             :revoked)
            ((or (null (rest lines)) (cl-ppcre:scan "\\ANo \\S+ host key is known for " (first lines)))
             :unknown)))))

(defun ssh-refusal-words (written &key host script)
  "What WRITTEN, what ssh wrote (SSH-WRITTEN), tells of a server it would not
reach, in plain words, and its kind as a second value: :CHANGED, the host key
differs from the one known for it, which may be an attack and is never offered
for trust; :REVOKED, the key is marked as not to be trusted; :UNKNOWN, a key ssh
does not know yet, not accepted (SSH-KEY-TROUBLE); :HELPER, ssh could not run
SCRIPT, the path of the program asking its questions, a path no server knows.
NIL for anything else, a key of a machine on the way among it, as those words
come where a server's do (SSH-SAID-WORDS). HOST is the host as you named it, or
NIL: the words name it, and the command that takes away an old key is made from
that name alone."
  (loop for (nil log) in written
        for trouble = (ssh-key-trouble log)
        do (when (and script (find (format nil "ssh_askpass: exec(~a)" script) (ssh-log-lines log)
                                   :test #'uiop:string-prefix-p))
             (return (values (format nil "ssh could not run the small program that asks its questions, in the cache ~
                                          directory here (a directory programs may not be run from, mounted noexec?)")
                             :helper)))
           (when trouble
             (return
               (values
                (ecase trouble
                  (:changed
                   (format nil "the host key of ~:[the server~;~:*~a~] differs from the one ssh knows, which may ~
                                be an attack (someone between you and the server): nothing was changed and nothing ~
                                connected; check with the machine's owner before removing the old key with ~
                                ssh-keygen -R ~:[and the server's name~;~:*~a~]"
                           host (and host (tuatara.text:shell-quoted (ssh-known-name host)))))
                  (:revoked
                   (format nil "the host key of ~:[the server~;~:*~a~] is marked as revoked in known_hosts: do not ~
                                connect; the key may be stolen, and the machine another (nothing connected)"
                           host))
                  (:unknown
                   (if host
                       (format nil "ssh does not know the key of ~a yet (Host key verification failed)" host)
                       (concatenate 'string "the server's key was not accepted, so ssh does not know it yet "
                                    "(Host key verification failed)"))))
                trouble)))))

(defun ssh-way-words (written host)
  "Words saying that ssh got no way through the machine it goes through to HOST
\(SSH-JUMP), and the command that shows why, when one of the logs of WRITTEN
\(SSH-WRITTEN) ends as ssh ends it then; NIL when none does, or HOST is reached
through no other machine. With HOST NIL, a server not known by name here, the
words name no machine. Not for the editor's own thread."
  (when (some (lambda (part)
                (equal (car (last (ssh-log-lines (second part)))) "Connection closed by UNKNOWN port 65535"))
              written)
    (if (null host)
        (concatenate 'string "if you go through another machine (ProxyJump), it was not reached, or did not reach the "
                     "server: ssh to it in a terminal shows why")
        (let* ((jump (ssh-jump host))
               (comma (position #\, jump :from-end t))
               (last (and jump (subseq jump (if comma (1+ comma) 0)))))
          (and jump
               (tuatara.frontend:shown-words
                (format nil "~a, the machine on the way, was not reached, or did not reach ~a: ssh~@[ -J ~a~] ~a in a ~
                             terminal shows why"
                        last host (and comma (tuatara.text:shell-quoted (subseq jump 0 comma)))
                        ;; a port is taken only in this form
                        (tuatara.text:shell-quoted
                         (format nil "~:[~;ssh://~]~a" (cl-ppcre:scan "[^:]:\\d+\\z" last) last)))))))))

(defparameter *ssh-said-shown* 1200
  "The most columns of ssh's logs, and as many of a server's words, shown in a
refusal: enough for the longest of ssh's own warnings, whole.")

(defun ssh-said-words (written &optional host)
  "What ssh wrote, WRITTEN (SSH-WRITTEN), as a refusal shows it: its logs and
then its error output, each cleaned, on one line, the rows of @ of its warnings
left out and the middle of a long one, and said to be, or to quote, what may be
the server's: a warning about the key of a machine on the way is there too. Then
that the machine on the way to HOST, the host as you named it, was not reached
\(SSH-WAY-WORDS). NIL when there is none of these."
  (flet ((shown (field)
           (let* ((lines (remove-if (lambda (line) (cl-ppcre:scan "\\A@{20,}\\z" line))
                                    (loop for part in written append (ssh-log-lines (funcall field part)))))
                  (text (tuatara.frontend:shown-words (tuatara.text:one-line (format nil "~{~a~^ ~}" lines))))
                  (start (floor *ssh-said-shown* 3)))
             (cond ((string= text "") nil)
                   ((> (length text) *ssh-said-shown*)
                    (format nil "~a…~a" (subseq text 0 start)
                            (subseq text (- (length text) (- *ssh-said-shown* start 1)))))
                   (t text)))))
    (let ((parts (append (let ((log (shown #'second)))
                           (and log (list (format nil "ssh's log, which may quote the server: ~a" log))))
                         (let ((said (shown #'third)))
                           (and said (list (format nil "said while connecting, perhaps by the server: ~a" said))))
                         (let ((way (ssh-way-words written host)))
                           (and way (list way))))))
      (and parts (format nil "~{~a~^; ~}" parts)))))

(defun ssh-said-briefly (written &optional host)
  "What matters most of what ssh wrote, WRITTEN (SSH-WRITTEN): that the machine
on the way to HOST was not reached (SSH-WAY-WORDS), which may be longer than a
line of a terminal; else the last line of its log, cleaned and said to be one
that may quote the server, in 80 columns at most, a long one without its middle,
as its end says what went wrong. NIL when its log is empty. SSH-SAID-WORDS gives
the whole."
  (or (ssh-way-words written host)
      (let ((line (car (last (loop for part in written append (ssh-log-lines (second part)))))))
        (and line
             ;; 80 columns in all
             (format nil "ssh's log (may quote the server): ~a"
                     (tuatara.display:fit-columns (tuatara.frontend:shown-words line) '() 46 :middle t))))))

(defun ssh-machine (host)
  "The machine ssh reaches for HOST ([user@]machine, or an alias of its
configuration), as hostname:port from what ssh makes of its configuration
\(SSH-HOST-SETTINGS), so that two names of one machine, and two accounts on
it, are told the same; HOST itself when ssh says none. Not for the editor's
own thread."
  (let* ((settings (ssh-host-settings host))
         (name (cdr (assoc "hostname" settings :test #'string=))))
    (if name
        (format nil "~a:~a" (string-downcase name) (or (cdr (assoc "port" settings :test #'string=)) "22"))
        host)))

;;; The list

(defvar *servers-kept* 200
  "How many trusted servers are remembered.")

(defparameter *server-fields* '(:host :agent :destinations :gpg :clipboard :files :added :program)
  "The fields of an entry of the list of trusted servers, in the order of the
entry: the machine, whether the ssh agent is forwarded, the machines its keys
may be used for from there, whether gpg-agent is forwarded and the clipboard
shared, the directory dropped files go to, the day it was trusted, and the
tuatara to run there, which an entry may leave out.")

(defun server-plist (entry)
  "The fields of ENTRY, an entry of the list of trusted servers, as a plist
named by *SERVER-FIELDS*."
  (loop for field in *server-fields*
        for rest = entry then (cdr rest)
        append (list field (car rest))))

(defun server-field (entry field)
  "The FIELD (one of *SERVER-FIELDS*) of ENTRY, an entry of the list of trusted servers."
  (getf (server-plist entry) field))

(defun server-entry-with (entry field value)
  "A copy of ENTRY, an entry of the list of trusted servers, with its FIELD
\(one of *SERVER-FIELDS*) VALUE; a tuatara to run there of NIL is left out."
  (let* ((fields (server-plist entry))
         (changed (loop for (name old) on fields by #'cddr collect (if (eq name field) value old))))
    (if (null (car (last changed)))
        (butlast changed)
        changed)))

(defun server-entry (host agent destinations gpg clipboard files added &optional program)
  "An entry of the list of trusted servers: the fields of *SERVER-FIELDS* in
order, the last left out when NIL."
  (append (list host agent destinations gpg clipboard files added) (and program (list program))))

(defun server-line (entry)
  "The line of the list of trusted servers for ENTRY, as *SERVER-FIELDS* names
its fields."
  (destructuring-bind (&key host agent destinations gpg clipboard files added program) (server-plist entry)
    (format nil "~a~c~:[no~;yes~]~c~:[-~;~:*~{~a~^,~}~]~c~:[no~;yes~]~c~:[no~;yes~]~c~:[-~;~:*~a~]~c~a~@[~c~a~]"
            host #\Tab agent #\Tab destinations #\Tab gpg #\Tab clipboard #\Tab files #\Tab added
            (and program #\Tab) program)))

(defun parse-server-line (line)
  "The entry LINE of the list of trusted servers writes, (HOST AGENT
DESTINATIONS GPG CLIPBOARD FILES ADDED [PROGRAM]), or NIL for a line that makes
no sense. HOST is a machine as ssh takes it (HOST-REFUSAL). AGENT, GPG and
CLIPBOARD are true for yes. DESTINATIONS is the machines a key of the agent may
be used for from there, a list. FILES is the directory there dropped files go to,
or NIL. ADDED is the day it was trusted, as 2026-11-05. PROGRAM, when the line
has it and it is not -, is the tuatara to run there, a plain path
\(PLAIN-PATH-P), as it goes to the shell there. Every one of these fields must
be understood, or the line gives nothing; fields after them are passed over
\(STATE-LINE-FIELDS)."
  (let ((fields (state-line-fields line)))
    (when (<= 7 (length fields))
      (destructuring-bind (host agent destinations gpg clipboard files added &optional (program "-") &rest later) fields
        (declare (ignore later))
        (flet ((yes (field)
                 (cond ((string= field "yes") t)
                       ((string= field "no") nil)
                       (t (return-from parse-server-line nil)))))
          (let ((destinations (if (string= destinations "-") '() (uiop:split-string destinations :separator ","))))
            (and (null (host-refusal host))
                 (notany #'host-refusal destinations)
                 (or (string= files "-") (plain-path-p files :relative t))
                 (cl-ppcre:scan "^\\d{4}-\\d\\d-\\d\\d$" added)
                 (or (member program '("-" "") :test #'string=) (plain-path-p program :relative t))
                 (server-entry host (yes agent) destinations (yes gpg) (yes clipboard)
                               (and (string/= files "-") files) added
                               (and (not (member program '("-" "") :test #'string=)) program)))))))))

(define-state-list *trusted-servers* "ssh-servers" 'parse-server-line 'server-line '*servers-kept*
  :header (format nil "# The machines whose daemons are trusted with more than keys and the screen, the latest~%~
                       # first: the machine as ssh takes it; the ssh agent forwarded; the machines its keys~%~
                       # may be used for from there; gpg-agent forwarded; the clipboard shared; the directory~%~
                       # there dropped files go to; the day it was trusted; the tuatara to run there, when~%~
                       # another than the one on its PATH. Changed by M-x server-manager.~%")
  :path-of #'first :fields 8 :trust t :line-key (field-line-key 7 0))

(defun server-permissions (host)
  "What the machine HOST, as given to tuatara --client=, is trusted with, as a
plist. :AGENT is the ssh agent forwarded. :DESTINATIONS is the machines its keys
may be used for from there. :GPG is gpg-agent forwarded. :CLIPBOARD is the
clipboard shared. :FILES is the directory there files dropped on the window go to,
or NIL. :PROGRAM is the tuatara to run there, or NIL for the one on its PATH.
NIL for a machine not on the list, which is given nothing."
  (let ((entry (state-list-find *trusted-servers* host)))
    (and entry
         (destructuring-bind (&key agent destinations gpg clipboard files program &allow-other-keys)
             (server-plist entry)
           (list* :agent agent :destinations destinations :gpg gpg :clipboard clipboard :files files
                  (and program (list :program program)))))))

;;; The list's buffer

(define-major-mode servers-mode marked-list-mode
  "The trusted servers (\\[server-manager]): a line each machine whose daemon a
client here may be given more than keys and the screen, and what it is given.
\\<servers-mode>\\[server-trust] trusts another; on the line's server, or those
marked, \\[server-toggle-agent] turns forwarding the ssh agent on or off,
\\[server-agent-destinations] names the machines its keys may be used for from
there, \\[server-toggle-gpg] turns forwarding gpg-agent on or off,
\\[server-toggle-clipboard] sharing the clipboard, \\[server-toggle-files]
sending dropped files to a directory there; each asks before it gives anything.
\\[server-tuatara-program] names the tuatara to run there.
\\[server-bring-language-server] and \\[server-remove-language-server] take a
language server there and away again. \\[list-mark-for-deletion] marks a server
to forget, \\[list-execute] forgets those marked, \\[list-delete-marked] the
marked ones or the one on the line, after asking; \\[revert-buffer] lists them
again."
  :lighter "Servers" :interactive nil)

(defvar *servers-keymap* (mode-keymap 'servers-mode)
  "Keys of the list of trusted servers (servers-mode's keymap).")

(defparameter *servers-columns* '((" M" :width 2)
                                  ("Server" :width 24)
                                  ("Agent" :width 5)
                                  ("Keys used for" :width 24)
                                  ("GPG" :width 3)
                                  ("Clipboard" :width 9)
                                  ("Dropped files to" :width 18)
                                  ("Trusted" :width 10)
                                  ("Tuatara there"))
  "The columns of the list of trusted servers, as TABLE-HEADING-PIECES takes
them: the mark, the machine, whether the ssh agent is forwarded, the machines
its keys may be used for from there, whether gpg-agent is forwarded, whether
the clipboard is shared, the directory dropped files go to, the day it was
trusted, and the tuatara to run there.")

(defun servers-show (buffer &optional (point 2))
  "Fill BUFFER, the list of trusted servers, point on line POINT, or with
:keep on the line it was on, marks kept on the servers still there."
  (let ((entries (state-list-entries *trusted-servers*)))
    (render-table-list
     buffer *servers-columns* entries
     (lambda (entry mark section)
       (declare (ignore section))
       (destructuring-bind (&key host agent destinations gpg clipboard files added program) (server-plist entry)
         (flet ((yes (on) (if on "yes" (cons "no" :list-dim))))
           (list (list-mark-sign mark) (cons host (list-mark-face mark)) (yes agent)
                 (if destinations (format nil "~{~a~^, ~}" destinations) (if agent "any" ""))
                 (yes gpg) (yes clipboard) (or files (cons "no" :list-dim)) (cons added :list-date)
                 (or program "")))))
     :marked-by (lambda (entry section) (declare (ignore section)) (server-field entry :host))
     :after (list (if entries
                      (format nil "~%   ~d server~:p trusted; a machine not listed is given nothing~%" (length entries))
                      (substitute-command-keys
                       (format nil "~%   No server is trusted: a daemon on another machine is given nothing of this ~
                                    one. \\<servers-mode>\\[server-trust] trusts one.~%"))))
     :point point
     :refill (lambda (buffer) (servers-show buffer :keep)))))

(keep-shown-current 'servers-mode (lambda (list) (declare (ignore list)) (state-list-entries *trusted-servers*)))

(define-command server-manager (:cursors :once)
  "List the trusted servers, the machines whose daemons a client here (tuatara
--client=HOST) may give more than the keys typed and the size of the screen,
each with what it is given: the ssh agent, with the machines its keys may be
used for from there; gpg-agent; the clipboard; files dropped on the window,
sent to a directory there. A machine not listed is given nothing. There
\\<servers-mode>\\[server-trust] trusts another, \\[server-toggle-agent],
\\[server-toggle-gpg], \\[server-toggle-clipboard] and \\[server-toggle-files]
turn each on or off, after asking, and \\[list-delete-marked] forgets one."
  (let ((buffer (buffer-in-mode "*Servers*" 'servers-mode)))
    (servers-show buffer)
    (show-buffer buffer)))

(define-command server-trust (:cursors :once)
  "Trust a machine asked for in the minibuffer, as tuatara --client= names
it (build.example, me@build.example, or an alias of ~/.ssh/config): it goes
on the list of trusted servers (\\[server-manager]) with nothing given yet, each
thing then turned on there by itself."
  (let ((host (read-string "Trust the server: "
                           :trim t
                           :details (format nil "The machine as tuatara --client= names it: build.example, ~
                                                 me@build.example, or an alias of ~~/.ssh/config."))))
    (cond ((host-refusal host) (message "~a" (host-refusal host)))
          ((state-list-find *trusted-servers* host) (message "~a is trusted already" host))
          (t (state-list-put *trusted-servers*
                             (list (server-entry host nil '() nil nil nil (format-time "%F" (get-universal-time)))))
             (refill-open-list "*Servers*" 'servers-mode)
             (message "~a is trusted, with nothing given yet: \\[server-manager] turns each thing on" host)))))

(defun change-servers (noun change &key ask)
  "Change the servers marked in the list of trusted servers, or the one on
the line: CHANGE, a function of the entry, gives the changed one, and ASK,
when given, a function of a host and its entry, giving the question asked
before the change and, as a second value, its details, or NIL for none; NOUN
says what changed, for the message."
  (act-on-list (current-buffer)
               (lambda (list hosts)
                 (unwind-protect
                      (let ((changed '()))
                        ;; every answer is given before any server is changed
                        (dolist (host hosts)
                          (let ((entry (state-list-find *trusted-servers* host)))
                            (when (and entry
                                       (multiple-value-bind (question details) (and ask (funcall ask host entry))
                                         (or (null question) (y-or-n-p* question :details details))))
                              (push (funcall change entry) changed))))
                        (state-list-replace *trusted-servers* (nreverse changed))
                        (unmark-list list)
                        (message "~a: ~d server~:p changed" noun (length changed)))
                   (servers-show list :keep)))
               "server"))

(defun toggle-server (field noun question gives)
  "Turn the permission FIELD (one of *SERVER-FIELDS*) of the marked servers, or
the line's, on where it is off and off where it is on, asking before turning it
on with QUESTION, a format of the host, GIVES, also a format of the host,
saying in its details what the server is then given."
  (change-servers noun
                  (lambda (entry) (server-entry-with entry field (not (server-field entry field))))
                  :ask (lambda (host entry)
                         (and (not (server-field entry field))
                              (values (format nil question host) (format nil gives host))))))

(define-command server-toggle-agent (:cursors :once)
  "Forward your ssh agent to the server on the line, or those marked, or no
longer: on, the programs there can sign with your keys while a client
shows its daemon, each use asked about here, and only for the machines
named by \\<servers-mode>\\[server-agent-destinations] where OpenSSH can
limit them. Asked before it is turned on."
  (toggle-server :agent "ssh agent" "Forward your ssh agent to ~a?"
                 "~a may then use your ssh keys, each use confirmed here"))

(define-command server-toggle-gpg (:cursors :once)
  "Forward gpg-agent to the server on the line, or those marked, or no
longer: on, gpg there signs and decrypts with your keys, which stay here,
and cannot export or change them. The passphrase is asked here; while
gpg-agent here keeps it (up to its max-cache-ttl, as much as 8 hours), the
server can sign and decrypt with that key again without asking you. Asked
before it is turned on."
  (toggle-server :gpg "gpg-agent" "Forward gpg-agent to ~a?"
                 "~a may then sign and decrypt with your GnuPG keys, without asking you again while gpg-agent ~
                  keeps the passphrase (up to its max-cache-ttl, as much as 8 hours)"))

(define-command server-toggle-clipboard (:cursors :once)
  "Share the clipboard with the server on the line, or those marked, or no
longer: on, what is copied there reaches the clipboard here, as text with
no control characters, and the daemon there may read what is copied here.
Asked before it is turned on."
  (toggle-server :clipboard "clipboard" "Share the clipboard with ~a?"
                 "~a may then read your clipboard and copy into it"))

(define-command server-toggle-files (:cursors :once)
  "Send the files dropped on a window showing the daemon of the server on
the line, or those marked, to a directory there, asked for (from the home
directory there unless it begins with /), or no longer: on, a file dropped is
copied there, its size checked first, and nothing of it run."
  (change-servers "dropped files"
                  (lambda (entry)
                    (server-entry-with
                     entry :files
                     (and (not (server-field entry :files))
                          (let ((directory (read-string "Files dropped go to the directory: "
                                                        :initial "Dropped" :trim t
                                                        :details (format nil "On ~a, from its home directory ~
                                                                              unless it begins with /."
                                                                         (server-field entry :host)))))
                            (if (plain-path-p directory :relative t)
                                directory
                                (refuse "~a: a directory is letters, digits, /, ., _ and -, no part .. or ~
                                         starting with -" directory))))))))

(define-command server-agent-destinations (:cursors :once)
  "Name, in the minibuffer, the machines the keys of your ssh agent may be
used for from the server on the line, or those marked, commas between
them (github.com, me@git.example); none for any. Kept with OpenSSH 8.9 or
later here, which refuses a key's use for any other machine."
  (change-servers "machines for the agent's keys"
                  (lambda (entry)
                    (let* ((typed (read-string "Keys used for: "
                                               :details (format nil "Machines the keys may be used for from ~a, ~
                                                                     commas between (github.com, me@git.example); ~
                                                                     none for any."
                                                                (server-field entry :host))
                                               :initial (format nil "~{~a~^, ~}" (server-field entry :destinations))))
                           (hosts (and (string-not-equal (string-trim " " typed) "none")
                                       (remove "" (mapcar (lambda (h) (string-trim " " h))
                                                          (uiop:split-string typed :separator ","))
                                               :test #'string=)))
                           (bad (find-if #'host-refusal hosts)))
                      (when bad (refuse "~a" (host-refusal bad)))
                      (server-entry-with entry :destinations hosts)))))

(define-command server-tuatara-program (:cursors :once)
  "Name, in the minibuffer, the tuatara to run on the server on the line, or
those marked, when it is not the one on the PATH of the commands ssh runs
there: /opt/tuatara/bin/tuatara, or a name found on that PATH; empty for the
one on that PATH. Letters, digits, /, ., _ and - only, as it goes to the
shell on that machine."
  (change-servers "the tuatara run there"
                  (lambda (entry)
                    (let ((program (read-string "Tuatara to run there: "
                                                :details (format nil "On ~a; empty for the one on its PATH."
                                                                 (server-field entry :host))
                                                :initial (or (server-field entry :program) "") :trim t)))
                      (unless (or (string= program "") (plain-path-p program :relative t))
                        (refuse "~a: a program is letters, digits, /, ., _ and -, no part .. or starting with -"
                                program))
                      (server-entry-with entry :program (and (string/= program "") program))))))

(defmethod list-entry-noun ((mode servers-mode))
  "A trusted server."
  "server")

(defmethod delete-entries ((mode servers-mode) list keys mark)
  "Forget the servers, after asking: each is given nothing from then on."
  (declare (ignore mark))
  (if (ask-list-question (y-or-n-p*)
        (list-question "Forget" "server" keys :details "Each is given nothing from now on."))
      (progn (state-list-drop *trusted-servers* keys)
             (unmark-list list)
             (servers-show list :keep)
             (message "Forgot ~d server~:p" (length keys)))
      (message "Kept")))

(defun install-servers ()
  "Bind the keys of the list of trusted servers, all under \\`C-c': \\`C-c +'
trusts another, \\`C-c A', \\`C-c H', \\`C-c G', \\`C-c C' and \\`C-c F' change
what the servers marked are given, \\`C-c T' the tuatara run there."
  (declare-list-kind 'servers-mode :plain)
  (define-keys *servers-keymap* '(("C-c +" server-trust) ("C-c A" server-toggle-agent)
                                  ("C-c H" server-agent-destinations) ("C-c G" server-toggle-gpg)
                                  ("C-c C" server-toggle-clipboard) ("C-c F" server-toggle-files)
                                  ("C-c T" server-tuatara-program)))
  (commands-for-mode 'servers-mode "the list of trusted servers (\\[server-manager])" 'server-toggle-agent
                     'server-agent-destinations 'server-toggle-gpg 'server-toggle-clipboard 'server-toggle-files
                     'server-tuatara-program 'server-bring-language-server 'server-remove-language-server)
  (commands-for-mode 'gpg-keys-mode "the list of GnuPG keys (\\[gpg-keys-manager])" 'server-copy-keys))

;;; Public keys for the servers' keyrings

(defun run-on-server (host arguments &key input (seconds 60))
  "Run the command ARGUMENTS, words the shell there reads, on HOST through ssh,
nothing asked (BatchMode), nothing forwarded and no shared connection, SECONDS
at most: as RUN-BOUNDED, its exit code, what it wrote and what was said on the
error output, the first *PROGRAM-SAID-LIMIT* octets of each, never to be shown
raw; and, a fourth value, what ssh wrote (SSH-WRITTEN). Refused
when HOST cannot name a machine (HOST-REFUSAL) or ssh is not in the system's
directories of programs."
  (let ((program (or (let ((why (host-refusal host))) (and why (refuse "~a" why)))
                     (system-ssh)
                     (refuse "ssh is not installed in the system's directories of programs"))))
    (call-with-ssh-directory
     (lambda (directory)
       (multiple-value-bind (code output said)
           (run-bounded program (append '("-T" "-o" "BatchMode=yes" "-o" "ControlMaster=no" "-o" "ControlPath=none")
                                        (ssh-log-arguments directory) (ssh-option-arguments)
                                        (list "--" host) arguments)
                        :input input :seconds seconds)
         ;; its error output came by the pipe, not to a file
         (let ((written (ssh-written directory)))
           (setf (third (first written)) said)
           (values code output said written)))))))

(defun server-said-shown (said)
  "SAID, what a server's program wrote, on one line and at most 200
characters, as it may be shown."
  (let ((line (escape-controls (tuatara.text:one-line (string-trim '(#\Newline)
                                                                   (tuatara.runtime:secrets-hidden said))))))
    (subseq line 0 (min 200 (length line)))))

(defun server-unreached-words (host code written seconds)
  "Why ssh's run of a command on HOST, with exit code CODE and WRITTEN what ssh
wrote (SSH-WRITTEN), reached nothing there within SECONDS, in words; NIL when
it did."
  (cond ((null code) (format nil "~a did not answer within ~d second~:p" host seconds))
        ((eql code 255)
         (format nil "ssh could not reach ~a without asking~@[: ~a~]" host
                 (or (values (ssh-refusal-words written :host host)) (ssh-said-words written host))))))

(defun server-sum (host path)
  "The SHA-256 sum of the file at PATH on HOST as sha256sum there says it, in
lower-case hex, and NIL; else NIL and words saying why there is none: no
answer within five minutes, sha256sum failing or not there, or an answer that is
not a sum. PATH reaches sha256sum through xargs, from its input, and never
through the shell there, so a name of any characters is summed as it is; the
\\ sha256sum puts before the sum of a name holding a \\ or a line break is
passed over."
  (multiple-value-bind (code output said written)
      (run-on-server host '("xargs -0 sha256sum --") :seconds 300
                     :input (concatenate 'tuatara.text:octets (tuatara.text:string-octets path) #(0)))
    (let* ((line (if (uiop:string-prefix-p "\\" output) (subseq output 1) output))
           (why (or (server-unreached-words host code written 300)
                    (and (not (eql code 0)) (format nil "sha256sum on ~a says: ~a" host (server-said-shown said)))
                    (and (not (and (<= 66 (length line))
                                   (tuatara.text:lowercase-hex-p (subseq line 0 64) 64)
                                   (string= line "  " :start1 64 :end1 66)))
                         (format nil "~a answered with something that is not a sum" host)))))
      (if why (values nil why) (values (subseq line 0 64) nil)))))

(defun import-on-server (host octets)
  "Import the armoured public keys OCTETS into the keyring of gpg on HOST,
through ssh with no question asked (BatchMode) and nothing forwarded: words
saying what was done (IMPORT-WORDS), as gpg there said it."
  (let ((seconds 60))
    (multiple-value-bind (code output complained written)
        (run-on-server host '("gpg" "--batch" "--status-fd" "1" "--import") :input octets :seconds seconds)
      (let ((statuses (loop for line in (uiop:split-string output :separator '(#\Newline))
                            when (uiop:string-prefix-p "[GNUPG:] " line) collect (subseq line 9))))
        (or (server-unreached-words host code written seconds)
            (format nil "On ~a: ~a" host (import-words statuses (server-said-shown complained))))))))

(define-command server-copy-keys (:cursors :once)
  "Copy the public keys marked in the list of GnuPG keys (\\[gpg-keys-manager]),
or the one at the cursor, into gpg's keyring on a trusted server asked for,
so that \\[gpg-encrypt-file] there can encrypt to them: exported here and
imported there over ssh, in the background. Nothing secret is sent; ssh
logs in without asking, with a key of your agent."
  (let ((keys (gpg-keys-chosen))
        (hosts (mapcar #'first (state-list-entries *trusted-servers*))))
    (cond ((null keys) (message "No key on this line"))
          ((null hosts) (message "No server is trusted: \\[server-trust] trusts one"))
          (t (let ((host (completing-read (format nil "Copy ~d public key~:p to the server: " (length keys)) hosts
                                          :require-match t)))
               (when (member host hosts :test #'equal)
                 (with-exported-keys keys
                   (lambda (octets)
                     (gpg-in-background (format nil "importing ~d public key~:p on ~a" (length keys) host)
                                        (lambda (cancel) (declare (ignore cancel)) (import-on-server host octets))
                                        (lambda (words) (message "~a" words))
                                        :asker :agent)))))))))
