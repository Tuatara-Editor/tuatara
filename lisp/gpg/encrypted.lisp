;;;; lisp/gpg/encrypted.lisp --- Files encrypted with GnuPG (.gpg), their text never on disk.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A file whose name ends in .gpg opens decrypted: gpg (GnuPG) reads it from
;;;; a pipe and gives the text back through one, straight into memory, in the
;;;; background. A save sends the text through gpg first, encrypted to the keys
;;;; the file was encrypted to (or with a passphrase, as it was), so that only
;;;; the encrypted octets touch the disk; a new .gpg file asks whom to encrypt
;;;; it to in the minibuffer, keys or a passphrase, several at once, commas
;;;; between them. The passphrase is asked for by gpg-agent's own
;;;; pinentry, which keeps it out of the editor: its window in a desktop
;;;; session; in a terminal without one, its prompt in the terminal, lent to
;;;; it while gpg runs. Only where neither can ask, or when you say so, the
;;;; minibuffer asks, shown as stars and kept no longer than it takes to hand
;;;; it to gpg (*GPG-PASSPHRASE-FROM*).
;;;;
;;;; The decrypted text is kept from the disk and from other programs: no
;;;; auto-saved copy, no session file, no scratch file of a large sort or
;;;; replacement (refused past memory), no git gutter, no system clipboard but
;;;; on request (M-x gpg-copy-to-clipboard), no core dump of the editor while one is
;;;; open; an export asks first, since what it writes is not encrypted. A file
;;;; opened safely is never decrypted: evidence stays its encrypted octets.

(in-package #:tuatara.defaults)

(define-setting *gpg-program* "gpg"
  "The GnuPG program that decrypts and encrypts .gpg files.
A name is looked for only in the system's own directories of programs
(/usr/local/bin, /usr/bin, /bin), never in a directory of yours your PATH may
name, nor in the directory the editor is in.
- a full path from the root: /opt/gnupg/bin/gpg for example.
- a name: gpg as standard."
  :values file)

(define-setting *gpg-passphrase-from* :auto
  "Who asks for a passphrase gpg needs.
Pinentry keeps the passphrase out of the editor.
- :agent: gpg-agent's pinentry in its own window.
- :terminal: gpg-agent's pinentry in the terminal the editor shows in, lent to
  it while gpg runs.
- :minibuffer: the minibuffer, what is typed shown as stars (gpg's loopback,
  the passphrase then passes through the editor).
- :auto: the agent's window in a desktop session, else the terminal, else the
  minibuffer."
  :values (member :agent :terminal :minibuffer :auto))

(define-setting *gpg-loopback-warning* t
  "Whether the minibuffer asking for a passphrase for gpg's loopback shows a
window above it, while it asks.
The window says why it asks, how the passphrase goes and what that risks (the
garbage collector's copies, memory not locked, no keyboard grab, a look-alike).
- t: the window is shown.
- nil: the question alone, once you know them."
  :values boolean)

(defun gpg-path ()
  "The gpg program found (*GPG-PROGRAM*), as TUATARA.IO:SYSTEM-PROGRAM finds
it; NIL when there is none."
  (tuatara.io:system-program *gpg-program*))

(defun gpg-terminal ()
  "The terminal device the editor shows in, which gpg-agent's pinentry can be lent; NIL in a window of its own."
  (and *editor* (tuatara.frontend:frontend-terminal-device (editor-frontend *editor*))))

(defun gpg-asker ()
  "Who asks for passphrases, as *GPG-PASSPHRASE-FROM* says: :AGENT, :TERMINAL or :MINIBUFFER.
In the frame of a client on another machine, gpg-agent alone, whatever it
says: a passphrase is never typed into an editor on a server."
  (let ((from (let ((client (current-client)))
                (if (and client (client-far-p client)) :agent *gpg-passphrase-from*))))
    (case from
      ((:agent :minibuffer) from)
      (:terminal (if (gpg-terminal) :terminal :minibuffer))
      (t (cond ((tuatara.io:desktop-p) :agent)
               ((gpg-terminal) :terminal)
               (t :minibuffer))))))

(defun gpg-minibuffer-p ()
  "True when the minibuffer, not gpg-agent's pinentry, asks for passphrases (GPG-ASKER)."
  (eq (gpg-asker) :minibuffer))

(defun loopback-warning ()
  "The warning shown above the minibuffer while it asks for a passphrase for
gpg's loopback: why it asks, how the passphrase goes, and what that risks."
  (format nil "Warning: this passphrase goes through Tuatara, not gpg-agent's pinentry.
Why: ~a.
How: gpg's loopback mode. Tuatara holds what you type as text, hands it to gpg
through a pipe of its own (never a file or an argument), then overwrites it;
it is kept nowhere and goes to no log. The risks pinentry does not have:
 - the garbage collector may have copied it in memory before it is overwritten,
   and a copy stays until that memory is used again;
 - that memory is not locked: it can reach swap on disk, or a capture of memory;
 - typing has no keyboard grab: a program watching the keyboard could see it;
 - a program that only looks like Tuatara could ask the same way.
Pinentry keeps it out of Tuatara: *gpg-passphrase-from* :auto uses gpg-agent's
window on a desktop, or its prompt in the terminal Tuatara runs in. C-g: nothing.
Off: (setf *gpg-loopback-warning* nil).~%"
          (if (eq *gpg-passphrase-from* :minibuffer)
              "you chose it (*gpg-passphrase-from* :minibuffer)"
              "no desktop for gpg-agent's window, and no terminal Tuatara can lend its prompt")))

(defun gpg-read-passphrase (prompt &key confirm fresh)
  "Ask for a passphrase gpg needs in the minibuffer (READ-PASSWORD, PROMPT,
CONFIRM and FRESH as it takes them). The risks of gpg's loopback are its details
\(LOOPBACK-WARNING), unless *GPG-LOOPBACK-WARNING* is NIL."
  (read-password prompt :confirm confirm :fresh fresh
                        :details (and *gpg-loopback-warning*
                                      (destructuring-bind (first . more) (tuatara.text:text-lines (loopback-warning))
                                        (cons (cons first :warning) more)))))

(defun gpg-passphrase-for (what &key encrypting path)
  "With the minibuffer asking for passphrases (GPG-MINIBUFFER-P), the passphrase
for WHAT (words, as a file's name) asked for there (GPG-READ-PASSPHRASE): with
ENCRYPTING, a plist of :KEYS and :SYMMETRIC, the one to encrypt it with, typed
twice, and only when it is encrypted with a passphrase; with PATH, the one
opening the encrypted file there, only when a passphrase opens it
\(OPENPGP-PASSPHRASE-OPENS-P, its first octets read); with neither, the one
opening it. NIL when nothing is asked, as when gpg-agent's pinentry asks. Given up
at once while the editor is ended with no one to ask, whoever would ask."
  (when (and *ending-under-way* (or (null encrypting) (getf encrypting :symmetric)))
    (error 'quit))
  (when (and (gpg-minibuffer-p)
             (or (null encrypting) (getf encrypting :symmetric))
             (or (null path) (openpgp-passphrase-opens-p (tuatara.io:file-head path))))
    (if encrypting
        (gpg-read-passphrase (format nil "Passphrase to encrypt ~a with: " what) :confirm t)
        (gpg-read-passphrase (format nil "Passphrase for ~a: " what)))))

(defvar *gpg-terminal-lent* nil
  "While a job's gpg may ask in the terminal lent to it (START-GPG-JOB), a list
of the terminal's device and a function giving the terminal back; NIL elsewhere.")

(defun give-terminal-back ()
  "Let the editor have the terminal lent to a job's gpg again (START-GPG-JOB), as
nothing more is asked there. Elsewhere, nothing."
  (when *gpg-terminal-lent* (funcall (second *gpg-terminal-lent*))))

(defun start-gpg-job (job work words asker name)
  "Start JOB, which runs gpg by WORK, a function of it, on a thread called NAME.
When ASKER (GPG-ASKER) is :TERMINAL, the terminal is lent to gpg-agent's
pinentry, WORDS shown there, until WORK says it is done asking
\(GIVE-TERMINAL-BACK) or ends, and the editor waits as long. Given up there, by
C-c or the terminal closed, JOB is stopped."
  (if (eq asker :terminal)
      (let ((device (gpg-terminal)) (back (sb-thread:make-semaphore)))
        (with-gpg-terminal words
          (lambda (given-up)
            (tuatara.runtime:start-job-thread
             job
             (lambda (job)
               (let ((*gpg-terminal-lent* (list device (lambda () (sb-thread:signal-semaphore back)))))
                 (unwind-protect (funcall work job) (give-terminal-back))))
             :name name)
            ;; a job with no thread to be had never says so
            (loop with stopped = nil
                  until (or (sb-thread:wait-on-semaphore back :timeout 1/5)
                            (not (tuatara.runtime:job-running-p job)))
                  do (when (and (car given-up) (not stopped))
                       (setf stopped t)
                       (tuatara.runtime:job-stop job))))))
      (tuatara.runtime:start-job-thread job work :name name))
  job)

(defun with-gpg-terminal (words function)
  "Call FUNCTION, gpg run in it, with the terminal lent to gpg-agent's pinentry
when it asks there (GPG-ASKER :TERMINAL), WORDS shown on the terminal
meanwhile; else just call it. FUNCTION takes a cons whose car turns true when
the question is given up there (FRONTEND-LEND-TERMINAL): it then ends gpg."
  (if (eq (gpg-asker) :terminal)
      (tuatara.frontend:frontend-lend-terminal
       (editor-frontend *editor*) function
       :words (format nil "Tuatara: ~a; gpg-agent asks here for a passphrase it needs (C-c: give it up)." words))
      (funcall function (list nil))))

;;; Running gpg

(defparameter *gpg-variables*
  '("GNUPGHOME" "TERM" "GPG_TTY" "DISPLAY" "WAYLAND_DISPLAY" "XAUTHORITY" "DBUS_SESSION_BUS_ADDRESS"
    "XDG_RUNTIME_DIR" "PINENTRY_USER_DATA")
  "The environment variables gpg is given, of those programs started from the
editor have, besides TUATARA.IO:*RESTRICTED-VARIABLES*: where your keyring
is, and where gpg-agent and its pinentry find your terminal or desktop. Its
PATH is the system's own directories of programs, and nothing else reaches it.")

(defparameter *gpg-staying-home-options*
  '("--disable-dirmngr" "--no-auto-key-retrieve" "--no-auto-key-locate" "--no-auto-key-import"
    "--list-options" "no-show-photos" "--verify-options" "no-show-photos")
  "The options every gpg run is given, after those of your gpg.conf, so that
whatever that or a file asks, gpg fetches no key over the network, takes
none into your keyring from a signed file, and starts no program to show the
photo in a key. Those of *GPG-NEWER-OPTIONS* only a gpg that knows them is
given.")

(defparameter *gpg-plain-options*
  '("--log-file" "-" "--debug-level" "none" "--no-verbose" "--no-rfc2440-text" "--no-textmode"
    "--no-allow-multiple-messages" "--no-use-embedded-filename" "--faked-system-time" "18446744073709551615")
  "The options every gpg run is given, after those of your gpg.conf, so that
no line of that sends what gpg says, or the key of a message, to a file of
its own, nor changes what a signature is told to cover: what gpg says comes to
Tuatara alone, without its debugging; blanks at a line's end count as signed
in a detached signature; a file is signed as its octets are; a second message
is an error; and the time is the clock's (the number, -1 as gpg reads it,
undoes a time given it there).")

(defparameter *gpg-refused-options*
  '(("names a file descriptor by its number, which is another one in the gpg Tuatara runs: the text, or your list of ~
      trusted keys, could be read from it or written over"
     "logger-fd" "status-fd" "passphrase-fd" "command-fd" "attribute-fd" "override-session-key-fd")
    ("has gpg write over that file, unasked, even as it only checks a signature"
     "output" "status-file" "attribute-file")
    ("has gpg leave out what says which part is the text: what it encrypts or signs opens as nothing"
     "no-literal")
    ("has gpg give the inside of a message as it is packed, not its text"
     "unwrap")
    ("has gpg write nothing and still end well"
     "dry-run")
    ("tells gpg what to make, whatever it is asked for: a signature could take the place of an encrypted file"
     "sign" "detach-sign" "clear-sign" "clearsign" "encrypt" "symmetric"))
  "The options no gpg.conf may give the gpg Tuatara runs, as nothing on its
command line undoes them, each group after why, a format control
\(GPG-OPTIONS-REFUSAL). Those that can be undone are in *GPG-PLAIN-OPTIONS*; any
other that changes what gpg makes has it fail, or is yours to choose.")

(defparameter *gpg-system-options-file* "/etc/gnupg/gpg.conf"
  "The file of options gpg reads before yours, for everyone on the machine.")

(defun gpg-home ()
  "The directory gpg takes its keys and options from: GNUPGHOME, or with none ~/.gnupg."
  (let ((home (tuatara.io:program-variable "GNUPGHOME")))
    (if (and home (plusp (length home)))
        home
        (tuatara.io:path-join (or (tuatara.io:program-variable "HOME")
                                  (sb-posix:passwd-dir (sb-posix:getpwuid (sb-posix:geteuid))))
                              ".gnupg"))))

(defun gpg-options-files (program environment)
  "The files the gpg program at PROGRAM, run with ENVIRONMENT, reads options
from: *GPG-SYSTEM-OPTIONS-FILE*, and in GPG-HOME the one made for its version
alone (gpg.conf-2.4.9, gpg.conf-2.4, gpg.conf-2, the first there is), else
gpg.conf. Its version is asked only when there is such a file; not told, all of
them count."
  (let* ((home (gpg-home))
         (own (tuatara.io:directory-names home :keep (lambda (name) (tuatara.text:octets-at-p name "gpg.conf-"))))
         (version (and own (cl-ppcre:scan-to-strings
                            "[0-9]+(?:\\.[0-9]+)*"
                            (or (tuatara.io:program-output (list program "--version")
                                                           :seconds 5 :environment environment)
                                ""))))
         (first (and version
                     (loop for part = version then (subseq part 0 (position #\. part :from-end t))
                           for name = (concatenate 'string "gpg.conf-" part)
                           when (member name own :test #'string=) return name
                           while (find #\. part)))))
    (cons *gpg-system-options-file*
          (mapcar (lambda (name) (tuatara.io:path-join home name))
                  (cond (first (list first))
                        (version (list "gpg.conf"))
                        (t (cons "gpg.conf" own)))))))

(defparameter *gpg-options-most* (* 1024 1024)
  "The most octets of a gpg.conf looked through (GPG-OPTIONS-REFUSAL): gpg is not run with a longer one.")

(defun gpg-options-refusal (path)
  "Why gpg is not to run with the file of options at PATH, in words naming the
file, the line and what to do, when a line of it gives an option of
*GPG-REFUSED-OPTIONS*, or when it is longer than *GPG-OPTIONS-MOST*; else NIL,
as for a file not there or not to be read. A line is read as gpg reads it:
blanks, the option's whole name without dashes, and its value after a blank; #
begins a comment, and a byte order mark before the first line is nothing. In the
system's file, lines after [ignore] count for nothing until [-ignore] or
[force]."
  (multiple-value-bind (octets size) (tuatara.io:file-head path *gpg-options-most*)
    (loop with ignored = nil
          with octets = (or octets #())
          with start = (if (tuatara.text:octets-at-p octets '(#xEF #xBB #xBF)) 3 0)
          for line in (uiop:split-string (map 'string #'code-char (subseq octets start)) :separator '(#\Newline))
          for number from 1
          for name = (first (tuatara.text:split-words line (map 'list #'code-char '(0 9 11 12 13 32))))
          for refused = (and name (not ignored)
                             (find-if (lambda (entry) (member name (rest entry) :test #'string=))
                                      *gpg-refused-options*))
          do (cond ((member name '("[ignore]" "[+ignore]") :test #'equal) (setf ignored t))
                   ((member name '("[-ignore]" "[force]" "[+force]") :test #'equal) (setf ignored nil)))
          when refused
            return (format nil "line ~d of ~a, ~a, ~?. Take that line out, or put a # before it"
                           number path name (first refused) '())
          finally (return (and size (> size *gpg-options-most*)
                               (format nil "~a is longer than ~a, too long to look through for lines that could cost ~
                                            you a file. Make it shorter"
                                       path (octets-words *gpg-options-most*)))))))

(defun refuse-gpg-options (program environment)
  "Refuse to run the gpg program at PROGRAM with ENVIRONMENT when a file it
reads options from gives one no command line undoes (GPG-OPTIONS-REFUSAL)."
  (let ((why (some #'gpg-options-refusal (gpg-options-files program environment))))
    (when why (refuse "gpg is not run: ~a" why))))

(defparameter *gpg-newer-options* '("--no-auto-key-import")
  "The options of *GPG-STAYING-HOME-OPTIONS* that older gpg versions (2.2.27
and before) do not know and refuse to run with: a gpg is given them only
when it lists them (GPG-OPTIONS).")

(sb-ext:defglobal **gpg-options** nil
  "The options the gpg last asked knows (GPG-OPTIONS): (PATH . OPTIONS), or NIL before.")

(defun gpg-options (program environment)
  "The options the gpg program at PROGRAM knows, as its --dump-options lists
them, run with ENVIRONMENT (GPG-ENVIRONMENT); asked of it once for each
program, in a few milliseconds, and kept. :UNKNOWN when it gives no answer
within 5 seconds, asked again the next time."
  (let ((known **gpg-options**))
    (if (equal program (car known))
        (cdr known)
        (multiple-value-bind (text ended-well)
            (tuatara.io:program-output (list program "--dump-options") :seconds 5 :environment environment)
          (if ended-well
              (cdr (setf **gpg-options** (cons program (uiop:split-string text :separator '(#\Newline)))))
              :unknown)))))

(defun forget-gpg-options ()
  "Forget the options gpg was found to know (GPG-OPTIONS), as a saved image is
made: the gpg where the image runs may be another."
  (setf **gpg-options** nil))

(pushnew 'forget-gpg-options sb-ext:*save-hooks*)

(defun gpg-staying-home-options (program environment)
  "The options of *GPG-STAYING-HOME-OPTIONS* the gpg program at PROGRAM is
given, run with ENVIRONMENT: those of *GPG-NEWER-OPTIONS* left out when it
says it does not know them (GPG-OPTIONS), kept when it gives no answer."
  (let ((known (gpg-options program environment)))
    (if (eq known :unknown)
        *gpg-staying-home-options*
        (remove-if (lambda (option)
                     (and (member option *gpg-newer-options* :test #'string=)
                          (not (member option known :test #'string=))))
                   *gpg-staying-home-options*))))

(defun gpg-home-refusal ()
  "Why the directory gpg takes its keys and options from is not safe, in words, or
NIL when it is. GNUPGHOME, or with none ~/.gnupg (your home directory while that is
not made yet), must be a directory of yours that only you may write in. It must be
no link, named from the root, every directory on the way to it root's or yours and
writable by others only with the sticky bit (DIRECTORY-REFUSAL). gpg reads its
options there, and options can have it run programs."
  (let ((uid (sb-posix:geteuid)) (home (gpg-home)) (named (tuatara.io:program-variable "GNUPGHOME")))
    (cond ((and named (plusp (length named)))
           (directory-refusal home (format nil "GNUPGHOME (~a)" home) uid :private nil))
          ((tuatara.io:path-stamp home :follow nil :failure nil) (directory-refusal home home uid :private nil))
          (t (let ((yours (tuatara.io:parent-path home)))
               (directory-refusal yours (format nil "your home directory (~a)" yours) uid :private nil))))))

(defun gpg-environment (asker)
  "The environment gpg runs with, as NAME=VALUE strings: the variables of
*GPG-VARIABLES* programs started from the editor have, PATH the system's own
directories of programs (TUATARA.IO:*SANDBOX-PATH*), and with ASKER :TERMINAL,
GPG_TTY the terminal lent to gpg-agent's pinentry. Refused, saying why, when
the directory gpg takes its keys and options from is not safe (GPG-HOME-REFUSAL)."
  (let ((device (and (eq asker :terminal) (or (first *gpg-terminal-lent*) (gpg-terminal))))
        (why (gpg-home-refusal)))
    (when why
      (refuse "gpg is not run: the directory gpg takes its keys and options from is not safe: ~a" why))
    (apply #'tuatara.io:restricted-environment *gpg-variables* (format nil "PATH=~a" tuatara.io:*sandbox-path*)
           (and device (list (format nil "GPG_TTY=~a" device))))))

(defparameter *gpg-least-output-limit* (* 64 1024 1024)
  "The most octets gpg may write however little it is given (GPG-MOST-OUTPUT).")

(defun gpg-most-output (size)
  "The most octets gpg may write for an input of SIZE octets: 32 times SIZE,
at least *GPG-LEAST-OUTPUT-LIMIT*; a file that would decompress to more is
refused."
  (max *gpg-least-output-limit* (* 32 size)))

(defun gpg-feed (fd octets path &optional sum)
  "Write to file descriptor (FD), a pipe gpg reads, OCTETS, or the file at
PATH a block at a time (FILE-SOURCE), never read whole into memory. Gives
back a list of the file's stamp, and with SUM the SHA-256 of what was written, when
every octet of it was written and it did not change meanwhile, NIL for OCTETS or a
file that did. When gpg ends before it has read all, as it may, the rest is not
written, and that is no error: NIL too. A read that fails is a FILE-SYSTEM-ERROR."
  (flet ((gave-p (octets &optional (end (length octets)))
           "True once OCTETS below END are written, NIL when gpg has ended."
           (handler-case (progn (tuatara.io:write-octets fd octets :end end :path "gpg") t)
             (tuatara.io:file-system-error (e)
               (unless (eql (tuatara.io:file-system-error-errno e) sb-posix:epipe) (error e))))))
    (if path
        (tuatara.io:call-with-file
         path
         (lambda (in name size)
           (declare (ignore size))
           (let ((stamp (tuatara.io:fd-stamp in name))
                 (source (file-source in name))
                 (buffer (make-array 65536 :element-type '(unsigned-byte 8)))
                 (given 0))
             (flet ((give (buffer)
                      "A source for SUM-SOURCE of what gpg was given."
                      (let ((n (funcall source buffer)))
                        (cond ((zerop n) 0)
                              ((gave-p buffer n) (incf given n) n)
                              ;; gpg has ended: the octets given are fewer than the file's
                              (t 0)))))
               (unwind-protect
                    (let ((sum (if sum (sum-source #'give buffer) (loop while (plusp (give buffer))))))
                      (and (= given (tuatara.io:stamp-size stamp))
                           (tuatara.io:same-state-p stamp (tuatara.io:fd-stamp in name))
                           (cons stamp (and sum (list sum)))))
                 (close-source source)
                 (fill buffer 0))))))
        (progn (gave-p octets) nil))))

(defun gpg-passphrase-pipe (passphrase)
  "A pipe holding PASSPHRASE and a line end, for gpg to read whole: its end to
read from, as a list (FD NIL) as GPG-RUN keeps its pipes. The passphrase is
written as octets on the pipe itself, and they are wiped."
  (multiple-value-bind (in out) (tuatara.io:new-pipe tuatara.runtime:+o-cloexec+)
    (let ((octets (tuatara.text:string-octets passphrase))
          (written nil))
      (unwind-protect
           (progn (tuatara.io:write-octets out octets :path "gpg")
                  (tuatara.io:write-octets out (load-time-value (tuatara.text:string-octets (string #\Newline)))
                                           :path "gpg")
                  (setf written t))
        (fill octets 0)
        (sb-posix:close out)
        (unless written (sb-posix:close in))))
    (list in nil)))

(defun gpg-secret-thread (name function)
  "A thread called NAME calling FUNCTION, nothing of a secret it handles
written to the debug log should it fail (*SECRET-AT-HAND*): its value is
FUNCTION's."
  (tuatara.runtime:make-guarded-thread (lambda () (let ((tuatara.runtime:*secret-at-hand* t)) (funcall function)))
                                       :name name))

(defun gpg-line-reader (name stream most count keep)
  "A thread called NAME reading the lines of STREAM to its end, each cut to
MOST characters, its value those of the first COUNT that KEEP, a function of
a line, gives back (NIL leaving it out), as it gives them, in order. A line not
given back as it was read is wiped: it may tell a secret. STREAM is closed at
its end."
  (gpg-secret-thread name
                     (lambda ()
                       (let ((lines '()))
                         (unwind-protect
                              (ignoring-errors-reported ("reading what gpg gives")
                                (loop for line = (tuatara.io:read-line-bounded stream most)
                                      for n from 0
                                      while line
                                      do (let ((kept (and (< n count) (funcall keep line))))
                                           (when kept (push kept lines))
                                           (unless (eq kept line) (wipe-string line)))))
                           (ignoring-errors-reported ("closing a pipe from gpg") (close stream)))
                         (nreverse lines)))))

(defun gpg-command (program environment arguments asker &key status most passphrase second)
  "The command running gpg, PROGRAM, with ARGUMENTS as GPG-RUN takes them and
ENVIRONMENT, ASKER (GPG-ASKER) asking for passphrases: its status lines to
the descriptor STATUS, no more output than MOST, its passphrase read from
the descriptor PASSPHRASE, and a second input from the descriptor SECOND,
when given."
  (list* program
         (append (gpg-staying-home-options program environment)
                 *gpg-plain-options*
                 (list "--yes" "--status-fd" (princ-to-string status) "--max-output" (princ-to-string most))
                 (and (not (eq asker :terminal)) (list "--no-tty"))
                 (and (or (eq asker :minibuffer) passphrase) (list "--pinentry-mode" "loopback"))
                 (and passphrase (list "--batch" "--passphrase-fd" (princ-to-string passphrase)))
                 (and (eq asker :minibuffer) (not passphrase) (list "--batch"))
                 (and second (list "--enable-special-filenames"))
                 (loop for argument in arguments
                       collect (case argument
                                 (:second-input (format nil "-&~d" second))
                                 (:second-descriptor (princ-to-string second))
                                 (t argument))))))

(defun call-with-gpg-pipes (passphrase second-p function)
  "Call FUNCTION with the pipes a run of gpg needs, each a list of its read and
write ends, file descriptors (FDs): one PASSPHRASE is written to (NIL
without one), one for a second input when SECOND-P (else NIL), and one for
gpg's status lines; the ends gpg is given made fit for a program
\(FD-FOR-PROGRAM). An end FUNCTION closes it sets to NIL in its list; those
left open are closed after, whatever happens."
  (let ((pipe nil) (second nil) (status nil))
    (unwind-protect
         (progn
           ;; each pipe made within, so that one failing still closes those made before it
           (setf pipe (and passphrase (gpg-passphrase-pipe passphrase))
                 second (and second-p (multiple-value-list (tuatara.io:new-pipe tuatara.runtime:+o-cloexec+)))
                 status (multiple-value-list (tuatara.io:new-pipe tuatara.runtime:+o-cloexec+)))
           ;; the ends gpg is given
           (when pipe (setf (first pipe) (fd-for-program (first pipe))))
           (when second (setf (first second) (fd-for-program (first second))))
           (setf (second status) (fd-for-program (second status)))
           (funcall function pipe second status))
      (dolist (fd (append pipe second status))
        (when fd (ignoring-errors-reported ("closing a pipe to gpg") (sb-posix:close fd)))))))

(defun gpg-feeding-thread (name process fd octets path sum close failed)
  "A thread called NAME giving gpg, running as PROCESS, OCTETS or the file at PATH
through the descriptor FD, then calling CLOSE; its value is GPG-FEED's, SUM as it
takes it. An error
is given to FAILED and ends gpg before the pipe is closed, whose end would pass
for the input's."
  (gpg-secret-thread name
                     (lambda ()
                       (unwind-protect
                            (handler-case (gpg-feed fd octets path sum)
                              (error (e)
                                (funcall failed e)
                                (ignoring-errors-reported ("ending gpg")
                                  (when (sb-ext:process-alive-p process) (sb-ext:process-kill process 9)))
                                nil))
                         (ignoring-errors-reported ("closing gpg's input") (funcall close))))))

(defun gpg-run (arguments &key input input-path passphrase cancel seconds (asker (gpg-asker))
                                second-input second-path output-fd read-whole sum-read)
  "Run gpg with ARGUMENTS, never through a shell, giving it INPUT (octets),
or the file at INPUT-PATH a block at a time, through a pipe and taking what
it writes the same way, so that nothing it reads or writes touches the disk;
PASSPHRASE, when given, through a pipe of its own, which gpg's loopback then
takes in place of any pinentry. CANCEL, a cons, stops it when its car turns
true; SECONDS, when given, is the most it may take, then it is stopped and
the run refused (a keyring locked, an agent that does not answer). ASKER
\(GPG-ASKER) says how a passphrase gpg needs is asked for: by the minibuffer
\(loopback, PASSPHRASE given), by gpg-agent in the terminal lent it (call it
within WITH-GPG-TERMINAL), or by its window.
SECOND-INPUT, more octets (a detached signature), or the file at SECOND-PATH,
reach gpg through a pipe of their own, named in ARGUMENTS by :SECOND-INPUT (made
-&N, gpg's name for a descriptor), or by :SECOND-DESCRIPTOR (N). Its status lines come through a pipe of their
own too, apart from what it says, which a file could put words in. More output
than GPG-MOST-OUTPUT stops it. Four values: the octets it wrote, its status
lines (\"ENC_TO ...\"), true when it ended well, and what it said besides. A
run that did not end by itself, or whose output was not all taken, has STOPPED,
a line gpg never writes, as its last status line, and one CANCEL stopped is said
to be stopped, whatever gpg said. With OUTPUT-FD, an open file
descriptor (FD), what it writes goes there a block at a time, never whole in
memory, and the first value is how many octets that was.
When an input cannot be read to its end, gpg is ended and that error is
signalled: what it made of the part it had is never taken for the whole.
READ-WHOLE, a function, is called with the stamp of the file at INPUT-PATH when
gpg was given all of it, unchanged meanwhile (GPG-FEED), and with SUM-READ with
the SHA-256 of what gpg was given too. An error meanwhile writes no passphrase or
text to the debug log (*SECRET-AT-HAND*). It runs with an environment of its own
\(GPG-ENVIRONMENT) and fetches nothing over the network (*GPG-STAYING-HOME-OPTIONS*).
Refused, saying why, when a gpg.conf has a line that could cost you a file (REFUSE-GPG-OPTIONS)."
  (let* ((tuatara.runtime:*secret-at-hand* t)
         (program (or (gpg-path) (tuatara.io:program-missing "gpg" :why (outside-program-install-words :gpg))))
         (environment (gpg-environment asker))
         (most (gpg-most-output (if input-path (tuatara.io:path-size input-path) (length input))))
         (process nil) (statuses '()) (said '()) (output nil) (too-much nil) (timed-out nil)
         (unread nil) (whole nil) (ending nil))
    (refuse-gpg-options program environment)
    (flet ((feeding (name fd octets path close &optional sum)
             (gpg-feeding-thread name process fd octets path sum close (lambda (e) (setf unread e)))))
      (unwind-protect
           (call-with-gpg-pipes
            passphrase (or second-input second-path)
            (lambda (pipe second status)
              (tuatara.io:call-with-program
               (gpg-command program environment arguments asker :status (second status) :most most
                                                                :passphrase (first pipe) :second (first second))
               (lambda (started)
                 (setf process started)
                 (when seconds
                   (setf ending (tuatara.runtime:call-later
                                 seconds (lambda ()
                                           (when (sb-ext:process-alive-p process)
                                             (setf timed-out t)
                                             (sb-ext:process-kill process 9)))
                                 :name "ending gpg")))
                 (sb-posix:close (shiftf (second status) nil))
                 (when pipe (sb-posix:close (shiftf (first pipe) nil)))
                 (let ((second-writer (when second
                                        ;; on a thread of its own, gpg reading it as it goes
                                        (sb-posix:close (shiftf (first second) nil))
                                        (let ((fd (shiftf (second second) nil)))
                                          (feeding "tuatara gpg second input" fd second-input second-path
                                                   (lambda () (sb-posix:close fd))))))
                       (writer (and (or input input-path)
                                    (feeding "tuatara gpg input"
                                             (sb-sys:fd-stream-fd (sb-ext:process-input process)) input input-path
                                             (lambda () (close (sb-ext:process-input process))) sum-read)))
                       (reader (gpg-line-reader "tuatara gpg status"
                                                (sb-sys:make-fd-stream (shiftf (first status) nil)
                                                                       :input t :buffering :full
                                                                       ;; user IDs come in UTF-8
                                                                       :external-format '(:utf-8 :replacement #\?))
                                                4096 10000
                                                #'gpg-status-line))
                       (listener (gpg-line-reader "tuatara gpg messages" (sb-ext:process-error process) 1024 200
                                                  #'gpg-said-line))
                       (cancelled nil))
                   ;; what was decrypted is kept only in OUTPUT, or only in the file of OUTPUT-FD
                   (setf (values output too-much cancelled)
                         (if output-fd
                             (tuatara.io:copy-descriptor (sb-sys:fd-stream-fd (sb-ext:process-output process)) output-fd
                                                         :path "gpg" :limit most :cancel cancel :wipe t)
                             (tuatara.io:read-stream-octets (sb-ext:process-output process)
                                                            :limit most :cancel cancel :wipe t)))
                   (when (or too-much cancelled) (sb-ext:process-kill process 15))
                   (unless output (setf output (make-array 0 :element-type '(unsigned-byte 8))))
                   (when second-writer (sb-thread:join-thread second-writer :default nil))
                   (setf whole (and writer (sb-thread:join-thread writer :default nil)))
                   (setf statuses (sb-thread:join-thread reader :default nil)
                         said (sb-thread:join-thread listener :default nil))
                   (tuatara.io:wait-for-program process)
                   (when too-much
                     (setf said (append said (list (format nil "it gave more than ~a, far more than this holds: stopped"
                                                           (octets-words most))))))))
               :input (if (or input input-path) :stream nil) :output :stream :error :stream :external-format :latin-1
               :preserve-fds (append (list (second status)) (and pipe (list (first pipe)))
                                     (and second (list (first second))))
               :environment environment)))
        (tuatara.runtime:cancel-call ending)))
    (when timed-out (refuse "gpg gave no answer within ~d second~:p: stopped" seconds))
    (when unread
      (when (vectorp output) (fill output 0))
      (error unread))
    (when (and whole read-whole) (apply read-whole whole))
    (let ((ended (and process (not too-much) (eq (sb-ext:process-status process) :exited)
                      (not (and cancel (car cancel))))))
      (values output (if ended statuses (append statuses (list "STOPPED")))
              (and ended (eql 0 (sb-ext:process-exit-code process)))
              (if (and cancel (car cancel))
                  "it was stopped"
                  (tuatara.runtime:secrets-hidden (format nil "~{~a~^; ~}" said)))))))

(defun gpg-look-before (expecting input path stamp)
  "What is known, before gpg runs, of a detached signature, EXPECTING being
:SIGNATURE: what OPENPGP-EXTENT tells of INPUT or the file at PATH, as it was at
STAMP. :WHOLE for any other kind, looked at once gpg has read it."
  (cond ((not (eq expecting :signature)) :whole)
        (input (openpgp-extent (tuatara.text:make-rope input) :signature))
        (t (file-openpgp-extent path :signature stamp))))

(defun gpg-look-after (statuses expecting input path stamp)
  "What is besides the message of the kind EXPECTING in INPUT or the file at
PATH, as it was at STAMP, once gpg gave STATUSES of it: OPENPGP-EXTENT's three
values. Of a file a detached signature is for, its lines are looked at when the
signature was made in text mode, whose lines gpg does not hash whole."
  (flet ((look (function)
           (if input (funcall function (tuatara.text:make-rope input)) (call-with-file-text path stamp function))))
    (cond ((not (eq expecting :signature))
           (multiple-value-bind (extent words blanks) (look (lambda (rope) (openpgp-extent rope expecting)))
             (values (or extent :unseen) words blanks)))
          ((some (lambda (line)
                   (and (uiop:string-prefix-p "VALIDSIG " line)
                        (equal "01" (tenth (tuatara.text:split-words line '(#\Space))))))
                 statuses)
           (multiple-value-bind (extent words)
               (look (lambda (rope)
                       (let ((words (unsigned-line-words rope 0 (tuatara.text:rope-octet-length rope) :text)))
                         (values (if words :more :whole) words))))
             (values (or extent :unseen) words)))
          (t :whole))))

(defun gpg-look-within (key input input-path cancel)
  "What stands within the encryption of INPUT, or of the file at INPUT-PATH,
beside its text, as OPENPGP-EXTENT tells of a message's content. gpg is run a
second time to take the encryption away alone, with KEY, the session key it
gave when it decrypted it, so that no passphrase is asked for and no card
touched again; your gpg.conf is not read for it, as nothing there is needed. KEY is
the status line that gave it (GPG-SESSION-KEY-LINE-P). What gpg gives stays in
memory, and is wiped. :UNSEEN when that cannot be told."
  (let ((size (if input (length input) (or (tuatara.io:path-size input-path) 0)))
        ;; its octets and a line end, made with no other copy of it
        (key (and key
                  (let ((octets (make-array (1+ (- (length key) (length "SESSION_KEY ")))
                                            :element-type '(unsigned-byte 8) :initial-element 10)))
                    (map-into octets #'char-code (make-array (1- (length octets)) :element-type (array-element-type key)
                                                             :displaced-to key
                                                             :displaced-index-offset (length "SESSION_KEY ")))))))
    (if (not (and key (heap-room-p (* 3 size))))
        :unseen
        (multiple-value-bind (output statuses ok)
            (unwind-protect
                 (gpg-run (list "--no-options" "--pinentry-mode" "cancel"
                                "--override-session-key-fd" :second-descriptor
                                "--output" "-" "--unwrap" "--decrypt" "-")
                          :input input :input-path input-path :second-input key :cancel cancel :asker :agent)
              (fill key 0))
          (unwind-protect
               (if (and ok (gpg-status-p statuses "DECRYPTION_OKAY") (gpg-status-p statuses "GOODMDC")
                        (not (gpg-status-p statuses "STOPPED")))
                   (values (openpgp-extent (tuatara.text:make-rope output) :content))
                   :unseen)
            (fill output 0))))))

(defun gpg-run-expecting (arguments &rest keys &key expecting input input-path second-path second-input cancel
                                      vouched &allow-other-keys)
  "Run gpg as GPG-RUN does with ARGUMENTS and KEYS. With EXPECTING, what it is
given is to be one message of that kind (:ENCRYPTED, :SIGNED, or :SIGNATURE for
detached ones, SECOND-INPUT or the file at SECOND-PATH, of INPUT) and nothing
besides. gpg passes over most of what stands around a message, or beside the
text within an encryption, without a word, and does not hash all of every line
it checks. So once it has decrypted it or told of a signature, INPUT or the
file is looked at too (OPENPGP-EXTENT), and within the encryption, by a second
run that asks for nothing (GPG-LOOK-WITHIN). The last status line is then one
gpg never writes: MORE, and words for what it is when there are some, when there
is more in it; UNSEEN when that could not be told, as of a file changed
meanwhile; COMMENT and a line of its armour that nobody signed, when gpg itself
writes such a line; BLANKS when lines of signed text end in blanks, which gpg
does not sign; SHORT when the text given back is not all of it
\(GPG-TEXT-SHORT-P); and after those STOPPED, as GPG-RUN adds it, when CANCEL
turned true during the looks. For a good signature by a key gpg trusts, lines
of the names of that key gpg holds valid come before those (VOUCHED-NAME-LINES,
VOUCHED as it takes it). gpg is not run for a detached signature whose file
holds anything else: the one status line is then NOT-DETACHED. The output is
wiped when a look ends by an error or is stopped. A session key among the status
lines is wiped, never given back."
  (let* ((signature (eq expecting :signature))
         (input-path (and (null input) input-path))
         (stamp (and expecting input-path (tuatara.io:path-stamp input-path :failure nil)))
         (second-stamp (and signature second-path (tuatara.io:path-stamp second-path :failure nil)))
         (before (gpg-look-before expecting second-input second-path second-stamp)))
    (if (eq before :more)
        (values (make-array 0 :element-type '(unsigned-byte 8)) (list "NOT-DETACHED") nil "")
        (multiple-value-bind (output statuses ok said)
            (apply #'gpg-run (if (eq expecting :encrypted) (cons "--show-session-key" arguments) arguments)
                   (alexandria:remove-from-plist keys :expecting :vouched))
          (give-terminal-back)
          (let ((key (find-if #'gpg-session-key-line-p statuses)) (looked nil))
            (unwind-protect
                 (multiple-value-bind (extent words blanks)
                     (cond ((or (null expecting)
                                (not (or (gpg-status-p statuses "DECRYPTION_OKAY") (gpg-signatures statuses))))
                            :whole)
                           ((and signature second-path
                                 (not (tuatara.io:same-state-p second-stamp
                                                               (tuatara.io:path-stamp second-path :failure nil))))
                            :unseen)
                           ((eq before :unseen) :unseen)
                           (t (gpg-look-after statuses expecting input input-path stamp)))
                   (when (and (eq expecting :encrypted) (eq extent :whole) (gpg-status-p statuses "DECRYPTION_OKAY"))
                     (setf extent (gpg-look-within key input input-path cancel)))
                   (setf looked t)
                   (values output
                           (append (remove-if #'gpg-session-key-line-p statuses)
                                   (and expecting (vouched-name-lines statuses vouched cancel))
                                   (ecase extent
                                     (:whole (and words (list (format nil "COMMENT ~a" words))))
                                     (:more (list (format nil "MORE~@[ ~a~]" words)))
                                     (:unseen (list "UNSEEN")))
                                   (and blanks (list "BLANKS"))
                                   (and (eq expecting :encrypted) (gpg-text-short-p statuses output) (list "SHORT"))
                                   (and cancel (car cancel) (not (gpg-status-p statuses "STOPPED")) (list "STOPPED")))
                           (and ok (not (and cancel (car cancel)))) said))
              (unless (or looked (not (vectorp output))) (fill output 0))
              (dolist (line statuses) (when (gpg-session-key-line-p line) (wipe-string line)))))))))

(defparameter *trusted-keys* '(:ultimate :fully)
  "How far gpg trusts the keys whose signatures count as by a trusted key, the
farthest first.")

(defparameter *gpg-listing-seconds* 10
  "The most seconds gpg may take to list the keys (GPG-KEYS): past them it is
stopped and the listing refused, rather than the editor kept waiting on a
locked keyring or an agent that does not answer.")

(defun gpg-vouched-names (fingerprint &optional cancel)
  "The names of the key whose primary key has FINGERPRINT that gpg holds valid,
by your trust, each (:ULTIMATE . NAME) or (:FULLY . NAME), in the order of the
key. Its other names are only what its owner says: one nobody has certified,
one revoked or expired, a picture. NIL when there are none, or gpg could not
list them within *GPG-LISTING-SECONDS*, or CANCEL, a cancel cell, turned true;
a second value is true when gpg did list them."
  (when (and fingerprint (cl-ppcre:scan "^(?:[0-9A-F]{40}|[0-9A-F]{64})$" fingerprint))
    (multiple-value-bind (output statuses ok)
        (ignoring-errors-reported ("listing the names of a key")
          (gpg-run (list "--no-auto-check-trustdb" "--with-colons" "--list-keys" "--" fingerprint)
                   :asker :agent :seconds *gpg-listing-seconds* :cancel cancel))
      (when (and (typep output 'vector) (listp statuses) ok (not (gpg-status-p statuses "STOPPED")))
        (let ((primary nil) (this nil) (names '()))
          ;; read as GPG-RUN reads a status line, for the two to be compared
          (dolist (line (uiop:split-string (sb-ext:octets-to-string output :external-format '(:utf-8 :replacement #\?))
                                           :separator '(#\Newline))
                        (values (nreverse names) t))
            (destructuring-bind (&optional kind (validity "") &rest more) (uiop:split-string line :separator '(#\:))
              (let ((text (nth 7 more)))
                (cond ((equal kind "pub") (setf primary :next this nil))
                      ((and (equal kind "fpr") (eq primary :next))
                       (setf primary nil this (equal text fingerprint)))
                      ((and this text (equal kind "uid"))
                       (let ((trust (cond ((uiop:string-prefix-p "u" validity) :ultimate)
                                          ((uiop:string-prefix-p "f" validity) :fully))))
                         (when trust (push (cons trust (gpg-colons-text text)) names)))))))))))))

(defun vouched-name-lines (statuses vouched &optional cancel)
  "Lines, as gpg's status lines but of a kind gpg never writes, of the names gpg
holds valid of the keys it trusts among those that made the good signatures of
STATUSES: VOUCHED, the primary key's fingerprint, ULTIMATE or FULLY, and the name
\(GPG-VOUCHED-NAMES). gpg tells the first name of a key and how far the best of its
names is trusted, and those need not be the same name. VOUCHED, a hash table
or NIL, keeps what gpg listed by fingerprint, for each key to be listed once; a
listing that failed is tried again for the next signature. CANCEL is as
GPG-VOUCHED-NAMES takes it."
  (let ((vouched (or vouched (make-hash-table :test 'equal)))
        (keys (remove-duplicates
               (loop for signature in (gpg-signatures statuses)
                     when (and (eq (getf signature :status) :good) (member (getf signature :trust) *trusted-keys*)
                               (getf signature :primary))
                       collect (getf signature :primary))
               :test #'string= :from-end t)))
    (loop for key in keys
          for names = (multiple-value-bind (known found) (gethash key vouched)
                        (if found
                            known
                            (multiple-value-bind (names listed) (gpg-vouched-names key cancel)
                              (when listed (setf (gethash key vouched) names))
                              names)))
          append (loop for (trust . name) in names collect (format nil "VOUCHED ~a ~a ~a" key trust name)))))

(defun gpg-text-short-p (statuses output)
  "True when gpg, by its STATUSES, decrypted a message, and OUTPUT, the octets it
gave or how many they were, cannot be the whole text: fewer or more than it
tells, or none though it tells of no empty text. Of a long text made as it went it
tells no length. A text signed or encrypted as text may be shorter: gpg leaves
out the carriage returns."
  (when (gpg-status-p statuses "DECRYPTION_OKAY")
    (flet ((field (name place) (nth place (tuatara.text:split-words (gpg-status-p statuses name) '(#\Space)))))
      (let ((told (parse-integer (or (field "PLAINTEXT_LENGTH" 1) "") :junk-allowed t))
            (count (if (vectorp output) (length output) output)))
        (cond ((null told) (zerop count))
              ((equal "62" (field "PLAINTEXT" 1)) (/= count told))
              (t (or (> count told) (and (zerop count) (plusp told)))))))))

(defun gpg-session-key-line-p (status)
  "True when STATUS, a line as GPG-STATUS-LINE gives it, is the one by which gpg
gives the session key of a message."
  (uiop:string-prefix-p "SESSION_KEY " status))

(defun gpg-said-line (line)
  "LINE, of what gpg says besides its status, as it is to be shown: what gpg puts
before each line of a log, the time and its process, made its name alone. NIL
for a line that tells of a session key, which opens the message it is of."
  (unless (cl-ppcre:scan "\\b[0-9]{1,3}(\\.[0-9]+)?:[0-9A-Fa-f]{32,}" line)
    (cl-ppcre:regex-replace "^(?:[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2} )?gpg\\[[0-9.]+\\]:? " line
                            "gpg: ")))

(defun gpg-status-p (statuses name)
  "True when STATUSES, gpg's status lines, have one called NAME."
  (find-if (lambda (s) (or (string= s name) (uiop:string-prefix-p (concatenate 'string name " ") s))) statuses))

(defun gpg-status-line (line)
  "The status line in LINE, a line gpg wrote where it was told to write its
status (\"[GNUPG:] GOODSIG ...\"), without that mark (\"GOODSIG ...\"); NIL
for a line without the mark at its start."
  (and (uiop:string-prefix-p "[GNUPG:] " line) (subseq line 9)))

(defun gpg-status-lines (text)
  "The status lines in TEXT, all that gpg wrote, as GPG-STATUS-LINE reads
each line; the lines without the mark are left out."
  (loop for line in (uiop:split-string text :separator '(#\Newline))
        for status = (gpg-status-line line)
        when status collect status))

(defun gpg-signatures (statuses)
  "Every signature gpg's STATUSES of a verification speak of, in the order
gpg checked them, each a plist. :STATUS is :GOOD, :BAD (the signed text was
changed, or the signature is not for it), :EXPIRED (the signature has
expired), :EXPIRED-KEY (made by a key that has), :REVOKED (made by a revoked
key), :MISSING (made by a key your keyring lacks) or :ERROR (gpg could not
check it). :KEY-ID is the ID gpg gives, :NAME the signer's name as the key
has it, :FINGERPRINT that of the key that made the signature, :PRIMARY that
of its primary key, :MADE when it was made (a universal time), :TRUST how far
the key is trusted (:ULTIMATE, :FULLY, :MARGINAL, :NEVER, or NIL for not at
all), :VOUCHED, of a good one by a key gpg trusts, a name of that key gpg holds
valid (VOUCHED-NAME-LINES): :NAME when that is one, else the first, or NIL when none
is known, and :ISSUER, for one that could not be checked, the fingerprint of the
key that made it when the signature names it. A signature gpg began on but
said nothing more of is :ERROR."
  (let ((signatures '())
        (current nil))
    (flet ((begin ()
             (when current (push current signatures))
             (setf current (list :status nil))))
      (dolist (line statuses)
        (let* ((space (position #\Space line))
               (name (subseq line 0 space))
               (rest (if space (subseq line (1+ space)) ""))
               (words (tuatara.text:split-words rest '(#\Space)))
               (status (cdr (assoc name '(("GOODSIG" . :good) ("BADSIG" . :bad) ("EXPSIG" . :expired)
                                          ("EXPKEYSIG" . :expired-key) ("REVKEYSIG" . :revoked) ("ERRSIG" . :error))
                                   :test #'string=))))
          (cond ((string= name "NEWSIG") (begin))
                (status
                 (when (or (null current) (getf current :status)) (begin))
                 (setf (getf current :key-id) (first words))
                 (if (eq status :error)
                     ;; ERRSIG's sixth field, 9, is a key not in the keyring; the seventh names the issuer
                     (setf (getf current :status) (if (equal (sixth words) "9") :missing :error)
                           (getf current :issuer) (seventh words))
                     (setf (getf current :status) status
                           (getf current :name) (let ((after (position #\Space rest)))
                                                  (and after (subseq rest (1+ after)))))))
                ((null current))
                ((string= name "VALIDSIG")
                 (let ((seconds (whole-number (third words))))
                   (setf (getf current :fingerprint) (first words)
                         (getf current :primary) (or (tenth words) (first words))
                         (getf current :made) (and seconds (+ seconds +unix-epoch+)))))
                ((uiop:string-prefix-p "TRUST_" name)
                 (setf (getf current :trust)
                       (cdr (assoc name '(("TRUST_ULTIMATE" . :ultimate) ("TRUST_FULLY" . :fully)
                                          ("TRUST_MARGINAL" . :marginal) ("TRUST_NEVER" . :never))
                                   :test #'string=)))))))
      (when current (push current signatures)))
    (loop for signature in (nreverse signatures)
          for vouched = (vouched-name signature statuses)
          collect (cond ((null (getf signature :status)) (list* :status :error (cddr signature)))
                        (vouched (append signature (list :vouched vouched)))
                        (t signature)))))

(defun vouched-name (signature statuses)
  "The name to give the signer of SIGNATURE, one of GPG-SIGNATURES, a good one by a
key gpg trusts, by the lines of STATUSES that tell the names gpg holds valid
\(VOUCHED-NAME-LINES): the name gpg gave when it is one, else the first of those
trusted as far as gpg said, or as far as any is; NIL when there is none."
  (let ((trust (member (getf signature :trust) *trusted-keys*)))
    (when (and trust (eq (getf signature :status) :good) (getf signature :primary))
      (flet ((names (trust)
               (let ((start (format nil "VOUCHED ~a ~a " (getf signature :primary) trust)))
                 (loop for line in statuses
                       when (uiop:string-prefix-p start line) collect (subseq line (length start))))))
        (let ((names (mapcan #'names trust))
              ;; a control character and a per cent sign are written as codes in what gpg says of a signature
              (told (tuatara.text:escaped-codes-decoded (or (getf signature :name) "") "%([0-9A-Fa-f]{2})" 16)))
          (if (member told names :test #'string=) (getf signature :name) (first names)))))))

(defun gpg-recipient-words (status)
  "Why gpg would not encrypt to a key, as words, from STATUS, its INV_RECP
line (a reason code and the key): with the gpg command that puts it right
where there is one."
  (destructuring-bind (&optional reason key &rest more)
      (rest (uiop:split-string status :separator '(#\Space)))
    (declare (ignore more))
    (let ((code (and reason (parse-integer reason :junk-allowed t))))
      (case code
        (1 (format nil "there is no key ~a among your keys" key))
        (4 (format nil "key ~a is revoked" key))
        (5 (format nil "key ~a has expired" key))
        (10 (format nil "gpg does not count key ~a as valid yet; gpg --check-trustdb counts its trust again, ~
and gpg --edit-key ~a trust sets it" key key))
        (t (format nil "gpg would not encrypt to key ~a (reason ~a)" key reason))))))

(defun gpg-passphrase-missing-p (statuses)
  "True when gpg's STATUSES say it wanted a passphrase and was given none."
  (or (gpg-status-p statuses "MISSING_PASSPHRASE") (gpg-status-p statuses "NO_PASSPHRASE")))

(defun gpg-key-failure-words (statuses said)
  "Why a key of yours would not decrypt, as words, from gpg's STATUSES, the
reason on its pkdecrypt_failed line, and what it SAID; NIL when gpg gives no
such line, or gives for its reason that the key is not among yours."
  (let* ((status (find-if (lambda (line) (uiop:string-prefix-p "ERROR pkdecrypt_failed " line)) statuses))
         (code (and status (parse-integer status :start (length "ERROR pkdecrypt_failed ") :junk-allowed t))))
    ;; the low 16 bits are libgpg-error's code, the rest where it came from
    (case (and code (logand code #xFFFF))
      ((nil 17) nil)
      (11 "the passphrase of your key was not right")
      ((99 198) "the passphrase of your key was not given: asking for it was cancelled")
      (62 "the passphrase of your key was not given in time")
      (t (format nil "your key for it could not be used~@[: ~a~]" (and (plusp (length said)) said))))))

(defun gpg-failure-words (statuses said)
  "Why gpg failed, as words, from its STATUSES and what it SAID."
  (cond ((gpg-status-p statuses "NOT-DETACHED")
         "there is more in the signature's own file than a signature, and nobody signed that")
        ((gpg-more-than-one-p statuses)
         "there is more in it than one message, and that would be passed over")
        ;; a wrong passphrase is told within other status lines too, not only in one of its own
        ((some (lambda (s) (search "BAD_PASSPHRASE" s)) statuses) "the passphrase was not right")
        ((gpg-status-p statuses "INV_RECP") (gpg-recipient-words (gpg-status-p statuses "INV_RECP")))
        ((gpg-passphrase-missing-p statuses) "no passphrase was given")
        ((gpg-key-failure-words statuses said))
        ((gpg-status-p statuses "NO_SECKEY") "none of the keys it is encrypted to is yours")
        ((gpg-status-p statuses "NODATA") "it holds nothing encrypted or signed")
        ((gpg-status-p statuses "SHORT") "gpg did not give back all of its text")
        ((plusp (length said)) said)
        (t "gpg failed")))

;;; Decrypting

(defun gpg-more-than-one-p (statuses)
  "True when gpg's STATUSES of a decryption tell of more than one encrypted
message with its text and the signatures within it: another message or text,
whole or only begun, octets that are none, or a signature apart from it."
  (or (and (gpg-status-p statuses "MORE") (gpg-status-p statuses "BEGIN_DECRYPTION"))
      (let ((place :before))
        (dolist (line statuses nil)
          (let ((name (subseq line 0 (position #\Space line))))
            (flet ((is (&rest names) (member name names :test #'string=)))
              (cond ((and (member place '(:text :after))
                          (or (is "ENC_TO" "NEED_PASSPHRASE_SYM" "BEGIN_DECRYPTION" "PLAINTEXT" "NODATA" "UNEXPECTED")
                              (uiop:string-prefix-p "ERROR proc_pkt.plaintext" line)))
                     (return t))
                    ((is "BEGIN_DECRYPTION") (setf place :within))
                    ((is "END_DECRYPTION") (setf place :after))
                    ;; text before any encrypted message is text of another kind of message
                    ((is "PLAINTEXT") (if (eq place :before) (return t) (setf place :text)))
                    ((is "NEWSIG") (when (eq place :after) (return t))))))))))

(defun gpg-decrypted-p (statuses ok)
  "True when gpg's STATUSES of a decryption (GPG-RUN-EXPECTING) say that one
encrypted message was decrypted, its integrity checked, and that there was
nothing before, after or beside it, nor beside its text within it, whatever a
signature within it comes to: gpg ends with an error, OK then NIL, for one by a
key you lack or one that does not hold, too, and SIGNATURE-WORDS tells of it.
An error of any other kind, and a run cut short (GPG-RUN), leaves it not
decrypted."
  (and (every (lambda (name) (gpg-status-p statuses name))
              '("BEGIN_DECRYPTION" "PLAINTEXT" "DECRYPTION_OKAY" "GOODMDC" "END_DECRYPTION"))
       (notany (lambda (name) (gpg-status-p statuses name))
               '("ERROR" "DECRYPTION_FAILED" "BADMDC" "NODATA" "UNEXPECTED" "SHORT" "STOPPED"))
       (not (gpg-more-than-one-p statuses))
       (or ok
           (some (lambda (signature) (not (eq (getf signature :status) :good))) (gpg-signatures statuses)))))

(defun decrypted-warning (statuses ok &optional beside)
  "The warning about a message gpg decrypted, few words to be said before all
else: what is wrong with the signatures within it, from its STATUSES and OK
\(SIGNATURE-TROUBLES), and BESIDE, a list of such words of the text it stood in;
NIL when there are neither."
  (let ((troubles (append (and (gpg-signatures statuses) (signature-troubles statuses ok)) beside)))
    (and troubles (format nil "Warning: ~{~a~^; ~}" troubles))))

(defun decrypted-signature-words (statuses said ok)
  "What is to be said of the signatures within a message gpg decrypted, from
its STATUSES, what it SAID and OK, as SIGNATURE-WORDS takes them: those words,
after the warning when there is one (DECRYPTED-WARNING); NIL when it holds none."
  (and (gpg-signatures statuses)
       (format nil "~@[~a. ~]~a" (decrypted-warning statuses ok) (signature-words statuses said ok))))

(defun decrypted-words (statuses said ok)
  "What is to be said of a message gpg decrypted besides that it did, from its
STATUSES, what it SAID and OK: what the signatures within it come to
\(SIGNATURE-WORDS), and that it could not be looked at for more than
the message, when so; NIL when there is nothing to say."
  (let ((unseen (and (gpg-status-p statuses "UNSEEN") "whether there is more in it than the message could not be seen"))
        (signatures (and (gpg-signatures statuses) (signature-words statuses said ok))))
    (if (and signatures unseen) (format nil "~a; ~a" signatures unseen) (or signatures unseen))))

(defun gpg-decrypt (input &key passphrase cancel (asker (gpg-asker)))
  "INPUT, an encrypted file's octets, or the path of the file (a string) fed to
gpg a block at a time, decrypted by gpg, as octets; as a second value
a plist of what is known of how: :KEYS, the IDs of the keys it is encrypted
to; :HIDDEN, true when it is encrypted to one whose ID it does not tell as
well; :SYMMETRIC, true when a passphrase opens it; :SIGNATURE, what the
signatures within it come to, in words (DECRYPTED-SIGNATURE-WORDS), or NIL;
:UNSEEN, true when it could not be looked at for more than the message;
:NEEDS-PASSPHRASE, true when it failed for want of one; :ANOTHER-PASSPHRASE,
true when it failed with one, and another may open it; :ERROR, why it failed
\(NIL when it did not). ASKER is as GPG-RUN takes it."
  (let ((tuatara.runtime:*secret-at-hand* t))
    (multiple-value-bind (output statuses ok said)
        (gpg-run-expecting (list "--decrypt" "--output" "-") :expecting :encrypted
                           :input (and (not (stringp input)) input) :input-path (and (stringp input) input)
                           :passphrase passphrase :cancel cancel :asker asker)
      (let* ((named (loop for s in statuses
                          when (uiop:string-prefix-p "ENC_TO " s)
                            collect (second (uiop:split-string s :separator '(#\Space)))))
             ;; a recipient the message hides is named by zeros alone: no key to encrypt to
             (keys (remove-if (lambda (id) (every (lambda (char) (char= char #\0)) id)) named))
             (symmetric (and (gpg-status-p statuses "NEED_PASSPHRASE_SYM") t))
             (decrypted (gpg-decrypted-p statuses ok))
             ;; no passphrase opens what holds more than one message
             (asking (not (or decrypted (gpg-more-than-one-p statuses)))))
        ;; what a failed run gave may be part of the text
        (unless decrypted (fill output 0))
        (values (and decrypted output)
                (list :keys (remove-duplicates keys :test #'string=) :hidden (/= (length keys) (length named))
                      :symmetric symmetric
                      :signature (and decrypted (decrypted-signature-words statuses said ok))
                      :unseen (and decrypted (gpg-status-p statuses "UNSEEN") t)
                      :another-passphrase (and asking (or passphrase symmetric) t)
                      :needs-passphrase (and asking (not passphrase)
                                             (or (gpg-passphrase-missing-p statuses)
                                                 (gpg-status-p statuses "NEED_PASSPHRASE_SYM")
                                                 (gpg-status-p statuses "NEED_PASSPHRASE"))
                                             t)
                      :error (and (not decrypted) (gpg-failure-words statuses said))))))))

(defun decrypt-naming-keys (input &key passphrase cancel (asker (gpg-asker)))
  "INPUT, octets or a file's path, decrypted as GPG-DECRYPT does, its plist of
how with :KEY-WORDS besides, the keys it is encrypted to as words
\(ENCRYPTION-KEY-WORDS), looked up once it is decrypted."
  (let ((tuatara.runtime:*secret-at-hand* t))
    (multiple-value-bind (text info) (gpg-decrypt input :passphrase passphrase :cancel cancel :asker asker)
      (values text (if (and text (getf info :keys))
                       (list* :key-words (encryption-key-words (getf info :keys)) info)
                       info)))))

(defun openpgp-passphrase-opens-p (octets)
  "True when a passphrase opens the OpenPGP message in OCTETS, armoured or not:
a passphrase's packet (a symmetric-key encrypted session key, as gpg
--symmetric writes) is among those before its data (OPENPGP-PACKETS)."
  (and octets (getf (openpgp-packets octets) :passphrases) t))

;;; Keeping the text from the disk

(defvar *encrypted-buffers* '()
  "The buffers holding text that was encrypted (KEEP-FROM-DISK).")

(defun encrypted-buffer-p (buffer)
  "True when BUFFER holds the decrypted text of an encrypted file."
  (and buffer (tuatara.buffer:buffer-local buffer :encrypted) t))

(tuatara.runtime:define-c-function ("prctl" %prctl) :int
  (option :int) (value :ulong) (more :ulong) (still-more :ulong) (last :ulong))

(defun set-dumpable (dumpable)
  "Allow the system to keep a core dump of the editor should it crash, or not
\(Linux's PR_SET_DUMPABLE): not while an encrypted file's text is in memory."
  (ignoring-errors-reported ("telling the system whether it may keep a core dump")
    (%prctl 4 (if dumpable 1 0) 0 0 0)))

(sb-ext:defglobal **secrets-held** 0
  "How many secrets other than buffers' text are held at once (HOLD-SECRET):
no core dump of the editor while any is. Changed under **DUMPABLE-LOCK**.")

(sb-ext:defglobal **dumpable-lock** (sb-thread:make-mutex :name "core dumps")
  "Held while whether the editor may be dumped is worked out and told the
system, so that two threads never tell it in the wrong order.")

(defun core-dumps-allowed-again ()
  "Allow core dumps of the editor again, when no encrypted file's text is open
and no secret is held (HOLD-SECRET)."
  (sb-thread:with-recursive-lock (**dumpable-lock**)
    (when (and (zerop **secrets-held**) (notany #'live-buffer-p *encrypted-buffers*))
      (set-dumpable t))))

(defun hold-secret ()
  "Say that a secret, a password asked for, is now held in memory: no core
dump of the editor until it is let go (LET-GO-OF-SECRET), from any thread."
  (sb-thread:with-recursive-lock (**dumpable-lock**)
    (incf **secrets-held**)
    (set-dumpable nil)))

(defun let-go-of-secret ()
  "Say that a secret held (HOLD-SECRET) has been wiped: core dumps are allowed
again once nothing else keeps them away."
  (sb-thread:with-recursive-lock (**dumpable-lock**)
    (decf **secrets-held**)
    (core-dumps-allowed-again)))

(defun keep-from-disk (buffer)
  "Keep BUFFER's text, which was encrypted, from the disk and from other
programs (TUATARA.IO:BUFFER-PLAINTEXT-P, which names what heeds it); no core
dump of the editor while it is open. A save writes it encrypted, or asks
first where it would write it as it is (TUATARA.IO:HOST-SAVE-TRANSFORM)."
  (setf (tuatara.io:buffer-plaintext-p buffer) t
        (tuatara.buffer:buffer-local buffer 'kept-for-save) nil)
  (sb-thread:with-recursive-lock (**dumpable-lock**)
    (pushnew buffer *encrypted-buffers*)
    (set-dumpable nil)))

(defun note-encrypted (buffer encryption)
  "Mark BUFFER as holding an encrypted file's text, ENCRYPTION a plist of
:KEYS and :SYMMETRIC, kept from the disk (KEEP-FROM-DISK)."
  (setf (tuatara.buffer:buffer-local buffer :encrypted) encryption
        (tuatara.buffer:buffer-local buffer 'encrypting-to) nil)
  (keep-from-disk buffer))

(defun chosen-encryption (buffer file)
  "What was chosen for the save of BUFFER to FILE, a native name, being made, and holds for
no other (*SAVE-ENCRYPTION*): a plist of :KEYS and :SYMMETRIC, or NIL."
  (third (find-if (lambda (save) (and (eq buffer (first save)) (equal file (second save)))) *save-encryption*)))

(defun save-encryption (buffer file)
  "What the save of BUFFER to FILE, a native name, being made is encrypted to, when it is:
what was chosen for it (CHOSEN-ENCRYPTION), else BUFFER's own."
  (or (chosen-encryption buffer file) (tuatara.buffer:buffer-local buffer :encrypted)))

(defun keep-for-save (buffer)
  "Keep BUFFER's text from the disk (KEEP-FROM-DISK), as a save encrypts it, until that has
ended (END-ENCRYPTION-TO-COME)."
  (unless (tuatara.io:buffer-plaintext-p buffer)
    (keep-from-disk buffer)
    (setf (tuatara.buffer:buffer-local buffer 'kept-for-save) t)))

(defun encryption-to-come-p (buffer)
  "True when a save that encrypts BUFFER runs or is not taken in yet, or one whose encryption
is chosen is still to be made."
  (flet ((of-buffer-p (saves) (find buffer saves :key #'first))
         (encrypts-p (job)
           (or (encrypted-buffer-p buffer) (gpg-name-p (tuatara.io:native (tuatara.io:save-job-path job))))))
    (let ((save (save-not-taken-in buffer)))
      (or (and save (encrypts-p save))
          (some #'waiting-save-encryption (saves-put-off buffer))
          (of-buffer-p *save-encryption*)
          (some (lambda (joint) (of-buffer-p (joint-save-encryption joint))) *joint-saves*)))))

(defun end-encryption-to-come (buffer)
  "When no save is left that encrypts BUFFER (ENCRYPTION-TO-COME-P), have it as it was before
one was asked for: a plain one is kept from the disk no more."
  (unless (encryption-to-come-p buffer)
    (setf (tuatara.buffer:buffer-local buffer 'encrypting-to) nil)
    (when (shiftf (tuatara.buffer:buffer-local buffer 'kept-for-save) nil)
      (allow-on-disk buffer))))

(defun note-saved-encrypted (buffer path)
  "Mark BUFFER, just saved as PATH, as encrypted when that save encrypted it (NOTE-ENCRYPTED)."
  (when (or (encrypted-buffer-p buffer) (gpg-name-p (tuatara.io:native path)))
    (note-encrypted buffer (or (tuatara.buffer:buffer-local buffer 'encrypting-to)
                               (tuatara.buffer:buffer-local buffer :encrypted)
                               (list :keys '() :symmetric nil)))))

(defun allow-on-disk (buffer)
  "Keep BUFFER's text from the disk and other programs no more
\(KEEP-FROM-DISK), nothing decrypted being left in it."
  (when (tuatara.io:buffer-plaintext-p buffer)
    (setf (tuatara.io:buffer-plaintext-p buffer) nil)
    (encrypted-killed buffer)))

(defun encrypted-killed (buffer)
  "Kill-buffer function: forget BUFFER among the encrypted ones; core dumps allowed again once none is open."
  (when (member buffer *encrypted-buffers*)
    (setf *encrypted-buffers* (remove buffer *encrypted-buffers*))
    (core-dumps-allowed-again)))

;;; Opening

(defvar *encrypted-waiting-keymap* (make-keymap :name "Encrypted file waiting for its passphrase")
  "Keys of an encrypted file's buffer waiting for its passphrase: \\`RET' asks for it.")

(defun encrypted-placeholder (buffer text)
  "Show TEXT, what is happening to it, in BUFFER, an encrypted file's buffer,
read only, in place of its text until it is decrypted (DECRYPTED-IN)."
  (setf (tuatara.buffer:buffer-local buffer :encrypted-placeholder) t)
  (tuatara.buffer:widen-buffer buffer)
  (tuatara.buffer:with-read-only-lifted (buffer :after t)
    (tuatara.buffer:buffer-replace buffer 0 (tuatara.buffer:buffer-size buffer) text))
  (setf (tuatara.buffer:buffer-undo-stack buffer) '() (tuatara.buffer:buffer-redo-stack buffer) '())
  (tuatara.buffer:buffer-mark-saved buffer))

(define-record (decrypt-job (:include tuatara.runtime:job)
                           (:constructor make-decrypt-job (buffer path passphrase))
                           (:copier nil))
  "The encrypted file at PATH being decrypted for BUFFER, a job: PASSPHRASE,
the one typed, if any; TEXT, the octets decrypted; INFO, what GPG-DECRYPT says
of how; STAMP, the file's as read."
  (path nil :documentation "The path of the encrypted file DECRYPT-JOB decrypts.")
  (passphrase nil :documentation "The passphrase typed for DECRYPT-JOB, or NIL.")
  (text nil :documentation "The octets DECRYPT-JOB decrypted.")
  (info nil :documentation "What GPG-DECRYPT says of how DECRYPT-JOB decrypted the file.")
  (stamp nil :documentation "The stamp of the file as DECRYPT-JOB read it."))

(defmethod print-object ((job decrypt-job) stream)
  "Print JOB by the name of the file it decrypts, never its passphrase or text."
  (print-unreadable-object (job stream :type t :identity t)
    (format stream "~a" (tuatara.io:native-file-name (decrypt-job-path job)))))

(tuatara.runtime:define-job-words decrypt-job
  :doing "Decrypting"
  :description (format nil "Decrypting ~a with gpg" (tuatara.io:native-file-name (decrypt-job-path job)))
  :verb "decrypt it"
  :left-words "nothing decrypted")

(defmethod tuatara.runtime:job-take-in ((job decrypt-job))
  "Show what the decryption gave (DECRYPTED-IN)."
  (decrypted-in (tuatara.runtime:job-buffer job) (decrypt-job-path job) (decrypt-job-text job) (decrypt-job-info job)
                (decrypt-job-stamp job)
                (and (not (eq (tuatara.runtime:job-status job) :done)) (tuatara.runtime:job-ending-words job))))

(defun decrypted-in (buffer path text info stamp &optional ending)
  "Show TEXT, the file at PATH decrypted (its STAMP as read), in BUFFER, in the
mode its name without .gpg calls for; or, with no TEXT, say why it could not
be decrypted (INFO's :ERROR, else ENDING), and how to give the passphrase
when it wants one, or another when that may open it. What the signatures
within it come to is said too, and a recipient the file hides, whom a save
cannot encrypt to. TEXT is wiped once in BUFFER, and at once when BUFFER is
gone."
  (let ((name (tuatara.io:native-file-name path)))
    (if (not (live-buffer-p buffer))
        (when text (fill text 0))
        (cond
          (text
           (setf (buffer-read-only-p buffer) nil
                 (tuatara.buffer:buffer-local buffer :encrypted-placeholder) nil)
           (tuatara.buffer:widen-buffer buffer)
           (tuatara.buffer:buffer-replace buffer 0 (tuatara.buffer:buffer-size buffer) text)
           (fill text 0)
           (setf (tuatara.buffer:buffer-undo-stack buffer) '() (tuatara.buffer:buffer-redo-stack buffer) '()
                 (tuatara.buffer:buffer-point buffer) 0
                 (tuatara.io:buffer-file-stamp buffer) stamp
                 (tuatara.buffer:buffer-local buffer :disk-state) nil
                 (tuatara.buffer:buffer-local buffer :disk-state-said) nil
                 (tuatara.buffer:buffer-line-ending buffer)
                 (tuatara.buffer:detect-line-ending (tuatara.buffer:buffer-text buffer))
                 (tuatara.buffer:buffer-local buffer :encrypted)
                 (list :keys (getf info :keys) :symmetric (getf info :symmetric))
                 (buffer-owned-keymap buffer 'gpg-passphrase) nil)
           (tuatara.buffer:buffer-mark-saved buffer)
           (set-major-mode buffer (tuatara.modes:mode-for-file path))
           (unless (tuatara.io:writable-p path :wait nil)
             (setf (buffer-read-only-p buffer) t))
           (let ((to (remove nil (list (and (getf info :keys) (format nil "to ~{~a~^, ~}" (getf info :key-words)))
                                       (and (getf info :symmetric) "with a passphrase"))))
                 (choose (substitute-command-keys "\\[gpg-choose-encryption-keys]")))
             (message "~a decrypted~:[; a~;~:*. ~a. A~] save ~:[asks whom to encrypt it to~*~;~:*encrypts it ~
                       ~{~a~^ and ~} (~a chooses again)~]~:[~;, not to a recipient the file hides~]~
                       ~:[~;, with no signature~]~
                       ~:[~;. Whether there is more in it than the message could not be seen~]"
                      name (getf info :signature) to choose (getf info :hidden) (getf info :signature)
                      (getf info :unseen))))
          ((getf info :needs-passphrase)
           (encrypted-placeholder buffer (format nil "~a needs its passphrase: ~a asks for it.~%" name
                                                 (substitute-command-keys "\\[gpg-decrypt-with-passphrase]")))
           (setf (buffer-owned-keymap buffer 'gpg-passphrase) *encrypted-waiting-keymap*)
           (message "~a needs its passphrase: RET asks for it" name))
          (t
           (let ((again (getf info :another-passphrase)))
             (encrypted-placeholder
              buffer (format nil "~a could not be decrypted: ~a~%~@[~a asks for its passphrase again.~%~]"
                             name (or (getf info :error) ending "gpg failed")
                             (and again (substitute-command-keys "\\[gpg-decrypt-with-passphrase]"))))
             (when again
               (setf (buffer-owned-keymap buffer 'gpg-passphrase) *encrypted-waiting-keymap*))))))))

(defun decrypt-file (path &key passphrase cancel (asker (gpg-asker)))
  "The encrypted file at PATH decrypted as DECRYPT-NAMING-KEYS does, fed to gpg
a block at a time, never read whole into memory, as three values: the
octets, the plist of how, and the file's stamp, taken before it is read, so
that a change meanwhile is seen as one. PASSPHRASE is wiped once handed to
gpg; CANCEL, a cons, stops it when its car turns true; ASKER, who asks for a
passphrase, is as GPG-RUN takes it. A file larger than
the heap has room for twice over is not decrypted, the plist's :ERROR saying
why."
  (let ((tuatara.runtime:*secret-at-hand* t))
    (unwind-protect
         (let ((stamp (tuatara.io:path-stamp path))
               (size (or (tuatara.io:path-size path) 0)))
           (if (heap-room-p (* 2 size))
               (multiple-value-bind (text info)
                   (decrypt-naming-keys path :passphrase passphrase :cancel cancel :asker asker)
                 (values text info stamp))
               (values nil (list :error (format nil "it is ~a, more than there is room for decrypted"
                                                (octets-words size)))
                       stamp)))
      (wipe-string passphrase))))

(defun start-decrypting (buffer path &optional passphrase)
  "Decrypt the file at PATH into BUFFER in the background, with PASSPHRASE when
given (wiped once handed to gpg), the terminal lent to gpg-agent's pinentry when
it asks there (START-GPG-JOB). Why it could not be, as with no gpg installed, is
said in BUFFER too."
  ;; who asks is settled here: on the job's thread another client's frame may be the current one by then
  (let ((asker (gpg-asker)) (name (tuatara.io:native-file-name path)))
    (encrypted-placeholder buffer (format nil "Decrypting ~a with gpg...~%" name))
    ;; when the terminal cannot be lent, gpg never runs
    (handling-errors-reported ("decrypting ~a" name)
        (start-gpg-job (make-decrypt-job buffer path passphrase)
                       (lambda (job)
                         (setf (values (decrypt-job-text job) (decrypt-job-info job) (decrypt-job-stamp job))
                               (decrypt-file (decrypt-job-path job) :passphrase (decrypt-job-passphrase job)
                                                                    :cancel (tuatara.runtime:job-cancel job)
                                                                    :asker asker)))
                       (format nil "decrypting ~a" name) asker "tuatara decrypt")
      (error (e)
        (wipe-string passphrase)
        (decrypted-in buffer path nil (list :error (princ-to-string e)) nil)))))

(define-command gpg-decrypt-with-passphrase ()
  "Decrypt again the encrypted file this buffer shows no text of yet, its
passphrase asked as *GPG-PASSPHRASE-FROM* says: in the minibuffer, shown as
stars, or by gpg-agent's pinentry. That is a file waiting for its
passphrase, or one that could not be decrypted (gpg-agent gave no answer in
time, a card was not in its reader). A buffer holding its text, decrypted or
new, or being decrypted, is left as it is."
  (let* ((buffer (current-buffer))
         (path (tuatara.buffer:buffer-file buffer)))
    (cond ((not (and path (encrypted-buffer-p buffer) (tuatara.buffer:buffer-local buffer :encrypted-placeholder)))
           (message "This buffer waits for no passphrase"))
          ((some (lambda (job) (and (decrypt-job-p job) (eq (tuatara.runtime:job-buffer job) buffer)))
                 tuatara.runtime:*jobs*)
           (message "~a is being decrypted" (tuatara.buffer:buffer-name buffer)))
          (t (start-decrypting buffer (tuatara.io:native path)
                               (gpg-passphrase-for (tuatara.io:native-file-name path)))))))

(defun encrypted-visit (path show)
  "Show the encrypted file at PATH (a name ending in .gpg), decrypted in the
background into a buffer of its own, with SHOW, a function of the buffer;
NIL for any other file. With the minibuffer asking for passphrases, one
encrypted with a passphrase asks for it first."
  (let ((native (file-view-path path)))
    (when (and native (gpg-name-p native))
      (file-view-show native *encrypted-buffers*
                      (lambda (b) (and (live-buffer-p b) (tuatara.buffer:buffer-file b)
                                       (tuatara.io:native (tuatara.buffer:buffer-file b))))
                      (lambda ()
                        (let ((buffer (tuatara.buffer:make-buffer
                                       (tuatara.buffer:unique-buffer-name (tuatara.io:native-file-name native)))))
                          (setf (tuatara.buffer:buffer-file buffer) native
                                (tuatara.io:buffer-file-stamp buffer) (tuatara.io:path-stamp native)
                                (tuatara.buffer:buffer-local buffer :reread)
                                (lambda (b) (start-decrypting b (tuatara.io:native (tuatara.buffer:buffer-file b)))))
                          (note-encrypted buffer (list :keys '() :symmetric nil))
                          (start-decrypting buffer native
                                            (gpg-passphrase-for (tuatara.io:native-file-name native) :path native))
                          buffer))
                      show))))

;;; Saving

(defun gpg-encrypt-arguments (encryption)
  "gpg's arguments encrypting to ENCRYPTION's :KEYS and with a passphrase when :SYMMETRIC."
  (append (and (getf encryption :symmetric) (list "--symmetric"))
          (and (getf encryption :keys)
               (cons "--encrypt" (loop for key in (getf encryption :keys) append (list "--recipient" key))))
          (list "--output" "-")))

(defmethod tuatara.io:host-save-transform ((host defaults-host) buffer path)
  "The transform of BUFFER's text as its save as PATH has it: for an encrypted
buffer, or one saved under a name ending in .gpg, its text encrypted by gpg
to the keys and passphrase it has; with none yet, the save refused (the
question how to encrypt it is asked before, by ENCRYPTION-BEFORE-SAVE). A
buffer holding text decrypted in place (\\[gpg-decrypt-region]) in a file
that is not encrypted is saved as it is, the decrypted text in clear, only
when the question asked first is answered yes; else the save is refused.
While the buffer shows only what stands in for the decrypted text (a
passphrase still needed, a decryption that failed), nothing is saved. The
transform called with NIL in place of the text lets go of the passphrase
it holds, wiped, for a save that stops before it writes. A buffer not
encrypted becomes so once its file is written (NOTE-SAVED-ENCRYPTED), its text
kept from the disk meanwhile."
  (refuse-placeholder-save buffer)
  (when (and (tuatara.io:buffer-plaintext-p buffer)
             (not (tuatara.buffer:buffer-local buffer 'kept-for-save))
             (not (encrypted-buffer-p buffer))
             (not (gpg-name-p (tuatara.io:native path)))
             (not (yes-or-no-p* (format nil "Save ~a unencrypted?" (tuatara.buffer:buffer-name buffer))
                                :details "It holds text decrypted in place.")))
    (refuse "~a is not saved: it holds text decrypted in place" (tuatara.buffer:buffer-name buffer)))
  (when (or (encrypted-buffer-p buffer) (gpg-name-p (tuatara.io:native path)))
    (let ((encryption (save-encryption buffer (tuatara.io:native path))))
      (unless (encryption-chosen-p encryption)
        (refuse "~a is not saved: nothing chosen to encrypt it to" (tuatara.buffer:buffer-name buffer)))
      (keep-for-save buffer)
      (setf (tuatara.buffer:buffer-local buffer 'encrypting-to) encryption)
      (let* ((name (tuatara.buffer:buffer-name buffer))
             (passphrase (gpg-passphrase-for name :encrypting encryption))
             ;; settled here, not on the save's thread, where another client's frame may be the current one
             (asker (gpg-asker)))
        (if (eq asker :terminal)
            ;; encrypted now, the terminal lent to the pinentry: the save writes what it gave
            (let ((output (with-gpg-terminal (format nil "encrypting ~a" name)
                                             (lambda (given-up)
                                               (encrypt-octets (tuatara.text:version-rope
                                                                (tuatara.buffer:buffer-version buffer))
                                                               encryption name :asker asker :cancel given-up)))))
              (lambda (rope) (declare (ignore rope)) output))
            (lambda (rope)
              (if rope
                  (encrypt-octets rope encryption name :passphrase passphrase :asker asker)
                  (wipe-string passphrase))))))))

(defun refuse-placeholder-save (buffer)
  "Refuse to save BUFFER while it shows what stands in for an encrypted
file's text, not the text itself (a passphrase still needed, a decryption
that failed), so that those words are never written over the file."
  (when (and (encrypted-buffer-p buffer) (tuatara.buffer:buffer-local buffer :encrypted-placeholder))
    (refuse "~a is not decrypted: nothing to save" (tuatara.buffer:buffer-name buffer))))

(defun encrypt-octets (rope encryption name &key passphrase (asker (gpg-asker)) cancel)
  "The octets of ROPE, NAME's text, encrypted by gpg as ENCRYPTION (a plist of
:KEYS and :SYMMETRIC) says, with PASSPHRASE for the minibuffer's loopback,
ASKER and CANCEL as GPG-RUN takes them; the plain octets and the passphrase are
wiped once gpg has them. Refused, saying why, when gpg gives nothing or CANCEL
stopped it."
  (let ((tuatara.runtime:*secret-at-hand* t)
        (plain (tuatara.text:rope-octets rope)))
    (multiple-value-bind (output statuses ok said)
        (unwind-protect (gpg-run (gpg-encrypt-arguments encryption) :input plain :passphrase passphrase
                                                                        :asker asker :cancel cancel)
          (fill plain 0)
          (wipe-string passphrase))
      (when (and cancel (car cancel))
        (refuse "~a is not encrypted: asking for its passphrase was given up" name))
      (unless (gpg-encrypted-p output statuses ok)
        (refuse "gpg could not encrypt ~a: ~a" name (gpg-failure-words statuses said)))
      output)))

(defun gpg-encrypted-p (output statuses ok)
  "True when gpg, having ended well (OK), gave encrypted OUTPUT: some octets,
and the status line that says it finished encrypting (END_ENCRYPTION) among
STATUSES."
  (and ok output (plusp (length output)) (gpg-status-p statuses "END_ENCRYPTION")))

;;; Choosing keys

(defun gpg-colons-text (field)
  "FIELD, a user ID as gpg's --with-colons listing writes it, with the codes it
writes in it made the characters they stand for: \\xNN (\\x3a for a colon,
\\x5c for a backslash, others for control characters), \\n, \\r, \\f, \\v, \\b
and \\0."
  (cl-ppcre:regex-replace-all "\\\\(?:x([0-9A-Fa-f]{2})|([nrfvb0]))" field
                              (lambda (match code letter)
                                (declare (ignore match))
                                (string (code-char (if code
                                                       (parse-integer code :radix 16)
                                                       (aref #(10 13 12 11 8 0) (position (char letter 0) "nrfvb0"))))))
                              :simple-calls t))

(defun gpg-key-listing (option cancel)
  "The lines gpg lists keys in with OPTION, each a list of its fields. Refused, saying
why, when gpg gives no answer within *GPG-LISTING-SECONDS*, or fails and lists
nothing (a listing given with warnings is kept); stopped when CANCEL, a cons, has a
true car."
  (multiple-value-bind (output statuses ok said)
      (gpg-run (list option "--with-colons") :asker :agent :seconds *gpg-listing-seconds* :cancel cancel)
    (when (and (not ok) (zerop (length output)) (not (and cancel (car cancel))))
      (refuse "gpg could not list the keys: ~a" (gpg-failure-words statuses said)))
    (mapcar (lambda (line) (uiop:split-string line :separator '(#\:)))
            (uiop:split-string (tuatara.text:lenient-string output) :separator '(#\Newline)))))

(defun gpg-keys (&key all cancel)
  "The keys gpg has that can encrypt, each a plist of :ID, :NAME (its control
characters written as the editor shows them, ESCAPE-CONTROLS), :VALIDITY
\(words), :EXPIRES (a universal time or NIL), :SECRET (true for one of yours)
and :SUBKEYS (the IDs of its subkeys, which a file names it by), :FINGERPRINT
and :CAPABILITIES (gpg's letters: e encrypts, s signs, c certifies); with ALL,
the keys that cannot encrypt too. CANCEL and what is refused are as for
GPG-KEY-LISTING."
  (let ((secret (loop for f in (gpg-key-listing "--list-secret-keys" cancel)
                      when (string= (first f) "sec") collect (fifth f)))
        (keys '()) (current nil))
    (dolist (f (gpg-key-listing "--list-keys" cancel))
      (cond ((string= (first f) "pub")
             (setf current (and (>= (length f) 12) (or all (find #\E (nth 11 f)))
                                (list :id (fifth f)
                                      :name nil
                                      :capabilities (remove-duplicates (string-downcase (nth 11 f)))
                                      :validity (case (char (concatenate 'string (second f) "-") 0)
                                                  (#\u "ultimate") (#\f "full") (#\m "marginal") (#\n "never")
                                                  (#\e "expired") (#\r "revoked") (t "unknown"))
                                      :expires (let ((n (parse-integer (seventh f) :junk-allowed t)))
                                                 (and n (+ n +unix-epoch+)))
                                      :secret (and (member (fifth f) secret :test #'string=) t))))
             (when current (push current keys)))
            ((and current (string= (first f) "fpr") (null (getf current :fingerprint)))
             (setf (getf current :fingerprint) (tenth f))
             (setf (first keys) current))
            ((and current (string= (first f) "sub"))
             (push (fifth f) (getf current :subkeys))
             (setf (first keys) current))
            ((and current (string= (first f) "uid") (null (getf current :name)))
             ;; a name from a key given from outside: its control characters never reach a message
             (setf (getf current :name) (escape-controls (gpg-colons-text (tenth f))))
             (setf (first keys) current))))
    (nreverse keys)))

;;; The key that signs

(defun gpg-signing-keys (cancel)
  "The keys of yours that can sign now, each a plist of :FINGERPRINT; :CAN, true when
the primary key itself signs; :SUBKEYS, the fingerprints of the subkeys that can
sign, and :NAMES, its user IDs that hold, as they are written in it. CANCEL as for
GPG-KEY-LISTING."
  (let ((keys '()) (part nil))
    (flet ((holds-p (f) (not (find (char (concatenate 'string (second f) "-") 0) "deri"))))
      (dolist (f (gpg-key-listing "--list-secret-keys" cancel))
        (let ((kind (first f)))
          (cond ((string= kind "sec")
                 ;; S: the key can sign, itself or by a subkey; s: this part of it can; D: it is disabled
                 (setf part (and (holds-p f) (find #\S (nth 11 f)) (not (find #\D (nth 11 f)))
                                 (if (find #\s (nth 11 f)) :primary-can :primary)))
                 (when part (push (list :fingerprint nil :can (eq part :primary-can) :subkeys '() :names '()) keys)))
                ((string= kind "ssb")
                 (setf part (and part (if (and (holds-p f) (find #\s (nth 11 f))) :subkey :none))))
                ((null part))
                ((string= kind "uid")
                 (when (holds-p f) (push (gpg-colons-text (tenth f)) (getf (first keys) :names))))
                ((string/= kind "fpr"))
                ((eq part :subkey) (push (tenth f) (getf (first keys) :subkeys)))
                ((member part '(:primary :primary-can)) (setf (getf (first keys) :fingerprint) (tenth f)))))))
    (nreverse keys)))

(defun user-id-names (user-id)
  "What the key with USER-ID, \"Name (Comment) <address>\", may be asked for by: all of
it, its address and its name."
  (let* ((open (position #\< user-id :from-end t)) (close (position #\> user-id :from-end t))
         (comment (position #\( user-id)))
    (remove "" (list* user-id
                      (string-trim " " (subseq user-id 0 (or comment open)))
                      (and open close (< open close) (list (subseq user-id (1+ open) close))))
            :test #'string=)))

(defun settle-signing-key (key cancel)
  "The one key of yours that KEY names, as two values: what gpg is given, a
fingerprint, ending in ! for that part of the key alone; and the fingerprints a
signature by it may have. KEY is a fingerprint or ID, of a key or of a signing
subkey, which then signs itself, or a user ID: all of it, its address or its name,
the case of letters aside, never a part of one. Refused, with the names, when no key
that can sign now fits, or more than one. CANCEL as for GPG-KEY-LISTING."
  (let* ((asked (string-trim " " key)) (only (uiop:string-suffix-p asked "!"))
         (digits (remove #\Space (string-right-trim "!" (if (uiop:string-prefix-p "0x" asked) (subseq asked 2) asked))))
         (id (and (member (length digits) '(8 16 40 64)) (every (lambda (char) (digit-char-p char 16)) digits)
                  (string-upcase digits)))
         (keys (gpg-signing-keys cancel)) (fits '()))
    (flet ((called (key) (format nil "~a (~a)" (escape-controls (or (first (last (getf key :names))) "no name"))
                                 (getf key :fingerprint))))
      (dolist (key keys)
        (let ((primary (getf key :fingerprint)) (subkeys (getf key :subkeys)))
          (cond ((and id (uiop:string-suffix-p primary id))
                 (if only
                     (when (getf key :can) (push (list key (concatenate 'string primary "!") (list primary)) fits))
                     (push (list key primary (cons primary subkeys)) fits)))
                (id (dolist (subkey subkeys)
                      (when (uiop:string-suffix-p subkey id)
                        (push (list key (concatenate 'string subkey "!") (list subkey)) fits))))
                ((some (lambda (name) (member asked (user-id-names name) :test #'string-equal)) (getf key :names))
                 (push (list key primary (cons primary subkeys)) fits)))))
      (cond ((null fits)
             (refuse "no key of yours that can sign now is called ~a~@[: there ~{~a~^, ~}~]" (escape-controls asked)
                     (and keys (cons (if (rest keys) "are" "is") (mapcar #'called keys)))))
            ((rest fits)
             (refuse "~a fits more than one key of yours: ~{~a~^, ~}. Give the fingerprint of the one to sign with"
                     (escape-controls asked) (mapcar (lambda (fit) (called (first fit))) (reverse fits))))
            (t (values (second (first fits)) (third (first fits))))))))

(defun key-owners (ids)
  "IDS, keys' or subkeys' IDs a file is encrypted to, each with its owner's
name as your keyring has it, as (ID . NAME); those you do not have left out."
  (let ((keys (ignoring-errors-reported ("listing your keys") (gpg-keys))))
    (loop for id in ids
          for key = (find-if (lambda (k) (member id (cons (getf k :id) (getf k :subkeys)) :test #'string-equal)) keys)
          when (and key (getf key :name)) collect (cons id (getf key :name)))))

(defun encryption-key-words (ids)
  "IDS, keys' or subkeys' IDs a file is encrypted to, as words: each its
owner's name as your keyring has it, else the ID (a key you do not have)."
  (let ((owners (key-owners ids)))
    (mapcar (lambda (id) (let ((owner (cdr (assoc id owners :test #'string-equal))))
                           (or owner (format nil "~a (a key you do not have)" id))))
            ids)))

(defun encryption-choice (entry)
  "ENTRY, :PASSPHRASE or one of GPG-KEYS, as the encryption question offers
it: a passphrase, or the key's owner and ID (a comma in a name left out, the
choices being separated by commas), with what more to say of it, as a
cons."
  (if (eq entry :passphrase)
      (cons "a passphrase" "asked for as it is saved (symmetric)")
      (cons (format nil
                    "~@[~a ~]~a"
                    (and (getf entry :name) (substitute #\Space #\, (getf entry :name)))
                    (getf entry :id))
            (format nil "~a~@[, expires ~a~]~:[~;, yours~]" (getf entry :validity)
                    (let ((e (getf entry :expires))) (and e (format-time "%F" e))) (getf entry :secret)))))

(defun read-encryption (what keys &optional encryption details)
  "Ask in the minibuffer how WHAT (words, a file's name) is encrypted, to KEYS
\(GPG-KEYS), with a passphrase, or both, several at once with commas between
them (READ-SEVERAL), those of ENCRYPTION (a plist of :KEYS and :SYMMETRIC)
there already. Returns the encryption chosen, a plist as ENCRYPTION is with
:KEY-WORDS (each key's owner, else its ID) and :YOURS (true when you can open
it again: a passphrase, or a key of yours) besides, or NIL when nothing is
chosen. DETAILS, when given, are shown beside the question."
  (let* ((entries (cons :passphrase keys))
         (choices (mapcar (lambda (entry) (cons (car (encryption-choice entry)) entry)) entries))
         (initial (loop for entry in entries
                        when (if (eq entry :passphrase)
                                 (getf encryption :symmetric)
                                 (some (lambda (id) (member id (getf encryption :keys) :test #'string-equal))
                                       (cons (getf entry :id) (getf entry :subkeys))))
                          collect (car (encryption-choice entry))))
         (chosen (loop for text in (read-several
                                    (format nil "Encrypt ~a to: " what)
                                    (lambda () (mapcar #'encryption-choice entries))
                                    :initial (format nil "~{~a, ~}" initial)
                                    :none "nothing: no encryption" :more "these, no more" :require-match t
                                    :details (details-lines details (and details "")
                                                            "Keys, a passphrase, or both; commas between."))
                       for entry = (cdr (assoc text choices :test #'string=))
                       when entry collect entry)))
    (and chosen
         (let ((keys (remove :passphrase chosen)))
           (list :keys (mapcar (lambda (key) (getf key :id)) keys)
                 :symmetric (and (member :passphrase chosen) t)
                 :key-words (mapcar (lambda (key) (or (getf key :name) (getf key :id))) keys)
                 :yours (or (and (member :passphrase chosen) t) (some (lambda (key) (getf key :secret)) keys)))))))

(defun encryption-yours-p (encryption)
  "True when ENCRYPTION, as READ-ENCRYPTION chose it, can be opened by you
again: with a passphrase, or to one of your own keys (its :YOURS)."
  (or (getf encryption :symmetric) (getf encryption :yours)))

(defun read-buffer-encryption (buffer keys encryption)
  "Ask how BUFFER's text is encrypted (READ-ENCRYPTION, KEYS and ENCRYPTION as
it takes them), and whether to go on when you could not open it again: NIL
then, unless you say so."
  (let* ((name (tuatara.buffer:buffer-name buffer))
         (chosen (read-encryption name keys encryption)))
    (and chosen
         (or (encryption-yours-p chosen)
             (yes-or-no-p* "Encrypt to keys that are not yours?"
                           :details (list* (format nil "None of these keys is yours: once ~a is closed you could ~
                                                        not open it again."
                                                   name)
                                           "" (getf chosen :key-words))))
         chosen)))

(defun choosing-encryption-p (buffer)
  "True while how BUFFER is encrypted is being asked (CHOOSE-ENCRYPTION): its
keys listed, or the question waiting to be asked."
  (let ((job (tuatara.buffer:buffer-local buffer 'encryption-asking)))
    (and job (or (tuatara.runtime:job-running-p job) (eq (tuatara.runtime:job-status job) :done)))))

(defun choose-encryption (what encryption then &key (none "Nothing chosen: nothing done") buffer details)
  "Ask how WHAT is encrypted (READ-ENCRYPTION), those of ENCRYPTION offered,
once gpg has listed the keys in the background, and call THEN with the
encryption chosen, \\`C-g' in what that asks said to leave WHAT not encrypted;
with nothing chosen, as when \\`C-g' ends the question, say NONE. For
BUFFER, whose text it is, when given, keys none of which is yours are asked
about again (READ-BUFFER-ENCRYPTION), and it is asked once at a time
\(CHOOSING-ENCRYPTION-P), said so when asked again meanwhile, and nothing is
asked or done once BUFFER is killed. The saves of BUFFER put off until then
\(PUT-OFF-SAVE) are made after THEN. Those that wait for keys are given up, which
is said, with nothing chosen, or when the keys cannot be listed. DETAILS, when
given, are shown beside the question."
  (if (and buffer (choosing-encryption-p buffer))
      (message "Already asking how to encrypt ~a" what)
      (let ((job (gpg-in-background "listing keys" (lambda (cancel) (gpg-keys :cancel cancel))
                                    (lambda (keys)
                                      (when buffer
                                        (setf (tuatara.buffer:buffer-local buffer 'encryption-asking) nil))
                                      (if (or (null buffer) (live-buffer-p buffer))
                                          (let ((chosen nil))
                                            (unwind-protect
                                                 ;; C-g chooses nothing: what that leaves unsaved is said, not Quit
                                                 (setf chosen (handler-case
                                                                  (if buffer
                                                                      (read-buffer-encryption buffer keys encryption)
                                                                      (read-encryption what keys encryption details))
                                                                (quit () nil)))
                                              (unless (or chosen
                                                          (and buffer
                                                               (give-up-saves-without-keys
                                                                buffer "nothing chosen to encrypt ~:[it~;them~] to")))
                                                (message "~a" none)))
                                            (when chosen
                                              (unwind-protect
                                                   (undone-said ("Not encrypted: ~a" what) (funcall then chosen))
                                                (when buffer (make-waiting-saves buffer)))))
                                          ;; they are said to be given up, when killing it did not
                                          (make-waiting-saves buffer)))
                                    :after (lambda (done)
                                             (when (and buffer (not done))
                                               (give-up-saves-without-keys
                                                buffer "the keys to encrypt ~:[it~;them~] to were not listed~@[ (~a)~]"
                                                (let ((job (shiftf
                                                            (tuatara.buffer:buffer-local buffer 'encryption-asking)
                                                            nil)))
                                                  (and job (tuatara.runtime:job-ending-words job))))))
                                    :asker :agent :quiet t :buffer (or buffer (current-buffer)))))
        (when (and buffer (tuatara.runtime:job-p job))
          (setf (tuatara.buffer:buffer-local buffer 'encryption-asking) job)))))

(defun encryption-chosen-p (encryption)
  "True when ENCRYPTION, a plist of :KEYS and :SYMMETRIC, names keys or a passphrase."
  (or (getf encryption :keys) (getf encryption :symmetric)))

(defun encryption-lacking-p (buffer file chosen)
  "True when a save of BUFFER to FILE, a native name or NIL for none, encrypts it (an
encrypted buffer, or a name ending in .gpg) and there is nothing to encrypt it to: neither
CHOSEN, what was chosen for that save, nor BUFFER's own."
  (and (or (encrypted-buffer-p buffer) (and file (gpg-name-p file)))
       (not (encryption-chosen-p (or chosen (tuatara.buffer:buffer-local buffer :encrypted))))))

(defun saves-lacking-encryption (buffer)
  "Those saves of BUFFER put off, each a WAITING-SAVE, with nothing to encrypt them to
\(ENCRYPTION-LACKING-P)."
  (remove-if-not (lambda (save)
                   (encryption-lacking-p buffer (waiting-save-file save) (waiting-save-encryption save)))
                 (saves-put-off buffer)))

(defun give-up-saves-without-keys (buffer why &rest arguments)
  "Give up the saves of BUFFER put off with nothing to encrypt them to (SAVES-LACKING-ENCRYPTION),
not one that waits for something else, and say so with the words of WHY, a format control
given whether they are several and then ARGUMENTS. Returns their files, in words."
  (let ((lacking (saves-lacking-encryption buffer)))
    (give-up-waiting-saves buffer :which (lambda (save) (member save lacking))
                                  :reason (lambda (several) (apply #'format nil why several arguments)))))

(defun encryption-before-save (buffer)
  "Before BUFFER is saved encrypted with nothing chosen yet to encrypt it to
\(ENCRYPTION-LACKING-P): ask how, once the keys are listed, and return :LATER, the
save made again once chosen. One asked for while that is asked already, for a save
or not, waits for the same answer, which holds for the saves that waited for it and
no other. From then on BUFFER's text is kept from the disk (KEEP-FROM-DISK). A buffer
not encrypted yet becomes so once its .gpg file is written: a save of its plain file
asked for before that is still plain, and one that fails leaves it plain."
  (refuse-placeholder-save buffer)
  (let* ((target (save-target buffer *save-path*))
         (file (and target (tuatara.io:native target))))
    (when (encryption-lacking-p buffer file (chosen-encryption buffer file))
      ;; before the keys are asked for: that they cannot be may be known at once
      (put-off-save buffer)
      ;; none lacking: it is one with a save to the same file that waits, its keys chosen
      (when (saves-lacking-encryption buffer)
        (choose-encryption (tuatara.buffer:buffer-name buffer) '()
                           (lambda (encryption)
                             (dolist (save (saves-lacking-encryption buffer))
                               (setf (waiting-save-encryption save) encryption)
                               (keep-for-save buffer)))
                           :buffer buffer))
      :later)))

(define-command gpg-choose-encryption-keys ()
  "Choose again whom the encrypted file shown is encrypted to, or a
passphrase, in the minibuffer. The buffer then counts as changed, though its
text is not, until a save encrypts the file so."
  (let ((buffer (current-buffer)))
    (when (tuatara.buffer:buffer-local buffer :encrypted-placeholder)
      (refuse "~a is not decrypted: there is no text of it here to encrypt" (tuatara.buffer:buffer-name buffer)))
    (if (encrypted-buffer-p buffer)
        (choose-encryption (tuatara.buffer:buffer-name buffer) (tuatara.buffer:buffer-local buffer :encrypted)
                           (lambda (encryption)
                             (note-encrypted buffer encryption)
                             ;; no content has this number: the file is encrypted as it was until saved
                             (tuatara.buffer:buffer-mark-saved buffer -1)
                             (message "~a is still encrypted as it was: ~a saves it encrypted so"
                                      (tuatara.buffer:buffer-name buffer)
                                      (substitute-command-keys "\\[save-buffer]")))
                           :buffer buffer)
        (message "~a is no encrypted file" (tuatara.buffer:buffer-name buffer)))))

;;; The rest of the editor

(define-command gpg-copy-to-clipboard ()
  "Put the text copied last on the system clipboard, even text of an encrypted
file, which is otherwise kept within Tuatara: other programs (clipboard
managers among them) can then read it, and keep it. A failure while text of
an encrypted file is handed over says nothing of the text in the debug log."
  (let* ((kill (first (editor-kill-ring *editor*)))
         (tuatara.runtime:*secret-at-hand* (or tuatara.runtime:*secret-at-hand*
                                               (and kill (gethash kill *plaintext-kills*) t))))
    (if (and (stringp kill) (tuatara.frontend:frontend-set-clipboard (editor-frontend *editor*) kill))
        (progn (setf *clipboard-sent* kill) (message "On the system clipboard"))
        (message "Nothing to put on the system clipboard"))))

(defun encrypted-self-check-words ()
  "What decrypts .gpg files here, as M-x self-check says it."
  (let ((program (gpg-path)))
    (if program
        (format nil "Encrypted files (.gpg) by ~a, passphrases asked by ~a" program
                (ecase (gpg-asker)
                  (:agent "gpg-agent's pinentry, in its window")
                  (:terminal "gpg-agent's pinentry, in the terminal lent it")
                  (:minibuffer "the minibuffer (gpg's loopback: the passphrase passes through the editor)")))
        (format nil "Encrypted files (.gpg) by none: ~a" (outside-program-install-words :gpg)))))

(set-self-check-words :encrypted 'encrypted-self-check-words)

(defun encrypted-new-file (buffer)
  "Find-file function: a new file whose name ends in .gpg is encrypted from the
start, its text kept from the disk before its first save encrypts it."
  (let ((file (tuatara.buffer:buffer-file buffer)))
    (when (and file (gpg-name-p (tuatara.io:native file))
               (null (tuatara.io:path-stamp (tuatara.io:native file))))
      (note-encrypted buffer (list :keys '() :symmetric nil)))))

(defun install-encrypted ()
  "Have files ending in .gpg opened decrypted and saved encrypted, their text kept from the disk."
  (pushnew 'encrypted-visit *file-views*)
  (pushnew 'encrypted-killed tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'encrypted-new-file tuatara.buffer:*find-file-functions*)
  (pushnew 'encryption-before-save *before-save-functions*)
  (define-key *encrypted-waiting-keymap* "RET" 'gpg-decrypt-with-passphrase))
