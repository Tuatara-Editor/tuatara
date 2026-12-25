;;;; src/io/directories.lisp --- Where Tuatara keeps its cache and state, the XDG homes, and the session's log.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The cache and state directories are settings; one named but not there
;;;; is replaced by a directory in memory and said so. The XDG homes, the
;;;; download directory and your font directories are found here, and
;;;; stderr.log is kept in memory until the init file is read, then in the
;;;; cache directory.

(in-package #:tuatara.io)

(define-setting *cache-directory* nil
  "The directory Tuatara keeps its cache in.
The cache holds files made again when they are gone: compiled packages,
previews and pages drawn, copies of files opened outside, the debug log and
stderr.log. A directory on an encrypted drive keeps what files you open leave
there on it: make it yourself, for you alone (mkdir -m 700). While it is not
there, its drive not mounted or not answering, those files are kept in memory,
gone once you log out, and this is said.
- nil: ~/.cache/tuatara/ ($XDG_CACHE_HOME/tuatara/), the standard place.
- a directory's name: that directory."
  :values (or (member nil) directory))

(define-setting *state-directory* nil
  "The directory Tuatara keeps what it remembers between sessions in.
That is the files visited lately, places in them, the session and auto-saved
text. As *CACHE-DIRECTORY*, make it yourself; while it is not there those files
too are kept in memory, gone once you log out.
- nil: ~/.local/state/tuatara/ ($XDG_STATE_HOME/tuatara/), the standard
  place.
- a directory's name: that directory."
  :values (or (member nil) directory))

(defvar *directories-in-memory* '()
  "The settings naming a directory that was not there when it was wanted
\(CHOSEN-DIRECTORY), each as (SETTING NAME IN-MEMORY VALUE): the directory's
NAME, the directory in memory used in its place, and the setting's VALUE then.
One whose setting has been changed since counts no more.")

(defun directory-in-memory-p (setting)
  "True while the directory the setting SETTING (a symbol) names is kept in memory
for want of its drive (CHOSEN-DIRECTORY): the setting has not been changed
since."
  (let ((entry (assoc setting *directories-in-memory*)))
    (and entry (eq (fourth entry) (symbol-value setting)))))

(defun memory-directory (setting)
  "The directory in memory the files of the directory the setting SETTING (a
symbol) names are kept in while its drive is not there (CHOSEN-DIRECTORY):
cache/, state/ or packages/ in $XDG_RUNTIME_DIR/tuatara/, a native name; it
goes once you have logged out. NIL when the system names no such place. Nothing is made or
looked at."
  (let ((memory (own-directory "XDG_RUNTIME_DIR"))
        (kind (first (uiop:split-string (string-trim "*" (symbol-name setting)) :separator "-"))))
    (and memory (native (merge-pathnames (format nil "tuatara/~(~a~)/" kind) memory)))))

(defun xdg-home (variable directory &optional home)
  "The directory the environment variable VARIABLE names (XDG_DATA_HOME and
the others of the XDG base directories), or else DIRECTORY (.local/share/) in
HOME, your home directory unless given; a pathname ending in /."
  (or (own-directory variable)
      (merge-pathnames directory (if home
                                     (directory-pathname home)
                                     (user-homedir-pathname)))))

(defun data-home (&optional home)
  "Where your data lives: $XDG_DATA_HOME, or .local/share/ in HOME, your home
directory unless given."
  (xdg-home "XDG_DATA_HOME" ".local/share/" home))

(defun config-home (&optional home)
  "Where your settings live: $XDG_CONFIG_HOME, or .config/ in HOME, your home
directory unless given."
  (xdg-home "XDG_CONFIG_HOME" ".config/" home))

(defun cache-home (&optional home)
  "Where files made again when they are gone live: $XDG_CACHE_HOME, or .cache/
in HOME, your home directory unless given."
  (xdg-home "XDG_CACHE_HOME" ".cache/" home))

(defun former-directories ()
  "The directories versions 0.90.40 to 0.90.74 wrote in instead of those they
were told, that are there still, each as (OLD . NEW), native names: OLD the one
written in, NEW the one it stands for, used now. They did where
$XDG_CONFIG_HOME, $XDG_STATE_HOME or $XDG_DATA_HOME ends in a name holding [, *,
? or \\, with no slash after it: the name was written with a backslash before
each. In the data home the trash is looked for too. Looks at the disk only for
such a name."
  (loop for (variable . names) in '(("XDG_CONFIG_HOME" "tuatara/") ("XDG_STATE_HOME" "tuatara/")
                                    ("XDG_DATA_HOME" "tuatara/" "Trash/"))
        for value = (own-variable variable)
        for home = (and value (own-directory variable))
        for former = (and home (find-if (lambda (c) (find c "[*?\\")) value)
                          (native (uiop:ensure-directory-pathname (uiop:parse-native-namestring value))))
        when (and former (string/= former (native home)))
          append (loop for name in names
                       for old = (concatenate 'string former name)
                       when (eq :directory (path-kind old))
                         collect (cons old (concatenate 'string (native home) name)))))

(defvar *download-directory-seen* nil
  "The download directory as last read (DOWNLOAD-DIRECTORY): (KEY . DIRECTORY),
KEY what it was read from, so that it is read again only when that changes.")

(defun user-dirs-download-line (file)
  "The value the last XDG_DOWNLOAD_DIR line of FILE, a user-dirs.dirs, gives, as
the shell that reads it would take it: quotes taken away, spaces before the
name allowed; NIL when it has none or cannot be read."
  (tuatara.runtime:ignoring-errors-reported ("reading ~a" file)
    (with-open-file (in file :external-format :utf-8 :if-does-not-exist nil)
      (and in (let ((value nil))
                (loop for line = (read-line in nil)
                      while line
                      do (let ((line (string-left-trim '(#\Space #\Tab) line)))
                           (when (uiop:string-prefix-p "XDG_DOWNLOAD_DIR=" line)
                             (setf value (string-trim "\"" (string-trim '(#\Space #\Tab #\Return)
                                                                        (subseq line (length "XDG_DOWNLOAD_DIR="))))))))
                value)))))

(defun download-directory ()
  "Where files downloaded go, as the XDG user directories name it: the last
XDG_DOWNLOAD_DIR line of user-dirs.dirs in the configuration home
\(CONFIG-HOME), $HOME or ${HOME} at its start standing for your home
directory, else the environment variable XDG_DOWNLOAD_DIR, else Downloads in
your home directory; a native name ending in /. A line naming the home
directory itself, which is how xdg-user-dirs turns the directory off, counts
as none. The file is read again only when it, the variable or the home
directory changes."
  (let* ((home (string-right-trim "/" (sb-ext:native-namestring (user-homedir-pathname))))
         (file (merge-pathnames "user-dirs.dirs" (config-home)))
         (stamp (path-stamp (native file) :failure nil))
         (variable (own-variable "XDG_DOWNLOAD_DIR"))
         (key (list home variable (native file)
                    (and stamp (list (stamp-dev stamp) (stamp-ino stamp) (stamp-size stamp) (stamp-mtime stamp)
                                     (stamp-ctime stamp))))))
    (if (equal key (car *download-directory-seen*))
        (cdr *download-directory-seen*)
        (flet ((absolute (name)
                 (and name (plusp (length name)) (char= #\/ (char name 0))
                      (string/= (string-right-trim "/" name) home)
                      (slash-ended name))))
          (let ((directory (or (let ((value (and stamp (user-dirs-download-line file))))
                                 (and value
                                      (absolute (cond ((uiop:string-prefix-p "${HOME}" value)
                                                       (concatenate 'string home (subseq value (length "${HOME}"))))
                                                      ((uiop:string-prefix-p "$HOME" value)
                                                       (concatenate 'string home (subseq value (length "$HOME"))))
                                                      (t value)))))
                               (absolute variable)
                               (concatenate 'string home "/Downloads/"))))
            (setf *download-directory-seen* (cons key directory))
            directory)))))

(defun known-download-directory ()
  "The download directory as DOWNLOAD-DIRECTORY last read it, nothing read
again; NIL before it was first asked for. The same string while it stays the
same, for a cheap EQ."
  (cdr *download-directory-seen*))

(defun user-font-directories (&optional (home (home-directory)))
  "Your own font directories, native names without a / at the end: fonts in the
data home ($XDG_DATA_HOME, or .local/share in HOME), then .fonts in HOME;
HOME is your home directory unless given."
  (list (path-join (native (data-home home)) "fonts")
        (path-join (native home) ".fonts")))

(defun plain-directory-name (directory)
  "DIRECTORY as DIRECTORY-NAME gives it, with any . and .. and doubled / in it
taken out as the system follows them (REAL-PATH-SO-FAR); one written without
them is left as it is, a link in it too."
  (let ((name (directory-name directory)))
    (if (string= name (slash-ended (clean-path name)))
        name
        (slash-ended (real-path-so-far name)))))

(defvar *directories-asked* (make-hash-table :test 'equal :synchronized t)
  "The directories settings name whose drive did not answer in time, each with
the thread still asking it, or that did (DIRECTORY-ANSWER).")

(defparameter *directory-answer-seconds* 5
  "The most seconds the editor's thread waits, the first time, for the drive of a
directory a setting names (CHOSEN-DIRECTORY).")

(defun directory-answer (chosen)
  "The name of CHOSEN, a directory a setting names, as the system finds it
\(PLAIN-DIRECTORY-NAME), when a directory is there; else NIL. On a thread that
never waits long (TUATARA.RUNTIME:HOST-WAITS-BRIEFLY-P) it is asked on another,
and is NIL too when its drive has not answered within *DIRECTORY-ANSWER-SECONDS*,
the first time, and then a tenth of a second, nothing more asked of the drive
while the last question has no answer."
  (flet ((look ()
           (let ((name (plain-directory-name chosen)))
             (and (eq :directory (path-kind name)) name))))
    (if (not (tuatara.runtime:host-waits-briefly-p tuatara.runtime:*host*))
        (look)
        (let ((late (gethash chosen *directories-asked*)))
          (unless (and late (sb-thread:thread-alive-p late))
            (let ((asking (tuatara.runtime:make-guarded-thread #'look :name "tuatara directory looked for")))
              (multiple-value-bind (name answered)
                  (tuatara.runtime:thread-result asking (if late 1/10 *directory-answer-seconds*))
                (unless answered (setf (gethash chosen *directories-asked*) asking))
                name)))))))

(defun chosen-directory-name (setting standard)
  "The directory CHOSEN-DIRECTORY gives for SETTING and STANDARD, as a pathname,
for a name to be compared with it, or read from it: nothing is made, and it is not
asked whether anything may be written there, so that it is told of a directory
nothing may be written in too. It is the one in memory while that is used. Only
the drive of one written with . or .. in it, or / doubled, is asked
\(DIRECTORY-ANSWER)."
  (let ((chosen (symbol-value setting)))
    (cond ((directory-in-memory-p setting) (third (assoc setting *directories-in-memory*)))
          ((null chosen) (directory-pathname standard))
          (t (let* ((name (directory-name chosen)) (clean (slash-ended (clean-path name))))
               (directory-pathname (if (string= name clean) name (or (directory-answer chosen) clean))))))))

(defun chosen-directory (setting standard &key (wait t) name-only)
  "The directory the setting SETTING (a symbol) names, as a pathname, when it
names one, else STANDARD, made if needed, for you alone. A directory named must
be there already. While it is not, its drive not mounted or not answering
\(DIRECTORY-ANSWER), one in memory, gone once you have logged out
\(MEMORY-DIRECTORY), is used in its place, so that nothing kept for it lands on
another drive. It is noted in *DIRECTORIES-IN-MEMORY* until the directory is
there or the setting is changed. One written with . or .. in it, or / doubled,
is given without them, as the system finds it, so that the names of what is in
it can be told to be. A FILE-SYSTEM-ERROR when there is no such memory either,
or when the directory is one nothing may be written in (WRITING-REFUSED), WAIT
as HOST-WRITING-REFUSAL has it. While nothing is written there yet
\(*OWN-DIRECTORIES-HELD-BACK*) it is not asked whether anything may be, and
STANDARD is made once something is. With NAME-ONLY, its name is all that is
wanted (CHOSEN-DIRECTORY-NAME)."
  (when name-only
    (return-from chosen-directory (chosen-directory-name setting standard)))
  (let ((chosen (symbol-value setting)))
    (flet ((forget-in-memory ()
             (when (assoc setting *directories-in-memory*)
               (setf *directories-in-memory* (remove setting *directories-in-memory* :key #'first)))))
      (unless (directory-in-memory-p setting)
        (forget-in-memory))
      (if (null chosen)
          (progn (when-own-directories-free (list setting standard)
                                            (lambda () (unless (symbol-value setting)
                                                         (ensure-private-directory standard))))
                 (directory-pathname standard))
          (let ((name (directory-answer chosen)))
            (if name
                (progn (unless *own-directories-held-back*
                         (check-writing name (format nil "keep files (~(~a~)) in" setting) :wait wait))
                       (forget-in-memory)
                       (directory-pathname name))
                (let ((memory (memory-directory setting)))
                  (unless memory
                    (error 'file-system-error
                           :operation "keep files in" :path (directory-name chosen)
                           :reason (format nil "it is not there (~(~a~)): make it, or mount its drive" setting)))
                  (let ((in-memory (ensure-private-directory memory)))
                    (unless (assoc setting *directories-in-memory*)
                      (push (list setting (directory-name chosen) in-memory chosen) *directories-in-memory*))
                    (directory-pathname in-memory)))))))))

(defun directories-in-memory-words (&optional (kept *directories-in-memory*))
  "What is said of the directories settings name that are not there, those of
KEPT, entries of *DIRECTORIES-IN-MEMORY*: a sentence each; NIL when all are."
  (loop for (setting name in-memory) in (reverse kept)
        when (directory-in-memory-p setting)
          collect (format nil "~a (~(~a~)) is not there: kept in memory, ~a, gone once you log out"
                          name setting in-memory)))

(defun cache-directory (&key name-only)
  "The editor's cache directory, made if needed, for you alone: for scratch
files that cannot go beside the file they serve. Never /tmp, which may be
memory. *CACHE-DIRECTORY* when set (CHOSEN-DIRECTORY, NAME-ONLY as it has it)."
  (chosen-directory '*cache-directory* (merge-pathnames "tuatara/" (cache-home)) :name-only name-only))

(defun state-directory (&key (wait t) name-only)
  "The editor's state directory, made if needed, for you alone: what it keeps
between one session and the next, such as the files visited lately.
*STATE-DIRECTORY* when set (CHOSEN-DIRECTORY, whose keys these are), else
$XDG_STATE_HOME/tuatara/, or ~/.local/state/tuatara/."
  (chosen-directory '*state-directory* (merge-pathnames "tuatara/" (xdg-home "XDG_STATE_HOME" ".local/state/"))
                    :wait wait :name-only name-only))

(defun standard-own-directories ()
  "The standard state and cache directory, native names, whatever
*STATE-DIRECTORY* and *CACHE-DIRECTORY* say. Nothing is made or looked at."
  (loop for home in (list (xdg-home "XDG_STATE_HOME" ".local/state/") (cache-home))
        collect (native (merge-pathnames "tuatara/" home))))

(defun own-directory-held-back-p (path)
  "True when PATH, a native name, is or is in the state or cache directory, at
its standard place or where a setting names it, told by the names alone."
  (flet ((in-p (top) (path-within-p path (string-right-trim "/" top))))
    (or (some #'in-p (standard-own-directories))
        (loop for chosen in (list *state-directory* *cache-directory*)
              thereis (and chosen (in-p (directory-name chosen)))))))

(defun local-time-stamp (time)
  "The universal TIME, which is after 1900, in local time without its offset, as
a file in the trash has it: 2026-10-04T10:30:00."
  (multiple-value-bind (second minute hour day month year) (decode-universal-time time)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d" year month day hour minute second)))

(defvar *session-log-held* nil
  "The session's log while it is kept in memory (SESSION-LOG), as (FD NAME): a
descriptor of the file in memory, and the log's name; NIL when it is not.")

(defun open-session-log (name)
  "A descriptor open for writing on the log NAME in the cache directory, a new
one begun as SESSION-LOG says; NIL, said in the debug log, when it cannot be
made, or nothing may be written there."
  (tuatara.runtime:ignoring-errors-reported ("opening the session log ~a" name)
    (let ((path (native (merge-pathnames name (cache-directory)))))
      (check-writing path "write the log")
      (tuatara.runtime:open-rotated-log path :rotate t))))

(defun session-log (what &key (name "stderr.log"))
  "A descriptor open for writing on NAME, stderr.log, in the cache directory,
for a session's standard error, kept as the debug log is
\(TUATARA.RUNTIME:OPEN-ROTATED-LOG). It is for you alone. A new one is begun
unless another session writes to it. The logs of the sessions before are kept
as stderr.log.1, the one just before, to stderr.log.3, so that what a session
that ended badly wrote is still there once the next has begun. A line first
says when it began (STAMPED), WHAT the session is (the window, the terminal)
and its process. NIL when the log cannot be made. A daemon's log is named for it
\(daemon-NAME.log). While nothing is written in the cache directory yet
\(*OWN-DIRECTORIES-HELD-BACK*), it is a file in memory, put in the log once
something is (OPEN-HELD-SESSION-LOG)."
  (let ((fd (if *own-directories-held-back*
                (let ((memory (%memfd-create "tuatara log" 1)))
                  (unless (minusp memory)
                    (setf *session-log-held* (list (tuatara.runtime:duplicate-fd memory :lowest 10) name))
                    memory))
                (open-session-log name))))
    (when fd
      (write-to-log fd (sb-ext:string-to-octets
                        (format nil "~a~%"
                                (tuatara.runtime:stamped
                                 (format nil "Tuatara ~a on SBCL ~a, ~a, process ~d, began"
                                         (tuatara:version) (lisp-implementation-version) what (sb-posix:getpid))))
                        :external-format :utf-8))
      fd)))

(defun write-to-log (fd octets)
  "Write OCTETS to the log open as file descriptor (FD); a failure is let pass."
  (loop with start = 0
        while (< start (length octets))
        do (let ((written (with-octets-sap (sap octets)
                            (handler-case (sb-posix:write fd (sb-sys:sap+ sap start) (- (length octets) start))
                              (sb-posix:syscall-error () 0)))))
             (when (zerop written) (return))
             (incf start written))))

(defun stderr-to-session-log (what)
  "Send standard error to a new session log for the session WHAT is
\(SESSION-LOG): true when it was sent; NIL, standard error left as it was,
when the log cannot be made."
  (let ((fd (session-log what)))
    (when fd
      (sb-posix:dup2 fd 2)
      (tuatara.runtime:close-fd-quietly fd "the session log")
      t)))

(defun held-session-log-octets (from)
  "What the session's log kept in memory holds from the octet FROM on."
  (let ((octets (tuatara.runtime:ignoring-errors-reported ("reading the log kept in memory")
                  (file-octets (format nil "/proc/self/fd/~d" (first *session-log-held*))))))
    (subseq octets (min from (length octets)))))

(defun open-held-session-log ()
  "Put the session's log kept in memory (SESSION-LOG) in the cache directory, now
that something may be written there, and have all that writes to it write
there from now on. It stays in memory when it cannot be, as when the cache
directory is evidence. Called once the init file is read."
  (when *session-log-held*
    (destructuring-bind (memory name) *session-log-held*
      (let ((log (open-session-log name)))
        (when log
          (let ((before (held-session-log-octets 0)))
            (write-to-log log before)
            ;; the descriptors of the log are below those the program opens for its work
            (loop for fd from 1 below 256
                  do (when (and (/= fd memory) (fd-on-path-p fd (format nil "/proc/self/fd/~d" memory)))
                       (sb-posix:dup2 log fd)))
            ;; what was written meanwhile
            (write-to-log log (held-session-log-octets (length before))))
          (tuatara.runtime:close-fd-quietly log "the session log")
          (tuatara.runtime:close-fd-quietly memory "the log kept in memory")
          (setf *session-log-held* nil))))))

(defun held-session-log-text ()
  "What was written to the session's log while it is kept in memory
\(SESSION-LOG), without its first line, for the terminal once the editor has
ended: \"\" when it is in a file."
  (if *session-log-held*
      (let* ((octets (held-session-log-octets 0)) (end (position 10 octets)))
        (tuatara.text:octets-string (subseq octets (if end (1+ end) 0))))
      ""))

