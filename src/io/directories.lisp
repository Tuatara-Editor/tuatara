;;;; src/io/directories.lisp --- Where Tuatara keeps its cache and state, the XDG homes, and the session's log.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The cache and state directories are settings; one named but not there
;;;; is replaced by a directory in memory and said so. The XDG homes, the
;;;; download directory and your font directories are found here, and
;;;; stderr.log is opened in the cache directory and moved when the init file
;;;; names another.

(in-package #:tuatara.io)

(define-setting *cache-directory* nil
  "The directory Tuatara keeps its cache in.
The cache holds files made again when they are gone: compiled packages,
previews and pages drawn, copies of files opened outside, the debug log and
stderr.log. A directory on an encrypted drive keeps what files you open leave
there on it: make it yourself, for you alone (mkdir -m 700); while it is not
there, its drive not mounted, nothing is kept in its place and the work that
needs it says so.
- nil: ~/.cache/tuatara/ ($XDG_CACHE_HOME/tuatara/), the standard place.
- a directory's name: that directory."
  :values (or (member nil) directory))

(define-setting *state-directory* nil
  "The directory Tuatara keeps what it remembers between sessions in.
That is the files visited lately, places in them, the session, auto-saved
text, the packages fetched. As *CACHE-DIRECTORY*, make it yourself; while it
is not there nothing is kept in its place.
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

(defun xdg-home (variable directory &optional home)
  "The directory the environment variable VARIABLE names (XDG_DATA_HOME and
the others of the XDG base directories), or else DIRECTORY (.local/share/) in
HOME, your home directory unless given; a pathname ending in /."
  (or (own-directory variable)
      (merge-pathnames directory (if home
                                     (uiop:ensure-directory-pathname (uiop:parse-native-namestring (native home)))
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

(defun chosen-directory (setting standard)
  "The directory the setting SETTING (a symbol) names, as a pathname, when it
names one, else STANDARD, made if needed, for you alone. A directory named must
be there already: while it is not, its drive not mounted, one of the same
name in memory ($XDG_RUNTIME_DIR/tuatara/, gone when the computer stops) is
used in its place and noted in *DIRECTORIES-IN-MEMORY*, so that nothing kept
for it lands on another drive; the note goes once the directory is there or the
setting is changed. One written with . or .. in it, or / doubled, is given
without them, as the system finds it, so that the names of what is in it can be
told to be. A FILE-SYSTEM-ERROR when there is no such memory either,
or when the directory is one nothing may be written in (WRITING-REFUSED)."
  (let ((chosen (symbol-value setting)))
    (flet ((forget-in-memory ()
             (when (assoc setting *directories-in-memory*)
               (setf *directories-in-memory* (remove setting *directories-in-memory* :key #'first)))))
      (unless (directory-in-memory-p setting)
        (forget-in-memory))
      (if (null chosen)
          (directory-pathname (ensure-private-directory standard))
          (let ((name (plain-directory-name chosen)))
            (check-writing name (format nil "keep files (~(~a~)) in" setting))
            (if (eq :directory (path-kind name))
                (progn (forget-in-memory)
                       (directory-pathname name))
                (let ((memory (own-directory "XDG_RUNTIME_DIR")))
                  (unless memory
                    (error 'file-system-error
                           :operation "keep files in" :path name
                           :reason (format nil "it is not there (~(~a~)): make it, or mount its drive" setting)))
                  (let* ((kind (first (uiop:split-string (string-trim "*" (symbol-name setting)) :separator "-")))
                         (in-memory (ensure-private-directory
                                     (merge-pathnames (format nil "tuatara/~(~a~)/" kind) memory))))
                    (unless (assoc setting *directories-in-memory*)
                      (push (list setting name in-memory chosen) *directories-in-memory*))
                    (directory-pathname in-memory)))))))))

(defun directories-in-memory-words ()
  "What is said once the init file is read of the directories it named that are
not there (*DIRECTORIES-IN-MEMORY*), a sentence each; NIL when all are."
  (loop for (setting name in-memory) in (reverse *directories-in-memory*)
        when (directory-in-memory-p setting)
          collect (format nil "~a (~(~a~)) is not there: kept in memory, ~a, until the computer stops"
                          name setting in-memory)))

(defun cache-directory ()
  "The editor's cache directory, made if needed, for you alone: for scratch
files that cannot go beside the file they serve. Never /tmp, which may be
memory. *CACHE-DIRECTORY* when set (CHOSEN-DIRECTORY)."
  (chosen-directory '*cache-directory* (merge-pathnames "tuatara/" (cache-home))))

(defun state-directory ()
  "The editor's state directory, made if needed, for you alone: what it keeps
between one session and the next, such as the files visited lately.
*STATE-DIRECTORY* when set (CHOSEN-DIRECTORY), else $XDG_STATE_HOME/tuatara/,
or ~/.local/state/tuatara/."
  (chosen-directory '*state-directory* (merge-pathnames "tuatara/" (xdg-home "XDG_STATE_HOME" ".local/state/"))))

(defun local-time-stamp (time &optional (between #\Space))
  "The universal TIME, which is after 1900, in local time as year, month, day,
then BETWEEN, then hours, minutes and seconds: 2026-10-04 10:30:00, or with
BETWEEN #\\T, 2026-10-04T10:30:00."
  (multiple-value-bind (second minute hour day month year) (decode-universal-time time)
    (format nil "~4,'0d-~2,'0d-~2,'0d~c~2,'0d:~2,'0d:~2,'0d" year month day between hour minute second)))

(defvar *session-log-words* nil
  "What the session writing to stderr.log is (the window, the terminal), as
SESSION-LOG was told; NIL before it is opened.")

(defun session-log (what &key (name "stderr.log"))
  "A descriptor open for writing on NAME, stderr.log, in the cache directory,
for a session's standard error, kept as the debug log is
\(TUATARA.RUNTIME:OPEN-ROTATED-LOG). It is for you alone. A new one is begun
unless another session writes to it. The logs of the sessions before are kept
as stderr.log.1, the one just before, to stderr.log.3, so that what a session
that ended badly wrote is still there once the next has begun. A line first
says WHAT the session is (the window, the terminal), its process and when it
began. NIL when the log cannot be made. A daemon's log is named for it
\(daemon-NAME.log)."
  (setf *session-log-words* what)
  (let ((directory (tuatara.runtime:ignoring-errors-reported ("finding the cache directory") (cache-directory))))
    (when directory
      (let ((fd (tuatara.runtime:ignoring-errors-reported ("opening the session log in ~a" directory)
                  (tuatara.runtime:open-rotated-log (native (merge-pathnames name directory)) :rotate t))))
        (when fd
          (let ((octets (sb-ext:string-to-octets
                         (format nil "Tuatara ~a on SBCL ~a, ~a, process ~d, began ~a~%"
                                 (tuatara:version) (lisp-implementation-version) what (sb-posix:getpid)
                                 (local-time-stamp (get-universal-time)))
                         :external-format :utf-8)))
            (with-octets-sap (sap octets)
              (handler-case (sb-posix:write fd sap (length octets)) (sb-posix:syscall-error () nil))))
          fd)))))

(defun stderr-to-session-log (what)
  "Send standard error to a new session log for the session WHAT is
\(SESSION-LOG): true when it was sent; NIL, standard error left as it was,
when the log cannot be made."
  (let ((fd (session-log what)))
    (when fd
      (sb-posix:dup2 fd 2)
      (tuatara.runtime:close-fd-quietly fd "the session log")
      t)))

(defun move-session-log ()
  "When standard error goes to stderr.log in the standard cache directory and
*CACHE-DIRECTORY* names another, send it to a new stderr.log there instead.
Take the standard directory's logs away when no other session writes them, and
the directory when it is left empty. What the session wrote before its init file
was read was only the line saying what it is. Called once the init file is
read."
  (let ((standard (native (merge-pathnames "tuatara/stderr.log" (cache-home)))))
    (when (and *cache-directory* *session-log-words* (fd-on-path-p 2 standard)
               (stderr-to-session-log *session-log-words*))
      (unless (tuatara.runtime:lock-held-p standard :shared t)
        (dolist (log (tuatara.runtime:rotated-log-names standard))
          (handler-case (sb-posix:unlink log) (sb-posix:syscall-error () nil)))
        ;; the directory too, when nothing else is in it
        (handler-case (sb-posix:rmdir (native (merge-pathnames "tuatara/" (cache-home))))
          (sb-posix:syscall-error () nil))))))
