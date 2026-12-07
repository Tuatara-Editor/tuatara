;;;; src/program/desktop.lisp --- The desktop's entries: Tuatara's applications, and the daemon at login.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Every desktop entry of Tuatara is made here, each kind from its template
;;;; in data/: tuatara.desktop.in, the application; tuatara-client.desktop.in,
;;;; "Tuatara (client)", the application opening the files in a window of the
;;;; daemon, or of an editor of its own when none runs; and
;;;; tuatara-daemon.desktop.in, the daemon started as the desktop starts,
;;;; written by tuatara --generate-autostart. tools/install-desktop.sh,
;;;; tools/distro-packages.sh and tools/appimage.sh have the program write the
;;;; two application entries, asked by its environment (WRITE-APPLICATION-ENTRIES).

(in-package #:tuatara.program)

(defparameter *desktop-templates*
  (loop for (kind . file) in '((:application . "tuatara.desktop.in") (:client . "tuatara-client.desktop.in")
                               (:daemon . "tuatara-daemon.desktop.in"))
        collect (cons kind (tuatara.defaults:data-file-text file)))
  "The templates of the desktop entries, by kind: :APPLICATION, :CLIENT and
:DAEMON, each as its file of data/ has it, read when Tuatara is built. In each,
@EXEC@ stands for the program and the words that start it, @NAME@ for =NAME
after the option of a named daemon and @TITLE@ for its name in the title.")

(defparameter *desktop-entry-files*
  '((:application . "tuatara.desktop") (:client . "tuatara-client.desktop") (:daemon . "tuatara-daemon.desktop"))
  "The names of the files of the desktop entries, by kind; a named daemon's
entry is tuatara-daemon-NAME.desktop.")

(defun exec-argument (argument)
  "ARGUMENT as one word of a desktop entry's Exec line. It is in double quotes,
with \\, \", ` and $ escaped by a backslash, and that backslash and every other
doubled again, as the line is read as a string first. % is written %%, so
that it is no field code. Refused for a word holding a control character,
which no Exec line can hold."
  (when (some (lambda (char) (< (char-code char) 32)) argument)
    (tuatara.runtime:refuse "~a holds a control character, which a desktop entry cannot start" (shown argument)))
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across argument
          do (case char
               (#\\ (write-string "\\\\\\\\" out))
               ((#\" #\` #\$) (write-string "\\\\" out) (write-char char out))
               (#\% (write-string "%%" out))
               (t (write-char char out))))
    (write-char #\" out)))

(defun desktop-entry (kind &key (program "tuatara") name)
  "The text of the desktop entry of KIND (*DESKTOP-TEMPLATES*) starting
PROGRAM, tuatara as the PATH finds it or a path, quoted as the Exec line wants
it (EXEC-ARGUMENT); for a daemon, the one NAME names when given."
  (let ((values `(("EXEC" . ,(if (string= program "tuatara") program (exec-argument program)))
                  ("NAME" . ,(if name (format nil "=~a" name) ""))
                  ("TITLE" . ,(if name (format nil " (~a)" name) "")))))
    ;; in one pass, so that no value is searched for the keys after it
    (cl-ppcre:regex-replace-all "@(EXEC|NAME|TITLE)@" (cdr (assoc kind *desktop-templates*))
                                (lambda (match key)
                                  (declare (ignore match))
                                  (cdr (assoc key values :test #'string=)))
                                :simple-calls t)))

(defun write-application-entries (directory program)
  "Write the application entries, Tuatara's and \"Tuatara (client)\", into
DIRECTORY (made when it is not there), each starting PROGRAM (DESKTOP-ENTRY),
over the ones there; the paths written. What tools/install-desktop.sh and the
packages' scripts have the program do, asked by TUATARA_DESKTOP_ENTRIES naming
DIRECTORY in its environment."
  (let ((directory (tuatara.io:slash-ended directory)))
    (tuatara.io:ensure-directories directory)
    (loop for kind in '(:application :client)
          for path = (tuatara.io:path-join directory (cdr (assoc kind *desktop-entry-files*)))
          do (tuatara.io:replace-file path (desktop-entry kind :program program) :mode #o600 :follow-links t)
          collect path)))

(defun real-path-or-nil (path)
  "The real path of PATH, links followed (TUATARA.IO:REAL-PATH), or NIL when
PATH is NIL or cannot be followed, which is reported to the debug log."
  (and path (tuatara.runtime:ignoring-errors-reported ("finding ~a" path)
              (tuatara.io:real-path path))))

(defun desktop-entries-refusal (directory arguments &key (self tuatara.io:*saved-program*))
  "Why the request to write desktop entries into DIRECTORY for ARGUMENTS is not
taken, in words, or NIL when it is. ARGUMENTS hold the program they start and
nothing else. DIRECTORY must be named from the root. The program must be
tuatara, or named from the root and be this program SELF (the AppImage's path
when it runs from one) or the launcher tools/tuatara-tui.sh of the checkout
SELF was built in, so that no file named on the command line becomes a
program the desktop runs."
  (let* ((program (first arguments))
         (real-program (real-path-or-nil program))
         (launcher (and self (uiop:string-suffix-p self "/build/tuatara")
                        (concatenate 'string (subseq self 0 (- (length self) (length "build/tuatara")))
                                     "tools/tuatara-tui.sh"))))
    (cond ((not (and directory (plusp (length directory)) (char= (char directory 0) #\/)))
           "the directory is not named from the root")
          ((and program (string/= program "tuatara") (not (uiop:string-prefix-p "/" program)))
           (format nil "~a is not named from the root" program))
          ((not (or (equal program "tuatara")
                    (and real-program
                         (member real-program (list (real-path-or-nil self) (real-path-or-nil launcher))
                                 :test #'equal))))
           (format nil "~a is not this program" (or program "no program")))
          ((rest arguments)
           "a word follows the program"))))

(defun desktop-entries-child (arguments)
  "Write the application entries as the environment asks,
TUATARA_DESKTOP_ENTRIES naming the directory (WRITE-APPLICATION-ENTRIES),
ARGUMENTS the program the entries start; each path written said on the standard
output. The exit code: 0 when written, 1 when not, why said on the error
output. A request not taken (DESKTOP-ENTRIES-REFUSAL) is said on the error
output and NIL returned: the program starts as it would without it."
  (let* ((directory (tuatara.runtime:own-variable "TUATARA_DESKTOP_ENTRIES"))
         (why (desktop-entries-refusal directory arguments)))
    (sb-posix:unsetenv "TUATARA_DESKTOP_ENTRIES")
    (if why
        (progn (format *error-output* "tuatara: TUATARA_DESKTOP_ENTRIES left alone: ~a~%" (shown why))
               nil)
        (handler-case
            (progn (dolist (path (write-application-entries directory (first arguments)))
                     (format t "Wrote ~a~%" path))
                   0)
          (error (condition)
            (format *error-output* "tuatara: no desktop entries written: ~a~%"
                    (shown (tuatara.runtime:failure-words condition)))
            1)))))

(defun autostart-program (&key (self tuatara.io:*saved-program*) (found (tuatara.io:find-program "tuatara")))
  "How the daemon's autostart entry names this program, SELF: tuatara when
FOUND, the tuatara the PATH finds, is this program, else SELF's own path, the
AppImage's when it runs from one."
  (if (and found self (equal (real-path-or-nil found) (real-path-or-nil self)))
      "tuatara"
      (or self "tuatara")))

(defun autostart-path (name)
  "Where the autostart entry of the daemon NAME is written: tuatara-daemon.desktop,
or tuatara-daemon-NAME.desktop for a daemon of another name than the
default, in the desktop's autostart directory, ~/.config/autostart/ (autostart/
in XDG_CONFIG_HOME when it is set)."
  (namestring (merge-pathnames (if (string= name tuatara.defaults:*daemon-default-name*)
                                   "autostart/tuatara-daemon.desktop"
                                   (format nil "autostart/tuatara-daemon-~a.desktop" name))
                               (tuatara.io:config-home))))

(defun generate-autostart (name)
  "Write the autostart entry of the daemon NAME (AUTOSTART-PATH), so that the
desktop starts it with tuatara --daemon as you log in, naming this program as
AUTOSTART-PROGRAM does; never over a file there. Said on the standard output,
or why not on the error output. The exit code: 0 when written, 1 when not."
  (let ((path (autostart-path name))
        (named (and (string/= name tuatara.defaults:*daemon-default-name*) name)))
    (handler-case
        (progn (tuatara.io:ensure-directories (tuatara.io:parent-path path))
               (tuatara.io:write-new-file path (desktop-entry :daemon :program (autostart-program) :name named)
                                          :mode #o600)
               (format t "Wrote ~a: the desktop starts the daemon~@[ ~a~] as you log in~%" path named)
               0)
      (error (condition)
        (if (tuatara.io:path-kind path :follow nil)
            (format *error-output* "tuatara: ~a is there already; move it away to write a new one~%" path)
            (format *error-output* "tuatara: no autostart entry written at ~a: ~a~%"
                    path (shown (tuatara.runtime:failure-words condition))))
        1))))
