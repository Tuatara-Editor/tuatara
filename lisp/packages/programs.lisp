;;;; lisp/packages/programs.lisp --- The programs packages need of the system, and which version of each is here.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A package says what programs it runs (DECLARE-PACKAGE-NEEDS), and of one
;;;; it must have a version of, which: it is then run by its path from
;;;; PACKAGE-PROGRAM, which refuses one too old, and once the package is
;;;; updated you are told when the program is behind it. A program is asked
;;;; its version shut in, away from the editor's thread, once for each file.
;;;; One not on the PATH is fetched in the background once you say yes, when
;;;; the package says where from, its size and its sum: it is kept in the
;;;; package's own directory, and only when both are as said.

(in-package #:tuatara.packages)

(defvar *package-needs* '()
  "What the packages loaded need of the system, each (NAME . NEEDS) as
DECLARE-PACKAGE-NEEDS keeps them; \\[self-check] lists them.")

(defparameter *package-need-options* '(:required :install :setting :oldest :newest :fetch :releases)
  "What may be said of a program in DECLARE-PACKAGE-NEEDS.")

(defparameter *program-address* "\\Ahttps://[A-Za-z0-9][A-Za-z0-9.:-]*/[!-~]*\\z"
  "What the address of a program or of its releases matches: https, the host
first with no name or password before it, then what an address is written with.")

(defun check-package-need (programs options)
  "Refuse a need of PROGRAMS whose OPTIONS (DECLARE-PACKAGE-NEEDS) say nothing
that can be kept to: an unknown option, a :SETTING that is no setting yet, a
version that is no string with a number in it, or one with no :SETTING."
  (loop for option in options by #'cddr
        unless (member option *package-need-options*)
          do (refuse "declare-package-needs knows no ~(~s~)" option))
  (let ((setting (getf options :setting)))
    (when (and setting (not (and (symbolp setting) (boundp setting))))
      (refuse "declare-package-needs: ~(~s~) is no setting yet; it is declared after define-package-setting" setting))
    (loop for option in '(:oldest :newest)
          for version = (getf options option)
          when version
            do (unless setting (refuse "declare-package-needs: ~(~s~) of ~a needs a :setting" option programs))
               (unless (and (stringp version) (tuatara.text:software-version-numbers version))
                 (refuse "declare-package-needs: ~(~s~) is a version in a string, such as \"1.2.0\", not ~s"
                         option version)))
    (when (getf options :fetch)
      (unless (and setting (getf options :newest))
        (refuse "declare-package-needs: :fetch of ~a needs a :setting and the version fetched, :newest" programs))
      (check-program-files (getf options :fetch)))
    (when (getf options :releases)
      (unless setting (refuse "declare-package-needs: :releases of ~a needs a :setting" programs))
      (unless (and (stringp (getf options :releases)) (cl-ppcre:scan *program-address* (getf options :releases)))
        (refuse "declare-package-needs: :releases is the https address of a git repository, not ~s"
                (getf options :releases))))))

(defun check-program-files (files)
  "Refuse FILES, a need's :FETCH (DECLARE-PACKAGE-NEEDS), unless each is
\(PROCESSOR ADDRESS SIZE SHA-256): an https address whose host stands first, no
name or password before it, with nothing in it but what an address is written
with, a size in octets and a sum in hex."
  (unless (and (listp files)
               (every (lambda (file)
                        (and (listp file) (eql 4 (list-length file))
                             (destructuring-bind (processor address size sum) file
                               (and (stringp processor) (stringp address) (typep size '(integer 1))
                                    (cl-ppcre:scan *program-address* address)
                                    (sha256-hex-p sum)))))
                      files))
    (refuse "declare-package-needs: :fetch is a list of (PROCESSOR HTTPS-ADDRESS SIZE SHA-256), not ~s" files)))

(defun declare-package-needs (&rest needs)
  "Say what the package being loaded needs of the system, for \\[self-check]
to list as found or missing, in a section of its own. Each of NEEDS is
\(PROGRAMS WHAT &key REQUIRED INSTALL SETTING OLDEST NEWEST FETCH RELEASES):
PROGRAMS the name of a program, or a list of names of which any one will do;
WHAT what the package does with it; REQUIRED true when the package does not
work without it, else it is only suggested; INSTALL what to do when it is not
found (\"install ImageMagick\").
SETTING is the symbol of the package's setting that names the program, by name
or by path, defined before this is called; PACKAGE-PROGRAM then gives its
path. OLDEST is the oldest version of it the package works with, a string
\(\"1.2.0\"), an older one refused; NEWEST the newest there was as the package
was released: one older is said to be behind, once the package has been
updated and by \\[self-check]. The version is read from what the program
prints for --version: the number after its name, else the first in it. One
that says none is let pass.
FETCH is where the program of version NEWEST can be had, for a program that is
one file: a list of (PROCESSOR ADDRESS SIZE SHA-256), PROCESSOR as uname -m
names it (\"x86_64\", \"aarch64\"), ADDRESS the file's, over https, SIZE its
octets and SHA-256 its sum, 64 small hex digits. A program that is nowhere on
the PATH is then offered by PACKAGE-PROGRAM and \\[package-fetch-program], and
fetched once you say yes, when the package itself was fetched from a
repository.
RELEASES is the https address of the git repository the program is released
from, its versions tags such as \"1.4.3\" or \"v1.4.3\": \\[package-update] looks
there for a version newer than the one here, and only says so.
A second call replaces the first. Nothing is run as the package loads."
  (unless *loading-package-name* (refuse "declare-package-needs is for a package while it loads"))
  (loop for (programs nil . options) in needs
        do (check-package-need programs options))
  (setf *package-needs*
        (acons *loading-package-name*
               (loop for (programs what . options) in needs
                     collect (list* :package *loading-package-name* :programs programs :what what options))
               (alist-without *loading-package-name* *package-needs*)))
  needs)

(defun need-name (need)
  "The name NEED's program goes by, the first of them."
  (first (alexandria:ensure-list (getf need :programs))))

;;; Which version is here

(defvar *program-versions* (make-hash-table :test #'equal :synchronized t)
  "The version of each program asked this session, by its path: (STAMP .
VERSION), STAMP the file's (TUATARA.IO:PATH-STAMP) as it was asked, VERSION a
string or NIL for one that did not say.")

(defparameter *program-version-seconds* 60
  "The most seconds a program may take to say its version.")

(defparameter *program-version-memory* (* 4 1024 1024 1024)
  "The memory, in octets, a program may take to say its version: one that loads
large libraries as it starts needs more than *SANDBOX-MEMORY* allows.")

(defun version-in (text name)
  "The version the program called NAME says in TEXT, what it printed, a string
such as \"1.3.1\" or \"1.4.0-rc1\": the number after its name (\"csvdt 1.4.3\",
\"kea version 2\"), else the first with a dot in it; NIL when there is none."
  (let ((number "\\d+(?:\\.\\d+)*(?:-(?:alpha|beta|rc)\\.?\\d*)?"))
    (or (cl-ppcre:register-groups-bind (version)
            ((format nil "(?im)^\\W*~a,?\\s+(?:version\\s+)?v?(~a)" (cl-ppcre:quote-meta-chars name) number) text)
          version)
        (cl-ppcre:scan-to-strings "\\d+(?:\\.\\d+)+(?:-(?:alpha|beta|rc)\\.?\\d*)?" text))))

(defun ask-program-version (path name)
  "The version the program at PATH, called NAME, prints for --version
\(VERSION-IN), or NIL when it says none; and true when it was asked, false when
it could not be, as with no sandbox here. It runs shut in, with no network and
none of your files; an AppImage is unpacked first. Call it from a job's thread."
  (let ((cancel (tuatara.runtime:current-job-cancel))
        (*sandbox-total-memory* (tuatara.io:total-memory-for *program-version-memory*)))
    (call-with-program-shut-in
     path cancel
     (lambda (run shown)
       (multiple-value-bind (output outcome)
           (tuatara.io:sandbox-run run '("--version") :directories shown :cancel cancel
                                                      :seconds *program-version-seconds*
                                                      :memory *program-version-memory* :output-limit 65536)
         (values (and (member outcome '(:done :failed)) (version-in (tuatara.text:lenient-string output) name))
                 (not (member outcome '(:unavailable :cancelled)))))))))

(defun program-version (path name)
  "The version of the program at PATH, called NAME, a string, or NIL when it is
not known. It is asked once for each file there (ASK-PROGRAM-VERSION), and
only on a job's thread: elsewhere one not asked yet is not known, and nothing
waits. One that could not be asked is asked again the next time."
  (let ((stamp (tuatara.io:path-stamp path)) (kept (gethash path *program-versions*)))
    (cond ((and kept (equalp (car kept) stamp)) (cdr kept))
          (tuatara.runtime:*job*
           (multiple-value-bind (version asked)
               (ignoring-errors-reported ("asking ~a its version" path) (ask-program-version path name))
             (tuatara.runtime:job-check-stop)
             (when asked (setf (gethash path *program-versions*) (cons stamp version)))
             version)))))

(defun older-version-p (version than)
  "True when VERSION, a string, is an older version than THAN, another; NIL
when either is not given."
  (and version than
       (not (tuatara.text:software-version-at-least-p (tuatara.text:software-version-numbers version)
                                                      (tuatara.text:software-version-numbers than)))))

;;; A program fetched: where it is kept, and whether one is to be had

(defun need-programs-directory (need)
  "The directory the versions fetched of NEED's program are kept in, beside the
versions of its package (PACKAGE-KEPT-DIRECTORY) and deleted with them, ending
in /; NIL for a package not fetched from a repository."
  (destructuring-bind (&optional name source &rest more) (declared-package (getf need :package))
    (declare (ignore more))
    (and (fetched-source-p source)
         (format nil "~aprograms/~a/" (package-kept-directory (package-where source) name) (need-file-name need)))))

(defun need-file-name (need)
  "The name of the file NEED's program is kept in once fetched."
  (attachment-file-name (need-name need) "program"))

(defun need-file (need)
  "The file NEED's program can be fetched from for this computer's processor,
\(PROCESSOR ADDRESS SIZE SHA-256), or NIL."
  (let ((processor (if (string= (machine-type) "ARM64")
                       "aarch64"
                       (substitute #\_ #\- (string-downcase (machine-type))))))
    (find processor (getf need :fetch) :key #'first :test #'string=)))

(defun need-file-path (need)
  "Where the program of NEED's version NEWEST is kept once it is fetched, its
directory named by the version and the start of its sum; NIL when it cannot be
fetched here."
  (let ((directory (need-programs-directory need)) (file (need-file need)))
    (and directory file
         (format nil "~a~a-~a/~a" directory (attachment-file-name (getf need :newest) "version")
                 (subseq (fourth file) 0 16) (need-file-name need)))))

(defun fetched-program-path (need)
  "The program fetched for NEED, or NIL: that of the version the package asks for
now (NEED-FILE-PATH), else one fetched for an earlier version of the package."
  (let ((directory (need-programs-directory need)) (now (need-file-path need)))
    (and directory
         (some (lambda (path) (and path (tuatara.io:find-program path)))
               (cons now (loop for version in (own-entries directory :directory)
                               collect (tuatara.io:path-join version (need-file-name need))))))))

(defun fetched-program-version (need path)
  "The version of NEED's program at PATH when that is one fetched, as the name of
its directory says it (NEED-FILE-PATH), else NIL."
  (when (equal path (fetched-program-path need))
    (let* ((directory (tuatara.io:native-file-name (string-right-trim "/" (tuatara.io:parent-path path))))
           (dash (position #\- directory :from-end t)))
      (and dash (subseq directory 0 dash)))))

(defun need-own-path (need name)
  "The program NAME, the value of NEED's :SETTING, names, when it is one of your own
or of the system's (USER-PROGRAM-PATH), else NIL. One fetched for a package is
none of these, though its directory may be on your PATH: what comes after it
there is looked for."
  (flet ((fetched-p (path) (tuatara.io:really-within-p path (packages-directory :name-only t))))
    (let ((path (user-program-path name :setting (getf need :setting))))
      (if (and path (not (find #\/ name)) (fetched-p path))
          (tuatara.io:find-program name (format nil "~{~a~^:~}"
                                                (remove-if (lambda (directory)
                                                             (and (plusp (length directory)) (fetched-p directory)))
                                                           (uiop:split-string (tuatara.io:program-search-path)
                                                                              :separator ":"))))
          path))))

(defun need-path (need)
  "The full path of the program NEED's :SETTING names, or NIL when there is none:
on the PATH first, then the one fetched for the package (FETCHED-PROGRAM-PATH),
unless the setting names another program than the package does. Refused, saying
what is the matter, for a setting that holds no name, a relative path or a path
that leads to no program (USER-PROGRAM-PATH)."
  (let* ((setting (getf need :setting)) (name (symbol-value setting)))
    (unless (stringp name)
      (refuse "~(~a~) is ~a, not the name of a program" setting
              (tuatara.runtime:variable-value-words setting #'prin1-to-string)))
    (or (need-own-path need name)
        (and (member name (alexandria:ensure-list (getf need :programs)) :test #'equal)
             (fetched-program-path need)))))

(defun need-to-fetch-p (need)
  "True when NEED's program can be fetched here and should be: there is none, or
the one there was fetched for an earlier version of the package. Never when one
of your own or of the system's is used, nor when the setting names a path or
another program: that is put right by hand."
  (let ((wanted (need-file-path need)) (name (symbol-value (getf need :setting))))
    (and wanted
         (member name (alexandria:ensure-list (getf need :programs)) :test #'equal)
         (not (need-own-path need name))
         (not (equal wanted (fetched-program-path need))))))

(defun need-remedy (need)
  "What to do about NEED's program, not here or too old: fetch it when that can be
done (NEED-TO-FETCH-P), else the package's own words (:INSTALL), or NIL."
  (if (need-to-fetch-p need)
      (format nil "M-x package-fetch-program fetches ~a" (getf need :newest))
      (getf need :install)))

(defun need-asks-version-p (need)
  "True when NEED says which versions of its program do (:OLDEST, :NEWEST)."
  (and (or (getf need :oldest) (getf need :newest) (getf need :releases)) t))

(defun package-need-state (need)
  "What is here of NEED, a need with a :SETTING (DECLARE-PACKAGE-NEEDS), as
four values: the program's path, or NIL (NEED-PATH, whose refusals it
gives); its version, or NIL when not known (PROGRAM-VERSION); and :OLD when
that is older than its :OLDEST, :BEHIND when it is only older than its
:NEWEST, :REBUILT when the package names another file of the same version than
the one fetched, :UNKNOWN when versions matter and it is not known, else NIL; and what
to do about it when it is not as it should be, or NIL (NEED-REMEDY)."
  (let* ((path (need-path need)) (asks (need-asks-version-p need))
         (version (and path asks (or (fetched-program-version need path)
                                     (program-version path (need-name need))))))
    (values path version
            (cond ((not (and path asks)) nil)
                  ((null version) :unknown)
                  ((older-version-p version (getf need :oldest)) :old)
                  ((older-version-p version (getf need :newest)) :behind)
                  ((and (equal path (fetched-program-path need)) (need-to-fetch-p need)) :rebuilt))
            (need-remedy need))))

(defun package-need-words (package need path version state)
  "That the program at PATH, of VERSION, is older than NEED of PACKAGE asks,
STATE as PACKAGE-NEED-STATE gives it, and what to do; NIL when it is not."
  (let ((here (format nil "~a is ~a~@[: ~a~]" (abbreviated-path path) version (need-remedy need))))
    (case state
      (:old (format nil "The package ~a needs ~a ~a or later, and ~a"
                    package (need-name need) (getf need :oldest) here))
      (:behind (format nil "The package ~a was released with ~a ~a, and ~a"
                       package (need-name need) (getf need :newest) here))
      (:rebuilt (format nil "The package ~a has a newer build of ~a: ~a"
                        package (need-version-name need) (need-remedy need))))))

(defun newer-release-words (need path version)
  "That a version of NEED's program newer than VERSION, the one at PATH, has been
released (NEWEST-RELEASE), and how to have it; NIL when none has."
  (let ((newest (and path version (newest-release need))))
    (when (older-version-p version newest)
      ;; the path of a fetched one is long and would push what matters off the echo row
      (if (equal path (fetched-program-path need))
          (format nil "~a ~a is out, and the one fetched is ~a: the package ~a does not offer it yet"
                  (need-name need) newest version (getf need :package))
          (format nil "~a ~a is out, and ~a is ~a~@[: ~a~]"
                  (need-name need) newest (abbreviated-path path) version (getf need :install))))))

(defun package-program (setting &key quietly)
  "The full path of the program the setting SETTING, a symbol, names, which the
package declared with it (DECLARE-PACKAGE-NEEDS, :SETTING). The command is
refused, saying what to do, when there is no such program, when the setting
holds a relative path or names no program (USER-PROGRAM-PATH), and when the
program is older than the :OLDEST the package declared. One that is nowhere but
can be fetched (:FETCH), or was and is too old now, is asked about once the
command has ended (OFFER-PROGRAM), by one key; called where no command runs,
as from a timer, by an answer typed. With QUIETLY, for what no one asked for,
such as work done ahead as a file opens, nothing is refused or asked: NIL says
that there is no program to run. With an :OLDEST, on a job's thread, its
version is asked when it is not known, which may take some seconds the first
time; elsewhere it never waits, and a version not known is let pass."
  (if quietly
      (handler-case (package-program-or-refusal setting #'identity)
        (refusal () nil))
      (package-program-or-refusal
       setting (lambda (need) (offer-program need :typed (not tuatara.command:*command-running*))))))

(defun package-program-or-refusal (setting missing)
  "The full path of the program SETTING names, or a refusal, as PACKAGE-PROGRAM
has it; MISSING, a function, is called with what the package declared of the
program before one not there or too old is refused."
  (destructuring-bind (package . need)
      (or (loop for (name . needs) in *package-needs*
                for need = (find setting needs :key (lambda (need) (getf need :setting)))
                when need return (cons name need))
          (refuse "No package declared a program named by ~(~a~)" setting))
    (let ((path (or (need-path need)
                    (progn
                      (funcall missing need)
                      (refuse "Cannot find ~a~@[: ~a~], or set ~(~a~) to its path"
                              (symbol-value setting) (need-remedy need) setting)))))
      (when (getf need :oldest)
        (multiple-value-bind (path version state) (package-need-state need)
          (when (eq state :old)
            (funcall missing need)
            (refuse "~a" (package-need-words package need path version state)))))
      path)))

(defun say-programs-behind (names &optional before)
  "Say which programs of the packages called NAMES are older than these ask
for, or than the newest released (NEWER-RELEASE-WORDS), once that has been asked
in the background; nothing when none is. One that was fetched and is behind is
then asked about (OFFER-PROGRAM).
BEFORE, the arguments of the MESSAGE shown meanwhile, is said again with it,
so that neither takes the other's place."
  (let ((asked (loop for name in names
                     nconc (loop for need in (cdr (assoc name *package-needs* :test #'string=))
                                 when (need-asks-version-p need) collect (cons name need)))))
    (when asked
      (work-later nil (format nil "asking ~{~a~^, ~} which version it is"
                              (remove-duplicates (mapcar (lambda (entry) (need-name (cdr entry))) asked)
                                                 :test #'string=))
                  (lambda ()
                    (loop for (name . need) in asked
                          for words = (ignoring-errors-reported ("asking which version ~a is" (need-name need))
                                        (multiple-value-bind (path version state) (package-need-state need)
                                          (or (package-need-words name need path version state)
                                              (newer-release-words need path version))))
                          when words collect words))
                  (lambda (words)
                    (loop for (nil . need) in asked
                          when (fetched-program-path need) do (offer-program need :typed t))
                    (when words
                      (apply #'message (concatenate 'string (if before (first before) "") "~@[~*. ~]~{~a~^. ~}")
                             (append (rest before) (list before words)))))))))

;;; Fetching a program

(define-record (program-fetch (:include tuatara.runtime:job)
                              (:constructor make-program-fetch (need path file)) (:copier nil))
  "The program of NEED, a package's (DECLARE-PACKAGE-NEEDS), being fetched from
FILE, (PROCESSOR ADDRESS SIZE SHA-256), to be kept at PATH; the car of DONE
counts the octets that have come."
  (need nil :documentation "The package's need whose program PROGRAM-FETCH fetches.")
  (path nil :documentation "Where the program PROGRAM-FETCH fetches is kept.")
  (file nil :documentation "What PROGRAM-FETCH fetches, (PROCESSOR ADDRESS SIZE SHA-256).")
  (done (list 0) :documentation "A list whose car counts the octets PROGRAM-FETCH has fetched so far."))

(defun program-fetch-name (job)
  "The program JOB, a PROGRAM-FETCH, fetches, and its version: \"csvdt 1.4.3\"."
  (need-version-name (program-fetch-need job)))

(defun need-version-name (need)
  "NEED's program and the version of it that is fetched: \"csvdt 1.4.3\"."
  (tuatara.runtime:one-line (format nil "~a ~a" (need-name need) (getf need :newest))))

(tuatara.runtime:define-job-words program-fetch
  :at-exit :quiet
  :doing "Fetching a package's program"
  :description (format nil "Fetching ~a" (program-fetch-name job))
  :verb (format nil "fetch ~a" (program-fetch-name job))
  :left-words "the program not fetched")

(defmethod tuatara.runtime:job-percent ((job program-fetch))
  "How much of the program has come, from 0 to 99 while it is fetched."
  (tuatara.runtime:running-percent (car (program-fetch-done job)) (third (program-fetch-file job))))

(defvar *programs-declined* '()
  "Where the programs you said no to fetching this session would be kept
\(NEED-FILE-PATH): not asked about again by the commands that need them.")

(defvar *programs-in-hand* '()
  "Where the programs being fetched, or asked about, will be kept (NEED-FILE-PATH).")

(defun offer-program (need &key typed)
  "Ask whether to fetch NEED's program once the command running has ended, when it
can be fetched, is not being fetched already and was not said no to this
session. Nothing from a job's thread, whose command asked as it began. TYPED is as
ASK-TO-FETCH-PROGRAM has it."
  (let ((path (and (not tuatara.runtime:*job*) (running-editor) (need-to-fetch-p need) (need-file-path need))))
    (when (and path (not (member path *programs-declined* :test #'string=)))
      (ask-to-fetch-program need :typed typed))))

(defun ask-to-fetch-program (need &key typed)
  "Ask whether to fetch NEED's program, between two commands, and begin on yes; one
being fetched or asked about already is said to be so. With TYPED, for a question
that comes by itself while you may be typing, the answer is typed and ended with
\\`RET' (YES-OR-NO-P*), so that no letter meant for a text gives it."
  (let ((path (need-file-path need)) (file (need-file need)))
    (if (member path *programs-in-hand* :test #'string=)
        (message "~a is being fetched" (need-version-name need))
        (flet ((let-go () (setf *programs-in-hand* (remove path *programs-in-hand* :test #'string=))))
          (push path *programs-in-hand*)
          (defer-action
              (lambda ()
                (let ((started nil))
                  (unwind-protect
                       (if (let ((prompt (format nil "Fetch ~a (~a)?" (need-version-name need)
                                                 (tuatara.text:octets-words (third file))))
                                 (details (program-question-details need path file)))
                             (if typed
                                 (yes-or-no-p* prompt :fresh t :details details)
                                 (y-or-n-p* prompt :fresh t :details details)))
                           (let ((job (make-program-fetch need path file)))
                             (tuatara.runtime:start-job-thread
                              job (tuatara.runtime:carry-settings '(*packages-directory*) #'fetch-program)
                              :name "tuatara program fetch")
                             (setf started t)
                             (tuatara.runtime:when-job-taken-in job #'let-go)
                             (message "Fetching ~a..." (need-version-name need)))
                           (progn
                             (pushnew path *programs-declined* :test #'string=)
                             (message "~a is not fetched; \\[package-fetch-program] asks again"
                                      (need-version-name need))))
                    (unless started (let-go))))))))))

(defun program-question-details (need path file)
  "What the question whether to fetch NEED's program shows beside it: what it is
for, where it comes from, FILE, what is checked, and where it is kept, PATH."
  (format nil "The package ~a needs ~a: it ~a.~%~%~
               From      ~a~%~
               SHA-256   ~a~%~
               Kept in   ~a~%~%~
               Once it is here the package runs it as you, on the files you use the package for: ~
               say yes when you trust who made the package.~%~%~
               It is kept only when its size and its sum are those the package gives. Nothing is ~
               installed in the system, and one you install yourself is used in its place.~
               ~@[~%~%To install it yourself instead: ~a.~]"
          (getf need :package) (tuatara.runtime:one-line (need-name need))
          (tuatara.runtime:one-line (princ-to-string (getf need :what))) (second file) (fourth file)
          (abbreviated-path (tuatara.io:parent-path path))
          (and (getf need :install) (tuatara.runtime:one-line (getf need :install)))))

(defun curl-command (address size)
  "The command that writes the file at ADDRESS, of SIZE octets, on its standard
output: over https alone, wherever the server sends it on to, none of your own
curl settings read; given up on when next to nothing comes for a minute."
  (list (or (tuatara.io:find-program "curl") (refuse "There is no program curl to fetch it with: install curl"))
        "--disable" "--silent" "--show-error" "--fail" "--globoff" "--location" "--max-redirs" "5"
        "--proto" "=https" "--proto-redir" "=https" "--tlsv1.2" "--max-filesize" (princ-to-string size)
        "--connect-timeout" "30" "--speed-limit" "1000" "--speed-time" "60" "--" address))

(defun fetch-program (job)
  "Fetch the program of JOB, a PROGRAM-FETCH, on its thread, and delete the
versions of it fetched before; refused when it cannot be had, is not the file the
package names or cannot be run where it is kept. One session fetches at a time,
and one that has come meanwhile is taken as it is."
  (let* ((path (program-fetch-path job))
         (version (tuatara.io:parent-path path))
         (directory (program-directory-made (tuatara.io:parent-path version)))
         (lock (or (tuatara.io:open-lock-file (tuatara.io:path-join directory "fetching.lock"))
                   (refuse "another Tuatara is fetching it"))))
    (unwind-protect
         (progn
           (unless (program-fetched-p job)
             (fetch-program-version job version))
           (dolist (old (own-entries directory :directory))
             (unless (tuatara.io:path-within-p path old)
               (ignoring-errors-reported ("deleting ~a" old) (delete-package-directory old)))))
      (sb-posix:close lock))))

(defun program-directory-made (directory)
  "DIRECTORY, where the versions of a program are kept, made when it is not there;
refused when a link leads it out of the packages directory, as versions are
deleted in it."
  (unless (tuatara.io:really-within-p directory (tuatara.io:native (packages-directory)))
    (refuse "~a leads out of the packages directory" (abbreviated-path directory)))
  (tuatara.io:ensure-private-directory directory))

(defun program-fetched-p (job)
  "True when the program JOB, a PROGRAM-FETCH, fetches is there, of the right size and sum."
  (destructuring-bind (size sum) (cddr (program-fetch-file job))
    (let* ((path (tuatara.io:find-program (program-fetch-path job)))
           (stamp (and path (tuatara.io:path-stamp path :follow nil))))
      (and stamp (eq :regular (tuatara.io:stamp-kind stamp)) (= size (tuatara.io:stamp-size stamp))
           (let ((got (file-sha256 path :cancel (tuatara.runtime:job-cancel job))))
             ;; stopped before the sum was taken says nothing against the file
             (tuatara.runtime:job-check-stop)
             (equal sum got))))))

(defun fetch-program-version (job version)
  "Fetch the program of JOB, a PROGRAM-FETCH, into the directory VERSION, made anew;
nothing of VERSION is left when that does not end well."
  (let* ((path (program-fetch-path job)) (size (third (program-fetch-file job)))
         (free (tuatara.io:free-octets (tuatara.io:parent-path version)))
         (kept nil))
    (when (and free (< free size))
      (refuse "it takes ~a, and ~a is free" (tuatara.text:octets-words size) (tuatara.text:octets-words free)))
    ;; what a fetch that did not end left
    (when (tuatara.io:path-kind (string-right-trim "/" version) :follow nil)
      (delete-package-directory (string-right-trim "/" version)))
    (tuatara.io:ensure-private-directory version)
    (unwind-protect
         (progn
           (tuatara.io:replace-file path (lambda (fd) (download-program job fd)) :mode #o500)
           (unless (tuatara.io:find-program path)
             (refuse "no program can be run from ~a, where it would be kept" (abbreviated-path version)))
           (setf kept t))
      (unless kept
        (ignoring-errors-reported ("deleting ~a" version) (delete-package-directory version))))))

(defun download-program (job fd)
  "Write the file JOB, a PROGRAM-FETCH, fetches to file descriptor (FD), summed as
it comes; refused unless it is of the size and the sum the package gives, no
more than that size ever written. What curl says is read as it comes, on a
thread of its own, so that neither waits on the other."
  (destructuring-bind (address size sum) (rest (program-fetch-file job))
    (tuatara.io:call-with-program
     (curl-command address size)
     (lambda (process)
       (let* ((from (sb-sys:fd-stream-fd (sb-ext:process-output process)))
              (listener (tuatara.runtime:make-guarded-thread
                         (lambda ()
                           (ignoring-errors-reported ("reading what curl says")
                             (tuatara.io:read-stream-octets (sb-ext:process-error process) :limit 4096 :drain t)))
                         :name "tuatara curl messages"))
              (came 0)
              (got (sum-source (lambda (buffer)
                                 (if (null buffer)
                                     0
                                     (let ((n (tuatara.io:read-fd-into from buffer :path address)))
                                       (when (> (incf came n) size)
                                         (refuse "~a is larger than the ~:d octets the package gives" address size))
                                       (tuatara.io:write-octets fd buffer :end n)
                                       n)))
                               (make-array (* 1024 1024) :element-type '(unsigned-byte 8))
                               :cancel (tuatara.runtime:job-cancel job) :done (program-fetch-done job))))
         (tuatara.runtime:job-check-stop)
         (tuatara.io:wait-for-program process)
         (let ((said (sb-thread:join-thread listener :default nil)))
           (unless (eql 0 (sb-ext:process-exit-code process))
             (refuse "~a" (or (and said (plusp (length said))
                                   (tuatara.runtime:one-line (tuatara.text:lenient-string said)))
                              (format nil "~a could not be fetched" address)))))
         (cond ((/= came size)
                (refuse "~a is ~:d octets, not the ~:d the package gives" address came size))
               ((string/= got sum)
                (refuse "~a is not the file the package names: its SHA-256 is ~a" address got)))))
     :job job :output :stream :error :stream)))

(defmethod tuatara.runtime:job-take-in ((job program-fetch))
  "Say that the program is fetched, or why it is not."
  (case (program-fetch-status job)
    (:done (message "~a is fetched and its sum is right: the package ~a can use it now"
                    (program-fetch-name job) (getf (program-fetch-need job) :package)))
    (:stopped (message "Fetching ~a was stopped; nothing is kept of it" (program-fetch-name job)))
    (t (message "~a was not fetched: ~a" (program-fetch-name job)
                (or (tuatara.runtime:job-error job) "it ended unexpectedly")))))

(define-command package-fetch-program (:cursors :once)
  "Fetch the program a loaded package runs, such as csvdt, when it is not here
and the package says where it is to be had, or the newer one when the one
fetched is behind. You are asked first, with its size, its address and where it
is kept; it is fetched in the background, and kept only when its size and its
SHA-256 sum are those the package gives. It goes in the package's own directory
in Tuatara's, not in the system, and \\[package-delete] deletes it with the
package. A program you installed yourself is always used first, and is never
replaced. With several to fetch, which one is asked."
  (let ((needs (loop for (nil . needs) in *package-needs*
                     append (remove-if-not #'need-to-fetch-p needs))))
    (if (null needs)
        (message "No program of a loaded package is to be fetched; \\[self-check] lists what each needs")
        (let ((name (if (rest needs)
                        (completing-read "Fetch the program: " (mapcar #'need-version-name needs) :require-match t)
                        (need-version-name (first needs)))))
          (ask-to-fetch-program (find name needs :key #'need-version-name :test #'string=))))))
