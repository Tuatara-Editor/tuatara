;;;; lisp/packages/programs.lisp --- The programs packages need of the system, and which version of each is here.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A package says what programs it runs (DECLARE-PACKAGE-NEEDS), and of one
;;;; it must have a version of, which: it is then run by its path from
;;;; PACKAGE-PROGRAM, which refuses one too old, and once the package is
;;;; updated you are told when the program is behind it. A program is asked
;;;; its version shut in, away from the editor's thread, once for each file.

(in-package #:tuatara.packages)

(defvar *package-needs* '()
  "What the packages loaded need of the system, each (NAME . NEEDS) as
DECLARE-PACKAGE-NEEDS keeps them; \\[check-health] lists them.")

(defparameter *package-need-options* '(:required :install :setting :oldest :newest)
  "What may be said of a program in DECLARE-PACKAGE-NEEDS.")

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
                         option version)))))

(defun declare-package-needs (&rest needs)
  "Say what the package being loaded needs of the system, for \\[check-health]
to list as found or missing, in a section of its own. Each of NEEDS is
\(PROGRAMS WHAT &key REQUIRED INSTALL SETTING OLDEST NEWEST): PROGRAMS the name
of a program, or a list of names of which any one will do; WHAT what the
package does with it; REQUIRED true when the package does not work without
it, else it is only suggested; INSTALL what to do when it is not found
\(\"install ImageMagick\").
SETTING is the symbol of the package's setting that names the program, by name
or by path, defined before this is called; PACKAGE-PROGRAM then gives its
path. OLDEST is the oldest version of it the package works with, a string
\(\"1.2.0\"), an older one refused; NEWEST the newest there was as the package
was released: one older is said to be behind, once the package has been
updated and by \\[check-health]. The version is read from what the program
prints for --version: the number after its name, else the first with a dot
in it. One that says none is let pass.
A second call replaces the first. Nothing is run as the package loads."
  (unless *loading-package-name* (refuse "declare-package-needs is for a package while it loads"))
  (loop for (programs nil . options) in needs
        do (check-package-need programs options))
  (setf *package-needs*
        (acons *loading-package-name*
               (loop for (programs what . options) in needs
                     collect (list* :programs programs :what what options))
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
    (multiple-value-bind (run shown) (shut-in-program path cancel)
      (multiple-value-bind (output outcome)
          (tuatara.io:sandbox-run run '("--version") :directories shown :cancel cancel
                                                     :seconds *program-version-seconds*
                                                     :memory *program-version-memory* :output-limit 65536)
        (values (and (member outcome '(:done :failed)) (version-in (tuatara.text:lenient-string output) name))
                (not (member outcome '(:unavailable :cancelled))))))))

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

(defun need-path (need)
  "The full path of the program NEED's :SETTING names, or NIL when it is not on
the PATH; refused, saying what is the matter, for a setting that holds no
name, a relative path or a path that leads to no program (USER-PROGRAM-PATH)."
  (let* ((setting (getf need :setting)) (name (symbol-value setting)))
    (unless (stringp name) (refuse "~(~a~) is ~s, not the name of a program" setting name))
    (user-program-path name :setting setting)))

(defun need-asks-version-p (need)
  "True when NEED says which versions of its program do (:OLDEST, :NEWEST)."
  (and (or (getf need :oldest) (getf need :newest)) t))

(defun package-need-state (need)
  "What is here of NEED, a need with a :SETTING (DECLARE-PACKAGE-NEEDS), as
three values: the program's path, or NIL (NEED-PATH, whose refusals it
gives); its version, or NIL when not known (PROGRAM-VERSION); and :OLD when
that is older than its :OLDEST, :BEHIND when it is only older than its
:NEWEST, :UNKNOWN when versions matter and it is not known, else NIL."
  (let* ((path (need-path need)) (asks (need-asks-version-p need))
         (version (and path asks (program-version path (need-name need)))))
    (values path version
            (cond ((not (and path asks)) nil)
                  ((null version) :unknown)
                  ((older-version-p version (getf need :oldest)) :old)
                  ((older-version-p version (getf need :newest)) :behind)))))

(defun package-need-words (package need path version state)
  "That the program at PATH, of VERSION, is older than NEED of PACKAGE asks,
STATE as PACKAGE-NEED-STATE gives it, and what to do; NIL when it is not."
  (let ((here (format nil "~a is ~a~@[: ~a~]" (abbreviated-path path) version (getf need :install))))
    (case state
      (:old (format nil "The package ~a needs ~a ~a or later, and ~a"
                    package (need-name need) (getf need :oldest) here))
      (:behind (format nil "The package ~a was released with ~a ~a, and ~a"
                       package (need-name need) (getf need :newest) here)))))

(defun package-program (setting)
  "The full path of the program the setting SETTING, a symbol, names, which the
package declared with it (DECLARE-PACKAGE-NEEDS, :SETTING). The command is
refused, saying what to do, when there is no such program, when the setting
holds a relative path or names no program (USER-PROGRAM-PATH), and when the
program is older than the :OLDEST the package declared. With an :OLDEST, on a
job's thread, its version is asked when it is not known, which may take some
seconds the first time; elsewhere it never waits, and a version not known is
let pass."
  (destructuring-bind (package . need)
      (or (loop for (name . needs) in *package-needs*
                for need = (find setting needs :key (lambda (need) (getf need :setting)))
                when need return (cons name need))
          (refuse "No package declared a program named by ~(~a~)" setting))
    (let ((path (or (need-path need)
                    (refuse "Cannot find ~a~@[: ~a~], or set ~(~a~) to its path"
                            (symbol-value setting) (getf need :install) setting))))
      (when (getf need :oldest)
        (multiple-value-bind (path version state) (package-need-state need)
          (when (eq state :old) (refuse "~a" (package-need-words package need path version state)))))
      path)))

(defun say-programs-behind (names &optional before)
  "Say which programs of the packages called NAMES are older than these ask
for, once they have been asked in the background; nothing when none is.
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
                                          (package-need-words name need path version state)))
                          when words collect words))
                  (lambda (words)
                    (when words
                      (apply #'message (concatenate 'string (if before (first before) "") "~@[~*. ~]~{~a~^. ~}")
                             (append (rest before) (list before words)))))))))
