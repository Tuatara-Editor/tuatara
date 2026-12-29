;;;; lisp/packages/loading.lisp --- Packages: compiled, checked against the names Tuatara has, loaded and forgotten.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; What is there is compiled into the cache once for each version of Tuatara, the
;;;; names a package uses are checked against those this Tuatara has, a package
;;;; defining a name of Tuatara's own is refused, and a package that fails to load
;;;; is taken back out.

(in-package #:tuatara.packages)

;;; Loading what is there

(defvar *tuatara-identity* nil
  "Which Tuatara compiles packages, once known (TUATARA-IDENTITY).")

(defun tuatara-identity ()
  "Which Tuatara this is, as far as compiled packages go: the moment the saved
executable was built, or, run from its sources, the newest of them; another
one compiles packages anew, as what they were compiled against may have
changed."
  (or *tuatara-identity*
      (setf *tuatara-identity*
            (format nil "~:[sources-~;built-~]~d" tuatara:*built-at*
                    (or tuatara:*built-at*
                        (let ((top (asdf:system-source-directory :tuatara)))
                          (loop for file in (append (directory (merge-pathnames "src/**/*.lisp" top))
                                                    (directory (merge-pathnames "lisp/**/*.lisp" top)))
                                maximize (or (file-write-date file) 0))))))))

(defun packages-compiled-directory ()
  "The directory in the cache that packages are compiled into, a directory for each
Steel Bank Common Lisp (SBCL) in it (PACKAGE-CACHE)."
  (format nil "~apackages/" (tuatara.io:native (tuatara.io:cache-directory))))

(defparameter *package-cache-unused-seconds* (* 7 24 3600)
  "How long the packages compiled for another Tuatara are kept unchanged
before they are deleted (PACKAGE-CACHE): another Tuatara may be running
from the same cache, as an installed one beside one run from its sources,
or tests of two source trees at once.")

(defvar *package-cache-looked-at* nil
  "The directory PACKAGE-CACHE gave the first time it was asked for in this
session, once it has looked after the caches beside it; NIL before.")

(defun package-cache ()
  "The directory packages are compiled into for this Tuatara and this Steel Bank
Common Lisp (SBCL). The first time it is asked for in a session, it is marked
as used now, and those of other Tuataras not marked so for
*PACKAGE-CACHE-UNUSED-SECONDS* are deleted in the background: another Tuatara
that loads its packages at least that often keeps its own. Asked for by the init
file, this is done once that is read (TUATARA.IO:WHEN-OWN-DIRECTORIES-FREE)."
  (let* ((sbcl (format nil "~a~a/" (packages-compiled-directory)
                       (tuatara.io:percent-encoded (lisp-implementation-version) :safe "._-")))
         (here (format nil "~a~a/" sbcl (tuatara-identity))))
    (when tuatara.io:*own-directories-held-back*
      (tuatara.io:when-own-directories-free 'package-cache #'package-cache)
      (return-from package-cache here))
    (unless (equal *package-cache-looked-at* here)
      (setf *package-cache-looked-at* here)
      (if (tuatara.io:path-kind (string-right-trim "/" here) :follow nil)
          (ignoring-errors-reported ("marking ~a as used" here) (tuatara.io:touch-path (string-right-trim "/" here)))
          ;; in nanoseconds from 1970, as stamps give times
          (let ((before (* (- (get-universal-time) (encode-universal-time 0 0 0 1 1 1970 0)
                              *package-cache-unused-seconds*)
                           1000000000)))
            (delete-package-directories-later
             (loop for (name nil nil own) in (tuatara.io:directory-entries sbcl)
                   for other = (tuatara.io:path-join sbcl name)
                   for stamp = (tuatara.io:path-stamp other :follow nil :failure nil)
                   when (and (member own '(:directory :regular)) stamp
                             (or (set-aside-p other) (< (tuatara.io:stamp-mtime stamp) before)))
                     collect other)))))
    here))

(defun package-cache-place (path)
  "Where what a package keeps at PATH, a file or a directory (its native name
ending in /), is compiled to: in the cache, by which Tuatara and which Steel
Bank Common Lisp (SBCL) compile it (PACKAGE-CACHE), in directories as its own
are, fetched/ for a package fetched and local/ for one of a directory of
yours."
  (let* ((native (tuatara.io:native path))
         (fetched (packages-directory :name-only t)))
    (concatenate 'string (package-cache)
                 (if (uiop:string-prefix-p fetched native)
                     (concatenate 'string "fetched/" (subseq native (length fetched)))
                     (concatenate 'string "local" native)))))

(defun package-fasl (file)
  "Where the compiled FILE of a package is kept (PACKAGE-CACHE-PLACE)."
  (concatenate 'string (package-cache-place file) ".fasl"))

(defvar *compiled-at-start* '()
  "The files of packages compiled as the init file is read, before anything may be
written in the cache, each (PLACE HELD FILE): HELD the compiled file, in memory,
PLACE where it is kept once it may be (KEEP-COMPILED-LATER), FILE its source.")

(defvar *start-directories* '()
  "The directories in memory the files of *COMPILED-AT-START* are in, each
\(BASE . DIRECTORY), BASE one of TUATARA.DEFAULTS:MEMORY-BASES.")

(defun keep-compiled-later ()
  "Put the files compiled as the init file was read (*COMPILED-AT-START*) in the
cache, in the background, for the next start: each with the names kept beside it
\(BESIDE-FASL) first, and none whose source has changed since. Where the cache may
not be written, as in evidence, they are compiled again each time."
  (let ((compiled (shiftf *compiled-at-start* '()))
        (directories (mapcar #'cdr (shiftf *start-directories* '()))))
    (tuatara.runtime:make-guarded-thread
     (lambda ()
       (unwind-protect
            (loop for (place held file) in compiled
                  do (ignoring-errors-reported ("keeping ~a" place)
                       (when (and (tuatara.io:path-kind held)
                                  (> (file-write-date (native-pathname held)) (file-write-date (native-pathname file))))
                         (tuatara.io:ensure-private-directory (tuatara.io:parent-path place))
                         (flet ((keep (from to)
                                  (tuatara.io:replace-file to (tuatara.io:file-octets from) :mode #o600)))
                           (dolist (kind '("needs" "defines"))
                             (keep (beside-fasl held kind) (beside-fasl place kind)))
                           (keep held place)))))
         (dolist (directory directories)
           (ignoring-errors-reported ("deleting ~a" directory) (delete-private-directory directory)))))
     :name "tuatara keeping compiled packages")))

(defun compiled-directory-of (directory)
  "The directory the files of what is kept in DIRECTORY, of the packages directory, are compiled into."
  (package-cache-place (tuatara.io:slash-ended (tuatara.io:native directory))))

(defun tuatara-user:package-file (name)
  "The path of the file NAME (\"helper.sh\") of the package being loaded, a
native name: in its directory, or the directory of the file being loaded when
no package is. A package names its own files so, as where it is loaded from
is the cache's."
  (tuatara.io:path-join (or *package-directory*
                            (and *load-truename*
                                 (make-pathname :name nil :type nil :version nil :defaults *load-truename*))
                            *default-pathname-defaults*)
                        name))

(defun native-pathname (name)
  "The pathname of the file or directory NAME, a native name (a pathname is
returned as it is), in which [, *, ? and \\ are only characters, for the
functions that take a pathname."
  (if (pathnamep name) name (uiop:parse-native-namestring name)))

(defun native-path-exists-p (name)
  "True when something is at NAME, a native name or a pathname, a symbolic link
followed, in which [, *, ? and \\ are only characters."
  (and (tuatara.io:path-kind (string-right-trim "/" (tuatara.io:native name))) t))

(defun compile-failure-words (report)
  "Why compiling a file failed, on one line, from REPORT, what the compiler
wrote, the error it caught (a reader error, an unclosed parenthesis, and the
line its form starts on); NIL when it names none."
  (let* ((report (tuatara.runtime:secrets-hidden report)) (at (search "caught ERROR:" report)))
    (when at
      (let* ((text (subseq report (+ at (length "caught ERROR:"))
                           (or (search "compilation unit" report :start2 at) (length report))))
             (text (cl-ppcre:regex-replace-all "(?m)^;" text ""))
             (text (cl-ppcre:regex-replace-all "#<[^>]*>" text "the file"))
             (text (string-trim " " (cl-ppcre:regex-replace-all "\\s+" text " "))))
        (and (plusp (length text)) (subseq text 0 (min 240 (length text))))))))

;;; Whether the names a package uses are all there

(defun undefined-name (warning)
  "The function or variable WARNING, one of the compiler's, says is defined
nowhere, as two values: :FUNCTION or :VARIABLE, and its name; NIL for any
other warning."
  (when (typep warning 'simple-condition)
    (let ((tail (member-if (lambda (x) (member x '(:function :variable))) (simple-condition-format-arguments warning))))
      (when (and (rest tail) (search "undefined" (princ-to-string warning)))
        (values (first tail) (second tail))))))

(defun needed-name (kind name)
  "The name NAME of the KIND (:FUNCTION, :SETF-FUNCTION, :VARIABLE, :CLASS or
:TYPE) a package's code uses without its definition, or defines, as kept
beside its compiled file: (KIND PACKAGE SYMBOL), the names of its symbol's
home package and of the symbol, KIND :SETF-FUNCTION for (setf NAME); NIL for
a symbol in no package."
  (let* ((setf-p (consp name))
         (symbol (if setf-p (second name) name))
         (home (and (symbolp symbol) (symbol-package symbol))))
    (and home (list (if setf-p :setf-function kind) (package-name home) (symbol-name symbol)))))

(defun needed-name-p (thing)
  "True when THING is a name as NEEDED-NAME makes it."
  (and (consp thing) (member (first thing) '(:function :setf-function :variable :class :type))
       (consp (rest thing)) (stringp (second thing))
       (consp (cddr thing)) (stringp (third thing)) (null (cdddr thing))))

(defun needed-name-symbol (needed)
  "The symbol NEEDED, as NEEDED-NAME makes it, names now; NIL when its
package or the symbol is not there."
  (let ((home (find-package (second needed))))
    (and home (find-symbol (third needed) home))))

(defun needed-name-present-p (needed)
  "True when the function, variable, class or type NEEDED (NEEDED-NAME) is
defined now."
  (let ((symbol (needed-name-symbol needed)))
    (and symbol
         (ecase (first needed)
           (:function (fboundp symbol))
           (:setf-function (fboundp (list 'setf symbol)))
           (:class (find-class symbol nil))
           (:type (member (sb-int:info :type :kind symbol) '(:primitive :defined :instance)))
           (:variable (or (boundp symbol)
                          (member (sb-int:info :variable :kind symbol) '(:special :global :constant :macro))))))))

(defparameter *defining-operators*
  '((:function defun defmacro defgeneric define-compiler-macro)
    (:setf-function defsetf define-setf-expander)
    (:variable defvar defparameter defconstant define-symbol-macro sb-ext:defglobal)
    (:class defclass define-condition defstruct)
    (:type deftype))
  "The operators of the forms that define a function, a place for SETF, a
variable, a class (a structure or a condition too) or a type, each list of
them after its KIND as NEEDED-NAME takes it; a method of a generic function is
not one.")

(defun core-names-defined (form)
  "The names of Tuatara's own (EDITOR-PACKAGE-P) that FORM defines as a
function, macro, generic function, variable, class or type
\(*DEFINING-OPERATORS*), and the functions a structure makes of its name and
slots, each as NEEDED-NAME makes it; NIL for any other form. Left out are a
name of any other Lisp package, a name of TUATARA-USER it does not export (a
file with no Lisp package of its own defines its names there) and a package's
setting (DEFINE-PACKAGE-SETTING). This finds a name taken by accident: a
package runs with all the editor's rights, and what makes it safe to load is
who signed it. Takes a time independent of FORM's size, but for a structure's
slots."
  (let ((kind (and (consp form) (symbolp (first form))
                   (loop for (kind . operators) in *defining-operators*
                         when (member (first form) operators) return kind))))
    (flet ((core-name (kind name)
             (let* ((symbol (if (and (consp name) (eq (first name) 'setf) (consp (rest name))) (second name) name))
                    (home (and (symbolp symbol) (symbol-package symbol))))
               (and home (editor-package-p home) (not (get symbol 'package-setting))
                    (or (not (eq home (find-package :tuatara-user)))
                        (eq :external (nth-value 1 (find-symbol (symbol-name symbol) home))))
                    (needed-name kind name)))))
      (when (and kind (consp (rest form)))
        (let ((name (second form)))
          (remove nil (cons (core-name kind (if (and (eq (first form) 'defstruct) (consp name)) (first name) name))
                            (and (eq (first form) 'defstruct)
                                 ;; a form that is no structure fails as it is expanded, said by the compiler
                                 (mapcar (lambda (made) (core-name :function made))
                                         (ignore-errors (tuatara.runtime:structure-function-names form)))))))))))

(defun beside-fasl (fasl type)
  "The file of TYPE kept beside the compiled file FASL: \"needs\", the names
its code uses without defining them (NEEDED-NAME); \"defines\", the names of
Tuatara's own its code defines (CORE-NAMES-DEFINED); \"refused\", for the first
file of a package refused for names this Tuatara lacks, its files as they
were then and those names, so that it is refused again before any of it
loads (REFUSE-AS-BEFORE)."
  (concatenate 'string (subseq fasl 0 (- (length fasl) (length "fasl"))) type))

(defun read-kept-names (fasl type)
  "The names kept beside the compiled file FASL as TYPE (BESIDE-FASL), each
as NEEDED-NAME makes it, and true as a second value; NIL when none are kept
or what is kept is not such a list."
  (multiple-value-bind (kept read) (read-kept-list (beside-fasl fasl type))
    (when (and read (handler-case (every #'needed-name-p kept) (type-error () nil)))
      (values kept t))))

(defun write-kept-list (file list)
  "Write LIST, of keywords, strings, numbers and lists of them, to FILE, which
only you may read."
  (tuatara.io:write-private-file file (with-standard-io-syntax
                                        (let ((*print-readably* nil)) (prin1-to-string list)))))

(defun read-kept-list (file)
  "The list WRITE-KEPT-LIST wrote to FILE, nothing in it evaluated, and true
as a second value; NIL when there is none or it cannot be read."
  (let ((text (ignoring-errors-reported ("reading ~a" file)
                (and (tuatara.io:path-kind file) (tuatara.io:file-text file)))))
    (when text
      (handling-errors-reported ("reading ~a" file)
          (with-standard-io-syntax
            (let* ((*read-eval* nil)
                   (*package* (find-package :common-lisp))
                   (list (read-from-string text)))
              (and (listp list) (values list t))))
        (error () nil)))))

(defvar *package-check* nil
  "While a package loads, what is gathered to see that every name its code
uses is there (a PACKAGE-CHECK); NIL otherwise.")

(defvar *loading-package-name* nil
  "The name of the package its load-package is loading, whose names are
checked (LOAD-PACKAGE-FILE); NIL when a file is loaded by itself.")

(define-record (package-check (:constructor make-package-check (name refusal)) (:copier nil))
  "What is gathered while the package NAME loads: the Lisp packages there
before it, the names its files use without defining them (NEEDS), and the
files loaded, each (FILE . WRITE-DATE) (SOURCES); REFUSAL is the file its
refusal is kept in (BESIDE-FASL). BEGUN turns true as the first of its
compiled files begins to load."
  (name "" :read-only t :documentation "The name of the package being checked.")
  (refusal nil :read-only t :documentation "The file the package's refusal is kept in.")
  (before (list-all-packages) :read-only t :documentation "The Lisp packages there before the package began to load.")
  (needs '() :documentation "The names the package's files use without defining them.")
  (sources '() :documentation "The package's files loaded, each (FILE . WRITE-DATE).")
  (begun nil :documentation "True once a compiled file of the package has begun to load."))

(define-condition package-refused (error)
  ((name :initarg :name :reader package-refused-name)
   (names :initarg :names :reader package-refused-names))
  (:documentation "Signalled when the package NAME is refused for NAMES, a list of names in
words: nothing of it stays loaded."))

(define-condition package-lacks-names (package-refused) ()
  (:report (lambda (condition stream)
             (format stream "~a needs names this Tuatara lacks: ~{~a~^, ~}; update the package (~a) or Tuatara"
                     (package-refused-name condition) (package-refused-names condition)
                     (substitute-command-keys "\\[package-update]"))))
  (:documentation "Signalled when the package NAME uses functions or variables, NAMES in
words, that this Tuatara does not have: it is not loaded."))

(define-condition package-defines-core-names (package-refused)
  ((file :initarg :file :reader package-defines-core-names-file))
  (:report (lambda (condition stream)
             (format stream "The package ~a is refused: ~a defines ~{~a~^, ~}, Tuatara's own; update the package (~a)"
                     (package-refused-name condition) (package-defines-core-names-file condition)
                     (package-refused-names condition) (substitute-command-keys "\\[package-update]"))))
  (:documentation "Signalled when the file FILE of the package NAME defines functions, macros,
variables, classes or types of Tuatara's own, NAMES in words, which would
replace Tuatara's: it is not loaded."))

(setf (documentation 'package-refused-name 'function) "The name of the package refused."
      (documentation 'package-refused-names 'function) "The names it is refused for, in words."
      (documentation 'package-defines-core-names-file 'function)
      "The file of the package that defines names of Tuatara's own.")

(defun package-check-own (check)
  "The Lisp packages of the package CHECK is about: those made since it began
to load, and the one of its name when it had loaded before."
  (let ((own (set-difference (list-all-packages) (package-check-before check)))
        (named (find-package (string-upcase (package-check-name check)))))
    (when (and named (package-loaded-p (package-check-name check)))
      (pushnew named own))
    own))

(defun outside-name-p (needed check own)
  "True when NEEDED (NEEDED-NAME) is a name of a Lisp package that was there
before the package CHECK is about began to load, and not one of OWN, its own
\(PACKAGE-CHECK-OWN): none of its files to come can define it."
  (let ((home (find-package (second needed))))
    (and home
         (member home (package-check-before check))
         (not (member home own)))))

(defun needed-name-words (needed own)
  "NEEDED (NEEDED-NAME) in words: its symbol's name, after its package's name
when that is not one of OWN, the package's own Lisp packages."
  (let* ((home (find-package (second needed)))
         (name (string-downcase (third needed)))
         (word (if (and home (member home own))
                   name
                   (format nil "~(~a~)~:[::~;:~]~a" (second needed)
                           (and home (eq (nth-value 1 (find-symbol (third needed) home)) :external))
                           name))))
    (if (eq (first needed) :setf-function) (format nil "(setf ~a)" word) word)))

(defun forget-package-code (own &optional directory)
  "Take out of Tuatara what the code of the Lisp packages OWN, loaded from
DIRECTORY when given, put there, and delete them. Their jobs running, of their
own kinds, are asked to stop. Their modes go, a buffer in one of them put in
the mode its file calls for, or fundamental-mode. Their commands go, and those
whose function is theirs. The keys bound to their commands go, with their
labels. The places they gave commands to run in (COMMANDS-FOR-MODE) go,
Tuatara's own among them. Their ways of showing text (DEFINE-DISPLAY-TOGGLE)
go, and so does what they added to read entries of *EVIDENCE-DIRECTORIES*
\(ADD-EVIDENCE-READER). Their functions on the lists of functions Tuatara calls (*FILE-VIEWS*,
*TICK-FUNCTIONS* and the rest) go, and so do the hooks they added to modes
\(ADD-MODE-HOOK) and their methods of Tuatara's generic functions. Their
settings are settings no more, their values kept for when they load again.
Their faces stay, doing nothing. A function is theirs when one of their
symbols names it, or it was made in one of their functions or by a file of
DIRECTORY."
  (when own
    (labels ((own-p (name)
               (typecase name
                 (null nil)
                 (symbol (and (member (symbol-package name) own) t))
                 (string (and directory (tuatara.io:path-within-p name directory)))
                 (cons (or (own-p (car name)) (own-p (cdr name))))))
             (theirs-p (thing)
               ;; a function made within another is named (LAMBDA (...) :IN NAME-OR-FILE)
               (cond ((functionp thing) (own-p (nth-value 2 (function-lambda-expression thing))))
                     ((symbolp thing) (own-p thing)))))
      (dolist (job tuatara.runtime:*jobs*)
        (when (and (tuatara.runtime:job-running-p job) (theirs-p (type-of job)))
          (tuatara.runtime:job-stop job)))
      (let ((modes (remove-if-not #'theirs-p (mode-names))))
        (mapc #'forget-major-mode modes)
        (dolist (buffer (buffer-list))
          (when (member (type-of (buffer-major-mode buffer)) modes)
            (set-auto-mode buffer))))
      (loop for name being the hash-keys of tuatara.command:*commands* using (hash-value function)
            when (or (theirs-p name) (theirs-p function))
            collect name into gone
            finally (mapc #'tuatara.command:forget-command gone))
      (dolist (command (loop for name being the hash-keys of *mode-commands* collect name))
        (let ((kept (and (not (theirs-p command)) (remove-if #'theirs-p (gethash command *mode-commands*) :key #'car))))
          (if kept
              (setf (gethash command *mode-commands*) kept)
              (remhash command *mode-commands*))))
      (dolist (mode (mode-names))
        (unbind-commands-if #'theirs-p (mode-keymap mode))
        (let ((info (find-mode mode)))
          (setf (mode-info-hooks info) (remove-if #'theirs-p (mode-info-hooks info)))))
      (when *global-keymap* (unbind-commands-if #'theirs-p *global-keymap*))
      (setf *display-toggles* (remove-if #'theirs-p *display-toggles* :key #'display-toggle-name))
      (do-external-symbols (name :tuatara)
        (when (and (boundp name) (not (constantp name)))
          (let ((value (symbol-value name)))
            (when (and (consp value) (handler-case (list-length value) (type-error () nil)) (some #'theirs-p value))
              (setf (symbol-value name) (remove-if #'theirs-p value))))))
      (let ((names (mapcar #'package-name own))
            (settings '()))
        (do-external-symbols (symbol :tuatara-user)
          (when (member (get symbol 'package-setting) names :test #'equal)
            (push symbol settings)))
        (dolist (symbol settings)
          (remprop symbol 'package-setting)
          (unexport symbol :tuatara-user)))
      (dolist (package own)
        (do-symbols (symbol package)
          (let ((class (and (eq (symbol-package symbol) package) (find-class symbol nil))))
            (when class
              (dolist (method (copy-list (sb-mop:specializer-direct-methods class)))
                (remove-method (sb-mop:method-generic-function method) method)))))))
    (dolist (package own)
      (dolist (user (package-used-by-list package))
        (unuse-package package user))
      (delete-package package))))

(defun take-out-failed-load (check)
  "Take out what of the package CHECK is about loaded before its loading
failed, was stopped or was refused (FORGET-PACKAGE-CODE), and return true,
when no version of it ran before. When one did, nothing is taken out, since
that would take the running version's code with it, and NIL is returned:
the running version goes on whole when nothing of the new one had begun to
load, else the package is marked as running parts of both (*PACKAGES-MIXED*)."
  (let ((name (package-check-name check)))
    (cond ((not (package-loaded-p name))
           (forget-package-code (package-check-own check) (package-directory-native))
           t)
          ((package-check-begun check)
           (pushnew name *packages-mixed* :test #'string=)
           nil))))

(defun take-out-refused (check)
  "Take out what loaded of the package CHECK is about, refused, and count it
as loaded no more (TAKE-OUT-FAILED-LOAD)."
  (when (take-out-failed-load check)
    (setf *loaded-packages* (remove (package-check-name check) *loaded-packages* :test #'string=))))

(defun refuse-package (check needed)
  "Refuse the package CHECK is about, for the names NEEDED (NEEDED-NAME) it
uses that are not there: its files and those names kept to refuse it again
before it loads (BESIDE-FASL), what of it loaded taken out
\(FORGET-PACKAGE-CODE), and a PACKAGE-LACKS-NAMES error signalled. Nothing is
refused while a package is compiled apart (*PACKAGE-COMPILING* :APART), where
names the editor has may be missing: the editor refuses it as it loads."
  (when (member *package-compiling* '(:apart :apart-said))
    (return-from refuse-package nil))
  (let* ((own (package-check-own check))
         (words (sort (remove-duplicates (mapcar (lambda (n) (needed-name-words n own)) needed) :test #'string=)
                      #'string<)))
    (when (and (package-check-refusal check) (package-check-sources check))
      (let ((file (package-check-refusal check))
            (kept (list :sources (package-check-sources check) :needs needed)))
        (tuatara.io:when-own-directories-free
         file (lambda ()
                (ignoring-errors-reported ("writing ~a" file)
                  (tuatara.io:ensure-private-directory (tuatara.io:parent-path file))
                  (write-kept-list file kept))))))
    (tuatara.runtime:debug-report :package "~a refused, its code using names this Tuatara lacks: ~{~a~^, ~}"
                                  (package-check-name check) words)
    (take-out-refused check)
    (error 'package-lacks-names :name (package-check-name check) :names words)))

(defun refuse-core-definitions (check file defined)
  "Refuse the package CHECK is about before its FILE loads, for DEFINED, the
names of Tuatara's own its code defines (CORE-NAMES-DEFINED): what of it
loaded is taken out (TAKE-OUT-REFUSED) and a PACKAGE-DEFINES-CORE-NAMES error
signalled, so that no function, variable, class or type of Tuatara's is replaced.
Nothing is refused while a package is compiled apart (REFUSE-PACKAGE)."
  (unless (member *package-compiling* '(:apart :apart-said))
    (let ((words (sort (remove-duplicates (mapcar (lambda (n) (needed-name-words n '())) defined) :test #'string=)
                       #'string<))
          (where (abbreviated-path (tuatara.io:native file))))
      (tuatara.runtime:debug-report :package "~a refused, ~a defining names of Tuatara's own: ~{~a~^, ~}"
                                    (package-check-name check) where words)
      (take-out-refused check)
      (error 'package-defines-core-names :name (package-check-name check) :file where :names words))))

(defun delete-if-there (path)
  "Delete the file at PATH, one Tuatara made for its packages, when it is there; a
failure is said in the debug log alone."
  (ignoring-errors-reported ("deleting ~a" path) (tuatara.io:remove-file-if-there path)))

(defun refuse-as-before (check)
  "Refuse at once the package CHECK is about when it was refused for names
this Tuatara lacks (BESIDE-FASL), its files are as they were then and those
names are not there still; else forget that it was. Not while a package is
compiled apart (REFUSE-PACKAGE)."
  (let ((file (and (not (member *package-compiling* '(:apart :apart-said))) (package-check-refusal check))))
    (multiple-value-bind (kept read) (and file (read-kept-list file))
      (when read
        (let* ((needs (handler-case (getf kept :needs) (type-error () nil)))
               (sources (handler-case (getf kept :sources) (type-error () nil)))
               (missing (and (listp needs) (remove-if #'needed-name-present-p (remove-if-not #'needed-name-p needs))))
               (kept-at (or (ignoring-errors-reported ("reading the time of ~a" file)
                              (file-write-date (native-pathname file)))
                            0)))
          ;; file times are whole seconds: a file of the refusal's second may have changed after it
          (if (and missing (consp sources) (handler-case (list-length sources) (type-error () nil))
                   (every (lambda (source)
                            (and (consp source) (stringp (car source)) (integerp (cdr source))
                                 (eql (ignoring-errors-reported ("reading the time of ~a" (car source))
                                                                (file-write-date (native-pathname (car source))))
                                      (cdr source))
                                 (< (cdr source) kept-at)))
                          sources))
              (refuse-package check missing)
              (tuatara.io:when-own-directories-free
               file (lambda () (delete-if-there file)))))))))

(defun leaving-out-core-definitions (note)
  "A function for *MACROEXPAND-HOOK* that puts nothing in the place of a form
defining names of Tuatara's own (CORE-NAMES-DEFINED), NOTE called with them, and
expands any other as the one in force does."
  (let ((expand *macroexpand-hook*))
    (lambda (expander form environment)
      (let ((names (core-names-defined form)))
        (cond (names (funcall note names)
                     '(progn))
              (t (funcall expand expander form environment)))))))

(defun compile-package-file (file fasl)
  "Compile FILE, of a package, into FASL, and keep beside it the names its
code uses without defining them and the names of Tuatara's own it defines
\(BESIDE-FASL), which it returns as two values. Each form defining a name is
looked at as its macros are expanded (CORE-NAMES-DEFINED), a constant time
for each; one defining a name of Tuatara's own is left out of FASL. Its
other warnings are said in *Messages*, the first of them; a file that cannot
be compiled at all is an error saying why (an unclosed parenthesis, where).
Where it may be compiled is *PACKAGE-COMPILING*'s (NOTE-PACKAGE-COMPILING).
FASL is written whole or not at all: compiled under another name beside it
and renamed over it, after the names it needs are kept, so that a load
reading it meanwhile (another process compiling the package, one stopped)
finds the old one or the new, and the new one's names with it."
  (let ((*package* (find-package :tuatara-user))
        (said '())
        (needed '())
        (defined '())
        (report (make-string-output-stream))
        (temporary (format nil "~a.~d.~a.new" fasl (sb-posix:getpid) (tuatara.io:random-name))))
    (tuatara.io:check-writing temporary "compile to")
    (unwind-protect
         (let ((output (handler-bind ((warning (lambda (w)
                                                 (multiple-value-bind (kind name) (undefined-name w)
                                                   (cond (kind (let ((entry (needed-name kind name)))
                                                                 (when entry (pushnew entry needed :test #'equal))))
                                                         ((not (typep w 'style-warning)) (push (princ-to-string w)
                                                                                               said))))
                                                 (muffle-warning w))))
                         (let ((*error-output* report)
                               ;; a definition of a name of Tuatara's is kept out of the compiled
                               ;; file, so that it replaces nothing as it compiles nor as it loads
                               (*macroexpand-hook* (leaving-out-core-definitions
                                                    (lambda (names)
                                                      (setf defined (union names defined :test #'equal))))))
                           (note-package-compiling file)
                           ;; a compilation unit of its own: what it finds undefined is said at its end
                           (with-compilation-unit (:override t)
                             (compile-file (native-pathname file) :output-file (native-pathname temporary)
                                                                  :verbose nil :print nil))))))
           (unless output
             (refuse "~a could not be compiled~@[: ~a~]" (abbreviated-path (tuatara.io:native file))
                     (or (compile-failure-words (get-output-stream-string report)) (first said))))
           ;; the names first: a fasl is never there before the names it needs
           (write-kept-list (beside-fasl fasl "needs") needed)
           (write-kept-list (beside-fasl fasl "defines") defined)
           (tuatara.io:rename-path (tuatara.io:native output) fasl :replace t)
           (when said
             (log-message (format nil "~a compiled with ~d warning~:p: ~a" (abbreviated-path (tuatara.io:native file))
                                  (length said) (first (last said)))))
           (values needed defined))
      (when (tuatara.io:path-kind temporary)
        (delete-if-there temporary)))))

(defun compile-in-memory (place file)
  "Compile FILE, of a package, in memory, as nothing may be written in the cache
yet, to be put in PLACE there once something may be (KEEP-COMPILED-LATER): in the
first of TUATARA.DEFAULTS:MEMORY-BASES it can be written in. Three values: the two
of COMPILE-PACKAGE-FILE, and the compiled file, or NIL when it can be written in
none of them."
  (dolist (base (memory-bases) (values '() '() nil))
    (handling-errors-reported ("compiling ~a in ~a" file base)
        (let* ((directory (cdr (or (assoc base *start-directories* :test #'string=)
                                   (first (push (cons base (new-memory-directory base)) *start-directories*)))))
               (held (format nil "~a~d-~a" directory (length *compiled-at-start*) (tuatara.io:native-file-name place))))
          (tuatara.io:when-own-directories-free 'compiled-at-start #'keep-compiled-later)
          (multiple-value-bind (needed defined) (compile-package-file file held)
            (push (list place held (tuatara.io:native file)) *compiled-at-start*)
            (return (values needed defined held))))
      ;; no room there, or nothing to be written: the next is tried
      ((or stream-error file-error sb-posix:syscall-error tuatara.io:file-system-error) () nil))))

(defun compile-for-loading (place file)
  "Compile FILE, of a package, into PLACE in the cache, or in memory while nothing
may be written there (COMPILE-IN-MEMORY, whose three values these are)."
  (cond ((and tuatara.io:*own-directories-held-back* (tuatara.io:own-directories-still-held-p))
         (compile-in-memory place file))
        (t (tuatara.io:ensure-private-directory (tuatara.io:parent-path place))
           (multiple-value-bind (needed defined) (compile-package-file file place)
             (values needed defined place)))))

(defun load-package-source (file check)
  "Load FILE, of a package, as it is, there being nowhere to compile it, and say so:
each of its forms is compiled as it is come to. One defining a name of Tuatara's
own is left out, or refused with CHECK (REFUSE-CORE-DEFINITIONS)."
  (message "~a is loaded without being kept compiled: there is no room for it in memory"
           (abbreviated-path (tuatara.io:native file)))
  (let ((*macroexpand-hook* (leaving-out-core-definitions
                             (lambda (names) (when check (refuse-core-definitions check file names))))))
    (handler-bind ((warning #'muffle-warning))
      (load (native-pathname file)))))

(defvar *package-load-stop* nil
  "While a package loads in the background (START-PACKAGE-LOAD), a cons whose
car turns true when the loading is asked to stop: it stops before the next
file of the package (LOAD-CHECKED-FILE); NIL otherwise.")

(define-condition package-load-stopped (error)
  ((name :initarg :name :reader package-load-stopped-name))
  (:report (lambda (condition stream)
             (format stream
                     "The package ~a is half loaded; restart Tuatara before using it (its commands are taken out)"
                     (package-load-stopped-name condition))))
  (:documentation "Signalled when the loading of the package NAME was stopped between two of
its files: what of it loaded is taken out (FORGET-PACKAGE-CODE), its
functions left behind until Tuatara starts again."))

(setf (documentation 'package-load-stopped-name 'function) "The name of the package stopped as it loaded.")

(define-condition package-needs-restart (error)
  ((name :initarg :name :reader package-needs-restart-name)
   (structures :initarg :structures :reader package-needs-restart-structures))
  (:report (lambda (condition stream)
             (format stream "The new version of the package ~a loads at the next start: its structures ~{~a~^, ~} ~
                             are laid out otherwise than in the version running now"
                     (package-needs-restart-name condition) (package-needs-restart-structures condition))))
  (:documentation "Signalled when a new version of the package NAME cannot be loaded over the
one running: it defines STRUCTURES, a list of their names, laid out otherwise.
Nothing of it is loaded, the version running now goes on, and the new one is
loaded at the next start."))

(setf (documentation 'package-needs-restart-name 'function) "The name of the package that loads at the next start."
      (documentation 'package-needs-restart-structures 'function)
      "The names of the structures the new version of the package lays out otherwise.")

(defun load-checked-file (file check)
  "Compile FILE when it has changed since (COMPILE-PACKAGE-FILE) and load it.
With CHECK, the names its code uses without defining them are added to it,
and it is refused before it loads when one of them is another's and not
there (OUTSIDE-NAME-P), or when it defines a name of Tuatara's own
\(REFUSE-CORE-DEFINITIONS). A PACKAGE-LOAD-STOPPED, nothing of FILE loaded, once
the loading was asked to stop (*PACKAGE-LOAD-STOP*)."
  (when (and *package-load-stop* (car *package-load-stop*) *loading-package-name*)
    (error 'package-load-stopped :name *loading-package-name*))
  (let* ((place (package-fasl file))
         ;; one compiled a moment ago, the init file loading it again
         (fasl (or (second (assoc place *compiled-at-start* :test #'string=)) place)))
    (multiple-value-bind (needed defined)
        (multiple-value-bind (needs needs-kept) (read-kept-names fasl "needs")
          (multiple-value-bind (defines defines-kept) (read-kept-names fasl "defines")
            ;; file times are whole seconds: a fasl of the same second as its file may
            ;; be older than the file's last change, and is made again, unless it was
            ;; just made apart for this very load (made again at the next one)
            (if (and needs-kept defines-kept
                     (tuatara.io:path-kind fasl)
                     (funcall (if (member *package-compiling* '(:refused :sandbox)) #'>= #'>)
                              (file-write-date (native-pathname fasl))
                              (file-write-date (native-pathname file))))
                (values needs defines)
                (multiple-value-bind (needed defined made) (compile-for-loading place file)
                  (setf fasl made)
                  (values needed defined)))))
      (when check
        (push (cons file (file-write-date (native-pathname file))) (package-check-sources check))
        (when defined (refuse-core-definitions check file defined))
        (when needed
          (let* ((own (package-check-own check))
                 (missing (remove-if (lambda (n) (or (not (outside-name-p n check own)) (needed-name-present-p n)))
                                     needed)))
            (when missing (refuse-package check missing))))
        (setf (package-check-needs check) (union needed (package-check-needs check) :test #'equal)))
      (let ((*package* (find-package :tuatara-user))
            (*package-directory* (make-pathname :name nil :type nil :version nil :defaults (native-pathname file))))
        (when check (setf (package-check-begun check) t))
        (if fasl (load (native-pathname fasl)) (load-package-source file check))))))

(defun tuatara-user:load-package-file (name)
  "Compile, when it has changed since, and load the file NAME (\"example.lisp\")
of the package being loaded, or of the directory of the file being loaded: a
package's entry loads its other files so. Compiled into the cache once, a
package loads in a few milliseconds at the next start; meanwhile
PACKAGE-FILE names its files from its own directory. Its warnings are said in
*Messages*, the first of them; a file that cannot be compiled at all is an
error saying why (an unclosed parenthesis, where).

Every function and variable a package's code uses must be there once all of
its files have loaded, Tuatara's above all: a package load-package loads
that uses a name this Tuatara lacks is refused, with an error naming them,
and what of it loaded is taken out again. A name of Tuatara's or of another
library is looked for before the file using it loads; a package refused is
refused again before any of it loads, until its files or Tuatara change. A
package whose loading fails or is stopped part of the way has what of it
loaded taken out again too.

A package loaded while the editor runs is first compiled in a process of
its own, Tuatara run again without a window or a buffer shown, where its
files load as they are compiled; then they are loaded in the editor, the
editor waiting meanwhile, *EDITOR* the editor's. So the code a package runs
as it loads runs twice, once there with no editor: it defines, binds keys
and adds to lists, and leaves to its commands anything that needs the
editor, a buffer, or changes outside Tuatara (files written, programs
started). Where it fails there, the package is compiled as it loads in the
editor instead."
  (let ((file (tuatara-user:package-file name)))
    (unless (tuatara.io:path-kind file) (refuse "The package has no file ~a" (abbreviated-path file)))
    (if (or *package-check* (not *loading-package-name*))
        (load-checked-file file *package-check*)
        (let* ((check (make-package-check *loading-package-name* (beside-fasl (package-fasl file) "refused")))
               (*package-check* check))
          (refuse-as-before check)
          ;; failed or stopped between its files: what of it loaded taken out again
          (let ((loaded nil))
            (unwind-protect (progn (load-checked-file file check) (setf loaded t))
              (unless loaded (take-out-failed-load check))))
          (let ((missing (remove-if #'needed-name-present-p (package-check-needs check))))
            (when missing (refuse-package check missing)))
          (let* ((name (package-check-name check))
                 (own (union (package-check-own check) (cdr (assoc name *package-code* :test #'string=)))))
            (setf *package-code* (acons name own (alist-without name *package-code*))))))
    file))

(defvar *loaded-package-directories* '()
  "The directory each package loaded this session was loaded from, each (NAME
DIRECTORY FILE), FILE its entry when named, the one loaded last first: never
deleted while the editor runs.")

(defun load-package-for-test (name directory &key (tests t))
  "Load the package NAME from DIRECTORY as load-package loads one fetched
anew: each of its files compiled afresh, its names checked; then, with TESTS
\(as standard), DIRECTORY's test.lisp, its tests, when there is one. For a
package repository's tests, or its manual, made against a Tuatara source tree.
NIL when it loaded; else why Tuatara refused it, a string: it uses a name this
Tuatara lacks, or defines one of Tuatara's own. It is counted among the
packages loaded from their directory (*LOADED-PACKAGE-DIRECTORIES*), so that
its functions can be run shut in (SANDBOX-CALL)."
  (dolist (file (own-entries directory :regular))
    (when (uiop:string-suffix-p file ".lisp")
      (delete-if-there (package-fasl file))))
  (handler-case
      (let ((*package-directory* directory)
            (*loading-package-name* name))
        (tuatara-user:load-package-file (concatenate 'string name ".lisp"))
        (setf *loaded-package-directories*
              (cons (list name (tuatara.io:native directory) nil)
                    (remove name *loaded-package-directories* :key #'first :test #'string=)))
        (let ((file (tuatara.io:path-join directory "test.lisp")))
          (when (and tests (tuatara.io:path-kind file)) (load (native-pathname file))))
        nil)
    (package-refused (refusal) (princ-to-string refusal))))

(defun claim-package-setting (name owner)
  "The symbol of the setting NAME (a string) of the package whose Lisp package
is OWNER: in TUATARA-USER, exported, so that an init file names it as it
names Tuatara's own, and made OWNER's in place of a symbol of that name of
its own. An error when NAME does not begin with OWNER's name (*NAME-), or is
already a setting of Tuatara or of another package."
  (let ((prefix (format nil "*~a-" (package-name owner))))
    (unless (and (> (length name) (length prefix)) (string= prefix name :end2 (length prefix)))
      (refuse "A setting of the package ~(~a~) is named ~(~a~)...*, not ~(~a~)" (package-name owner) prefix name))
    (multiple-value-bind (symbol status) (find-symbol name :tuatara-user)
      (when (and status (not (eq status :internal))
                 (not (equal (get symbol 'package-setting) (package-name owner))))
        (refuse "~(~a~) is already a setting of ~a" name
                (let ((other (get symbol 'package-setting))) (if other (format nil "the package ~(~a~)" other)
                                                                 "Tuatara"))))
      (let ((symbol (or symbol (intern name :tuatara-user)))
            (own (find-symbol name owner)))
        (setf (get symbol 'package-setting) (package-name owner))
        (export symbol :tuatara-user)
        (unless (eq own symbol)
          (when (and own (eq (symbol-package own) owner)) (unintern own owner))
          (import symbol owner))
        symbol))))

(defmacro define-package-setting (name value documentation &key values secret)
  "Define NAME, a setting of the package being loaded, with VALUE unless an
init file set it first, and DOCUMENTATION: in TUATARA-USER, where an init file
sets it by that name, and NAME in the package's own code
\(CLAIM-PACKAGE-SETTING). Its name begins with the package's (*facematch-).
VALUES describes the values it takes, as Tuatara's own settings do
\(DEFINE-SETTING): boolean, (member :left :right), (integer 0 *), string,
directory, (list-of string), (or (member nil) string) or words. Help and the
manual show them, and \\[self-check] says when the setting holds another.
SECRET T marks a setting holding a password, a token or a key: help and
messages then say only whether it is set. For a variable of the package that
is no setting, see MARK-SECRET.
It comes before the package's code that reads it, at the top of its file: a
name read before it is defined is the package's own, not the setting."
  (let ((owner (package-name *package*)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (claim-package-setting ,(symbol-name name) (find-package ,owner)))
       (define-setting ,(claim-package-setting (symbol-name name) *package*) ,value ,documentation
                       :values ,values :secret ,secret))))

(defun package-entry (directory name file)
  "The file a package called NAME in DIRECTORY is loaded by: FILE when given,
else NAME.lisp, else load.lisp; NIL when there is none."
  (some (lambda (entry) (and entry (tuatara.io:path-kind (tuatara.io:path-join directory entry)) entry))
        (list file (concatenate 'string name ".lisp") "load.lisp")))

;;; The version of Tuatara a package needs

(defparameter *package-header-octets* 16384
  "How much of a package's entry file is read for the version of Tuatara it
needs: the comment lines at its top.")

(defparameter *needed-version-scanner*
  (cl-ppcre:create-scanner (concatenate 'string "(?i)^;+\\s*Needs:\\s*Tuatara\\s+([0-9]+(?:\\.[0-9]+){0,3})"
                                        "(?:\\s+or\\s+later)?\\s*\\.?$"))
  "What matches a comment line of a package's entry file saying the version of
Tuatara it needs (NEEDED-VERSION-IN), the version its one group.")

(defun needed-version-in (text)
  "The version of Tuatara the start of a package's entry file, TEXT, says it
needs, as a string, a line of the comments at its top that reads
\";;;; Needs: Tuatara 0.91.0\" (any number of semicolons, \"or later\" after
it allowed); NIL when there is none."
  (loop for start = 0 then (1+ end)
        for end = (or (position #\Newline text :start start) (length text))
        for trimmed = (string-trim '(#\Space #\Tab #\Return) (subseq text start end))
        while (or (zerop (length trimmed)) (char= (char trimmed 0) #\;))
        do (let ((found (nth-value 1 (cl-ppcre:scan-to-strings *needed-version-scanner* trimmed))))
             (when found (return (aref found 0))))
        until (= end (length text))))

(defun package-needed-version (directory name file)
  "The version of Tuatara the package NAME in DIRECTORY says it needs in its
entry file's header (NEEDED-VERSION-IN), read and never run; NIL when it
says none, or has no entry."
  (let ((entry (package-entry directory name file)))
    (when entry
      (let ((octets (ignoring-errors-reported ("reading the header of ~a" entry)
                      (tuatara.io:call-with-file (tuatara.io:path-join directory entry)
                                                 (lambda (fd path size)
                                                   (tuatara.io:read-fd-start fd path size *package-header-octets*))))))
        (and octets (needed-version-in (tuatara.text:lenient-string octets)))))))

(defun tuatara-fits-p (needed)
  "True when this Tuatara is the version NEEDED or later, each number
compared in turn, one left out counted 0; true too when this one's version
is not known."
  (let ((have (tuatara.text:software-version-numbers (tuatara:version))))
    (or (null have) (tuatara.text:software-version-at-least-p have (tuatara.text:software-version-numbers needed)))))

(defun unfitting-version (directory name file)
  "The version of Tuatara the package NAME in DIRECTORY needs when it is newer
than this one, or NIL when it fits."
  (let ((needed (package-needed-version directory name file)))
    (and needed (not (tuatara-fits-p needed)) needed)))

(define-condition package-needs-newer-tuatara (error)
  ((name :initarg :name :reader package-needs-newer-tuatara-name)
   (needed :initarg :needed :reader package-needs-newer-tuatara-needed))
  (:report (lambda (condition stream)
             (format stream "~a needs Tuatara ~a or later, and this is ~a"
                     (package-needs-newer-tuatara-name condition) (package-needs-newer-tuatara-needed condition)
                     (tuatara:version))))
  (:documentation "Signalled when the package NAME says it needs Tuatara NEEDED or later, newer
than this one: it is not loaded."))

(setf (documentation 'package-needs-newer-tuatara-name 'function) "The name of the package not loaded."
      (documentation 'package-needs-newer-tuatara-needed 'function) "The version of Tuatara it needs.")

(defun load-package-entry (directory name file)
  "Load the package called NAME in DIRECTORY by its entry (PACKAGE-ENTRY), FILE
when given, its files compiled when they have changed since; one that needs
a newer Tuatara (PACKAGE-NEEDED-VERSION) is an error, nothing of it loaded.
Returns its entry's file."
  (let ((entry (or (package-entry directory name file)
                   (refuse "The package ~a has no ~:[~a.lisp or load.lisp~;~:*~a~] in ~a" name file name
                           (abbreviated-path (tuatara.io:native directory)))))
        (needed (unfitting-version directory name file)))
    (when needed
      (error 'package-needs-newer-tuatara :name name :needed needed))
    (let ((*package-directory* directory) (*loading-package-name* name) (*package-check* nil))
      (prog1 (tuatara-user:load-package-file entry)
        (setf *loaded-package-directories*
              (cons (list name (tuatara.io:native directory) file)
                    (remove name *loaded-package-directories* :key #'first :test #'string=)))))))

(defun load-package-directory (directory name file &optional then)
  "Load the package called NAME in DIRECTORY by its entry (LOAD-PACKAGE-ENTRY),
its files compiled, then what follows (LOADING-PACKAGE): its :config, the
packages waiting for it, the time it took said. Returns its entry's file, or
NIL when it failed or loads in the background, its files compiled apart
\(COMPILE-PACKAGE-APART); THEN, when given, is called with that once it has
loaded, and what it returns returned (LOADING-PACKAGE)."
  (loading-package name (abbreviated-path (tuatara.io:native directory))
                   (lambda () (load-package-entry directory name file))
                   then
                   (lambda (job) (compile-package-apart job directory name file))))

(defun package-question (name where directory then &optional signer before decline)
  "Ask whether to compile and load the package NAME from WHERE, kept in
DIRECTORY, SIGNER saying who signed it when given, answered by one key pressed
once the question is shown (READ-KEY-CHOICE), where it is from and what each
key does are its details: y calls THEN, v lists its
directory, opened safely, n leaves it, as \\`C-g' does (\"not now\"), asked again
at the next start. With BEFORE, words for the version let load before this one,
n keeps that one instead, by calling DECLINE. Any other key says which keys
answer and asks again. THEN at once with *PACKAGE-ASK-BEFORE-LOADING* NIL."
  (if (not *package-ask-before-loading*)
      (funcall then)
      (case (handler-case
                (char (read-key-choice (format nil "Compile and load the package ~a?" name)
                                       `(("y" . "compiles and loads it now")
                                         ("n" . ,(if before
                                                     (format nil "keeps ~a, the version you have" before)
                                                     "leaves it, asked about again at the next start"))
                                         ("v" . "shows its source, opened safely"))
                                       :fresh t :fold-case t
                                       :details (list (format nil "The package ~a, from ~a~@[, ~a~]."
                                                              name (abbreviated-path where) signer)))
                      0)
              (quit () nil))
        (#\y (funcall then))
        (#\v (rimu-show-directory (tuatara.io:native directory)
                                  :safe t
                                  :root (tuatara.io:native directory)
                                  :back (current-buffer))
             (message "~a is shown; load-package asks again at the next start, \\[package-update] now" name))
        (#\n (if before
                 (funcall decline)
                 (message "The package ~a is not loaded" name)))
        (t (message "The package ~a is ~:[not loaded now~;left as it is now~]; load-package asks again at the next ~
                     start~@[, where n keeps ~a~]"
                    name (package-loaded-p name) before)))))
