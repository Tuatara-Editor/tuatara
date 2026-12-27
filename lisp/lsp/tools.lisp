;;;; lisp/lsp/tools.lisp --- Which programs serve and format each language, and which of them are here.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A language server is a program of its own, installed apart from Tuatara,
;;;; that knows a language: what is wrong in a file, what may come next, where a
;;;; name is defined. A formatter lays code out as the language's own tools
;;;; would. Which of them go with which language comes from the table in
;;;; usual-tools.lisp, with what marks a language's project; *LANGUAGE-SERVERS*
;;;; and *LANGUAGE-FORMATTERS* change it for a language. M-x self-check says
;;;; which are installed.

(in-package #:tuatara.lsp)

(defvar *known-language-servers* (make-hash-table :test 'equal)
  "The language servers known, by name: each a plist of :COMMAND (the program
and its arguments), :OPTIONS (what it is told at its start, JSON text) and
:ENVIRONMENT (NAME=VALUE strings added to the program's).")

(defvar *known-language-tools* (make-hash-table :test 'equalp)
  "What is known of each language's tools, by the language's name: a plist of
:SERVERS (the names of the servers that serve it, in order), :ONLY and
:EXCEPT (each (SERVER . FEATURES): the features of the language a server
alone serves, or leaves to others), :FORMATTER (the program and its
arguments), :ROOTS (the names of files that mark the top of its project) and
:LANGUAGE-ID, the name language servers know it by when it is not its own.")

(defun know-language-servers (servers)
  "Make SERVERS the language servers known: each (NAME COMMAND &key OPTIONS
ENVIRONMENT), COMMAND a list of the program and its arguments."
  (clrhash *known-language-servers*)
  (loop for (name command . more) in servers
        do (setf (gethash name *known-language-servers*) (list* :command command more))))

(defun know-language-tools (languages)
  "Make LANGUAGES what is known of each language's tools: each (NAME &key
SERVERS ONLY EXCEPT FORMATTER ROOTS LANGUAGE-ID), as *KNOWN-LANGUAGE-TOOLS*
keeps them; :ONLY and :EXCEPT may come more than once."
  (clrhash *known-language-tools*)
  (loop for (name . plist) in languages
        do (setf (gethash name *known-language-tools*)
                 (list :servers (getf plist :servers)
                       :only (loop for (key value) on plist by #'cddr when (eq key :only) collect value)
                       :except (loop for (key value) on plist by #'cddr when (eq key :except) collect value)
                       :formatter (getf plist :formatter)
                       :roots (getf plist :roots)
                       :language-id (getf plist :language-id)))))

(defun language-entry-p (entry rest-p)
  "True when ENTRY can be an entry of a list that says what is chosen for each
language: nil, which names no language, or (LANGUAGE . REST), LANGUAGE a
symbol or a string and REST a list that REST-P is true of."
  (or (null entry)
      (and (consp entry) (typep (car entry) '(or symbol string)) (alexandria:proper-list-p (cdr entry))
           (funcall rest-p (cdr entry)))))

(defun language-servers-entry-p (entry)
  "True when ENTRY can be an entry of *LANGUAGE-SERVERS*: (LANGUAGE SERVER...),
each SERVER a known server's name or a list of a program and its arguments."
  (language-entry-p entry (lambda (servers)
                            (every (lambda (server)
                                     (or (null server) (stringp server)
                                         (and (alexandria:proper-list-p server) (every #'stringp server))))
                                   servers))))

(defun language-formatters-entry-p (entry)
  "True when ENTRY can be an entry of *LANGUAGE-FORMATTERS*: (LANGUAGE PROGRAM
ARGUMENT...), or (LANGUAGE) alone."
  (language-entry-p entry (lambda (command)
                            (or (null command)
                                (and (typep (first command) '(or null string))
                                     ;; a symbol is a function that gives the argument (FORMATTER-ARGUMENTS)
                                     (every (lambda (argument)
                                              (typep argument '(or string (and symbol (not null) (not keyword)))))
                                            (rest command)))))))

(defun lsp-language-entry-p (entry)
  "True when ENTRY can be an entry of *LSP-LANGUAGES*: a language's name, or
:not."
  (typep entry '(or symbol string)))

(define-setting *language-servers* '()
  "The language servers of languages you choose yourself, in place of the
language's usual ones. All those installed run together, each for what it
can do.
- a list of (LANGUAGE SERVER...): LANGUAGE a symbol (python, rust), each
  SERVER a known server's name (\"basedpyright\") or a list of a program and
  its arguments ((\"my-server\" \"--stdio\")).
- (LANGUAGE) alone: no server for that language.
- nil: every language keeps its usual servers, as standard."
  :values (list-of (such "(LANGUAGE SERVER...)" language-servers-entry-p)))

(define-setting *language-formatters* '()
  "The formatters of languages you choose yourself, in place of the language's
usual one. The code is given on its standard input and taken back laid out
from its standard output.
- a list of (LANGUAGE PROGRAM ARGUMENT...): that program, with those
  arguments, formats that language.
- (LANGUAGE) alone: no formatter for that language, the language server or
  Tuatara's own indentation laying it out instead.
- nil: every language keeps its usual formatter, as standard."
  :values (list-of (such "(LANGUAGE PROGRAM ARGUMENT...)" language-formatters-entry-p)))

(defun language-tools (language)
  "What is known of LANGUAGE's tools (a language, or a symbol or string naming
one), as *KNOWN-LANGUAGE-TOOLS* keeps it, or NIL."
  (gethash (language-key language) *known-language-tools*))

(defun setting-entry (setting language)
  "The entry of LANGUAGE in SETTING, an alist of a language's symbol and what
is chosen for it, compared by name, whether it is named by a symbol or a
string; NIL when it has none."
  (let ((name (language-key language)))
    (assoc name setting :test (lambda (a b) (and (typep b '(or symbol string)) (string-equal a b))))))

(define-setting *lsp-languages* t
  "The languages whose language servers are used. A language left out has no
server, its buffers and its source blocks in notes none, \\[lsp] saying so.
- t: every language with a server installed, as standard.
- a list of languages, '(rust go python): those alone.
- :not and languages, '(:not markdown latex): every one but those."
  :values (or (member t) (list-of (such "a language's name, or :not first" lsp-language-entry-p))))

(define-setting *lsp-largest-document* (* 8 1024 1024)
  "The largest document, in octets, given to a language server or a
formatter: a file's whole text, or the code of a note's source blocks of one
language, however large the note. A larger one is shown without its servers,
and is not formatted.
- a size: a whole number of octets, or words such as \"16M\"; 8 MB (8388608) as
  standard."
  :values (octets 1 *))

(defun lsp-language-on-p (language)
  "True when *LSP-LANGUAGES* lets LANGUAGE's servers be used."
  (let ((setting *lsp-languages*))
    (flet ((named (list) (setting-entry (mapcar #'list list) language)))
      (cond ((not (listp setting)) t)
            ((eq (first setting) :not) (not (named (rest setting))))
            (t (and (named setting) t))))))

(defun language-server-commands (language)
  "The language servers of LANGUAGE, as *LANGUAGE-SERVERS* chooses them, else
the language's usual ones: each a plist of :NAME, :COMMAND (the program and its
arguments), :OPTIONS and :ENVIRONMENT, in order; the names of known servers
not known (none of a program's) left out."
  (let ((chosen (setting-entry *language-servers* language)))
    (loop for server in (if chosen (rest chosen) (getf (language-tools language) :servers))
          for known = (and (stringp server) (gethash server *known-language-servers*))
          when (consp server)
          collect (list :name (first server) :command server)
          when known
          collect (list* :name server known))))

(defparameter *usual-formatters-beside-servers*
  '(("rust" "rustfmt" "--edition" cargo-edition)
    ("python" "ruff" "format" "-")
    ("c" "clang-format")
    ("cpp" "clang-format")
    ("bash" "shfmt"))
  "The usual formatters of the languages whose known tools leave laying code
out to a language server: each (LANGUAGE PROGRAM ARGUMENT...), the code given
on its standard input and taken back laid out from its standard output. An
ARGUMENT that is a symbol is a function of the project's directory giving it
\(FORMATTER-ARGUMENTS).")

(defun formatter-arguments (command directory)
  "The arguments of COMMAND, a formatter as LANGUAGE-FORMATTER-COMMAND gives
it, for the project in DIRECTORY, a native name: each function among them
replaced by what it returns. It may read the project's files: called on the
job's thread."
  (mapcar (lambda (argument) (if (symbolp argument) (funcall argument directory) argument)) (rest command)))

(defun toml-value (text table key)
  "What KEY is given in TABLE of TEXT, a file in TOML (Cargo.toml), as it is
written there, or NIL. TABLE and KEY are dotted names; the file is read a line
at a time, for a value on the line of its key."
  (flet ((name (written) (remove-if (lambda (c) (member c '(#\Space #\Tab #\" #\'))) written)))
    (let ((here nil))
      (dolist (line (tuatara.text:text-lines text) nil)
        (cl-ppcre:register-groups-bind (header) ("^\\s*\\[([^\\[\\]]+)\\]\\s*(?:#.*)?$" line)
          (setf here (name header)))
        (when (equal here table)
          (cl-ppcre:register-groups-bind (written value) ("^([^=#\\[]+)=\\s*(.*?)\\s*$" line)
            (when (string= (name written) key) (return value))))))))

(defparameter *largest-cargo-file* (* 1024 1024)
  "The largest Cargo.toml read for the edition a project is written in, in octets.")

(defun cargo-edition (directory)
  "The edition of Rust the project in DIRECTORY, a native name, is written
in, as its Cargo.toml says, or that of the workspace it is in where it leaves
it to that; \"2021\" when none says."
  (labels ((text (directory)
             (ignoring-errors-reported ("reading a Cargo.toml")
               (tuatara.io:file-text (tuatara.io:path-join directory "Cargo.toml")
                                     :limit *largest-cargo-file* :too-large (constantly nil) :missing nil)))
           (year (text table)
             (let ((value (and text (toml-value text table "edition"))))
               (and value (cl-ppcre:register-groups-bind (year) ("^[\"'](\\d{4})[\"']" value) year)))))
    (or (year (text directory) "package")
        (loop for above = directory then (and (not (tuatara.io:top-path-p above)) (tuatara.io:parent-path above))
              while above
                thereis (year (text above) "workspace.package"))
        "2021")))

(defun language-formatter-command (language)
  "The formatter of LANGUAGE, the program and its arguments, as
*LANGUAGE-FORMATTERS* chooses it, else the language's usual one
\(*USUAL-FORMATTERS-BESIDE-SERVERS* for those whose known tools name none);
NIL for none."
  (let ((chosen (setting-entry *language-formatters* language)))
    (if chosen
        (rest chosen)
        (or (getf (language-tools language) :formatter)
            (rest (assoc (language-key language) *usual-formatters-beside-servers* :test #'string=))))))

(defun language-roots (language)
  "The names of the files that mark the top of a project in LANGUAGE (Cargo.toml for Rust)."
  (getf (language-tools language) :roots))

(defparameter *brought-language-servers-directory* ".local/share/tuatara/language-servers/"
  "Where, from the home directory of a server reached over ssh, the language
servers \\[server-bring-language-server] brings to it are kept: a directory of
the editor's own, looked in after the PATH, so that nothing of yours is hidden
and the commands ssh runs need no PATH of their own. On this machine they are
kept in tuatara/language-servers/ in the data home
\(BROUGHT-LANGUAGE-SERVERS-HERE).")

(defun brought-language-servers-here ()
  "The directory of the language servers brought to this machine, looked in
after the PATH (BROUGHT-LANGUAGE-SERVER): tuatara/language-servers/ in the
data home ($XDG_DATA_HOME, else .local/share/ in the home directory), a native
name ending in /."
  (tuatara.io:native (merge-pathnames "tuatara/language-servers/" (tuatara.io:data-home))))

(defun language-server-program-name-p (name)
  "True when NAME can name a language server's program in that directory: one
to 64 ASCII letters, digits, ., _ and -, not starting with . or -."
  (and (stringp name) (<= 1 (length name) 64)
       (not (find (char name 0) ".-"))
       (every (lambda (c) (and (< (char-code c) 128) (or (alphanumericp c) (find c "._-")))) name)))

(defun brought-language-server (name)
  "The full name of the program NAME among the language servers brought to
this machine (BROUGHT-LANGUAGE-SERVERS-HERE), or NIL when it is not there, or
that directory or the file is a link, another's, or writable by anyone else."
  (when (language-server-program-name-p name)
    (let* ((directory (brought-language-servers-here))
           (path (tuatara.io:path-join directory name)))
      (flet ((yours (path kind)
               (let ((stamp (tuatara.io:path-stamp path :follow nil :failure nil)))
                 (and stamp (eq kind (tuatara.io:stamp-kind stamp)) (= (tuatara.io:stamp-uid stamp) (sb-posix:getuid))
                      (not (logtest (tuatara.io:stamp-mode stamp) #o022))))))
        (and (yours directory :directory) (yours path :regular) (tuatara.io:find-program path))))))

(defvar *installed-programs-seen* nil
  "While one action looks for the language servers and formatters installed
\(WITH-INSTALLED-PROGRAMS-SEEN), what INSTALLED-PROGRAM found of each
program, an EQUAL hash table; else NIL.")

(defmacro with-installed-programs-seen (() &body body)
  "Run BODY with each program INSTALLED-PROGRAM looks for looked for once,
its answer kept until BODY returns: a file visited asks of each of its
language's servers more than once."
  `(let ((*installed-programs-seen* (or *installed-programs-seen* (make-hash-table :test 'equal))))
     ,@body))

(defun installed-program (command)
  "The program of COMMAND (a list of a program and its arguments) as found on
the PATH, else among the language servers brought to this machine, its full
name, or NIL when it is not installed. Within WITH-INSTALLED-PROGRAMS-SEEN
each program is looked for once."
  (flet ((look (program) (or (tuatara.io:find-program program) (brought-language-server program))))
    (let ((program (first command)) (seen *installed-programs-seen*))
      (cond ((null command) nil)
            ((null seen) (look program))
            (t (multiple-value-bind (found there) (gethash program seen)
                 (if there found (setf (gethash program seen) (look program)))))))))

(defun language-server-programs-here ()
  "The language servers known that are installed on this machine, not counting
those brought to it, each (PROGRAM . FULL-NAME), sorted by program, once each."
  (let ((programs '()))
    (maphash (lambda (name spec)
               (declare (ignore name))
               (let ((program (first (getf spec :command))))
                 (when (and (language-server-program-name-p program) (not (assoc program programs :test #'string=)))
                   (let ((path (tuatara.io:find-program program)))
                     (when path (push (cons program path) programs))))))
             *known-language-servers*)
    (sort programs #'string< :key #'car)))

(defun language-tools-words (language)
  "Two values saying what LANGUAGE's tools are here, for \\[self-check]: its
formatter (its program's name, ✓ after one installed, NIL for none), and its
servers likewise, joined by commas, brought after one brought here by
\\[server-bring-language-server]."
  (flet ((word (name command)
           (let ((found (installed-program command)))
             (format nil "~a~:[~; ✓~]~:[~; brought~]" name found
                     (and found (uiop:string-prefix-p (brought-language-servers-here) found))))))
    (let ((formatter (language-formatter-command language)))
      (values (and formatter (word (tuatara.io:native-file-name (first formatter)) formatter))
              (let ((servers (language-server-commands language)))
                (and servers (format nil "~{~a~^, ~}"
                                     (mapcar (lambda (s) (word (getf s :name) (getf s :command))) servers))))))))

(defun language-server-id (language)
  "The name language servers know LANGUAGE by: rust, python, typescriptreact."
  (or (getf (language-tools language) :language-id) (language-key language)))

(defun language-extension (language)
  "The ending a file of LANGUAGE has (py for Python): the shortest its modes
are chosen by, else the name servers know it by."
  (or (first (sort (loop for mode in (language-modes language) append (copy-list (tuatara.modes:mode-file-rules mode)))
                   #'< :key #'length))
      (language-server-id language)))
