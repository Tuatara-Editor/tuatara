;;;; lisp/help/self-check.lisp --- M-x self-check: what each language and mode has here.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; What the editor finds here, for each part it needs: the init file, where
;;;; the grammars are looked for, how the editor is shown and reaches the
;;;; clipboard, whether the sandbox that shuts in the programs decoding files
;;;; works, and which programs decode which files; then for each language
;;;; whether its tree-sitter grammar is found and whether each set of its rules
;;;; (colours, indentation, selection, other languages inside it, local names,
;;;; definitions) is there and works, with its formatter and language server;
;;;; then each major mode, with its language, comments, tabs and the files it is
;;;; chosen for. Compiling every language's rules takes a moment, so that is
;;;; done in the background and the report shown as help when it is ready.

(in-package #:tuatara.defaults)

(defparameter *self-check-rules*
  '((:colours "Colours" language-rules)
    (:indent "Indent" language-indents)
    (:select "Select" language-textobjects)
    (:inject "Inject" language-injections)
    (:locals "Locals" language-locals)
    (:definitions "Defuns" language-definitions))
  "The sets of rules \\[self-check] checks for each language: a keyword, the
heading of its column, and the function giving the rules' text.")

(define-record (self-check (:include tuatara.runtime:job) (:constructor make-self-check (languages))
                          (:copier nil))
  "The check of what this editor has here (\\[self-check]), a job: the
rules of its languages, its grammars, sandbox, decoders, exporters and the
programs it looks for, found on the check's thread. Each slot says what it
holds."
  (languages '() :read-only t :documentation "The languages whose rules SELF-CHECK checks.")
  (grammars '()
            :documentation "The grammar of each language of SELF-CHECK, or NIL, found on the check's thread.")
  (results '()
           :documentation "For each language of SELF-CHECK a list of (KIND . STATUS), STATUS :GOOD, :NONE,
:UNCHECKED or (:BAD . TEXT), once done.")
  (sandbox '()
           :documentation "What SELF-CHECK found of the sandbox, (STATUS DETAIL) as TUATARA.IO:SANDBOX-STATUS gives
it.")
  (decoders '() :documentation "What decodes files here, as sentences.")
  (exporters '() :documentation "What makes files of others here (PDFs of Org and LaTeX), as sentences.")
  (tools '()
         :documentation "For each language of SELF-CHECK, its formatter and servers as LANGUAGE-TOOLS-WORDS says
them.")
  (drawing '()
           :documentation "For each way the window can be drawn, (RENDERER . FIGURES) as
TUATARA.FRONTEND:FRONTEND-MEASURE-DRAWING gives them; :FAR for a window on another machine, which is not
measured.")
  (renderer nil :documentation "The renderer the settings ask for (*GUI-RENDERER*).")
  (evidence '() :documentation "What is said of the evidence directories (EVIDENCE-SELF-CHECK-LINES).")
  (needs '() :documentation "The programs Tuatara and each package loaded look for (SELF-CHECK-PROGRAMS).")
  (helper nil :documentation "The program that runs the grammars (TUATARA.SYNTAX:SYNTAX-HELPER-PROGRAM), or NIL.")
  (grammar-places ""
                  :documentation "The directories grammars are looked for in (TUATARA.SYNTAX:GRAMMAR-DIRECTORIES),
in words."))

(tuatara.runtime:define-job-words self-check
    :doing "Checking the languages' rules"
    :description "Checking what each language and mode has here"
    :verb "check them"
    :left-words "no report"
    ;; a check only shows something
    :at-exit :quiet)

(defmethod tuatara.runtime:job-take-in ((job self-check))
  "Show the report of the check, or say how it ended when it did not end done."
  (if (eq (tuatara.runtime:job-status job) :done)
      (show-self-check-report job)
      (message "self-check: ~a" (tuatara.runtime:job-ending-words job))))

(defun self-check-running ()
  "The check \\[self-check] has running, or NIL."
  (find-if (lambda (job) (and (self-check-p job) (tuatara.runtime:job-running-p job))) tuatara.runtime:*jobs*))

(defvar *self-check-decoder-functions* '()
  "Functions of no arguments, each saying in a line what reads a kind of file
here, or NIL to say nothing: \\[self-check] shows their lines among the
decoders, after its own. A package that reads files adds one. Called on the
check's own thread.")

(defvar *self-check-wait* 0.3
  "The seconds \\[self-check] waits for its check before going on with it in
the background, so that a quick one shows at once.")

(defun check-language-rules (language grammar)
  "Each of LANGUAGE's sets of rules (*SELF-CHECK-RULES*) compiled for GRAMMAR, as
a list of (KIND . STATUS) (see SELF-CHECK). The compiled rules are thrown
away: what the editor uses stays as it is. In a job, ended first when it is
asked to stop."
  (tuatara.runtime:job-check-stop)
  (loop for (kind nil text) in *self-check-rules*
        for source = (funcall text language)
        collect (cons kind
                      (cond ((null source) :none)
                            ((null grammar) :unchecked)
                            (t (handling-errors-reported ("compiling the ~(~a~) rules of ~(~a~)"
                                                          kind (language-name language))
                                   (progn (tuatara.syntax:compile-query
                                           grammar source
                                           (format nil "~(~a~) (self-check)" kind))
                                          :good)
                                 (error (e) (cons :bad (substitute #\Space #\Newline (princ-to-string e))))))))))

(defun self-check-grammar (name)
  "The grammar NAME as the self-check finds it (TUATARA.SYNTAX:FIND-GRAMMAR),
asked for again, up to three times, while it is there but could not be had
yet: the program loading grammars had ended and is started anew. In a job,
ended first when it is asked to stop."
  (tuatara.runtime:job-check-stop)
  (loop for tries below 3
        for grammar = (tuatara.syntax:find-grammar name)
        when (or grammar (not (tuatara.syntax:grammar-pending-p name))) return grammar))

(defun measured-drawing (frontend renderer)
  "How FRONTEND draws with RENDERER, measured (FRONTEND-MEASURE-DRAWING); NIL
when the measuring fails, which is noted in the debug log. In a job, ended
first when it is asked to stop."
  (tuatara.runtime:job-check-stop)
  (ignoring-errors-reported ("measuring drawing with ~(~a~)" renderer)
    (tuatara.frontend:frontend-measure-drawing frontend renderer)))

(defun self-check-window-far-p ()
  "True when the window asking is on another machine than the editor, which may
open no window there to measure the drawing."
  (let ((client (current-client)))
    (and client (client-far-p client))))

(defun start-self-check ()
  "Start checking every language's grammar and rules in the background, a
job, the grammars found there too, which may wait for the program loading
them to start, and in a window, how it draws each way it can
\(DRAWING-WORDS). Returns the check."
  (let* ((languages (sort (copy-list *languages*) #'string< :key (lambda (l) (symbol-name (language-name l)))))
         (frontend (and *editor* (editor-frontend *editor*)))
         (far (and frontend (self-check-window-far-p))))
    (multiple-value-bind (renderers in-use) (and frontend (tuatara.frontend:frontend-renderers frontend))
      (tuatara.runtime:start-job-thread
       (make-self-check languages)
       (lambda (check)
         (setf (self-check-grammars check)
               (mapcar (lambda (l) (self-check-grammar (language-grammar l))) languages)
               (self-check-sandbox check)
               (multiple-value-list (tuatara.io:sandbox-status :again t))
               (self-check-decoders check)
               (append (list (pdf-decoder-words) (office-page-words) (image-decoder-words) (external-program-words)
                             (notify-self-check-words) (encrypted-self-check-words) (git-self-check-words)
                             (man-self-check-words) (archive-self-check-words))
                       (remove nil (cons (org-notify-sound-self-check-words)
                                         (mapcar #'call-hook-function *self-check-decoder-functions*))))
               (self-check-exporters check)
               (remove nil (list (tuatara.export:latex-export-words) (tuatara.export:latex-language-words)))
               (self-check-tools check)
               (mapcar (lambda (language)
                         (tuatara.runtime:job-check-stop)
                         (multiple-value-list (tuatara.lsp:language-tools-words language)))
                       languages)
               (self-check-results check)
               (mapcar #'check-language-rules languages (self-check-grammars check))
               (self-check-drawing check)
               (if (and far renderers)
                   :far
                   (loop for renderer in renderers
                         collect (cons renderer (measured-drawing frontend renderer))))
               (self-check-renderer check)
               in-use
               (self-check-evidence check)
               (evidence-self-check-lines)
               (self-check-needs check)
               (self-check-programs)
               (self-check-helper check)
               (tuatara.syntax:syntax-helper-program)
               (self-check-grammar-places check)
               (directory-words (tuatara.syntax:grammar-directories))))
       :name "tuatara self-check"))))

;;; The programs wanted

(defun programs-words (names)
  "The program NAMES as one phrase: \"a or b\", any one of them will do."
  (format nil "~{~a~^ or ~}" names))

(defun self-check-programs-missing (programs)
  "The ones of PROGRAMS not found on the PATH (TUATARA.IO:FIND-PROGRAM), as
words: each is a program's name, or a list of names of which any one will do,
said as \"a or b\"."
  (loop for spec in programs
        for names = (alexandria:ensure-list spec)
        unless (some #'tuatara.io:find-program names)
        collect (programs-words names)))

(declaim (special tuatara.packages:*package-needs*)
         (ftype (function () list) tuatara.packages:package-refusals)
         (ftype (function (list) t) tuatara.packages:package-need-state))

(defun self-check-package-need (need)
  "The row of SELF-CHECK-PROGRAMS for NEED, of a package (TUATARA.PACKAGES:DECLARE-PACKAGE-NEEDS).
One whose program a setting names is found by that setting, and its version
asked when the package says which it needs; one too old counts as missing, as
does one whose setting is wrong, what is wrong said."
  (let* ((programs (alexandria:ensure-list (getf need :programs)))
         (row (list (programs-words programs) (getf need :what) (if (getf need :required) :required :suggested))))
    (if (getf need :setting)
        (handler-case (tuatara.packages:package-need-state need)
          (:no-error (path version state remedy)
            (append row
                    (list (and (null path) (list (symbol-value (getf need :setting)))) remedy
                          (and path (format nil "~a~@[ ~a~]~:[~;, version not known~]"
                                            (abbreviated-path path) version (eq state :unknown)))
                          (case state
                            (:old (format nil "~a or later is needed" (getf need :oldest)))
                            (:behind (format nil "~a is out" (getf need :newest)))
                            (:rebuilt (format nil "a newer build of ~a is out" (getf need :newest))))
                          (eq state :old))))
          (error (e) (append row (list (list (princ-to-string e)) (getf need :install)))))
        (append row (list (self-check-programs-missing (list programs)) (getf need :install))))))

(defun self-check-programs ()
  "What Tuatara and each package loaded look for in the system, as sections
\(TITLE . ROWS); each row is (NAME WHAT WEIGHT MISSING INSTALL HERE LATER OLD): WEIGHT
:REQUIRED, :RECOMMENDED or :SUGGESTED, MISSING the programs not found (NIL
when all are) and INSTALL what to do about them. Of a program a package's
setting names, HERE is its path and version, LATER what is said when a later
one is there or needed, and OLD true when it is too old. Tuatara's come from
*OUTSIDE-PROGRAMS* and *SYSTEM-PROGRAMS*, a package's from
TUATARA.PACKAGES:DECLARE-PACKAGE-NEEDS. Looks for programs, and runs only
those whose version a package asks for, to say it: call it from a job's thread."
  (cons (cons "Tuatara"
              (loop for (key . entry) in (append *outside-programs* *system-programs*)
                    for found = (getf entry :found)
                    collect (list (getf entry :name) (getf entry :what)
                                  (if (eq (getf entry :weight) :recommends) :recommended :suggested)
                                  (if found
                                      (and (not (funcall found)) (list (getf entry :name)))
                                      (self-check-programs-missing (getf entry :programs)))
                                  (outside-program-install-words key))))
        (loop for (name . needs) in (reverse tuatara.packages:*package-needs*)
              collect (cons (format nil "Package ~a" name)
                            (mapcar #'self-check-package-need needs)))))

;;; The report's text

(defvar *self-check-pieces* '()
  "The report being written: its pieces, newest first, each (TEXT . FACE).")

(defun self-check-put (text &optional face)
  "Add TEXT to the report being written, shown in FACE when given. A mark of a
key in TEXT, from a file's name or an error's words, is written as its code
\(ESCAPE-KEY-MARKS), never read as a key: the report's keys come written in
\(SUBSTITUTE-COMMAND-KEYS), not marked. Complexity: O(length of TEXT)."
  (push (cons (escape-key-marks text) face) *self-check-pieces*))

(defun self-check-newline ()
  "Add a line end to the report being written."
  (self-check-put (format nil "~%")))

(defparameter *self-check-mode-columns* '(("Language" 13) ("Comment" 7) ("Tabs" 8))
  "The columns of the report's table of modes after the mode's name, each its
heading and its width; the files the mode opens follow them.")

(defun self-check-cell (text width &optional face)
  "Add TEXT to the report in FACE, padded with spaces to WIDTH columns of the
screen (COLUMN-TEXT) and one more."
  (self-check-put (column-text text width :elide nil) face)
  (self-check-put " "))

(defun self-check-heading (text)
  "Add TEXT to the report as a heading, a blank line before it."
  (self-check-newline)
  (self-check-put text :heading)
  (self-check-newline))

(defun directory-words (directories)
  "DIRECTORIES as the report names them: each once, short (ABBREVIATED-PATH), those
that are not there said so."
  (format nil "~{~a~^, ~}"
          (mapcar (lambda (d) (format nil "~a~:[ (not there)~;~]" (abbreviated-path d) (tuatara.io:path-kind d)))
                  (remove-duplicates directories :test #'equal :from-end t
                                     :key (lambda (d)
                                            (string-right-trim "/" (or (tuatara.io:real-path-or-parent d)
                                                                       (tuatara.io:native d))))))))

(defun self-check-put-words (words column width)
  "Add WORDS to the report, a space between each, the line broken before a
word that would pass WIDTH columns, the lines after the first starting at
COLUMN (TUATARA.DISPLAY:FILL-WORDS)."
  (loop for line in (tuatara.display:fill-words words width :start column :indent column)
        for first = t then nil
        do (unless first (self-check-put (format nil "~%~v@{ ~}" column nil)))
        (self-check-put line)))

(defun status-cell (status)
  "What a column of the languages' table shows for STATUS, and its face, as two values."
  (cond ((eq status :good) (values "✓" :list-good))
        ((eq status :none) (values "–" :list-dim))
        ((eq status :unchecked) (values "?" :list-dim))
        ((eq status :off) (values "off" :list-dim))
        (t (values "✘" :list-bad))))

(defun lisp-language-p (language)
  "True when LANGUAGE is edited in Lisp mode, which indents by its own rules."
  (some (lambda (mode) (subtypep mode 'lisp-mode)) (language-modes language)))

(defun language-rule-cell (language kind status)
  "What the column of KIND in LANGUAGE's row shows for STATUS, and its face."
  (cond ((and (eq kind :indent) (eq status :none) (lisp-language-p language))
         (values "Lisp" :list-good))
        ((and (eq kind :definitions) (eq status :none))
         (values "brackets" :list-dim))
        ((and (eq kind :colours) (eq status :good))
         (values (multiple-value-bind (style level) (language-colouring language)
                   (case style
                     (:rich "✓ rich")
                     (:sparse (format nil "✓ sparse ~d" level))
                     (t "✓ off")))
                 :list-good))
        (t (status-cell status))))

(defun mode-tab-words (name)
  "How \\[indent-for-tab-command] and indentation fill in major mode NAME:
\"4 spaces\", \"8 tabs\"."
  (format nil "~d ~:[spaces~;tabs~]"
          (tuatara.display:sensible-tab-width (mode-value name (setting-in-force '*tab-width-modes*) *tab-width*) 4)
          (mode-value name (setting-in-force '*indent-with-tabs-modes*) *indent-with-tabs*
                      *indent-with-tabs-default-modes*)))

(defun mode-files-words (name)
  "The files major mode NAME is chosen for, as a list of words: .rs, Makefile,
#!bash, and the regular expressions paths are matched with."
  (multiple-value-bind (extensions names interpreters patterns) (tuatara.modes:mode-file-rules name)
    (append (mapcar (lambda (e) (concatenate 'string "." e)) extensions)
            names
            (mapcar (lambda (i) (concatenate 'string "#!" i)) interpreters)
            patterns)))

(defun special-mode-name-p (name)
  "True when major mode NAME is special-mode or one derived from it: the
editor's own buffers, never a file's."
  (subtypep name 'special-mode))

(defun setting-faults ()
  "A sentence for each setting whose value is not one of those it declares
it takes (SETTING-VALUE-FAULT), and for each setting no longer used
\(SETTING-OBSOLETE) given another value than its standard one, in the order
of their names. The values are only looked at: none is refused or set back."
  (let ((faults '()))
    (do-external-symbols (symbol :tuatara-user)
      (let ((fault (setting-value-fault symbol)) (obsolete (setting-obsolete symbol)))
        (when fault (push (format nil "~a." fault) faults))
        (when (and obsolete (boundp symbol)
                   (not (equal (symbol-value symbol) (tuatara.runtime:setting-standard-value symbol))))
          (push (format nil "~(~s~) is no longer used, and goes in ~a: its help says what to set instead."
                        symbol obsolete)
                faults))))
    (sort faults #'string<)))

(defun sandbox-self-check-words (detail)
  "What \\[self-check] says of a sandbox that works, DETAIL its program and
version (TUATARA.IO:SANDBOX-STATUS): what it shuts in, and that a bubblewrap
older than 0.12 is worth updating."
  (format nil "~a: programs decoding files run shut in, with no network and no file but the one they decode~
               ~:[~;, system calls they need not make refused (seccomp)~]~@[; ~a~]"
          detail (tuatara.io:sandbox-filtered-p)
          (and (search "bubblewrap" detail)
               (not (tuatara.io:bwrap-version-at-least-p 0 12))
               (format nil "older than 0.12, it lacks the fix of CVE-2026-87766, files made outside the sandbox ~
                            by links as it is set up: no way to it through Tuatara is known, but it is worth ~
                            updating"))))

(defun self-check-problems (check)
  "What failed among the languages, grammars and results of CHECK, a
SELF-CHECK, and the sandbox it tried, and the settings holding a value they
do not take (SETTING-FAULTS), as a list of sentences: the languages with no
grammar named in one, after the directories looked in."
  (let ((problems (reverse (setting-faults)))
        (places (self-check-grammar-places check))
        (missing '()))
    (destructuring-bind (&optional status detail &rest rest) (self-check-sandbox check)
      (declare (ignore rest))
      (case status
        (:missing (push (format nil "No sandbox: ~a. ~
Install bubblewrap for images and PDFs to be decoded safely, and for text ~
to be coloured and parsed." detail) problems))
        (:broken (push (format nil "No sandbox: ~a." detail) problems))))
    (unless (self-check-helper check)
      (push (format nil "The program that runs the grammars, tuatara-syntax-helper, is in none of ~a: ~
no language has a grammar."
                    places)
            problems))
    (loop for language in (self-check-languages check)
          for grammar in (self-check-grammars check)
          for statuses in (self-check-results check)
          do (when (and (null grammar) (self-check-helper check))
               (push (format nil "~(~a~) (~a.so)" (language-name language) (language-grammar language)) missing))
          (loop for (kind . status) in statuses
                do (when (consp status)
                     (push (format nil "~(~a~): its ~(~a~) rules do not compile: ~a" (language-name language)
                                   (second (assoc kind *self-check-rules*)) (cdr status))
                           problems))))
    (when missing
      (push (format nil "No grammar in ~a for ~{~a~^, ~}, so no colours or structure." places (reverse missing))
            problems))
    (nreverse problems)))

(defun report-width ()
  "The columns of the window the report is made from, or 100 without one."
  (or (and *editor* (ignoring-errors-reported ("measuring the window") (tuatara.display:window-width (current-window))))
      100))

(defun write-self-check-programs (sections)
  "Write the programs wanted, SECTIONS as SELF-CHECK-PROGRAMS gives them, into
*SELF-CHECK-PIECES*: for Tuatara and each package, the required, the recommended
and the suggested ones apart, each found or missing with what to install."
  (self-check-heading "Programs")
  (loop for (title . rows) in sections
        do (self-check-put title :header-line)
        (self-check-newline)
        (loop for (weight label) in '((:required "Required") (:recommended "Recommended") (:suggested "Suggested"))
              for those = (remove-if-not (lambda (of) (eq of weight)) rows :key #'third)
              when those
              do (self-check-put (format nil "  ~a~%" label))
              (loop for (name what nil missing install here later old) in those
                    for lacking = (or missing old)
                    do (self-check-put (if lacking "    ✘ " "    ✓ ") (cond ((null lacking) :list-good)
                                                                            ((eq weight :required) :list-bad)
                                                                            (t :list-dim)))
                    (self-check-put (format nil "~a: ~a" name what))
                    (when missing
                      (self-check-put (format nil " (not found: ~{~a~^, ~}~@[; ~a~])" missing install)))
                    (when here
                      (self-check-put (format nil " (~a~@[; ~a~]~@[: ~a~])" here later (and later install))))
                    (self-check-newline)))
        (self-check-newline)))

(defun glibc-version ()
  "The version of the C library (glibc) Tuatara runs with, as a list of
numbers: (2 43) for 2.43."
  (tuatara.text:software-version-numbers
   (sb-alien:alien-funcall (sb-alien:extern-alien "gnu_get_libc_version" (function sb-alien:c-string)))))

(defun appimage-words (glibc)
  "What \\[self-check] says of the AppImage Tuatara runs from on a system
with glibc of version GLIBC, a list of numbers: the libraries it brings and
the system's own."
  (format nil "Ubuntu 26.04's libraries, for glibc 2.43 or later; this system's glibc is ~{~d~^.~}" glibc))

(defun write-self-check-report (check)
  "Write the report of CHECK, which is done, into *SELF-CHECK-PIECES*."
  (write-self-check-facts check)
  (dolist (line (self-check-evidence check))
    (self-check-put line)
    (self-check-newline))
  (write-self-check-programs (self-check-needs check))
  (write-self-check-languages check)
  (write-self-check-modes)
  (self-check-heading "Problems")
  (let ((problems (self-check-problems check)))
    (if problems
        (dolist (problem problems)
          (self-check-put "✘ " :list-bad)
          (self-check-put problem)
          (self-check-newline))
        (self-check-put (format nil "None found.~%")))))

(defun write-self-check-facts (check)
  "Write the heading of the report of CHECK into *SELF-CHECK-PIECES*, then the facts
of this editor: its init file, grammars and parsing, the frontend's own, how
fast it draws, the sandbox, the decoders and the exporters."
  (let ((languages (self-check-languages check))
        (grammars (self-check-grammars check))
        (frontend (and *editor* (editor-frontend *editor*))))
    (self-check-put "Tuatara self-check: what each language and mode has here" :heading)
    (self-check-put (format nil "~%~%"))
    (flet ((fact (label text &optional face)
             (self-check-cell label 10)
             (self-check-put text face)
             (self-check-newline)))
      (fact "Init file" (format nil "~a, ~a" (abbreviated-path (config-file))
                                (case *init-file-outcome*
                                  (:read "read when the editor started")
                                  (:none "none there")
                                  (t (or (init-file-trouble) "not read")))))
      (fact "Grammars" (format nil "~a: ~:[no program to run them~;the program that runs them and ~d of ~d grammars~]"
                               (self-check-grammar-places check)
                               (self-check-helper check) (count-if-not #'null grammars) (length grammars)))
      (fact "" (substitute-command-keys
                (format nil "~d of them on (*grammars-on*); a file in a language whose grammar is ~
off asks to turn it on, \\[turn-on-grammar] and \\[turn-off-grammar] change it"
                        (loop for language in languages
                              for grammar in grammars
                              count (and grammar (grammar-on-p language))))))
      (fact "Parsing" (cond ((eq :ready (first (self-check-sandbox check)))
                             (format nil "grammars run shut in, in a program for the projects you trust and ~
one for each other file or buffer, ~:[each held to its memory in its own address ~
space only (no systemd-run scope here)~;each held to its memory with all it ~
starts (a systemd-run scope)~]"
                                     (tuatara.io:sandbox-memory-scope-p)))
                            (*syntax-helper-unconfined*
                             "no sandbox (see above): grammars run, not shut in, for the projects you trust only; ~
nothing else is parsed")
                            (t "no sandbox (see above): no text is parsed or coloured")))
      (when tuatara.io:*appimage*
        (fact "AppImage" (appimage-words (glibc-version))))
      (unless tuatara-user:*package-check-signatures*
        (fact "Packages"
              "signatures are not checked (*package-check-signatures*): every version of every source is taken"
              :list-bad))
      (loop for (nil . why) in (tuatara.packages:package-refusals)
            for label = "Refused" then ""
            do (fact label why :list-bad))
      (loop for (label . text) in (and frontend (tuatara.frontend:frontend-self-check frontend))
            do (fact label text))
      (let ((words (and frontend (style-self-check-words frontend))))
        ;; broken at the window's edge: what a person can do stands at the end
        (when words
          (self-check-cell "Style" 10)
          (self-check-put-words (tuatara.text:split-words words) 11 (report-width))
          (self-check-newline)))
      (loop for words in (drawing-words (self-check-drawing check) (self-check-renderer check))
            for label = "Measured" then ""
            do (fact label words))
      (destructuring-bind (&optional status detail &rest rest) (self-check-sandbox check)
        (declare (ignore rest))
        (when status
          (fact "Sandbox" (if (eq status :ready)
                              (sandbox-self-check-words detail)
                              (format nil "~a: no file is decoded; images, PDFs and the like are shown as octets ~
and text"
                                      detail))
                (unless (eq status :ready) :list-dim))))
      (loop for words in (self-check-decoders check)
            for label = "Decoders" then ""
            do (fact label words))
      (loop for words in (self-check-exporters check)
            for label = "Export" then ""
            do (fact label words)))))

(defun write-self-check-languages (check)
  "Write the table of the languages of CHECK into *SELF-CHECK-PIECES*: for each,
its grammar, its rules, its formatter and its server, and what the marks in it
mean."
  (let ((languages (self-check-languages check))
        (grammars (self-check-grammars check))
        (results (self-check-results check))
        (tools (self-check-tools check)))
    (self-check-heading "Languages")
    (let* ((formatter-width 15)
           (widths (list* 14 7 (append (loop for (kind heading) in *self-check-rules*
                                             collect (max (length heading)
                                                          (if (eq kind :colours) 10 (if (eq kind :definitions) 8 4))))
                                       (list formatter-width)))))
      (loop for heading in (list* "Language" "Grammar" (append (mapcar #'second *self-check-rules*) (list "Formatter")))
            for width in widths
            do (self-check-cell heading width :header-line))
      (self-check-put "Server" :header-line)
      (self-check-newline)
      (loop for language in languages
            for grammar in grammars
            for statuses in results
            for (formatter servers) in tools
            do (self-check-cell (language-key language) (first widths))
            (multiple-value-bind (text face) (status-cell (cond ((null grammar) :missing)
                                                                ((grammar-on-p language) :good)
                                                                (t :off)))
              (self-check-cell text (second widths) face))
            (loop for (kind . status) in statuses
                  for width in (cddr widths)
                  do (multiple-value-bind (text face) (language-rule-cell language kind status)
                       (self-check-cell text width face)))
            (self-check-cell (or formatter "–") formatter-width
                             (if (and formatter (search "✓" formatter)) nil :list-dim))
            (self-check-put (or servers "–") (if (and servers (search "✓" servers)) nil :list-dim))
            (self-check-newline)))
    (self-check-put (substitute-command-keys (format nil "~%✓ there and working, ✘ failing (see below), – none, ~
? not checked without the grammar,
off: the grammar is there but off (*grammars-on*, \\[turn-on-grammar]).
Indent Lisp: by Lisp mode's own rules. Defuns brackets: \\[beginning-of-defun]
and \\[end-of-defun] go by opening brackets at the start of a line. Formatter
and Server: each language's usual programs, or *language-formatters* and
*language-servers*; ✓ after one installed, the others not used until they are.~%")
                                             :marks t))))

(defun write-self-check-modes ()
  "Write the table of the major modes into *SELF-CHECK-PIECES*: for each mode of
files, its language, comments, tabs and the files it is for; then the
editor's own buffers' modes."
  (self-check-heading "Major modes")
  (let* ((names (mode-names))
         (own (remove-if-not #'special-mode-name-p names))
         (files (remove-if #'special-mode-name-p names))
         (width (reduce #'max files :key (lambda (n) (length (symbol-name n))) :initial-value 4)))
    (loop for (heading w) in `(("Mode" ,width) ,@*self-check-mode-columns*)
          do (self-check-cell heading w :header-line))
    (self-check-put "Files" :header-line)
    (self-check-newline)
    (dolist (name files)
      (let* ((mode (make-instance name))
             (language (mode-language mode)))
        (self-check-cell (string-downcase name) width)
        (self-check-cell (if language (language-key language) "–")
                         (second (first *self-check-mode-columns*)) (unless language :list-dim))
        (let ((comment (multiple-value-bind (marker insert opener closer) (mode-comment-style mode)
                         (declare (ignore marker))
                         ;; a comment with an end, as <!-- -->
                         (or insert (and opener (format nil "~a ~a" opener closer))))))
          (self-check-cell (or comment "–") (second (second *self-check-mode-columns*)) (unless comment :list-dim)))
        (self-check-cell (mode-tab-words name) (second (third *self-check-mode-columns*)))
        (let ((words (mode-files-words name)))
          (if words
              (self-check-put-words words
                                    (+ width 1 (reduce #'+ *self-check-mode-columns* :key (lambda (c) (1+ (second c)))))
                                    (max 80 (report-width)))
              (self-check-put "–" :list-dim)))
        (self-check-newline)))
    (self-check-put (format nil "~%The editor's own buffers: ~{~(~a~)~^, ~}.~%" own))))

(defun self-check-pieces (check)
  "The report of CHECK, which is done, as pieces for RENDER-PIECES, the keys
marked in them to be shown as keys."
  (let ((*self-check-pieces* '()))
    (write-self-check-report check)
    (reverse *self-check-pieces*)))

(defun self-check-report (check)
  "The text of the report of CHECK, which is done."
  (values (pieces-text (self-check-pieces check) :keys t)))

(defun drawing-choice (drawing)
  "The way of drawing the window to use, as *GUI-RENDERER* names it, from
DRAWING, a list of (RENDERER . FIGURES) the standard way first
\(FRONTEND-MEASURE-DRAWING): another way only when it showed a twentieth
more of the keys held, or as many, a key's frame a tenth sooner and a
millisecond at least, and the slowest of twenty no slower; else the
standard, so that ways alike within what a measure of seconds tells apart
keep the standard. A way GTK fell back from (:INSTEAD in its figures) counts as
not measured."
  (let* ((measured (remove-if (lambda (way) (or (null (cdr way)) (getf (cdr way) :instead))) drawing))
         (standard (first measured)))
    (if (null standard)
        (car (first drawing))
        (car (reduce (lambda (best other)
                       (let ((b (cdr best)) (o (cdr other)))
                         (if (or (> (getf o :frames) (* 21/20 (getf b :frames)))
                                 (and (>= (getf o :frames) (getf b :frames))
                                      (< (getf o :median) (min (* 9/10 (getf b :median)) (- (getf b :median) 1)))
                                      (<= (getf o :slowest) (getf b :slowest))))
                             other
                             best)))
                     (rest measured) :initial-value standard)))))

(defun drawing-words (drawing in-use)
  "What the report says of DRAWING (see DRAWING-CHOICE): each way's figures,
and which to use, IN-USE being the way the settings ask for; for :FAR, why
nothing was measured."
  (cond
    ((eq drawing :far)
     (list "Not measured: the editor runs on another machine, and may open no window on your desktop"))
    (drawing
     (let ((choice (drawing-choice drawing))
           (usable (some (lambda (way) (and (cdr way) (not (getf (cdr way) :instead)))) drawing)))
       (append
        (loop for (renderer . figures) in drawing
              for instead = (getf figures :instead)
              collect (if figures
                          (format nil "~a: ~@[not to be had here, GTK drew with ~a instead: ~]~
~,1f ms from a key to its frame (~,1f ms the slowest of twenty), ~
~d frames for ~d keys held"
                                  (tuatara.frontend:renderer-words renderer) instead
                                  (getf figures :median) (getf figures :slowest)
                                  (getf figures :frames) (getf figures :keys))
                          (format nil "~a: could not be measured" (tuatara.frontend:renderer-words renderer))))
        (list (cond ((not usable)
                     "None of these ways could be had here, so none is the faster")
                    ((eq choice in-use)
                     (format nil "~a is the faster here, and the one in use" (tuatara.frontend:renderer-words choice)))
                    (t (format nil "~a is the faster here: (setf *gui-renderer* ~(~s~)) in the init file"
                               (tuatara.frontend:renderer-words choice) choice)))))))))

(define-major-mode self-check-mode help-mode
  "The report of \\[self-check], its tables in columns that wrapping would
break: a long line runs on past the window's edge."
  :lighter "Self-check" :interactive nil)

(defmethod mode-wraps-p ((mode self-check-mode))
  "The report's tables are not wrapped."
  nil)

(defun show-self-check-report (check)
  "Show the report of CHECK, which is done, as help in *Self-check*, from its
start; \\<help-mode>\\[revert-buffer] there checks again, the report shown
meanwhile until the new one is ready."
  (let ((pieces (self-check-pieces check)) (shown nil))
    (show-help-pieces (lambda ()
                        ;; made again: checked again, in the background
                        (if shown (self-check) (setf shown t))
                        pieces)
                      :name "*Self-check*" :mode 'self-check-mode)))

(define-command self-check (:cursors :once)
  "Show what each language and major mode has here.
For each language, whether its tree-sitter grammar is found, and whether each
set of its rules is there and works (colours, indentation, selection, other
languages inside it, local names, definitions), with its formatter and
language server; then each major mode with its language, comment marker, tabs
and the files it is chosen for; then what failed, and why, settings holding a
value they do not take among it. Where the init file and grammars are, how the
editor reaches the clipboard, and whether the sandbox that shuts in the
programs decoding files works (bubblewrap, bwrap: no network, no file but the
one decoded), and which programs decode which files, come first. In a window,
how fast it is drawn each way it can be \(GL, Vulkan: *GUI-RENDERER*),
measured by a copy of Tuatara opened for a moment for each and holding a key
down, and which way to use; an editor on another machine than the window
measures none, and says so. In the report, \\<help-mode>\\[revert-buffer]
checks again and \\[quit-window] closes it."
  (if (self-check-running)
      (message "Already checking; the report comes when it is ready")
      (take-in-soon (start-self-check) *self-check-wait* "Checking the languages' rules"
                    (format nil "~:[~;a window opening for a moment for each way of drawing; ~]~
the report comes when it is ready"
                            (and *editor* (not (self-check-window-far-p))
                                 (tuatara.frontend:frontend-renderers (editor-frontend *editor*)))))))
