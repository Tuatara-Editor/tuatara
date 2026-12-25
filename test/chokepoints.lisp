;;;; test/chokepoints.lisp --- Only the files meant to do a dangerous or central thing do it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Starting programs, reading environment variables, writing and removing
;;;; files and naming colours each have a place in the code. A new use of one
;;;; elsewhere fails here, so that it is added to the place that exists, or
;;;; to the list of exceptions below with a reason. An exception whose file no
;;;; longer does the thing fails too, so the lists stay short.

(in-package #:tuatara.tests)

(defvar *core-tokens* nil
  "The tokens of each core source file, as (RELATIVE-NAME . TOKENS), while a chokepoint test runs; NIL otherwise.")

(defun core-tokens ()
  "The tokens (TEXT-TOKENS) of each core source file, as (RELATIVE-NAME . TOKENS)."
  (or *core-tokens*
      (loop for file in (core-source-files)
            collect (cons (tree-relative-name file)
                          (text-tokens (coerce (uiop:read-file-string file :external-format :utf-8) 'simple-string))))))

(defun token-runs (tokens length)
  "The runs of LENGTH successive TOKENS, each as a list."
  (loop for rest on tokens while (nthcdr (1- length) rest) collect (subseq rest 0 length)))

(defun token-matches-p (token name)
  "True when TOKEN, as written, is the symbol called NAME with any package prefix (any number of colons) or none,
or the keyword NAME when NAME starts with a colon. A NAME that starts with \"*:\" matches only with a prefix."
  (if (uiop:string-prefix-p "*:" name)
      (and (find #\: token :start 1) (string= (token-base token) (subseq name 2)))
      (string= (token-base token) name)))

(defun files-doing (&rest patterns)
  "The files of the core where a run of tokens matches one of PATTERNS, sorted. A pattern is a list with one element
for each token of the run: a name or a list of names (TOKEN-MATCHES-P)."
  (flet ((matches (element token)
           (some (lambda (name) (token-matches-p token name)) (if (listp element) element (list element)))))
    (sort (loop for (file . tokens) in (core-tokens)
                when (some (lambda (pattern)
                             (some (lambda (run) (every #'matches pattern run)) (token-runs tokens (length pattern))))
                           patterns)
                  collect file)
          #'string<)))

(defun chokepoint-problems (found allowed)
  "Lines saying which of the files FOUND are not in ALLOWED (rows of (FILE REASON)), and which rows of ALLOWED are
not in FOUND."
  (append (loop for file in found unless (assoc file allowed :test #'string=)
                collect (format nil "~a does it, and is not allowed to" file))
          (loop for (file) in allowed unless (member file found :test #'string=)
                collect (format nil "~a is allowed to do it, and does not: remove the exception" file))))

(defmacro define-chokepoint (name (&rest patterns) allowed documentation)
  "Define the test (definitions NAME): the files of the core where a run of tokens matches one of PATTERNS
\(FILES-DOING) are the ones in ALLOWED, rows of (FILE REASON), and no others."
  `(define-test (definitions ,name)
     :description ,documentation
     (let* ((*core-tokens* (core-tokens))
            (problems (chokepoint-problems (files-doing ,@(mapcar (lambda (pattern) `',pattern) patterns)) ',allowed)))
       (false problems "~{~%  ~a~}" problems))))

(define-chokepoint programs-started
  ((("run-program" "launch-program")))
  (("src/io/programs.lisp" "the one place that starts programs: limits, environment, sessions and confinement"))
  "Programs are started in programs.lisp alone (START-PROGRAM and what is built on it).")

(define-chokepoint prefix-argument-set
  (("setf" "editor-prefix-argument"))
  (("src/command/editor.lisp" "SET-PREFIX, which sets the argument and whether it was typed as a number together"))
  "The prefix argument is set with SET-PREFIX alone, so that PREFIX-COUNT never tells of an argument before.")

(define-chokepoint environment-read
  ((("getenv" "getenv-absolute-directory" "posix-getenv")))
  (("src/runtime/resources.lisp" "OWN-VARIABLE, the one way the editor reads a variable of its own environment"))
  "Environment variables are read with OWN-VARIABLE (or OWN-DIRECTORY) for the editor's own, and with PROGRAM-VARIABLE
for the environment a program is started with. Packages have uiop's getenv from the API.")

(define-chokepoint files-written
  ((":direction" (":output" ":io"))
   (("write-string-into-file" "with-output-file"))
   (("o-wronly" "o-rdwr" "o-creat" "o-append" "o-trunc")))
  (("src/io/in-place.lisp" "writing changes into a file where it is")
   ("src/io/operations.lisp" "the file operations: copy, make, move")
   ("src/io/posix.lisp" "the descriptor-level writing every other writer is built on")
   ("src/io/whole-files.lisp" "files written whole, appended to, and lock files")
   ("src/io/save.lisp" "saving a buffer: the write, the temporary copy and the lock")
   ("src/runtime/locks.lisp" "the logs sessions share, rotated by their own code")
   ("src/program/client.lisp" "opens /dev/null for the daemon's output")
   ("src/program/main.lisp" "opens the terminal to write to it")
   ("src/program/man-pages.lisp" "writes the man pages into the build directory")
   ("frontends/tui/tui.lisp" "the shared memory object of a picture")
   ("frontends/gtk/window.lisp" "the files of the window's drawing measurement"))
  "A file is written by the file layer (src/io), and in the few other files that make a file of their own kind.")

(define-chokepoint descriptors-copied
  ((("*:dup" "*:pipe")))
  (("src/io/sandbox.lisp" "copies of a descriptor made to be handed to the program shut in"))
  "A descriptor is copied with DUPLICATE-FD and a pipe made with NEW-PIPE, which programs started do not get.")

(define-chokepoint files-removed
  ((("delete-file" "rename-file" "*:rename" "*:unlink" "*:rmdir" "delete-file-if-exists" "delete-directory-tree")))
  (("src/io/posix.lisp" "the descriptor-level calls every other remover is built on")
   ("src/io/save.lisp" "removing a temporary copy a save did not finish")
   ("src/runtime/locks.lisp" "rotating the logs sessions share")
   ("frontends/tui/tui.lisp" "removing a picture's shared memory object")
   ("lisp/files/archives.lisp" "removing the directory an archive was opened into")
   ("lisp/files/grammars.lisp" "replacing a downloaded grammar's library")
   ("lisp/packages/compile-apart.lisp" "the compiled core and the request files of a compile")
   ("lisp/packages/fetch.lisp" "moving a fetched package into its place")
   ("lisp/packages/loading.lisp" "a package's compiled files")
   ("lisp/packages/signing.lisp" "a file made to check a signature")
   ("lisp/search/indexed.lisp" "the files of a search index")
   ("src/package.lisp" "names the removing calls only, to have them called and not copied in"))
  "A file is renamed or removed by the file layer (src/io), and in the few other files that clean up what they made.")

(define-chokepoint pdf-values-paid-for
  (("pdf-indirect-held"))
  (("lisp/viewers/pdf-reader.lisp"
    "PDF-INDIRECT-VALUE, which counts each value given; the scan of a file lets go of them"))
  "The value of an object of a PDF is had from PDF-INDIRECT-VALUE alone, which counts it against the reading.")

(define-chokepoint dates-asked-one-way
  ((("read-org-date" "read-date")))
  (("lisp/api.lisp" "exports READ-DATE to packages")
   ("lisp/calendar/calendar.lisp" "READ-DATE itself, and the calendar's own questions: Go to date and a month")
   ("lisp/org/repeat-menu.lisp" "ORG-ASK-DATE, the one way a date for the agenda is asked")
   ("lisp/org/schedule.lisp" "READ-ORG-DATE, the inner part of ORG-ASK-DATE, and its time question"))
  "Every question asking a date for the agenda goes through ORG-ASK-DATE; READ-ORG-DATE and READ-DATE are called
only where they are made and by the calendar's own questions.")

(defun colour-literal-p (string)
  "True when STRING, the text of a string literal, is a colour written as #rgb, #rrggbb or #rrggbbaa."
  (and (cl-ppcre:scan "^#(?:[0-9a-fA-F]{3}|[0-9a-fA-F]{6}|[0-9a-fA-F]{8})$" string) t))

(defun files-naming-colours ()
  "The files of the core, but lisp/theme.lisp, where a string literal is a colour (COLOUR-LITERAL-P). A docstring
that says \"#abcdef\" among other words is not one."
  (sort (loop for file in (core-source-files)
              for name = (tree-relative-name file)
              when (and (string/= name "lisp/theme.lisp")
                        (some #'colour-literal-p
                              (text-strings (coerce (uiop:read-file-string file :external-format :utf-8)
                                                    'simple-string))))
                collect name)
        #'string<))

(define-test (definitions colours-named-in-the-theme)
  :description "A colour is written as a string \"#rrggbb\" (or #rgb, #rrggbbaa) only in lisp/theme.lisp, where
the faces are defined."
  (let ((found (files-naming-colours)))
    (false found "Colour literals outside lisp/theme.lisp: ~{~%  ~a~}" found)))

(define-test (definitions chokepoint-names-match-with-any-prefix)
  :description "A call is found whatever its package prefix: one colon, two, or none."
  (let ((*core-tokens* (list (cons "a.lisp" (text-tokens "(sb-posix::unlink x)
                                                          (uiop/filesystem:delete-file-if-exists y)"))
                             (cons "b.lisp" (text-tokens "(cl:rename-file x y)"))
                             (cons "c.lisp" (text-tokens "(rename-file x y) (let ((unlink 1)) unlink)")))))
    (is equal '("a.lisp" "b.lisp" "c.lisp") (files-doing '(("delete-file-if-exists" "rename-file" "*:unlink"))))
    (is equal '("a.lisp") (files-doing '(("*:unlink"))))
    (is equal '("b.lisp" "c.lisp") (files-doing '(("rename-file"))))))

(define-test (definitions colour-literals-are-found-by-their-text)
  :description "A string that is a colour is found wherever it is, even after a semicolon; a docstring saying one is not."
  (true (colour-literal-p "#abc"))
  (true (colour-literal-p "#A0B1C2"))
  (true (colour-literal-p "#a0b1c2d3"))
  (false (colour-literal-p "The colour #abcdef is bright"))
  (is equal '("a ; #abcdef") (text-strings "(foo \"a ; #abcdef\") ; \"#123456\"")))

(defun core-text-matches (pattern &key except)
  "Where PATTERN, a regular expression, matches in the core's source files and
EXCEPT, another, does not match what it found: (FILE LINE TEXT) lists."
  (loop for file in (core-source-files)
        for text = (uiop:read-file-string file :external-format :utf-8)
        append (loop for (start end) on (cl-ppcre:all-matches pattern text) by #'cddr
                     for found = (subseq text start end)
                     unless (and except (cl-ppcre:scan except found))
                       collect (list (tree-relative-name file) (file-line-number text start) found))))

(define-test (definitions jobs-said-done-by-publish)
  ;; a job's status is set where its work runs by PUBLISH alone, so that what the work made is seen whole by who
  ;; sees the job ended, on processors that show writes out of order too
  (is equal '() (core-text-matches "\\S+\\s+\\([a-z-]+-status job\\) :(done|stopped)" :except "publish|\\(eq ")))

(define-test (definitions refusals-of-one-sentence-end-without-a-full-stop)
  ;; a refusal is shown in the echo area as other messages are: one sentence, no full stop after it
  (is equal '() (core-text-matches "\\(refuse\\s+\"([^\"\\\\]|\\\\.)*\\.\"" :except "\\. [A-Z]")))
