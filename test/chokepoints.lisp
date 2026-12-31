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

(define-chokepoint threads-started
  ((("make-thread")))
  (("src/runtime/threads.lisp" "MAKE-GUARDED-THREAD, what starts every other thread")
   ("frontends/gtk/window.lisp" "the editor's own thread beside the window's, which is no work in the background"))
  "Threads are started with MAKE-GUARDED-THREAD, so that what goes wrong in one never ends the editor.")

(define-chokepoint timers-made
  ((("make-timer" "schedule-timer")))
  ()
  "What is to be done later is done with CALL-LATER: SBCL's timers start a thread each time, past STARTING-ALONE.")

(define-test (definitions threads-and-programs-started-alone)
  ;; one started past STARTING-ALONE can stop the whole editor for ever
  (labels ((past (form)
             "The names of what FORM starts outside STARTING-ALONE."
             (cond ((symbolp form)
                    (and (member (symbol-name form) '("MAKE-THREAD" "RUN-PROGRAM" "LAUNCH-PROGRAM") :test #'string=)
                         (list (symbol-name form))))
                   ((atom form) '())
                   ((and (symbolp (first form)) (string= (symbol-name (first form)) "STARTING-ALONE")) '())
                   (t (mapcan #'past (form-parts form))))))
    (is equal '("MAKE-THREAD") (past '(let ((a 1)) (list a (sb-thread:make-thread #'f)))))
    (is equal '() (past '(let ((a 1)) (starting-alone (sb-thread:make-thread #'f)))))
    (is equal '() (loop for file in (core-source-files)
                        append (loop for form in (source-file-forms file)
                                     when (past form)
                                       collect (list (tree-relative-name file) (second form)))))))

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
   ("src/runtime/locks.lisp" "a file opened for writing to have its lock taken")
   ("src/runtime/logs.lisp" "the logs sessions share, rotated by their own code")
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
   ("src/runtime/logs.lisp" "rotating the logs sessions share")
   ("frontends/tui/tui.lisp" "removing a picture's shared memory object")
   ("lisp/files/archives.lisp" "removing the directory an archive was opened into")
   ("src/package.lisp" "names the removing calls only, to have them called and not copied in"))
  "A file is renamed or removed by the file layer (src/io), and in the few other files that clean up what they made.")

(defparameter *writing-tokens*
  '("*:mkdir" "*:rmdir" "*:rename" "*:unlink" "*:chmod" "*:fchmod" "*:chown" "*:lchown" "*:fchown" "*:mkfifo" "*:mknod"
    "*:symlink" "*:link" "*:truncate" "*:utime" "*:utimes" "*:mkstemp" "*:mkdtemp" "*:mktemp"
    "o-creat" "o-trunc" "o-append" "o-wronly" "o-rdwr"
    "%mkdirat" "%linkat" "%linkat-named" "%symlinkat" "%unlinkat" "%renameat2" "%fchmodat" "%fchmod" "%utimensat"
    "%futimens" "%lsetxattr" "%fsetxattr" "%bind"
    "ensure-directories-exist" "ensure-all-directories-exist" "delete-file" "delete-file-if-exists"
    "delete-directory-tree" "delete-empty-directory" "delete-directory" "*:unix-mkdir" "call-with-output-file"
    "write-byte-vector-into-file" "rename-file" "rename-file-overwriting-target" "copy-file"
    "write-string-into-file" "with-output-file" "with-temporary-file" "compile-file" "save-lisp-and-die")
  "The names in a definition's text by which it makes, opens for writing, changes or takes away a file itself
\(TOKEN-MATCHES-P has them), beside what WRITING-CALL-P sees.")

(defparameter *writing-programs*
  '("cp" "mv" "ln" "install" "tar" "touch" "rm" "mkdir" "rmdir" "dd" "tee" "truncate" "chmod" "chown" "rsync")
  "Programs that write, by the names they are started by.")

(defun writing-call-p (tokens)
  "True when TOKENS, a definition's (DEFINITIONS-OF), open a file with a :direction other than :input or :probe, a
form or a variable too, or start a program that writes (*WRITING-PROGRAMS*) or whose :output or :error is a file."
  (flet ((any-p (names) (some (lambda (token) (some (lambda (name) (token-matches-p token name)) names)) tokens))
         (given-p (keys harmless)
           ;; a key after a key is that one's value
           (loop for before = nil then one
                 for (one next) on tokens
                   thereis (and next (member one keys :test #'equal) (not (member before keys :test #'equal))
                                (not (member next harmless :test #'equal))))))
    (or (loop for (one next) on tokens
                thereis (and (equal one ":direction") (member next '(":output" ":io") :test #'equal)))
        (and (any-p '("open" "with-open-file")) (given-p '(":direction") '(":input" ":probe")))
        (and (any-p '("run-program" "start-program" "launch-program"))
             (or (some (lambda (token) (char= (char token 0) #\")) tokens)
                 (given-p '(":output" ":error" ":error-output")
                          '(":string" ":stream" ":lines" ":output" "nil" "t")))))))

(defparameter *writing-questions*
  '("check-writing" "check-tree-writing" "call-with-parent" "call-with-directory" "writing-refusal" "refusal-words")
  "The names of what asks whether something may be written at a place, before it is.")

;; What the test does not see: a name here lets by a definition of that name in any file; a definition that asks of one
;; place and writes another; a call through a variable, or one a macro makes; numbers for the flags of open; a form with
;; no name of its own, such as a let or a lambda put on a hook at the top of a file; and a program named elsewhere than
;; in the definition that starts it.
(defparameter *writers-that-do-not-ask*
  '(;; given what is held open or named by a caller, who asks: each such caller is looked at in its turn
    ("rename-entry" :given) ("rename-without-replacing" :given) ("symbolic-link-at" :given)
    ("make-directory-at" :given) ("copy-open-file" :given) ("delete-entry-at" :given) ("remove-entry-at" :given)
    ("unlink-entry-at" :given) ("open-unnamed-at" :given) ("open-new-entry" :given) ("call-with-new-entry" :given)
    ("link-unnamed-at" :given) ("copy-xattrs" :given) ("give-mode" :given) ("take-over-file" :given)
    ("rename-new-copy" :given) ("copy-entry-at" :given) ("copy-file-at" :given) ("copy-open-contents" :given)
    ("set-fd-modification-time" :given) ("remove-copied-name" :given) ("open-locked-directory" :given)
    ("open-to-its-owner" :given)
    ;; what it takes away it made itself, once that was asked
    ("take-away-new-copy" "a new text not to be kept, made where that was asked")
    ("take-away-part-written" "a file a write that failed has just made, and that very file alone")
    ("close-named-pipe" "a pipe of OPEN-NAMED-PIPE's, which asked")
    ("extract-archive-copy" "the empty directory ENSURE-DIRECTORIES, which asks, made for it")
    ("backup-copy" "BACKUP-PATH asks for it")
    ("copy-to-free-name" "CREATE-FREE-FILE asks for it")
    ("put-back" "a file its two callers opened for writing, which asked")
    ("start-heartbeat" "a journal it is given, made where that was asked")
    ("start-program" "its caller names where the output goes, and is looked at by that")
    ("call-with-program" "its caller names where the output goes, and is looked at by that")
    ("start-sandbox" "the output goes to its caller, and the program is shut in")
    ("start-helper" "the output goes to a socket")
    ("sftp-start-ssh" "what ssh says goes into the link's own directory, made for it")
    ("start-master" "what ssh says goes into the link's own directory, made for it")
    ;; nothing on a disk is changed
    ("open-named-pipe-to-write" "a pipe there already, which no octet reaches the disk by")
    ("open-to-lock" "opened to lock it, never written, nor made")
    ("daemon-output" "/dev/null, where there is no log")
    ("open-terminal-device" "the terminal")
    ("make-shared-picture" "a shared memory object, in /dev/shm")
    ("ask-terminal" "a shared memory object, in /dev/shm")
    ("forget-shared-pictures" "shared memory objects, in /dev/shm")
    ;; below what can ask, by a path that was asked of where it was chosen
    ("open-rotated-log" "OPEN-SESSION-LOG asks, and what sets *DEBUG-LOG-PATH*")
    ("open-debug-log" "what sets *DEBUG-LOG-PATH* asks")
    ;; no part of a session: run by who builds or measures Tuatara
    ("write-man-pages" "into the build's directory") ("write-bash-completion" "into the build's directory")
    ("measure-and-write-drawing" "a measurement asked for by its own argument")
    ("drawing-sample" "a measurement asked for by its own argument"))
  "The definitions that write without asking (*WRITING-QUESTIONS*) whether they may, each (NAME WHY): WHY a string,
or :GIVEN for one its callers ask for, which counts among *WRITING-TOKENS* then.")

(defun definitions-of (text)
  "The top-level definitions of TEXT, a source file's, each (NAME . TOKENS), its docstrings and comments left out.
The name of a program that writes (*WRITING-PROGRAMS*), a string by itself, is a token with its quotes on."
  (let ((text (coerce text 'simple-string)))
    (loop for (start end) in (top-level-forms text)
          for (operator name) = (multiple-value-list (form-head text start))
          when (and name (not (member (token-base operator) '("defpackage" "declaim" "in-package" "define-c-function")
                                      :test #'string=)))
            collect (cons name (append (cddr (text-tokens (subseq text start end)))
                                       (loop for program in *writing-programs*
                                             for quoted = (format nil "\"~a\"" program)
                                             when (search quoted text :start2 start :end2 end) collect quoted))))))

(defun unasked-writers (sources allowed)
  "What of SOURCES, the core's files as (NAME . TEXT), writes without asking and is not among ALLOWED
\(*WRITERS-THAT-DO-NOT-ASK*), and what is there for nothing, a line each."
  (let* ((given (loop for (name why) in allowed when (eq why :given) collect name))
         (writing (append given *writing-tokens*)) (found '()))
    (labels ((any-p (names tokens)
               (some (lambda (token) (some (lambda (name) (token-matches-p token name)) names)) tokens))
             (writes-p (tokens)
               (or (any-p writing tokens) (writing-call-p tokens))))
      (append (loop for (file . text) in sources
                    append (loop for (name . tokens) in (definitions-of text)
                                 when (and (writes-p tokens) (not (any-p *writing-questions* tokens)))
                                   do (push name found)
                                   and unless (assoc name allowed :test #'string=)
                                         collect (format nil "~a: ~a writes and does not ask whether it may"
                                                          file name)))
              (loop for (name) in allowed unless (member name found :test #'string=)
                    collect (format nil "~a is let write without asking, and does not: remove it" name))))))

(define-test (definitions writers-ask-first)
  :description "Whatever makes, changes or removes a file asks first whether it may, but for those listed with a reason."
  (let ((problems (unasked-writers (loop for file in (core-source-files)
                                         collect (cons (tree-relative-name file)
                                                       (uiop:read-file-string file :external-format :utf-8)))
                                   *writers-that-do-not-ask*)))
    (false problems "Ask with CHECK-WRITING or CALL-WITH-PARENT, or say why not in ~
                     *WRITERS-THAT-DO-NOT-ASK*: ~{~%  ~a~}"
           problems)))

(define-test (definitions writers-that-do-not-ask-are-found)
  (flet ((problems (text &rest allowed) (length (unasked-writers (list (cons "a.lisp" text)) allowed))))
    ;; by a call of the system's, by a flag, and by one that leaves the question to it
    (is = 1 (problems "(defun make (p) (sb-posix:mkdir p 7))"))
    (is = 1 (problems "(defun make (p) (sb-posix:open p (logior sb-posix:o-creat 1)))"))
    (is = 1 (problems "(defun low (fd) (sb-posix:fchmod fd 0)) (defun high (p) (low (sb-posix:open p 0)))"
                      '("low" :given)))
    (is = 0 (problems "(defun make (p) (check-writing p \"make\") (sb-posix:mkdir p 7))"))
    (is = 0 (problems "(defun make (p) (sb-posix:mkdir p 7))" '("make" "a reason")))
    (is = 1 (problems "(defun make (p) (with-open-file (o p :direction :output) (print 1 o)))"))
    ;; by a direction told only as it runs, by a program that writes, and by one whose output is a file
    (is = 1 (problems "(defun make (p new) (open p :direction (if new :output :input)))"))
    (is = 1 (problems "(defun make (p way) (with-open-file (o p :direction way) o))"))
    (is = 1 (problems "(defun make (p) (uiop:run-program (list \"cp\" p \"/x\")))"))
    (is = 1 (problems "(defun make (p) (uiop:run-program '(\"ls\") :output p))"))
    (is = 1 (problems "(defun make (p) (tuatara.io:start-program (list \"ls\") :output (path p)))"))
    (is = 1 (problems "(defun make (p) (sb-ext:delete-directory p))"))
    (is = 0 (problems "(defun look (p) (uiop:run-program (list \"ls\" p) :output :string :error-output nil))"))
    (is = 0 (problems "(defun look (p) (uiop:launch-program p :output :stream :error :output :wait t))"))
    (is = 0 (problems "(defun look (p) (list \"cp\" p))"))
    ;; what only reads, speaks of it in words, or has a name like it
    (is = 0 (problems (format nil "(defun look (p) \"A mkdir.\" (list (truncate p) (open p :direction :input) ~
                                   (sb-posix:open p sb-posix:o-rdonly) link)) ; mkdir")))
    ;; let do what it does not do
    (is = 1 (problems "(defun look (p) p)" '("look" "a reason")))))

(define-chokepoint patterns-read-one-way
  ((("*:parse-string")))
  (("src/syntax/regex-syntax.lisp" "ENGINE-TREE, which counts how deep the pattern goes before cl-ppcre reads it"))
  "A pattern is read by ENGINE-TREE alone, as cl-ppcre's parser uses up the stack on one nested too deep.")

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

(define-test (definitions losses-in-questions-are-warnings)
  ;; what a question says is lost for good is (TEXT . :WARNING), always in view, never a plain line beside it
  (is equal '() (core-text-matches (format nil ":details\\s+(\\(format nil\\s+)?\"[^\"]*(~{~a~^|~})[^\"]*\""
                                           '("undone" "put back" "got back" "lost" "taken away" "this branch go")))))

(define-test (definitions names-asked-about-written-out-once)
  ;; NAMES-SHOWN and LIST-QUESTION write out the control characters of a name: what gives them the names (:NAME-OF) gives
  ;; them as they are
  (labels ((given-written-out (form)
             (when (consp form)
               (or (and (symbolp (first form))
                        (member (symbol-name (first form)) '("NAMES-SHOWN" "LIST-QUESTION") :test #'string=)
                        (let ((name-of (rest (member :name-of (form-parts form)))))
                          (and name-of (find 'escape-controls (alexandria:flatten (list (first name-of)))
                                             :test #'string=))))
                   (some #'given-written-out (form-parts form))))))
    (is equal '() (loop for file in (core-source-files)
                        append (loop for form in (source-file-forms file)
                                     when (given-written-out form)
                                       collect (list (tree-relative-name file) (second form)))))))

;;; What a condition caught says, only through FAILURE-WORDS

(define-chokepoint error-log-written
  (("*error-output*"))
  (("src/runtime/debug.lisp" "WRITE-ERROR-LOG, the one way the running editor writes its error log")
   ("src/program/main.lisp" "what the command line is told, before an editor runs or after it")
   ("src/program/client.lisp" "what a client's terminal is told")
   ("src/program/ssh.lisp" "what a client's terminal is told of ssh")
   ("src/program/desktop.lisp" "what the command line is told of the desktop entries")
   ("frontends/tui/tui.lisp" "the log kept in memory, given to the terminal as the editor ends")
   ("lisp/modes/lisp.lisp" "bound to what Lisp evaluated prints")
   ("lisp/packages/loading.lisp" "bound to what compiling a package prints")
   ("lisp/packages/sandbox-call.lisp" "what a package shut in prints, in a process of its own"))
  "The error log, stderr.log or a daemon's, is written by WRITE-ERROR-LOG, which leaves out what a variable marked
secret holds.")

(define-chokepoint texts-cut-as-they-are
  (("shorten-string"))
  (("lisp/api.lisp" "names it for the packages")
   ("src/display/package.lisp" "exports it")
   ("src/display/width.lisp" "defines it, and SHORTEN-TOLD, which hides first")
   ("lisp/packages/signing.lisp" "a signer's name")
   ("lisp/modes/csv.lisp" "a column's name in the mode line")
   ("lisp/modes/lisp.lisp" "the values evaluated, put in a text")
   ("lisp/org/dblock.lisp" "a headline in a clock table")
   ("lisp/org/latex-import.lisp" "a note made of a file")
   ("lisp/org/docx-read.lisp" "a note made of a file")
   ("lisp/org/office-read.lisp" "a note made of a file")
   ("lisp/org/office-package.lisp" "a note made of a file")
   ("lisp/org/odf-read.lisp" "a note made of a file"))
  "A text to be said or logged is cut by SHORTEN-TOLD, which takes out what a variable marked secret holds before the
cut: half a secret is not found afterwards.")

(defparameter *raw-conditions-file* (asdf:system-relative-pathname :tuatara "test/api/raw-conditions.sexp")
  "The definitions that say a condition caught in its own words, a row (PATH NAME COUNT) each.")

(defparameter *log-writers* '("DEBUG-REPORT" "QUEUE-DEBUG-REPORT" "WRITE-ERROR-LOG" "LOG-MESSAGE")
  "The functions that write in a log, by name.")

(defparameter *condition-tellers*
  '("MESSAGE" "ECHO" "HOST-SAY-PROBLEM" "SAY-ENDING" "SAY-WITH-COMMAND-MESSAGES" "PRINC-TO-STRING" "PRIN1-TO-STRING"
    "PRINC" "PRIN1" "FORMAT" "REFUSE" "ERROR" "CERROR" "WARN")
  "The functions that say something, or make the words of a condition or of another condition, by name.")

(defun source-file-forms (file)
  "The forms of the Lisp source FILE, read in the packages it names, nothing of it run but its IN-PACKAGE forms."
  (with-open-file (in file :external-format :utf-8)
    (let ((*package* (find-package :cl-user)))
      (loop for form = (read in nil in)
            until (eq form in)
            when (and (consp form) (eq (first form) 'in-package))
              do (setf *package* (or (find-package (second form)) *package*))
            collect form))))

(defun form-parts (form)
  "The parts of FORM, a list, to be looked through: its elements, those of what a comma stands before too."
  (loop for rest = form then (cdr rest)
        while (consp rest) collect (car rest)))

(defun raw-condition-sayings (form)
  "The places in FORM where a condition caught there is said in its own words: a list of the names of the functions
it is given to, of *LOG-WRITERS* or *CONDITION-TELLERS*. A condition is the variable of a clause of HANDLER-CASE and
the like, of a handler of HANDLER-BIND, of WITH-FAILURE-SAID, an argument called CONDITION or FAILURE, the second value
of IGNORE-ERRORS, or another variable bound to one of these. Given to FAILURE-WORDS, TYPE-OF or a reader it is not
said, nor signalled again as it is."
  (let ((found '()))
    (labels ((named (thing names) (and (symbolp thing) (member (symbol-name thing) names :test #'string=)))
             (raw-p (part conditions)
               ;; PART gives the condition itself, or words made of it
               (cond ((symbolp part) (member part conditions))
                     ((consp part)
                      (and (named (first part) '("OR" "AND" "IF" "WHEN" "UNLESS" "PROGN" "LIST" "APPLY" "FORMAT"))
                           (some (lambda (p) (raw-p p conditions)) (rest (form-parts part)))))))
             (arguments (list)
               (loop for argument in (form-parts list)
                     for name = (if (consp argument) (first argument) argument)
                     when (named name '("CONDITION" "FAILURE")) collect name))
             (clause (clause conditions)
               ;; (TYPE (VARIABLE) BODY...)
               (if (and (consp clause) (consp (cdr clause)) (listp (second clause)))
                   (dolist (part (cddr (form-parts clause)))
                     (walk part (append (remove-if-not #'symbolp (form-parts (second clause))) conditions)))
                   (walk clause conditions)))
             (walk-all (forms conditions)
               (dolist (form forms) (walk form conditions)))
             (walk (form conditions)
               (cond ((sb-int:comma-p form) (walk (sb-int:comma-expr form) conditions))
                     ((and (consp form) (not (eq (first form) 'quote)))
                      (walk-call (first form) (form-parts (rest form)) conditions))))
             (walk-call (operator rest conditions)
               (cond ((named operator '("HANDLER-CASE"))
                      (walk (first rest) conditions)
                      (dolist (c (rest rest)) (clause c conditions)))
                     ((named operator '("HANDLING-ERRORS-REPORTED"))
                      (walk (second rest) conditions)
                      (dolist (c (cddr rest)) (clause c conditions)))
                     ((named operator '("HANDLER-BIND"))
                      (dolist (binding (form-parts (first rest)))
                        (let ((handler (second (form-parts binding))))
                          (if (and (consp handler) (eq (first handler) 'lambda))
                              (clause (cons nil (rest handler)) conditions)
                              (walk handler conditions))))
                      (walk-all (rest rest) conditions))
                     ((named operator '("WITH-FAILURE-SAID"))
                      (walk-all (rest rest) (cons (second (form-parts (first rest))) conditions)))
                     ((named operator '("LET" "LET*"))
                      (let ((inside conditions))
                        (dolist (binding (form-parts (first rest)))
                          (when (consp binding)
                            (walk (second binding) inside)
                            (when (raw-p (second binding) inside) (push (first binding) inside))))
                        (walk-all (rest rest) inside)))
                     ((and (named operator '("MULTIPLE-VALUE-BIND")) (consp (second rest))
                           (eq (first (second rest)) 'ignore-errors))
                      (walk (second rest) conditions)
                      (walk-all (cddr rest) (append (rest (form-parts (first rest))) conditions)))
                     ((named operator '("DEFUN" "DEFMACRO" "LAMBDA"))
                      (walk-all rest (append (arguments (find-if #'consp rest)) conditions)))
                     (t
                      (when (and (or (named operator *log-writers*) (named operator *condition-tellers*))
                                 (some (lambda (part) (raw-p part conditions))
                                       ;; (error e) signals it again: whoever catches it then says it
                                       (if (named operator '("ERROR" "CERROR" "WARN")) (rest rest) rest)))
                        (push (symbol-name operator) found))
                      (walk operator conditions)
                      (walk-all rest conditions)))))
      (walk form '()))
    (nreverse found)))

(defun definition-name (form)
  "The name of the definition FORM in lower case, a method's with its first class; the form's own first words else."
  (string-downcase (let ((name (if (consp (rest form)) (second form) (first form))))
                     (if (consp name) (princ-to-string (first name)) (princ-to-string name)))))

(define-test (definitions conditions-said-through-failure-words)
  :description "No condition caught is written in a log in its own words, which may hold a secret at hand: FAILURE-WORDS
gives them. The places that say one so elsewhere are pinned in test/api/raw-conditions.sexp, a list that only gets
shorter: say a new one through FAILURE-WORDS, and take a row out when its place does."
  (let ((logged '()) (said '()))
    (dolist (file (core-source-files))
      (dolist (form (source-file-forms file))
        (when (consp form)
          (let* ((places (raw-condition-sayings form)) (path (tree-relative-name file)) (name (definition-name form))
                 (in-logs (count-if (lambda (place) (member place *log-writers* :test #'string=)) places)))
            (when (plusp in-logs) (push (list path name) logged))
            (when (> (length places) in-logs)
              (let ((row (find-if (lambda (row) (and (string= path (first row)) (string= name (second row)))) said)))
                (if row
                    (incf (third row) (- (length places) in-logs))
                    (push (list path name (- (length places) in-logs)) said))))))))
    (is equal '() logged)
    (let ((pinned (uiop:read-file-forms *raw-conditions-file*)) (said (sort said #'string< :key #'first)))
      (is equal '() (set-difference said pinned :test #'equal) "said raw, and not pinned so")
      (is equal '() (set-difference pinned said :test #'equal) "pinned, and no longer so: take the row out"))))

(define-test (definitions raw-conditions-are-seen)
  :description "The reading of the source sees a condition said raw in each way it is caught, and none that FAILURE-WORDS tells."
  (flet ((seen (text) (let ((*package* (find-package :tuatara.defaults))) (raw-condition-sayings (read-from-string text)))))
    (dolist (text '("(handler-case (f) (error (e) (message \"no: ~a\" e)))"
                    "(handling-errors-reported (\"x\") (f) (error (e) (log-message (format nil \"~a\" e))))"
                    "(handler-bind ((error (lambda (c) (tuatara.runtime:debug-report :error \"~a\" (or c 1))))) (f))"
                    "(defun failed (name condition) (format *error-output* \"~a ~a\" name condition))"
                    "(defmacro m () `(handler-case (f) (error (e) (message \"~a\" e))))"
                    "(handler-case (f) (error (e) (list (princ-to-string e))))"
                    "(handler-case (f) (error (e) (refuse \"no: ~a\" e)))"
                    "(handler-case (f) (error (e) (error \"no: ~a\" e)))"
                    "(handler-case (f) (error (e) (princ e out)))"
                    "(handler-case (f) (error (e) (format out \"~a\" e)))"
                    "(handler-case (f) (error (e) (let ((why e)) (log-message (format nil \"~a\" why)))))"
                    "(multiple-value-bind (v e) (ignore-errors (f)) (log-message (format nil \"~a\" e)))"))
      (true (seen text) "~a" text))
    (dolist (text '("(handler-case (f) (error (e) (message \"no: ~a\" (tuatara.runtime:failure-words e :said t))))"
                    "(handler-case (f) (error (e) (message \"no: ~a\" (type-of e))))"
                    "(handler-case (f) (error (e) (refuse \"no: ~a\" (tuatara.runtime:failure-words e :said t))))"
                    "(handler-case (f) (error (e) (error e)))"
                    "(handler-case (f) (error () (message \"no: ~a\" e)))"
                    "(let ((e 1)) (message \"~a\" e))"))
      (is equal '() (seen text) "~a" text))))
