;;;; lisp/git/run.lisp --- How the editor runs git: never through a shell, never on the editor's thread.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Every git command of the editor goes through RUN-GIT: the change gutter's
;;;; looks at a file, rimu's git column, the packages fetched and C-x g. Git is
;;;; never asked to fetch objects by itself or to run a file-system monitor, a
;;;; pager or a signature check: a repository's own settings can name programs
;;;; for those, and a repository from an archive or a download is not to be
;;;; trusted.

(in-package #:tuatara.git)

(defparameter *git-safety*
  '("--no-lazy-fetch" "--literal-pathspecs"
    "-c" "core.fsmonitor=false" "-c" "log.showSignature=false" "-c" "core.pager=cat")
  "Options every git command gets (RUN-GIT): no fetching of objects a partial
clone lacks, no file-system monitor, no signatures checked and no pager; and
the files named taken as they are, never as patterns (a file called * is
that file alone), but in the commands *GIT-OWN-PATHSPECS* names.
Obsolete as a name to bind since 0.90.51, and going at 1.0: use
RUN-GIT-PROGRAM's LAZY-FETCH to let git fetch what a partial clone lacks.")

(defparameter *git-english* (list "LC_ALL=C")
  "What git is given where the words it prints are looked for (a refused
delete, a stopped rebase, a bisection's end): its messages in English whatever
the language the person works in.")

(defparameter *git-own-pathspecs* '("stash")
  "The git commands given no paths that run git again on paths of their own
\(:/ for the whole tree), run without --literal-pathspecs, which would take
those as names of files.")

(defvar *git-versions* (make-hash-table :test 'equal :synchronized t)
  "The versions of the gits asked (GIT-VERSION), by the program's path: each
as GIT-VERSION-NUMBERS gives it, or NIL when it says none.")

(defun git-version-numbers (git)
  "The numbers of the version of the program GIT, as git --version prints it
\(git version 2.43.0 is (2 43 0)); NIL when it says none."
  (multiple-value-bind (output said code) (tuatara.io:filter-through-program (list git "--version") nil)
    (declare (ignore said))
    (and (eql code 0)
         (let* ((text (tuatara.text:lenient-string output))
                (start (position-if #'digit-char-p text)))
           (and start
                (loop for from = start then (1+ end)
                      for end = (position-if-not #'digit-char-p text :start from)
                      for number = (parse-integer text :start from :end end :junk-allowed t)
                      while number
                      collect number
                      while (and end (char= (char text end) #\.) (< (1+ end) (length text)))))))))

(defun git-version (&optional git)
  "The numbers of the version of the program GIT (GIT-VERSION-NUMBERS), the
git on your PATH when NIL, asked of each once a session; NIL when there is no
git or it says none."
  (let ((git (or git (tuatara.io:find-program "git"))))
    (and git
         (multiple-value-bind (version seen) (gethash git *git-versions*)
           (if seen
               version
               (setf (gethash git *git-versions*)
                     (ignoring-errors-reported ("asking ~a for its version" git) (git-version-numbers git))))))))

(defun git-version-at-least-p (least &optional git)
  "True when the program GIT, the git on your PATH when NIL, is of the version
LEAST, a list of numbers (2 41), or newer (GIT-VERSION)."
  (let ((version (git-version git)))
    (and version
         ;; a number missing counts as 0, so (2) is older than (2 0 5)
         (loop for want in least
               for have = (or (pop version) 0)
               do (cond ((> have want) (return t))
                        ((< have want) (return nil)))
               finally (return t)))))

(defun git-has-lazy-fetch-option-p (&optional git)
  "True when the program GIT, the git on your PATH when NIL, takes
--no-lazy-fetch (from version 2.43)."
  (git-version-at-least-p '(2 43) git))

(defun git-safety (arguments &key lazy-fetch git)
  "The options of *GIT-SAFETY* the program GIT, the git on your PATH when NIL,
is given to run with ARGUMENTS, leaving out what it does not know, and with
LAZY-FETCH --no-lazy-fetch."
  (let ((options (if (member (first (git-command-words arguments)) *git-own-pathspecs* :test #'equal)
                     (remove "--literal-pathspecs" *git-safety* :test #'string=)
                     *git-safety*)))
    (if (and (member "--no-lazy-fetch" options :test #'string=) (or lazy-fetch (not (git-has-lazy-fetch-option-p git))))
        (remove "--no-lazy-fetch" options :test #'string=)
        options)))

(defparameter *git-commands-leaving-the-work-tree*
  '("status" "log" "diff" "show" "blame" "cat-file" "rev-parse" "ls-files" "ls-tree" "for-each-ref" "rev-list"
    "describe" "merge-base" "show-ref" "symbolic-ref" "config" "grep" "check-ignore" "check-attr" "shortlog"
    "name-rev" "var" "version" "help" "hash-object" "branch" "tag" "fetch" "push" "remote" "notes"
    "update-ref" "reflog" "count-objects" "fsck" "diff-tree" "diff-index" "diff-files" "cherry" "range-diff"
    "update-index" "write-tree" "commit-tree" "mktree" "ls-remote" "verify-commit" "verify-tag")
  "The git commands that write nothing in a repository's working files (its
.git and its index aside). Every other command is taken to write there
\(GIT-WRITES-WORK-TREE-P), so that a command not named here is held to it
too; add and commit among them, which run programs the repository names on
its working files (clean filters).")

(defparameter *git-options-taking-values*
  '("-c" "-C" "--git-dir" "--work-tree" "--namespace" "--super-prefix" "--config-env" "--attr-source")
  "The options before git's command that take the next word as their value
when it is not written after an = (-C DIRECTORY).")

(defun git-command-words (arguments)
  "ARGUMENTS of git with the options before the command (-c NAME=VALUE, -C
DIRECTORY, --git-dir DIR, --no-pager and the like) left out: the command, then
its own."
  (loop while (and arguments (uiop:string-prefix-p "-" (first arguments)))
        do (setf arguments (if (member (first arguments) *git-options-taking-values* :test #'string=)
                               (cddr arguments)
                               (rest arguments))))
  arguments)

(defun git-option-value (option words)
  "The values WORDS give OPTION (\"--output\"): written after an =, or as
the next word, each time it is given."
  (loop for (word next) on words
        when (string= word option) collect next
        when (uiop:string-prefix-p (concatenate 'string option "=") word)
          collect (subseq word (1+ (length option)))))

(defun git-places (directory arguments environment)
  "Where git run with ARGUMENTS in DIRECTORY and ENVIRONMENT (NAME=VALUE
strings, the first of a name the one in force, as a program reads them)
works, as four values, native names. The first is the directory it runs in,
each -C taken in turn. The second is the repository directory --git-dir or
GIT_DIR names, or NIL. The third is the working directory --work-tree or
GIT_WORK_TREE names, or NIL. The fourth is a list of the other places its
variables have it write in (GIT_INDEX_FILE, GIT_OBJECT_DIRECTORY,
GIT_COMMON_DIR)."
  (let ((here (tuatara.io:native directory)) (git-dir nil) (work-tree nil))
    (flet ((from-here (path)
             (tuatara.io:clean-path (if (uiop:string-prefix-p "/" path) path (tuatara.io:path-join here path)))))
      ;; the options before the command, a value in the next word stepped over as GIT-COMMAND-WORDS does
      (loop with words = arguments
            while (and words (uiop:string-prefix-p "-" (first words)))
            do (destructuring-bind (name &optional value &rest more) words
                 (declare (ignore more))
                 (cond ((string= name "-C") (when value (setf here (from-here value))))
                       ((uiop:string-prefix-p "--git-dir=" name) (setf git-dir (subseq name 10)))
                       ((string= name "--git-dir") (setf git-dir value))
                       ((uiop:string-prefix-p "--work-tree=" name) (setf work-tree (subseq name 12)))
                       ((string= name "--work-tree") (setf work-tree value)))
                 (setf words (if (member name *git-options-taking-values* :test #'string=) (cddr words) (rest words)))))
      (flet ((variable (name)
               (let ((prefix (concatenate 'string name "=")))
                 (loop for setting in environment
                       when (uiop:string-prefix-p prefix setting) return (subseq setting (length prefix))))))
        ;; options name the places before the variables do
        (unless git-dir (setf git-dir (variable "GIT_DIR")))
        (unless work-tree (setf work-tree (variable "GIT_WORK_TREE")))
        (values here (and git-dir (from-here git-dir)) (and work-tree (from-here work-tree))
                (loop for name in '("GIT_INDEX_FILE" "GIT_OBJECT_DIRECTORY" "GIT_COMMON_DIR")
                      for value = (variable name)
                      when (and value (plusp (length value))) collect (from-here value)))))))

(defun git-output-paths (words)
  "The files and directories git's command WORDS (GIT-COMMAND-WORDS) writes
elsewhere than in the repository: --output and --output-directory, -o of
format-patch and archive, config's --file or -f, the bundle bundle create
makes, the directory worktree add, move and remove name, the directory clone,
init and submodule add make (where git runs, ., when none is named, as git
then makes one there). As written: relative ones are from where git runs."
  (destructuring-bind (&optional command &rest more) words
    (let ((plain (remove-if (lambda (word) (uiop:string-prefix-p "-" word)) more)))
      (append (git-option-value "--output" more)
              (git-option-value "--output-directory" more)
              (and (member command '("format-patch" "archive") :test #'equal)
                   (append (git-option-value "-o" more)
                           (loop for word in more
                                 when (and (> (length word) 2) (string= "-o" word :end2 2)) collect (subseq word 2))))
              (and (equal command "config") (append (git-option-value "--file" more) (git-option-value "-f" more)))
              (and (equal command "bundle") (equal (first plain) "create") (list (second plain)))
              (and (equal command "worktree") (member (first plain) '("add" "move" "remove") :test #'string=)
                   (rest plain))
              (and (equal command "clone") (if (rest plain) (last plain) (list ".")))
              (and (equal command "init") (or plain (list ".")))
              (and (equal command "submodule") (equal (first plain) "add") (or (cddr plain) (list ".")))))))

(defun git-writes-work-tree-p (arguments)
  "True when git run with ARGUMENTS may write in the repository's working files.
Every command does but those of *GIT-COMMANDS-LEAVING-THE-WORK-TREE*, and these
only as they are given:
apply with --cached or --check (not --index), reset without --hard, --merge,
--keep or --recurse-submodules, restore of --staged alone, rm --cached, stash
list and show, worktree list, submodule status and summary, bisect log,
sparse-checkout list, format-patch --stdout, bundle list-heads and verify, and
archive with no file to write."
  (destructuring-bind (&optional command &rest more) (git-command-words arguments)
    (flet ((given (&rest options) (some (lambda (option) (member option more :test #'string=)) options))
           (then (&rest words) (and more (member (first more) words :test #'string=))))
      (cond ((null command) nil)
            ((member command *git-commands-leaving-the-work-tree* :test #'string=) nil)
            ((string= command "apply") (not (and (given "--cached" "--check") (not (given "--index")))))
            ((string= command "reset") (given "--hard" "--merge" "--keep" "--recurse-submodules"))
            ((string= command "restore") (not (and (given "--staged" "-S") (not (given "--worktree" "-W")))))
            ((string= command "rm") (not (given "--cached")))
            ((string= command "stash") (not (then "list" "show")))
            ((string= command "worktree") (not (then "list")))
            ((string= command "submodule") (not (then "status" "summary")))
            ((string= command "bisect") (not (then "log")))
            ((string= command "sparse-checkout") (not (then "list")))
            ((string= command "format-patch") (not (given "--stdout")))
            ((string= command "bundle") (not (then "list-heads" "verify")))
            ((string= command "archive") (or (given "-o")
                                             (some (lambda (word) (uiop:string-prefix-p "--output" word)) more)))
            (t t)))))

(define-condition git-refused (tuatara.io:writing-refused) ()
  (:report (lambda (c stream)
             (format stream "git ~a is not run: ~a"
                     (tuatara.io:file-system-error-operation c) (tuatara.io:file-system-error-reason c))))
  (:documentation "Git not run, its command named as the operation, for it would write where nothing
is written (CHECK-GIT-WRITING)."))

(defun check-git-writing (directory arguments &optional environment)
  "Signal TUATARA.IO:WRITING-REFUSED, the directory named, when git run with
ARGUMENTS in DIRECTORY and ENVIRONMENT would write in an evidence directory.
It is refused in four cases.
The repository or working directory, found from where git runs (-C, --git-dir,
--work-tree, GIT_DIR, GIT_WORK_TREE: GIT-PLACES), is in one, for git writes its
.git there.
The command writes the repository's working files (GIT-WRITES-WORK-TREE-P) and
the repository holds one (TUATARA.IO:CHECK-TREE-WRITING).
A file or directory the command is told to write (GIT-OUTPUT-PATHS) is in one.
Any word given to it, taken as a path (CHECK-GIT-ARGUMENTS), is in one.
Whether the repository holds one is told from the setting
\(DIRECTORY-HOLDS-EVIDENCE-P); those words are returned then, for the hooks to
be left out (RUN-GIT-PROGRAM). Nothing is looked at while no place is refused."
  (when (tuatara.io:writing-refused-anywhere-p)
    (handler-case (check-git-places directory arguments environment)
      (git-refused (e) (error e))
      (tuatara.io:writing-refused (e)
        (error 'git-refused :operation (or (first (git-command-words arguments)) "")
                            :path (tuatara.io:file-system-error-path e)
                            :reason (tuatara.io:file-system-error-reason e))))))

(defparameter *git-pathspecs-read-only*
  '("log" "diff" "show" "blame" "grep" "ls-files" "ls-tree" "status" "check-attr" "check-ignore" "hash-object"
    "update-index" "diff-tree" "diff-index" "diff-files" "cat-file" "rev-list" "shortlog" "describe")
  "The git commands whose words after a standalone -- are paths of the
working files, only read, files of evidence among them. Named one by one:
for others (push, fetch, remote) the words after -- are repositories and
what to take or give them.")

(defun check-git-places (directory arguments environment)
  "CHECK-GIT-WRITING's looks, refusing in the words of a write refused."
  (tuatara.io:with-places-looked-at-once ()
    (let* ((words (git-command-words arguments))
           (doing (format nil "run git ~a in" (or (first words) ""))))
      (multiple-value-bind (here git-dir work-tree others) (git-places directory arguments environment)
        (let ((top (or work-tree (ignoring-errors-reported ("finding the repository of ~a" here)
                                   (repository-top here)))))
          (dolist (place (remove nil (list git-dir top)))
            (tuatara.io:check-writing place doing))
          (dolist (place others)
            (tuatara.io:check-tree-writing place doing))
          (dolist (path (git-output-paths words))
            (when (and path (plusp (length path)))
              (tuatara.io:check-tree-writing (if (uiop:string-prefix-p "/" path) path (tuatara.io:path-join here path))
                                             (format nil "have git ~a write" (first words)))))
          (check-git-arguments here arguments (format nil "have git ~a write" (first words)))
          (when top
            (if (git-writes-work-tree-p arguments)
                ;; asked of the tree as it stands now
                (let ((holding (tuatara.io:host-tree-writing-refusal tuatara.runtime:*host* top)))
                  (when holding
                    (error 'tuatara.io:writing-refused :operation doing :path top :reason holding)))
                ;; a command that may run the repository's hooks goes by the tree as it stands now too; one that only
                ;; reads, given often, by what was found some seconds ago
                (values (directory-holds-evidence-p
                         top :anew (not (member (first words) *git-pathspecs-read-only* :test #'equal)))))))))))

(defun git-argument-places (word)
  "The paths a word given to git may name: the word itself, what follows its
first =, and what follows a short option stuck to it (-fPATH)."
  (remove-if (lambda (path) (zerop (length path)))
             (append (and (not (uiop:string-prefix-p "-" word)) (list word))
                     (let ((equals (position #\= word))) (and equals (list (subseq word (1+ equals)))))
                     (and (> (length word) 2) (char= (char word 0) #\-) (alpha-char-p (char word 1))
                          (list (subseq word 2))))))

(defun git-words-checked (arguments)
  "The words of ARGUMENTS that CHECK-GIT-ARGUMENTS looks at: all of them, but
for a command of *GIT-PATHSPECS-READ-ONLY* those after its first
standalone --, the paths it reads (git log -- evidence/report.pdf)."
  (let* ((words (git-command-words arguments))
         (end (and (member (first words) *git-pathspecs-read-only* :test #'equal)
                   (position "--" words :test #'string=))))
    (if end (ldiff arguments (nthcdr end words)) arguments)))

(defun check-git-arguments (here arguments doing)
  "Signal TUATARA.IO:WRITING-REFUSED, DOING said, when a word of ARGUMENTS,
taken as a path from HERE, where git runs (GIT-ARGUMENT-PLACES), lands in or
under an evidence directory, or names a link into one: no option of git's can
then write there, whatever it is called or however it is abbreviated. The
paths a reading command is given after -- are let be (GIT-WORDS-CHECKED)."
  (dolist (word (git-words-checked arguments))
    (dolist (place (git-argument-places word))
      (let ((path (if (uiop:string-prefix-p "/" place) place (tuatara.io:path-join here place))))
        (tuatara.io:check-writing path doing)
        (let ((real (ignoring-errors-reported ("finding where ~a leads" path) (tuatara.io:real-path path))))
          (when real (tuatara.io:check-writing real doing)))))))

(defun git-hash-p (text &key short)
  "True when TEXT is a commit's full hash as git writes it: 40 hexadecimal
digits, or 64 in a repository of SHA-256 hashes; with SHORT, a hash cut as
short as 7 digits too. What a commit says of itself (its subject, its
author) is never taken for one."
  (and (stringp text)
       (if short (<= 7 (length text) 64) (member (length text) '(40 64)))
       (every (lambda (c) (tuatara.text:ascii-digit-p c 16)) text)))

(defparameter *git-look-seconds* 30
  "How long git may take to tell the change gutter and rimu's lists what it
has of a file or directory before it is ended.")

(defun repository-top (directory)
  "The nearest directory from DIRECTORY up holding .git (MARKED-DIRECTORY, as
PROJECT-ROOT finds a project), as a native name ending with a slash, or NIL."
  (marked-directory directory '(".git")))

(defparameter *git-reading-seconds* 120
  "How long git may read a repository not trusted, a command given no time
of its own, before it is ended: a file of its objects that never ends
reading (a named pipe) holds nothing up for longer.")

(defvar *git-timed-out* (make-hash-table :test 'equal :synchronized t)
  "The repositories not trusted, by their top, in which git ran too long this
session: not run there again, the change gutter and every look left out,
until \\[git] asks for it there (FORGET-GIT-SHADOW).")

(defun run-git (directory arguments &key cancel line environment errors input seconds limit)
  "Run git with ARGUMENTS (a list of strings, never through a shell) in
DIRECTORY and return what it printed, as octets, and true as a second value
when it succeeded. It runs on the thread calling it, which is never the
editor's, with *GIT-SAFETY*, and never asks for a password on a terminal.
NIL, and no process at all, when DIRECTORY is in no repository
\(REPOSITORY-TOP) or git is not found (FIND-PROGRAM).

With LINE, a function, each line git prints is given to it as text as it
comes, in place of the octets, an octet that is not UTF-8 kept as its raw
byte's character (TUATARA.TEXT:OCTETS-STRING), until it returns true, which
counts as success.
CANCEL, a cons, stops git when its car turns true; on the thread of a job,
stopping the job ends git at once. The process is ended however it stops.
ENVIRONMENT, NAME=VALUE strings, is added to git's. With ERRORS, what git says
on its error output (*GIT-SAID-LIMIT* octets of it at most) is read apart as
text, the fourth value. INPUT, a string, is given on its standard input, a
raw byte's character as that octet (TUATARA.TEXT:STRING-OCTETS). With
SECONDS, git is ended once it has run that long, as if stopped. Git printing
more octets than LIMIT (*PROGRAM-OUTPUT-LIMIT* when it is NIL), or with LINE a
line longer than that, is ended, NIL and NIL given, and true as a third value.

In a repository you trust, git looks for no repository above its top and takes
no bare one it finds on the way. In any other, git only reads, on a shadow of
the repository, and runs none of its programs, shut in the sandbox where
there is one (RUN-GIT-SHUT-IN): see GIT-READS-ONLY-P for which those are, and
CALL-GIT-READING for how. ENVIRONMENT is not given to it, it is
ended after *GIT-READING-SECONDS* when SECONDS gives no time, and a command that
would do more is refused, GIT-REFUSED signalled; the disk failing while its
shadow is made gives NIL, any other error reaching the caller. Once git has
run too long there, git is not run there again this session
\(NOTE-GIT-TIMED-OUT) until \\[git] asks for it."
  (let* ((git (tuatara.io:find-program "git"))
         (top (ignoring-errors-reported ("finding the repository of ~a" directory) (repository-top directory))))
    (cond ((not (and git top)) (values nil nil))
          ((not (git-reads-only-p top))
           (run-git-program git directory arguments
                            :cancel cancel :line line :errors errors :input input :seconds seconds :limit limit
                            :options (list "-c" "safe.bareRepository=explicit")
                            :environment (cons (format nil "GIT_CEILING_DIRECTORIES=~a"
                                                       (string-right-trim "/" (tuatara.io:parent-path top)))
                                               environment)))
          ((gethash top *git-timed-out*) (values nil nil))
          (t
           (let ((timed-out (list nil)))
             (multiple-value-prog1
                 (handling-errors-reported ("reading ~a with git" top)
                     (call-git-reading top directory arguments
                                       (lambda (arguments looking-environment here places)
                                         (run-git-program git here arguments
                                                          :cancel cancel :line line :errors errors :input input
                                                          :seconds (or seconds *git-reading-seconds*) :limit limit
                                                          :reading places :environment looking-environment
                                                          :timed-out timed-out)))
                   ;; a refusal is the caller's to say; the disk failing under the shadow gives no answer
                   (git-refused (e) (error e))
                   ((or tuatara.io:file-system-error file-error stream-error) () (values nil nil)))
               (when (car timed-out) (note-git-timed-out top))))))))

(defun git-raw-name-p (name)
  "True when NAME holds an octet that is not UTF-8, as its raw byte's character
\(TUATARA.TEXT:OCTETS-STRING): a name git can be given only on its standard
input, never as an argument."
  (find-if (lambda (c) (tuatara.text:raw-byte-code-p (char-code c))) name))

(defun git-object-name (revision path)
  "How git names the file or directory PATH of REVISION (a commit's hash, HEAD):
REVISION:PATH, PATH from the top of the repository, or from the directory git
runs in when it begins with ./."
  (format nil "~a:~a" revision path))

(defun map-git-batch (function octets &key first)
  "Call FUNCTION with the name, the type and the start and end in OCTETS of
each object git cat-file --batch printed in OCTETS (a line OBJECT TYPE SIZE,
OBJECT its id in hexadecimal, then SIZE octets and a line end, for each); an
object git does not have, or one cut short, is left out. With FIRST, only the
answer at the start of OCTETS is read: the one to a single name asked for,
which git, not having it, writes back as it is, a line end in it and all.
Complexity: O(objects)."
  (loop with at = 0
        while (and octets (< at (length octets)) (not (and first (plusp at))))
        do (let* ((end (or (position 10 octets :start at) (return)))
                  (header (uiop:split-string (tuatara.text:octets-string octets :start at :end end)
                                             :separator '(#\Space)))
                  (size (and (= 3 (length header))
                             (member (length (first header)) '(40 64))
                             (every (lambda (c) (digit-char-p c 16)) (first header))
                             (parse-integer (third header) :junk-allowed t))))
             (setf at (1+ end))
             (when size
               (when (<= (+ at size) (length octets))
                 (funcall function (first header) (second header) at (+ at size)))
               (incf at (1+ size))))))

(defun git-blob-octets (top hash path &key job limit cancel seconds)
  "What the file PATH (from TOP, or from the directory TOP when it begins with ./)
held as the commit HASH (or HEAD) of the repository at TOP left it, as octets,
read by git cat-file. With PATH NIL, it is the text whose own id HASH is. With
JOB, it is read on its thread, as GIT-JOB-OCTETS reads it, JOB ending there when
git failed. Otherwise it is read on the thread calling it as RUN-GIT gives it,
CANCEL and SECONDS as it takes them. It returns true as a second value when it
was read and as a third when it was more than LIMIT octets. A PATH that is not
UTF-8 is given to git on its standard input, as its octets, ended by a null
\(NUL), so that a newline in it is part of the name."
  (let ((name (if path (git-object-name hash path) hash)))
    (if (not (git-raw-name-p name))
        (let ((arguments (list "cat-file" "blob" name)))
          (if job
              (git-job-octets job top arguments :limit limit)
              (run-git top arguments :limit limit :cancel cancel :seconds seconds)))
        (let* ((arguments (list "cat-file" "--batch" "-z"))
               (input (format nil "~a~c" name (code-char 0)))
               ;; the line naming it comes first
               (most (+ (or limit *program-output-limit*) (length input) 64))
               (blob nil))
          (multiple-value-bind (octets ok too-large)
              (if job
                  (git-job-octets job top arguments :limit most :input input)
                  (run-git top arguments :limit most :input input :cancel cancel :seconds seconds))
            (declare (ignore ok))
            (map-git-batch (lambda (object type start end)
                             (declare (ignore object))
                             (when (string= type "blob") (setf blob (subseq octets start end))))
                           octets :first t)
            (cond ((or too-large (and blob limit (> (length blob) limit)))
                   (if job
                       (throw 'git-failed (format nil "git cat-file printed more than ~a: too much to show"
                                                  (tuatara.text:octets-words limit)))
                       (values nil nil t)))
                  (blob (values blob t nil))
                  (job (throw 'git-failed (format nil "git cat-file: ~a is not in ~a"
                                                  (escape-controls path) hash)))
                  (t (values nil nil nil))))))))

(defparameter *git-said-limit* (* 64 1024)
  "The most octets of what git says on its error output kept, to say why it
failed (RUN-GIT with ERRORS); the rest is read and let go.")

(defun git-program-words (git directory arguments environment reading options &key lazy-fetch)
  "What RUN-GIT-PROGRAM starts for GIT, ARGUMENTS in DIRECTORY, as two values:
the whole command, and the environment, NAME=VALUE strings, ENVIRONMENT
first. The options of *GIT-SAFETY*, then OPTIONS, come after any of ARGUMENTS'
own before its command, so that they are the ones in force. Without READING,
the command is checked first (CHECK-GIT-WRITING), and in a repository holding
an evidence directory git runs no hook of the repository's
\(core.hooksPath=/dev/null); with it, none of your GIT_ variables is given.
LAZY-FETCH is GIT-SAFETY's."
  (let* ((words (git-command-words arguments))
         ;; all git is given, the editor's own variables and its client's among them: what it is checked against
         (environment (append environment (list "GIT_TERMINAL_PROMPT=0")
                              (if reading
                                  (remove-if (lambda (setting) (uiop:string-prefix-p "GIT_" setting))
                                             (tuatara.io:program-environment))
                                  (tuatara.io:program-environment)))))
    (values (append (list git "-C" (tuatara.io:native directory))
                    (ldiff arguments words) (git-safety arguments :lazy-fetch lazy-fetch :git git) options
                    (and (not reading)
                         (check-git-writing directory arguments environment)
                         (list "-c" "core.hooksPath=/dev/null"))
                    words)
            environment)))

(defun run-git-program
    (git directory arguments &key cancel line environment errors input seconds limit reading options timed-out
                                  lazy-fetch)
  "Run the program GIT as RUN-GIT runs git, once it has found it, giving what
RUN-GIT gives. With LAZY-FETCH, git may fetch the objects a partial clone
lacks from its address, as a package's own scratch repository does. A command
that would write in the working files of a repository holding an evidence
directory is refused, never run (GIT-PROGRAM-WORDS). With READING, ARGUMENTS
only read, made so by CALL-GIT-READING, and READING says the places git reads
and writes there, a plist: :DIRECTORIES, read, and :WRITABLE, the shadow's.
Git then runs shut in (RUN-GIT-SHUT-IN): by bwrap, or, where bwrap is not
ready or may not be shown the repository (your home directory or one holding
it), held by Landlock; where neither can hold it, GIT-REFUSED is signalled
saying why. The git run, and asked for its version, is then the system's own
\(TUATARA.IO:SANDBOX-FIND-PROGRAM). TIMED-OUT, a cons, has its car made true
when git is ended for running past SECONDS. An argument holding an octet that
is not UTF-8 (a raw byte's character, as a file's name read from git may
hold) is refused, GIT-REFUSED signalled naming it: a program's arguments are
given as UTF-8, and git would be asked for another name. Such a name goes to
git on its standard input (INPUT) instead, where its octets are kept."
  (let ((raw (find-if #'git-raw-name-p arguments)))
    (when raw
      (error 'git-refused :operation (or (first (git-command-words arguments)) "") :path directory
                          :reason (format nil "~a is not UTF-8, and git can be given it only as UTF-8" raw))))
  (when reading
    (setf git (or (tuatara.io:sandbox-find-program "git")
                  (error 'git-refused :operation (or (first (git-command-words arguments)) "") :path directory
                                      :reason "git is not among the system's programs, which alone are shut in"))))
  (multiple-value-bind (command environment)
      (git-program-words git directory arguments environment reading options :lazy-fetch lazy-fetch)
    (handling-errors-reported ("running git ~a in ~a" (or (first (git-command-words arguments)) "") directory)
        (if reading
            (multiple-value-bind (status detail) (tuatara.io:sandbox-status)
              (let ((unshown (find-if-not #'tuatara.io:shown-place-p
                                          (append (getf reading :directories) (getf reading :writable)))))
                (run-git-shut-in command environment reading
                                 :cancel cancel :line line :errors errors :input input :seconds seconds
                                 :limit limit :timed-out timed-out
                                 :held (cond (unshown (format nil "~a may not be shown to bwrap"
                                                              (abbreviated-path unshown)))
                                             ((not (eq status :ready)) detail)))))
            (run-git-process command environment :cancel cancel :line line :errors errors :input input
                                                 :seconds seconds :limit limit :timed-out timed-out))
      ;; a refusal is the caller's to say
      (git-refused (e) (error e))
      (error () (values nil nil)))))

(defun git-run-result (octets ok too-large said &key line cancelled)
  "The values RUN-GIT gives for a run of git that printed OCTETS, ended well
when OK, printed too much when TOO-LARGE and said SAID on its error output
\(NIL when that was not asked for); no octets with LINE or once CANCELLED."
  (cond ((and too-large said) (values nil nil t said))
        (too-large (values nil nil t))
        (said (values (and (not line) (not cancelled) octets) ok nil said))
        (t (values (and (not line) (not cancelled) octets) ok))))

(defun run-git-process (command environment &key cancel line errors input seconds limit timed-out)
  "Run git, COMMAND as GIT-PROGRAM-WORDS makes it, as a process of its own
with ENVIRONMENT, for RUN-GIT-PROGRAM, whose keys these are. Not done with
past SECONDS, while it prints or after, it is ended with every program it
started, which could hold its output open though git itself has ended; what one
that left git's process group holds open is read no longer. INPUT is written
while what git prints is read, so that neither waits on the other, and no more
of it once CANCEL's car is true or git is done with: git is ended then, never
left to act on a part of it (TUATARA.IO:GIVE-PROGRAM-INPUT)."
  (let ((limit (or limit *program-output-limit*))
        ;; past the time the rest is ended at, for what that did not reach
        (longest (and seconds (+ seconds 1))))
    (tuatara.io:call-with-program
     command
     (lambda (process)
       (let* ((stream (sb-ext:process-output process))
              (listener (and errors
                             (tuatara.runtime:make-guarded-thread
                              (lambda ()
                                (ignoring-errors-reported ("reading what git says")
                                  (tuatara.io:read-stream-octets (sb-ext:process-error process)
                                                                 :limit *git-said-limit* :drain t :seconds longest)))
                              :name "tuatara git messages")))
              (octets nil) (stopped nil) (cancelled nil) (too-large nil) (over nil) (late nil)
              (timer (and seconds
                          (sb-ext:make-timer (lambda ()
                                               ;; git's group keeps its number while a program of it is left
                                               (unless over
                                                 (setf late t)
                                                 (ignoring-errors-reported ("ending git")
                                                   (sb-ext:process-kill process 9 :process-group))))
                                             :thread t)))
              (writer (and input
                           (tuatara.runtime:make-guarded-thread
                            (lambda ()
                              (ignoring-errors-reported ("giving git its input")
                                (tuatara.io:give-program-input process input
                                                               (lambda () (or over (and cancel (car cancel)))))))
                            :name "tuatara git input"))))
         (when timer (sb-ext:schedule-timer timer seconds))
         (unwind-protect
              (progn
                (if line
                    ;; read as Latin-1, a character for each octet, made text as OCTETS-STRING makes it
                    (loop (multiple-value-bind (text cut) (tuatara.io:read-line-bounded stream limit)
                            (cond ((null text) (return))
                                  (cut (setf too-large t) (return))
                                  ((and cancel (car cancel)) (setf cancelled t) (return))
                                  ((funcall line (tuatara.text:octets-string
                                                  (sb-ext:string-to-octets text :external-format :latin-1)))
                                   (setf stopped t) (return)))))
                    (setf (values octets too-large cancelled)
                          (tuatara.io:read-stream-octets stream :limit limit :cancel cancel :seconds longest)))
                ;; read to its end: git is done, and how it ended is known once it is waited for, the timer
                ;; still set for one that shut its output and went on
                (unless (or stopped cancelled too-large)
                  ;; ended by the timer, or by the job stopped, it is waited for no longer
                  (tuatara.io:wait-for-program process)
                  (when (and cancel (car cancel) (not (eql 0 (sb-ext:process-exit-code process))))
                    (setf cancelled t))))
           (setf over t)
           (when timer (sb-ext:unschedule-timer timer))
           ;; its pipe is closed only once nothing writes to it
           (when writer (sb-thread:join-thread writer :default nil))
           (when (and late timed-out) (setf (car timed-out) t)))
         (when (and listener (or stopped cancelled too-large) (sb-ext:process-alive-p process))
           (ignoring-errors-reported ("ending git") (sb-ext:process-kill process 15 :process-group)))
         (let ((said (and listener
                          (let ((octets (sb-thread:join-thread listener :default nil)))
                            (if octets (tuatara.text:lenient-string octets) ""))))
               (ok (and (not too-large) (not cancelled) (not late)
                        (or stopped (and (not (sb-ext:process-alive-p process))
                                         (eql 0 (sb-ext:process-exit-code process)))))))
           (git-run-result octets ok too-large said :line line :cancelled cancelled))))
     :job tuatara.runtime:*job* :input (and input :stream) :output :stream :error (and errors :stream)
     :environment environment :external-format (if line :latin-1 '(:utf-8 :replacement #\?)))))

(defun git-no-room-said (command errors)
  "What git, run as COMMAND shut in and ended as the drive it writes on, the
cache's, has too little room left, is taken to have said, with what to do.
Without ERRORS, true when what it says was asked for, a GIT-REFUSED saying it."
  (let ((cache (tuatara.io:cache-directory :name-only t)))
    (flet ((words (start)
             (format nil "~athe drive of ~a has too little room left for what git writes while it is shut in: make ~
                          room there, or set *cache-directory* to a directory on another drive"
                     start (abbreviated-path cache))))
      (if errors
          (words "stopped: ")
          (error 'git-refused :operation (or (first (git-command-words (rest command))) "")
                              :path (tuatara.io:native cache) :reason (words ""))))))

(defun run-git-shut-in (command environment places &key cancel line errors input seconds limit timed-out held)
  "Run git, COMMAND as GIT-PROGRAM-WORDS makes it (the git the sandbox has
first), shut in the sandbox (TUATARA.IO:SANDBOX-RUN), for RUN-GIT-PROGRAM,
whose keys these are. It reads the system's programs and the places PLACES
names (:DIRECTORIES read only, :WRITABLE writable) and nothing else, held to
*SANDBOX-MEMORY*: shut in by bwrap, with no home directory and no network,
or with HELD, why bwrap cannot, held by Landlock to those files (its LANDLOCK).
GIT-REFUSED, saying both whys, when Landlock cannot hold it either. Of
ENVIRONMENT it is given the GIT_ variables, with your time zone. INPUT is read
from a sealed file in memory. With LINE, each line is given to it as it
comes, and git is ended once it returns true."
  (let* ((limit (or limit *program-output-limit*))
         (environment (append (sandbox-time-zone)
                              (loop for setting in environment
                                    for equals = (position #\= setting)
                                    when (and equals (uiop:string-prefix-p "GIT_" setting))
                                      collect (list (subseq setting 0 equals) (subseq setting (1+ equals))))))
         (stopped nil) (too-large nil)
         ;; the line not yet ended: its octets, PIECE-LENGTH of them, at the start of PIECE
         (piece (make-array 256 :element-type '(unsigned-byte 8))) (piece-length 0))
    (declare (type (simple-array (unsigned-byte 8) (*)) piece) (type fixnum piece-length))
    (labels ((add-to-piece (octets start end)
               ;; PIECE grown by doubling when the octets do not fit
               (let ((needed (+ piece-length (- end start))))
                 (when (> needed (length piece))
                   (let ((grown (make-array (max needed (* 2 (length piece))) :element-type '(unsigned-byte 8))))
                     (replace grown piece :end2 piece-length)
                     (setf piece grown)))
                 (replace piece octets :start1 piece-length :start2 start :end2 end)
                 (setf piece-length needed)))
             (take-lines (octets count)
               ;; each whole line given to LINE as text, what follows the last kept for the next piece
               (loop with start = 0
                     for end = (position 10 octets :start start :end count)
                     until (or stopped too-large)
                     do (cond ((null end)
                               (add-to-piece octets start count)
                               (when (> piece-length limit) (setf too-large t))
                               (return))
                              (t
                               (add-to-piece octets start end)
                               (if (> piece-length limit)
                                   (setf too-large t)
                                   (let ((text (piece-text)))
                                     (setf piece-length 0 start (1+ end))
                                     (when (funcall line text) (setf stopped t))))))))
             (piece-text ()
               (tuatara.text:octets-string piece :end piece-length))
             (run (fd)
               (tuatara.io:sandbox-run (first command) (rest command)
                                       :input fd :seconds seconds
                                       :output-limit (if line nil limit) :cancel cancel :environment environment
                                       :directories (getf places :directories) :writable (getf places :writable)
                                       :on-output (and line #'take-lines) :landlock (and held t)
                                       :watch (and line (lambda () (cond (stopped :stopped) (too-large :too-much)))))))
      (multiple-value-bind (octets outcome said)
          (if input
              (tuatara.io:call-with-memory-file "git input" (tuatara.text:string-octets input) #'run)
              (run nil))
        (when (eq outcome :unavailable)
          (error 'git-refused :operation (or (first (git-command-words (rest command))) "")
                              :path (or (first (getf places :directories)) "")
                              :reason (format nil "neither bwrap (~a) nor Landlock (~a) can shut git in here"
                                              (or held "it is not ready") said)))
        (when (eq outcome :full)
          (setf said (git-no-room-said command errors)))
        ;; a last line with no newline after it
        (when (and line (eq outcome :done) (plusp piece-length) (not stopped))
          (when (funcall line (piece-text)) (setf stopped t)))
        (when (and (eq outcome :timeout) timed-out) (setf (car timed-out) t))
        (let ((too-large (or too-large (eq outcome :too-much))))
          (git-run-result octets (or stopped (eq outcome :done)) too-large (and errors (or said ""))
                          :line line :cancelled (eq outcome :cancelled)))))))
