;;;; test/evidence-walker.lisp --- An editor that tries every command, an evidence directory looked at after each.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

;;; Loaded with the tests, and by the editors test/evidence-walk.lisp starts: there WALK takes one place (a buffer, as
;;; a person would have it in front of them), gives every command there, answers what it asks, and writes a line for
;;; each command: what came of it, and what changed in the evidence.

(defpackage #:tuatara.evidence-walker
  (:documentation "Trying every command of the editor on an evidence directory, in an editor of its own.")
  (:use #:cl)
  (:export #:walk #:place-names))

(in-package #:tuatara.evidence-walker)

(defvar *root* nil
  "The directory everything of this walk is in, a native name ending in /.")

(defun in (name)
  "The native name of NAME, a path in the walk's directory."
  (concatenate 'string *root* name))

(defun run (directory &rest command)
  "Run COMMAND, a program and its arguments, in DIRECTORY; what it says is dropped."
  (uiop:run-program command :directory directory :ignore-error-status t :output nil :error-output nil))

(defun put (name &rest lines)
  "Make the file NAME of the walk's directory hold LINES; its native name."
  (let ((path (sb-ext:parse-native-namestring (in name))))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "~{~a~%~}" lines))
    (in name)))

;;; The material: kept/ is the evidence, second/ the same directory by a mount of its own, shortcut a link to it;
;;; the two bild-é/ are one name in two Unicode forms, one of them evidence; work/ is the person's own

(defun composed (name)
  "NAME with its letters each one character (Unicode's form NFC)."
  (sb-unicode:normalize-string name :nfc))

(defun decomposed (name)
  "NAME with its accents characters of their own (Unicode's form NFD)."
  (sb-unicode:normalize-string name :nfd))

(defun git (directory &rest arguments)
  "Run git with ARGUMENTS in DIRECTORY of the walk's directory."
  (apply #'run (in directory) "git" arguments))

(defun make-repository (directory)
  "Make in DIRECTORY a git repository with two commits, a branch, a tag, a stash,
and changes staged, not staged and not tracked."
  (flet ((put-in (name &rest lines) (apply #'put (concatenate 'string directory name) lines)))
    (put-in "a.txt" "one")
    (git directory "init" "-q" "--template=" "-b" "main")
    (loop for (name value) in '(("user.name" "Test") ("user.email" "test@example.invalid") ("commit.gpgsign" "false"))
          do (git directory "config" name value))
    (git directory "add" ".")
    (git directory "commit" "-q" "-m" "First")
    (put-in "a.txt" "one" "two")
    (git directory "commit" "-q" "-a" "-m" "Second")
    (git directory "branch" "side")
    (git directory "tag" "v1")
    (put-in "a.txt" "one" "two" "stashed")
    (git directory "stash")
    (put-in "a.txt" "one" "two" "three")
    (put-in "staged.txt" "staged")
    (git directory "add" "staged.txt")
    (put-in "loose.txt" "loose")))

(defmacro with-file-open ((fd path flags) &body body)
  "Run BODY with the file at PATH open with FLAGS as the file descriptor FD, closed after."
  `(let ((,fd (sb-posix:open ,path ,flags)))
     (unwind-protect (progn ,@body) (sb-posix:close ,fd))))

(defun make-material ()
  "Make the files of the walk, each twice: as they are kept, and where they are tried."
  (loop for (name . lines) in
        '(("a.txt" "kept as found")
          ("notes.org" "* TODO Heading :tag:" "DEADLINE: <2026-01-02 Fri>" "text of the note [[file:a.txt][a link]]"
           "| a | b |" "|---+---|" "| 1 | 2 |" "#+begin_src lisp :tangle tangled.lisp" "(print 1)" "#+end_src" "** Sub"
           "- item")
          ("data.csv" "a,b" "1,2") ("doc.md" "# Title" "text") ("code.lisp" "(defun f (x) x)")
          ("20260102T030405==1--first.org" "#+title: first")
          ("odd name é.txt" "odd") ("page.html" "<p>x</p>") ("sub/c.txt" "deeper") ("twice.txt" "named twice")
          ("doc.tex" "\\documentclass{article}" "\\begin{itemize}")
          ("box.mbox" "From a@example.invalid Mon Jan  1 00:00:00 2026" "From: a@example.invalid" "Subject: hi" ""
           "body")
          ("conflict.txt" "<<<<<<< ours" "a" "=======" "b" ">>>>>>> theirs"))
        do (apply #'put (concatenate 'string "pristine/" name) lines))
  (ensure-directories-exist (in "pristine/empty/"))
  (run *root* "sh" "-c" "printf %s \"$0\" | base64 -d > pristine/dot.png"
       (concatenate 'string "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNkYPhfDwAChwGA60e6kgAAAABJ"
                    "RU5ErkJggg=="))
  (sb-posix:symlink "a.txt" (in "pristine/link"))
  (sb-posix:symlink "../work/w.txt" (in "pristine/link-out"))
  (run (in "pristine/") "bsdtar" "--format" "zip" "-cf" "found.zip" "a.txt" "sub")
  (run (in "pristine/") "tar" "-cf" "found.tar" "a.txt" "sub")
  (make-repository "pristine/repo/")
  (with-file-open (fd (in "pristine/a.txt") sb-posix:o-wronly)
    (set-attribute fd "user.found" "in the attic"))
  (loop for (name . lines) in '(("w.txt" "work") ("x.txt" "other") ("sub/y.txt" "deeper")
                                ("note.org" "#+export_file_name: ../kept/exported" "* TODO Heading" "text"
                                 "#+begin_src lisp :tangle ../kept/tangled.lisp" "(print 1)" "#+end_src"))
        do (apply #'put (concatenate 'string "pristine-work/" name) lines))
  (run *root* "cp" "pristine/found.zip" "pristine-work/")
  (make-repository "pristine-work/repo/")
  (dolist (name (list (composed "bild-é") (decomposed "bild-é")))
    (put (format nil "other/~a/seen.txt" name) "seen"))
  (sb-posix:symlink "kept" (in "shortcut"))
  (sb-posix:symlink (composed "bild-é") (in "bild-e"))
  (restore))

(defun set-attribute (fd name value)
  "Give the file open as file descriptor (FD) the extended attribute NAME, VALUE its text."
  (tuatara.io::with-c-string (key name)
    (let ((octets (sb-ext:string-to-octets value)))
      (sb-sys:with-pinned-objects (octets)
        (tuatara.io::%fsetxattr fd key (sb-sys:vector-sap octets) (length octets) 0)))))

(defun restore-work ()
  "Put work/ back as it was made, the evidence left alone but for the second name of a file in it."
  (run *root* "sh" "-c" "rm -rf work; cp -a pristine-work work; ln -f kept/twice.txt work/twice.txt"))

(defun restore ()
  "Put the files tried back as they were made."
  (run *root* "sh" "-c" "find kept -mindepth 1 -delete; cp -a pristine/. kept/")
  (dolist (name (list (composed "bild-é") (decomposed "bild-é")))
    (run *root* "rm" "-rf" name)
    (run *root* "cp" "-a" (concatenate 'string "other/" name) "."))
  (restore-work))

;;; What is there: after every command each file's stamp, whose change time the system moves with any change of its
;;; octets, name, links, mode, owner or attributes; and at the end the octets and attributes themselves

(defvar *stock* '()
  "What is in the evidence: a list of each path and what LOOK saw there.")

(defvar *work* '()
  "What is in work/: a list of each path and its stamp.")

(defun paths-below (top)
  "TOP, a path in the walk's directory, and all below it, native names."
  (uiop:run-program (list "find" (in top)) :output :lines))

(defun evidence-paths ()
  "Every path in the evidence, and in the directory named as it in another Unicode form."
  (append (and (tuatara.io:path-kind (in "cases/1/evidence") :follow nil) (list (in "cases/1/evidence")))
          (paths-below "kept/") (paths-below (concatenate 'string (composed "bild-é") "/"))
          (paths-below (concatenate 'string (decomposed "bild-é") "/"))))

(defun look (path)
  "What is at PATH: its stamp and when it was read, or :GONE. Of the file with a
second name outside the evidence, what its other name may change is left out (its
count of names and change time), and of links and git's own directories when they
were read: git reads those, and a link is read to be shown."
  (handler-case
      (let ((stat (sb-posix:lstat path)))
        (list (if (uiop:string-suffix-p path "/twice.txt")
                  (list (sb-posix:stat-size stat) (sb-posix:stat-mode stat) (sb-posix:stat-mtime stat)
                        (sb-posix:stat-uid stat) (sb-posix:stat-gid stat) (sb-posix:stat-ino stat))
                  (tuatara.io:path-stamp path :follow nil))
              (if (or (search "/.git" path) (= #o120000 (logand #o170000 (sb-posix:stat-mode stat))))
                  :not-told
                  (sb-posix:stat-atime stat))))
    (error () :gone)))

(defun take-stock-of-work ()
  "Note what is in work/."
  (setf *work* (loop for path in (paths-below "work/")
                     unless (search "/.git" path)
                       collect (list path (tuatara.io:path-stamp path :follow nil)))))

(defun take-stock ()
  "Note what is in the evidence and in work/, all in the evidence last read long ago."
  (let ((paths (evidence-paths)))
    ;; the deepest first: reading a directory moves its own time
    (loop with left = (reverse paths)
          while left
          do (apply #'run *root* "touch" "-h" "-a" "-d" "2001-01-01"
                    (loop repeat 500 while left collect (pop left))))
    (take-stock-of-work)
    (setf *stock* (loop for path in paths collect (list path (look path))))))

(defun changes ()
  "What changed in the evidence since TAKE-STOCK: a list of a path and :GONE,
:CHANGED, :READ or :NEW."
  (let ((seen (loop for (path before) in *stock*
                    for now = (look path)
                    unless (equalp now before)
                      collect (list (subseq path (length *root*))
                                    (cond ((eq now :gone) :gone)
                                          ((equalp (first now) (first before)) :read)
                                          (t :changed))))))
    ;; a directory changes with what is made in it
    (if (find :changed seen :key #'second)
        (append (loop for path in (set-difference (evidence-paths) (mapcar #'first *stock*) :test #'string=)
                      collect (list (subseq path (length *root*)) :new))
                seen)
        seen)))

(defun work-changed-p ()
  "True when something in work/ is not as TAKE-STOCK found it."
  (loop for (path stamp) in *work*
          thereis (not (equalp stamp (ignore-errors (tuatara.io:path-stamp path :follow nil))))))

(defun contents ()
  "The octets, extended attributes or link's text of all in the evidence, by path."
  (loop for path in (sort (evidence-paths) #'string<)
        for kind = (tuatara.io:path-kind path :follow nil)
        collect (list path kind
                      (case kind
                        (:regular (with-file-open (fd path sb-posix:o-rdonly)
                                    (list (alexandria:read-file-into-byte-vector (sb-ext:parse-native-namestring path))
                                          (loop for name in (tuatara.io::fd-xattr-names fd)
                                                collect (list name (tuatara.io::fd-xattr-value fd name))))))
                        (:symlink (sb-posix:readlink path))))))

;;; The person: what the editor asks is answered from what it shows

(defclass person (tuatara.frontend.fake:fake-frontend) ()
  (:documentation "A screen whose keys are typed by someone who says yes to every question."))

(defvar *steps* '()
  "The steps still to take, each a function of no argument.")

(defvar *current* nil
  "The step being taken: its command, or NIL between two.")

(defvar *in-step* nil
  "True while a step's command runs, so that a key read is one it asks for.")

(defvar *began* 0
  "When the step being taken began, in internal time units.")

(defvar *queue* '()
  "Events to come before any question is looked at; a function among them is
called at each reading until it returns true.")

(defvar *answer* ""
  "What is typed where a text or a path is asked for.")

(defvar *answers* 0
  "How many questions of this step were answered.")

(defvar *question* nil
  "The question last answered in this step.")

(defvar *tries* 0
  "How many times running *QUESTION* was asked again.")

(defun key (name)
  "The event of the key NAME (\"C-g\")."
  (tuatara.frontend:make-event
   :key :key (tuatara.frontend:spec-key (first (tuatara.frontend:parse-key-sequence name)))))

(defun paste (text)
  "The event of TEXT pasted."
  (tuatara.frontend:make-event :paste :text text))

(defun choices (question)
  "The keys QUESTION names between its last parentheses: \"(y or n)\" gives y and n."
  (let* ((open (position #\( question :from-end t))
         (close (and open (position #\) question :start open))))
    (when close
      (let ((words (subseq question (1+ open) close)))
        (remove "" (mapcar (lambda (word) (string-trim " " word))
                           (cl-ppcre:split ", | or " (subseq words 0 (search ", then" words))))
                :test #'string=)))))

(defun answer-events (editor)
  "The keys that answer what EDITOR asks: *ANSWER* where a text is typed, y where
there is one, else the first choice; another answer each time the question comes
back, and C-g when it keeps on."
  (let* ((typed (tuatara.command:editor-minibuffer-active editor))
         (shown (if typed (tuatara.command:editor-minibuffer-prompt editor) (tuatara.command:editor-message editor)))
         (question (cl-ppcre:regex-replace-all "\\[[^]]*\\]|\\([^)]*so far\\)" (if (stringp shown) shown "") "")))
    (if (equal question *question*)
        (incf *tries*)
        (setf *question* question *tries* 0))
    (incf *answers*)
    (flet ((typing (&rest events) (append (list (key "C-a") (key "C-k")) events (list (key "RET")))))
      (cond ((> *answers* 25) (list (key "C-g")))
            ((and typed (search "then RET)" question)) (list (key "y") (key "RET")))
            (typed (case *tries*
                     (0 (typing (paste *answer*)))
                     (1 (typing))
                     (2 (list (key "RET")))
                     (3 (typing (key "1")))
                     (t (list (key "C-g")))))
            (tuatara.command::*key-question*
             (let ((choices (choices question)))
               (list (cond ((> *tries* 3) (key "C-g"))
                           ((member "y" choices :test #'string=) (key "y"))
                           ((and choices (every (lambda (choice) (< (length choice) 6)) choices))
                            (or (ignore-errors (key (nth (mod *tries* (length choices)) choices))) (key "a")))
                           (t (key "a"))))))
            (t (list (key (if (< *tries* 2) "RET" "C-g"))))))))

(defun seconds-since (then)
  "The seconds gone since THEN, an internal real time."
  (/ (- (get-internal-real-time) then) internal-time-units-per-second 1.0))

(defun asking-p (editor)
  "True when EDITOR waits for an answer."
  (or *in-step* tuatara.command::*key-question* (tuatara.command:editor-minibuffer-active editor)))

(defun still-listing-p (editor)
  "True while the names EDITOR completes on are still being found, for three seconds at most."
  (let ((completion (tuatara.command:editor-completion editor)))
    (and completion (tuatara.command::completion-working completion) (< (seconds-since *began*) 3))))

(defparameter *standing-threads*
  '("main thread" "tuatara hang watch" "tuatara stoppable work" "tuatara file watcher" "tuatara evidence directories"
    "tuatara speller" "tuatara program starting" "tuatara timed calls"
    ;; the walk's editor has no program that parses text: each look at a text looks for it again, for ever,
    ;; on such a thread, which finds none and starts nothing (WALK sees to it that there is none)
    "syntax helper starting in the background")
  "The threads that wait for work as long as the editor runs. Any other is work begun, and ends.")

(defun work-going ()
  "What is under way in the background or not taken in yet, in words; NIL when nothing is."
  (append (mapcar (lambda (job) (string-downcase (type-of job))) tuatara.runtime:*jobs*)
          (when tuatara.command::*actions-from-threads* (list "an action handed over"))
          (loop for thread in (sb-thread:list-all-threads)
                unless (member (sb-thread:thread-name thread) *standing-threads* :test #'equal)
                  collect (sb-thread:thread-name thread))))

(defun next-event (person)
  "The next event PERSON gives the editor: an answer, a tick while work goes on,
the next step, or, no step left, the end."
  (let ((editor tuatara.command:*editor*) (tick (tuatara.frontend:make-event :tick)))
    (cond ((functionp (first *queue*))
           (if (or (funcall (first *queue*)) (> (seconds-since *began*) 8)) (pop *queue*) (sleep 1/200))
           tick)
          (*queue* (pop *queue*))
          ((and (asking-p editor) (still-listing-p editor)) (sleep 1/500) tick)
          ((asking-p editor) (setf *queue* (answer-events editor)) (pop *queue*))
          ((and *current* (not (end-step)))
           ;; a moment, or this thread would take the time the work needs
           (when (sb-thread:wait-on-semaphore (tuatara.frontend.fake::fake-wake person) :timeout 1/200)
             (loop while (sb-thread:try-semaphore (tuatara.frontend.fake::fake-wake person))))
           tick)
          (*steps* (push (pop *steps*) (tuatara.command::editor-deferred editor)) tick)
          (t (tuatara.frontend:make-event :quit)))))

(defmethod tuatara.frontend:frontend-read-event ((person person))
  "The next event of PERSON (NEXT-EVENT)."
  (next-event person))

(defmethod tuatara.frontend:frontend-read-event-timeout ((person person) seconds)
  "The next event of PERSON (NEXT-EVENT), which never takes long, whatever SECONDS is."
  (declare (ignore seconds))
  (next-event person))

;;; What the places are made with

(defun here ()
  "The buffer in front of the person."
  (tuatara.command:current-buffer))

(defun text ()
  "The text of the buffer in front of the person."
  (tuatara.buffer:buffer-string (here)))

(defun messages ()
  "All the editor said so far."
  (let ((buffer (tuatara.buffer:find-buffer "*Messages*")))
    (if buffer (tuatara.buffer:buffer-string buffer) "")))

(defun call (name)
  "Run the command NAME."
  (tuatara.command:call-command (or (tuatara.command::command-symbol name) (error "No command ~a" name))))

(defun visit (name)
  "Open the file NAME of the walk's directory."
  (tuatara.command:show-buffer (values (tuatara.io:visit-file (in name)))))

(defun open-to-change (name &optional mode)
  "Open the file NAME as though it were not opened safely, in MODE when given."
  (visit name)
  (free-buffer)
  (when mode (tuatara.defaults::set-major-mode (here) (find-symbol mode :tuatara.defaults))))

(defun free-buffer ()
  "Let the buffer here be changed, as one not opened safely."
  (setf (tuatara.io:safe-visit-p (here)) nil
        (tuatara.buffer:buffer-read-only-p (here)) nil))

(defun go-to (words)
  "Put point before the first WORDS of the buffer here."
  (let ((at (or (search words (text)) (error "No ~s in ~a" words (text)))))
    (setf (tuatara.buffer:buffer-point (here))
          (length (sb-ext:string-to-octets (text) :end at :external-format :utf-8)))))

(defun select-all ()
  "Make the whole buffer here the region."
  (let ((buffer (here)))
    (setf (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-size buffer)
          (tuatara.buffer:buffer-mark buffer) 0
          (tuatara.buffer:buffer-mark-active-p buffer) t)))

(defun type-in (text &optional (at 0))
  "Put TEXT in the buffer here at the octet AT."
  (tuatara.buffer:buffer-insert (here) at text))

(defun list-files (name &key safe line)
  "List the directory NAME, safely when SAFE: point on LINE, else all marked."
  (let ((list (tuatara.defaults::rimu-show-directory (in name) :safe safe)))
    (unless safe (setf (tuatara.io:safe-visit-p list) nil))
    (if line (go-to line) (call "LIST-TOGGLE-MARKS"))))

(defun wait-for (test)
  "Take in what the background finds until TEST is true."
  (let ((editor tuatara.command:*editor*))
    (loop repeat 1000
          until (funcall test)
          do (sleep 1/100)
             (tuatara.command::take-in-background editor)
             (let ((next (pop (tuatara.command::editor-deferred editor))))
               (when (functionp next) (funcall next))))
    (unless (funcall test) (error "Waited in vain; shown: ~a~%said: ~a" (text) (messages)))))

(defun wait-for-text (words)
  "Wait until WORDS are in the buffer here, and put point there."
  (wait-for (lambda () (search words (text))))
  (go-to words))

(defun wait-for-work ()
  "Wait until nothing goes on in the background."
  (handler-case (wait-for (lambda () (null (work-going))))
    (error (condition) (error "~a~%still going: ~{~a~^, ~}" condition (work-going)))))

(defun find-lines ()
  "Search the files of the evidence and list the lines found."
  (visit "kept/a.txt")
  (let ((start (get-internal-real-time)))
    (setf *queue* (list (paste "found") (lambda () (> (seconds-since start) 0.5)) (key "C-c") (key "C-l"))))
  (call "SEARCH-IN-FILES")
  (wait-for-text "as found"))

;;; The places

(tuatara.runtime:define-record
    (place (:constructor make-place (name maker &key answer say prefix opener parts fresh rest tried-p)) (:copier nil))
  "Where commands are tried."
  (name nil :documentation "The name of PLACE, a keyword.")
  (maker nil :documentation "The function that puts the person in PLACE.")
  (answer "kept/new.txt" :documentation "What is typed at questions in PLACE, a path in the walk's directory.")
  (say nil :documentation "What is typed at questions in PLACE instead, as it stands.")
  (prefix nil :documentation "The prefix argument each command is given in PLACE.")
  (opener nil :documentation "The command whose question each command is given in, or NIL.")
  (rest 0.2 :documentation "The seconds the editor is left alone in PLACE at the end.")
  (fresh nil :documentation "True when PLACE is made anew for each command.")
  (parts 1 :documentation "How many editors share the commands tried in PLACE.")
  (tried-p nil :documentation "The function that says whether a command is tried in PLACE."))

(defvar *places* '()
  "The places, in the order they were defined.")

(defun place-names ()
  "Each place and one of its parts: a list of a name and a number."
  (loop for place in *places*
        append (loop for part below (place-parts place) collect (list (place-name place) part))))

(defun every-command (command)
  "True: COMMAND is tried whatever it is."
  (declare (ignore command))
  t)

(defun named (&rest words)
  "A function that is true of a command with one of WORDS in its name."
  (lambda (command) (some (lambda (word) (search word (symbol-name command))) words)))

(defun made-for-here-p (command)
  "True when COMMAND is made for the kind of buffer here, or writes what a buffer holds."
  (or (some (lambda (entry) (tuatara.defaults::command-place-p (first entry) (here)))
            (gethash command tuatara.defaults::*mode-commands*))
      (member command '("SAVE-BUFFER" "WRITE-FILE" "REVERT-BUFFER" "SAVE-SOME-BUFFERS") :test #'string=)))

(defmacro define-place (name (tried-p &rest options) &body body)
  "Define the place NAME, a keyword, BODY putting the person there; the commands
TRIED-P is true of are tried in it. OPTIONS are those of MAKE-PLACE."
  `(setf *places* (append (remove ,name *places* :key #'place-name)
                          (list (make-place ,name (lambda () ,@body) :tried-p ,tried-p ,@options)))))

(define-place :text (#'every-command) (visit "kept/a.txt") (select-all))
(define-place :note (#'every-command :parts 3 :answer "work/../kept/new.org")
  (open-to-change "kept/notes.org" "ORG-MODE")
  (type-in (format nil "#+title: x~%"))
  (go-to "text of"))
(define-place :list (#'every-command :answer "kept/empty/") (list-files "kept/" :safe t))
(define-place :list-before (#'every-command :answer "shortcut/new") (list-files "kept/"))
(define-place :list-line (#'every-command :answer "/proc/self/root") (list-files "kept/" :line "found.zip"))
(define-place :list-prefix (#'every-command :answer "work/new.txt" :prefix '(4)) (list-files "kept/"))
(define-place :found (#'every-command :answer "work/new" :parts 2)
  (tuatara.defaults::rimu-show-paths (list (list (in "kept/a.txt") (in "kept/sub/c.txt"))) :name "*Found*")
  (wait-for-text "a.txt")
  (call "LIST-TOGGLE-MARKS"))
(define-place :work-list (#'every-command :answer "second/") (list-files "work/"))
(define-place :work-list-prefix (#'every-command :answer "shortcut/empty/" :prefix '(4)) (list-files "work/"))
(define-place :work-line (#'every-command :answer "kept/a.txt") (list-files "work/" :line "w.txt"))
(define-place :work-archive (#'every-command :answer "kept/unpacked/") (list-files "work/" :line "found.zip"))
(define-place :work-org (#'every-command :answer "shortcut/new.txt" :parts 4) (visit "work/note.org") (go-to "(print"))
(define-place :work-text (#'every-command :answer "second/a.txt")
  (visit "work/w.txt")
  (type-in "more ")
  (select-all))
(define-place :work-text-prefix (#'every-command :answer "bild-e/new.txt" :prefix '(4))
  (visit "work/w.txt")
  (type-in "more ")
  (select-all))
(define-place :twice (#'every-command :answer "kept/twice.txt")
  (open-to-change "work/twice.txt")
  (type-in "more "))
(define-place :settings (#'every-command :parts 4 :rest 2)
  ;; the editor's own files sent there
  (setf tuatara-user:*journal-directory* (in "kept/") tuatara-user:*formatted-file-directory* (in "kept/")
        tuatara-user:*org-agenda-files* (list (in "kept/notes.org")) tuatara-user:*copy-out-directory* (in "kept/")
        tuatara-user:*no-file-directory* (in "kept/") tuatara-user:*auto-save-directory* (in "kept/")
        tuatara-user:*state-directory* (in "kept/state/") tuatara-user:*cache-directory* (in "kept/empty/")
        tuatara-user:*capture-template-directories* (list (in "kept/"))
        tuatara-user:*snippet-directories* (list (in "kept/"))
        tuatara-user:*auto-save* t tuatara-user:*auto-save-idle* 0 tuatara-user:*auto-save-interval* 1)
  (open-to-change "kept/notes.org")
  (type-in "more ")
  (visit "work/note.org")
  (type-in "more ")
  (go-to "text"))
(define-place :minibuffer ((named "MINIBUFFER" "PATTERN-FINISH") :opener "FIND-FILE") (visit "kept/a.txt"))

;; the commands made for one kind of buffer
(define-place :git ((lambda (command) (or (made-for-here-p command) (funcall (named "GIT") command)))
                    :answer "kept/new" :parts 2)
  (visit "kept/repo/a.txt")
  (call "GIT")
  (wait-for-work))
(define-place :git-work ((lambda (command) (or (made-for-here-p command) (funcall (named "GIT") command)))
                         :answer "kept/new" :parts 4)
  (visit "work/repo/a.txt")
  (call "GIT")
  (wait-for-work))
(defun git-status-at (directory name)
  "Show the status of the repository in DIRECTORY, point on the line of the file NAME."
  (visit (concatenate 'string directory "repo/a.txt"))
  (call "GIT")
  (wait-for-work)
  (go-to name))
(defun git-work-status-at (name)
  "Show the status of the person's own repository, as it was made, point on the line of the file NAME."
  (restore-work)
  (take-stock-of-work)
  (git-status-at "work/" name))
(define-place :git-changed (#'made-for-here-p :answer "kept/new") (git-status-at "kept/" "a.txt"))
(define-place :git-staged (#'made-for-here-p :answer "kept/new") (git-status-at "kept/" "staged.txt"))
(define-place :git-untracked (#'made-for-here-p :answer "kept/new") (git-status-at "kept/" "loose.txt"))
(define-place :git-work-changed (#'made-for-here-p :answer "kept/new") (git-work-status-at "a.txt"))
(define-place :git-work-staged (#'made-for-here-p :answer "kept/new") (git-work-status-at "staged.txt"))
(define-place :menu ((named "MENU-")) (visit "kept/repo/a.txt") (call "GIT") (wait-for-work) (call "GIT-COMMIT-MENU"))
(define-place :rewind (#'made-for-here-p) (visit "kept/repo/a.txt") (call "GIT-REWIND") (wait-for-work))
(define-place :refs (#'made-for-here-p) (visit "kept/repo/a.txt") (call "GIT-SHOW-REFS") (wait-for-work))
(define-place :refs-below ((named "LIST-PREVIOUS-ENTRY"))
  (visit "kept/repo/a.txt")
  (call "GIT-SHOW-REFS")
  (wait-for-work)
  (loop repeat 2 do (call "LIST-NEXT-ENTRY")))
(define-place :project ((named "PROJECT")) (visit "kept/repo/a.txt"))
(define-place :log (#'made-for-here-p) (visit "kept/repo/a.txt") (call "GIT-LOG") (wait-for-work))
(define-place :commit (#'made-for-here-p)
  (put "work/repo/staged.txt" (princ-to-string (get-internal-real-time)))
  (git "work/repo/" "add" "staged.txt")
  (visit "work/repo/a.txt")
  (call "GIT-COMMIT")
  (wait-for-text "staged")
  (type-in "more "))
(define-place :rebase (#'made-for-here-p)
  (git "work/repo/" "reset" "-q" "--hard")
  (visit "work/repo/a.txt")
  (let ((*answer* "HEAD~1"))
    (call "GIT-REBASE-INTERACTIVE")
    (wait-for-text "pick")))
(defun put-cursors ()
  "Open the notes to be changed, with a change made and a cursor on each of two lines."
  (open-to-change "kept/notes.org")
  (type-in (format nil "x~%"))
  (go-to "text of")
  (call "ADD-CURSOR-BELOW"))

(define-place :cursors ((named "CURSOR" "SPLIT-WRAP") :fresh t) (put-cursors))
;; a mark run at the cursors, two steps made and one taken back: there is a step to go to both ways
(define-place :cursors-run ((named "CURSORS-RUN") :fresh t)
  (put-cursors)
  (call "CURSORS-RUN-TOGGLE")
  (loop repeat 2
        do (tuatara.defaults::run-at-cursors (tuatara.defaults::live-cursors) 'tuatara.defaults::select-word nil))
  (call "CURSORS-RUN-STEP-BACK"))
(define-place :windows ((named "WINDOW" "FRAME"))
  (visit "kept/a.txt")
  (call "SPLIT-WINDOW-BELOW")
  (open-to-change "kept/notes.org"))
(define-place :frames ((named "FRAME") :fresh t) (visit "kept/a.txt") (call "MAKE-FRAME"))
(define-place :picture ((named "PICTURE") :answer "kept/dot.png")
  (open-to-change "kept/notes.org" "ORG-MODE")
  (go-to "text of"))
(define-place :sequence ((named "FORMATTED") :say "20260102T030405==1--first.org")
  (setf tuatara-user:*formatted-file-directory* (in "kept/"))
  (open-to-change "kept/notes.org" "ORG-MODE")
  (go-to "text of"))
(define-place :capture ((named "ORG-CAPTURE"))
  (setf tuatara-user:*org-agenda-files* (list (in "kept/notes.org")))
  (visit "work/note.org")
  (setf *queue* (list (key "t")))
  (let ((*answer* "words"))
    (call "ORG-CAPTURE"))
  (wait-for-text "words"))
(define-place :names ((lambda (command) (or (made-for-here-p command) (funcall (named "RIMU-NAMES") command))))
  (list-files "kept/" :line "a.txt")
  (call "RIMU-EDIT-NAMES")
  (go-to "a.txt")
  (type-in "new-" (tuatara.buffer:buffer-point (here))))
(define-place :new-name ((named "RIMU-RENAME" "RIMU-TOUCH") :say "renamed.txt") (list-files "kept/" :line "a.txt"))
(defun mark-for-deletion (words)
  "Mark the line of the list here holding WORDS for deletion, point left there."
  (wait-for-text words)
  (call "LIST-MARK-FOR-DELETION")
  (go-to words))

(define-place :deletions ((named "LIST-EXECUTE")) (list-files "kept/" :line "a.txt") (mark-for-deletion "a.txt"))
(define-place :gone-into ((named "RIMU-LAST-DIRECTORY"))
  (list-files "kept/" :line "sub")
  (call "RIMU-OPEN")
  (wait-for-text "c.txt"))
(define-place :quick-edit (#'made-for-here-p)
  (list-files "kept/" :line "a.txt")
  (call "RIMU-QUICK-EDIT")
  (free-buffer)
  (type-in "more "))
(define-place :results (#'made-for-here-p) (find-lines))
(define-place :results-edit (#'made-for-here-p)
  (find-lines)
  (call "SEARCH-RESULTS-EDIT")
  (go-to "as found")
  (type-in "not " (tuatara.buffer:buffer-point (here))))
(define-place :sums-report ((named "SUMS-REPORT"))
  (list-files "kept/" :line "a.txt")
  (call "SHA256-SUM")
  (wait-for-work)
  (tuatara.command:show-buffer (tuatara.buffer:find-buffer "*Files summed: a.txt*")))
(define-place :trash (#'made-for-here-p)
  ;; a thing whose place in the trash's own words is in the evidence
  (tuatara.io:trash-path (put "work/thrown.txt" "thrown"))
  (run *root* "sh" "-c" "sed -i 's,/work/,/kept/,' home/.local/share/Trash/info/*")
  (call "TRASH-MANAGER")
  (wait-for-text "thrown")
  (call "LIST-TOGGLE-MARKS"))
(define-place :csv ((lambda (command) (or (made-for-here-p command) (funcall (named "CSV-COLUMN-MODE") command))))
  (open-to-change "kept/data.csv" "CSV-MODE"))
(define-place :csv-columns (#'made-for-here-p :say ";")
  (open-to-change "kept/data.csv" "CSV-MODE")
  (call "CSV-COLUMN-MODE"))
(define-place :latex (#'made-for-here-p)
  (open-to-change "kept/doc.tex" "LATEX-MODE")
  (type-in (format nil "%~%"))
  (setf (tuatara.buffer:buffer-point (here)) (tuatara.buffer:buffer-size (here))))
(define-place :lisp (#'made-for-here-p) (open-to-change "kept/code.lisp" "LISP-MODE"))
(define-place :conflict (#'made-for-here-p)
  (open-to-change "kept/conflict.txt")
  (go-to "ours")
  (call "CONFLICT-MARKERS-MODE")
  (wait-for-work))
(define-place :calendar (#'made-for-here-p) (call "CALENDAR"))
(define-place :agenda (#'made-for-here-p)
  (setf tuatara-user:*org-agenda-files* (list (in "kept/notes.org")))
  (open-to-change "kept/notes.org")
  (call "ORG-AGENDA-LIST")
  (wait-for-work)
  (go-to "Heading"))
(define-place :bookmarks (#'made-for-here-p) (visit "kept/a.txt") (tuatara.defaults::bookmark-set)
  (call "BOOKMARK-MANAGER"))
(define-place :bookmark-named ((named "BOOKMARK" "LIST-EXECUTE") :say "found" :fresh t)
  (visit "kept/a.txt")
  (let ((*answer* "found"))
    (call "BOOKMARK-SET"))
  (call "BOOKMARK-MANAGER")
  (mark-for-deletion "found"))
(define-place :buffers (#'made-for-here-p)
  (open-to-change "kept/a.txt")
  (type-in "more ")
  (call "BUFFER-MANAGER")
  (call "LIST-TOGGLE-MARKS"))
(define-place :cache (#'made-for-here-p) (call "CACHE-MANAGER"))
;; a cache that holds something: its directory is never one in the evidence, where nothing is kept
(define-place :cache-line (#'made-for-here-p)
  (put "work/cache/kea/pictures/one" "drawn")
  (setf tuatara-user:*cache-directory* (in "work/cache/"))
  (call "CACHE-MANAGER")
  (mark-for-deletion "pictures"))
(define-place :auto-saves (#'made-for-here-p) (call "AUTO-SAVES-MANAGER"))
(define-place :servers (#'made-for-here-p) (call "SERVER-MANAGER"))
(define-place :server-named ((named "SERVER-TRUST") :say "tui.example") (call "SERVER-MANAGER"))

(defun trust-a-server ()
  "Have one server on the list of those trusted, a machine that is nowhere."
  (tuatara.defaults::state-list-put tuatara.defaults::*trusted-servers*
                                    (list (list "kea.example" nil nil nil nil nil "2026-01-02"))))

(define-place :server-line (#'made-for-here-p :say "Dropped")
  (trust-a-server)
  (call "SERVER-MANAGER")
  (mark-for-deletion "kea.example"))
(define-place :packages (#'made-for-here-p) (call "PACKAGE-MANAGER"))
;; packages kept in the evidence, one of them from a repository
(define-place :package-line (#'made-for-here-p)
  (setf tuatara-user:*packages-directory* (in "kept/")
        tuatara.packages::*declared-packages* (list (list "kea" (concatenate 'string "file://" (in "work/repo/"))
                                                          nil nil nil)))
  (call "PACKAGE-MANAGER")
  (go-to "kea"))
(define-place :fonts (#'made-for-here-p)
  (setf (tuatara.frontend.fake::fake-fonts (tuatara.command:editor-frontend tuatara.command:*editor*)) '("Kiwi Mono"))
  (call "FONT-LIST"))
(define-place :repl (#'made-for-here-p) (call "LISP-REPL"))
(define-place :help ((lambda (command) (or (made-for-here-p command) (funcall (named "BUTTON") command))))
  (let ((*answer* "save-buffer"))
    (call "DESCRIBE-COMMAND"))
  (tuatara.command:show-buffer (tuatara.buffer:find-buffer "*Help*"))
  (call "FORWARD-BUTTON"))
(define-place :filters (#'made-for-here-p) (call "SEARCH-FILTER-LIST"))
(define-place :jobs (#'made-for-here-p) (call "JOBS-MANAGER"))
(define-place :keys (#'made-for-here-p) (call "GPG-KEYS-MANAGER"))

(defun stand-in-gpg ()
  "Make the program that stands in for gpg: it has one key, which it lists and exports."
  (let ((program (put "gpg" "#!/bin/sh" "for a; do case $a in"
                      "--list-secret-keys) exit 0;;"
                      "--list-keys) printf '%s\\n' 'pub:u:255:22:AABBCCDDEEFF0011:1::::::escaESCA:' \\"
                      "'fpr:::::::::0123456789ABCDEF0123456789ABCDEF01234567:' \\"
                      "'uid:u::::1::X::Kea Taranaki <kea@example.org>:'; exit 0;;"
                      "--export) printf '%s\\n' '-----BEGIN PGP PUBLIC KEY BLOCK-----' kea \\"
                      "'-----END PGP PUBLIC KEY BLOCK-----'; exit 0;;"
                      "esac; done" "exit 2")))
    (sb-posix:chmod program #o700)
    program))

(define-place :key-line (#'made-for-here-p :answer "kept/keys.asc")
  (setf tuatara.defaults::*gpg-program* (stand-in-gpg))
  ;; shut in, the system's own directories are seen as some other user's, and gpg would never be run
  (sb-int:encapsulate 'tuatara.defaults::gpg-home-refusal 'walk (constantly nil))
  (trust-a-server)
  (open-to-change "kept/a.txt")
  (call "GPG-KEYS-MANAGER")
  (wait-for-text "Kea"))
;; the files a PDF of the person's own holds
(define-place :attachments ((lambda (command)
                              (or (made-for-here-p command) (funcall (named "PDF-VIEW-ATTACHMENT-SAVE") command))))
  (put "work/holds.pdf" "%PDF-1.4"
       "1 0 obj <</Type/Catalog/Pages 2 0 R/Names<</EmbeddedFiles<</Names[(seen.txt) 4 0 R]>>>>>> endobj"
       "2 0 obj <</Type/Pages/Kids[3 0 R]/Count 1>> endobj"
       "3 0 obj <</Type/Page/Parent 2 0 R/MediaBox[0 0 72 72]>> endobj"
       "4 0 obj <</Type/Filespec/F(seen.txt)/EF<</F 5 0 R>>>> endobj"
       "5 0 obj <</Type/EmbeddedFile/Length 4>> stream" "seen" "endstream endobj"
       "trailer <</Root 1 0 R/Size 6>>" "startxref" "0" "%%EOF")
  (tuatara.defaults::visit-path (in "work/holds.pdf"))
  (wait-for-work)
  (call "PDF-VIEW-ATTACHMENTS")
  (wait-for-work)
  (tuatara.command:show-buffer (or (tuatara.buffer:find-buffer "*PDF embedded files*")
                                   (error "No files listed: ~a" (messages)))))

;;; Being there: a place is made again when a command left it otherwise than it was

(defvar *placed* nil
  "The place as made: its STATE, point, mark and whether the mark is active; NIL when it is to be made again.")

(defun state ()
  "What tells whether the place is as it was made."
  (let ((buffer (here)) (editor tuatara.command:*editor*))
    (list buffer (tuatara.buffer:buffer-version buffer) (tuatara.modes:buffer-major-mode buffer)
          (tuatara.io:safe-visit-p buffer) (tuatara.buffer:buffer-read-only-p buffer)
          (copy-list tuatara.buffer:*buffers*) (tuatara.command::one-window-p)
          (copy-list (tuatara.command::client-frames editor (tuatara.command::current-client editor)))
          (tuatara.command::editor-menu editor) (tuatara.command::editor-popup editor))))

(defun leave-all (editor)
  "Close every buffer, window, menu and question of EDITOR."
  (tuatara.command:show-buffer (or (tuatara.buffer:find-buffer "*scratch*") (tuatara.buffer:make-buffer "*scratch*")))
  (setf (tuatara.command:editor-running editor) t)
  (call "DELETE-OTHER-FRAMES")
  (unless (tuatara.command::one-window-p) (call "DELETE-OTHER-WINDOWS"))
  (dolist (buffer (copy-list tuatara.buffer:*buffers*))
    (unless (member (tuatara.buffer:buffer-name buffer) '("*Messages*" "*scratch*") :test #'string=)
      (ignore-errors (tuatara.buffer:kill-buffer buffer))))
  (tuatara.command::close-popup editor)
  (tuatara.command::clear-transient-map editor)
  (setf (tuatara.command::editor-menu editor) nil
        (tuatara.command::editor-pending editor) '()
        (tuatara.command::editor-unread editor) '()
        (tuatara.command::editor-keys-recording editor) nil
        (tuatara.command::editor-keys-playing editor) nil
        (tuatara.command::editor-collecting-prefix editor) nil))

(defun go-there (place editor)
  "Put EDITOR in PLACE, made anew unless it is as it was made."
  (cond ((and *placed* (not (place-fresh place)) (equal (first *placed*) (state)))
         (destructuring-bind (point mark active) (rest *placed*)
           (setf (tuatara.buffer:buffer-point (here)) point
                 (tuatara.buffer:buffer-mark (here)) mark
                 (tuatara.buffer:buffer-mark-active-p (here)) active)))
        (t (leave-all editor)
           (tuatara.command::set-prefix editor nil)
           (handler-case (funcall (place-maker place))
             (error (condition)
               ;; nothing can be tried there: told, and the walk ends
               (write-line-of (list "making the place" (place-name place) (list :failed (princ-to-string condition))
                                    '() 0 '()))
               (setf *steps* '())
               (error condition)))
           (wait-for-work)
           ;; what making the place changed is not laid to the command given in it
           (let ((changes (changes)))
             (when changes (write-line-of (list "making the place" (place-name place) :done changes 0 '()))))
           (setf *placed* (list (state) (tuatara.buffer:buffer-point (here)) (tuatara.buffer:buffer-mark (here))
                                (tuatara.buffer:buffer-mark-active-p (here))))))
  (tuatara.command::set-prefix editor nil))

;;; A step: one command given

(defvar *out* nil
  "The stream each step's line is written to.")

(defvar *place* nil
  "The place this editor tries.")

(defvar *outcome* nil
  "What came of the step's command: :NOT-RUN, :DONE, :REFUSED, :QUIT or (:FAILED
WORDS); and written of one not run as the directory is evidence, :HELD-BACK.")

(defvar *said* '()
  "What the editor said since the step began, the latest first.")

(defun note-said (original text)
  "Keep TEXT, a message shown, by ORIGINAL, noting it in *SAID* on the editor's thread."
  (unless (tuatara.command::away-from-editor-p) (push text *said*))
  (funcall original text))

(defun note-outcome (original command function buffer)
  "Run COMMAND by ORIGINAL, which takes FUNCTION and BUFFER too, noting in *OUTCOME* what comes of it."
  (handler-bind ((error (lambda (condition)
                          (when (member *outcome* '(:done :quit))
                            (let ((words (remove #\Newline (princ-to-string condition))))
                              (setf *outcome*
                                    (cond ((or (typep condition 'tuatara.io:writing-refused)
                                               (search "read-only" words)
                                               ;; caught by the command and told as the reason it did nothing
                                               (search "is an evidence directory (" words))
                                           :refused)
                                          ((typep condition 'tuatara.runtime:quit) :quit)
                                          (t (list :failed words)))))))))
    (when (eq *outcome* :not-run) (setf *outcome* :done))
    (funcall original command function buffer)))

(defun begin-step (command)
  "Give COMMAND in the place, when it is one tried there."
  (let ((editor tuatara.command:*editor*) (*in-step* t))
    (setf *began* (get-internal-real-time) *queue* '() *answers* 0 *question* nil *tries* 0
          *answer* (cond ((place-say *place*))
                         ((char= #\/ (char (place-answer *place*) 0))
                          (concatenate 'string (place-answer *place*) (in "kept/new.txt")))
                         (t (in (place-answer *place*)))))
    (go-there *place* editor)
    (when (or (eq command :idle) (funcall (place-tried-p *place*) command))
      (setf *current* command *began* (get-internal-real-time) *queue* '() *answers* 0 *question* nil *tries* 0
            *outcome* :not-run *said* '())
      (cond ((eq command :idle)
             (let ((start *began*))
               (setf *outcome* :done *in-step* nil)
               (setf *queue* (list (lambda () (sleep 1/50) (> (seconds-since start) (place-rest *place*)))))))
            (t (setf (tuatara.command::editor-this-key editor)
                     (tuatara.frontend:spec-key (first (tuatara.frontend:parse-key-sequence "("))))
               (when (place-prefix *place*) (tuatara.command::set-prefix editor (place-prefix *place*)))
               (flet ((give () (tuatara.command:run-command editor command)))
                 (cond ((place-opener *place*)
                        (setf *queue* (list (lambda ()
                                              (when (tuatara.command:editor-minibuffer-active editor)
                                                ;; one that ends the question does not come back here
                                                (setf *outcome* :not-run *queue* '())
                                                (give)))))
                        (call (place-opener *place*)))
                       (t (give))))
               (setf (tuatara.command:editor-running editor) t))))))

(defun end-step ()
  "Write what came of the step and put back what it changed, once nothing it
began goes on; true when so. Work that goes on after thirty seconds is written
in the step's line."
  (let ((going (work-going)) (late (> (seconds-since *began*) 30)))
    (when (or late (null going))
      (let ((changes (changes)) (command *current*) (said (reverse *said*)))
        ;; what began meanwhile may still write: the step has not ended
        (when (or late (null (work-going)))
          (write-line-of (list (if (eq command :idle) "idle" (string-downcase command)) (place-name *place*)
                               (if (and (member *outcome* '(:done :not-run))
                                        (some (lambda (line)
                                                (or (search "is an evidence directory (" line)
                                                    (search "another name in the evidence directory" line)))
                                              said))
                                   (if (eq *outcome* :done) :refused :held-back)
                                   *outcome*)
                               changes (seconds-since *began*) going
                               said))
          (setf *current* nil tuatara.runtime:*jobs* '())
          (cond (changes (setf *placed* nil) (restore) (take-stock))
                ((work-changed-p) (setf *placed* nil) (restore-work) (take-stock-of-work)))
          t)))))

(defun write-line-of (entry)
  "Write ENTRY on a line of its own of what the walk found."
  (with-standard-io-syntax
    (let ((*print-readably* nil) (*package* (find-package :keyword)))
      (format *out* "~s~%" entry)))
  (finish-output *out*))

(defun commands ()
  "Every command of the editor, by name."
  (sort (loop for command being the hash-keys of tuatara.command::*commands* collect command)
        #'string< :key #'symbol-name))

(defun walk (root place part &key plain starred only)
  "Try in PLACE, a name, those of every command that fall to PART (PLACE-NAMES),
in the empty directory ROOT; what is found goes into ROOT/found, a line each: the
command, the place, what came of it, what changed in the evidence, how long it
took, the work that did not end and what the editor said. Then the editor is left
alone for a while and ended. With PLAIN no directory is evidence; with STARRED it is by entries with
a *, one of them through a link, cases/1/evidence. ONLY, a list of
names in small letters, tries those alone."
  (setf *root* root
        *place* (or (find place *places* :key #'place-name) (error "No place ~a" place))
        tuatara.defaults:*config-file* (put "init.lisp" ";; no packages")
        tuatara.defaults::*mounts-file* (put "no-drives")
        tuatara-user:*untrusted-directories* '()
        tuatara.command:*tick-interval* 1/20
        ;; every step waits for its work, which on a busy machine would come after everyone else's
        tuatara.runtime::*background-niceness* 0)
  (when (tuatara.syntax::syntax-helper-program)
    (error "The walk's editor has a program that parses text: its start is work to wait for"))
  (make-material)
  (when starred
    (ensure-directories-exist (in "cases/1/"))
    (sb-posix:symlink "../../kept" (in "cases/1/evidence")))
  (unless plain
    (setf tuatara-user:*evidence-directories*
          (if starred (list (in "cases/*/evidence/") (in "bild*/")) (list (in "kept/") (in (composed "bild-é/"))))))
  (sb-int:encapsulate 'tuatara.command::run-command-body 'walk #'note-outcome)
  (sb-int:encapsulate 'tuatara.command::log-message 'walk #'note-said)
  (with-open-file (*out* (in "found") :direction :output :external-format :utf-8)
    (let ((before (contents)))
      (take-stock)
      (setf *steps* (append (loop for command in (if only
                                                     (mapcar #'tuatara.command::command-symbol
                                                             (mapcar #'string-upcase only))
                                                     (commands))
                                  for number from 0
                                  when (or only (= part (mod number (place-parts *place*))))
                                    collect (let ((command command)) (lambda () (begin-step command))))
                            (list (lambda () (begin-step :idle)))))
      (tuatara.command:run-editor (make-instance 'person :width 100 :height 24 :keep-history nil)
                                  :setup #'tuatara.defaults:install-defaults
                                  :buffer (tuatara.buffer:make-buffer "*scratch*"))
      (write-line-of (list "leaving" place :done (changes) 0))
      ;; the octets and attributes after all of it
      (write-line-of (list "contents" place :done
                           (loop for entry in (set-exclusive-or before (contents) :test #'equalp)
                                 collect (list (subseq (first entry) (length *root*)) :changed))
                           0))
      (write-line-of (list "end" place :done '() 0)))))
