;;;; lisp/git/repository.lisp --- Submodules, ignored files, notes, subtrees and sparse checkouts.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; In a status o opens the submodule menu, i the ignore menu, T the notes
;;;; menu, O the subtree menu and > the sparse checkout menu.
;;;; A status lists the submodules a repository has; RET on one shows its own
;;;; status. A file of patterns git ignores is written here only when it is a
;;;; file of its own, never through a link.

(in-package #:tuatara.git)

;;; Submodules

(defun git-submodule-line-path (line &optional paths)
  "The path in LINE, one of git submodule status: the state's letter, the
commit, the path (spaces in it kept), and, in brackets, what the commit is
described as, which one not checked out (-) and one git cannot describe have
not; NIL when there is none. Brackets ending one of PATHS, those .gitmodules
names, are the path's."
  (let* ((from (position #\Space line :start (min 1 (length line))))
         (path (and from (string-trim " " (subseq line from))))
         (described (and path (plusp (length path)) (char/= (char line 0) #\-)
                         (not (member path paths :test #'string=))
                         (char= (char path (1- (length path))) #\))
                         (search " (" path :from-end t))))
    (let ((path (if described (subseq path 0 described) path)))
      (and path (plusp (length path)) path))))

(defun parse-git-submodules (text &optional paths)
  "TEXT, what git submodule status printed in a repository whose .gitmodules
names PATHS (GIT-SUBMODULE-LINE-PATH), as a list of (PATH STATE), STATE
a word: checked out as recorded, not checked out, at another commit, or
clashing."
  (loop for line in (uiop:split-string text :separator '(#\Newline))
        for path = (git-submodule-line-path line paths)
        when path
          collect (list path
                        (case (char line 0)
                          (#\- "not checked out") (#\+ "at another commit") (#\U "clashing") (t "as recorded")))))

(defun git-submodule-paths (top)
  "The paths the .gitmodules of the repository at TOP names (its path =
lines), read without git and with the care of GIT-SMALL-FILE; NIL when it
names none, or is not a small file of its own."
  (let ((text (handler-case (git-small-file top (concatenate 'string top ".gitmodules") ".gitmodules")
                (git-refused () ""))))
    (loop for line in (uiop:split-string text :separator '(#\Newline))
          for words = (string-trim '(#\Space #\Tab #\Return) line)
          for equals = (position #\= words)
          when (and equals (string= "path" (string-right-trim '(#\Space #\Tab) (subseq words 0 equals))))
            collect (string-trim "\"" (string-trim '(#\Space #\Tab) (subseq words (1+ equals)))))))

(defun git-submodules (job top)
  "On JOB's thread: the submodules of the repository at TOP (PARSE-GIT-SUBMODULES),
none without a .gitmodules; in a repository not trusted, those of the paths
its .gitmodules names (GIT-SUBMODULE-PATHS) that its index records, each not
looked into (their own settings could name programs)."
  (and (tuatara.io:path-kind (concatenate 'string top ".gitmodules") :follow nil)
       (if (git-look-only-reason top)
           (let ((paths (git-submodule-paths top)))
             (and paths
                  (loop for entry in (uiop:split-string (git-job-output job top (list* "ls-files" "--stage" "-z" "--"
                                                                                        paths))
                                                        :separator (list (code-char 0)))
                        for tab = (position #\Tab entry)
                        when (and tab (uiop:string-prefix-p "160000 " entry))
                          collect (list (subseq entry (1+ tab)) "not looked into"))))
           (parse-git-submodules (git-job-output job top (list "submodule" "status")) (git-submodule-paths top)))))

(defun git-ask-submodule (prompt top then)
  "Ask with PROMPT for a submodule of the repository at TOP (the one on
point's line of a status first), then call THEN with its path."
  (let ((at (git-entry-at :submodule)))
    (git-ask-one-of "Reading the submodules" top #'git-submodules prompt "No submodule" then
                    :candidates (lambda (modules)
                                  (mapcar (lambda (m) (make-candidate (first m) :annotation (second m))) modules))
                    :default (lambda (modules) (or at (first (first modules)))))))

(define-command git-submodule-add (:cursors :once)
  "Add a repository, its address asked for, as a submodule at a path asked
for (named after the address when nothing is typed), cloned there."
  (with-git-repository (top)
    (let ((address (git-read-address "Address of the submodule: ")))
      (when address
        (let* ((name (let ((base (car (last (tuatara.text:split-words address '(#\/ #\:))))))
                       (if (and base (uiop:string-suffix-p base ".git")) (subseq base 0 (- (length base) 4)) base)))
               (path (string-trim '(#\Space)
                                  (read-string "Path of the submodule: "
                                               :initial (or name "") :details address))))
          (if (git-inside-path-p path)
              (git-over-network "Adding a submodule" top (list "submodule" "add" "--" address path)
                                (format nil "Added the submodule ~a" path))
              (refuse "Not a path within the repository: ~a" path)))))))

(define-command git-submodule-update (:cursors :once)
  "Check every submodule out at the commit this repository records (cloning
those not checked out yet), and theirs in turn; with -r in the submodule menu
at the newest commit of the branch each follows instead."
  (with-git-repository (top switches)
    (git-over-network "Updating the submodules" top (append (list "submodule" "update" "--init" "--recursive") switches)
                      "Updated the submodules")))

(define-command git-submodule-sync (:cursors :once)
  "Take each submodule's address again from .gitmodules, after it changed there."
  (with-git-repository (top)
    (git-run "Syncing the submodules" top (list "submodule" "sync" "--recursive") "Synced the submodules' addresses")))

(define-command git-submodule-remove (:cursors :once)
  "Remove a submodule, asked for, after asking: its directory and its entry in
.gitmodules go, the removal staged. While .gitmodules has changes not staged
git refuses, and nothing is removed."
  (with-git-repository (top)
    (git-ask-submodule "Remove submodule: " top
                       (lambda (path)
                         (when (yes-or-no-p* (format nil "Remove the submodule ~a and its directory?"
                                                     path)
                                             :details '(("Changes in it are lost." . :warning)))
                           (start-git-job "Removing a submodule"
                                          (lambda (job)
                                            ;; asked first whether it would: git refuses while .gitmodules has
                                            ;; changes not staged, and by then the directory would be empty
                                            (git-job-output job top (list "rm" "-f" "--dry-run" "--" path))
                                            (git-job-output job top (list "submodule" "deinit" "-f" "--" path))
                                            (git-job-output job top (list "rm" "-f" "--" path)))
                                          (lambda (text)
                                            (declare (ignore text))
                                            (message "Removed the submodule ~a" path))
                                          :refresh top))))))

(define-command git-submodule-status (:cursors :once)
  "Show the status of a submodule, asked for (the one on point's line first), as \\[git] shows a repository's."
  (with-git-repository (top)
    (git-ask-submodule "Status of submodule: " top
                       (lambda (path) (git-show-status (concatenate 'string top (string-right-trim "/" path) "/"))))))

(define-menu git-submodule-menu (:title "Submodule" :show git-menu-shows-p :note git-menu-note)
  "Open the submodule menu: add a submodule, check them out, take their
addresses again, remove one or show its status. \\`C-h' there lists every action."
  ("Submodules"
   ("a" "Add" git-submodule-add)
   ("u" "Check them out" git-submodule-update)
   ("s" "Take their addresses again" git-submodule-sync)
   ("g" "Show one's status" git-submodule-status)
   ("d" "Remove one" git-submodule-remove))
  ("Switches"
   ("- r" "Newest of the branch each follows" :switch "--remote")))

;;; Ignoring files

(defun git-ignore-escaped (path)
  "PATH written as a pattern git ignores that file alone by: \\, [, ], * and
? taken as themselves, and spaces at its end kept."
  (let* ((end (length (string-right-trim " " path)))
         (escaped (with-output-to-string (out)
                    (loop for c across (subseq path 0 end)
                          do (when (find c "\\[]*?") (write-char #\\ out))
                             (write-char c out)))))
    (with-output-to-string (out)
      (write-string escaped out)
      (loop repeat (- (length path) end) do (write-string "\\ " out)))))

(defun git-ignore-pattern (top &optional directory)
  "The pattern offered for ignoring the file on point's line of a status, or
the current file: its path from TOP, or from DIRECTORY (the directory it is
in, ending in /), anchored with a /, its characters git would read as a
pattern's taken as themselves (GIT-IGNORE-ESCAPED)."
  (let ((path (git-file-here top)))
    (if path
        (let ((from (if directory (subseq (concatenate 'string top path) (length directory)) path)))
          (concatenate 'string "/" (git-ignore-escaped from)))
        "")))

(defun git-write-ignore-pattern (file pattern)
  "Add PATTERN as a line of FILE, a file of patterns git ignores, made with
the directories it is in when it is not there, unless it is a line of it already;
refused when FILE is a link or not a file. The file is written whole again in
one step, a link put in its place meanwhile replaced, never followed. Returns
words saying what was done, and true when FILE was written, as two values.
Reads and writes the file: call it from a thread working in the background."
  (let ((kind (tuatara.io:path-kind file :follow nil)))
    (if (and kind (not (eq kind :regular)))
        (format nil "~a is not a file of its own: not written" (abbreviated-path file))
        (let ((old (if kind
                       (tuatara.io:file-octets file :limit (* 16 1024 1024) :follow nil)
                       (make-array 0 :element-type '(unsigned-byte 8)))))
          (if (member pattern (uiop:split-string (tuatara.text:lenient-string old) :separator '(#\Newline))
                      :test #'string=)
              (format nil "~a is in ~a already" pattern (abbreviated-path file))
              (progn
                (tuatara.io:ensure-directories file)
                (tuatara.io:replace-file
                 file
                 (concatenate '(vector (unsigned-byte 8))
                              old
                              ;; a line of its own, even when the file does not end in one
                              (if (and (plusp (length old)) (/= 10 (aref old (1- (length old))))) #(10) #())
                              (tuatara.text:string-octets (format nil "~a~%" pattern)))
                 :mode (if kind (logand #o7777 (tuatara.io:stamp-mode (tuatara.io:path-stamp file :follow nil))) #o666))
                (values (format nil "~a ignored, in ~a" pattern (abbreviated-path file)) t)))))))

(defun git-add-ignore-pattern (file pattern top)
  "Add PATTERN to FILE, a file of patterns git ignores (GIT-WRITE-IGNORE-PATTERN),
in the background: FILE a native path, or a function of the job and TOP that
finds it there. Says what was done; the status of the repository at TOP is
read again once the file is written."
  (start-git-job "Ignoring a pattern"
                 (lambda (job)
                   ;; written by the editor, not by git, which refuses this itself
                   (when (git-reads-only-p top)
                     (throw 'git-failed (format nil "~a is looked at only: nothing written"
                                                (abbreviated-path top))))
                   (git-write-ignore-pattern (if (functionp file) (funcall file job top) file) pattern))
                 (lambda (words written)
                   (message "~a" words)
                   (if written (git-refresh-repository top) (note-command-failed)))))

(defun git-ignore-in (where)
  "Ask for a pattern for git to ignore and add it WHERE: :SHARED the
repository's own .gitignore at its top, :DIRECTORY the .gitignore of the
current file's directory, :PRIVATE git's own exclude file, which is never
committed."
  (with-git-repository (top)
    (let* ((directory (and (eq where :directory)
                           (let ((path (git-file-here top)))
                             (if path (tuatara.io:parent-path (concatenate 'string top path)) top))))
           (pattern (string-left-trim '(#\Space) (read-string "Ignore: " :initial (git-ignore-pattern top directory)))))
      (cond ((zerop (length (string-trim '(#\Space) pattern))) (refuse "No pattern given: nothing ignored"))
            ((find #\Newline pattern) (refuse "A pattern is one line"))
            ((eq where :private)
             (git-add-ignore-pattern (lambda (job top)
                                       (git-output-line job top (list "rev-parse" "--path-format=absolute"
                                                                      "--git-path" "info/exclude")))
                                     pattern top))
            (t (git-add-ignore-pattern (concatenate 'string (or directory top) ".gitignore") pattern top))))))

(define-command git-ignore-shared (:cursors :once)
  "Have git ignore a pattern asked for (the file on point's line, or the
current one, offered), in the repository's .gitignore, committed with it."
  (git-ignore-in :shared))

(define-command git-ignore-directory (:cursors :once)
  "Have git ignore a pattern asked for in the .gitignore of the current file's directory."
  (git-ignore-in :directory))

(define-command git-ignore-private (:cursors :once)
  "Have git ignore a pattern asked for here alone, in git's own exclude
file, which is never committed."
  (git-ignore-in :private))

(define-menu git-ignore-menu (:title "Ignore" :show git-menu-shows-p :note git-menu-note)
  "Open the ignore menu: have git ignore a file or a pattern, for everyone
\(.gitignore at the top or in the file's directory) or here alone. \\`C-h' there
lists every action."
  ("Ignore"
   ("t" "For everyone, at the top" git-ignore-shared)
   ("s" "For everyone, in this directory" git-ignore-directory)
   ("p" "Here alone" git-ignore-private)))

;;; Notes

(defun git-note-show (top revision hash note)
  "Show the buffer where the note on the commit HASH of the repository at TOP,
REVISION as it was typed, is written, NOTE (its note so far) in it to begin
with; the one begun already for that commit, when there is one."
  (let ((begun (git-buffer-of top 'git-commit-mode :note-on hash)))
    (if begun
        (progn (message "A note on ~a is begun already: ~a"
                        revision
                        (substitute-command-keys
                         "\\<git-commit-mode>\\[git-commit-finish] writes it, \\[git-commit-cancel] gives it up"))
               (pop-to-buffer begun :other t))
        (git-edit-buffer "*git note: ~a*" top 'git-commit-mode
                         (git-commit-text note :none
                                          (format nil "write this note on ~a~:[ (~a)~;~*~]"
                                                  (escape-controls revision) (string= revision hash)
                                                  (subseq hash 0 (min 12 (length hash)))))
                         0 'git-note-on hash))))

(define-command git-notes-edit (:cursors :once)
  "Write a note on a commit asked for (the one on point's line first, else
HEAD) in a buffer of its own, as a commit's message is written, its note so
far there to begin with: \\<git-commit-mode>\\[git-commit-finish] writes it,
\\[git-commit-cancel] gives it up. A note says more of a commit without
changing it. It is written on the commit the revision named when it was
asked for, whatever is committed meanwhile."
  (with-git-repository (top)
    (git-ask-revision "Note on: " top
                      (lambda (revision)
                        (git-ask "Reading the note" top
                                 (lambda (job top)
                                   (let ((hash (string-trim '(#\Newline)
                                                            (git-job-try job top
                                                                         (list "rev-list" "--max-count=1" revision
                                                                               "--")))))
                                     (and (plusp (length hash))
                                          (multiple-value-bind (text ok)
                                              (git-job-try job top (list "notes" "show" hash))
                                            (values hash (if ok (string-right-trim '(#\Newline) text) ""))))))
                                 (lambda (hash &optional note)
                                   (if hash
                                       (git-note-show top revision hash note)
                                       (refuse "No commit ~a" revision))))))))

(defun git-note-finish (buffer top revision note)
  "Write NOTE, the text of BUFFER above what it says of the note, as the note
on REVISION of the repository at TOP, over the one there, and close BUFFER;
an empty one is not written, and that is said."
  (if (zerop (length (string-trim '(#\Space #\Newline #\Tab) note)))
      (refuse "No note written: \\[git-notes-remove] takes one away")
      (git-run "Writing a note" top (list "notes" "add" "-f" "-F" "-" revision)
               (format nil "Wrote a note on ~a" revision)
               :input note
               :then (lambda (text)
                       (declare (ignore text))
                       (when (live-buffer-p buffer) (tuatara.buffer:kill-buffer buffer))))))

(define-command git-notes-remove (:cursors :once)
  "Take away the note on a commit asked for."
  (with-git-repository (top)
    (git-ask-revision "Take the note away from: " top
                      (lambda (revision)
                        (git-run "Taking a note away" top (list "notes" "remove" revision)
                                 (format nil "Took the note away from ~a" revision))))))

(define-command git-notes-prune (:cursors :once)
  "Take away the notes on commits the repository no longer has."
  (with-git-repository (top)
    (git-run "Pruning the notes" top (list "notes" "prune") "Pruned the notes")))

(define-menu git-notes-menu (:title "Notes" :show git-menu-shows-p :note git-menu-note)
  "Open the notes menu: write a note on a commit, take one away, or prune
those on commits gone. \\`C-h' there lists every action."
  ("Notes"
   ("T" "Write a note on a commit" git-notes-edit)
   ("r" "Take a note away" git-notes-remove)
   ("p" "Prune the notes" git-notes-prune)))

;;; Subtrees

(defun git-read-prefix (prompt)
  "Ask with PROMPT for a directory within the repository for a subtree
\(GIT-INSIDE-PATH-P, a / at either end left out); NIL, said so, for one
that is not."
  (let ((prefix (string-trim '(#\Space #\/) (read-string prompt))))
    (if (git-inside-path-p prefix)
        prefix
        (progn (message "Not a directory within the repository: ~a" prefix) (note-command-failed) nil))))

(defun git-subtree (verb doing done)
  "Run git subtree VERB (add, pull, push) over the network for a directory, a
repository (a remote's name or an address) and a branch or revision asked
for, with the subtree menu's switches, DOING said meanwhile and DONE, a
format given the directory, once done."
  (with-git-repository (top switches)
    (let ((prefix (git-read-prefix (format nil "Subtree directory to ~a: " verb))))
      (when prefix
        (let ((repository (git-read-address (format nil "Repository to ~a: " verb)
                                            :details (format nil "A remote's name or an address, for the subtree ~a."
                                                             (escape-controls prefix)))))
          (when repository
            (let ((ref (git-read-name "Branch or revision: " '() :default "main")))
              (when ref
                (git-over-network doing top (append (list "subtree" verb (format nil "--prefix=~a" prefix))
                                                    switches (list repository ref))
                                  (format nil done prefix))))))))))

(define-command git-subtree-add (:cursors :once)
  "Bring another repository's branch into a new directory of this one as a
subtree, its history joined in (one commit with -s in the subtree menu)."
  (git-subtree "add" "Adding a subtree" "Added the subtree ~a"))

(define-command git-subtree-pull (:cursors :once)
  "Bring the newer commits of another repository's branch into the subtree directory."
  (git-subtree "pull" "Pulling into a subtree" "Pulled into the subtree ~a"))

(define-command git-subtree-push (:cursors :once)
  "Send the commits that changed the subtree directory to another repository's branch."
  (git-subtree "push" "Pushing a subtree" "Pushed the subtree ~a"))

(define-command git-subtree-split (:cursors :once)
  "Make a history of the commits that changed a directory asked for, as if it
were a repository of its own, and say the commit it ends at (a branch of it
with =b in the subtree menu)."
  (with-git-repository (top switches)
    (let ((prefix (git-read-prefix "Subtree directory to split: ")))
      (when prefix
        (git-run "Splitting a subtree" top (append (list "subtree" "split" (format nil "--prefix=~a" prefix)) switches)
                 (lambda (text) (format nil "~a split off, ending at ~a" prefix
                                        (string-trim '(#\Newline #\Space)
                                                     (car (last (tuatara.text:split-words text '(#\Newline))))))))))))

(define-menu git-subtree-menu (:title "Subtree" :show git-menu-shows-p :note git-menu-note)
  "Open the subtree menu: bring another repository into a directory, pull its
newer commits, push the directory's, or split the directory's history off.
\\`C-h' there lists every action."
  ("Bring in"
   ("a" "Add" git-subtree-add)
   ("f" "Pull" git-subtree-pull))
  ("Send out"
   ("p" "Push" git-subtree-push)
   ("s" "Split" git-subtree-split))
  ("Switches"
   ("- s" "One commit, not its history" :switch "--squash")
   ("= b" "A branch of the split" :option "--branch=")))

;;; Sparse checkouts

(defun git-read-directories (prompt)
  "Ask with PROMPT for directories of the repository, apart by spaces, one
with a space in its name in quotes as a shell takes it (\"My files\"); NIL,
said so, when one is not within it (GIT-INSIDE-PATH-P) or none is given."
  (multiple-value-bind (directories ok why) (tuatara.text:command-words (read-string prompt))
    (unless ok
      (message "~a" why)
      (note-command-failed)
      (return-from git-read-directories nil))
    (cond ((null directories) (message "No directory given") (note-command-failed) nil)
          ((find-if-not #'git-inside-path-p directories)
           (message "Not a directory within the repository: ~a"
                    (find-if-not #'git-inside-path-p directories))
           (note-command-failed)
           nil)
          (t directories))))

(define-command git-sparse-set (:cursors :once)
  "Check out only directories asked for (and the files at the top), the rest of
the repository kept out of the files."
  (with-git-repository (top)
    (let ((directories (git-read-directories "Check out only the directories: ")))
      (when directories
        (git-run "Narrowing the checkout" top (list* "sparse-checkout" "set" "--cone" "--" directories)
                 (format nil "Checked out only ~{~a~^, ~}" directories))))))

(define-command git-sparse-add (:cursors :once)
  "Check out directories asked for too, in a sparse checkout."
  (with-git-repository (top)
    (let ((directories (git-read-directories "Check out the directories too: ")))
      (when directories
        (git-run "Widening the checkout" top (list* "sparse-checkout" "add" "--" directories)
                 (format nil "Checked out ~{~a~^, ~} too" directories))))))

(define-command git-sparse-disable (:cursors :once)
  "Check the whole repository out again."
  (with-git-repository (top)
    (git-run "Checking everything out" top (list "sparse-checkout" "disable") "The whole repository is checked out")))

(define-command git-sparse-reapply (:cursors :once)
  "Keep out of the files again what the sparse checkout leaves out, after a merge or a rebase brought some in."
  (with-git-repository (top)
    (git-run "Narrowing the checkout again" top (list "sparse-checkout" "reapply")
             "Checked out as the sparse checkout says")))

(define-menu git-sparse-menu (:title "Sparse checkout" :show git-menu-shows-p :note git-menu-note)
  "Open the sparse checkout menu: check out only some directories, more of them,
everything again, or narrow it again. \\`C-h' there lists every action."
  ("Directories"
   ("s" "Only these" git-sparse-set)
   ("a" "These too" git-sparse-add)
   ("r" "Narrow again" git-sparse-reapply)
   ("d" "Everything again" git-sparse-disable)))

(defun install-git-repository ()
  "Bind the submodule menu to o, the ignore menu to i, the notes menu to T,
the subtree menu to O and the sparse checkout menu to > in a status."
  (define-keys *git-status-keymap* '(("o" git-submodule-menu) ("i" git-ignore-menu) ("T" git-notes-menu)
                                     ("O" git-subtree-menu) (">" git-sparse-menu))))
