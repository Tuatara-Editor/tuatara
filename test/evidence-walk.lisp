;;;; test/evidence-walk.lisp --- Every command of the editor tried on an evidence directory, where nothing changes.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test evidence-walk
  :description "Every command of the command table given from many places (files, lists, archives, git, menus) with an evidence directory at hand and yes said to every question: nothing in it changes, while the same steps write in a plain directory.")

(defparameter *walk-exceptions*
  '(("^(cursors-move-past-limit|cursors-replay)$" "run another command at the cursors, each tried by itself")
    ("^mark-run-step-(back|forward)$" "move the region within a run of marks")
    ("^(insert-pasted-text|mouse-yank-primary)$" "put text from outside in the buffer, written to no file")
    ("^(keyboard-quit|tuatara-quit|minibuffer-cancel)$" "give up what is under way: they end in a quit, not an outcome")
    ("^search-in-(files|formatted)$" "ask until a line found is chosen; the places of lines found begin with one")
    ("^search-filter-remove$" "widens a list shown, which has to be narrowed first")
    ("^font-list-(copy|use)$" "work in a window of the desktop, which the shut-in editors have none of")
    ("^pdf-view-show-source" "need a PDF made here by LaTeX, which the shut-in editors do not run")
    ("^daemon-quit$" "ends an editor running in the background, which has tests of its own")
    ("^terminal" "a program in a terminal is the person's own, held by no refusal")
    ("^man(-|$)" "show manual pages, which the shut-in editors have none of")
    ("^gpg-lock$" "tells an agent of gpg's, which the shut-in editors have none of")
    ("^buffers-keep-client$" "chooses among the clients of an editor running in the background, and writes no file")
    ("^stop-job$" "stops work under way, which the walk lets end before each command; it writes nothing itself"))
  "The commands the walk cannot try: a regular expression for their names, and why.")

(defparameter *walk-controls*
  '((:work-text "write-file") (:twice "save-buffer" "save-some-buffers")
    (:work-list "rimu-copy" "rimu-move" "rimu-symlink" "rimu-archive-create")
    (:work-line "rimu-hardlink" "rename-visited-file")
    (:work-archive "rimu-archive-extract" "rimu-make-directory")
    (:list-before "rimu-wipe-files" "list-delete-marked")
    (:names "rimu-names-finish") (:new-name "rimu-rename" "rimu-touch")
    (:work-org "tangle-this-code-block" "org-export-html")
    (:git-work "git-save-patch" "git-bundle-create")
    (:git-changed "git-reverse") (:git-staged "git-unstage") (:git-untracked "git-stage")
    (:deletions "list-execute") (:package-line "package-update-marked")
    (:key-line "gpg-keys-export") (:attachments "pdf-view-attachment-save"))
  "Steps that write in kept/ when it is no evidence: a place of the walk and the commands given there.")

(defun shut-in-command (root image)
  "The command, a list of strings, that starts IMAGE with nothing to write in but
ROOT, a native name ending in /: no network, no drives, none of the person's own
settings, and ROOT/kept/ a second time as ROOT/second/."
  (flet ((place (name) (concatenate 'string root name)))
    (append (list "bwrap" "--ro-bind" "/" "/" "--dev" "/dev" "--proc" "/proc" "--tmpfs" "/tmp" "--tmpfs" "/run")
            (loop for drives in (remove-duplicates
                                 (loop for name in '("/mnt" "/media")
                                       for real = (ignore-errors (tuatara.io:real-path name))
                                       when real collect (string-right-trim "/" (tuatara.io:native real)))
                                 :test #'string=)
                  unless (uiop:string-prefix-p "/run/" drives) append (list "--tmpfs" drives))
            (list "--bind" root root "--bind" (place "kept") (place "second")
                  ;; in memory, as each of the editor's lists is written to the drive at once
                  "--tmpfs" (place "state")
                  "--unshare-pid" "--unshare-net" "--unshare-ipc" "--die-with-parent" "--clearenv")
            (loop for (name value) in `(("PATH" "/usr/bin:/bin") ("LANG" "C.UTF-8") ("TUATARA_HEAP_DECIDED" "1")
                                        ("HOME" ,(place "home")) ("XDG_STATE_HOME" ,(place "state"))
                                        ("TMPDIR" ,(place "tmp/"))
                                        ("XDG_RUNTIME_DIR" ,(place "run")) ("GNUPGHOME" ,(place "home/.gnupg")))
                  append (list "--setenv" name value))
            (list image))))

(defun start-walk (image directory place part &key plain starred only)
  "Start an editor, IMAGE shut in, that tries PLACE's PART in a new directory of
DIRECTORY (TUATARA.EVIDENCE-WALKER:WALK, PLAIN, STARRED and ONLY as it has them).
Returns the process and the native name of its directory."
  (let ((root (format nil "~a~(~a~)-~d~:[~;-plain~]~:[~;-starred~]/" (tuatara.io:native directory) place part
                      plain starred)))
    (dolist (name '("kept/" "second/" "home/" "state/" "tmp/" "run/"))
      (ensure-directories-exist (sb-ext:parse-native-namestring (concatenate 'string root name))))
    (sb-posix:chmod (concatenate 'string root "run") #o700)
    (with-open-file (out (sb-ext:parse-native-namestring (concatenate 'string root "forms.lisp")) :direction :output)
      (with-standard-io-syntax
        (let ((*package* (find-package :keyword)))
          (dolist (file (list (first (asdf:output-files 'asdf:compile-op
                                                        (asdf:find-component "tuatara/frontend-fake" "fake")))
                              (first (asdf:output-files 'asdf:compile-op
                                                        (asdf:find-component "tuatara/tests" "evidence-walker")))))
            (format out "~s~%" `(cl:load ,(sb-ext:native-namestring file))))
          ;; the image has no such symbols until the files before are loaded
          (format out "(tuatara.evidence-walker:walk ~s ~s ~d :plain ~s :starred ~s :only '~s)~%(sb-ext:exit :code 0 :abort t)~%"
                  root place part (and plain t) (and starred t) only))))
    (let ((command (shut-in-command root image)))
      (values (sb-ext:run-program (first command) (rest command) :search t :input nil :wait nil :external-format :utf-8
                                                                 :output (concatenate 'string root "said")
                                                                 :error :output)
              root))))

(defun walk-found (root)
  "What the walk in ROOT wrote, a list for each step; and what it said, when it did not get to its end."
  (let* ((found (ignore-errors
                 (with-open-file (in (sb-ext:parse-native-namestring (concatenate 'string root "found"))
                                     :external-format :utf-8)
                   (with-standard-io-syntax
                     (let ((*read-eval* nil))
                       (loop for entry = (ignore-errors (read in nil)) while entry collect entry))))))
         (ended (equal "end" (first (first (last found))))))
    (values found
            (unless ended
              (let ((said (or (ignore-errors (file-text (concatenate 'string root "said"))) "")))
                (subseq said (max 0 (- (length said) 1500))))))))

(defun walk-all (image directory walks)
  "Take each of WALKS, lists of START-WALK's arguments after DIRECTORY, some at a
time, five minutes at most each; for each a list of itself, what it found and,
when it did not end, what it said."
  (let ((left walks) (going '()) (done '())
        (most (max 2 (min 16 (floor (tuatara.runtime:cpu-count) 2)))))
    (flet ((end (entry)
             (destructuring-bind (walk process root since) entry
               (declare (ignore since))
               (when (sb-ext:process-alive-p process) (sb-ext:process-kill process sb-unix:sigkill))
               (sb-ext:process-wait process)
               (multiple-value-bind (found said) (walk-found root)
                 (push (list walk found said) done)))))
      (unwind-protect
           (loop while (or left going)
                 do (loop while (and left (< (length going) most))
                          do (let ((walk (pop left)))
                               (multiple-value-bind (process root) (apply #'start-walk image directory walk)
                                 (push (list walk process root (get-internal-real-time)) going))))
                    (sleep 1/50)
                    (dolist (entry going)
                      (when (or (not (sb-ext:process-alive-p (second entry)))
                                (> (- (get-internal-real-time) (fourth entry)) (* 300 internal-time-units-per-second)))
                        (setf going (remove entry going))
                        (end entry))))
        (dolist (entry going)
          (when (sb-ext:process-alive-p (second entry)) (sb-ext:process-kill (second entry) sb-unix:sigkill)))))
    (nreverse done)))

(defun shutting-in-works-p (directory)
  "True when a program can be shut in here as the walk's editors are, tried in DIRECTORY."
  (let ((root (concatenate 'string (tuatara.io:native directory) "tried/")))
    (dolist (name '("kept/" "second/" "state/"))
      (ensure-directories-exist (sb-ext:parse-native-namestring (concatenate 'string root name))))
    (let ((command (shut-in-command root "true")))
      (eql 0 (ignore-errors (sb-ext:process-exit-code
                             (sb-ext:run-program (first command) (rest command) :search t)))))))

(defun outcomes-in-words (entries)
  "What came of a command in each place, from ENTRIES, a list of a place, the
outcome and what the editor said each: a list of each outcome, the last words
said with it, and the places it was the same in."
  (let ((groups '()))
    (loop for (place outcome said) in entries
          for same = (assoc outcome groups :test #'equal)
          do (if same
                 (push place (third same))
                 (push (list outcome (first (last said)) (list place)) groups)))
    groups))

(defun walk-exception (command)
  "Why the walk need not have tried COMMAND, a name in small letters, or NIL."
  (second (find-if (lambda (entry) (cl-ppcre:scan (first entry) command)) *walk-exceptions*)))

(define-test (evidence-walk every-command-leaves-evidence-as-it-was)
  :time-limit 900
  ;; every command of the table from every place, in editors of their own: no file, name, time or attribute there
  ;; changes, the directory named by its path or reached by a link that an entry with a * matches; each command came to its work somewhere, or is excepted by name; and the steps known to write in a
  ;; plain directory do, so that the walk is seen to try them
  (with-test-directory (dir)
    (if (not (shutting-in-works-p dir))
        (skip "bwrap cannot shut a program in here" (true nil))
        (let ((image (make-editor-image dir)) (tried (make-hash-table :test 'equal)) (written '()) (unended '())
              (outcomes (make-hash-table :test 'equal)))
          (when (true (and image t) "the image made")
            (let* ((plain (loop for (place . commands) in *walk-controls*
                                collect (list place 0 :plain t :only commands)))
                   (places (tuatara.evidence-walker:place-names))
                   (starred (loop for walk in places collect (append walk '(:starred t))))
                   (all (walk-all image dir (append places starred plain)))
                   (walks (remove-if (lambda (one) (find :plain (first one))) all)))
              (loop for ((place part) found said) in all
                    do (false said "~a, part ~d: did not end; it said ~a" place part said))
              (loop for (nil found) in walks
                    do (loop for (command place outcome changes nil going said) in found
                             do (when changes (push (list command place changes) written))
                                (when going (push (list command place going) unended))
                                (push (list place outcome said) (gethash command outcomes))
                                (when (member outcome '(:done :refused)) (setf (gethash command tried) t))))
              (is equal '()
                  (loop for (place outcome) in (gethash "making the place" outcomes)
                        when (consp outcome) collect (list place outcome))
                  "places that could not be made, so that nothing was tried there")
              (dolist (name '("making the place" "idle" "leaving" "contents" "end")) (remhash name outcomes))
              (is equal '() written "evidence changed: the command, the place and what")
              ;; what goes on past its step could write in a later one, whose command would be blamed
              (is equal '() unended "work that did not end in thirty seconds: the command, the place and the work")
              (is equal '()
                  (loop for command in (sort (alexandria:hash-table-keys outcomes) #'string<)
                        unless (or (gethash command tried) (walk-exception command))
                          collect (cons command (outcomes-in-words (gethash command outcomes))))
                  "commands that came to their work from no place, with each outcome, what was said and where: ~
                   give them a place (test/evidence-walker.lisp)")
              (loop for (expression) in *walk-exceptions*
                    do (true (some (lambda (command) (cl-ppcre:scan expression command))
                               (alexandria:hash-table-keys outcomes))
                             "~a: no such command any more" expression))
              ;; the same steps, allowed and not
              (loop for ((place . rest) found) in (set-difference all walks)
                    do (dolist (command (getf (rest rest) :only))
                         (true (fourth (find command found :key #'first :test #'string=))
                               "~a from ~a writes in a plain directory" command place)
                         (true (member (second (assoc place (gethash command outcomes))) '(:refused :held-back))
                             "~a from ~a with the directory evidence" command place)))))))))

(define-test (evidence-walk directory-there-keeps-its-permissions)
  ;; the editor's own directory set to one in an evidence directory: others may read it, and it is not made private
  (with-test-directory (dir)
    (let ((there (concatenate 'string (tuatara.io:native dir) "seized/")))
      (ensure-directories-exist there)
      (sb-posix:chmod there #o755)
      (let ((before (tuatara.io:path-stamp there)))
        (with-evidence-directories ((list there))
          (fail (tuatara.io:ensure-private-directory there) 'tuatara.io:writing-refused))
        (is equalp before (tuatara.io:path-stamp there)))
      (tuatara.io:ensure-private-directory there)
      (is eql #o700 (logand #o777 (tuatara.io:stamp-mode (tuatara.io:path-stamp there))) "made private elsewhere"))))
