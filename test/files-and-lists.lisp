;;;; test/files-and-lists.lisp --- Files, archives, rimu lists, servers and packages kept right.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test files-and-lists
  :description "Work on files and the lists of them done as said: archives told and refused by what the
programs say, auto-saved copies listed in the background, bookmarks kept current cheaply, .gitignore
files capped, AppImages unpacked once at a time, sessions opened on a character's start, rimu lists
naming the right entry and the right duplicates, questions given up with the program asking them,
and packages' refusals read only when there is one.")

(defun thread-of-call (name thunk &key (seconds 10))
  "The thread the function NAME is first called on while THUNK runs, waited
for up to SECONDS; NIL when it is not called."
  (let ((thread nil))
    (sb-int:encapsulate name 'thread-seen
                        (lambda (function &rest arguments)
                          (unless thread (setf thread sb-thread:*current-thread*))
                          (apply function arguments)))
    (unwind-protect
         (progn (funcall thunk)
                (tuatara.runtime:wait-until (lambda () thread) seconds))
      (sb-int:unencapsulate name 'thread-seen))))

;;; Archives

(define-test (files-and-lists archive-failure-carried-as-a-condition)
  ;; what a program reading an archive did is kept in the condition, not read back from its words
  (let ((kind (assoc :zip tuatara.defaults::*archive-kinds*)))
    (with-functions-replaced ((tuatara.io:sandbox-run (lambda (&rest arguments)
                                                        (declare (ignore arguments))
                                                        (values nil :too-much nil))))
      (let ((condition (handler-case (tuatara.defaults::run-archive-program :bsdtar kind '("-t"))
                         (error (e) e))))
        (true (typep condition 'tuatara.defaults::archive-program-failed))
        (is eq :too-much (and (typep condition 'tuatara.defaults::archive-program-failed)
                              (tuatara.defaults::archive-program-outcome condition)))))
    (with-functions-replaced ((tuatara.io:sandbox-run (lambda (&rest arguments)
                                                        (declare (ignore arguments))
                                                        (values nil :failed "Wrong password"))))
      (let ((condition (handler-case (tuatara.defaults::run-archive-program :7zz kind '("l"))
                         (error (e) e))))
        (true (and (typep condition 'tuatara.defaults::archive-program-failed)
                   (tuatara.defaults::archive-program-locked-p condition)))))))

(define-test (files-and-lists seven-zip-not-its-own-asked-once)
  ;; a program that answers but is not 7-Zip's own is kept as such, not asked again at each use
  (let ((asked 0)
        (kept tuatara.defaults::**seven-zip**))
    (setf tuatara.defaults::**seven-zip** nil)
    (unwind-protect
         (with-functions-replaced ((tuatara.io:sandbox-find-program (lambda (name) (and (equal name "7zz") "/x/7zz")))
                                   (tuatara.io:sandbox-run (lambda (&rest arguments)
                                                             (declare (ignore arguments))
                                                             (incf asked)
                                                             (values (tuatara.text:string-octets "7-Zip 16.02 p7zip")
                                                                     :done nil))))
           (false (tuatara.defaults::seven-zip))
           (false (tuatara.defaults::seven-zip))
           (is = 1 asked))
      (setf tuatara.defaults::**seven-zip** kept))))

(define-test (files-and-lists archive-kind-from-the-copy)
  ;; the kind is told from the sealed copy the programs read, not from the file read again
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "box.zip" dir))))
      (alexandria:write-byte-vector-into-file
       (coerce #(80 75 5 6 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0) '(vector (unsigned-byte 8))) path)
      (tuatara.defaults::call-with-archive-copy
       path
       (lambda (copy)
         ;; the file changed after the copy was made
         (alexandria:write-string-into-file "plain text now" path :if-exists :supersede)
         (is eq :zip (first (tuatara.defaults::archive-kind path copy))))))))

;;; Auto-saves, bookmarks, recent files

(define-test (files-and-lists auto-saved-path-files-listed)
  ;; the copy of a file named *.path is a copy, not the file holding a long name
  (with-test-directory (dir)
    (let* ((copies (namestring (merge-pathnames "copies/" dir)))
           (tuatara-user:*auto-save-directory* copies)
           (file (namestring (merge-pathnames "notes.path" dir))))
      (alexandria:write-string-into-file "old" file)
      (ensure-directories-exist copies)
      (alexandria:write-string-into-file "new" (tuatara.defaults::auto-save-path file))
      (true (find file (tuatara.defaults::auto-save-copies)
                  :key (lambda (copy) (getf copy :file)) :test #'string=)))))

(define-test (files-and-lists auto-saves-deleted-asked-with-names-escaped)
  ;; the question before auto-saved copies are deleted shows a name holding a line end or a mark turning the text's
  ;; direction as escapes, in both of its lists: the files, and those open here with changes not saved
  (with-test-directory (dir)
    (let* ((buffer (tuatara.defaults::buffer-in-mode "*Auto-saves*" 'tuatara.defaults::auto-saves-mode))
           (file (format nil "~aplan~cb~ctxt" (namestring dir) #\Newline (code-char #x202E)))
           (copy (list :file file :copy (format nil "~acopy" (namestring dir))))
           (asked nil))
      (flet ((given (value) (lambda (function &rest arguments) (declare (ignore function arguments)) value)))
        (sb-int:encapsulate 'tuatara.defaults::list-entries-of 'given (given (list copy)))
        (sb-int:encapsulate 'tuatara.defaults::auto-saves-in-use 'given
                            (given (list (tuatara.defaults::auto-save-copy-key copy))))
        (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'recorded
                            (lambda (function prompt &key details)
                              (declare (ignore function prompt))
                              (setf asked details)
                              nil))
        (unwind-protect
             (tuatara.defaults::delete-entries (tuatara.modes:buffer-major-mode buffer) buffer '() :deletion)
          (sb-int:unencapsulate 'tuatara.defaults::list-entries-of 'given)
          (sb-int:unencapsulate 'tuatara.defaults::auto-saves-in-use 'given)
          (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'recorded)
          (tuatara.buffer:kill-buffer buffer)))
      (true (search "plan^Jb<202E>txt" asked) "~a" asked)
      (true (search "copied again soon: plan^Jb<202E>txt" asked) "~a" asked)
      (false (find (code-char #x202E) asked)))))

(define-test (files-and-lists auto-saves-listed-away-from-the-editor)
  ;; the copies are looked at on a thread of their own, so a drive not answering holds nothing up
  (with-test-directory (dir)
    (let ((tuatara-user:*auto-save-directory* (namestring (merge-pathnames "copies/" dir)))
          (buffer (tuatara.defaults::buffer-in-mode "*Auto-saves*" 'tuatara.defaults::auto-saves-mode)))
      (unwind-protect
           (let ((thread (thread-of-call 'tuatara.defaults::auto-save-copies
                                         (lambda () (tuatara.defaults::auto-saves-show buffer)))))
             (true thread)
             (false (eq thread sb-thread:*current-thread*)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (files-and-lists list-from-thread-latest-wins)
  ;; of two listings of a list that overlap, the one begun first and ended last is let go, and told so while
  ;; it works; the list says what it is doing until one ends
  (let ((buffer (tuatara.defaults::buffer-in-mode "*Listed twice*" 'tuatara.defaults::special-mode))
        (gate (sb-thread:make-semaphore)) (taken (sb-thread:make-semaphore))
        (filled '()) (first-wanted :unasked))
    (sb-int:encapsulate 'tuatara.command:defer-action 'list-from-thread
                        (lambda (function action &rest options)
                          (declare (ignore function options))
                          (funcall action)
                          (sb-thread:signal-semaphore taken)))
    (unwind-protect
         (flet ((take (found) (push found filled)))
           (tuatara.defaults::show-list-from-thread buffer "Listing them..."
                                                     (lambda (wanted)
                                                       (sb-thread:wait-on-semaphore gate :timeout 10)
                                                       (setf first-wanted (funcall wanted))
                                                       :first)
                                                     #'take)
           (is string= (format nil "Listing them...~%") (tuatara.buffer:buffer-string buffer))
           (tuatara.defaults::show-list-from-thread buffer "Listing them..."
                                                     (lambda (wanted) (declare (ignore wanted)) :second)
                                                     #'take)
           (true (sb-thread:wait-on-semaphore taken :timeout 10))
           (sb-thread:signal-semaphore gate)
           (true (sb-thread:wait-on-semaphore taken :timeout 10))
           (is equal '(:second) filled)
           (false first-wanted))
      (sb-int:unencapsulate 'tuatara.command:defer-action 'list-from-thread)
      (sb-thread:signal-semaphore gate)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (files-and-lists bookmark-manager-key-cheap)
  ;; the key the shown manager is kept current by reads the bookmarks once a second at most
  (tuatara.defaults::bookmarks-key nil)
  (true (<= (calls-of 'tuatara.defaults::state-list-entries
                      (lambda () (dotimes (i 20) (tuatara.defaults::bookmarks-key nil))))
            1)))

(define-test (files-and-lists office-documents-held-back)
  ;; an Office document may hold macros: not opened outside unless its kind is added
  (false (intersection '(:docx :xlsx :pptx :odt :ods :odp) tuatara-user:*open-externally-kinds*)))

(define-test (files-and-lists recent-files-examined-away-from-the-editor)
  ;; the files of the list of recent files are examined on a thread of their own
  (let ((thread (thread-of-call 'tuatara.io:path-stamp
                                (lambda ()
                                  (let ((gathering (tuatara.defaults::start-recent-file-stamps
                                                    (list (cons "/nonexistent-recent" nil)))))
                                    (tuatara.defaults::take-recent-file-stamps gathering
                                                                               (make-hash-table :test 'equal)))))))
    (true thread)
    (false (eq thread sb-thread:*current-thread*))))

;;; Files and directories

(define-test (files-and-lists gitignore-capped)
  ;; a .gitignore larger than the cap has no rules; a line too long is passed over
  (with-test-directory (dir)
    (let ((large (namestring (merge-pathnames "large/.gitignore" dir)))
          (long (namestring (merge-pathnames "long/.gitignore" dir))))
      (ensure-directories-exist large)
      (ensure-directories-exist long)
      (let ((tuatara.defaults::*gitignore-most-octets* 64))
        (alexandria:write-string-into-file (format nil "~{~a~%~}" (loop repeat 20 collect "*.log")) large)
        (false (tuatara.defaults::gitignore-rules large (directory-namestring large))))
      (alexandria:write-string-into-file (format nil "~a~%*.tmp~%" (make-string 5000 :initial-element #\a)) long)
      (is = 1 (length (tuatara.defaults::gitignore-rules long (directory-namestring long))))))
  ;; a file whose size the system gives as 0 but which gives more is held to the cap as it is read
  (is eq :too-large (nth-value 1 (tuatara.defaults::read-text-file "/proc/self/smaps" :most 10000))))

(defun slow-unpacker (dir name seconds)
  "A program called NAME in DIR that unpacks as an AppImage does, slowly: its
AppRun written first, then, SECONDS later, the file late; its path."
  (let ((program (namestring (merge-pathnames name dir))))
    (alexandria:write-string-into-file
     (format nil "#!/bin/sh~%mkdir -p squashfs-root && : > squashfs-root/AppRun~%sleep ~a~%: > squashfs-root/late~%"
             seconds)
     program)
    (sb-posix:chmod program #o700)
    program))

(defun unpack-in-thread (program cancel)
  "A thread unpacking PROGRAM as an AppImage (UNPACKED-APPIMAGE) with CANCEL,
which gives the directory, or :FAILED when it is refused."
  (sb-thread:make-thread (lambda ()
                           (handler-case (tuatara.defaults::unpacked-appimage program cancel)
                             (error () :failed)))))

(defun forget-unpacked (program)
  "Delete what the AppImage PROGRAM was unpacked into in the cache."
  (ignore-errors (tuatara.io:delete-tree (tuatara.defaults::appimage-directory program))))

(define-test (files-and-lists appimages-of-one-name-kept-apart)
  ;; two AppImages of one name in two directories do not take away what the other was unpacked into
  (with-test-directory (dir)
    (let ((programs (loop for place in '("a/" "b/")
                          for directory = (merge-pathnames place dir)
                          do (ensure-directories-exist directory)
                          collect (slow-unpacker directory "kea" 0))))
      (unwind-protect
           (let ((unpacked (loop for program in programs
                                 collect (tuatara.defaults::unpacked-appimage program (list nil)))))
             (false (apply #'string= unpacked))
             (dolist (directory unpacked)
               (true (probe-file (concatenate 'string directory "late")) "~a" directory)))
        (mapc #'forget-unpacked programs)))))

(define-test (files-and-lists appimage-unpacked-once-at-a-time)
  ;; two unpackings of one program at once: the second waits for all of the first, AppRun written
  ;; early or not, and nothing is deleted under it
  (with-test-directory (dir)
    (let ((program (slow-unpacker dir "slow-unpacker" 0.6)))
      (unwind-protect
           (let ((first (unpack-in-thread program (list nil))))
             (sleep 0.2)
             (let* ((second (unpack-in-thread program (list nil)))
                    (b (sb-thread:join-thread second :default :failed :timeout 30))
                    (late (and (stringp b) (probe-file (concatenate 'string b "late"))))
                    (a (sb-thread:join-thread first :default :failed :timeout 30)))
               (true (stringp a))
               (is equal a b)
               (true late)))
        (forget-unpacked program)))))

(define-test (files-and-lists appimage-wait-stopped)
  ;; a wait for another unpacking to end is stopped when the job is
  (with-test-directory (dir)
    (let ((program (slow-unpacker dir "stopped-unpacker" 3)))
      (unwind-protect
           (let ((first (unpack-in-thread program (list nil))))
             (sleep 0.2)
             (let* ((start (get-internal-real-time))
                    (second (unpack-in-thread program (list t)))
                    (b (sb-thread:join-thread second :default :timeout :timeout 30)))
               (is eq :failed b)
               ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
               (true (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second))))
             (sb-thread:join-thread first :default nil :timeout 30))
        (forget-unpacked program)))))

(define-test (files-and-lists session-point-on-a-character)
  ;; a point kept inside a character, the file changed since, opens on that character's start
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "accent.txt" dir))))
      (alexandria:write-string-into-file "é" path :external-format :utf-8)
      (let ((buffer (handler-case (tuatara.defaults::session-open (list :file 1 path))
                      (error () nil))))
        (true buffer)
        (when buffer
          (is = 0 (tuatara.buffer:buffer-point buffer))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (files-and-lists sweep-of-old-copies-in-the-background)
  ;; making a private directory never waits on the sweep of old ones
  (with-test-directory (dir)
    (let ((directory (tuatara.io:slash-ended (tuatara.io:native dir))))
      (remhash directory tuatara.defaults::*old-copies-swept*)
      (let ((thread (thread-of-call 'tuatara.defaults::forget-old-copies
                                    (lambda ()
                                      (tuatara.defaults::delete-private-directory
                                       (tuatara.defaults::new-private-directory directory))))))
        (true thread)
        (false (eq thread sb-thread:*current-thread*))))))

(define-test (files-and-lists writing-candidates-kept)
  ;; a question whose answer is written to makes a directory's entries once while it does not change
  (with-test-directory (dir)
    (let ((tuatara.defaults::*file-candidates-kept* nil)
          (chosen (list (namestring (merge-pathnames "a.txt" dir)))))
      (alexandria:write-string-into-file "a" (merge-pathnames "a.txt" dir))
      (is = 1 (calls-of 'tuatara.defaults::file-candidates-of
                        (lambda ()
                          (dotimes (i 3)
                            (tuatara.defaults::directory-candidates (pathname dir) chosen :writing t))))))))

(define-test (files-and-lists rename-asks-for-a-path)
  ;; renaming the file visited asks as for any path, with its directories completed
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "old.txt" dir)))
          (asked nil))
      (alexandria:write-string-into-file "text" file)
      (sb-int:encapsulate 'tuatara.defaults::read-path 'seen
                          (lambda (function &rest arguments) (setf asked t) (apply function arguments)))
      (unwind-protect
           (run-keys (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                           ;; the question of C-x C-f is not the one looked for
                           (lambda () (setf asked nil))
                           (format nil "M-x ~a RET C-g" (rimu-typed "rename-visited-file"))))
        (sb-int:unencapsulate 'tuatara.defaults::read-path 'seen)
        (kill-buffers-visiting dir))
      (true asked))))

(define-test (files-and-lists rename-takes-the-name-typed)
  ;; a new name that is part of another file's is taken as typed, not as that file
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "old.txt" dir))))
      (alexandria:write-string-into-file "text" file)
      (alexandria:write-string-into-file "other" (merge-pathnames "report.org" dir))
      (unwind-protect
           (run-keys (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                           (format nil "M-x ~a RET C-a C-k ~a RET" (rimu-typed "rename-visited-file")
                                   (rimu-typed (namestring (merge-pathnames "port.org" dir))))))
        (kill-buffers-visiting dir))
      (true (probe-file (merge-pathnames "port.org" dir)))
      (is string= "other" (alexandria:read-file-into-string (merge-pathnames "report.org" dir))))))

(define-test (files-and-lists path-from-a-safe-file-opened-safely)
  ;; a path written in a file opened safely opens its target safely, no C-u needed
  (with-test-directory (dir)
    (let ((target (namestring (merge-pathnames "target.txt" dir)))
          (note (namestring (merge-pathnames "note.txt" dir))))
      (alexandria:write-string-into-file "target" target)
      (alexandria:write-string-into-file target note)
      (unwind-protect
           (progn
             (run-keys (format nil "C-u C-x C-f C-a C-k ~a RET C-x C-p" (rimu-typed note)))
             (let ((buffer (tuatara.defaults::buffer-visiting target)))
               (true buffer)
               (true (and buffer (tuatara.io:safe-visit-p buffer)))))
        (kill-buffers-visiting dir)))))

(define-test (files-and-lists shrunk-file-holds-less)
  ;; a file cut short while it is read does not hold what it had to
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "short.bin" dir)))
          (real #'tuatara.io:fd-stamp))
      (alexandria:write-string-into-file "abc" path)
      (with-functions-replaced ((tuatara.io:fd-stamp
                                 (lambda (&rest arguments)
                                   ;; the size as it was when asked, before the file was cut
                                   (let ((s (apply real arguments)))
                                     (tuatara.io:make-stamp (tuatara.io:stamp-dev s) (tuatara.io:stamp-ino s) 6
                                                             (tuatara.io:stamp-mtime s) (tuatara.io:stamp-nlink s)
                                                             (tuatara.io:stamp-mode s) (tuatara.io:stamp-uid s)
                                                             (tuatara.io:stamp-gid s))))))
        (false (tuatara.defaults::file-holds-p path (tuatara.text:string-octets "abcdef")))))))

(define-test (files-and-lists wiping-sizes-asked-in-the-job)
  ;; the sizes of the files to wipe are asked by the job, not on the editor's thread
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "gone.txt" dir))))
      (alexandria:write-string-into-file "secret" path)
      (let ((thread (thread-of-call 'tuatara.io:path-size (lambda () (tuatara.defaults::start-wiping (list path))))))
        (true thread)
        (false (eq thread sb-thread:*current-thread*)))
      (tuatara.runtime:wait-until (lambda () (not (probe-file path))) 10))))

(define-test (files-and-lists note-link-patterns-refused)
  ;; a pattern from a note that could take for ever is not run
  (false (tuatara.syntax:compile-pattern-or-why "(.*)*X" :untrusted t))
  (true (tuatara.syntax:compile-pattern-or-why "(.*)*X"))
  ;; nor is it looked for as text, which would find no file and say no more: it is said to be refused
  (is equal "(a+)+b is not run from a file: a repeat of a part that itself repeats, which can take for ever"
      (tuatara.defaults::follow-denote-files-link "(a+)+b"))
  ;; one that is no regular expression is still text
  (true (cl-ppcre:scan (tuatara.syntax:compile-pattern "(a+" :case-fold t :or-text t :untrusted t) "x(A+")))

(define-test (files-and-lists trust-forgotten-told)
  ;; forgetting a project's trust drops it from both lists and tells those who keep answers
  (with-test-directory (dir)
    (let ((root (tuatara.io:slash-ended (tuatara.io:native dir)))
          (told nil))
      (tuatara.defaults::state-list-put tuatara.defaults::*trusted* (list root))
      (let ((tuatara.defaults::*trust-changed-functions* (list (lambda (r) (setf told r)))))
        (tuatara.defaults::forget-project-trust root))
      (false (member root (tuatara.defaults::state-list-entries tuatara.defaults::*trusted*) :test #'equal))
      (is equal root told))))

;;; Rimu

(define-test (files-and-lists one-letter-name-is-the-file)
  ;; a file called a is the file, not the directory
  (with-test-directory (dir)
    (alexandria:write-string-into-file "x" (merge-pathnames "a" dir))
    (let ((f (rimu-session dir (list "g f a RET" (format nil "M-x ~a RET" (rimu-typed "show-file-name"))))))
      (true (tuatara.frontend.fake:fake-frame-showing f (namestring (merge-pathnames "a" dir)))))
    (rimu-forget)))

(define-test (files-and-lists duplicates-leave-out-links-and-empty-files)
  ;; another name of one file is no copy of it, and empty files hold nothing to free
  (with-found-tree (dir)
    (let ((box (merge-pathnames "box/" dir)))
      (sb-posix:link (namestring (merge-pathnames "copy.txt" box)) (namestring (merge-pathnames "link.txt" box)))
      (alexandria:write-string-into-file "" (merge-pathnames "empty-1.txt" box))
      (alexandria:write-string-into-file "" (merge-pathnames "empty-2.txt" box))
      (multiple-value-bind (f editor) (found-session "rimu-duplicates" box nil)
        (declare (ignore f))
        (let ((lines (rimu-lines editor)))
          (true (line-with lines "2 files the same as another, in 1 group"))
          (false (line-with lines "empty-1.txt")))))))

(define-test (files-and-lists trash-question-names-escaped)
  ;; a name from the trash's own records is shown with its control characters written out
  (with-operations-tree (dir)
    (let ((name (format nil "e~cx.txt" (code-char 27)))
          (asked '()))
      (alexandria:write-string-into-file "x" (here dir name))
      (ops-session dir (format nil "g f e RET D y"))
      (sb-int:encapsulate 'tuatara.defaults::yes-or-no-p* 'seen
                          (lambda (function prompt &rest arguments)
                            (push prompt asked)
                            (apply function prompt arguments)))
      (unwind-protect (ops-session dir "g t d x n RET" :width 200)
        (sb-int:unencapsulate 'tuatara.defaults::yes-or-no-p* 'seen))
      (true asked)
      (false (find-if (lambda (prompt) (find (code-char 27) prompt)) asked)))))

;;; Servers and packages

(define-test (files-and-lists ssh-question-given-up-with-its-program)
  ;; a question still open when the program that ran ssh ends is given up, not waited on
  (let* ((given-up (list nil))
         (thread (sb-thread:make-thread
                  (lambda ()
                    (let ((tuatara.command::*running-editor* (cons nil (sb-thread:main-thread)))
                          (tuatara.defaults::*questions-given-up* given-up))
                      (tuatara.defaults::ask-on-editor (lambda () "answer")))))))
    (sleep 0.2)
    (setf (car given-up) t)
    (let ((result (sb-thread:join-thread thread :default :still-waiting :timeout 5)))
      (when (eq result :still-waiting) (sb-thread:terminate-thread thread))
      (false result))))

(define-test (files-and-lists ssh-question-closed-with-its-program)
  ;; the question put in the minibuffer ends once the program that asked it has
  (let ((update (tuatara.defaults::quit-when-given-up (list nil))))
    (is = 1/4 (funcall update)))
  ;; with nothing to give it up, it waits for its answer alone, waking nothing
  (false (tuatara.defaults::quit-when-given-up nil))
  (fail (funcall (tuatara.defaults::quit-when-given-up (list t))) tuatara.runtime:quit))

(define-test (files-and-lists hidden-question-closed-with-its-program)
  ;; a passphrase asked for a program closes as the other questions do once the program has ended
  (let ((answer :none))
    (run-keys (list (lambda ()
                      (setf answer (handler-case
                                       (tuatara.command:read-password
                                        "Passphrase: " :update (tuatara.defaults::quit-when-given-up (list t)))
                                     (tuatara.runtime:quit () :given-up))))))
    (is eq :given-up answer)))

(define-test (files-and-lists server-listing-bounded)
  ;; a listing of a directory on a server holds 8 M characters of names at most
  (is = (* 8 1024 1024) tuatara.defaults::*sftp-most-listed-characters*))

(define-test (files-and-lists refusal-read-only-when-kept)
  ;; while a package is compiled apart there is no kept refusal, and nothing is read for one
  (let ((tuatara.packages::*package-compiling* :apart)
        (asked '()))
    (sb-int:encapsulate 'tuatara.packages::read-kept-list 'seen
                        (lambda (function file) (push file asked) (funcall function file)))
    (unwind-protect
         (ignore-errors (tuatara.packages::refuse-as-before (tuatara.packages::make-package-check "none" nil)))
      (sb-int:unencapsulate 'tuatara.packages::read-kept-list 'seen))
    (false (member nil asked))))

(define-test (files-and-lists gitignore-rules-capped-in-number)
  ;; a .gitignore of very many short rules keeps the first ten thousand of them (*gitignore-most-rules*)
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames ".gitignore" dir))))
      (with-open-file (out path :direction :output)
        (loop repeat 500000 do (write-line "x" out)))
      (is = 10000 (length (tuatara.defaults::gitignore-rules path (directory-namestring path)))))))

(define-test (files-and-lists gitignore-read-as-git-reads)
  ;; a space after a backslash stays at the end of a pattern; a git configuration's value ends at ; or # outside
  ;; double quotes
  (is string= "foo\\ " (first (tuatara.defaults::gitignore-rule "foo\\ ")))
  (is string= "foo" (first (tuatara.defaults::gitignore-rule "foo  ")))
  (is string= "foo\\\\" (first (tuatara.defaults::gitignore-rule "foo\\\\ ")))
  (true (tuatara.defaults::glob-match (first (tuatara.defaults::gitignore-rule "foo\\ ")) "foo "))
  (flet ((value (text)
           (tuatara.defaults::git-config-value (sb-ext:string-to-octets text :external-format :utf-8)
                                               "core" "excludesfile")))
    (is string= "x" (value (format nil "[core]~%  excludesfile = x ; mine~%")))
    (is string= "x" (value (format nil "[core] # the core~%  excludesfile = x# mine~%")))
    (is string= "a;b" (value (format nil "[core]~%  excludesfile = \"a;b\"~%")))))

(define-test (files-and-lists gitignore-stars-as-git-reads-them)
  ;; ** is any directories only as a part of its own; within a name it is one *
  (flet ((ignored (pattern path)
           (let* ((base "/r/")
                  (rules (list (cons (tuatara.defaults::gitignore-rule pattern) base))))
             (tuatara.defaults::gitignored-p rules (tuatara.io:native-file-name path) (concatenate 'string base path)
                                             nil))))
    (false (ignored "a**b" "a/x/y/b"))
    (true (ignored "a**b" "axyb"))
    (false (ignored "a/**b" "a/x/y/b"))
    (true (ignored "a/**b" "a/xyb"))
    (true (ignored "a/**/b" "a/x/y/b"))
    (true (ignored "**/b" "x/y/b"))
    (true (ignored "a/**" "a/x/y")))
  (is string= "a\\**b" (tuatara.defaults::gitignore-stars "a\\**b")))

(define-test (files-and-lists file-address-at-point-read-as-one)
  ;; a file:// address at point has its %XX read and names no other computer's file as this one's; a file: link
  ;; loses only its file:
  (dolist (case '(("see file:///tmp/a%20b.txt here" "/tmp/a b.txt") ("see file://server/share/x here" nil)
                  ("see file://localhost/tmp/x here" "/tmp/x") ("see file:notes/a.org here" "notes/a.org")))
    (destructuring-bind (text expected) case
      (let ((b (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*address*") :text text)))
        (unwind-protect (is equal expected (tuatara.defaults::path-around b 8) "~a" text)
          (tuatara.buffer:kill-buffer b))))))

(define-test (files-and-lists branch-point-makes-nothing)
  ;; a delete in a question for a path looks at the entries' strings as they are, a directory's with its /,
  ;; nothing made for each entry
  (let ((candidates (mapcar #'tuatara.command:make-candidate '("report.txt" "reports/" "rest/" "report/"))))
    (with-functions-replaced ((tuatara.defaults::path-question-entries (lambda (question text)
                                                                          (declare (ignore question text))
                                                                          candidates)))
      (let ((tuatara.defaults::*asking-for-path* t))
        (flet ((branch (name) (tuatara.defaults::branch-point name (tuatara.defaults::path-question-names "/x/")
                                                                :key #'tuatara.command:candidate-string)))
          (is = 2 (branch "report"))
          (is = 0 (branch "x"))
          (true (tuatara.defaults::path-question-entry-p "report" "/x/"))
          (true (tuatara.defaults::path-question-entry-p "rest" "/x/"))
          (false (tuatara.defaults::path-question-entry-p "res" "/x/"))
          (is = 0 (loop repeat 3
                        minimize (let ((before (bytes-consed)))
                                   (dotimes (i 1000)
                                     (tuatara.defaults::branch-point "report" candidates
                                                                     :key #'tuatara.command:candidate-string))
                                   (- (bytes-consed) before)))))))))

(define-test (files-and-lists archive-paths-outermost)
  ;; of the paths packed, one within a directory also given goes with the directory, one given twice once, in
  ;; the order given; many paths are sorted out at once
  (is equal '("/d/b" "/d/a/" "/d/c")
      (tuatara.defaults::paths-outermost '("/d/b" "/d/a/" "/d/a/x" "/d/c" "/d/a/y/z" "/d/b/" "/d/a-b/../a")))
  (let ((many (loop for i below 50000 collect (format nil "/d/f~d" i)))
        (start (thread-cpu-time)))
    (is = 50000 (length (tuatara.defaults::paths-outermost many)))
    (true (< (- (thread-cpu-time) start) internal-time-units-per-second))))

(define-test (files-and-lists files-of-every-text-kind-read)
  ;; a search through files reads every kind of text: a script, a web page, XML, and notes beginning with the
  ;; letters a binary kind's mark is made of; a file of such a kind, with a null among its octets, is left out
  (with-test-directory (dir)
    (flet ((file (name text) (namestring (put-file (merge-pathnames name dir) text)))
           (read-p (path) (and (tuatara.defaults::read-text-file path) t)))
      (dolist (case '(("a.sh" "#!/bin/sh~%echo needle~%") ("b.html" "<html><body>needle</body></html>~%")
                      ("c.xml" "<?xml version=\"1.0\"?><a>needle</a>~%") ("d.txt" "true story with a needle~%")
                      ("e.md" "# FASL files and a needle~%") ("f.txt" "MZ is the needle's maker~%")
                      ("g.txt" "ID3 tags hold a needle~%") ("h.txt" "OTTO found the needle~%")
                      ("i.csv" "0707011234;Anna;needle~%") ("j.txt" "070701 and 070702, needles~%")
                      ("k.txt" "MMORPG needle~%") ("l.txt" "IIRO needle~%") ("m.txt" "IIRS needle~%")
                      ("n.txt" "FUJIFILMCCD-RAW files and a needle~%") ("o.txt" "the ftyp box, a needle~%")
                      ("p.txt" "GIF89a or GIF87a, a needle~%") ("q.txt" "RIFF to WEBP, a needle~%")
                      ("r.txt" "RIFF to WAVE, a needle~%") ("s.txt" "RIFF to AVI needles~%")
                      ("t.txt" "FORM to AIFF, a needle~%") ("u.txt" "ustar needle~%" 257)
                      ("v.txt" "CD001 needle~%" 32769)))
        (destructuring-bind (name text &optional (at 0)) case
          (let ((text (concatenate 'string (make-string at :initial-element #\a) (format nil text))))
            (true (read-p (file name text)) "~a read" name)
            (true (tuatara.io:text-kind-p (nth-value 1 (tuatara.io:octets-kind (tuatara.text:string-octets text))))
                  "~a is text" name)
            ;; the same letters with a null among them are still the binary kind's mark, where they were one
            (false (read-p (file name (format nil "~a~c" text (code-char 0)))) "~a with a null left out" name))))
      (dolist (text (list (format nil "true~c~cbinary" (code-char 0) (code-char 1))
                          (format nil "MZ~c~cneedle" (code-char 0) (code-char 0))))
        (false (read-p (file "binary.bin" text)) "~s left out" text))
      (is eq nil (nth-value 1 (tuatara.io:octets-kind (tuatara.text:string-octets "true story, told in full"))))
      (is eq :font (nth-value 1 (tuatara.io:octets-kind (tuatara.text:string-octets
                                                          (format nil "true~c~c" (code-char 0) (code-char 9)))))))))
