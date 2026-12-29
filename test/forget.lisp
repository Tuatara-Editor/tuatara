;;;; test/forget.lisp --- The forget- commands: what each empties, what stays, and what is asked first.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test forget
  :description "The forget- commands empty what they name and nothing else, after one question showing it with its
size; what is in use, what you made and what keeps a file from being trusted stay; packages forget their journals
and directories of the cache the same way.")

(defvar *forget-asked* '()
  "The questions the forget- commands asked in WITH-FORGET-ANSWER, the latest first, each (PROMPT DETAILS).")

(defmacro with-forget-answer ((answer) &body body)
  "Run BODY with a state and a cache directory of its own, every typed question
answered ANSWER and kept in *FORGET-ASKED*."
  (let ((cache (gensym)))
    `(with-fresh-state
       (with-test-directory (,cache)
         (let ((tuatara-user:*cache-directory* (namestring ,cache))
               (tuatara-user:*modal-editing* nil)
               ;; the files the lists name are made up: not tidied away before the command is run
               (tuatara-user:*recent-files-auto-cleanup* nil)
               (*forget-asked* '()))
           (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'answered
                               (lambda (function prompt &key details fresh)
                                 (declare (ignore function))
                                 (true fresh "keys typed before do not answer")
                                 ;; the lines as one text, a warning's words without its face
                                 (push (list prompt (format nil "~{~a~^~%~}"
                                                            (mapcar (lambda (line) (if (consp line) (first line) line))
                                                                    details)))
                                       *forget-asked*)
                                 ,answer))
           (unwind-protect (progn ,@body)
             (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'answered)))))))

(defun forget-with (command said)
  "Run COMMAND, a name, in a session until it has said SAID, once more than was said before."
  (flet ((times-said ()
           (cl-ppcre:count-matches (cl-ppcre:quote-meta-chars said)
                                   (tuatara.buffer:buffer-string (tuatara.command::messages-buffer)))))
    (let ((before (times-said)))
      (auto-save-session (list (format nil "M-x ~a RET" (typed-keys command))
                               (list :until (lambda () (> (times-said) before)) 20))
                         :width 160))))

(defun entries-of (list)
  "The entries of LIST, a list kept between sessions, as another session reads them from its file."
  (tuatara.defaults::finish-state-writes)
  (tuatara.defaults::state-list-entries (another-session list)))

(defun forget-test-lists ()
  "The lists kept between sessions with sample entries for each (*KEPT-FILE-ENTRIES*), but the cache's, whose
entries go by themselves when their directories are not there."
  (remove 'tuatara.defaults::*cache-entries* *kept-file-entries* :key #'first))

(defun fill-kept-lists ()
  "Put entries in each list kept between sessions, those a forget- command empties and those none does."
  (loop for (list . entries) in (forget-test-lists)
        do (tuatara.defaults::state-list-put (symbol-value list) entries))
  (tuatara.defaults::finish-state-writes))

(defparameter *never-forgotten*
  '(tuatara.defaults::*from-outside* tuatara.defaults::*look-only* tuatara.defaults::*left-temporaries*
    tuatara.defaults::*saved-patterns* tuatara.defaults::*scratch-texts* tuatara.packages::*fetched-packages*
    tuatara.packages::*removed-packages* tuatara.defaults::*user-grammar-sums*)
  "The lists kept between sessions no forget- command empties.")

(define-test (forget each-command-empties-its-own)
  ;; each command empties the lists it names, on disk too, and leaves every other as it was
  (loop for (command said . lists)
          in '(("forget-core-recent" "Forgot the recent files" tuatara.defaults::*recent-files*)
               ("forget-core-bookmarks" "Forgot the bookmarks" tuatara.defaults::*bookmarks*)
               ("forget-core-state" "Forgot the places and the session" tuatara.defaults::*saved-places*
                tuatara.defaults::*pdf-places* tuatara.defaults::*chosen-paths*)
               ("forget-core-trust" "Forgot the answers of trust" tuatara.defaults::*trusted*
                tuatara.packages::*package-trust* tuatara.defaults::*trusted-servers*
                tuatara.defaults::*grammar-answers*))
        do (with-forget-answer (t)
             (fill-kept-lists)
             (let ((before (loop for (list) in (forget-test-lists)
                                 collect (cons list (entries-of (symbol-value list))))))
               (forget-with command said)
               (is = 1 (length *forget-asked*) "~a asks once" command)
               (loop for (list . entries) in before
                     do (true entries "~a was filled" list)
                        (if (member list lists)
                            (is equal '() (entries-of (symbol-value list)) "~a empties ~a" command list)
                            (is equal entries (entries-of (symbol-value list)) "~a leaves ~a" command list)))))))

(define-test (forget all-takes-everything-but-what-stays)
  (with-forget-answer (t)
    (fill-kept-lists)
    (let ((session (tuatara.defaults::session-path)))
      (put-file session "kept")
      (forget-with "forget-core-all" "Forgot everything core keeps")
      (is = 1 (length *forget-asked*) "one question for it all")
      (dolist (section '("Bookmarks" "Places and the session" "Answers of trust" "Recent files"))
        (true (search section (second (first *forget-asked*))) "~a is in the details" section))
      (false (probe-file session))
      (loop for (list) in (forget-test-lists)
            do (is eq (and (member list *never-forgotten*) t) (and (entries-of (symbol-value list)) t) "~a" list)))))

(define-test (forget a-no-deletes-nothing)
  (with-forget-answer (nil)
    (fill-kept-lists)
    (forget-with "forget-core-all" "Kept")
    (loop for (list) in (forget-test-lists)
          do (true (entries-of (symbol-value list)) "~a" list))))

(define-test (forget looked-at-only-stays-untrusted)
  ;; a project outside the untrusted directories answered look only is not trusted after its answers are forgotten
  (with-forget-answer (t)
    (with-test-directory (project)
      (let* ((tuatara-user:*untrusted-directories* '())
             (real (tuatara.defaults::real-directory (namestring project))))
        (tuatara.defaults::state-list-put tuatara.defaults::*look-only* (list real))
        (tuatara.defaults::state-list-put tuatara.defaults::*trusted* (list "/projects/one/"))
        (false (tuatara.defaults::project-trusted-p real))
        (forget-with "forget-core-trust" "Forgot the answers of trust")
        (false (tuatara.defaults::project-trusted-p real))))))

(define-test (forget lines-of-a-later-release-go-too)
  ;; a line this release cannot read is still something kept: cleared with the rest, and by changes waiting together
  (with-forget-answer (t)
    (let* ((list tuatara.defaults::*recent-files*) (file (tuatara.defaults::state-list-path list)))
      (put-file file (format nil "# tuatara recent-files 1~%@ later /secret/case.txt~%"))
      (forget-with "forget-core-recent" "Forgot the recent files")
      (tuatara.defaults::finish-state-writes)
      (false (search "secret" (alexandria:read-file-into-string file))))))

(define-test (forget clear-among-other-changes)
  ;; changes made fewer do what they do in turn: nothing from before a clear comes back, what is put after it stays
  (let* ((list tuatara.defaults::*recent-files*)
         (changes (list (list :put '(("/new" . nil)) 25) (list :clear) (list :drop '("/a"))
                        (list :put '(("/old" . nil)) 25)))
         (filed (mapcar (lambda (change) (cons "f" change)) changes))
         (fewer (tuatara.defaults::compact-state-changes list filed)))
    (dolist (these (list filed fewer))
      (multiple-value-bind (entries unread)
          (tuatara.defaults::apply-state-changes list '(("/a" . nil) ("/b" . t)) (reverse (mapcar #'cdr these))
                                                 '("@ x"))
        (is equal '(("/new" . nil)) entries)
        (is equal '() unread)))))

(define-test (forget auto-saves-open-here-stay)
  ;; the copy of a buffer's changes not saved stays; one of no buffer goes, its file untouched
  (with-forget-answer (t)
    (with-test-directory (dir)
      (let* ((open (namestring (put-file (merge-pathnames "open.txt" dir) "open")))
             (closed (namestring (put-file (merge-pathnames "closed.txt" dir) "closed")))
             (buffer (tuatara.io:visit-file open)))
        (unwind-protect
             (progn
               (tuatara.io:ensure-private-directory (tuatara.defaults::auto-save-directory))
               (dolist (file (list open closed))
                 (put-file (tuatara.defaults::auto-save-path file) "changes"))
               (tuatara.buffer:buffer-insert buffer 0 "x")
               (true (find-if #'tuatara.defaults::kept-thing-stays (tuatara.defaults::kept-auto-saves)))
               (forget-with "forget-core-autosave" "Forgot the auto-saved changes")
               (true (probe-file (tuatara.defaults::auto-save-path open)) "changes open here stay")
               (false (probe-file (tuatara.defaults::auto-save-path closed)))
               (is equal "closed" (alexandria:read-file-into-string closed)))
          (tuatara.buffer:buffer-mark-saved buffer)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (forget losses-are-warnings)
  ;; that the copies may be all there is, and that it is for good, are warnings, always in view; a list is no such copy
  (flet ((warnings (section)
           (let ((thing (tuatara.defaults::make-kept-thing section "kea.txt" 10)))
             (loop for line in (tuatara.defaults::kept-things-details (list thing))
                   when (and (consp line) (eq (rest line) :warning)) collect (first line)))))
    (is = 2 (length (warnings :auto-saves)))
    (true (search "changes not saved" (first (warnings :auto-saves))))
    (is equal '("This cannot be undone.") (warnings "the lists"))))

(define-test (forget auto-save-changed-again-stays)
  ;; a buffer undone to its saved text as the copies are looked at, its change made again before the yes: its copy
  ;; stays; once a copy is deleted, the change it held counts as not copied
  (with-forget-answer (t)
    (with-test-directory (dir)
      (with-changed-buffer (b dir)
        (is = 1 (tuatara.defaults::auto-save-every-change))
        (let ((copy (tuatara.defaults::auto-save-path (tuatara.io:native (tuatara.buffer:buffer-file b))))
              (thing (with-functions-replaced ((tuatara.buffer:buffer-modified-p (constantly nil)))
                       (first (tuatara.defaults::kept-auto-saves)))))
          (false (tuatara.defaults::kept-thing-stays thing))
          (false (funcall (tuatara.defaults::kept-thing-forget thing)))
          (true (probe-file copy))
          (tuatara.defaults::delete-auto-save-files copy)
          (tuatara.defaults::forget-copy-written copy)
          (is = 1 (tuatara.defaults::auto-save-every-change))
          (true (probe-file copy)))))))

(define-test (forget auto-save-written-since-stays)
  ;; a copy another session wrote again after it was looked at is not deleted
  (with-forget-answer (t)
    (let ((copy (tuatara.defaults::auto-save-path "/elsewhere/a.txt")))
      (tuatara.io:ensure-private-directory (tuatara.defaults::auto-save-directory))
      (put-file copy "first")
      (let ((thing (first (tuatara.defaults::kept-auto-saves))))
        (sb-posix:utimes copy 1000 1000)
        (false (funcall (tuatara.defaults::kept-thing-forget thing)))
        (true (probe-file copy))))))

(define-test (forget cache-in-use-stays)
  (with-cache-kind ("test" "cache-test/")
    (with-forget-answer (t)
      (let ((free (tuatara.defaults::make-cache-entry "test" "free" "A free entry"))
            (pinned (tuatara.defaults::make-cache-entry "test" "pinned" "A pinned entry"))
            (busy (tuatara.defaults::make-cache-entry "test" "busy" "A busy entry" :user :someone)))
        (tuatara.defaults::pin-cache-directory pinned t)
        (unwind-protect
             (progn
               (forget-with "forget-core-cache" "Forgot the cache")
               (true (search "1 in use stays." (second (first *forget-asked*))))
               (true (search "1 you pinned goes too." (second (first *forget-asked*))))
               (false (tuatara.io:path-kind free :follow nil))
               (false (tuatara.io:path-kind pinned :follow nil))
               (is eq :directory (tuatara.io:path-kind busy :follow nil)))
          (tuatara.defaults::stop-using-cache-directory busy :someone))))))

(define-test (forget a-running-appimage-stays)
  ;; the directory an AppImage runs from is in use while it runs, and free after
  (with-forget-answer (t)
    (with-test-directory (dir)
      (let* ((program (slow-unpacker dir "held-unpacker" 0))
             (root (tuatara.defaults::appimage-directory program))
             (during nil))
        (sb-int:encapsulate 'tuatara.defaults::appimage-p 'yes (constantly t))
        (unwind-protect
             (tuatara.defaults::call-with-program-shut-in
              program (list nil)
              (lambda (run shown)
                (declare (ignore shown))
                (setf during (list (tuatara.defaults::cache-directory-in-use-p root)
                                   (tuatara.defaults::clear-cache-path root)
                                   (and (probe-file run) t)))))
          (sb-int:unencapsulate 'tuatara.defaults::appimage-p 'yes))
        (is equal '(t nil t) during "in use, not cleared, still there")
        (false (tuatara.defaults::cache-directory-in-use-p root))
        (true (tuatara.defaults::clear-cache-path root))))))

(define-test (forget what-a-package-keeps)
  ;; a package names its journals and its directories of the cache; both go, the journals of a thing in order, and
  ;; nothing else of the cache
  (with-forget-answer (t)
    (let* ((state (tuatara.defaults::private-state-directory "kea/"))
           (old (concatenate 'string state "one")) (new (concatenate 'string state "one.2"))
           (mine (tuatara.defaults::private-cache-directory "kea-pages/"))
           (other (tuatara.defaults::private-cache-directory "weka-pages/"))
           (order '()))
      (dolist (path (list old new (concatenate 'string mine "page") (concatenate 'string other "page")))
        (put-file path "x"))
      (auto-save-session
       (list (list :until
                   (lambda ()
                     (tuatara:forget-kept-files "what kea keeps"
                                                :journals (lambda () (list (list "one" old new)))
                                                :cache '("kea-pages/")
                                                :before (lambda (paths) (push paths order))
                                                :after (lambda () (push :after order)))
                     t))
             (list :until (lambda () (member :after order)) 20)))
      (is equal (list :after (list old new)) order)
      (false (probe-file old))
      (false (probe-file new))
      (false (probe-file (concatenate 'string mine "page")))
      (true (probe-file (concatenate 'string other "page"))))))

(define-test (forget a-chosen-cache-directory-keeps-your-files)
  ;; in a directory *CACHE-DIRECTORY* names, a directory of yours stays and is named, one called as Tuatara's too
  (with-forget-answer (t)
    (let* ((root (tuatara.defaults::cache-root))
           (photo (concatenate 'string root "photos/kea.jpg"))
           (repository (concatenate 'string root "git/notes.txt"))
           (made (concatenate 'string (tuatara.defaults::private-cache-directory "latex/") "page.tex")))
      ;; git/ and export/ as private as Tuatara makes its own, and used by it since
      (dolist (path (list photo repository made))
        (tuatara.io:ensure-private-directory (tuatara.io:parent-path path))
        (put-file path "x"))
      (tuatara.defaults::private-cache-directory "git/")
      (forget-with "forget-core-cache" "Forgot the cache")
      (let ((details (second (first *forget-asked*))))
        (true (search "may not have made it" details) "~a" details)
        (true (search "photos/" details))
        (true (search "git/" details)))
      (true (probe-file photo))
      (true (probe-file repository))
      (false (probe-file made)))))

(define-test (forget a-directory-of-yours-under-a-name-of-tuataras-stays)
  ;; the one Tuatara made deleted by hand, and one of yours put there under its name
  (with-forget-answer (t)
    (let ((made (tuatara.defaults::private-cache-directory "latex/")))
      (is equal '("latex/") (tuatara.defaults::cache-tops-made))
      (tuatara.io:rename-path (string-right-trim "/" made)
                              (concatenate 'string (tuatara.defaults::cache-root) "elsewhere"))
      (tuatara.io:make-directory made #o700)
      (is equal '() (tuatara.defaults::cache-tops-made)))))

(define-test (forget an-inode-given-again-is-not-taken-for-tuataras)
  ;; one of yours that got the inode the noted one had: born later, it is not Tuatara's
  (with-forget-answer (t)
    (let* ((made (string-right-trim "/" (tuatara.defaults::private-cache-directory "latex/")))
           (note (concatenate 'string (tuatara.defaults::cache-root) "made-directories"))
           (born (second (uiop:split-string (alexandria:read-file-into-string note)))))
      (tuatara.io:rename-path made (concatenate 'string (tuatara.defaults::cache-root) "elsewhere"))
      (tuatara.io:make-directory made #o700)
      (delete-file note)
      (put-file note (format nil "~d ~a latex/~%" (tuatara.io:stamp-ino (tuatara.io:path-stamp made)) born))
      (is equal '() (tuatara.defaults::cache-tops-made)))))

(define-test (forget a-package-leaves-your-directory-of-its-name)
  ;; a directory a package names, but which Tuatara did not make, stays and is named beside the question
  (with-forget-answer (t)
    (let ((letter (concatenate 'string (tuatara.defaults::cache-root) "kea-pages/letter.txt"))
          (page (concatenate 'string (tuatara.defaults::private-cache-directory "weka-pages/") "page"))
          (done nil))
      (tuatara.io:ensure-private-directory (tuatara.io:parent-path letter))
      (put-file letter "x")
      (put-file page "x")
      (auto-save-session
       (list (list :until (lambda ()
                            (tuatara:forget-kept-files "what kea keeps" :cache '("kea-pages/" "weka-pages/")
                                                                        :after (lambda () (setf done t)))
                            t))
             (list :until (lambda () done) 20)))
      (true (probe-file letter))
      (false (probe-file page))
      (true (search "kea-pages/" (second (first *forget-asked*))) "~a" *forget-asked*))))

(define-test (forget a-directory-changed-since-the-look-stays)
  ;; Tuatara's directory moved away while the question was asked, and one of yours put in its place
  (with-forget-answer (t)
    (let* ((made (tuatara.defaults::private-cache-directory "latex/"))
           (page (concatenate 'string made "page.tex")))
      (put-file page "x")
      (let ((thing (first (tuatara.defaults::kept-cache))))
        (tuatara.io:rename-path (string-right-trim "/" made)
                                (concatenate 'string (tuatara.defaults::cache-root) "elsewhere"))
        (tuatara.io:make-directory made #o700)
        (put-file page "yours")
        (false (funcall (tuatara.defaults::kept-thing-forget thing)))
        (is equal "yours" (alexandria:read-file-into-string page))))))

(define-test (forget a-directory-that-cannot-be-told-stays)
  ;; in a cache directory of your choosing, what a directory not told from another one holds stays
  (with-forget-answer (t)
    (let ((page (concatenate 'string (tuatara.defaults::private-cache-directory "latex/") "page.tex")))
      (put-file page "x")
      (let ((known-p (tuatara.defaults::known-cache-tops)))
        (with-functions-replaced ((tuatara.defaults::directory-identity (constantly nil))
                                  (tuatara.defaults::known-cache-tops (constantly known-p)))
          (let ((thing (first (tuatara.defaults::kept-cache))))
            (false (funcall (tuatara.defaults::kept-thing-forget thing))))))
      (true (probe-file page)))))

(define-test (forget moved-aside-noted-under-its-own-name)
  ;; a directory moved aside to be deleted is noted by its place, ending in one /
  (with-cache-kind ("test" "cache-test/")
    (let ((directory (tuatara.defaults::make-cache-entry "test" "aside" "Aside")) (noted '()))
      (sb-int:encapsulate 'tuatara.defaults::note-made-directory 'noting
                          (lambda (function base path name)
                            (push name noted)
                            (funcall function base path name)))
      (unwind-protect
           (with-functions-replaced ((tuatara.defaults::cache-top-known-made-p (constantly nil)))
             (true (tuatara.defaults::clear-cache-path directory)))
        (sb-int:unencapsulate 'tuatara.defaults::note-made-directory 'noting))
      (is = 1 (length noted))
      (true (cl-ppcre:scan "^cache-test/[^/]+/$" (first noted)) "~s" noted))))

(define-test (forget old-files-of-yours-are-not-swept)
  ;; what is old goes from a directory Tuatara made in a cache directory of your choosing, and from no other
  (with-forget-answer (t)
    (let ((yours (concatenate 'string (tuatara.defaults::cache-root) "opened/letter.txt"))
          (copy (concatenate 'string (tuatara.defaults::private-cache-directory "latex/") "old.tex")))
      (tuatara.io:ensure-private-directory (tuatara.io:parent-path yours))
      (dolist (path (list yours copy))
        (put-file path "x")
        (sb-posix:utimes path 1000 1000)
        (tuatara.defaults::forget-old-copies (tuatara.io:parent-path path)))
      (true (probe-file yours))
      (false (probe-file copy)))))

(define-test (forget directories-of-another-cache-are-not-swept)
  ;; once *cache-directory* is changed, a directory swept in the one before is left alone, yours among them
  (with-forget-answer (t)
    (let* ((opened (concatenate 'string (tuatara.defaults::cache-root) "opened/"))
           (yours (concatenate 'string opened "letter.txt")))
      (tuatara.io:ensure-private-directory opened)
      (put-file yours "x")
      (sb-posix:utimes yours 1000 1000)
      (unwind-protect
           (progn
             (tuatara.defaults::sweep-old-copies opened)
             (true (wait-until (lambda () (integerp (gethash opened tuatara.defaults::*old-copies-swept*))) 10))
             (tuatara.defaults::clear-old-cache)
             (true (probe-file yours))
             (with-test-directory (other)
               (dolist (chosen (list (namestring other) nil))
                 (let ((tuatara-user:*cache-directory* chosen))
                   (tuatara.defaults::clear-old-cache)
                   (true (probe-file yours) "with ~a" chosen)))))
        (remhash opened tuatara.defaults::*old-copies-swept*)
        (remhash opened tuatara.defaults::*old-copies-roots*)))))

(define-test (forget directories-left-behind-are-tuataras)
  ;; of the directories sessions left, one with no lock goes only where Tuatara made the directory they are in
  (with-forget-answer (t)
    (let ((yours (concatenate 'string (tuatara.defaults::cache-root) "git-shadow/my-work/"))
          (left (concatenate 'string (tuatara.defaults::private-cache-directory "bare-state/") "left/")))
      (dolist (directory (list yours left))
        (tuatara.io:ensure-private-directory directory)
        (sb-posix:utimes (string-right-trim "/" directory) 1000 1000))
      (tuatara.defaults::forget-abandoned-directories "git-shadow/")
      (tuatara.defaults::forget-abandoned-directories "bare-state/")
      (is eq :directory (tuatara.io:path-kind yours))
      (false (tuatara.io:path-kind left)))))

(define-test (forget unpacking-deletes-older-versions-alone)
  ;; an AppImage unpacked again takes the versions before it away, and nothing else that lies beside them
  (with-forget-answer (t)
    (with-test-directory (dir)
      (let* ((program (slow-unpacker dir "beside-unpacker" 0))
             (root (tuatara.defaults::appimage-directory program))
             (older (concatenate 'string root "12-34/")) (half-gone (concatenate 'string root ".gone-1a2b/"))
             (yours (concatenate 'string root "notes/")))
        (dolist (directory (list (concatenate 'string older "squashfs-root/") half-gone yours))
          (tuatara.io:ensure-private-directory directory))
        (tuatara.defaults::unpacked-appimage program (list nil))
        (false (tuatara.io:path-kind older))
        (false (tuatara.io:path-kind half-gone) "what a deleting cut short left")
        (is eq :directory (tuatara.io:path-kind yours))))))

(define-test (forget unpacking-leaves-names-like-a-version)
  ;; a directory or a file of yours whose name looks like a version is not taken for one
  (with-forget-answer (t)
    (with-test-directory (dir)
      (let* ((program (slow-unpacker dir "alike-unpacker" 0))
             (root (tuatara.defaults::appimage-directory program))
             (month (concatenate 'string root "2024-12/")) (number (concatenate 'string root "555-1234")))
        (tuatara.io:ensure-private-directory month)
        (put-file number "x")
        (tuatara.defaults::unpacked-appimage program (list nil))
        (is eq :directory (tuatara.io:path-kind month))
        (is eq :regular (tuatara.io:path-kind number))))))

(define-test (forget unpacking-in-a-directory-of-yours-deletes-nothing)
  ;; in an appimages/ Tuatara did not make, even what looks unpacked stays
  (with-forget-answer (t)
    (with-test-directory (dir)
      (let* ((program (slow-unpacker dir "yours-unpacker" 0))
             (older (concatenate 'string (tuatara.defaults::cache-root) "appimages/yours-unpacker/12-34/")))
        (tuatara.io:ensure-private-directory (concatenate 'string older "squashfs-root/"))
        (tuatara.defaults::unpacked-appimage program (list nil))
        (is eq :directory (tuatara.io:path-kind older))))))

(define-test (forget an-older-version-stays-while-it-runs)
  ;; an AppImage changed while its version before runs: that one goes with the first unpacking after it ended
  (with-forget-answer (t)
    (with-test-directory (dir)
      (let ((program (slow-unpacker dir "updated-unpacker" 0)) (first-run nil))
        (flet ((run (function)
                 (tuatara.defaults::call-with-program-shut-in
                  program (list nil) (lambda (run shown) (declare (ignore shown)) (funcall function run))))
               (update (seconds) (sb-posix:utimes program seconds seconds)))
          (sb-int:encapsulate 'tuatara.defaults::appimage-p 'yes (constantly t))
          (unwind-protect
               (progn
                 (run (lambda (path)
                        (setf first-run path)
                        (update 1000)
                        (run (lambda (path)
                               (true (probe-file path))
                               (true (probe-file first-run) "still there while it runs")))))
                 (update 2000)
                 (run (lambda (path) (true (probe-file path))))
                 (false (probe-file first-run) "gone once it ended"))
            (sb-int:unencapsulate 'tuatara.defaults::appimage-p 'yes)))))))

(define-test (forget a-cache-no-longer-chosen-is-not-elsewhere)
  ;; asked about a directory of the cache directory before, not said to be outside the cache: nothing goes
  (with-forget-answer (t)
    (let ((yours (concatenate 'string (tuatara.defaults::cache-root) "opened/letter.txt")))
      (tuatara.io:ensure-private-directory (tuatara.io:parent-path yours))
      (put-file yours "x")
      (sb-posix:utimes yours 1000 1000)
      (with-test-directory (other)
        (let ((tuatara-user:*cache-directory* (namestring other)))
          (tuatara.defaults::forget-old-copies (tuatara.io:parent-path yours))
          (tuatara.defaults::sweep-old-copies (tuatara.io:parent-path yours))
          (true (wait-until (lambda ()
                              (integerp (gethash (tuatara.io:parent-path yours)
                                                 tuatara.defaults::*old-copies-swept*)))
                            10))
          (tuatara.defaults::clear-old-cache)))
      (true (probe-file yours)))))

(define-test (forget a-program-rewritten-as-it-starts)
  ;; an AppImage that is none when looked at a second time still runs from the cache, its own directory left alone
  (with-forget-answer (t)
    (with-test-directory (dir)
      (let ((program (slow-unpacker dir "rewritten-unpacker" 0)) (asked 0) (ran nil))
        (sb-posix:chmod (namestring dir) #o755)
        (sb-int:encapsulate 'tuatara.defaults::appimage-p 'once
                            (lambda (function path) (declare (ignore function path)) (= 1 (incf asked))))
        (unwind-protect
             (tuatara.defaults::call-with-program-shut-in
              program (list nil) (lambda (run shown) (declare (ignore shown)) (setf ran run)))
          (sb-int:unencapsulate 'tuatara.defaults::appimage-p 'once))
        (true (and ran (search "/squashfs-root/AppRun" ran)))
        (is = #o755 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (namestring dir)))))
        (false (probe-file (merge-pathnames "in-use.lock" dir)))))))

(define-test (forget held-though-cleared-as-it-is-held)
  ;; a directory another session moves away between its making and its lock is made and held again
  (with-forget-answer (t)
    (let ((directory (concatenate 'string (tuatara.defaults::private-cache-directory "latex/") "note-2/"))
          (cleared nil))
      (sb-int:encapsulate 'tuatara.io:open-lock-file 'cleared
                          (lambda (function path &rest arguments)
                            (unless (shiftf cleared t) (tuatara.io:delete-tree directory))
                            (apply function path arguments)))
      (let ((fd (unwind-protect (tuatara.defaults::hold-cache-directory directory)
                  (sb-int:unencapsulate 'tuatara.io:open-lock-file 'cleared))))
        (true cleared)
        (true (tuatara.defaults::cache-directory-in-use-p directory))
        (sb-posix:close fd)))))

(define-test (forget made-again-as-it-is-cleared-stays)
  ;; a lock had on a directory another session cleared meanwhile clears nothing made again under its name
  (with-forget-answer (t)
    (let ((directory (concatenate 'string (tuatara.defaults::private-cache-directory "latex/") "note-3/")))
      (flet ((clear-while (meanwhile)
               (let ((done nil))
                 (sb-int:encapsulate 'tuatara.runtime:lock-fd 'meanwhile
                                     (lambda (function fd &rest arguments)
                                       (unless (shiftf done t) (funcall meanwhile))
                                       (apply function fd arguments)))
                 (unwind-protect (multiple-value-list (tuatara.defaults::clear-cache-path directory))
                   (sb-int:unencapsulate 'tuatara.runtime:lock-fd 'meanwhile)))))
        (let ((fd nil))
          (tuatara.io:ensure-private-directory directory)
          (is equal '(nil "it is in use")
              (clear-while (lambda ()
                             (tuatara.io:delete-tree directory)
                             (setf fd (tuatara.defaults::hold-cache-directory directory)))))
          (true (tuatara.defaults::cache-directory-in-use-p directory))
          (sb-posix:close fd))
        ;; cleared and not made again: gone, as was asked, whether its lock file was opened before that or not
        (tuatara.io:delete-tree directory)
        (dolist (locked-before '(nil t))
          (tuatara.io:ensure-private-directory directory)
          (when locked-before (put-file (concatenate 'string directory "in-use.lock") ""))
          (is equal '(t) (clear-while (lambda () (tuatara.io:delete-tree directory))))
          (false (tuatara.io:path-kind directory)))))))

(define-test (forget held-though-made-again-as-it-is-held)
  ;; cleared before its lock is opened, and made again by another session before that is looked into
  (with-forget-answer (t)
    (let ((directory (concatenate 'string (tuatara.defaults::private-cache-directory "latex/") "note-4/"))
          (cleared nil))
      (sb-int:encapsulate 'tuatara.io:open-lock-file 'made-again
                          (lambda (function path &rest arguments)
                            (if (shiftf cleared t)
                                (apply function path arguments)
                                (progn (tuatara.io:delete-tree directory)
                                       (unwind-protect (apply function path arguments)
                                         (tuatara.io:ensure-private-directory directory))))))
      (let ((fd (unwind-protect (ignore-errors (tuatara.defaults::hold-cache-directory directory))
                  (sb-int:unencapsulate 'tuatara.io:open-lock-file 'made-again))))
        (true fd)
        (true (tuatara.defaults::cache-directory-in-use-p directory))
        (when fd (sb-posix:close fd))))))

(define-test (forget a-damaged-line-of-the-note-is-passed-over)
  ;; a name no file can have, in the note of what Tuatara made, hides none of the others
  (with-forget-answer (t)
    (tuatara.defaults::private-cache-directory "latex/")
    (tuatara.io:append-to-file (concatenate 'string (tuatara.defaults::cache-root) "made-directories")
                               (format nil "1 2 a~cb/~%" (code-char 0)))
    (tuatara.defaults::private-cache-directory "export/")
    (is equal '("latex/" "export/") (ignore-errors (tuatara.defaults::cache-tops-made)))))

(define-test (forget an-appimage-unpacked-anew-as-it-is-held)
  ;; its version deleted and unpacked again after it was held: held once more, not run on a lock no longer there
  (with-forget-answer (t)
    (with-test-directory (dir)
      (let ((program (slow-unpacker dir "anew-unpacker" 0)) (anew nil) (held nil))
        (sb-int:encapsulate 'tuatara.defaults::hold-cache-directory 'anew
                            (lambda (function directory &rest arguments)
                              (let ((fd (apply function directory arguments)))
                                (when (and (not anew) (tuatara.defaults::appimage-unpacked-p directory))
                                  (setf anew t)
                                  (tuatara.io:delete-tree directory)
                                  (tuatara.defaults::unpacked-appimage program (list nil)))
                                fd)))
        (unwind-protect
             (tuatara.defaults::call-with-appimage-held
              program (list nil)
              (lambda (unpacked)
                (setf held (tuatara.defaults::cache-directory-in-use-p
                            (tuatara.io:parent-path (string-right-trim "/" unpacked))))))
          (sb-int:unencapsulate 'tuatara.defaults::hold-cache-directory 'anew))
        (true anew)
        (true held)))))

(define-test (forget an-unreadable-note-stops-no-sweep)
  ;; when what Tuatara made cannot be read, nothing is known to be its own, and what has a lock to tell it goes
  (with-forget-answer (t)
    (multiple-value-bind (left fd) (tuatara.defaults::make-owned-directory "bare-state/")
      (let ((unknown (concatenate 'string (tuatara.io:parent-path (string-right-trim "/" left)) "unknown/"))
            (note (concatenate 'string (tuatara.defaults::cache-root) "made-directories")))
        ;; the sweep that making it began is over before there is anything old
        (true (wait-until (lambda ()
                            (integerp (gethash (tuatara.defaults::private-cache-directory "bare-state/")
                                               tuatara.defaults::*old-copies-swept*)))
                          10))
        (sb-posix:close fd)
        (remhash left tuatara.defaults::*private-directories-held*)
        (tuatara.io:ensure-private-directory unknown)
        (sb-posix:utimes (string-right-trim "/" unknown) 1000 1000)
        (true (probe-file note))
        (sb-posix:chmod note 0)
        (unwind-protect
             (progn
               (is equal '() (tuatara.defaults::cache-tops-made))
               (tuatara.defaults::forget-abandoned-directories "bare-state/")
               (tuatara.defaults::forget-old-copies (tuatara.defaults::private-cache-directory "bare-state/"))
               (false (tuatara.io:path-kind left))
               (is eq :directory (tuatara.io:path-kind unknown)))
          (sb-posix:chmod note #o600))))))

(define-test (forget work-held-stays)
  ;; a directory of the cache a program works in, that of a path deep in it, is in use until the work ends
  (with-forget-answer (t)
    (let* ((item (concatenate 'string (tuatara.defaults::private-cache-directory "latex/") "note-1/"))
           (during (tuatara.defaults::call-with-work-held
                    (list (concatenate 'string item "lualatex/note.tex") "/elsewhere/")
                    (lambda () (list (tuatara.defaults::clear-cache-path item) (tuatara.io:path-kind item))))))
      (is equal '(nil :directory) during)
      (true (tuatara.defaults::clear-cache-path item))
      (false (tuatara.io:path-kind item)))))

(define-test (forget another-state-directory-is-not-emptied)
  ;; the drive of the state directory came back, or the setting changed, after the look: what was not shown stays
  (with-fresh-state
    (with-test-directory (other)
      (let ((list tuatara.defaults::*bookmarks*))
        (fill-kept-lists)
        (let ((thing (first (tuatara.defaults::kept-lists :bookmarks)))
              (here (entries-of list)))
          (let ((tuatara-user:*state-directory* (namestring other)))
            (fill-kept-lists)
            (let ((there (entries-of list)))
              (false (funcall (tuatara.defaults::kept-thing-forget thing)))
              (true there)
              (is equal there (entries-of list))))
          (true here)
          (is equal here (entries-of list)))))))

(define-test (forget a-changed-grammar-is-still-refused)
  ;; the sum of a grammar you added stays, so that one changed since is not taken as new
  (with-forget-answer (t)
    (fill-kept-lists)
    (let ((sums (entries-of tuatara.defaults::*user-grammar-sums*)))
      (forget-with "forget-core-trust" "Forgot the answers of trust")
      (true sums)
      (is equal sums (entries-of tuatara.defaults::*user-grammar-sums*)))))

(define-test (forget trust-is-asked-about-again)
  ;; the answers held in memory go too, and those who keep one for a project are told
  (with-forget-answer (t)
    (let* ((told '())
           (tuatara.defaults::*trust-changed-functions* (list (lambda (root) (push root told)))))
      (tuatara.defaults::state-list-put tuatara.defaults::*trusted* '("/projects/one/"))
      (tuatara.defaults::state-list-put tuatara.defaults::*grammar-answers* '(("rust" . t)))
      (is eq :on (gethash "rust" (tuatara.defaults::grammar-answers :again t)))
      (forget-with "forget-core-trust" "Forgot the answers of trust")
      (is equal '("/projects/one/") told)
      (false (gethash "rust" (tuatara.defaults::grammar-answers))))))

(define-test (forget work-of-a-running-session-stays)
  ;; what a session still running made for its work stays, held by it or not, also one within another directory; what
  ;; one that has ended left goes
  (with-forget-answer (t)
    (flet ((made (name) (tuatara.defaults::new-private-directory
                         (tuatara.defaults::private-cache-directory name) :hold nil)))
      (let* ((loose (made "sandbox-copies/"))
             (nested (made "caldav/requests/"))
             (entry (assoc (tuatara.defaults::cache-root) tuatara.defaults::*session-notes* :test #'string=))
             (left (tuatara.io:path-join (tuatara.defaults::private-cache-directory "sandbox-copies/") "left/")))
        (tuatara.io:make-directory left #o700)
        (is equal (sort (list loose nested) #'string<) (sort (tuatara.defaults::running-private-directories) #'string<))
        ;; as another session sees it: nothing of it in this one's tables
        (let ((tuatara.defaults::*private-directories-held* (make-hash-table :test 'equal :synchronized t)))
          (forget-with "forget-core-cache" "Forgot the cache"))
        (true (search "2 in use stay." (second (first *forget-asked*))) "~a" (second (first *forget-asked*)))
        (true (tuatara.io:path-kind loose))
        (true (tuatara.io:path-kind nested))
        (false (tuatara.io:path-kind left))
        ;; its lock let go, as when it ends
        (let ((owner (tuatara.io:parent-path (cdr entry))))
          (delete-file (tuatara.io:path-join owner "owner.lock"))
          (is equal '() (tuatara.defaults::running-private-directories)))))))

(define-test (forget a-list-another-session-holds-is-not-called-forgotten)
  ;; said as it is: not forgotten while another session holds the list, and one that cannot be read is named
  (with-forget-answer (t)
    (fill-kept-lists)
    (let* ((path (tuatara.defaults::state-list-path tuatara.defaults::*recent-files*))
           (fd (tuatara.io:open-lock-file (concatenate 'string path ".lock"))))
      (unwind-protect
           (forget-with "forget-core-recent" "Not all of the recent files is forgotten: 1 of 1 could not be deleted")
        (sb-posix:close fd))
      ;; emptied once it can be
      (is equal '() (entries-of tuatara.defaults::*recent-files*)))))

(define-test (forget a-list-that-cannot-be-read-is-named)
  (with-forget-answer (t)
    (fill-kept-lists)
    (let ((path (tuatara.defaults::state-list-path tuatara.defaults::*recent-files*)))
      (delete-file path)
      (sb-posix:mkdir path #o700)
      (forget-with "forget-core-recent" "Nothing to forget of the recent files: Stays, as its file cannot be read")
      (is equal '() *forget-asked*))))

(define-test (forget auto-saves-warn-of-other-sessions)
  (with-forget-answer (nil)
    (tuatara.io:ensure-private-directory (tuatara.defaults::auto-save-directory))
    (put-file (tuatara.defaults::auto-save-path "/elsewhere/a.txt") "changes")
    (dolist (command '("forget-core-autosave" "forget-core-all"))
      (forget-with command "Kept")
      (true (search "another Tuatara now open" (second (first *forget-asked*))) "~a" command))))

(define-test (forget sessions-of-daemons-go-too)
  (with-forget-answer (t)
    (let ((session (concatenate 'string (tuatara.io:native (tuatara.defaults::session-path)) "-daemon-work")))
      (put-file session "kept")
      (forget-with "forget-core-state" "Forgot the places and the session")
      (false (probe-file session)))))

(define-test (forget session-kept-through-a-link-loses-the-link)
  ;; a session file that is a link, into a directory of your own: the link goes, the file it led to is kept, and
  ;; where it is is said
  (with-forget-answer (t)
    (with-test-directory (elsewhere)
      (let ((session (tuatara.io:native (tuatara.defaults::session-path)))
            (target (namestring (merge-pathnames "session" elsewhere))))
        (tuatara.io:ensure-private-directory (tuatara.io:parent-path session))
        (put-file target "tuatara session 1")
        (sb-posix:symlink target session)
        (forget-with "forget-core-state" "session was a link: the file it led to is kept, ")
        (is string= "tuatara session 1" (file-text target))
        (false (tuatara.io:path-kind session :follow nil))
        (false (tuatara.defaults::kept-sessions) "nothing left to forget")))))

(define-test (forget thing-with-no-journals-passed-over)
  ;; a package naming a thing with no journals has the rest forgotten, and nothing said to be left
  (with-forget-answer (t)
    (let ((free (concatenate 'string (tuatara.defaults::private-state-directory "kea/") "free")))
      (put-file free "x")
      ;; what an earlier test said would end the wait below before anything was forgotten
      (fresh-log "*Messages*")
      (auto-save-session
       (list (list :until (lambda ()
                            (tuatara:forget-kept-files "what kea keeps"
                                                       :journals (lambda () (list (list "none") (list "free" free))))
                            t))
             (list :until (lambda ()
                            (search "Forgot what kea keeps"
                                    (tuatara.buffer:buffer-string (tuatara.command::messages-buffer))))
                   20)))
      (false (probe-file free)))))

(define-test (forget directory-with-no-entry-goes-with-the-cache)
  ;; a directory of a kind of entry whose entry was lost is listed under the kind and goes with the rest; in a
  ;; directory of your choosing only when Tuatara made the kind's own
  (tuatara.defaults::define-cache-kind "kea" "kea-test/" "Kea's things")
  (unwind-protect
       (with-forget-answer (t)
         (let ((lost (tuatara.defaults::make-cache-entry "kea" "one" "One")))
           (tuatara.defaults::drop-cache-entry (tuatara.defaults::cache-place lost))
           (flet ((listed ()
                    (loop for (nil . items) in (tuatara.defaults::cache-listing)
                          append (mapcar (lambda (item) (getf item :path)) items))))
             (false (member lost (listed) :test #'string=) "too young to tell from one being made")
             (sb-posix:utimes (string-right-trim "/" lost) 1000 1000)
             (true (member lost (listed) :test #'string=)))
           (forget-with "forget-core-cache" "Forgot the cache")
           (false (probe-file lost)))
         (let ((yours (concatenate 'string (tuatara.defaults::cache-root) "kea-test/")))
           (tuatara.io:delete-tree yours)
           (tuatara.io:ensure-directories (concatenate 'string yours "mine/"))
           (put-file (concatenate 'string yours "mine/letter.txt") "x")
           (sb-posix:utimes (concatenate 'string yours "mine") 1000 1000)
           (let ((thing (find "kea-test/" (tuatara.defaults::kept-cache)
                              :key #'tuatara.defaults::kept-thing-name :test #'string=)))
             (is eq :unknown (and thing (tuatara.defaults::kept-thing-stays thing))))))
    (remhash "kea" tuatara.defaults::*cache-kinds*)))

(define-test (forget what-could-not-be-deleted-is-counted)
  ;; a journal another session holds is left, its later ones with it, and counted; a look that fails deletes nothing,
  ;; and neither does a BEFORE that says no
  (with-forget-answer (t)
    (let* ((state (tuatara.defaults::private-state-directory "kea/"))
           (held (concatenate 'string state "held")) (later (concatenate 'string state "held.2"))
           (free (concatenate 'string state "free")))
      (dolist (path (list held later free)) (put-file path "x"))
      (flet ((forget-said (said &rest arguments)
               (auto-save-session
                (list (list :until (lambda () (apply #'tuatara:forget-kept-files "what kea keeps" arguments) t))
                      (list :until (lambda ()
                                     (search said (tuatara.buffer:buffer-string (tuatara.command::messages-buffer))))
                            20)))))
        (forget-said "Could not look at what kea keeps" :journals (lambda () (error "no")))
        (is equal '() *forget-asked*)
        (forget-said "kea waits" :journals (lambda () (list (list "free" free)))
                                 :before (lambda (paths) (declare (ignore paths)) (tuatara:message "kea waits") nil))
        (true (probe-file free))
        (let ((fd (tuatara.io:open-lock-file (concatenate 'string held ".lock"))))
          (unwind-protect
               (forget-said "Not all of what kea keeps is forgotten: 1 of 2 could not be deleted"
                            :journals (lambda () (list (list "held" held later) (list "free" free))))
            (sb-posix:close fd)))
        (true (probe-file held))
        (true (probe-file later))
        (false (probe-file free))))))

;;; File systems that keep no locks, or lock as a network file system does, and what was never cleared

(define-test (forget nothing-cleared-where-no-locks-are-kept)
  ;; no one can tell there whether another session uses it, so it stays, and why is said
  (with-forget-answer (t)
    (let ((directory (concatenate 'string (tuatara.defaults::private-cache-directory "latex/") "note-5/")))
      (tuatara.io:ensure-private-directory directory)
      (is equal '(nil "its file system keeps no locks to tell whether it is in use")
          (call-with-locks-as (constantly :unlocked)
                              (lambda () (multiple-value-list (tuatara.defaults::clear-cache-path directory)))))
      (is eq :directory (tuatara.io:path-kind directory))
      (true (tuatara.defaults::clear-cache-path directory)))))

(define-test (forget in-use-is-told-on-a-network-file-system)
  ;; asked by a lock held alone, which is given there only to a descriptor open for writing
  (with-forget-answer (t)
    (let ((directory (concatenate 'string (tuatara.defaults::private-cache-directory "latex/") "note-6/")))
      (call-with-locks-as
       #'lock-as-nfs
       (lambda ()
         (let ((fd (tuatara.defaults::hold-cache-directory directory)))
           (true (tuatara.defaults::cache-directory-in-use-p directory))
           (sb-posix:close fd))
         (false (tuatara.defaults::cache-directory-in-use-p directory))
         ;; one that may not be written on cannot be asked about: taken as held
         (let ((lock (concatenate 'string directory "in-use.lock")))
           (sb-posix:chmod lock #o400)
           (true (tuatara.io:lock-file-held-p lock :shared t))
           (sb-posix:chmod lock #o600))
         (true (tuatara.defaults::clear-cache-path directory)))))))

(define-test (forget a-log-is-begun-on-a-network-file-system)
  ;; the shared lock on a log is given there only to a descriptor open for reading
  (with-test-directory (dir)
    (let ((log (tuatara.io:native (merge-pathnames "shared.log" dir))))
      (call-with-locks-as
       #'lock-as-nfs
       (lambda ()
         (let ((fd (tuatara.runtime:open-rotated-log log :rotate t)))
           (true (tuatara.runtime:lock-held-p log :shared t))
           (sb-posix:close fd)))))))

(define-test (forget no-descriptor-left-by-a-lock-refused)
  ;; a lock that fails for a reason of its own leaves the lock file closed
  (with-test-directory (dir)
    (let ((taken '()))
      (call-with-locks-as (let ((mine sb-thread:*current-thread*))
                            (lambda (function fd &rest arguments)
                              (cond ((eq mine sb-thread:*current-thread*) (push fd taken) (error "no"))
                                    ;; another thread's work goes on as it would
                                    (t (apply function fd arguments)))))
                          (lambda ()
                            (fail (tuatara.io:open-lock-file (concatenate 'string (namestring dir) "a.lock")))))
      (is = 1 (length taken))
      (fail (sb-posix:fcntl (first taken) sb-posix:f-getfd)))))

(define-test (forget what-a-deleting-left-goes)
  ;; moved aside and not deleted: gone an hour later, unless it is in a directory of yours
  (with-forget-answer (t)
    (let ((left (concatenate 'string (tuatara.defaults::private-cache-directory "appimages/") ".gone-1A2B/"))
          (yours (concatenate 'string (tuatara.defaults::cache-root) "letters/.gone-1A2B/")))
      (dolist (directory (list left yours)) (tuatara.io:ensure-private-directory directory))
      (tuatara.defaults::clear-old-cache)
      (is eq :directory (tuatara.io:path-kind left) "perhaps being deleted now")
      (tuatara.defaults::clear-old-cache :now (+ (get-universal-time) 7200))
      (false (tuatara.io:path-kind left))
      (is eq :directory (tuatara.io:path-kind yours)))))

(define-test (forget moved-aside-to-where-it-is-found)
  ;; whatever its depth, a directory being deleted lies straight in the first directory of the cache it was in
  (with-forget-answer (t)
    (let* ((top (tuatara.defaults::private-cache-directory "appimages/"))
           (version (concatenate 'string top "kea/12-34/")) (aside nil))
      (tuatara.io:ensure-private-directory version)
      (sb-int:encapsulate 'tuatara.io:delete-tree 'noting (lambda (function path &rest arguments)
                                                            (setf aside path)
                                                            (apply function path arguments)))
      (unwind-protect (true (tuatara.defaults::clear-cache-path version))
        (sb-int:unencapsulate 'tuatara.io:delete-tree 'noting))
      (is equal top (tuatara.io:parent-path aside))
      (false (tuatara.io:path-kind aside)))))

(define-test (forget directories-not-writable-are-cleared)
  ;; an AppImage may hold directories no one may write in: cleared all the same, while a tree of yours is not
  (with-forget-answer (t)
    (let* ((version (concatenate 'string (tuatara.defaults::private-cache-directory "appimages/") "kea/56-78/"))
           (inner (concatenate 'string version "squashfs-root/lib/")))
      (tuatara.io:ensure-private-directory inner)
      (put-file (concatenate 'string inner "file") "x")
      (sb-posix:chmod (string-right-trim "/" inner) #o500)
      (fail (tuatara.io:delete-tree version) 'tuatara.io:file-system-error)
      (true (ignore-errors (tuatara.defaults::clear-cache-path version)))
      (false (tuatara.io:path-kind version))
      ;; nor does one no one may read stay
      (tuatara.io:ensure-private-directory inner)
      (put-file (concatenate 'string inner "file") "x")
      (sb-posix:chmod (string-right-trim "/" inner) #o100)
      (true (ignore-errors (tuatara.defaults::clear-cache-path version)))
      (false (tuatara.io:path-kind version))
      (false (find-if #'tuatara.defaults::leftover-name-p
                      (tuatara.io:directory-entries (tuatara.defaults::private-cache-directory "appimages/"))
                      :key #'first)))))

(define-test (forget appimages-unpacked-by-name-alone-forgotten)
  ;; what an AppImage was unpacked into before each had a directory of its own goes with its older versions
  (with-forget-answer (t)
    (with-test-directory (dir)
      (let* ((program (concatenate 'string (tuatara.io:native dir) "kea"))
             (top (tuatara.defaults::private-cache-directory "appimages/"))
             (before (concatenate 'string top "kea/")) (now (tuatara.defaults::appimage-directory program)))
        (dolist (version (list (concatenate 'string before "12-34/") (concatenate 'string before "56-78/")
                               (concatenate 'string now "12-34/") (concatenate 'string now "56-78/")
                               (concatenate 'string top "kaka/12-34/")))
          (tuatara.io:ensure-private-directory (concatenate 'string version "squashfs-root/"))
          (put-file (concatenate 'string version "unpacked") ""))
        (tuatara.defaults::forget-older-appimages program "56-78")
        (false (tuatara.io:path-kind before))
        (is equal '("56-78") (directory-names now))
        (is equal '("12-34") (directory-names (concatenate 'string top "kaka/")))))))

(define-test (forget known-without-birth-times)
  ;; where no birth times are kept, what Tuatara made is known by a mark in it, and one of yours put there is not
  (with-forget-answer (t)
    (sb-int:encapsulate 'tuatara.io:path-times 'no-births
                        (lambda (function path) (let ((times (funcall function path)))
                                                  (when times (list* :born nil times)))))
    (unwind-protect
         (let* ((made (tuatara.defaults::private-cache-directory "latex/"))
                (mark (concatenate 'string made ".tuatara-made")))
           (is equal '("latex/") (tuatara.defaults::cache-tops-made))
           ;; old as it grows, the mark is not swept with what is old
           (sb-posix:utimes mark 1000 1000)
           (tuatara.defaults::forget-old-copies made)
           (is equal '("latex/") (tuatara.defaults::cache-tops-made))
           (tuatara.io:rename-path (string-right-trim "/" made)
                                   (concatenate 'string (tuatara.defaults::cache-root) "elsewhere"))
           (tuatara.io:make-directory made #o700)
           (is equal '() (tuatara.defaults::cache-tops-made)))
      (sb-int:unencapsulate 'tuatara.io:path-times 'no-births))))

(define-test (forget noted-before-it-has-its-name)
  ;; at no moment is there a directory Tuatara made under its name that is not noted as its own
  (with-forget-answer (t)
    (let ((there :not-asked))
      (sb-int:encapsulate 'tuatara.io:append-to-file 'looking
                          (lambda (function path &rest arguments)
                            (when (search "made-directories" (tuatara.io:native path))
                              (setf there (tuatara.io:path-kind (concatenate 'string (tuatara.defaults::cache-root)
                                                                             "latex"))))
                            (apply function path arguments)))
      (unwind-protect (tuatara.defaults::private-cache-directory "latex/")
        (sb-int:unencapsulate 'tuatara.io:append-to-file 'looking))
      (is eq nil there)
      (is equal '("latex/") (tuatara.defaults::cache-tops-made)))))

(define-test (forget a-cache-directory-of-yours-keeps-its-permissions)
  ;; making a directory in it changes nothing of the one you chose
  (with-forget-answer (t)
    (let ((root (string-right-trim "/" (tuatara.defaults::cache-root))))
      (sb-posix:chmod root #o755)
      (tuatara.defaults::private-cache-directory "latex/")
      (is = #o755 (logand #o777 (sb-posix:stat-mode (sb-posix:stat root)))))))

(define-test (forget an-empty-owner-lock-is-no-owner)
  ;; a session ended before it wrote its name there: gone once old, and not while a session holds it
  (with-forget-answer (t)
    (let* ((base (tuatara.defaults::private-cache-directory "bare-state/"))
           (left (concatenate 'string base "left/")) (held (concatenate 'string base "held/")) (fd nil))
      (dolist (directory (list left held))
        (tuatara.io:ensure-private-directory directory)
        (put-file (concatenate 'string directory "owner.lock") "")
        (sb-posix:utimes (string-right-trim "/" directory) 1000 1000))
      (setf fd (tuatara.io:open-lock-file (concatenate 'string held "owner.lock")))
      (unwind-protect (tuatara.defaults::forget-abandoned-directories "bare-state/")
        (sb-posix:close fd))
      (false (tuatara.io:path-kind left))
      (is eq :directory (tuatara.io:path-kind held)))))

(define-test (forget a-lock-that-cannot-be-opened-counts-as-held)
  ;; one that may not be opened tells nothing of its lock; no file there is no lock
  (with-test-directory (dir)
    (let ((lock (concatenate 'string (namestring dir) "owner.lock")))
      (false (tuatara.io:lock-file-held-p lock))
      (put-file lock "")
      (false (tuatara.io:lock-file-held-p lock))
      (sb-posix:chmod lock 0)
      (true (tuatara.io:lock-file-held-p lock)))))

(define-test (forget no-lock-open-in-what-is-deleted)
  ;; a network file system keeps a file deleted while it is open, so that its directory could not be deleted
  (with-forget-answer (t)
    (let ((item (concatenate 'string (tuatara.defaults::private-cache-directory "latex/") "note-7/"))
          (left (concatenate 'string (tuatara.defaults::private-cache-directory "bare-state/") "left/"))
          (open '()))
      (tuatara.io:ensure-private-directory item)
      (tuatara.io:ensure-private-directory left)
      (put-file (concatenate 'string left "owner.lock") (machine-instance))
      (sb-int:encapsulate 'tuatara.io:delete-tree 'looking
                          (lambda (function path &rest arguments)
                            (dolist (lock '("/in-use.lock" "/owner.lock"))
                              (when (tuatara.io:lock-file-held-p (concatenate 'string (string-right-trim "/" path) lock)
                                                                 :shared t)
                                (push path open)))
                            (apply function path arguments)))
      (unwind-protect (progn (true (tuatara.defaults::clear-cache-path item))
                             (tuatara.defaults::forget-abandoned-directories "bare-state/"))
        (sb-int:unencapsulate 'tuatara.io:delete-tree 'looking))
      (is equal '() open)
      (false (tuatara.io:path-kind item))
      (false (tuatara.io:path-kind left)))))

(define-test (forget nothing-left-of-an-owned-directory-not-made)
  ;; its lock file could not be written, the disk full: no directory and no descriptor stay
  (with-forget-answer (t)
    (let ((base (tuatara.defaults::private-cache-directory "bare-state/")) (taken nil))
      (sb-int:encapsulate 'tuatara.io:write-octets 'full
                          (lambda (function fd &rest arguments)
                            (if (search "owner.lock" (princ-to-string (getf (rest arguments) :path)))
                                (progn (setf taken fd) (error "No space left on device"))
                                (apply function fd arguments))))
      (unwind-protect (fail (tuatara.defaults::make-owned-directory "bare-state/"))
        (sb-int:unencapsulate 'tuatara.io:write-octets 'full))
      (true taken)
      (fail (sb-posix:fcntl taken sb-posix:f-getfd))
      (is equal '() (remove "." (tuatara.io:directory-entries base) :test #'uiop:string-prefix-p :key #'first)))))

(define-test (forget what-a-making-left-goes)
  ;; a session ended before the directory it made had its name: known by the note, while one of yours so named stays
  (with-forget-answer (t)
    (let ((root (tuatara.defaults::cache-root)))
      (sb-int:encapsulate 'tuatara.io:rename-path 'ended (lambda (function &rest arguments)
                                                         (declare (ignore function arguments))
                                                         (error "ended")))
      (sb-int:encapsulate 'tuatara.io:delete-tree 'ended (lambda (function &rest arguments)
                                                         (declare (ignore function arguments))
                                                         (error "ended")))
      (unwind-protect (tuatara.defaults::private-cache-directory "latex/")
        (sb-int:unencapsulate 'tuatara.io:rename-path 'ended)
        (sb-int:unencapsulate 'tuatara.io:delete-tree 'ended))
      (let ((yours (concatenate 'string root ".new-1A2B"))
            (left (loop for (name) in (tuatara.io:directory-entries root)
                        when (tuatara.defaults::leftover-name-p name) collect (concatenate 'string root name))))
        (tuatara.io:make-directory yours #o700)
        (is = 1 (length left))
        (tuatara.defaults::clear-old-cache :now (+ (get-universal-time) 7200))
        (false (some #'tuatara.io:path-kind left))
        (is eq :directory (tuatara.io:path-kind yours))))))

(define-test (forget protected-directories-of-yours-stay-protected)
  ;; in a directory Tuatara did not make, what you closed to writing is not opened to be deleted
  (with-forget-answer (t)
    (let* ((yours (concatenate 'string (tuatara.defaults::cache-root) "photos/2024/"))
           (inner (concatenate 'string yours "kept/")))
      (tuatara.io:ensure-private-directory inner)
      (put-file (concatenate 'string inner "one.jpg") "x")
      (sb-posix:chmod (string-right-trim "/" inner) #o500)
      (fail (tuatara.defaults::clear-cache-path yours))
      (let ((aside (loop for (name) in (tuatara.io:directory-entries (concatenate 'string (tuatara.defaults::cache-root)
                                                                                 "photos/"))
                         collect name)))
        (is = 1 (length aside))
        ;; nor by the sweep of what such a deleting left
        (tuatara.defaults::clear-leftovers :now (+ (get-universal-time) 7200))
        (let ((kept (format nil "~aphotos/~a/kept" (tuatara.defaults::cache-root) (first aside))))
          (true (probe-file (concatenate 'string kept "/one.jpg")))
          (is = #o500 (logand #o777 (sb-posix:stat-mode (sb-posix:stat kept))))
          (sb-posix:chmod kept #o700))))))

(define-test (forget state-is-kept-though-the-cache-is-refused)
  ;; a cache directory that cannot be had stops nothing in the state directory
  (with-forget-answer (t)
    (sb-int:encapsulate 'tuatara.io:cache-directory 'refused
                        (lambda (function) (declare (ignore function)) (error "no")))
    (unwind-protect (is eq :directory (tuatara.io:path-kind (tuatara.defaults::private-state-directory "kea/")))
      (sb-int:unencapsulate 'tuatara.io:cache-directory 'refused))))

(define-test (forget an-unpacking-under-way-is-not-deleted)
  ;; where no locks are kept, a second unpacking of an AppImage leaves the first its files, and both end with one whole
  (with-forget-answer (t)
    (with-test-directory (dir)
      (let ((program (slow-unpacker dir "twice-unpacker" 0.6)))
        (call-with-locks-as
         (constantly :unlocked)
         (lambda ()
           ;; what an unpacking cut short left under the version's own name is in no one's way
           (let ((stamp (tuatara.io:path-stamp program)))
             (tuatara.io:ensure-private-directory
              (format nil "~a~d-~d/squashfs-root/" (tuatara.defaults::appimage-directory program)
                      (tuatara.io:stamp-size stamp) (tuatara.io:stamp-mtime stamp))))
           (let* ((cache tuatara-user:*cache-directory*)
                  (threads (loop repeat 2
                                 collect (sb-thread:make-thread
                                          (lambda ()
                                            (let ((tuatara-user:*cache-directory* cache))
                                              (handler-case (tuatara.defaults::unpacked-appimage program (list nil))
                                                (error (condition) (princ-to-string condition))))))
                                 do (sleep 0.2)))
                  (made (mapcar #'sb-thread:join-thread threads)))
             (is equal (first made) (second made))
             (true (probe-file (concatenate 'string (first made) "late"))))))
        (false (find-if #'tuatara.defaults::leftover-name-p
                        (tuatara.io:directory-entries (tuatara.defaults::private-cache-directory "appimages/"))
                        :key #'first))))))

(define-test (forget a-part-unpacked-moved-away-by-another-session)
  ;; what an unpacking cut short left, moved away by another session just before this one does, stops nothing;
  ;; one that cannot be moved away and is still there is an error
  (with-test-directory (dir)
    (let* ((top (tuatara.io:native dir)) (left (concatenate 'string top "left/")) (taken t))
      (flet ((move ()
               (tuatara.io:ensure-private-directory left)
               (sb-int:encapsulate 'tuatara.io:rename-path 'another-session
                                   (lambda (f from to &rest more)
                                     (when taken (sb-posix:rmdir from))
                                     (if taken
                                         (apply f from to more)
                                         (error 'tuatara.io:file-system-error :operation "rename" :path from
                                                                              :reason "refused"))))
               (unwind-protect (tuatara.defaults::move-part-unpacked-away left top)
                 (sb-int:unencapsulate 'tuatara.io:rename-path 'another-session))))
        (finish (move))
        (false (tuatara.io:path-kind left))
        (setf taken nil)
        (fail (move) tuatara.io:file-system-error)
        (is eq :directory (tuatara.io:path-kind left))))))

(define-test (forget a-program-held-by-landlock-stays)
  ;; the home of a program running shut in outside a process shut in is in use until it is taken away
  (with-forget-answer (t)
    (let* ((run (tuatara.io::make-shut-in-run '() '() :held t)) (home (first run)))
      (true (tuatara.defaults::cache-directory-in-use-p home))
      (false (tuatara.defaults::clear-cache-path home))
      (is eq :directory (tuatara.io:path-kind home))
      (tuatara.io::remove-shut-in-run run)
      (false (tuatara.io:path-kind home)))))

(define-test (forget a-log-of-another-account-is-put-aside)
  ;; a log this account may not open, as one run as root leaves, does not stop every later one
  (with-test-directory (dir)
    (let ((log (tuatara.io:native (merge-pathnames "shared.log" dir))))
      (put-file log "theirs")
      (sb-posix:chmod log 0)
      (let ((fd (ignore-errors (tuatara.runtime:open-rotated-log log :rotate t))))
        (true fd)
        (when fd (sb-posix:close fd)))
      (true (probe-file (concatenate 'string log ".1"))))))

(define-test (forget a-name-alone-is-no-leftover)
  ;; in a directory of yours called as one a kind of entry has, what is named as a leftover goes only when noted
  (with-forget-answer (t)
    (let* ((root (tuatara.defaults::cache-root)) (kind "kea-things") (top (concatenate 'string root "kea-things/"))
           (yours (concatenate 'string top ".new-PHOTOS")) (entry (concatenate 'string top "entry/"))
           (later (+ (get-universal-time) 7200)))
      (tuatara.defaults::define-cache-kind kind "kea-things/" "Kea")
      (unwind-protect
           (progn
             (tuatara.io:ensure-private-directory yours)
             (tuatara.io:ensure-private-directory entry)
             ;; a deleting of Tuatara's own there that did not end
             (sb-int:encapsulate 'tuatara.io:delete-tree 'ended (lambda (function &rest arguments)
                                                                (declare (ignore function arguments))
                                                                (error "ended")))
             (unwind-protect (ignore-errors (tuatara.defaults::clear-cache-path entry))
               (sb-int:unencapsulate 'tuatara.io:delete-tree 'ended))
             (is = 2 (length (tuatara.io:directory-entries top)))
             (tuatara.defaults::clear-leftovers :now later)
             (is equal '(".new-PHOTOS") (mapcar #'first (tuatara.io:directory-entries top))))
        (remhash kind tuatara.defaults::*cache-kinds*)))))

(define-test (forget what-is-being-made-is-no-leftover)
  ;; an unpacking the computer slept through for hours is still one going on
  (with-forget-answer (t)
    (with-test-directory (dir)
      (let ((program (slow-unpacker dir "asleep-unpacker" 0)) (swept nil))
        (sb-int:encapsulate 'tuatara.io:write-private-file 'sweep
                            (lambda (function path &rest arguments)
                              (when (uiop:string-suffix-p path "/unpacked")
                                (tuatara.defaults::clear-leftovers :now (+ (get-universal-time) 7200))
                                (setf swept (and (probe-file (tuatara.io:parent-path path)) t)))
                              (apply function path arguments)))
        (unwind-protect
             (true (probe-file (concatenate 'string (tuatara.defaults::unpacked-appimage program (list nil)) "late")))
          (sb-int:unencapsulate 'tuatara.io:write-private-file 'sweep))
        (true swept)))))

(define-test (forget one-made-whole-meanwhile-is-put-back)
  ;; found not whole, and whole by the time it is moved aside, where no locks are kept: the other session's serves
  (with-forget-answer (t)
    (with-test-directory (dir)
      (let* ((program (slow-unpacker dir "meanwhile-unpacker" 0)) (stamp (tuatara.io:path-stamp program))
             (version (format nil "~a~d-~d/" (tuatara.defaults::appimage-directory program)
                              (tuatara.io:stamp-size stamp) (tuatara.io:stamp-mtime stamp))))
        (tuatara.io:ensure-private-directory (concatenate 'string version "squashfs-root/"))
        (sb-int:encapsulate 'tuatara.io:rename-path 'meanwhile
                            (lambda (function from to &rest arguments)
                              (when (string= from (string-right-trim "/" version))
                                (put-file (concatenate 'string version "squashfs-root/theirs") "x")
                                (put-file (concatenate 'string version "unpacked") ""))
                              (apply function from to arguments)))
        (unwind-protect (tuatara.defaults::unpacked-appimage program (list nil))
          (sb-int:unencapsulate 'tuatara.io:rename-path 'meanwhile))
        (true (probe-file (concatenate 'string version "squashfs-root/theirs")))
        (false (find-if #'tuatara.defaults::leftover-name-p
                        (tuatara.io:directory-entries (tuatara.defaults::private-cache-directory "appimages/"))
                        :key #'first))))))
