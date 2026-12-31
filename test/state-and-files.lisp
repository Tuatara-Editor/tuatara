;;;; test/state-and-files.lisp --- Files and state: the lists kept between sessions, a file's first octets, git, logs
;;;; and paths.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test state-and-files
  :description "Files and state: the recent files, places, PDF places and paths
chosen kept by one machinery, two sessions' entries merged, the files as written before still
read; a file's first octets read once a visit, binary told alike everywhere; git never run
outside a repository and once a visit; the logs rotated alike and private; paths with odd
names.")

(defun another-session (list)
  "A copy of the state list LIST as another session has it: the same file,
nothing read yet."
  (tuatara.defaults::make-state-list (tuatara.defaults::state-list-name list)
                                     (tuatara.defaults::state-list-parse list)
                                     (tuatara.defaults::state-list-print list)
                                     (tuatara.defaults::state-list-limit-variable list)
                                     :header (tuatara.defaults::state-list-header list)
                                     :path-of (tuatara.defaults::state-list-path-of list)
                                     :key (tuatara.defaults::state-list-key list)
                                     :version (tuatara.defaults::state-list-version list)
                                     :class (tuatara.defaults::state-list-class list)
                                     :fields (tuatara.defaults::state-list-fields list)
                                     :trust (tuatara.defaults::state-list-trust list)
                                     :line-key (tuatara.defaults::state-list-line-key list)))

(defparameter *state-list-samples*
  '((tuatara.defaults::*recent-files* ("/other/one.txt" . nil) ("/mine/two.txt" . t))
    (tuatara.defaults::*saved-places* ("/other/one.txt" . 12) ("/mine/two.txt" . 34))
    (tuatara.defaults::*pdf-places* ("/other/one.pdf" 3 :width 1.25) ("/mine/two.pdf" 1 :page 1.5))
    (tuatara.defaults::*chosen-paths* "/other/one/" "/mine/two.txt"))
  "Each list kept between sessions with an entry another session puts there and one put here.")

(define-test (state-and-files nothing-waits-for-a-state-directory-gone)
  ;; on a disk slower than the editor waits for as it stops, a change made in a state directory of a test's own is
  ;; written before that goes: left waiting, it would be tried again at each later change, and said in other tests
  (let ((list tuatara.defaults::*recent-files*) (gone nil))
    (flet ((gone-p (file) (and gone file (tuatara.io:path-within-p file gone))))
      (sb-int:encapsulate 'tuatara.io:write-private-file 'slow
                          (lambda (function file &rest arguments)
                            (when (gone-p (tuatara.io:native file)) (sleep 0.5))
                            (apply function file arguments)))
      (unwind-protect
           (let ((tuatara.runtime:*stop-wait* 0.1))
             (with-fresh-state
               (setf gone (sb-posix:getenv "XDG_STATE_HOME"))
               (tuatara.defaults::remember-file "/notes/kiwi.txt"))
             (true (wait-until (lambda () (null tuatara.defaults::**state-writer**)) 10)))
        (sb-int:unencapsulate 'tuatara.io:write-private-file 'slow))
      (is equal '() (remove-if-not #'gone-p (mapcar #'car (tuatara.defaults::state-list-pending list))))
      (false (gone-p (tuatara.defaults::state-list-failing list))))))

(define-test (state-and-files from-outside-kept-where-no-mark)
  ;; where no mark can be written (on a link, which takes no user attributes), what was made from an untrusted
  ;; file is remembered as such, between sessions, and it and all it holds stay untrusted; a link is kept by
  ;; its own place, so that the directory of your own it leads to stays as it was
  (with-fresh-state
    (with-test-directory (dir)
      (let ((tuatara-user:*untrusted-directories* '())
            (link (concatenate 'string (namestring dir) "link"))
            (inside (namestring (merge-pathnames "made/inside.txt" dir))))
        (ensure-directories-exist (merge-pathnames "made/" dir))
        (alexandria:write-string-into-file "words" inside)
        (sb-posix:symlink "made" link)
        (false (tuatara.defaults::untrusted-path-p inside))
        (tuatara.defaults::mark-from-outside link "/elsewhere/downloaded")
        (false (tuatara.defaults::untrusted-path-p inside))
        (true (search "kept as come from outside"
                      (tuatara.defaults::untrusted-reason (concatenate 'string link "/inside.txt"))))
        (true (member (concatenate 'string (tuatara.io:real-path (namestring dir)) "/link/")
                      (tuatara.defaults::state-list-entries tuatara.defaults::*from-outside*) :test #'string=))))))

(define-test (state-and-files origin-marks-of-a-flat-directory-are-bounded)
  ;; a directory with more entries than the limit is not asked entry by entry, and is not trusted
  (with-test-directory (dir)
    (let ((asked 0) (path (string-right-trim "/" (namestring dir))))
      (dotimes (i 5) (put-file (format nil "~a/f~d" path i) "x"))
      (sb-int:encapsulate 'tuatara.io:path-xattr-p 'counted
                          (lambda (function &rest arguments) (incf asked) (apply function arguments)))
      (unwind-protect
           (progn
             (let ((tuatara.defaults::*origin-marked-entries-looked-at* 10))
               (false (tuatara.defaults::origin-marked-entry path))
               (is = 5 asked))
             (setf asked 0)
             (let ((tuatara.defaults::*origin-marked-entries-looked-at* 3))
               (is equal path (tuatara.defaults::origin-marked-entry path))
               (is = 0 asked)))
        (sb-int:unencapsulate 'tuatara.io:path-xattr-p 'counted)))))

(define-test (state-and-files origin-mark-an-address)
  ;; the mark of where a file came from is a file: address with its characters encoded, read by other programs
  ;; as the place it names
  (with-fresh-state
    (with-test-directory (dir)
      (let ((made (namestring (put-file (merge-pathnames "made.txt" dir) "words")))
            (written '()))
        (sb-int:encapsulate 'tuatara.io:set-path-xattr 'seen
                            (lambda (function path name value)
                              (push value written)
                              (funcall function path name value)))
        (unwind-protect (tuatara.defaults::mark-from-outside made "/tmp/a#b c")
          (sb-int:unencapsulate 'tuatara.io:set-path-xattr 'seen))
        (is equal '("file:///tmp/a%23b%20c") written)))))

(define-test (state-and-files evidence-never-marked)
  ;; a hard link to an evidence file, and the file moved out, by other means than Tuatara's (whose own refuse),
  ;; keep its extended attributes and times as they were: no mark is written on evidence; they stay untrusted,
  ;; remembered instead
  (with-fresh-state
    (with-case-directory (root evidence work)
      (let ((tuatara-user:*untrusted-directories* '())
            (a (concatenate 'string evidence "a.txt"))
            (b (concatenate 'string evidence "b.pdf"))
            (hard (concatenate 'string work "hard.txt"))
            (moved (concatenate 'string work "moved.pdf")))
        (flet ((names (path)
                 (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
                   (unwind-protect (tuatara.io:fd-xattr-names fd) (sb-posix:close fd))))
               (changed (path) (sb-posix:stat-ctime (sb-posix:stat path))))
          (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
            (let ((names-a (names a)) (names-b (names b)))
              (tuatara.defaults::keeping-untrusted (a hard) (sb-posix:link a hard))
              (is equal names-a (names a))
              (true (tuatara.defaults::untrusted-path-p hard))
              ;; and marked again, its time of change kept
              (let ((before (changed a)))
                (sleep 1.1)
                (tuatara.defaults::mark-from-outside hard a)
                (is = before (changed a)))
              (is equal names-a (names a))
              (tuatara.defaults::keeping-untrusted (b moved) (sb-posix:rename b moved))
              (is equal names-b (names moved))
              (true (tuatara.defaults::untrusted-path-p moved)))))))))

(define-test (state-and-files from-outside-never-forgotten)
  ;; however many places could not be marked, none is dropped from the list and made trusted again
  (with-fresh-state
    (with-test-directory (dir)
      (let ((tuatara-user:*untrusted-directories* '())
            (first (namestring (merge-pathnames "first/x.txt" dir))))
        (tuatara.defaults::state-list-put tuatara.defaults::*from-outside*
                                          (list (namestring (merge-pathnames "first/" dir))))
        (tuatara.defaults::state-list-put tuatara.defaults::*from-outside*
                                          (loop for n below 600
                                                collect (namestring (merge-pathnames (format nil "d~d/" n) dir))))
        (true (tuatara.defaults::untrusted-path-p first))))))

;;; What comes from outside, where no mark can be kept

(defmacro with-no-marks (&body body)
  "Run BODY as on a drive that keeps no extended attributes."
  `(with-functions-replaced ((tuatara.io:set-path-xattr (constantly nil)))
     ,@body))

(defun kept-from-outside-on-disk ()
  "The places in the file of what is remembered as from outside, as another session reads them, no / at their ends."
  (mapcar (lambda (entry) (string-right-trim "/" entry))
          (tuatara.defaults::state-list-entries (another-session tuatara.defaults::*from-outside*))))

(defun call-looking-at-names (function)
  "Call FUNCTION, which gives files new names by renames and links. Returns each new name for which nothing on the disk
said, as it was about to be given, that what has it comes from outside, how many names were given, and how many times
the file saying so was written."
  (let ((bare '()) (names 0) (writes 0) (here sb-thread:*current-thread*))
    (flet ((look (original &rest arguments)
             ;; a rename or a hard link has the new name second, a symbolic link too
             (let ((to (tuatara.io:native (second arguments))))
               (when (and (eq here sb-thread:*current-thread*) (not (search "/state/" to)))
                 (incf names)
                 (let ((real (tuatara.defaults::place-kept-from-outside to)))
                   (unless (some (lambda (place) (or (string= place real)
                                                     (uiop:string-prefix-p (concatenate 'string place "/") real)))
                                 (kept-from-outside-on-disk))
                     (push to bare)))))
             (apply original arguments))
           (count-write (original list &rest arguments)
             (when (eq list tuatara.defaults::*from-outside*) (incf writes))
             (apply original list arguments)))
      (sb-int:encapsulate 'tuatara.io::rename-checked 'looking #'look)
      (sb-int:encapsulate 'tuatara.io:make-hard-link 'looking #'look)
      (sb-int:encapsulate 'tuatara.io:make-symbolic-link 'looking #'look)
      (sb-int:encapsulate 'tuatara.defaults::write-state-file 'counting #'count-write)
      (unwind-protect (progn (funcall function)
                             (tuatara.defaults::finish-state-list tuatara.defaults::*from-outside*))
        (sb-int:unencapsulate 'tuatara.io::rename-checked 'looking)
        (sb-int:unencapsulate 'tuatara.io:make-hard-link 'looking)
        (sb-int:unencapsulate 'tuatara.io:make-symbolic-link 'looking)
        (sb-int:unencapsulate 'tuatara.defaults::write-state-file 'counting)))
    (values bare names writes)))

(define-test (state-and-files remembered-on-the-disk-before-the-name)
  ;; many files from outside copied, moved, linked or put in the trash together where no mark is kept: that each comes
  ;; from outside is on the disk before it has its name, by one write for all of them, and one more once they are made
  ;; for what is not needed any more; names not given are not remembered
  (dolist (verb '(:copy :move :hardlink :trash))
    (dolist (apart '(nil t))
      (unless (and apart (member verb '(:hardlink :trash)))
        (with-fresh-state
          (with-operations-tree (dir)
            (let* ((root (tuatara.io:native dir))
                   (tuatara-user:*untrusted-directories* (list (concatenate 'string root "in/")))
                   (pairs (loop for n below 20
                                for from = (format nil "~ain/f~2,'0d" root n)
                                do (put-file (ensure-directories-exist from) "text")
                                collect (cons from (and (not (eq verb :trash)) (format nil "~aout/f~2,'0d" root n)))))
                   (operation (tuatara.defaults::make-rimu-operation verb pairs nil nil nil)))
              ;; one that cannot be made
              (unless (eq verb :trash) (put-file (ensure-directories-exist (cdr (nth 7 pairs))) "another's"))
              (sleep 0.15)
              (with-no-marks
                (multiple-value-bind (bare names writes)
                    (call-looking-at-names
                     (lambda ()
                       (flet ((work () (tuatara.defaults::rimu-operate operation pairs)))
                         (if apart (call-as-between-drives #'work) (work)))))
                  (is equal '() bare "~(~a~)" verb)
                  (true (>= names 19))
                  (true (<= 1 writes 2) "~(~a~): written ~d times" verb writes)))
              (is = (if (eq verb :trash) 0 1) (length (tuatara.defaults::rimu-operation-failed operation)))
              (let ((kept (kept-from-outside-on-disk)))
                (is = (if (eq verb :trash) 20 19) (length kept) "~(~a~): ~a" verb kept)
                (true (every (lambda (place) (tuatara.io:path-stamp place)) kept)))
              (unless (eq verb :trash)
                (false (tuatara.defaults::untrusted-path-p (cdr (nth 7 pairs))) "another's file")))))))))

(define-test (state-and-files marks-need-no-list)
  ;; where marks are kept nothing is written in the list, but for links, which take none, by one write
  (with-fresh-state
    (with-operations-tree (dir)
      (let* ((root (tuatara.io:native dir))
             (tuatara-user:*untrusted-directories* (list (concatenate 'string root "in/"))))
        (flet ((copied (names to)
                 (let ((pairs (loop for name in names collect (cons (format nil "~ain/~a" root name)
                                                                    (format nil "~a~a/~a" root to name)))))
                   (ensure-directories-exist (format nil "~a~a/" root to))
                   (multiple-value-list
                    (call-looking-at-names
                     (lambda ()
                       (tuatara.defaults::rimu-operate (tuatara.defaults::make-rimu-operation :copy pairs nil nil nil)
                                                       pairs)))))))
          (dolist (name '("a" "b" "c")) (put-file (ensure-directories-exist (format nil "~ain/~a" root name)) "text"))
          (dolist (name '("l" "m")) (sb-posix:symlink "a" (format nil "~ain/~a" root name)))
          (is = 0 (third (copied '("a" "b" "c") "one")))
          (is equal '() (kept-from-outside-on-disk))
          (destructuring-bind (bare names writes) (copied '("a" "l" "b" "m" "c") "two")
            (is = 5 names)
            ;; those that carry the mark have it already
            (is equal '() (remove-if (lambda (name) (member (file-namestring name) '("a" "b" "c") :test #'string=))
                                         bare))
            (true (<= 1 writes 2) "~d" writes))
          (is equal (list (format nil "~atwo/l" root) (format nil "~atwo/m" root))
              (sort (kept-from-outside-on-disk) #'string<))
          (dolist (name '("one/a" "two/a" "two/c" "two/l"))
            (true (tuatara.defaults::untrusted-path-p (concatenate 'string root name)) name)))))))

(define-test (state-and-files what-a-directory-holds-remembered-with-it)
  ;; places remembered within directories, one of them within another, all copied by one operation, and files renamed
  ;; in two steps: remembered at every new name
  (with-fresh-state
    (with-operations-tree (dir)
      (let ((root (tuatara.io:native dir)) (tuatara-user:*untrusted-directories* '()))
        (flet ((at (name) (concatenate 'string root name)))
          (dolist (name '("d/e/x" "d/y" "p/z" "p/own")) (put-file (ensure-directories-exist (at name)) "text"))
          (ensure-directories-exist (at "to/"))
          (tuatara.defaults::state-list-put tuatara.defaults::*from-outside* (list (at "d/e/x/") (at "p/z/")))
          (tuatara.defaults::finish-state-list tuatara.defaults::*from-outside*)
          (let ((pairs (list (cons (at "d") (at "to/d")) (cons (at "d/e") (at "to/e")) (cons (at "d/y") (at "to/y")))))
            (multiple-value-bind (bare names writes)
                (call-looking-at-names
                 (lambda ()
                   (tuatara.defaults::rimu-operate (tuatara.defaults::make-rimu-operation :copy pairs nil nil nil)
                                                   pairs)))
              (declare (ignore bare))
              (is = 3 names)
              (is = 1 writes)))
          (dolist (name '("to/d/e/x" "to/e/x")) (true (tuatara.defaults::untrusted-path-p (at name)) name))
          (dolist (name '("to/d/y" "to/y" "to/e")) (false (tuatara.defaults::untrusted-path-p (at name)) name))
          (tuatara.defaults::rimu-rename-in-two-steps root '(("p" . "q") ("d" . "p")))
          (dolist (name '("q/z" "p/e/x")) (true (tuatara.defaults::untrusted-path-p (at name)) name))
          (dolist (name '("q/own" "p/y")) (false (tuatara.defaults::untrusted-path-p (at name)) name))
          ;; the names between the two steps are taken out in the background
          (tuatara.defaults::finish-state-list tuatara.defaults::*from-outside*)
          (false (find ".tuatara" (kept-from-outside-on-disk) :test #'search)))))))

(define-test (state-and-files unpacked-in-step-with-their-number)
  ;; an archive from outside unpacked where no mark is kept: remembered by one write whatever it holds, on the disk
  ;; before the names, and for thousands of files in a time that grows with their number alone
  (with-fresh-state
    (with-operations-tree (dir)
      (let* ((root (tuatara.io:native dir)) (tuatara-user:*untrusted-directories* '()) (count 4000)
             (from (format nil "~afrom/" root)) (to (format nil "~ato/" root)) (archive (format nil "~aa.tar" root)))
        (flet ((at (name) (concatenate 'string root name)))
          (dolist (name '("src/one" "src/d/two" "src/shared/three" "src/shared/four" "out/shared/four"))
            (put-file (ensure-directories-exist (at name)) "text"))
          (sb-posix:symlink "one" (at "src/link"))
          (tuatara.defaults::write-archive (loop for name in '("one" "d" "shared" "link")
                                                 collect (at (format nil "src/~a" name)))
                                           archive)
          (with-no-marks
            (setf tuatara-user:*untrusted-directories* (list archive))
            (multiple-value-bind (bare names writes)
                (call-looking-at-names (lambda () (tuatara.defaults::extract-archive archive (at "out/"))))
              (is equal '() bare)
              (is = 4 names)
              (true (<= 1 writes 2) "~d" writes))
            (setf tuatara-user:*untrusted-directories* '())
            (dolist (name '("out/one" "out/d/two" "out/shared/three" "out/link"))
              (true (tuatara.defaults::untrusted-path-p (at name)) name))
            (dolist (name '("out/shared/four" "out/shared" "out"))
              (false (tuatara.defaults::untrusted-path-p (at name)) name))
            (dotimes (n count) (put-file (ensure-directories-exist (format nil "~af~d" from n)) "x"))
            (ensure-directories-exist to)
            (let ((start (monotonic-seconds)))
              (tuatara.defaults::call-with-outside-names
               (tuatara.defaults::pieces-to-place from to) (lambda () (tuatara.defaults::move-into-place from to))
               :origin-of (constantly archive))
              (true (< (- (monotonic-seconds) start) (* 4 (machine-slowdown))) "~,1f s" (- (monotonic-seconds) start)))
            (is = count (count-if (lambda (place) (uiop:string-prefix-p to place)) (kept-from-outside-on-disk)))))))))

(define-test (state-and-files copy-or-unpacking-cut-short-is-untrusted)
  ;; what an end in the midst of a copy or an unpacking leaves under its hidden name is not trusted, marks or none
  (with-fresh-state
    (with-operations-tree (dir)
      (let ((root (tuatara.io:native dir)) (tuatara-user:*untrusted-directories* '()) (seen '()))
        (flet ((at (name) (concatenate 'string root name))
               (look (original from &rest arguments)
                 (when (search ".tuatara-copy" from)
                   (push (list (tuatara.defaults::untrusted-path-p from)
                               (tuatara.defaults::untrusted-path-p (concatenate 'string from "/f")))
                         seen))
                 (apply original from arguments)))
          (put-file (ensure-directories-exist (at "mine/f")) "text")
          (sb-int:encapsulate 'tuatara.io::rename-checked 'looking #'look)
          (unwind-protect (tuatara.defaults::rimu-work :copy (cons (at "mine") (at "copy")) (list nil))
            (sb-int:unencapsulate 'tuatara.io::rename-checked 'looking))
          (is equal '((t t)) seen)
          (false (tuatara.defaults::untrusted-path-p (at "copy/f")))
          (tuatara.defaults::write-archive (list (at "mine")) (at "a.tar"))
          (setf seen '())
          (sb-int:encapsulate 'tuatara.defaults::unpack-archive 'looking
                              (lambda (original program kind archive copy directory &rest arguments)
                                (multiple-value-prog1 (apply original program kind archive copy directory arguments)
                                  (push (tuatara.defaults::untrusted-path-p (concatenate 'string directory "mine/f"))
                                        seen))))
          (unwind-protect (tuatara.defaults::extract-archive (at "a.tar") (at "unpacked/"))
            (sb-int:unencapsulate 'tuatara.defaults::unpack-archive 'looking))
          (is equal '(t) seen)
          (false (tuatara.defaults::untrusted-path-p (at "unpacked/mine/f")))
          (true (search "cut short" (tuatara.defaults::untrusted-reason (at ".tuatara-copy-x/f")))))))))

(define-test (state-and-files archive-of-something-from-outside)
  ;; an archive holding a file from outside at any depth is from outside, and so what is unpacked of it: the file
  ;; marked, remembered, or in a directory of untrusted files; one holding none is not
  (with-fresh-state
    (with-operations-tree (dir)
      (let ((root (tuatara.io:native dir)) (tuatara-user:*untrusted-directories* '()))
        (flet ((at (name) (concatenate 'string root name)))
          (dolist (name '("marked/k/l/f" "remembered/k/l/f" "place/in/f" "own/k/l/f" "gone/k/f"))
            (put-file (ensure-directories-exist (at name)) "text"))
          (true (tuatara.defaults::mark-from-outside (at "marked/k/l/f") "/elsewhere/f"))
          (tuatara.defaults::state-list-put tuatara.defaults::*from-outside*
                                            (list (at "remembered/k/l/f/") (at "gone/k/moved-away/")))
          (setf tuatara-user:*untrusted-directories* (list (at "place/in/")))
          (dolist (ending '("tar.gz" "zip"))
            (loop for (name wanted) in '(("marked" t) ("remembered" t) ("place" t) ("own" nil) ("gone" nil))
                  for archive = (at (format nil "~a.~a" name ending))
                  for out = (at (format nil "out-~a-~a/" name ending))
                  do (tuatara.defaults::write-archive (list (at name)) archive)
                     (is eq wanted (tuatara.defaults::untrusted-path-p archive) "~a" archive)
                     (tuatara.defaults::extract-archive archive out)
                     (is eq wanted (tuatara.defaults::untrusted-path-p (format nil "~a~a" out name)) "~a" out))))))))

(define-test (state-and-files temporary-files-kept-to-the-run)
  ;; what a test writes to the temporary directory lands in the run's own directory, removed with it
  (let ((tmp (uiop:temporary-directory)))
    (true (uiop:subpathp tmp *test-state-directory*) "~a" tmp)
    (true (uiop:directory-exists-p tmp))))

(define-test (state-and-files wipe-compares-regular-files-only)
  ;; the comparison before a wipe refuses a named pipe put in the file's place
  ;; at once, never waiting on it
  (with-test-directory (dir)
    (let* ((fifo (concatenate 'string (tuatara.io:native dir) "pipe"))
           (result :waiting)
           (thread (progn (sb-posix:mkfifo fifo #o600)
                          (sb-thread:make-thread
                           (lambda ()
                             (setf result
                                   (ignore-errors
                                     (tuatara.defaults::file-holds-p fifo (tuatara.text:string-octets "x")))))))))
      (loop repeat 100 while (sb-thread:thread-alive-p thread) do (sleep 0.02))
      (let ((waiting (sb-thread:thread-alive-p thread)))
        (when waiting
          ;; a reader waiting on the pipe is let go: a writer opens it and closes it
          (ignore-errors (sb-posix:close (sb-posix:open fifo (logior sb-posix:o-wronly sb-posix:o-nonblock)))))
        (sb-thread:join-thread thread :default nil :timeout 5)
        (false waiting "the comparison waited on the pipe")
        (false result)))))

(define-test (state-and-files globs-read-alike)
  ;; a glob read with braces and without them reads the same
  ;; syntax and agrees on a name: *, ?, classes, ranges, [!...], \\ and the [ that opens nothing; as * and ?,
  ;; no class matches /
  (dolist (case '(("*.org" "notes.org" t) ("*.org" "notes.txt" nil) ("a?c" "abc" t) ("a?c" "abcd" nil)
                  ("[abc]x" "bx" t) ("[abc]x" "dx" nil) ("report-202[4-6].*" "report-2025.pdf" t)
                  ("report-202[4-6].*" "report-2023.pdf" nil) ("[!0-9]*" "x1" t) ("[!0-9]*" "1x" nil)
                  ("[]]" "]" t) ("[!]]x" "ax" t) ("[!]]x" "]x" nil) ("a\\*b" "a*b" t) ("a\\*b" "aXb" nil)
                  ("a\\?" "a?" t) ("a\\?" "ab" nil) ("[ab" "[ab" t) ("[ab" "a" nil) ("" "" t)
                  ("a[!x]b" "a/b" nil) ("a[^x]b" "a/b" nil) ("a[!x]b" "ayb" t)
                  ;; a * after a \ or in a class is no star, so it starts no **/
                  ("\\**/x" "*a/b/x" nil) ("\\**/x" "*a/x" t) ("a\\**/x" "a*b/c/x" nil)
                  ("a[*]*/x" "a*b/c/x" nil) ("a[*]*/x" "a*b/x" t)))
    (destructuring-bind (glob name expected) case
      (is eq expected (tuatara.defaults::glob-match glob name) "glob-match ~s ~s" glob name)))
  ;; any case, as rimu's name search asks for a pattern of small letters: a range too
  (true (tuatara.defaults::glob-match "[a-c]*.PDF" "B-report.pdf" :test #'char-equal))
  (false (tuatara.defaults::glob-match "[a-c]*.pdf" "B-report.pdf"))
  ;; classes keep the name's glob linear: a pattern that would take for ever as a regular expression ends at once
  (let ((start (thread-cpu-time)))
    (false (tuatara.defaults::glob-match (format nil "~30@{*[ab]~}c" nil) (make-string 2000 :initial-element #\b)))
    (true (< (- (thread-cpu-time) start) internal-time-units-per-second))))

(define-test (state-and-files sessions-merged)
  ;; every list: what another session wrote meanwhile kept, what is put here first, on
  ;; disk and in each session's list once the file has changed
  (with-fresh-state
    (loop for (variable other-entry mine) in *state-list-samples*
          for list = (symbol-value variable)
          do (let ((other (another-session list)))
               ;; both sessions change the list before either has written
               (tuatara.defaults::state-list-put other (list other-entry))
               (tuatara.defaults::state-list-put list (list mine))
               (true (tuatara.defaults::write-state-list other) "~a" variable)
               (tuatara.defaults::finish-state-writes)
               ;; both kept, whichever was written last first
               (let ((written (tuatara.defaults::read-state-file list (tuatara.defaults::state-list-path list))))
                 (is = 2 (length written) "~a" variable)
                 (true (member mine written :test #'equal) "~a" variable)
                 (true (member other-entry written :test #'equal) "~a" variable)
                 (is equal written (tuatara.defaults::state-list-entries list) "~a" variable)
                 (is equal written (tuatara.defaults::state-list-entries other) "~a" variable))
               ;; private
               (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (tuatara.defaults::state-list-path list)))))))
    ;; put while the other session's write is on disk: put first, the other kept
    (let ((list tuatara.defaults::*recent-files*))
      (tuatara.defaults::remember-file "/mine/three.txt")
      (tuatara.defaults::finish-state-writes)
      (is equal "/mine/three.txt" (car (first (tuatara.defaults::read-state-file list (tuatara.defaults::state-list-path tuatara.defaults::*recent-files*)))))
      (is = 3 (length (tuatara.defaults::read-recent-files))))
    ;; the same list given again while nothing changed, and taken out alike
    (let ((list tuatara.defaults::*chosen-paths*))
      (is eq (tuatara.defaults::state-list-entries list) (tuatara.defaults::state-list-entries list))
      (tuatara.defaults::state-list-drop list '("/other/one/"))
      (is equal '("/mine/two.txt") (tuatara.defaults::state-list-entries list))
      (tuatara.defaults::finish-state-writes)
      (is string=
          (format nil "# tuatara chosen-paths 1~%/mine/two.txt~%")
          (file-text (tuatara.defaults::state-list-path list))))
    ;; a PDF whose path has spaces keeps its place
    (tuatara.defaults::state-list-put tuatara.defaults::*pdf-places* (list (list "/a b/c d.pdf" 7 :width 1.5)))
    (tuatara.defaults::finish-state-writes)
    (is equal '("/a b/c d.pdf" 7 :width 1.5)
        (first (tuatara.defaults::read-state-file tuatara.defaults::*pdf-places* (tuatara.defaults::state-list-path tuatara.defaults::*pdf-places*))))))

(define-test (state-and-files old-formats-read)
  ;; the files as the editor wrote them before are read, and written again just so
  (with-fresh-state
    (let ((recent (format nil "# The files Tuatara visited lately, the latest first: file, or safe for one~%~
                               # opened safely, then its path (\\\\, \\n and \\r stand for \\, a newline and a return).~%~
                               safe /a/b c.txt~%file /x\\ny~%"))
          (places (format nil "# Where point was in the files Tuatara visited, the latest first: the octet,~%~
                               # then the file's path (\\\\, \\n and \\r stand for \\, a newline and a return).~%~
                               12 /a/b c.txt~%0 /x\\\\y~%"))
          (pdf (format nil "3 width 1.250 /a/doc.pdf~%1 page 1.000 /b/other doc.pdf~%"))
          (chosen (format nil "/a/b c.txt~%/a/~%")))
      (tuatara.io:write-private-file (tuatara.defaults::state-list-path tuatara.defaults::*recent-files*) recent)
      (tuatara.io:write-private-file (tuatara.defaults::state-list-path tuatara.defaults::*saved-places*) places)
      (tuatara.io:write-private-file (tuatara.defaults::state-list-path tuatara.defaults::*pdf-places*) pdf)
      (tuatara.io:write-private-file (chosen-paths-path) chosen)
      (is equal (list (cons "/a/b c.txt" t) (cons (format nil "/x~%y") nil)) (tuatara.defaults::read-recent-files))
      (is equal '(("/a/b c.txt" . 12) ("/x\\y" . 0)) (saved-places))
      (is equal '(("/a/doc.pdf" 3 :width 1.25) ("/b/other doc.pdf" 1 :page 1.0)) (tuatara.defaults::read-pdf-places))
      (is equal '("/a/b c.txt" "/a/") (tuatara.defaults::chosen-paths))
      ;; a change written leaves the rest as it was, under the line saying the version
      (tuatara.defaults::drop-recent-files '("/nowhere"))
      (tuatara.defaults::state-list-drop tuatara.defaults::*saved-places* '("/nowhere"))
      (tuatara.defaults::state-list-drop tuatara.defaults::*pdf-places* '("/nowhere"))
      (tuatara.defaults::state-list-drop tuatara.defaults::*chosen-paths* '("/nowhere"))
      (tuatara.defaults::finish-state-writes)
      (flet ((versioned (name text) (format nil "# tuatara ~a 1~%~a" name text)))
        (is string=
            (versioned "recent-files" recent)
            (file-text (tuatara.defaults::state-list-path tuatara.defaults::*recent-files*)))
        (is string=
            (versioned "places" places)
            (file-text (tuatara.defaults::state-list-path tuatara.defaults::*saved-places*)))
        (is string=
            (versioned "pdf-places" pdf)
            (file-text (tuatara.defaults::state-list-path tuatara.defaults::*pdf-places*)))
        (is string= (versioned "chosen-paths" chosen) (file-text (chosen-paths-path)))))))

(defun binary-and-text (dir)
  "Make in DIR a file binary by a zero octet 10 KB in, named as text, and a
file of text; their native names, as two values."
  (let ((octets (make-array 20000 :element-type '(unsigned-byte 8) :initial-element 97))
        (binary (merge-pathnames "late-zero.txt" dir)))
    (setf (aref octets 10000) 0)
    (alexandria:write-byte-vector-into-file octets binary)
    (values (tuatara.io:native binary)
            (tuatara.io:native (put-file (merge-pathnames "plain.txt" dir) (format nil "plain text~%"))))))

(define-test (state-and-files head-read-once-a-visit)
  ;; the views, the binary test that opens a file safely and the hex view look at one read
  (with-test-directory (dir)
    (multiple-value-bind (binary text) (binary-and-text dir)
      (let ((reads '()))
        (sb-int:encapsulate 'tuatara.io::read-file-head 'count-reads
                            (lambda (function path limit)
                              (push (tuatara.io:native path) reads)
                              (funcall function path limit)))
        (unwind-protect
             (dolist (path (list binary text))
               (setf reads '())
               (let ((tuatara-user:*open-binary-files-safely* t)
                     (tuatara-user:*hex-view-binary-files* t))
                 (multiple-value-bind (f editor) (run-keys (format nil "C-x C-f C-a C-k ~a RET" (key-string path))
                                                           :width 120
                                                           :height 12)
                   (declare (ignore f))
                   (let ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
                     (is eq (eq path binary) (and (tuatara.display:hex-view-p buffer) t))
                     (is eq (eq path binary) (and (tuatara.io:safe-visit-p buffer) t)))))
               (is = 1 (count path reads :test #'string=) "~a: ~a" path reads))
          (sb-int:unencapsulate 'tuatara.io::read-file-head 'count-reads)
          (kill-buffers-visiting dir))))))

(define-test (state-and-files binary-told-alike-everywhere)
  ;; visiting, previewing, searching and keeping a directory read tell a binary file alike
  (with-test-directory (dir)
    (multiple-value-bind (binary text) (binary-and-text dir)
      (unwind-protect
           (progn
             (true (tuatara.io:binary-head-p (tuatara.io:file-head binary)))
             (false (tuatara.io:binary-head-p (tuatara.io:file-head text)))
             (false (tuatara.io:binary-head-p nil))
             ;; previews
             (let ((made '()))
               (true (tuatara.display:hex-view-p (tuatara.defaults::preview-file-buffer binary
                                                                                        (lambda (b) (push b made)))))
               (false (tuatara.display:hex-view-p (tuatara.defaults::preview-file-buffer text
                                                                                         (lambda (b) (push b made)))))
               (mapc #'tuatara.buffer:kill-buffer made))
             ;; searching
             (false (tuatara.defaults::read-text-file binary))
             (true (tuatara.defaults::read-text-file text))
             ;; a directory kept read
             (let* ((root (tuatara.defaults::directory-name dir))
                    (index (tuatara.defaults::make-directory-index root)))
               (index-now index (tuatara.defaults::read-directory-index index :all (* 1024 1024) 4096))
               (is equal '("plain.txt") (index-texts index))
               (true (gethash "late-zero.txt" (tuatara.defaults::directory-index-not-text index)))
               ;; and forgets it once it is gone from disk
               (delete-file (merge-pathnames "late-zero.txt" dir))
               (index-now index (tuatara.defaults::read-directory-index index :all (* 1024 1024) 4096))
               (false (gethash "late-zero.txt" (tuatara.defaults::directory-index-not-text index)))))
        (kill-buffers-visiting dir)))))

(define-test (state-and-files index-tree-forgets-in-one-pass)
  ;; the directories gone from one directory, and all under them, are taken out of the tree together
  (let ((tree (make-hash-table :test 'equal)))
    (dolist (path '("/r/" "/r/a/" "/r/a/x/" "/r/ab/" "/r/b/" "/r/b/y/z/" "/r/c/"))
      (setf (gethash path tree) t))
    (tuatara.defaults::index-tree-forget tree '("/r/a/" "/r/b/"))
    (is equal '("/r/" "/r/ab/" "/r/c/")
        (sort (loop for path being the hash-keys of tree collect path) #'string<))
    (tuatara.defaults::index-tree-forget tree '())
    (is = 3 (hash-table-count tree))))

(define-test (state-and-files walks-alike)
  ;; the walks list each directory once, as the index lists it: hidden names, backups and
  ;; links to directories left out, a directory's own kind known without looking again
  (with-test-directory (dir)
    (let ((root (tuatara.defaults::directory-name dir)))
      (put-file (merge-pathnames "a.txt" dir) "a")
      (put-file (merge-pathnames "a.txt~" dir) "backup")
      (sb-posix:mkdir (concatenate 'string root "sub [1]*") #o700)
      (put-file (sb-ext:parse-native-namestring (concatenate 'string root "sub [1]*/b.txt")) "b")
      (sb-posix:symlink (concatenate 'string root "sub [1]*") (concatenate 'string root "link"))
      (let ((entry (find "link" (tuatara.io:directory-entries root) :key #'first :test #'string=)))
        (is eq :directory (second entry))
        (is eq :symlink (fourth entry)))
      (is equal '(("a.txt" :regular) ("sub [1]*" :directory))
          (mapcar (lambda (entry) (subseq entry 0 2))
                  (tuatara.defaults::index-directory-entries (tuatara.defaults::list-index-directory root))))
      (is equal '("a.txt" "sub [1]*/b.txt") (mapcar #'cdr (tuatara.defaults::files-under root)))
      ;; kept read: walked from the index, the disk not listed again
      (let ((index (tuatara.defaults::make-directory-index root))
            (listed 0))
        (index-now index (tuatara.defaults::read-directory-index index :all (* 1024 1024) 4096))
        (sb-int:encapsulate 'tuatara.defaults::list-index-directory 'count-listings
                            (lambda (function &rest arguments) (incf listed) (apply function arguments)))
        (unwind-protect
             (let ((tuatara.defaults::*directory-indexes* (list index)))
               (is equal '("a.txt" "sub [1]*/b.txt") (mapcar #'cdr (tuatara.defaults::files-under root)))
               (is = 0 listed))
          (sb-int:unencapsulate 'tuatara.defaults::list-index-directory 'count-listings))))))

(defun count-git-processes (function)
  "Call FUNCTION, and return how many git processes it started."
  (let ((count 0))
    (sb-ext:without-package-locks
      (sb-int:encapsulate 'sb-ext:run-program 'count-git
                          (lambda (run program &rest arguments)
                            (when (equal (file-namestring program) "git") (incf count))
                            (apply run program arguments))))
    (unwind-protect (funcall function)
      (sb-ext:without-package-locks
        (sb-int:unencapsulate 'sb-ext:run-program 'count-git)))
    count))

(define-test (state-and-files git-only-in-repositories)
  ;; no git at all outside a repository: the gutter, rimu's column and RUN-GIT itself
  (let ((dir (uiop:ensure-directory-pathname (merge-pathnames (format nil "tuatara-no-repo-~36r/" (random (expt 36 8)))
                                                              (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (unwind-protect
         (let* ((native (tuatara.io:native dir))
                (file (tuatara.io:native (put-file (merge-pathnames "data.txt" dir) "data"))))
           (if (tuatara.git:repository-top native)
               (skip "the temporary directory is in a repository" (true t))
               (is = 0 (count-git-processes
                        (lambda ()
                          (false (tuatara.git:run-git native '("status")))
                          (false (tuatara.defaults::committed-text file))
                          (false (tuatara.defaults::committed-id file))
                          (false (tuatara.git::rimu-git-commits native '("data.txt"))))))))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(define-test (state-and-files git-once-a-visit)
  ;; in a repository: the gutter's look at a file asks git for the id of its text in HEAD, and reads
  ;; that text only the first time it meets that id: two git processes, then one; none on the
  ;; editor's thread
  (with-test-directory (dir)
    (let ((file (merge-pathnames "data.txt" dir)))
      (git dir "init" "-q")
      (git dir "config" "user.email" "t@example.com") (git dir "config" "user.name" "t")
      (git dir "config" "commit.gpgsign" "false")
      (put-file file (format nil "one~%two~%"))
      (git dir "add" "data.txt") (git dir "commit" "-q" "-m" "base")
      ;; trusted: a repository not trusted is read through a shadow, made by a git process of its own
      (trust-test-repository dir)
      (put-file file (format nil "one~%two~%three~%"))
      (let ((threads '()))
        (sb-int:encapsulate 'tuatara.git:run-git 'note-thread
                            (lambda (function &rest arguments)
                              (push sb-thread:*current-thread* threads)
                              (apply function arguments)))
        (unwind-protect
             (flet ((visit ()
                      (count-git-processes
                       (lambda ()
                         (multiple-value-bind (f editor) (vc-session "" file)
                           (declare (ignore editor))
                           (is string= "+ three" (tuatara.frontend.fake:fake-screen-line f 2))
                           (forget-file-buffers))))))
               (clrhash tuatara.defaults::**committed-lines**)
               ;; the version git is, asked once a session, asked before: not counted with the visit's
               (tuatara.git::git-has-lazy-fetch-option-p)
               (is = 2 (visit))
               (is = 1 (visit)))
          (sb-int:unencapsulate 'tuatara.git:run-git 'note-thread))
        (false (member sb-thread:*current-thread* threads))))))

(define-test (state-and-files logs-rotated-alike)
  ;; the debug log and the log of standard error: the one before kept aside, the new one
  ;; private from the start, neither put aside while another session writes to it
  (drain-debug-reports)
  (with-test-directory (dir)
    (let ((tuatara-user:*cache-directory* (tuatara.io:native (merge-pathnames "tuatara/" dir)))
          (debug-log (tuatara.io:native (merge-pathnames "debug.log" dir)))
          (stderr-log (tuatara.io:native (merge-pathnames "tuatara/stderr.log" dir))))
      (ensure-directories-exist (merge-pathnames "tuatara/" dir))
      (dolist (log (list debug-log stderr-log))
        (put-file (sb-ext:parse-native-namestring log) (format nil "a session before~%"))
        (sb-posix:chmod log #o644))
      (unwind-protect
           (progn
             (let ((tuatara.runtime:*debug-log-path* debug-log)
                   (tuatara.runtime::*debug-log-begun* nil))
               (tuatara.runtime:set-debug t)
               (tuatara.runtime:debug-report :test "this session")
               (tuatara.runtime:set-debug nil))
             (sb-posix:close (tuatara.io:session-log "a test"))
             (dolist (log (list debug-log stderr-log))
               (is string=
                   (format nil "a session before~%")
                   (file-text (sb-ext:parse-native-namestring (format nil "~a.1" log))))
               (false (search "a session before" (file-text (sb-ext:parse-native-namestring log))) "~a" log)
               (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat log))) "~a" log))
             ;; another session writing the log of standard error: written after, not put aside
             (let ((fd (sb-posix:open stderr-log sb-posix:o-rdonly)))
               (unwind-protect
                    (progn
                      (true (tuatara.runtime:lock-fd fd :shared t))
                      (sb-posix:close (tuatara.io:session-log "another test")))
                 (sb-posix:close fd)))
             (let ((text (file-text (sb-ext:parse-native-namestring stderr-log))))
               (true (search "a test, process" text) "~a" text)
               (true (search "another test, process" text) "~a" text))
             (is string=
                 (format nil "a session before~%")
                 (file-text (sb-ext:parse-native-namestring (format nil "~a.1" stderr-log)))))
        (drain-debug-reports)))))

(define-test (state-and-files odd-paths)
  ;; [ ] * ? and \ in names are only characters to the path helpers
  (is string= "/a/b [1]*/" (tuatara.io:parent-path "/a/b [1]*/c\\d?.txt"))
  (is string= "/a/" (tuatara.io:parent-path "/a/b [1]*/"))
  (is string= "/" (tuatara.io:parent-path "/x"))
  (is string= "/" (tuatara.io:parent-path "/"))
  (is string= "/a/b?/" (tuatara.io:parent-path (sb-ext:parse-native-namestring "/a/b?/c*.txt")))
  (is string= "~/odd [1]*/x"
      (tuatara.command:abbreviated-path (concatenate 'string (tuatara.io:home-directory) "odd [1]*/x")))
  (is string= "/elsewhere [2]" (tuatara.command:abbreviated-path "/elsewhere [2]"))
  ;; a path with a tab, a newline or a backslash in it stays one field of a line parted by tabs
  (let* ((odd (format nil "/a~cb/c~%d\\e~cf" #\Tab #\Return))
         (line (tuatara.defaults::escape-path odd)))
    (false (find #\Tab line))
    (false (find #\Newline line))
    (is string= odd (tuatara.defaults::unescape-path line)))
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (project (concatenate 'string root "odd [1]*?/"))
           (deep (concatenate 'string project "sub\\dir/")))
      (ensure-directories-exist (sb-ext:parse-native-namestring (concatenate 'string deep "x")))
      (put-file (sb-ext:parse-native-namestring (concatenate 'string project ".project")) "")
      (is string= project (tuatara.defaults::project-root deep))
      (unless (tuatara.git:repository-top root)
        (false (tuatara.git:repository-top deep)))
      (sb-posix:mkdir (concatenate 'string project ".git") #o700)
      (is string= project (tuatara.git:repository-top deep))
      (is string= project (tuatara.defaults::marked-directory deep '(".git")))
      ;; the home directory and / are never a project's root
      (false (tuatara.defaults::project-root (tuatara.io:home-directory)))
      (false (tuatara.defaults::project-root "/")))))

(define-test (state-and-files directories-chosen)
  ;; *cache-directory*, *state-directory* and *packages-directory* name directories of your own; one not
  ;; there is never made, its things kept in memory ($XDG_RUNTIME_DIR) instead and said
  (with-test-directory (dir)
    (let* ((chosen (namestring (merge-pathnames "chosen/" dir)))
           (gone (namestring (merge-pathnames "drive/state/" dir)))
           (memory (namestring (merge-pathnames "memory/" dir)))
           (old-memory (sb-posix:getenv "XDG_RUNTIME_DIR"))
           (tuatara.io::*directories-in-memory* '()))
      (ensure-directories-exist chosen)
      (ensure-directories-exist memory)
      (unwind-protect
           (progn
             (sb-posix:setenv "XDG_RUNTIME_DIR" memory 1)
             (let ((tuatara-user:*cache-directory* chosen))
               (is string= chosen (namestring (tuatara.io:cache-directory))))
             (let ((tuatara-user:*state-directory* gone))
               (is string= (format nil "~atuatara/state/" memory) (namestring (tuatara.io:state-directory)))
               (false (probe-file (merge-pathnames "drive/" dir)))
               (true (search "(*state-directory*) is not there: kept in memory"
                             (first (tuatara.io:directories-in-memory-words))))
               (true (tuatara.io:directory-in-memory-p 'tuatara-user:*state-directory*)))
             ;; the setting changed, that directory is no longer kept in memory nor said to be
             (false (tuatara.io:directory-in-memory-p 'tuatara-user:*state-directory*))
             (false (tuatara.io:directories-in-memory-words))
             (let ((tuatara-user:*packages-directory* chosen))
               (is string= chosen (tuatara.packages:packages-directory)))
             ;; unset, the standard places
             (true (search "tuatara/" (namestring (tuatara.io:state-directory)))))
        (if old-memory (sb-posix:setenv "XDG_RUNTIME_DIR" old-memory 1) (sb-posix:unsetenv "XDG_RUNTIME_DIR"))))))

(define-test (state-and-files path-helpers)
  ;; the one way of each: the directory paths share, a file: address, a directory
  ;; kept safe, a project's top found by a pattern, a glob, the buffer
  ;; visiting a file, a file holding octets, a size walk let go
  (is string= "/a/" (tuatara.defaults::paths-common-directory '("/a/b/c.txt" "/a/bc/d.txt" "/a/x")))
  (is string= "/a/b/" (tuatara.defaults::paths-common-directory '("/a/b/c.txt" "/a/b/sub/")))
  (is string= "/" (tuatara.defaults::paths-common-directory '("/a/x" "/b/y")))
  (is string= "/x"
      (tuatara.defaults::uri-path (format nil "file://~a/x" (machine-instance)) :hosts (list (machine-instance))))
  (false (tuatara.defaults::uri-path (format nil "file://~a/x" (machine-instance))))
  (is string= "/x" (tuatara.defaults::uri-path "FILE:///x"))
  (false (tuatara.defaults::uri-path "file://elsewhere/x" :hosts (list (machine-instance))))
  (true (some (lambda (glob) (tuatara.defaults::glob-match glob "src/a/b.js"))
              (tuatara.defaults::glob-alternatives "**/*.{ts,js}")))
  (false (tuatara.defaults::glob-match "**/*.{ts,js}" "src/a/b.js"))
  (true (tuatara.defaults::glob-match "a\\*b" "a*b"))
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (evidence (concatenate 'string root "evidence/"))
           (project (concatenate 'string root "solution/"))
           (deep (concatenate 'string project "src/deep/")))
      (ensure-directories-exist (sb-ext:parse-native-namestring (concatenate 'string evidence "x")))
      (ensure-directories-exist (sb-ext:parse-native-namestring (concatenate 'string deep "x")))
      (put-file (sb-ext:parse-native-namestring (concatenate 'string project "app.sln")) "")
      (let ((tuatara-user:*untrusted-directories* (list evidence)))
        (true (tuatara.defaults::untrusted-directory-of evidence))
        (true (tuatara.defaults::untrusted-directory-of (concatenate 'string evidence "inside.txt")))
        (false (tuatara.defaults::untrusted-directory-of project)))
      (is string= project (tuatara.defaults::marked-directory deep '("*.sln")))
      (false (tuatara.defaults::marked-directory deep '("*.csproj") :below-home t))
      (let ((file (concatenate 'string project "app.sln")))
        (true (tuatara.defaults::file-holds-p file (make-array 0 :element-type '(unsigned-byte 8))))
        (put-file (sb-ext:parse-native-namestring file) "same")
        (true (tuatara.defaults::file-holds-p file (tuatara.text:string-octets "same")))
        (false (tuatara.defaults::file-holds-p file (tuatara.text:string-octets "samE")))
        (false (tuatara.defaults::file-holds-p file (tuatara.text:string-octets "same and more")))
        (let ((buffer (tuatara.buffer:make-buffer "visiting app.sln")))
          (unwind-protect
               (progn (setf (tuatara.buffer:buffer-file buffer) (tuatara.io:expand-path file))
                      (is eq buffer (tuatara.defaults::buffer-visiting file))
                      (false (tuatara.defaults::buffer-visiting file :except buffer)))
            (tuatara.buffer:kill-buffer buffer))))
      (dotimes (i 70) (ensure-directories-exist (sb-ext:parse-native-namestring (format nil "~ad~d/x" root i))))
      (false (tuatara.io:tree-size root :wanted (constantly nil)))
      (true (tuatara.io:tree-size root :wanted (constantly t))))))

(define-test (state-and-files stream-octets-read-whole)
  ;; a program's output read in pieces as one vector: all of it, more than the limit refused,
  ;; stopped when asked, the same with its pieces wiped
  (with-test-directory (dir)
    (let* ((octets (let ((v (make-array 200000 :element-type '(unsigned-byte 8))))
                     (dotimes (i (length v) v) (setf (aref v i) (mod (* i 7) 256)))))
           (path (merge-pathnames "out.bin" dir)))
      (alexandria:write-byte-vector-into-file octets path)
      (flet ((read-it (&rest keys)
               (with-open-file (s path :element-type '(unsigned-byte 8))
                 (multiple-value-list (apply #'tuatara.io:read-stream-octets s keys)))))
        (destructuring-bind (read too-large cancelled &optional late) (read-it)
          (false late)
          (true (equalp octets read))
          (false too-large)
          (false cancelled))
        (true (equalp octets (first (read-it :wipe t :limit 200000))))
        (is equal '(nil t nil nil) (read-it :limit 1000 :wipe t))
        (destructuring-bind (read too-large cancelled &optional late) (read-it :cancel (list t))
          (false late)
          (is = 0 (length read))
          (false too-large)
          (true cancelled))))))

(define-test (state-and-files io-names-and-descriptors)
  ;; names cut to the octets a name may take, relative paths worked out, . and .., files
  ;; taken away when there, the nearest directory, an environment and a descriptor
  (let ((long (concatenate 'string (make-string 200 :initial-element (code-char #x416)) ".eml")))
    (true (<= (tuatara.text:string-octet-length (tuatara.io:fit-name long)) 255))
    (true (uiop:string-suffix-p (tuatara.io:fit-name long) (format nil "~c.eml" (code-char #x416))))
    (is string= "short.txt" (tuatara.io:fit-name "short.txt")))
  (is string= "../b" (tuatara.io:clean-path "a/../../b" :relative t))
  (is string= "" (tuatara.io:clean-path "a/.." :relative t))
  (is string= "/b" (tuatara.io:clean-path "/a/../../b"))
  (true (tuatara.io:dot-entry-name-p ".."))
  (true (tuatara.io:dot-entry-name-p (tuatara.text:string-octets ".")))
  (false (tuatara.io:dot-entry-name-p "..."))
  (with-test-directory (dir)
    (let ((file (put-file (merge-pathnames "gone.txt" dir) "x"))
          (native (uiop:native-namestring dir)))
      (true (tuatara.io:remove-file-if-there (uiop:native-namestring file)))
      (false (tuatara.io:remove-file-if-there (uiop:native-namestring file)))
      (is string= native (tuatara.io:nearest-directory native :including-self t))
      (is string= native (tuatara.io:nearest-directory (concatenate 'string native "not/there")))))
  (let ((environment (tuatara.io:environment-without '("HOME=") "TUATARA_TEST=1")))
    (is string= "TUATARA_TEST=1" (first environment))
    (false (find-if (lambda (s) (uiop:string-prefix-p "HOME=" s)) environment)))
  (let ((fd (tuatara.runtime:duplicate-fd 0 :lowest 20)))
    (unwind-protect (true (>= fd 20))
      (sb-posix:close fd))))

(define-test (state-and-files nul-separated-fields)
  ;; a program's -z output: each field before a NUL, empty ones between kept, raw bytes kept raw
  (flet ((fields (octets &rest keys) (apply #'tuatara.text:nul-fields (coerce octets 'tuatara.text:octets) keys)))
    (is equal '("M" "a b") (fields #(77 0 97 32 98 0)))
    (is equal '("M" "" "c") (fields #(77 0 0 99)))
    (is equal '() (fields #()))
    (is equal '("b") (fields #(97 0 98 0 99) :start 2 :end 4))
    (is equal (list (string (code-char #xDCFF))) (fields #(255 0)))))

(define-test (state-and-files path-one-file-name)
  ;; a path written as one name: %XX but for letters, digits and ._-; a long one shortened with a
  ;; number made from all of it, so that an index's cache of a deep directory can still be written
  (is equal '("%2Fa%20b%2Fc.txt" nil) (multiple-value-list (tuatara.io:path-file-name "/a b/c.txt")))
  (is = 2819150120103270219 (tuatara.text:string-hash "abc"))
  (let* ((root (format nil "/~a/" (make-string 400 :initial-element #\r)))
         (other (format nil "/~a/" (make-string 401 :initial-element #\r))))
    (multiple-value-bind (name shortened) (tuatara.io:path-file-name root)
      (true shortened)
      (true (<= (length (tuatara.text:string-octets name)) 255))
      (false (string= name (tuatara.io:path-file-name other))))
    (true (<= (length (tuatara.text:string-octets (tuatara.io:path-file-name root))) 255))
    (is string= (concatenate 'string (tuatara.defaults::auto-save-directory) (tuatara.io:path-file-name root))
        (tuatara.defaults::auto-save-path root))))

(define-test (state-and-files walk-directory-policies)
  ;; one walk of the directories under a directory: depth first or breadth first, links followed only
  ;; when asked, a depth and a number of directories at most, stopped when asked
  (with-test-directory (dir)
    (let ((root (tuatara.io:native dir)))
      (dolist (file '("a/x.txt" "a/deep/y.txt" "b/z.txt" ".h/w.txt"))
        (put-file (ensure-directories-exist (merge-pathnames file dir)) "x"))
      (sb-posix:symlink "a" (concatenate 'string root "link"))
      (flet ((entered (&rest keys)
               (let ((directories '()))
                 (apply #'tuatara.defaults::walk-directory root
                        (lambda (directory relative entry)
                          (declare (ignore directory))
                          (if entry (eq (second entry) :directory) (push relative directories)))
                        keys)
                 (nreverse directories))))
        (is equal '("" ".h/" "a/" "a/deep/" "b/") (entered))
        (is equal '("" ".h/" "a/" "b/" "a/deep/") (entered :breadth-first t))
        (is equal '("" ".h/" "a/" "a/deep/" "b/" "link/" "link/deep/") (entered :follow-links t))
        (is equal '("" ".h/" "a/" "b/") (entered :max-depth 1))
        (is equal '("" ".h/") (entered :limit 2))
        (is equal '() (entered :cancel (list t)))
        (false (tuatara.defaults::walk-directory root (constantly t) :limit 2))
        ;; a link to a directory above is not entered round and round
        (sb-posix:symlink ".." (concatenate 'string root "a/up"))
        (is equal '("" ".h/" "a/" "a/deep/" "b/" "link/" "link/deep/") (entered :follow-links t))
        (sb-posix:unlink (concatenate 'string root "a/up")))
      ;; the language servers' watch: nearest directories first, hidden ones left out, as many as allowed
      (let ((tuatara.lsp::*lsp-watched-most* 3))
        (multiple-value-bind (directories stamps) (tuatara.lsp::project-directories root)
          (is equal (list root (concatenate 'string root "a/") (concatenate 'string root "b/")) directories)
          (is eq :directory (gethash "deep" (gethash (concatenate 'string root "a/") stamps)))
          (true (gethash ".h" (gethash root stamps)))))
      ;; files under a directory keep their order, a directory's files in place among its directories
      (sb-posix:unlink (concatenate 'string root "link"))
      (is equal '("a/deep/y.txt" "a/x.txt" "b/z.txt")
          (mapcar #'cdr (tuatara.defaults::files-under root)))
      (is = 2 (tuatara.io:tree-size (concatenate 'string root "a/")))
      (is = 4 (tuatara.io:tree-size root)))))

(define-test (state-and-files gitignore-globs-end-quickly)
  ;; a .gitignore line planted to make the matcher step back for ever is matched at once
  (let ((rules (list (cons (tuatara.defaults::gitignore-rule "*a*a*a*a*a*a*a*a*c*b") "/top/")
                     (cons (tuatara.defaults::gitignore-rule "/**a**a**a**a**a**a**a**a**c**b") "/top/")))
        (name (format nil "~a~a" (make-string 60 :initial-element #\a) "b"))
        (start (thread-cpu-time)))
    (false (tuatara.defaults::gitignored-p rules name (concatenate 'string "/top/" name) nil))
    (true (< (- (thread-cpu-time) start) (/ internal-time-units-per-second 4))))
  ;; git's stars: * and ? within a directory's name, ** across directories, **/ none too
  (dolist (case '(("**/x" "x" t) ("**/x" "a/b/x" t) ("a/**/b" "a/b" t) ("a/**/b" "a/x/y/b" t) ("a/*" "a/b/c" nil)
                  ("a/*" "a/b" t) ("a/**" "a/b/c" t) ("a?b" "a/b" nil) ("*.o" "lib/x.o" nil) ("**.o" "lib/x.o" t)
                  ;; **/ takes whole directories only, never the start of a name
                  ("**/b" "xb" nil) ("a/**/b" "a/xb" nil) ("/c/**/evidence" "/c/xevidence" nil) ("**/foo" "barfoo" nil)
                  ("**/foo" "x/barfoo" nil) ("a/**/**/b" "a/x/b" t) ("**/a/**/b" "za/b" nil)))
    (destructuring-bind (glob path expected) case
      (is eq expected (tuatara.defaults::glob-match glob path) "glob-match ~s ~s" glob path)))
  (let ((rules (list (cons (tuatara.defaults::gitignore-rule "/build/*.o") "/top/")
                     (cons (tuatara.defaults::gitignore-rule "*.log") "/top/"))))
    (true (tuatara.defaults::gitignored-p rules "x.o" "/top/build/x.o" nil))
    (false (tuatara.defaults::gitignored-p rules "x.o" "/top/src/build/x.o" nil))
    (true (tuatara.defaults::gitignored-p rules "a.log" "/top/deep/a.log" nil)))
  ;; braces, one inside another too, and too many of them read as nothing
  (is equal '("a.ts" "a.js") (tuatara.defaults::glob-alternatives "a.{ts,js}"))
  (is equal '("ab" "acd" "ace") (tuatara.defaults::glob-alternatives "a{b,c{d,e}}"))
  (is equal '("[{]x") (tuatara.defaults::glob-alternatives "[{]x"))
  (false (tuatara.defaults::glob-alternatives "{a,b}{a,b}{a,b}{a,b}{a,b}{a,b}{a,b}{a,b}{a,b}")))

(define-test (state-and-files glob-class-negation-and-escapes)
  ;; one reading of a class for both globs: ^ negates as ! does, as git reads them, and a ] or a \
  ;; escaped inside a class is a member, written escaped in the regular expression
  (dolist (case '(("[^a]x" "bx" t) ("[^a]x" "ax" nil) ("[!a]x" "bx" t) ("[a\\]]x" "]x" t) ("[a\\]]x" "ax" t)
                  ("[a\\]]x" "bx" nil) ("[\\\\]x" "\\x" t) ("[\\\\]x" "ax" nil) ("[a^]x" "^x" t) ("[a-]x" "-x" t)
                  ("[[]x" "[x" t) ("[z-a]x" "mx" nil) ("[.]x" "ax" nil)))
    (destructuring-bind (glob name expected) case
      (is eq expected (tuatara.defaults::glob-match glob name) "glob-match ~s ~s" glob name)))
  (true (tuatara.defaults::glob-match "[^A-C]*" "d.txt" :test #'char-equal))
  (false (tuatara.defaults::glob-match "[^A-C]*" "b.txt" :test #'char-equal)))

(define-test (state-and-files numbers-read-without-reader)
  ;; numbers kept between sessions read as digits alone: never a symbol made, never anything run
  (is eql 0.5d0 (tuatara.defaults::session-number "0.500000"))
  (is eql 12 (tuatara.defaults::session-number "12"))
  (is eql 0.123456789012d0 (tuatara.defaults::session-number "0.123456789012"))
  (false (tuatara.defaults::session-number "1e3"))
  (false (tuatara.defaults::session-number "#.(+ 1 2)"))
  (is equal '("/tmp/a.pdf" 3 :width 1.25) (tuatara.defaults::parse-pdf-place-line "3 width 1.250 /tmp/a.pdf"))
  (let* ((*package* (find-package :tuatara.tests))
         (name (format nil "ZZPLACE~36r" (random (expt 36 8) (make-random-state t))))
         (entry (tuatara.defaults::parse-pdf-place-line (format nil "2 page ~a /tmp/b.pdf" (string-downcase name)))))
    (is eql 1 (fourth entry))
    (false (find-symbol name :tuatara.tests))
    (is eql 1 (fourth (tuatara.defaults::parse-pdf-place-line "2 page #.(error\"run\") /tmp/b.pdf")))))

(define-test (state-and-files unchanged-lists-looked-at-cheaply)
  ;; a list kept between sessions that nothing changed is looked at again
  ;; (as each edit asks whether its file's project is trusted) with its file
  ;; looked at only for a change, its name and directory not worked out
  ;; again: counted past the look at its file, whose name is as long as the
  ;; tests' temporary directory makes it
  (let* ((list tuatara.defaults::*trusted*)
         (file (tuatara.defaults::state-list-path list :known t)))
    (tuatara.defaults::state-list-entries list)
    (flet ((octets (function)
             (/ (nth-value 2 (tuatara.bench::measuring (dotimes (i 100) (funcall function)))) 100)))
      (let ((stamp (octets (lambda () (tuatara.defaults::state-file-stamp file))))
            (look (octets (lambda () (tuatara.defaults::state-list-entries list)))))
        (true (< (- look stamp) 256) "~,1f octets each time, ~,1f of them the file's stamp" look stamp)))))

(define-test (state-and-files lists-read-from-memory-look-for-their-drive)
  ;; while the state directory set is kept in memory for want of its drive,
  ;; a list's file is looked for each time it is read, to be read from the
  ;; drive once that is there
  (let ((list tuatara.defaults::*trusted*) (looks 0))
    (sb-int:encapsulate 'tuatara.io:state-directory 'counting
                        (lambda (function &rest arguments) (incf looks) (apply function arguments)))
    (unwind-protect
         (let ((tuatara.io::*directories-in-memory*
                 (list (list 'tuatara-user:*state-directory* "/nowhere/" (tuatara.io:state-directory)))))
           (setf looks 0)
           (tuatara.defaults::state-list-path list :known t)
           (tuatara.defaults::state-list-path list :known t)
           (is = 2 looks))
      (sb-int:unencapsulate 'tuatara.io:state-directory 'counting))))

(define-test (state-and-files state-list-path-made-once)
  ;; the file of a list asked for again, as an edit may each key, is the one worked out
  ;; before: nothing is made and no environment string read
  (with-fresh-state
    (let* ((list tuatara.defaults::*recent-files*)
           (path (tuatara.defaults::state-list-path list :known t)))
      (is string= path (tuatara.defaults::state-list-path list :known t))
      (is = 0 (let ((before (bytes-consed)))
                (dotimes (i 1000) (tuatara.defaults::state-list-path list :known t))
                (- (bytes-consed) before)))
      ;; the environment changed: worked out anew
      (with-test-directory (other)
        (sb-posix:setenv "XDG_STATE_HOME" (namestring other) 1)
        (tuatara.defaults::forget-state-paths)
        (false (string= path (tuatara.defaults::state-list-path list :known t)))))))

(define-test (state-and-files trust-asked-without-looking-at-files)
  ;; asking again whether a buffer is in a project you trust looks at no file and makes
  ;; nothing; a project trusted meanwhile, here or by another session, is noticed
  (with-fresh-state
    (with-test-directory (project)
      (ensure-directories-exist (merge-pathnames ".git/" project))
      (let* ((file (namestring (put-file (merge-pathnames "a.rs" project) "fn f() {}")))
             (buffer (tuatara.buffer:make-buffer "*trust asked*" :text ""))
             (stamps 0)
             (list tuatara.defaults::*trusted*)
             (tuatara-user:*untrusted-directories* (list (namestring project)))
             (real (tuatara.defaults::real-directory (tuatara.defaults::project-root (namestring project)))))
        (unwind-protect
             (progn
               (setf (tuatara.buffer:buffer-file buffer) file)
               (false (tuatara.defaults::buffer-in-trusted-project-p buffer))
               ;; only this thread's looks and the least of three measures count: the suite's other
               ;; threads look at files and make garbage of their own meanwhile
               (let ((me sb-thread:*current-thread*))
                 (sb-int:encapsulate 'tuatara.io:path-stamp 'trust-counted
                                     (lambda (function &rest arguments)
                                       (when (eq sb-thread:*current-thread* me) (incf stamps))
                                       (apply function arguments))))
               (unwind-protect
                    (is = 0 (loop repeat 3
                                  minimize (let ((before (bytes-consed)))
                                             (dotimes (i 1000) (tuatara.defaults::buffer-in-trusted-project-p buffer))
                                             (- (bytes-consed) before))))
                 (sb-int:unencapsulate 'tuatara.io:path-stamp 'trust-counted))
               (true (< stamps 4) "~d files looked at" stamps)
               ;; trusted here: at once
               (tuatara.defaults::state-list-put list (list real))
               (true (tuatara.defaults::buffer-in-trusted-project-p buffer))
               (tuatara.defaults::state-list-drop list (list real))
               (false (tuatara.defaults::buffer-in-trusted-project-p buffer))
               (tuatara.defaults::finish-state-writes)
               ;; trusted by another session: within a second or two
               (let ((other (another-session list)))
                 (tuatara.defaults::state-list-put other (list real))
                 (tuatara.defaults::write-state-list other))
               (true (loop repeat 40
                           thereis (tuatara.defaults::buffer-in-trusted-project-p buffer)
                           do (sleep 0.1))))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (state-and-files stale-session-keeps-other-sessions-lines)
  ;; two sessions that read one file: what the other added since stays, and what was taken out stays out
  (with-fresh-state
    (let* ((sample tuatara.packages::*fetched-packages*)
           (a (another-session sample))
           (b (another-session sample))
           (file (tuatara.defaults::state-list-path sample)))
      (flet ((entry (name commit) (list name commit nil t nil nil nil))
             (names () (mapcar #'first (tuatara.defaults::read-state-file sample file))))
        (tuatara.defaults::state-list-put a (list (entry "old one" "aaaaaaa")))
        (tuatara.defaults::write-state-list a)
        (tuatara.defaults::state-list-entries a)
        (tuatara.defaults::state-list-entries b)
        (tuatara.defaults::state-list-put b (list (entry "kitty" "bbbbbbb")))
        (tuatara.defaults::write-state-list b)
        (tuatara.defaults::state-list-put a (list (entry "other" "ccccccc")))
        (tuatara.defaults::write-state-list a)
        (true (member "kitty" (names) :test #'string=) "lost: ~s" (names))
        (tuatara.defaults::state-list-drop a '("old one"))
        (tuatara.defaults::write-state-list a)
        (tuatara.defaults::state-list-put b (list (entry "outlook" "ddddddd")))
        (tuatara.defaults::write-state-list b)
        (is equal '("outlook" "other" "kitty") (names))))))

(define-test (state-and-files files-past-the-limit-given)
  ;; the files past the most kept in memory are each given to be searched from the disk, none left out
  (with-test-directory (dir)
    (dolist (file '("a.txt" "b.txt" "c.txt")) (put-file (merge-pathnames file dir) "x"))
    (let ((past '()))
      (multiple-value-bind (files more)
          (tuatara.defaults::files-under (tuatara.io:native dir) :limit 2
                                                                 :past (lambda (path relative)
                                                                         (declare (ignore path))
                                                                         (push relative past)))
        (is = 2 (length files))
        (true more)
        (is equal '("c.txt") past)))))

(define-test (state-and-files git-config-read-by-section)
  ;; a key is read from its section only, names in any case, the last one counting
  (let ((octets (tuatara.text:string-octets (format nil "[user]~%excludesfile = no~%[Core]~%  ExcludesFile = \"~~/one\"~%~
                                                         [core]~%excludesfile=~~/two~%"))))
    (is string= "~/two" (tuatara.defaults::git-config-value octets "core" "excludesfile"))
    (false (tuatara.defaults::git-config-value octets "alias" "excludesfile"))))

(define-test (state-and-files paths-read-back-as-written)
  ;; a path written in a list kept between sessions reads back as it was, and a backslash that
  ;; escapes nothing, as a hand-edited line may hold, is kept as typed
  (let ((path (format nil "/a\\b~c~c~cc" #\Tab #\Newline #\Return)))
    (is string= path (tuatara.defaults::unescape-path (tuatara.defaults::escape-path path))))
  (is string= "C:\\x" (tuatara.defaults::unescape-path "C:\\x")))

(define-test (state-and-files tree-size-says-when-whole)
  ;; the sum of a directory tells, as its second value, whether every directory below was read: not when one of
  ;; them cannot be
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir))
           (closed (concatenate 'string root "sub/closed/")))
      (put-file (ensure-directories-exist (merge-pathnames "sub/deeper/b.txt" dir))
                (make-string 50 :initial-element #\b))
      (put-file (ensure-directories-exist (merge-pathnames "sub/closed/c.txt" dir)) "seven..")
      (put-file (merge-pathnames "sub/a.txt" dir) (make-string 100 :initial-element #\a))
      (is equal '(157 t) (multiple-value-list (tuatara.io:tree-size root)) "a walk that read everything")
      (sb-posix:chmod closed 0)
      (unwind-protect
           (is equal '(150 nil) (multiple-value-list (tuatara.io:tree-size root)) "a directory that cannot be read")
        (sb-posix:chmod closed #o755)))))

(define-test (state-and-files raw-byte-path-kept-whole)
  ;; a path whose name is not UTF-8 comes back from a list's file as it was written, not with ? in it
  (with-test-directory (dir)
    (let ((path (concatenate 'string "/cases/caf" (string (code-char #xDCE9)) "/"))
          (file (tuatara.io:native (merge-pathnames "kept" dir)))
          (list (tuatara.defaults::make-state-list "raw-bytes" 'tuatara.defaults::parse-absolute-path-line
                                                   'tuatara.defaults::escape-path nil :class :kept)))
      (tuatara.io:write-private-file file (format nil "~a~%" (tuatara.defaults::escape-path path)))
      (is equal (list path) (tuatara.defaults::read-state-file list file)))))

(define-test (state-and-files unwritable-change-kept)
  ;; a change whose file cannot be written stays in the list and waits to be written, never dropped
  (with-fresh-state
    (let ((list (another-session tuatara.defaults::*from-outside*)))
      (sb-int:encapsulate 'tuatara.io:write-private-file 'unwritable
                          (lambda (function &rest arguments)
                            (declare (ignore function arguments))
                            (error "No space left on device")))
      (unwind-protect
           (progn (tuatara.defaults::state-list-put list (list "/cases/kept-entry"))
                  (tuatara.defaults::write-state-list list))
        (sb-int:unencapsulate 'tuatara.io:write-private-file 'unwritable))
      (is equal '("/cases/kept-entry") (tuatara.defaults::state-list-entries list))
      (true (tuatara.defaults::state-list-pending list))
      (true (tuatara.defaults::write-state-list list))
      (is equal '("/cases/kept-entry")
          (tuatara.defaults::read-state-file list (tuatara.defaults::state-list-path list))))))

(define-test (state-and-files known-file-keeps-what-the-writer-put)
  ;; the writer finishing between the two locked steps of reading a known file: what it wrote is what is given
  (with-fresh-state
    (let ((list (another-session tuatara.defaults::*from-outside*)))
      (tuatara.defaults::state-list-put list (list "/cases/one"))
      (tuatara.defaults::write-state-list list)
      (is equal '("/cases/one") (tuatara.defaults::state-list-entries list))
      (setf (tuatara.defaults::state-list-shown list) nil)
      (sb-int:encapsulate 'tuatara.defaults::state-list-most 'writer-finishes
                          (lambda (function list)
                            (setf (tuatara.defaults::state-list-disk list) '("/cases/two" "/cases/one"))
                            (funcall function list)))
      (unwind-protect
           (is equal '("/cases/two" "/cases/one") (tuatara.defaults::state-list-entries list))
        (sb-int:unencapsulate 'tuatara.defaults::state-list-most 'writer-finishes)))))

(define-test (state-and-files stamp-taken-under-the-lock)
  ;; another session writing just after this one's write is seen here, not hidden behind its stamp
  (with-fresh-state
    (let* ((list (another-session tuatara.defaults::*from-outside*))
           (other (another-session tuatara.defaults::*from-outside*))
           (once nil))
      (tuatara.defaults::state-list-entries list)
      (sb-int:encapsulate 'tuatara.defaults::write-state-file 'other-writes-after
                          (lambda (function &rest arguments)
                            (multiple-value-prog1 (apply function arguments)
                              (unless once
                                (setf once t)
                                (sleep 0.01)
                                (tuatara.defaults::state-list-put other (list "/cases/other"))
                                (tuatara.defaults::write-state-list other)))))
      (unwind-protect
           (progn (tuatara.defaults::state-list-put list (list "/cases/mine"))
                  (tuatara.defaults::write-state-list list))
        (sb-int:unencapsulate 'tuatara.defaults::write-state-file 'other-writes-after))
      (true (member "/cases/other" (tuatara.defaults::state-list-entries list) :test #'equal)
            "~s" (tuatara.defaults::state-list-entries list)))))

(define-test (state-and-files bare-start-changes-go-with-its-directory)
  ;; what an editor started bare put in the lists goes with its directory as it stops: never tried again later,
  ;; nor said to be waiting for a directory that is gone
  (with-fresh-state
    (multiple-value-bind (directory lock) (tuatara.defaults::make-owned-directory "bare-state/")
      (let ((was tuatara-user:*state-directory*))
        (unwind-protect
             (progn
               (setf tuatara-user:*state-directory* directory
                     tuatara.defaults::*bare-state-directory* (cons directory lock))
               (tuatara.defaults::remember-file "/bare/one.txt")
               (tuatara.defaults::finish-state-writes)
               (false (probe-file directory) "its directory is gone with it")
               (false tuatara.defaults::*bare-state-directory*)
               (false (find-if (lambda (change) (uiop:string-prefix-p directory (car change)))
                               (tuatara.defaults::state-list-pending tuatara.defaults::*recent-files*))
                      "no change to a file in it waits"))
          (setf tuatara-user:*state-directory* was)
          (when tuatara.defaults::*bare-state-directory*
            (setf tuatara.defaults::*bare-state-directory* nil)
            (sb-posix:close lock)
            (ignore-errors (tuatara.io:delete-tree directory))))))))

;; a state list kept as a symbolic link (in a repository of settings) is written where the link leads, the
;; link kept
(define-test (state-and-files state-list-kept-as-a-link)
  (with-fresh-state
    (let* ((sample tuatara.packages::*fetched-packages*)
           (file (tuatara.defaults::state-list-path sample))
           (kept (concatenate 'string file ".kept")))
      (ensure-directories-exist file)
      (sb-posix:symlink kept file)
      (tuatara.defaults::state-list-put sample (list (list "kitty" "bbbbbbb" nil t nil nil nil)))
      (tuatara.defaults::write-state-list sample)
      (is eq :symlink (tuatara.io:path-kind file :follow nil))
      (true (search "kitty" (file-text kept))))))

;;; State journals: a file of lines in the state directory, each change a line added

(defun test-journal-path (directory)
  "The path of a state journal in DIRECTORY, a test's own."
  (namestring (merge-pathnames "journal" directory)))

(defun test-journal-settle (path)
  "Take in the jobs that end, a few seconds at most, until the writes to the state journal at PATH have settled."
  (loop repeat 500 until (tuatara:state-journal-settled path)
        do (sleep 0.01) (tuatara.runtime:take-in-jobs)))

(define-test (state-and-files state-journal-lines-added-and-read)
  (with-test-directory (dir)
    (let ((path (test-journal-path dir)))
      (false (tuatara:state-journal-lines path) "no journal, no lines")
      (true (tuatara:state-journal-append path (list "+	a" "+	b")))
      (is equal (list "+	a" "+	b") (tuatara:state-journal-lines path))
      (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat path))) "for you alone")
      ;; a last line cut short by a crash is not joined to the next one added
      (tuatara.io:append-to-file path "+	cut")
      (tuatara:state-journal-append path (list "+	c"))
      (is equal (list "+	a" "+	b" "+	cut" "+	c") (tuatara:state-journal-lines path))
      ;; the lines read under the lock decide those added
      (is = 1 (tuatara:state-journal-change path (lambda (lines) (list (format nil "n~d" (length lines))))))
      (is equal "n4" (car (last (tuatara:state-journal-lines path))))
      (is = 0 (tuatara:state-journal-change path (constantly nil))))))

(define-test (state-and-files state-journal-lines-without-line-ends)
  ;; every function takes and gives lines without their line ends, the journal's own written by them alone
  (with-test-directory (dir)
    (let ((path (test-journal-path dir)))
      (tuatara:state-journal-append path (list "+	a" "+	b"))
      (tuatara:state-journal-change path (lambda (lines) (declare (ignore lines)) (list "+	c")))
      (tuatara:state-journal-append path (list (tuatara:state-journal-meta-line "file" (list "x" 1))))
      (is string= (format nil "+	a~%+	b~%+	c~%@	file	x	1~%") (alexandria:read-file-into-string path))
      (true (tuatara:state-journal-compact path (lambda (lines) (declare (ignore lines)) (list "+	c")) :slack 0))
      (is string= (format nil "@	file	x	1~%+	c~%") (alexandria:read-file-into-string path)))))

(define-test (state-and-files state-journal-append-reads-last-octet)
  ;; a line added reads only the journal's last octet, never the whole journal, and still begins a line
  (with-test-directory (dir)
    (let ((path (test-journal-path dir)) (read-whole 0))
      (sb-int:encapsulate 'tuatara:file-text 'count-read
                          (lambda (function &rest arguments) (incf read-whole) (apply function arguments)))
      (unwind-protect
           (progn
             (tuatara:state-journal-append path (list "one"))
             (alexandria:write-string-into-file "cut short" path :if-exists :append)
             (tuatara:state-journal-append path (list "two"))
             (tuatara:state-journal-append path (list "three")))
        (sb-int:unencapsulate 'tuatara:file-text 'count-read))
      (is = 0 read-whole)
      (is string= (format nil "one~%cut short~%two~%three~%") (alexandria:read-file-into-string path)))))

;; any file by its lines: raw octets kept, the last line without its end told, a line across pieces, the longest held to
(define-test (state-and-files file-read-by-its-lines)
  (with-test-directory (dir)
    (let ((path (tuatara.io:native (merge-pathnames "lines" dir))) (long (make-string 90 :initial-element #\x)))
      (flet ((lines (&rest keys)
               (let ((lines '()))
                 (list (apply #'tuatara:map-file-lines (lambda (line ended) (push (cons line ended) lines)) path keys)
                       (reverse lines)))))
        (is equal '(nil ()) (lines :missing t))
        (fail (lines) 'tuatara.io:file-system-error)
        (alexandria:write-byte-vector-into-file
         (concatenate '(vector (unsigned-byte 8)) #(97 255 10 10) (tuatara.text:string-octets long) #(10 99 117 116)) path)
        (loop for piece in '(1 64 1000)
              do (is equal (list t (list (cons (format nil "a~a" (code-char #xDCFF)) t) '("" . t) (cons long t) '("cut")))
                     (lines :piece piece) "~d" piece)
                 (is equal '("a?" . t) (first (second (lines :piece piece :replacement #\?))))
                 (is = 4 (length (second (lines :piece piece :longest 90))))
                 (fail (lines :piece piece :longest 89) 'tuatara.io:file-system-error "~d" piece)
                 ;; passed over, once, and read on
                 (let* ((passed 0) (count (lambda () (incf passed))))
                   (is equal '("" . t) (second (second (lines :piece piece :longest 89 :too-long count))))
                   (is equal '("cut") (third (second (lines :piece piece :longest 89 :too-long #'list))) "~d" piece)
                   (is = 1 passed "~d" piece)
                   ;; the last line too, with no line end
                   (is equal '(t (("" . t))) (lines :piece piece :longest 1 :too-long count) "~d" piece)
                   (is = 4 passed "~d" piece)))
        (true (typep (car (third (second (lines :base t)))) 'simple-base-string))))))

;; a journal is read and written a piece at a time, never held whole as text: a line longer than a piece, one
;; cut short at its end and octets that are not UTF-8 read as before
(define-test (state-and-files state-journal-read-and-written-in-pieces)
  (with-test-directory (dir)
    (let ((path (test-journal-path dir)) (whole 0) (writes 0) (seen '())
          (long (make-string 300 :initial-element #\x)))
      (false (tuatara.defaults::map-state-journal-lines (lambda (line) (push line seen)) path) "no journal")
      (false seen)
      (sb-int:encapsulate 'tuatara:file-text 'count-read
                          (lambda (function &rest arguments) (incf whole) (apply function arguments)))
      (sb-int:encapsulate 'tuatara.io:write-octets 'count-writes
                          (lambda (function &rest arguments) (incf writes) (apply function arguments)))
      (unwind-protect
           (let ((tuatara.defaults::*state-journal-piece* 64))
             (true (tuatara:state-journal-append path (list "+	first" long)))
             (true (tuatara:state-journal-append
                    path (lambda (give) (dotimes (i 100) (funcall give (format nil "+	~d" i))))))
             (true (< 5 writes) "~d writes" writes)
             ;; an empty line, a line with an octet not UTF-8, a last line cut short
             (alexandria:write-byte-vector-into-file
              (coerce #(10 43 9 255 10 10 99 117 116) '(vector (unsigned-byte 8))) path :if-exists :append)
             (let ((lines (tuatara:state-journal-lines path)))
               (is equal (append (list "+	first" long) (loop for i below 100 collect (format nil "+	~d" i))
                                 (list "+	?" "cut"))
                   lines)
               (true (tuatara.defaults::map-state-journal-lines (lambda (line) (push line seen)) path))
               (is equal lines (reverse seen))))
        (sb-int:unencapsulate 'tuatara:file-text 'count-read)
        (sb-int:unencapsulate 'tuatara.io:write-octets 'count-writes))
      (is = 0 whole "the journal read whole"))))

;; lines kept in the background may be made as they are written, by a function giving them a line at a time
(define-test (state-and-files state-journal-lines-made-as-written)
  (with-test-directory (dir)
    (let ((path (test-journal-path dir)) (made-on nil))
      ;; the first write waits for the lock while the others are asked for, so they follow it together
      (tuatara.io:call-with-state-lock
       path (lambda ()
              (tuatara:keep-state-journal-lines path (list "+	a"))
              (tuatara:keep-state-journal-lines path (lambda (give)
                                                        (setf made-on sb-thread:*current-thread*)
                                                        (funcall give "+	b")
                                                        (funcall give "+	c")))
              (tuatara:keep-state-journal-lines path (list "+	d")
                                                :base (constantly (lambda (give) (funcall give "base"))))))
      (test-journal-settle path)
      (is equal '("+	a" "base" "+	b" "+	c" "+	d") (tuatara:state-journal-lines path))
      (true made-on)
      (isnt eq sb-thread:*current-thread* made-on "made on the job's thread"))))

(define-test (state-and-files state-journal-meta-latest-holds)
  (let ((lines (list (tuatara:state-journal-meta-line "file" (list "a.log" 10))
                     "+	1"
                     (tuatara:state-journal-meta-line "file" (list (format nil "b~c.log" #\Tab) 20))
                     (format nil "@~cmailbox~cother" #\Tab #\Tab)
                     (format nil "@~cfile~conly-one" #\Tab #\Tab))))
    (is equal (format nil "@~cfile~ca.log~c10" #\Tab #\Tab #\Tab)
        (tuatara:state-journal-meta-line "file" (list "a.log" 10)))
    ;; a tab in a field is no field apart: ONE-LINE makes it a space
    (is equal '("b .log" "20") (tuatara:state-journal-meta lines "file" 2))
    (is equal '("other") (tuatara:state-journal-meta lines "mailbox" 1))
    (false (tuatara:state-journal-meta lines "colour" 1))))

(define-test (state-and-files state-journal-compacted-once-long)
  (with-test-directory (dir)
    (let ((path (test-journal-path dir))
          (live (lambda (lines) (remove-if (lambda (line) (char= (char line 0) #\@)) (last lines 1)))))
      (tuatara:state-journal-append path (list (tuatara:state-journal-meta-line "file" (list "old" 1))))
      (tuatara:state-journal-append path (loop for i below 10 collect (format nil "+~c~d" #\Tab i)))
      (tuatara:state-journal-append path (list (tuatara:state-journal-meta-line "file" (list "new" 2))))
      (tuatara:state-journal-append path (list "+	last"))
      (false (tuatara:state-journal-compact path live :slack 20) "short enough: left as it is")
      (is = 13 (length (tuatara:state-journal-lines path)))
      (true (tuatara:state-journal-compact path live :slack 2))
      (is equal (list (format nil "@~cfile~cnew~c2" #\Tab #\Tab #\Tab) "+	last") (tuatara:state-journal-lines path)))))

(define-test (state-and-files state-journal-changed-and-compacted-in-pieces)
  ;; with PIECES, change and compaction are given the journal a line at a time and may give their
  ;; lines as a function of GIVE: neither the journal nor what is written is held whole
  (with-test-directory (dir)
    (let ((path (test-journal-path dir)) (lists 0))
      (tuatara:state-journal-append path (list (tuatara:state-journal-meta-line "file" (list "x" 1))))
      (tuatara:state-journal-append path (loop for i below 30 collect (format nil "+~c~d" #\Tab i)))
      (sb-int:encapsulate 'tuatara:state-journal-lines 'counted
                          (lambda (function &rest arguments) (incf lists) (apply function arguments)))
      (unwind-protect
           (progn
             (is = 2 (tuatara:state-journal-change
                      path (lambda (map)
                             (let ((seen 0))
                               (funcall map (lambda (line) (declare (ignore line)) (incf seen)))
                               (lambda (give) (funcall give (format nil "n~d" seen)) (funcall give "+	end"))))
                      :pieces t))
             (false (tuatara:state-journal-compact
                     path (lambda (map) (funcall map #'identity) (values (list "+	end") 1)) :pieces t :slack 40)
                    "short enough: left as it is")
             (true (tuatara:state-journal-compact
                    path (lambda (map)
                           (let ((last nil))
                             (funcall map (lambda (line) (setf last line)))
                             (values (lambda (give) (funcall give last)) 1)))
                    :pieces t :slack 2))
             (is = 0 lists "no journal held whole"))
        (sb-int:unencapsulate 'tuatara:state-journal-lines 'counted))
      (is string= (format nil "@	file	x	1~%+	end~%") (alexandria:read-file-into-string path)))))

(define-test (state-and-files state-journal-change-all-or-nothing)
  ;; a change written in many pieces that fails part way leaves the journal as it was, so that
  ;; neither half a change nor its base lines written twice is replayed
  (with-test-directory (dir)
    (let ((path (test-journal-path dir)) (tuatara.defaults::*state-journal-piece* 64))
      (tuatara:state-journal-append path (list "+	a" "+	b"))
      (let ((before (alexandria:read-file-into-string path)))
        (handler-case
            (tuatara:state-journal-append path (lambda (give)
                                                 (dotimes (i 100) (funcall give (format nil "+	line ~d" i)))
                                                 (error "made up")))
          (error () nil))
        (is string= before (alexandria:read-file-into-string path))
        (true (tuatara:state-journal-append path (list "+	c")))
        (is equal (list "+	a" "+	b" "+	c") (tuatara:state-journal-lines path))))))

(define-test (state-and-files state-journal-change-reads-what-it-found)
  ;; a change in pieces whose lines, given as they are written, are read from the journal itself
  ;; reads only what the journal held when it was opened, never its own lines
  (with-test-directory (dir)
    (let ((path (test-journal-path dir)) (tuatara.defaults::*state-journal-piece* 64) (given 0))
      (tuatara:state-journal-append path (loop for i below 20 collect (format nil "+	~d" i)))
      (tuatara:state-journal-change
       path (lambda (map)
              (lambda (give)
                (block copying
                  (funcall map (lambda (line)
                                 (when (> (incf given) 100) (return-from copying))
                                 (funcall give line))))))
       :pieces t)
      (is = 20 given)
      (is = 40 (length (tuatara:state-journal-lines path))))))

(define-test (state-and-files state-journal-lines-kept-in-the-background)
  (with-test-directory (dir)
    (let ((path (test-journal-path dir)) (failed '()) (metas 0))
      (flet ((keep (lines)
               (tuatara:keep-state-journal-lines
                path lines
                :meta (lambda () (incf metas) (tuatara:state-journal-meta-line "file" (list metas)))
                :on-failure (lambda (words) (push words failed)))))
        (is eql 0 (tuatara:state-journal-settled path) "nothing written yet")
        ;; lines asked for while a write runs follow it, in order
        (keep (list "+	1"))
        (keep (list "+	2"))
        (test-journal-settle path)
        (is equal '("+	1" "+	2")
            (remove-if (lambda (line) (char= (char line 0) #\@)) (tuatara:state-journal-lines path)))
        (is equal (list (format nil "~d" metas))
            (tuatara:state-journal-meta (tuatara:state-journal-lines path) "file" 1))
        (false failed)
        ;; the count of writes ended tells that something was written since
        (let ((before (tuatara:state-journal-settled path)))
          (true (integerp before))
          (tuatara.io:call-with-state-lock
           path (lambda ()
                  (keep (list "+	3"))
                  (false (tuatara:state-journal-settled path) "a write waits for the lock")))
          (test-journal-settle path)
          (true (> (tuatara:state-journal-settled path) before)))
        ;; a write ended but not yet taken in counts as one written since
        (let ((before (tuatara:state-journal-settled path)))
          (keep (list "+	4"))
          (loop repeat 500 while (some #'tuatara.runtime:job-running-p (tuatara.runtime:jobs-of nil)) do (sleep 0.01))
          (isnt eql before (tuatara:state-journal-settled path))
          (test-journal-settle path))
        ;; a journal whose lock another holds: said through ON-FAILURE
        (tuatara.io:call-with-state-lock
         path (lambda ()
                (let ((tuatara.defaults::*state-journal-lock-wait* 0.2))
                  (keep (list "+	5"))
                  (test-journal-settle path))))
        (is = 1 (length failed))
        (true (search "held by another session" (first failed)))))))

(define-test (state-and-files state-journal-base-kept-until-written)
  ;; the base lines go first in every write until one carrying them is kept: a change asked for after the first
  ;; write failed, but before its failure was taken in, carries them too
  (with-test-directory (dir)
    (let ((path (test-journal-path dir)) (failed '()) (based 0))
      (tuatara.io:call-with-state-lock
       path (lambda ()
              (let ((tuatara.defaults::*state-journal-lock-wait* 0.2))
                (tuatara:keep-state-journal-lines path (list "+	1")
                                                  :base (lambda () (incf based) (list "+	beside"))
                                                  :on-failure (lambda (words) (push words failed)))
                (loop repeat 500 while (some #'tuatara.runtime:job-running-p (tuatara.runtime:jobs-of nil))
                      do (sleep 0.01)))))
      (false failed "the failure is not taken in yet")
      (tuatara:keep-state-journal-lines path (list "+	2") :on-failure (lambda (words) (push words failed)))
      (test-journal-settle path)
      (is = 1 (length failed))
      (is equal '("+	beside" "+	2") (tuatara:state-journal-lines path))
      ;; once written, they are not put first again
      (tuatara:keep-state-journal-lines path (list "+	3"))
      (test-journal-settle path)
      (is equal '("+	beside" "+	2" "+	3") (tuatara:state-journal-lines path))
      (is = 2 based))))

(define-test (state-and-files state-journal-forgotten-after-the-write-under-way)
  ;; forgetting drops the lines waiting, lets the write under way end, then deletes the journal under its lock
  (with-test-directory (dir)
    (let ((path (test-journal-path dir)) (told :none))
      (tuatara:state-journal-append path (list "+	old"))
      (tuatara.io:call-with-state-lock
       path (lambda ()
              (tuatara:keep-state-journal-lines path (list "+	under way"))
              (tuatara:keep-state-journal-lines path (list "+	waiting"))
              (tuatara:forget-state-journal path nil (lambda (gone) (setf told gone)))
              (false (tuatara:state-journal-settled path))))
      (test-journal-settle path)
      (is eq t told)
      (false (probe-file path) "the journal is gone")
      (true (probe-file (concatenate 'string path ".lock")) "its lock stays")
      ;; lines asked for afterwards make a new journal
      (tuatara:keep-state-journal-lines path (list "+	new"))
      (test-journal-settle path)
      (is equal '("+	new") (tuatara:state-journal-lines path)))))

(define-test (state-and-files state-journal-forgotten-twice-tells-each)
  ;; a second forgetting asked for while the first waits tells each caller of its own
  (with-test-directory (dir)
    (let ((path (test-journal-path dir)) (first :none) (second :none))
      (tuatara:state-journal-append path (list "+	old"))
      (tuatara.io:call-with-state-lock
       path (lambda ()
              (tuatara:forget-state-journal path nil (lambda (gone) (setf first gone)))
              (tuatara:forget-state-journal path nil (lambda (gone) (setf second gone)))))
      (test-journal-settle path)
      (is eq t first)
      (is eq t second)
      (false (probe-file path)))))

(define-test (state-and-files state-journal-job-not-waited-for-on-kill)
  ;; killing a buffer whose lines wait for a journal's lock does not wait for the write
  (with-test-directory (dir)
    (let ((path (test-journal-path dir))
          (buffer (tuatara.buffer:make-buffer "journal job killed")))
      (tuatara.io:call-with-state-lock
       path (lambda ()
              (let ((tuatara.defaults::*state-journal-lock-wait* 3))
                (tuatara:keep-state-journal-lines path (list "+	1") :buffer buffer))
              (let ((start (get-internal-real-time)))
                (tuatara.defaults::settle-jobs buffer)
                ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
                (true (< (- (get-internal-real-time) start) (* 1/2 internal-time-units-per-second)))
                (false (tuatara.buffer:buffer-lent-p buffer)))))
      (test-journal-settle path)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (state-and-files new-file-target-refused-in-words)
  (with-test-directory (dir)
    (let ((directory (namestring dir)))
      (is equal (list directory "notes.colours")
          (multiple-value-list (tuatara:new-file-target (concatenate 'string directory "notes") "written"
                                                        :type "colours")))
      (is equal (list directory "notes.colours")
          (multiple-value-list (tuatara:new-file-target (concatenate 'string directory "notes.colours") "written"
                                                        :type "colours")))
      (true (search "not a directory"
                    (nth-value 1 (tuatara:new-file-target (concatenate 'string directory "none/x") "written"))))
      (true (search "nothing written" (nth-value 1 (tuatara:new-file-target nil "written"))))
      (let ((tuatara-user:*evidence-directories* (list directory)))
        (false (tuatara:new-file-target (concatenate 'string directory "x") "written") "evidence: refused")))))

(defun test-sum-later (path &rest keys)
  "Sum the file at PATH with FILE-SHA256-LATER (KEYS given to it) and take the job in: the sum, and the words
saying why there is none."
  (let ((got nil))
    (apply #'tuatara:file-sha256-later nil path (lambda (sum &optional words) (setf got (list sum words))) keys)
    (loop repeat 500 until got do (sleep 0.01) (tuatara.runtime:take-in-jobs))
    (values-list got)))

(define-test (state-and-files file-sum-made-later-and-kept)
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "kea.txt" dir))) (read 0))
      (alexandria:write-string-into-file "kea" path)
      (sb-int:encapsulate 'tuatara:file-sha256 'counted
                          (lambda (function &rest arguments) (incf read) (apply function arguments)))
      (setf tuatara.defaults::*file-sum-settled-seconds* 0)
      (unwind-protect
           (flet ((sum () (test-sum-later path)))
             (is equal (tuatara:octets-sha256 (tuatara.text:string-octets "kea")) (sum))
             ;; unchanged: the sum kept is given, the file not read again
             (is equal (tuatara:octets-sha256 (tuatara.text:string-octets "kea")) (sum))
             (is = 1 read)
             (is equal (tuatara:octets-sha256 (tuatara.text:string-octets "kea"))
                 (tuatara:known-file-sha256 (tuatara.io:path-stamp path)))
             ;; changed: summed again
             (alexandria:write-string-into-file "kaka" path :if-exists :supersede)
             (is equal (tuatara:octets-sha256 (tuatara.text:string-octets "kaka")) (sum))
             (is = 2 read)
             ;; written again at the same size and given back its modification time: summed again
             (let ((times (concatenate 'string path ".times")))
               (uiop:run-program (list "touch" "-r" path times))
               (sleep 0.05)
               (alexandria:write-string-into-file "kiwi" path :if-exists :overwrite)
               (uiop:run-program (list "touch" "-r" times path)))
             (is equal (tuatara:octets-sha256 (tuatara.text:string-octets "kiwi")) (sum))
             (is = 3 read)
             (false (tuatara:known-file-sha256 (tuatara.io:path-stamp (concatenate 'string path ".times"))))
             ;; no file there: NIL, said
             (multiple-value-bind (sum words) (test-sum-later (concatenate 'string path ".gone"))
               (false sum)
               (true (search "not a regular file" words) "~a" words)))
        (setf tuatara.defaults::*file-sum-settled-seconds* 2)
        (sb-int:unencapsulate 'tuatara:file-sha256 'counted)))))

(define-test (state-and-files file-sum-made-off-the-editor-thread)
  ;; asking for a sum looks at no file on the thread that asks: a mount that no longer answers holds nothing up
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "mount.txt" dir)))
          (here (sb-thread:thread-name sb-thread:*current-thread*))
          (looked '()))
      (alexandria:write-string-into-file "on a mount" path)
      (dolist (name '(tuatara.io:path-stamp tuatara.io:open-for-reading))
        (sb-int:encapsulate name 'thread
                            (lambda (function &rest arguments)
                              (push (sb-thread:thread-name sb-thread:*current-thread*) looked)
                              (apply function arguments))))
      (unwind-protect
           (progn (tuatara:file-sha256-later nil path (lambda (sum &optional words) (declare (ignore sum words))))
                  (false (member here looked :test #'equal) "~s" looked))
        (dolist (name '(tuatara.io:path-stamp tuatara.io:open-for-reading)) (sb-int:unencapsulate name 'thread)))
      (true (test-sum-later path)))))

(define-test (state-and-files file-sum-refused-for-a-file-changed-since-read)
  ;; with AS-READ, a file changed on disk since the buffer read it is not summed for the buffer's text
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "read.txt" dir))) (got nil))
      (alexandria:write-string-into-file "as read" path)
      (let ((buffer (tuatara.io:visit-file path)))
        (unwind-protect
             (progn
               (alexandria:write-string-into-file "changed" path :if-exists :supersede)
               (tuatara:file-sha256-later buffer path (lambda (sum &optional words) (setf got (list sum words)))
                                          :as-read t)
               (loop repeat 500 until got do (sleep 0.01) (tuatara.runtime:take-in-jobs))
               (false (first got))
               (true (search "changed on disk" (second got)) "~s" got))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (state-and-files sha256-told-apart)
  (true (tuatara:sha256-hex-p (make-string 64 :initial-element #\a)))
  (false (tuatara:sha256-hex-p (make-string 64 :initial-element #\A)))
  (false (tuatara:sha256-hex-p (make-string 63 :initial-element #\a)))
  (false (tuatara:sha256-hex-p 42)))

(define-test (state-and-files work-done-later)
  ;; the work's result reaches the function waiting for it; a failure reaches the other, in words
  (let ((got '()))
    (tuatara:work-later nil "adding" (lambda () (+ 1 2)) (lambda (n) (push n got)))
    (tuatara:work-later nil "failing" (lambda () (error "no room")) (lambda (n) (push n got))
                        :failed (lambda (words) (push words got)))
    (loop repeat 500 until (= 2 (length got)) do (sleep 0.01) (tuatara.runtime:take-in-jobs))
    (true (member 3 got))
    (true (find-if (lambda (x) (and (stringp x) (search "no room" x))) got) "~s" got)))

(define-test (state-and-files work-not-done-in-words)
  ;; work that failed or was stopped is told of in one sentence, a name in it as it is written
  (flet ((told (work &optional stop)
           (let* ((got nil)
                  (job (tuatara:work-later nil "reading /ssh:Box:/A.jpg" work #'identity
                                           :failed (lambda (words) (setf got words)))))
             (when stop (tuatara.runtime:job-stop job))
             (loop repeat 500 until got do (sleep 0.01) (tuatara.runtime:take-in-jobs))
             got)))
    (is equal "Reading /ssh:Box:/A.jpg was not done: no room" (told (lambda () (error "no room"))))
    (is equal "Reading /ssh:Box:/A.jpg was stopped"
        (told (lambda () (loop (tuatara.runtime:job-check-stop) (sleep 0.01))) t))))

(define-test (state-and-files work-later-finally-after-a-killed-buffer)
  ;; what the work took is let go of even when its buffer was killed before its result came in
  (let* ((buffer (tuatara.buffer:make-buffer "*later*"))
         (calls '())
         (job (tuatara:work-later buffer "adding" (lambda () 3) (lambda (n) (push n calls))
                                  :finally (lambda () (push :finally calls)))))
    (loop repeat 500 while (eq (tuatara.runtime:job-status job) :running) do (sleep 0.01))
    (tuatara.buffer:kill-buffer buffer)
    (loop repeat 500 until calls do (sleep 0.01) (tuatara.runtime:take-in-jobs))
    (is equal '(:finally) calls)))

(define-test (state-and-files copied-out-files-read-as-data)
  (with-test-directory (dir)
    (flet ((file (name text) (let ((path (namestring (merge-pathnames name dir))))
                               (alexandria:write-string-into-file text path) path)))
      (let ((text (tuatara:copied-out-text "# tuatara-test 1" '(("sha256" . "abc") ("file" . "a	b.log"))
                                           '("+	1" "-	2"))))
        (is string= (format nil "# tuatara-test 1~%# sha256 abc~%# file a b.log~%+	1~%-	2~%") text)
        (multiple-value-bind (fields lines) (tuatara:read-copied-out-file (file "plain" text) "# tuatara-test 1")
          (is equal '(("sha256" . "abc") ("file" . "a b.log")) fields)
          (is equal '("+	1" "-	2") lines))
        ;; saved with carriage returns: read the same
        (multiple-value-bind (fields lines)
            (tuatara:read-copied-out-file
             (file "crlf" (cl-ppcre:regex-replace-all (string #\Newline) text (coerce '(#\Return #\Newline) 'string)))
             "# tuatara-test 1")
          (is equal "abc" (cdr (assoc "sha256" fields :test #'string=)))
          (is equal '("+	1" "-	2") lines)))
      ;; refused in words: another heading, too many lines, too large, a link, a directory, a FIFO, nothing there
      (flet ((refused (path &rest keys)
               (multiple-value-bind (fields words) (apply #'tuatara:read-copied-out-file path "# tuatara-test 1" keys)
                 (false fields)
                 words)))
        (true (search "not a file of" (refused (file "other" (format nil "# other 1~%")))))
        (true (search "lines" (refused (file "lines" (format nil "# tuatara-test 1~%~%~%~%")) :most-lines 2)))
        (true (search "more than" (refused (file "big" (format nil "# tuatara-test 1~%+	1~%")) :most-octets 4)))
        (sb-posix:symlink (namestring (merge-pathnames "plain" dir)) (namestring (merge-pathnames "link" dir)))
        (true (search "symbolic link" (refused (namestring (merge-pathnames "link" dir)))))
        (let ((directory (namestring (ensure-directories-exist (merge-pathnames "d/" dir)))))
          (true (search "not a regular file" (refused (string-right-trim "/" directory)))))
        (sb-posix:mkfifo (namestring (merge-pathnames "fifo" dir)) #o600)
        (true (search "not a regular file" (refused (namestring (merge-pathnames "fifo" dir)))))
        (true (search "not there" (refused (namestring (merge-pathnames "gone" dir)))))))))

(define-test (state-and-files copied-out-only-where-it-may-be)
  ;; a file copied out may go beside the file it is about, or one open in a safe visit; never in a directory set
  ;; as evidence, nor over a file
  (with-test-directory (dir)
    (let* ((case (namestring (ensure-directories-exist (merge-pathnames "case/" dir))))
           (evidence (namestring (ensure-directories-exist (merge-pathnames "evidence/" dir))))
           (seized (concatenate 'string case "seized.log"))
           (said '())
           (was tuatara-user:*evidence-directories*))
      (alexandria:write-string-into-file "y" seized)
      (let ((buffer (tuatara.io:visit-file seized :safe t)))
        ;; set, not bound: the file is written on a thread of its own
        (setf tuatara-user:*evidence-directories* (list evidence))
        (unwind-protect
             (flet ((copy (path)
                      (tuatara:copy-out-later nil path (lambda () "text") :then (lambda (words) (push words said)))
                      (loop repeat 500 while (tuatara.runtime:jobs-of nil)
                            do (sleep 0.01) (tuatara.runtime:take-in-jobs))
                      (first said)))
               (true (search "Written to" (copy (concatenate 'string case "colours"))))
               (true (search "nothing written" (copy (concatenate 'string evidence "colours"))))
               (true (search "Written to" (copy (concatenate 'string case "colours"))))
               (is equal '("colours" "colours (2)" "seized.log")
                   (sort (mapcar #'first (tuatara.io:directory-entries case)) #'string<))
               (is equal '() (tuatara.io:directory-entries evidence)))
          (setf tuatara-user:*evidence-directories* was)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (state-and-files file-octets-shown-told)
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "own.txt" dir))))
      (alexandria:write-string-into-file "own" path)
      (let ((buffer (tuatara.io:visit-file path)))
        (unwind-protect
             (progn (true (tuatara:file-octets-shown-p buffer))
                    (setf (tuatara.buffer:buffer-local buffer :encrypted) t)
                    (true (search "decrypted" (nth-value 1 (tuatara:file-octets-shown-p buffer)))))
          (tuatara.buffer:kill-buffer buffer)))
      (with-test-buffer (b "*no file*" :text "x")
        (true (search "no file" (nth-value 1 (tuatara:file-octets-shown-p b)))))
      (with-test-buffer (b "*made*" :text "x" :file path)
        (true (search "view" (nth-value 1 (tuatara:file-octets-shown-p b))))))))

(define-test (state-and-files copy-stopped-before-it-begins)
  ;; a copy asked to stop before it begins copies nothing and leaves no file, where the file system could clone
  ;; the file at once (btrfs, XFS) too
  (with-test-directory (dir)
    (let ((from (namestring (merge-pathnames "from.pst" dir)))
          (to (namestring (ensure-directories-exist (merge-pathnames "to/" dir)))))
      (alexandria:write-byte-vector-into-file (make-array (* 3 1024 1024) :element-type '(unsigned-byte 8)) from)
      (false (tuatara:copy-to-free-name from to "copy.pst" :cancel (list t)))
      (is equal '() (tuatara.io:directory-entries to)))))

(define-test (state-and-files file-sum-kept-when-the-file-stood-still)
  ;; a sum made of a file unchanged while it was summed is kept for the session, by whoever made it
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "still.txt" dir)))
          (tuatara.defaults::*file-sum-settled-seconds* 0))
      (alexandria:write-string-into-file "still" path)
      (false (tuatara:known-file-sha256 (tuatara.io:path-stamp path)))
      (is equal (tuatara:file-sha256 path) (tuatara:known-file-sha256 (tuatara.io:path-stamp path)))
      ;; changed since: not given
      (alexandria:write-string-into-file "moved" path :if-exists :supersede)
      (false (tuatara:known-file-sha256 (tuatara.io:path-stamp path))))))

(define-test (state-and-files file-sum-not-kept-for-a-file-just-changed)
  ;; a file changed within the last seconds may change again unseen, so its sum is made afresh next time
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "fresh.txt" dir))))
      (alexandria:write-string-into-file "fresh" path)
      (true (tuatara:file-sha256 path))
      (false (tuatara:known-file-sha256 (tuatara.io:path-stamp path))))))

(define-test (state-and-files file-sums-kept-within-bounds)
  ;; the sums kept for the session are let go when there are as many as the bound
  (with-test-directory (dir)
    (let ((tuatara.defaults::*file-sum-settled-seconds* 0)
          (tuatara.defaults::*file-sums-kept* 2))
      (clrhash tuatara.defaults::*file-sums*)
      (dotimes (i 5)
        (let ((path (namestring (merge-pathnames (format nil "f~d.txt" i) dir))))
          (alexandria:write-string-into-file (format nil "~d" i) path)
          (tuatara:file-sha256 path)))
      (true (<= (hash-table-count tuatara.defaults::*file-sums*) 2)))))

(define-test (state-and-files file-text-not-through-a-link)
  ;; with :follow nil a link is refused, however it came there
  (with-test-directory (dir)
    (let ((target (namestring (merge-pathnames "target" dir))) (link (namestring (merge-pathnames "link" dir))))
      (alexandria:write-string-into-file "secret" target)
      (sb-posix:symlink target link)
      (is string= "secret" (tuatara:file-text link))
      (fail (tuatara:file-text link :follow nil) 'tuatara:file-system-error))))

(define-test (state-and-files copied-out-not-where-a-link-leads)
  ;; a directory that is a link to one set as evidence is refused as that one is
  (with-test-directory (dir)
    (let* ((evidence (namestring (ensure-directories-exist (merge-pathnames "evidence/" dir))))
           (link (namestring (merge-pathnames "shortcut" dir)))
           (said nil)
           (was tuatara-user:*evidence-directories*))
      (sb-posix:symlink (string-right-trim "/" evidence) link)
      (setf tuatara-user:*evidence-directories* (list evidence))
      (unwind-protect
           (progn
             (tuatara:copy-out-later nil (concatenate 'string link "/colours") (lambda () "text")
                                     :then (lambda (words) (setf said words)))
             (loop repeat 500 until said do (sleep 0.01) (tuatara.runtime:take-in-jobs)))
        (setf tuatara-user:*evidence-directories* was))
      (true (search "nothing written" said) "~a" said)
      (is equal '() (tuatara.io:directory-entries evidence)))))

(define-test (state-and-files kept-lines-from-the-journal-or-beside)
  ;; the journal when it has lines, else the file beside, when it is for this very file
  (with-test-directory (dir)
    (let* ((journal (namestring (merge-pathnames "journal" dir)))
           (beside (namestring (merge-pathnames "file.log.kept" dir)))
           (sum (make-string 64 :initial-element #\a)))
      (alexandria:write-string-into-file
       (tuatara:copied-out-text "# tuatara-test 1" (list (cons "sha256" sum) (cons "mode" "yes")) '("+	b")) beside)
      (multiple-value-bind (lines source note fields)
          (tuatara:state-journal-or-beside journal beside "# tuatara-test 1" sum)
        (is equal '("+	b") lines)
        (is eq :beside source)
        (false note)
        (is equal "yes" (cdr (assoc "mode" fields :test #'string=))))
      (multiple-value-bind (lines source note)
          (tuatara:state-journal-or-beside journal beside "# tuatara-test 1" (make-string 64 :initial-element #\b))
        (false lines) (false source)
        (true (search "another version" note)))
      ;; a file beside without fields was read, but is for no known version
      (let ((bare (namestring (merge-pathnames "bare.log.kept" dir))))
        (alexandria:write-string-into-file (tuatara:copied-out-text "# tuatara-test 1" '() '("+	b")) bare)
        (multiple-value-bind (lines source note) (tuatara:state-journal-or-beside journal bare "# tuatara-test 1" sum)
          (false lines) (false source)
          (true (search "another version" note))))
      (tuatara:state-journal-append journal '("+	j"))
      (multiple-value-bind (lines source) (tuatara:state-journal-or-beside journal beside "# tuatara-test 1" sum)
        (is equal '("+	j") lines)
        (is eq :state source))
      (multiple-value-bind (lines source note)
          (tuatara:state-journal-or-beside (concatenate 'string journal ".none") (concatenate 'string beside ".none")
                                           "# tuatara-test 1" sum)
        (false lines) (false source) (false note)))))

(define-test (state-and-files lists-follow-files-renamed)
  ;; a file renamed, open or not, and those in a directory renamed, keep their line among the recent files, the
  ;; place point was at and their bookmarks; a name that only begins as the directory's does is another
  (with-fresh-state
    (with-test-directory (dir)
      (let ((root (tuatara.io:native dir)) (tuatara-user:*remember-places* t))
        (flet ((under (name) (concatenate 'string root name)))
          (dolist (name '("a/m.txt" "a/deep/n.txt" "ab/o.txt"))
            (ensure-directories-exist (under name))
            (put-file (under name) "text"))
          (dolist (name '("ab/o.txt" "a/deep/n.txt" "a/m.txt"))
            (tuatara.defaults::remember-file (under name))
            (tuatara.defaults::state-list-put tuatara.defaults::*saved-places* (list (cons (under name) 3)))
            (tuatara.defaults::state-list-put tuatara.defaults::*bookmarks*
                                              (list (tuatara.defaults::bookmark-record name (under name) 2 "xt" '("c") nil))))
          (tuatara.defaults::rename-path-following (under "a") (under "c") :tell nil)
          (is equal (mapcar #'under '("c/m.txt" "c/deep/n.txt" "ab/o.txt"))
              (mapcar #'car (tuatara.defaults::read-recent-files)))
          (is equal (list (cons (under "c/m.txt") 3) (cons (under "c/deep/n.txt") 3) (cons (under "ab/o.txt") 3))
              (tuatara.defaults::state-list-entries tuatara.defaults::*saved-places*))
          (is equal (list (list "a/m.txt" (under "c/m.txt") 2 "xt" '("c") nil)
                          (list "a/deep/n.txt" (under "c/deep/n.txt") 2 "xt" '("c") nil)
                          (list "ab/o.txt" (under "ab/o.txt") 2 "xt" '("c") nil))
              (tuatara.defaults::state-list-entries tuatara.defaults::*bookmarks*))
          (tuatara.defaults::rename-path-following (under "ab/o.txt") (under "p.txt") :tell nil)
          (is equal (mapcar #'under '("p.txt" "c/m.txt" "c/deep/n.txt"))
              (mapcar #'car (tuatara.defaults::read-recent-files)))
          (is string= (under "p.txt") (tuatara.defaults::bookmark-path (tuatara.defaults::find-bookmark "ab/o.txt"))))))))

(define-test (state-and-files names-read-without-examining)
  ;; the first thing marked as from outside, and a directory holding a name a pattern matches, are told by the
  ;; names alone; no more names are read than are looked at
  (with-test-directory (dir)
    (let ((root (tuatara.io:native dir)) (examined 0))
      (dotimes (n 20) (put-file (merge-pathnames (format nil "f~d.txt" n) dir) ""))
      (put-file (merge-pathnames "kea.sln" dir) "")
      (is = 4 (length (tuatara.io:directory-names root :limit 4)))
      (is = 21 (length (tuatara.io:directory-names root :limit 30)))
      (is = 21 (length (tuatara.io:directory-names root)))
      (sb-int:encapsulate 'tuatara.io:directory-entries 'counted
                          (lambda (function &rest arguments) (incf examined) (apply function arguments)))
      (unwind-protect
           (let ((tuatara.defaults::*origin-marked-entries-looked-at* 3))
             (is equal root (tuatara.defaults::origin-marked-entry root))
             (is equal root (tuatara.defaults::marked-directory root '("*.sln")))
             (is = 0 examined))
        (sb-int:unencapsulate 'tuatara.io:directory-entries 'counted)))))

(define-test (state-and-files untrusted-after-a-rename)
  ;; a file renamed out of a directory of untrusted files stays untrusted, and so does one remembered where no mark
  ;; could be written, itself renamed or the directory it is in
  (with-fresh-state
    (with-test-directory (dir)
      (let* ((root (tuatara.io:native dir))
             (tuatara-user:*untrusted-directories* (list (concatenate 'string root "incoming/"))))
        (flet ((under (name) (concatenate 'string root name))
               (renamed (from to)
                 (tuatara.defaults::rename-path-following from to :tell nil)))
          (dolist (name '("incoming/a.txt" "mine/b.txt" "mine/c.txt"))
            (ensure-directories-exist (under name))
            (put-file (under name) "text"))
          (renamed (under "incoming/a.txt") (under "a.txt"))
          (true (tuatara.defaults::untrusted-path-p (under "a.txt")))
          (sb-int:encapsulate 'tuatara.io:set-path-xattr 'none
                              (lambda (function &rest arguments) (declare (ignore function arguments)) nil))
          (unwind-protect
               (progn
                 (tuatara.defaults::mark-from-outside (under "mine/b.txt") "/elsewhere/b.txt")
                 (true (tuatara.defaults::untrusted-path-p (under "mine/b.txt")))
                 (renamed (under "mine") (under "yours"))
                 (true (tuatara.defaults::untrusted-path-p (under "yours/b.txt")))
                 (false (tuatara.defaults::untrusted-path-p (under "yours/c.txt")))
                 (renamed (under "yours/b.txt") (under "yours/d.txt"))
                 (true (tuatara.defaults::untrusted-path-p (under "yours/d.txt"))))
            (sb-int:unencapsulate 'tuatara.io:set-path-xattr 'none)))))))

(define-test (state-and-files rename-refused-marks-nothing)
  ;; a rename out of a directory of untrusted files that fails leaves what was already at its new name as it was
  (with-fresh-state
    (with-test-directory (dir)
      (let* ((root (tuatara.io:native dir))
             (tuatara-user:*untrusted-directories* (list (concatenate 'string root "incoming/"))))
        (flet ((under (name) (concatenate 'string root name)))
          (dolist (name '("incoming/f.txt" "mine/g.txt"))
            (ensure-directories-exist (under name))
            (put-file (under name) "text"))
          (ensure-directories-exist (under "mine/d/"))
          (dolist (to '("mine/g.txt" "mine/d"))
            (ignore-errors (tuatara.defaults::rename-path-following (under "incoming/f.txt") (under to) :tell nil))
            (true (probe-file (under "incoming/f.txt")))
            (false (tuatara.io:path-xattr-p (under to) tuatara.defaults::*origin-mark*) "~a" to)
            (false (tuatara.io:path-xattr-p (under "incoming/f.txt") tuatara.defaults::*origin-mark*) "~a" to)
            (is equal '() (tuatara.defaults::state-list-entries tuatara.defaults::*from-outside*))
            (false (tuatara.defaults::source-untrusted-p (under to)) "~a" to)))))))

(define-test (state-and-files directories-of-a-wrong-name-told-once)
  ;; 0.90.40 to 0.90.74 wrote beside a home whose name holds [, *, ? or \\, in one with backslashes: what is there
  ;; still is named as the editor starts, with the directory used now, and nothing is moved, there or here
  (with-test-directory (dir)
    (let* ((root (tuatara.io:native dir)) (here (concatenate 'string root "cfg[1]")) (settings "tuatara/init.lisp")
           (former (concatenate 'string root "cfg\\[1]/")))
      (labels ((told ()
                 (let ((tuatara.command:*tick-functions* (list 'tuatara.defaults::former-directories-notice)))
                   (with-messages-said (said)
                     (is eq nil (tuatara.defaults::former-directories-notice nil))
                     (is equal '() tuatara.command:*tick-functions*)
                     (said))))
               (settings-in (home) (sb-ext:parse-native-namestring (concatenate 'string home settings)))
               (write-settings (home text)
                 (tuatara.io:make-directory home)
                 (tuatara.io:make-directory (concatenate 'string home "tuatara"))
                 (put-file (settings-in home) text)))
        (with-environment-variable ("XDG_CONFIG_HOME" here)
          (with-environment-variable ("XDG_DATA_HOME" here)
            (is string= "" (told))
            (write-settings former "before")
            (write-settings (concatenate 'string here "/") "now")
            (tuatara.io:make-directory (concatenate 'string former "Trash"))
            (is equal (loop for name in '("tuatara/" "tuatara/" "Trash/")
                            collect (cons (concatenate 'string former name) (concatenate 'string here "/" name)))
                (tuatara.io:former-directories))
            (let ((said (told)))
              (is = 1 (count #\Newline said))
              ;; where to read it whole stands before the names, which are cut off in a narrow echo area
              (true (> 80 (or (search "says where)" said) 80)) "~a" said)
              (dolist (name '("tuatara/" "Trash/"))
                (true (search (concatenate 'string former name " instead of " here "/" name) said) "~a" said)))
            (is string= "before" (uiop:read-file-string (settings-in former)))
            (is string= "now" (uiop:read-file-string (settings-in (concatenate 'string here "/")))))
          ;; with a slash after it the name was read right
          (with-environment-variable ("XDG_CONFIG_HOME" (concatenate 'string here "/"))
            (is equal '() (tuatara.io:former-directories))))))))
