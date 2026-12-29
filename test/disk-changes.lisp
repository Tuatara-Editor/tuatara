;;;; test/disk-changes.lisp --- Files changed on disk: noticed at once, followed, read again in place.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test files-changed-on-disk
  :description "The watcher hears of changes through inotify, not by looking every few seconds, and not of the editor's own saves. A file that only grew has just the new part added (tail -f). A file read again keeps point on the same text. With *reload-changed-files* or M-x follow-file buffers keep up by themselves. Many files changed at once make one message.")

(defun append-on-disk (path text)
  "Append TEXT (a string, or octets) to the file at PATH, as a program writing a log does."
  (let ((fd (sb-posix:open (namestring path) (logior sb-posix:o-wronly sb-posix:o-append))))
    (unwind-protect (tuatara.io:write-octets fd (if (stringp text) (to-octets text) (coerce text 'tuatara.text:octets)))
      (sb-posix:close fd))))

(defun inotify-descriptors ()
  "How many file descriptors of this process are inotify instances."
  (count-if (lambda (link) (and link (search "inotify" link)))
            (mapcar (lambda (path) (ignore-errors (sb-posix:readlink (namestring path))))
                    (directory "/proc/self/fd/*" :resolve-symlinks nil))))

(defun watcher-has-inotify-p ()
  "True when the watcher, started when needed, is told of changes by inotify; NIL when no instance is left for it. One
that was given none, there being none then, is ended first and started anew, to ask again. An error when there is one to
be had and the watcher has none all the same: what the tests are there to see."
  (labels ((hears-p ()
             (tuatara.io::send-watcher (list :watch tuatara.io::*watched*))
             (wait-until (lambda () (plusp (inotify-descriptors))) 1/2))
           (hears-anew-p ()
             ;; it asks again by itself only after a minute
             (let ((watcher tuatara.io::*watcher*))
               (sb-thread:terminate-thread watcher)
               (sb-thread:join-thread watcher :default nil)
               (hears-p))))
    (or (hears-p)
        ;; other programs may take and give back the last ones as this looks, so several watchers are asked
        (dotimes (n 5 (error "An inotify instance is to be had, and the watcher has none"))
          (cond ((hears-anew-p) (return t))
                ((not (inotify-to-be-had-p)) (return nil)))))))

(defmacro with-polling-every ((seconds) &body body)
  "Run BODY with the watcher polling the files it has no watch for every
SECONDS; the watcher is told of no file afterwards."
  `(let ((old tuatara.io:*poll-interval*))
     (setf tuatara.io:*poll-interval* ,seconds)
     (unwind-protect (progn ,@body)
       (setf tuatara.io:*poll-interval* old)
       (tuatara.io:watch-files '()))))

(defmacro with-slow-polling (&body body)
  "Run BODY with the watcher polling only every thousand seconds, so that what
it notices it was told of by inotify; the watcher is told of no file afterwards."
  `(with-polling-every (1000) ,@body))

(defmacro with-changes-noticed (&body body)
  "Run BODY, which waits for the watcher to notice changes: told of them by inotify alone (WITH-SLOW-POLLING), or, where
no instance is left for this account, by looking many times a second."
  `(let ((polled (not (watcher-has-inotify-p))))
     (with-slow-polling
       (when polled (setf tuatara.io:*poll-interval* 1/20))
       ,@body)))

(defmacro with-changes-told-by-inotify (&body body)
  "Run BODY as WITH-SLOW-POLLING does; when no inotify instance is left for this account, its tests are skipped, and it
is said why."
  `(if (watcher-has-inotify-p)
       (with-slow-polling ,@body)
       (skip "no inotify instance is left for this account" (true nil))))

(defun wait-for-looks (&optional (seconds 3))
  "Take in the watcher's news until some comes, at most SECONDS: the buffers
whose state changed, and those whose file changed again."
  (let ((changed nil) (again nil))
    (wait-until (lambda () (multiple-value-setq (changed again) (tuatara.io:take-file-looks)) (or changed again))
                seconds)
    (values changed again)))

(defmacro with-wakes-noted ((named) &body body)
  "Run BODY with NAMED a list, newest first, of what each wake of the editor
named: a list of buffers, NIL for none, T for any (HOST-WAKE)."
  `(let ((,named '()))
     (sb-int:encapsulate 'tuatara.runtime:host-wake 'noted
                         (lambda (function host &optional (buffers t) ranges)
                           (push buffers ,named)
                           (funcall function host buffers ranges)))
     (unwind-protect (progn ,@body)
       (sb-int:unencapsulate 'tuatara.runtime:host-wake 'noted))))

(define-test (files-changed-on-disk wake-names-the-buffers)
  ;; a file changed has the editor paint the frames showing its buffer alone
  (with-polling-every (1/10)
    (with-test-directory (dir)
      (let ((path (put-file (merge-pathnames "named.csv" dir) (format nil "a,b~%"))))
        (with-visited (b path)
          (with-wakes-noted (named)
            (tuatara.io:watch-files (list b))
            (sleep 1/5)
            (append-on-disk path (format nil "1,2~%"))
            (true (wait-until (lambda () (member (list b) named :test #'equal)) 10) "~s" named)
            (false (member t named))))))))

(define-test (files-changed-on-disk wake-for-a-directory-names-no-buffer)
  ;; a listed directory changed has no frame painted for it: its list, read again, is a text that changed
  (with-polling-every (1/10)
    (with-test-directory (dir)
      (let ((listed (namestring dir)))
        (unwind-protect
             (progn
               (tuatara.io:watch-directories (list (list (list listed))))
               (directory-news-within 0.5)
               (with-wakes-noted (named)
                 (put-file (merge-pathnames "new.txt" dir) "x")
                 (true (wait-until (lambda () named) 10))
                 (true (member listed (tuatara.io:take-directory-news) :test #'string=))
                 (true (every #'null named) "~s" named)))
          (tuatara.io:watch-directories '()))))))

(define-test (files-changed-on-disk told-by-inotify)
  (with-changes-told-by-inotify
    (with-test-directory (dir)
      (let ((path (put-file (merge-pathnames "watched.csv" dir) (format nil "a,b~%1,2~%"))))
        (with-visited (b path)
          (tuatara.io:watch-files (list b))
          (sleep 0.2)                           ; the watch begins; the first look finds nothing new
          (false (tuatara.io:take-file-looks))
          (let ((start (monotonic-seconds)))
            (replace-by-rename path (format nil "a,b~%3,4~%"))
            (is equal (list b) (wait-for-looks))
            (true (< (- (monotonic-seconds) start) (* 1/2 (machine-slowdown)))))
          (is eq :changed (tuatara.io:file-disk-state b))
          ;; changed again: reported as such, the state staying
          (rewrite-in-place path (format nil "a,b~%5,6~%"))
          (multiple-value-bind (changed again) (wait-for-looks)
            (false changed)
            (is equal (list b) again))
          ;; deleted
          (delete-file path)
          (is equal (list b) (wait-for-looks))
          (is eq :deleted (tuatara.io:file-disk-state b)))))))

(define-test (files-changed-on-disk looked-at-twice-is-one-change)
  ;; buffers whose files changed, looked at twice before that is taken in, are changed, not grown as well
  (with-test-directory (dir)
    (let ((buffers (loop for name in '("a" "b" "c")
                         collect (tuatara.io:visit-file (put-file (merge-pathnames name dir) "x")))))
      (unwind-protect
           (progn
             (dolist (buffer buffers) (replace-by-rename (tuatara.buffer:buffer-file buffer) "changed"))
             (dotimes (k 2)
               (sb-concurrency:send-message
                tuatara.io::*look-results*
                (cons :news (loop for buffer in buffers
                                  for path = (tuatara.buffer:buffer-file buffer)
                                  collect (list buffer path (tuatara.io:buffer-file-stamp buffer)
                                                (tuatara.io:path-stamp path))))))
             (multiple-value-bind (changed again) (tuatara.io:take-file-looks)
               (is equal buffers changed)
               (is equal '() again)))
        (mapc #'tuatara.buffer:kill-buffer buffers)))))

(define-test (files-changed-on-disk own-saves-are-quiet)
  (with-changes-noticed
    (with-test-directory (dir)
      (let ((path (put-file (merge-pathnames "mine.txt" dir) "one")))
        (with-visited (b path)
          (tuatara.io:watch-files (list b))
          (sleep 0.1)
          (tuatara.buffer:buffer-insert b 3 " two")
          (save-buffer-file b)
          (tuatara.io:watch-files (list b))
          (false (wait-for-looks 1/2))
          (is eq nil (tuatara.io:file-disk-state b))
          ;; a change after the save is still heard of
          (replace-by-rename path "theirs")
          (is equal (list b) (wait-for-looks)))))))

(define-test (files-changed-on-disk growth-of-a-file-with-two-names-leaves-its-access-time)
  ;; a file with another name may be evidence under it: following it as it grows changes its access time no more
  ;; than visiting it does
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "linked.log" dir) (format nil "one~%"))))
      (sb-posix:link (namestring path) (namestring (merge-pathnames "other.log" dir)))
      (sb-posix:utime (namestring path) 1000 (- (get-universal-time) 100000))
      (with-visited (b path)
        (is = 1000 (atime-of path) "visited")
        (append-on-disk path (format nil "two~%"))
        (is = 4 (tuatara.io:append-from-disk b))
        (is = 1000 (atime-of path) "followed")))))

(define-test (files-changed-on-disk large-growth-copied-once)
  ;; a file grown by much more than the tail kept is followed, its new tail
  ;; taken from what it grew by without copying all of that again
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "big.log" dir) (format nil "start~%")))
          (grown (format nil "~{line ~d~%~}" (loop for i below 200000 collect i))))
      (with-visited (b path)
        (append-on-disk path grown)
        (let* ((tuatara.io::*append-at-once-most* (length grown))
               (before (bytes-consed))
               (added (tuatara.io:append-from-disk b))
               (made (- (bytes-consed) before)))
          (is = (length grown) added)
          (true (< made (* 5/2 added)) "~:d octets made for ~:d added" made added))
        (is string= (subseq grown (- (length grown) tuatara.io::+tail-sample+))
            (tuatara.text:octets-string (tuatara.buffer:buffer-local b :file-tail)))
        (append-on-disk path (format nil "end~%"))
        (is = 4 (tuatara.io:append-from-disk b))
        (is string= (format nil "start~%~aend~%" grown) (tuatara.buffer:buffer-string b))))))

(define-test (files-changed-on-disk growth-without-a-thread-closes-its-file)
  ;; growth to be read in the background with no thread to be had for it: nothing is said to be
  ;; read, and the file is not left open
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "no-thread.log" dir) (format nil "start~%"))))
      (with-visited (b path)
        (flet ((open-on-it ()
                 (count-if (lambda (link) (and link (search "no-thread.log" link)))
                           (mapcar (lambda (fd) (ignore-errors (sb-posix:readlink (namestring fd))))
                                   (directory "/proc/self/fd/*" :resolve-symlinks nil)))))
          (let ((tuatara.io::*append-at-once-most* 2)
                (open (open-on-it)))
            (append-on-disk path (format nil "grown~%"))
            (sb-int:encapsulate 'tuatara.runtime:make-guarded-thread 'none
                                (lambda (original &rest arguments)
                                  (declare (ignore original arguments))
                                  (error "Could not create new OS thread.")))
            (unwind-protect (false (tuatara.io:append-from-disk b))
              (sb-int:unencapsulate 'tuatara.runtime:make-guarded-thread 'none))
            (is = open (open-on-it))
            (tuatara.runtime:take-in-jobs)))))))

(define-test (files-changed-on-disk large-growth-read-in-the-background)
  ;; growth larger than is read at once is read in the background: nothing waits on it, and it is added, once,
  ;; when the job is taken in; asked again meanwhile, nothing more is started
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "burst.log" dir) (format nil "start~%")))
          (grown (format nil "~{line ~d~%~}" (loop for i below 1000 collect i))))
      (with-visited (b path)
        (let ((tuatara.io::*append-at-once-most* 100))
          (append-on-disk path grown)
          (is = (length grown) (tuatara.io:append-from-disk b))
          (is string= (format nil "start~%") (tuatara.buffer:buffer-string b))
          (is = (length grown) (tuatara.io:append-from-disk b))
          (let ((job (tuatara.buffer:buffer-local b :appending)))
            (true (wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 10))
            (tuatara.runtime:take-in-jobs (lambda (other) (eq other job))))
          (is string= (format nil "start~%~a" grown) (tuatara.buffer:buffer-string b))
          (false (tuatara.buffer:buffer-modified-p b))
          (is eq nil (tuatara.io:check-file b))
          ;; read while the buffer was read again: not added
          (append-on-disk path grown)
          (is = (length grown) (tuatara.io:append-from-disk b))
          (let ((job (tuatara.buffer:buffer-local b :appending)))
            (true (wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 10))
            (tuatara.io:revert-buffer-file b)
            (tuatara.runtime:take-in-jobs (lambda (other) (eq other job))))
          (is string= (format nil "start~%~a~a" grown grown) (tuatara.buffer:buffer-string b)))))))

(define-test (files-changed-on-disk appended)
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "app.log" dir) (format nil "one~%two~%"))))
      (with-visited (b path)
        (setf (tuatara.buffer:buffer-point b) (tuatara.buffer:buffer-size b))
        (append-on-disk path (format nil "three~%"))
        (is = 6 (tuatara.io:append-from-disk b))
        (is string= (format nil "one~%two~%three~%") (tuatara.buffer:buffer-string b))
        (is = (tuatara.buffer:buffer-size b) (tuatara.buffer:buffer-point b)) ; point follows the end
        (false (tuatara.buffer:buffer-modified-p b))
        (is eq nil (tuatara.io:check-file b))
        ;; nothing new: nothing done
        (false (tuatara.io:append-from-disk b))
        ;; appends one after another undo together
        (append-on-disk path (format nil "four~%"))
        (tuatara.io:append-from-disk b)
        (tuatara.buffer:buffer-undo b)
        (is string= (format nil "one~%two~%") (tuatara.buffer:buffer-string b))
        (true (tuatara.buffer:buffer-modified-p b))
        (tuatara.buffer:buffer-redo b)
        (false (tuatara.buffer:buffer-modified-p b))
        ;; changes of the buffer's own stay, the new part added after them
        (tuatara.buffer:buffer-insert b 0 "# ")
        (setf (tuatara.buffer:buffer-point b) 0)
        (append-on-disk path (format nil "five~%"))
        (is = 5 (tuatara.io:append-from-disk b))
        (is string= (format nil "# one~%two~%three~%four~%five~%") (tuatara.buffer:buffer-string b))
        (is = 0 (tuatara.buffer:buffer-point b))
        (true (tuatara.buffer:buffer-modified-p b))
        ;; saved, then grown: the save's end is what is recognised
        (save-buffer-file b)
        (append-on-disk path (format nil "six~%"))
        (is = 4 (tuatara.io:append-from-disk b))
        ;; not grown but rewritten: not an append
        (rewrite-in-place path (format nil "# one~%two~%three~%FOUR~%five~%six~%seven~%"))
        (false (tuatara.io:append-from-disk b))
        ;; a character cut in two by the writer comes whole once the rest is there
        (tuatara.io:revert-buffer-file b)
        (append-on-disk path #(#xc3))
        (is = 1 (tuatara.io:append-from-disk b))
        (is = 1 (tuatara.text:rope-invalid (tuatara.buffer:buffer-text b)))
        (append-on-disk path #(#xa9))
        (is = 1 (tuatara.io:append-from-disk b))
        (is = 0 (tuatara.text:rope-invalid (tuatara.buffer:buffer-text b)))
        (true (alexandria:ends-with (code-char #xe9) (tuatara.buffer:buffer-string b)))))))

(define-test (files-changed-on-disk grown-while-opened)
  ;; a log written to as it is opened is read to the size its stamp gives, the rest followed after
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "growing.log" dir) (format nil "one~%two~%")))
          (opening nil)
          (grown nil))
      ;; the file grows after open-file-text has its stamp and before it reads: as it asks for the file system
      (sb-int:encapsulate 'tuatara.io:open-file-text 'growing
                          (lambda (function &rest arguments)
                            (setf opening t)
                            (unwind-protect (apply function arguments) (setf opening nil))))
      (sb-int:encapsulate 'tuatara.io:fd-file-system 'growing
                          (lambda (function &rest arguments)
                            (prog1 (apply function arguments)
                              (when (and opening (not grown))
                                (setf grown t)
                                (append-on-disk path (format nil "three~%"))))))
      (let ((b (unwind-protect (tuatara.io:visit-file path)
                 (sb-int:unencapsulate 'tuatara.io:fd-file-system 'growing)
                 (sb-int:unencapsulate 'tuatara.io:open-file-text 'growing))))
        (unwind-protect
             (progn
               (true grown)
               (is string= (format nil "one~%two~%") (tuatara.buffer:buffer-string b))
               (is = 6 (tuatara.io:append-from-disk b))
               (is string= (format nil "one~%two~%three~%") (tuatara.buffer:buffer-string b))
               (false (tuatara.buffer:buffer-modified-p b))
               (is eq nil (tuatara.io:check-file b)))
          (tuatara.buffer:kill-buffer b))))))

(define-test (files-changed-on-disk text-mapping)
  ;; positions go to the same line and column of the new text
  (flet ((mapped (old new position)
           (let ((a (tuatara.text:string->rope old)) (b (tuatara.text:string->rope new)))
             (funcall (tuatara.defaults::text-mapping a b) position :before))))
    (let ((old (format nil "l1~%l2~%l3~%l4~%")))
      (is = 10 (mapped old (format nil "l0~%l1~%l2~%l3~%l4~%") 7))      ; a line added above
      (is = 4 (mapped old (format nil "l2~%l3~%l4~%") 7))               ; a line removed above
      (is = 7 (mapped old (format nil "l1~%l2~%l3~%l4~%l5~%") 7))       ; below: no move
      (is = 7 (mapped old (format nil "l1~%XX~%l3~%l4~%") 7))           ; a line changed above, same length
      (is = 7 (mapped old (format nil "l1~%l2~%L~%l4~%") 8))            ; its own line shorter: cut
      (is = 3 (mapped (format nil "ab~%") (format nil "abc") 3)))))     ; past the end

(define-test (files-changed-on-disk text-mapping-bounded)
  ;; a file read again with every line changed is mapped at a bounded cost, not one that grows
  ;; with the square of the lines that differ
  (flet ((made (lines)
           (let ((a (tuatara.text:string->rope (format nil "~{a~d~%~}" (alexandria:iota lines))))
                 (b (tuatara.text:string->rope (format nil "~{b~d~%~}" (alexandria:iota lines)))))
             (tuatara.defaults::text-mapping a b)
             (let ((before (bytes-consed)))
               (tuatara.defaults::text-mapping a b)
               (- (bytes-consed) before)))))
    (let ((small (made 1000)) (large (made 4000)))
      (true (< large (* 1024 1024)) "~:d octets for 4,000 changed lines" large)
      (true (< large (+ (* 8 small) 65536)) "~:d octets for 1,000 lines, ~:d for 4,000" small large))))

(defun visited-session-buffer ()
  "The current buffer of the running session."
  (tuatara.command:current-buffer))

(tuatara.command:define-command test-prepend-line-on-disk ()
  "Put a line at the start of the current buffer's file on disk, as another program would, for the tests."
  (let ((path (tuatara.buffer:buffer-file (visited-session-buffer))))
    (replace-by-rename path (concatenate 'string (format nil "l0~%") (file-text path)))))

(tuatara.command:define-command test-change-and-catch-up ()
  "Put a line at the start of the current buffer's file on disk and take in the watcher's news, for the tests."
  (let ((b (visited-session-buffer)))
    (tuatara.defaults::files-tick tuatara.command:*editor*)
    (sleep 0.1)
    (let ((path (tuatara.buffer:buffer-file b)) (size (tuatara.buffer:buffer-size b)))
      (replace-by-rename path (concatenate 'string (format nil "l0~%") (file-text path)))
      (wait-until (lambda () (tuatara.defaults::files-tick tuatara.command:*editor*)
                    (/= size (tuatara.buffer:buffer-size b))) 3))))

(tuatara.command:define-command test-change-and-wait ()
  "Put a line at the start of the current buffer's file on disk and wait for the watcher's news of it, for the tests."
  (let ((b (visited-session-buffer)))
    (tuatara.defaults::files-tick tuatara.command:*editor*)
    (sleep 0.1)
    (let ((path (tuatara.buffer:buffer-file b)))
      (replace-by-rename path (concatenate 'string (format nil "l0~%") (file-text path)))
      (wait-until (lambda () (tuatara.defaults::files-tick tuatara.command:*editor*)
                    (tuatara.io:file-disk-state b)) 3))))

(tuatara.command:define-command test-append-and-catch-up ()
  "Append a line to the current buffer's file on disk and take in the watcher's news, for the tests."
  (let ((b (visited-session-buffer)))
    (tuatara.defaults::files-tick tuatara.command:*editor*)
    (sleep 0.1)
    (let ((size (tuatara.buffer:buffer-size b)))
      (append-on-disk (tuatara.buffer:buffer-file b) (format nil "more~%"))
      (wait-until (lambda () (tuatara.defaults::files-tick tuatara.command:*editor*)
                    (/= size (tuatara.buffer:buffer-size b))) 3))))

(tuatara.command:define-command test-change-several-on-disk ()
  "Visit the other files in the current buffer's directory, change them all on disk and take in the watcher's news, for the tests."
  (let* ((b (visited-session-buffer))
         (directory (uiop:pathname-directory-pathname (tuatara.buffer:buffer-file b)))
         (others (mapcar #'tuatara.io:visit-file
                         (remove (tuatara.buffer:buffer-file b) (directory (merge-pathnames "*.txt" directory))
                                 :test #'equal)))
         (all (cons b others)))
    (tuatara.defaults::files-tick tuatara.command:*editor*)
    (sleep 0.2)
    (tuatara.defaults::files-tick tuatara.command:*editor*)
    (dolist (buffer all) (replace-by-rename (tuatara.buffer:buffer-file buffer) "theirs"))
    (wait-until (lambda () (tuatara.defaults::files-tick tuatara.command:*editor*)
                  (every #'tuatara.io:file-disk-state all)) 3)))

(define-test (files-changed-on-disk reading-again-in-place)
  (with-changes-noticed
    (with-test-directory (dir)
      (let ((path (put-file (merge-pathnames "lines.txt" dir) (format nil "l1~%l2~%l3~%l4~%"))))
        ;; M-x revert-buffer keeps point on the same text
        (multiple-value-bind (f editor)
            (run-keys "C-n C-n C-f M-x t e s t - p r e p e n d - l i n e - o n - d i s k RET M-x r e v e r t - b u f f e r RET"
                      :file path :width 100)
          (is string= (format nil "l0~%l1~%l2~%l3~%l4~%") (session-text editor))
          (is = 10 (session-point editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "Read lines.txt again"))
          (tuatara.buffer:kill-buffer (session-buffer editor)))
        ;; with the option, by itself, and undo takes it back
        (put-file path (format nil "l1~%l2~%l3~%l4~%"))
        (let ((tuatara-user:*reload-changed-files* t))
          (multiple-value-bind (f editor)
              (run-keys "C-n C-n C-f M-x t e s t - c h a n g e - a n d - c a t c h - u p RET" :file path :width 100)
            (is string= (format nil "l0~%l1~%l2~%l3~%l4~%") (session-text editor))
            (is = 10 (session-point editor))
            (true (tuatara.frontend.fake:fake-frame-showing f "Read lines.txt again, changed on disk (undo takes it back)"))
            (tuatara.buffer:buffer-undo (session-buffer editor))
            (is string= (format nil "l1~%l2~%l3~%l4~%") (session-text editor))
            (tuatara.buffer:kill-buffer (session-buffer editor))))))))

(define-test (files-changed-on-disk every-window-keeps-its-place)
  ;; read again, each window showing the buffer stays on the line it showed first
  (with-test-directory (dir)
    (let ((path (put-file (merge-pathnames "lines.txt" dir) (format nil "l1~%l2~%l3~%l4~%"))))
      (multiple-value-bind (f editor) (run-keys "" :file path :width 100 :height 12)
        (declare (ignore f))
        (let* ((tuatara.command:*editor* editor)
               (buffer (session-buffer editor))
               (windows (progn (tuatara.command:split-window (tuatara.command:editor-window editor) :below)
                               (tuatara.command:buffer-windows buffer))))
          (is = 2 (length windows))
          (setf (tuatara.display:window-start (first windows)) 3
                (tuatara.display:window-start (second windows)) 6)
          (put-file path (format nil "l0~%l1~%l2~%l3~%l4~%"))
          (tuatara.defaults::reload-buffer buffer)
          (is = 6 (tuatara.display:window-start (first windows)))
          (is = 9 (tuatara.display:window-start (second windows)))
          ;; a text too large to compare by lines: each place kept as it was, at its line's start
          (put-file path (format nil "l0-l1-l2-l3~%l4~%"))
          (let ((tuatara.defaults::*reload-diff-limit* 0))
            (tuatara.defaults::reload-buffer buffer))
          (is = 0 (tuatara.display:window-start (first windows)))
          (is = 0 (tuatara.display:window-start (second windows)))
          (tuatara.buffer:kill-buffer buffer))))))

(define-modal-test (files-changed-on-disk kept-with-changes-of-its-own)
  ;; a buffer that follows its file but has changes of its own is not read again,
  ;; and the message says why and what to do
  (with-changes-noticed
    (with-test-directory (dir)
      (let ((path (put-file (merge-pathnames "lines.txt" dir) (format nil "l1~%l2~%")))
            (tuatara-user:*reload-changed-files* t))
        (multiple-value-bind (f editor)
            (run-keys "i X C-g M-x t e s t - c h a n g e - a n d - w a i t RET" :file path :width 220)
          (true (tuatara.frontend.fake:fake-frame-showing
                 f "lines.txt changed on disk but is not read again, having changes of its own"))
          (true (tuatara.frontend.fake:fake-frame-showing f "M-x revert-buffer takes the disk's"))
          (is string= (format nil "Xl1~%l2~%") (session-text editor))
          (tuatara.buffer:kill-buffer (session-buffer editor)))))))

(define-modal-test (files-changed-on-disk read-again-when-visited)
  ;; visiting a file whose buffer is open already reads it again when it changed
  ;; on disk and the buffer has no changes of its own; with changes, it is kept
  ;; and that is said
  (with-slow-polling
    (with-test-directory (dir)
      (let* ((path (put-file (merge-pathnames "lines.txt" dir) (format nil "l1~%l2~%")))
             (visit (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (namestring path))))
             (change (lambda () (replace-by-rename path (format nil "l0~%l1~%l2~%")))))
        (multiple-value-bind (f editor) (run-keys (list change visit) :file path :width 220)
          (true (tuatara.frontend.fake:fake-frame-showing f "Read lines.txt again, changed on disk"))
          (is string= (format nil "l0~%l1~%l2~%") (session-text editor))
          (tuatara.buffer:kill-buffer (session-buffer editor)))
        (replace-by-rename path (format nil "l1~%l2~%"))
        (multiple-value-bind (f editor) (run-keys (list "i X C-g" change visit) :file path :width 220)
          (true (tuatara.frontend.fake:fake-frame-showing
                 f "lines.txt changed on disk but is not read again, having changes of its own"))
          (is string= (format nil "Xl1~%l2~%") (session-text editor))
          (tuatara.buffer:kill-buffer (session-buffer editor)))))))

(define-modal-test (files-changed-on-disk visit-keeps-what-it-must)
  ;; visited again with no look of the watcher between, a buffer that must stay as it is does: one with
  ;; changes of its own whose file grew, one M-x follow-file stopped following, one whose file is on a
  ;; network file system (the watcher looks at that); a file deleted is said
  (with-slow-polling
    (with-test-directory (dir)
      (let* ((path (put-file (merge-pathnames "lines.txt" dir) (format nil "l1~%l2~%")))
             (text nil) (said nil))
        (flet ((visit-after (change)
                 (lambda ()
                   (funcall change)
                   (let ((buffer (tuatara.defaults::visit-path (namestring path))))
                     (setf text (tuatara.buffer:buffer-string buffer)
                           said (tuatara.buffer:buffer-local buffer :disk-state-said)))))
               (again ()
                 (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer "lines.txt"))
                 (put-file path (format nil "l1~%l2~%"))
                 (setf text nil said nil)))
          (multiple-value-bind (f editor)
              (run-keys (list "i X C-g" (visit-after (lambda () (append-on-disk path (format nil "l3~%"))))) :file path
                        :width 220)
            (declare (ignore editor))
            (is string= (format nil "Xl1~%l2~%") text "changes of its own: nothing added")
            (true (tuatara.frontend.fake:fake-frame-showing
                   f "lines.txt changed on disk but is not read again, having changes of its own")))
          (again)
          (run-keys (list "M-x f o l l o w - f i l e RET M-x f o l l o w - f i l e RET"
                          (visit-after (lambda () (replace-by-rename path (format nil "l0~%l1~%l2~%")))))
                    :file path :width 220)
          (is string= (format nil "l1~%l2~%") text "not following: not read again")
          (is eq :changed said)
          (again)
          (run-keys (list (lambda ()
                            (setf (tuatara.buffer:buffer-local (tuatara.command:current-buffer) :file-class) :remote))
                          (visit-after (lambda () (replace-by-rename path (format nil "l0~%l1~%l2~%")))))
                    :file path :width 220)
          (is string= (format nil "l1~%l2~%") text "on a network file system: left to the watcher")
          (again)
          (run-keys (list (visit-after (lambda () (delete-file path)))) :file path :width 220)
          (is eq :deleted said "a file deleted is said")
          (kill-buffers-visiting dir))))))

(define-test (files-changed-on-disk visited-while-saving)
  ;; a file visited while its buffer is being saved: what the save wrote is not taken for another
  ;; program's change
  (with-slow-polling
    (with-test-directory (dir)
      (let ((path (put-file (merge-pathnames "saving.txt" dir) (format nil "l1~%")))
            (state :unseen))
        (sb-int:encapsulate 'tuatara.io::write-text-file 'slow
                            (lambda (write &rest arguments)
                              (multiple-value-prog1 (apply write arguments) (sleep 2))))
        (unwind-protect
             (multiple-value-bind (f editor)
                 (run-keys (list "i X C-g C-x C-s"
                                 (lambda ()
                                   (wait-until (lambda () (string= (format nil "Xl1~%") (file-text path))) 10)
                                   (let ((buffer (tuatara.defaults::visit-path (namestring path))))
                                     (setf state (list (and (tuatara.io:saving-p buffer) t)
                                                       (tuatara.io:file-disk-state buffer))))
                                   (wait-until (lambda () (null (tuatara.io:saves-running))) 10))
                                 :tick :tick)
                           :file path :width 220)
               (is equal '(t nil) state "visited while saving, the file is not taken as changed")
               (false (tuatara.frontend.fake:fake-frame-showing f "changed on disk"))
               (false (tuatara.buffer:buffer-read-only-p (session-buffer editor)))
               (tuatara.buffer:kill-buffer (session-buffer editor)))
          (sb-int:unencapsulate 'tuatara.io::write-text-file 'slow))))))

(define-modal-test (files-changed-on-disk following)
  (with-changes-noticed
    (with-test-directory (dir)
      (let ((path (put-file (merge-pathnames "run.log" dir) (format nil "start~%"))))
        ;; M-x follow-file: the growth comes in, point at the end follows it
        (multiple-value-bind (f editor)
            (run-keys "M-x f o l l o w - f i l e RET M-> M-x t e s t - a p p e n d - a n d - c a t c h - u p RET"
                      :file path :width 100)
          (true (tuatara.frontend.fake:fake-frame-showing f "Following run.log"))
          (true (tuatara.frontend.fake:fake-frame-showing f "Following"))
          (is string= (format nil "start~%more~%") (session-text editor))
          (is = (length (format nil "start~%more~%")) (session-point editor))
          (false (tuatara.buffer:buffer-modified-p (session-buffer editor)))
          (tuatara.buffer:kill-buffer (session-buffer editor)))
        ;; with changes of the buffer's own, the growth still comes in at the end
        (let ((tuatara-user:*reload-changed-files* t))
          (multiple-value-bind (f editor)
              (run-keys "i # SPC C-g M-x t e s t - a p p e n d - a n d - c a t c h - u p RET" :file path :width 100)
            (declare (ignore f))
            (is string= (format nil "# start~%more~%more~%") (session-text editor))
            (true (tuatara.buffer:buffer-modified-p (session-buffer editor)))
            (tuatara.buffer:kill-buffer (session-buffer editor))))
        ;; without either, nothing comes in by itself: the change is only said
        (multiple-value-bind (f editor)
            (run-keys "M-x t e s t - c h a n g e - a n d - w a i t RET" :file path :width 100)
          (is string= (format nil "start~%more~%more~%") (session-text editor))
          (true (tuatara.frontend.fake:fake-frame-showing f
                                                          "run.log changed on disk; M-x revert-buffer reads it again"))
          (tuatara.buffer:kill-buffer (session-buffer editor)))))))

(define-test (files-changed-on-disk many-at-once)
  (with-changes-told-by-inotify
    (with-test-directory (dir)
      (let ((paths (loop for name in '("a.txt" "b.txt" "c.txt")
                         collect (put-file (merge-pathnames name dir) (format nil "~a~%" name)))))
        (multiple-value-bind (f editor)
            (run-keys "M-x t e s t - c h a n g e - s e v e r a l - o n - d i s k RET" :file (first paths) :width 160)
          (declare (ignore editor))
          ;; one message for all three
          (true (tuatara.frontend.fake:fake-frame-showing f
                                                          "a.txt"
                                                          "b.txt"
                                                          "c.txt"
                                                          "changed on disk; M-x revert-buffer reads each again")))
        (dolist (name '("a.txt" "b.txt" "c.txt"))
          (let ((b (tuatara.buffer:find-buffer name))) (when b (tuatara.buffer:kill-buffer b))))))))

(defun thread-cpu-seconds (thread)
  "The processor time THREAD has used, in seconds, as Linux counts it."
  (with-open-file (in (format nil "/proc/self/task/~d/stat" (sb-thread::thread-os-tid thread)) :if-does-not-exist nil)
    (when in
      (let* ((line (read-line in))
             (fields (uiop:split-string (string-trim " " (subseq line (1+ (position #\) line :from-end t))))
                                        :separator " ")))
        (/ (+ (parse-integer (nth 11 fields)) (parse-integer (nth 12 fields))) 100)))))

(define-test (files-changed-on-disk watcher-idle)
  ;; with nothing due, the watcher waits for news rather than looking again at once
  (is eq nil (tuatara.io::soonest-due '()))
  (is eq nil (tuatara.io::soonest-due (list (tuatara.io::make-watch-item nil "a" nil '()))))
  (let ((later (tuatara.io::make-watch-item nil "b" nil '())) (sooner (tuatara.io::make-watch-item nil "c" nil '())))
    (setf (tuatara.io::watch-item-due later) 200 (tuatara.io::watch-item-due sooner) 100)
    (is = 100 (tuatara.io::soonest-due (list later (tuatara.io::make-watch-item nil "a" nil '()) sooner))))
  ;; watching a file, it sleeps: well under a tenth of the time spent working
  (let ((path (format nil "~aidle-~d.txt" (namestring (uiop:temporary-directory)) (random 1000000))))
    (with-open-file (o path :direction :output :if-exists :supersede) (write-string "quiet" o))
    (let ((buffer (tuatara.io:visit-file path)))
      (unwind-protect
           (progn
             (tuatara.io:watch-files (list buffer))
             (sleep 0.3)
             (let* ((watcher tuatara.io::*watcher*)
                    (before (thread-cpu-seconds watcher)))
               (sleep 1)
               (true (< (- (thread-cpu-seconds watcher) before) 1/10))))
        (tuatara.io:watch-files '())
        (tuatara.buffer:kill-buffer buffer)
        (ignore-errors (delete-file path))))))

(define-test (files-changed-on-disk watched-again-when-the-directory-is-back)
  ;; a file whose directory goes away is looked at every few seconds while it is gone, and
  ;; watched by inotify again once it is back, looked at once then: nothing is polled at rest for
  ;; good. A file on a network file system stays polled.
  (with-test-directory (dir)
    (let* ((sub (merge-pathnames "sub/" dir))
           (file (namestring (merge-pathnames "f.txt" sub)))
           (events (make-array 65536 :element-type '(unsigned-byte 8)))
           (directories (make-hash-table :test 'equal))
           (wds (make-hash-table)))
      (with-inotify (inotify)
        (flet ((make () (ensure-directories-exist sub) (put-file file "x")))
          (make)
          (let* ((requests (list (list :a-buffer file (tuatara.io:path-stamp file) :local)
                                 (list :b-buffer file (tuatara.io:path-stamp file) :remote)))
                 (items (tuatara.io::rewatch '() requests inotify directories wds))
                 (local (first items)))
            (false (tuatara.io::watch-item-polled local))
            (true (tuatara.io::watch-item-polled (second items)))
            (uiop:delete-directory-tree sub :validate t)
            (sleep 0.1)
            (let ((places (tuatara.io::items-by-place items)) (now (get-internal-real-time)))
              (dolist (event (tuatara.io::inotify-events inotify events))
                (tuatara.io::note-watch-event items places event wds directories now inotify)))
            (true (tuatara.io::watch-item-polled local))
            (true (tuatara.io::watch-wanted-p items))
            (make)
            ;; the watch asked for again, as the watcher does while a file is polled for want of one
            (let ((again (tuatara.io::rewatch items requests inotify directories wds))
                  (now (get-internal-real-time)))
              (true (eq local (first again)))
              (false (tuatara.io::watch-item-polled local))
              (true (<= (tuatara.io::watch-item-due local) now) "looked at once")
              (true (gethash (namestring sub) directories))
              (true (tuatara.io::watch-item-polled (second again)))
              (false (tuatara.io::watch-wanted-p again)))))))))

(define-test (files-changed-on-disk quiet-watcher-wakes-at-its-end)
  ;; the watcher, quiet after a fault, wakes at the end of the quiet though a look is due only later
  (is = 100 (tuatara.io::watcher-wakes-at 50 100 500))
  (is = 100 (tuatara.io::watcher-wakes-at 50 100 70))
  (is = 100 (tuatara.io::watcher-wakes-at 50 100 nil))
  (is = 500 (tuatara.io::watcher-wakes-at 150 100 500))
  (is eq nil (tuatara.io::watcher-wakes-at 150 100 nil)))

(define-test (files-changed-on-disk directories-watched-one-way)
  ;; a file visited by a link into a directory no watch can be had for is polled, yet the directory of the link
  ;; stays watched when the directories watched whole change: both ways of working out the watches agree
  (with-test-directory (dir)
    (let* ((here (merge-pathnames "here/" dir))
           (closed (merge-pathnames "closed/" dir))
           (link (namestring (merge-pathnames "link.txt" here)))
           (directories (make-hash-table :test 'equal))
           (wds (make-hash-table)))
      (ensure-directories-exist here)
      (ensure-directories-exist closed)
      (put-file (merge-pathnames "f.txt" closed) "x")
      (sb-posix:symlink (namestring (merge-pathnames "f.txt" closed)) link)
      ;; passed through, never read: no watch can be had for it
      (sb-posix:chmod (string-right-trim "/" (namestring closed)) #o100)
      (unwind-protect
           (with-inotify (inotify)
             (let ((items (tuatara.io::rewatch '() (list (list :a-buffer link (tuatara.io:path-stamp link) :local))
                                               inotify directories wds)))
               (true (tuatara.io::watch-item-polled (first items)))
               (true (gethash (namestring here) directories))
               (tuatara.io::rewatch-directories '() '() inotify directories wds items)
               (true (gethash (namestring here) directories) "the link's directory still watched")))
        (sb-posix:chmod (string-right-trim "/" (namestring closed)) #o700)))))

(define-test (files-changed-on-disk watcher-outlives-a-bad-turn)
  ;; what goes wrong in one turn of the watcher costs that turn, not the watcher; ended, it
  ;; leaves no inotify descriptor open
  (tuatara.io::send-watcher (list :watch tuatara.io::*watched*))
  (sleep 0.1)
  (let ((watcher tuatara.io::*watcher*)
        (open (inotify-descriptors)))
    (true (and watcher (sb-thread:thread-alive-p watcher)))
    (tuatara.io::send-watcher (list :no-such-request))
    (sleep 0.2)
    (true (sb-thread:thread-alive-p watcher) "alive after a request it does not know")
    ;; work handed to it is done there, one piece that fails costing no other
    (let ((there nil) (done (sb-thread:make-semaphore)))
      (true (tuatara.io:call-on-watcher (lambda () (error "no"))))
      (true (tuatara.io:call-on-watcher (lambda ()
                                          (setf there sb-thread:*current-thread*)
                                          (sb-thread:signal-semaphore done))))
      (true (sb-thread:wait-on-semaphore done :timeout 30))
      (is eq watcher there))
    (sb-thread:terminate-thread watcher)
    (sb-thread:join-thread watcher :default nil)
    (is = (max 0 (1- open)) (inotify-descriptors))
    (false (tuatara.io:call-on-watcher (constantly nil)) "none runs")
    ;; the next request starts another
    (tuatara.io::send-watcher (list :watch tuatara.io::*watched*))
    (sleep 0.1)
    (true (sb-thread:thread-alive-p tuatara.io::*watcher*))))

(defun directory-news-within (seconds)
  "The directories the watcher reports changed within SECONDS, all of them."
  (let ((news '()) (end (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop while (< (get-internal-real-time) end)
          do (setf news (union news (tuatara.io:take-directory-news) :test #'string=))
             (sleep 0.05))
    news))

(define-test (files-changed-on-disk change-just-before-a-directory-is-watched)
  ;; a file made after a directory's list was read and before its watch begins is told of, whenever that was and
  ;; whatever the clock of its file system; a directory as it was read is not, and one whose reading is not known is
  (with-test-directory (dir)
    (let* ((names (loop for name in '("changed" "settled" "unknown")
                        collect (format nil "~a~a/" (namestring dir) name)))
           (stamps (make-hash-table :test 'equal)))
      (mapc #'ensure-directories-exist names)
      (flet ((read-at (directory)
               (setf (gethash directory stamps) (nth-value 2 (tuatara.io:list-directory directory)))))
        (mapc #'read-at names)
        (is equal '(nil nil nil) (mapcar (lambda (name) (gethash name stamps)) names)
            "no stamp to go by for a directory changed just before")
        (sleep 0.2)
        (mapc #'read-at names)
        (true (every (lambda (name) (gethash name stamps)) names)))
      (destructuring-bind (changed settled unknown) names
        (put-file (concatenate 'string changed "new.txt") "x")
        ;; as on a server whose clock is far behind
        (sb-posix:utime (string-right-trim "/" changed) 1000000000 1000000000)
        (unwind-protect
             (progn
               (tuatara.io:watch-directories
                (list (cons (list changed settled) (lambda (directory) (gethash directory stamps)))
                      (list (list unknown))))
               (is equal (list changed unknown) (sort (directory-news-within 1) #'string<))
               ;; followed by two parts, one having read it at another time: told of
               (tuatara.io:watch-directories '())
               (tuatara.io:watch-directories
                (list (cons (list settled) (lambda (directory) (gethash directory stamps)))
                      (cons (list settled) (lambda (directory) (declare (ignore directory)) (gethash changed stamps)))))
               (is equal (list settled) (directory-news-within 1)))
          (tuatara.io:watch-directories '()))))))

(define-test (files-changed-on-disk directories-watched)
  (with-test-directory (dir)
    (let* ((real (format nil "~areal/" (namestring dir)))
           (link (format nil "~alink/" (namestring dir)))
           (gone (format nil "~agone/" (namestring dir)))
           (missing (format nil "~amissing/" (namestring dir)))
           (interval tuatara.io::*poll-interval*))
      (ensure-directories-exist real)
      (ensure-directories-exist gone)
      (sb-posix:symlink "real" (string-right-trim "/" link))
      (unwind-protect
           (progn
             (setf tuatara.io::*poll-interval* 1/4)
             ;; one directory listed by two names: a change told for both
             (tuatara.io:watch-directories (list (list (list real link gone missing))))
             (directory-news-within 0.5)
             (alexandria:write-string-into-file "x" (format nil "~anew.txt" real))
             (let ((news (directory-news-within 1.5)))
               (true (member real news :test #'string=))
               (true (member link news :test #'string=)))
             ;; one name no longer watched: the other still is
             (tuatara.io:watch-directories (list (list (list link gone missing))))
             (directory-news-within 0.5)
             (alexandria:write-string-into-file "y" (format nil "~aother.txt" real))
             (true (member link (directory-news-within 1.5) :test #'string=))
             ;; a directory taken away: told
             (sb-posix:rmdir (string-right-trim "/" gone))
             (true (member gone (directory-news-within 1.5) :test #'string=))
             ;; one not there, looked at again and again: not told again and again
             (false (member missing (directory-news-within 1.5) :test #'string=))
             ;; made again: told
             (ensure-directories-exist missing)
             (true (member missing (directory-news-within 1.5) :test #'string=)))
        (setf tuatara.io::*poll-interval* interval)
        (tuatara.io:watch-directories '())))))

(define-test (files-changed-on-disk listed-directory-watched-again-when-back)
  ;; a listed directory taken away and made again is watched by inotify again, not polled for good
  (with-test-directory (dir)
    (let ((build (format nil "~abuild/" (namestring dir)))
          (hears (watcher-has-inotify-p))
          (interval tuatara.io::*poll-interval*))
      (ensure-directories-exist build)
      (unwind-protect
           (progn
             (setf tuatara.io::*poll-interval* 1/4)
             (tuatara.io:watch-directories (list (list (list build))))
             (directory-news-within 0.5)
             (uiop:delete-directory-tree (pathname build) :validate t)
             (true (member build (directory-news-within 1) :test #'string=))
             (ensure-directories-exist build)
             (directory-news-within 1)
             ;; polling all but stopped: what is told now comes from inotify, where this account has an instance left
             (when hears (setf tuatara.io::*poll-interval* 1000))
             (directory-news-within 0.6)
             (alexandria:write-string-into-file "x" (format nil "~anew.txt" build))
             (true (member build (directory-news-within 1.5) :test #'string=)))
        (setf tuatara.io::*poll-interval* interval)
        (tuatara.io:watch-directories '())))))

(define-test (files-changed-on-disk shorter-interval-followed-at-once)
  ;; a watch lost while the interval was long is asked for again as soon as a shorter one says, not when the
  ;; long one is over: a directory made again is then watched, no longer polled
  (with-changes-told-by-inotify
    (with-test-directory (dir)
      (let ((gone (merge-pathnames "gone/" dir)) (build (format nil "~abuild/" (namestring dir))))
        (ensure-directories-exist gone)
        (ensure-directories-exist build)
        (with-polling-every (1000)
          (with-visited (b (put-file (merge-pathnames "f.txt" gone) "x"))
            (tuatara.io:watch-files (list b))
            (uiop:delete-directory-tree gone :validate t)
            (sleep 0.3)))
        (unwind-protect
             (progn
               (with-polling-every (1/10)
                 (tuatara.io:watch-directories (list (list (list build))))
                 (directory-news-within 0.3)
                 (uiop:delete-directory-tree (pathname build) :validate t)
                 (directory-news-within 0.5)
                 (ensure-directories-exist build)
                 (directory-news-within 1))
               (with-polling-every (1000)
                 (directory-news-within 0.3)
                 (alexandria:write-string-into-file "x" (format nil "~anew.txt" build))
                 (true (member build (directory-news-within 1.5) :test #'string=))))
          (tuatara.io:watch-directories '()))))))

(define-test (files-changed-on-disk watcher-started-again-keeps-both)
  ;; a watcher that ended and is started again by a request for files alone still watches the
  ;; directories it watched before, by inotify or, given no instance, by looking
  (with-slow-polling
    (setf tuatara.io:*poll-interval* 1/4)
    (with-test-directory (dir)
      (let ((watched (format nil "~awatched/" (namestring dir)))
            (path (namestring (put-file (merge-pathnames "file.txt" dir) "text"))))
        (ensure-directories-exist watched)
        (let ((buffer (tuatara.io:visit-file path)))
          (unwind-protect
               (progn
                 (tuatara.io:watch-directories (list (list (list watched))))
                 (directory-news-within 0.5)
                 (let ((old tuatara.io::*watcher*))
                   (sb-thread:terminate-thread old)
                   (sb-thread:join-thread old :default nil :timeout 5))
                 (tuatara.io:watch-files (list buffer))
                 (directory-news-within 0.5)
                 (alexandria:write-string-into-file "x" (format nil "~anew.txt" watched))
                 (true (member watched (directory-news-within 1.5) :test #'string=)))
            (tuatara.io:watch-files '())
            (tuatara.io:watch-directories '())
            (tuatara.buffer:kill-buffer buffer)))))))

(define-test (files-changed-on-disk no-inotify-instance-said-once-and-asked-for-again)
  ;; given no inotify instance, the watcher looks for changes, says so once, and asks for an instance again only after
  ;; its time, and only while something waits for it; once it has one, files are watched by it
  (let ((asked 0) (none t) (said '()) (given nil) (again tuatara.io::*inotify-asked-again*)
        (was-said tuatara.io::*inotify-missing-said*))
    (flet ((end-watcher ()
             (let ((watcher tuatara.io::*watcher*))
               (when (and watcher (sb-thread:thread-alive-p watcher))
                 (sb-thread:terminate-thread watcher)
                 (sb-thread:join-thread watcher :default nil :timeout 5)))))
      (sb-int:encapsulate 'tuatara.io::inotify-open 'counting
                          (lambda (function) (incf asked) (unless none (setf given (funcall function)))))
      (sb-int:encapsulate 'tuatara.runtime:host-keep-note 'noting
                          (lambda (function host text) (declare (ignore function host)) (push text said)))
      (with-slow-polling
        (unwind-protect
             (with-test-directory (dir)
               (let ((path (put-file (merge-pathnames "watched.txt" dir) "one")))
                 (setf tuatara.io:*poll-interval* 1/20 tuatara.io::*inotify-missing-said* nil
                       tuatara.io::*inotify-asked-again* 1000)
                 (end-watcher)
                 (tuatara.io:watch-directories '())
                 (tuatara.io::send-watcher (list :watch '()))
                 (sleep 0.2)
                 (is equal '() said "nothing is watched")
                 (with-visited (b path)
                   (tuatara.io:watch-files (list b))
                   (sleep 0.3)
                   (replace-by-rename path "changed")
                   (is equal (list b) (wait-for-looks))
                   (is = 1 (length said))
                   (is = 1 asked)
                   ;; its time come: asked, and told once more of nothing
                   (setf tuatara.io::*inotify-asked-again* 1/5)
                   (end-watcher)
                   (setf asked 0)
                   (tuatara.io::send-watcher (list :watch tuatara.io::*watched*))
                   (sleep 1)
                   (true (<= 2 asked 7) "asked ~d times" asked)
                   (is = 1 (length said))
                   (setf none nil)
                   (wait-until (lambda () given) 1)
                   (when given
                     (let ((before asked))
                       (sleep 0.5)
                       (is = before asked)
                       (setf tuatara.io:*poll-interval* 1000)
                       (sleep 0.2)
                       (replace-by-rename path "changed again")
                       (is equal (list b) (nth-value 1 (wait-for-looks)))))
                   ;; with nothing to watch it asks for none
                   (setf none t tuatara.io:*poll-interval* 1/20)
                   (tuatara.io:watch-files '())
                   (end-watcher)
                   (setf asked 0)
                   (tuatara.io::send-watcher (list :watch '()))
                   (sleep 0.7)
                   (is = 1 asked))))
          (sb-int:unencapsulate 'tuatara.io::inotify-open 'counting)
          (sb-int:unencapsulate 'tuatara.runtime:host-keep-note 'noting)
          (setf tuatara.io::*inotify-asked-again* again tuatara.io::*inotify-missing-said* was-said)
          (end-watcher))))))

(define-test (files-changed-on-disk whether-the-watcher-hears-is-asked-of-a-new-one)
  ;; an instance another program lets go of just as two watchers had asked in vain: the next one has it, and the tests
  ;; do not take that for a fault; one that never gets any while there is one to be had is
  (when (watcher-has-inotify-p)
    (let ((refusals 2))
      (sb-int:encapsulate 'tuatara.io::inotify-open 'refused
                          (lambda (function &rest arguments)
                            (unless (<= 0 (decf refusals)) (apply function arguments))))
      (unwind-protect
           (flet ((ended ()
                    (sb-thread:terminate-thread tuatara.io::*watcher*)
                    (sb-thread:join-thread tuatara.io::*watcher* :default nil)))
             (ended)
             (true (watcher-has-inotify-p))
             (setf refusals 1000)
             (ended)
             (fail (watcher-has-inotify-p)))
        (sb-int:unencapsulate 'tuatara.io::inotify-open 'refused)
        (true (watcher-has-inotify-p))))))

(define-test (files-changed-on-disk read-again-away-from-the-editor)
  ;; a file rewritten on disk is read again on a thread of its own: catching up returns before the read is done,
  ;; the text comes in as the job is taken in, and an edit made meanwhile is kept and said
  (with-slow-polling
    (with-test-directory (dir)
      (let ((path (put-file (merge-pathnames "lines.txt" dir) (format nil "l1~%l2~%")))
            (release (sb-thread:make-semaphore))
            (on-editor nil)
            (me sb-thread:*current-thread*))
        (multiple-value-bind (f editor) (run-keys "" :file path :width 100)
          (declare (ignore f))
          (let ((tuatara.command:*editor* editor)
                (b (session-buffer editor)))
            (flet ((said-p (words)
                     (search words (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*")))))
              (sb-int:encapsulate 'tuatara.io:open-file-text 'held
                                  (lambda (function &rest arguments)
                                    (if (eq sb-thread:*current-thread* me)
                                        (setf on-editor t)
                                        (sb-thread:wait-on-semaphore release :timeout 10))
                                    (apply function arguments)))
              (unwind-protect
                   (progn
                     (replace-by-rename path (format nil "l0~%l1~%l2~%"))
                     (tuatara.io:check-file b)
                     (tuatara.defaults::catch-up b)
                     (false on-editor "not read on the editor's thread")
                     (is string= (format nil "l1~%l2~%") (session-text editor) "not read yet")
                     (sb-thread:signal-semaphore release)
                     (true (wait-until (lambda ()
                                         (tuatara.defaults::files-tick editor)
                                         (string= (format nil "l0~%l1~%l2~%") (session-text editor)))
                                       5)
                           "taken in once read")
                     (true (said-p "Read lines.txt again, changed on disk"))
                     ;; edited while the file is read: the edit stays
                     (replace-by-rename path (format nil "theirs~%"))
                     (tuatara.io:check-file b)
                     (tuatara.defaults::catch-up b)
                     (tuatara.buffer:buffer-insert b 0 "mine ")
                     (sb-thread:signal-semaphore release)
                     (true (wait-until (lambda () (tuatara.defaults::files-tick editor) (said-p "edited meanwhile")) 5))
                     (is string= (format nil "mine l0~%l1~%l2~%") (session-text editor)))
                (sb-int:unencapsulate 'tuatara.io:open-file-text 'held)
                (tuatara.buffer:kill-buffer b)))))))))

(define-test (files-changed-on-disk rewritten-faster-than-it-is-read)
  ;; a file rewritten again and again, each time before it is read, is shown all the same: the reading under way is
  ;; not given up for a newer one, and what was written since is read after it
  (with-slow-polling
    (with-test-directory (dir)
      (let ((path (put-file (merge-pathnames "lines.txt" dir) "written 0"))
            (opened (sb-thread:make-semaphore)) (release (sb-thread:make-semaphore))
            (me sb-thread:*current-thread*))
        (multiple-value-bind (f editor) (run-keys "" :file path :width 100)
          (declare (ignore f))
          (let ((tuatara.command:*editor* editor)
                (b (session-buffer editor)))
            (flet ((rewrite (n)
                     (replace-by-rename path (format nil "written ~d" n))
                     (tuatara.io:check-file b)
                     (tuatara.defaults::catch-up b))
                   (shown (text)
                     (wait-until (lambda () (tuatara.defaults::files-tick editor) (string= text (session-text editor)))
                                 5)))
              (sb-int:encapsulate 'tuatara.io:open-file-text 'held
                                  (lambda (function &rest arguments)
                                    (multiple-value-prog1 (apply function arguments)
                                      (unless (eq sb-thread:*current-thread* me)
                                        (sb-thread:signal-semaphore opened)
                                        (sb-thread:wait-on-semaphore release :timeout 20)))))
              (unwind-protect
                   (progn
                     (is eq :reading (rewrite 1))
                     (let ((reading (find-if #'tuatara.defaults::reload-job-p tuatara.runtime:*jobs*)))
                       (true (sb-thread:wait-on-semaphore opened :timeout 5))
                       (loop for n from 2 to 4 do (is eq :reading (rewrite n)))
                       (is equal (list reading)
                           (remove-if-not #'tuatara.defaults::reload-job-p tuatara.runtime:*jobs*)))
                     (sb-thread:signal-semaphore release)
                     (true (shown "written 1") "~a" (session-text editor))
                     (sb-thread:signal-semaphore release 5)
                     (tuatara.io:check-file b)
                     (tuatara.defaults::catch-up b)
                     (true (shown "written 4") "~a" (session-text editor)))
                (sb-int:unencapsulate 'tuatara.io:open-file-text 'held)
                (tuatara.buffer:kill-buffer b)))))))))

(define-test (files-changed-on-disk rewritten-all-the-time-keeps-two-texts)
  ;; a file read again by itself over and over keeps two texts for undo: the one before the last reading and the one
  ;; before the first; growth between two readings is one of them, and an edit of your own begins anew
  (with-slow-polling
    (with-test-directory (dir)
      (let ((path (put-file (merge-pathnames "lines.txt" dir) "written 0")))
        (multiple-value-bind (f editor) (run-keys "" :file path :width 100)
          (declare (ignore f))
          (let ((tuatara.command:*editor* editor) (b (session-buffer editor)))
            (labels ((text () (session-text editor))
                     (taken-in (text)
                       (tuatara.io:check-file b)
                       (tuatara.defaults::catch-up b)
                       (true (wait-until (lambda () (tuatara.defaults::files-tick editor) (string= text (text))) 5)
                             "~a, not ~a" (text) text))
                     (rewrite (n)
                       (replace-by-rename path (format nil "written ~d" n))
                       (taken-in (format nil "written ~d" n)))
                     (undone ()
                       (tuatara.buffer:buffer-undo b)
                       (text)))
              (unwind-protect
                   (progn
                     (loop for n from 1 to 6 do (rewrite n))
                     (is = 2 (length (tuatara.buffer:buffer-undo-stack b)))
                     (is equal '("written 5" "written 0") (list (undone) (undone)))
                     (true (tuatara.buffer:buffer-modified-p b) "not what the file holds now")
                     (tuatara.buffer:buffer-redo b)
                     (is string= "written 5" (text))
                     (tuatara.buffer:buffer-redo b)
                     (is string= "written 6" (text))
                     ;; grown between two readings
                     (rewrite 7)
                     (with-open-file (out path :direction :output :if-exists :append) (write-string " and more" out))
                     (taken-in "written 7 and more")
                     (rewrite 8)
                     (rewrite 9)
                     (is = 2 (length (tuatara.buffer:buffer-undo-stack b)))
                     (is equal '("written 8" "written 0") (list (undone) (undone)))
                     (tuatara.buffer:buffer-redo b)
                     (tuatara.buffer:buffer-redo b)
                     ;; an edit of your own, saved: every text around it is kept
                     (tuatara.buffer:buffer-insert b 0 "mine, ")
                     (save-buffer-file b)
                     (loop for n from 10 to 13 do (rewrite n))
                     (is equal '("written 12" "mine, written 9" "written 9" "written 8" "written 0")
                         (loop repeat 5 collect (undone)))
                     (loop repeat 5 do (tuatara.buffer:buffer-redo b))
                     (is string= "written 13" (text))
                     (false (tuatara.buffer:buffer-modified-p b))
                     ;; work waiting its turn on a text between keeps that text, let go of once it has begun
                     (tuatara.buffer:forget-history b)
                     (rewrite 14)
                     (let ((place (tuatara.buffer:make-undo-place b)))
                       (rewrite 15)
                       (rewrite 16)
                       (is = 3 (length (tuatara.buffer:buffer-undo-stack b)))
                       (true (tailp (car place) (tuatara.buffer:buffer-undo-stack b)))
                       (tuatara.buffer:forget-undo-place b place))
                     (rewrite 17)
                     (is = 2 (length (tuatara.buffer:buffer-undo-stack b))))
                (tuatara.buffer:kill-buffer b)))))))))

(define-test (files-changed-on-disk note-of-readings-kept-when-one-fails)
  ;; what is noted of the readings nobody asked for is written once one is over, not when it fails or is given up
  (with-test-directory (dir)
    (let ((b (tuatara.io:visit-file (put-file (merge-pathnames "a.txt" dir) "text"))))
      (flet ((note () (tuatara.buffer:buffer-local b :unasked-readings)))
        (unwind-protect
             (progn
               (tuatara.io:call-as-unasked-reading b (lambda () (tuatara.io:revert-buffer-file b)))
               (let ((before (note)))
                 (true before)
                 (tuatara.buffer:buffer-insert b 0 "mine ")
                 (ignore-errors (tuatara.io:call-as-unasked-reading b (lambda () (error "The drive is gone"))))
                 (is eq before (note))
                 (catch 'given-up (tuatara.io:call-as-unasked-reading b (lambda () (throw 'given-up nil))))
                 (is eq before (note))))
          (tuatara.buffer:kill-buffer b))))))

(define-test (files-changed-on-disk own-texts-kept-as-readings-fail)
  ;; edits of your own at random among readings, some of which fail, are refused, are given up or
  ;; change nothing, growth, saves, undo and redo: undo reaches every text an edit of your own was made on or gave
  (let ((*random-state* (sb-ext:seed-random-state 20261229)) (ended-early 0))
    (with-test-directory (dir)
      (dotimes (run 60)
        (let* ((path (put-file (merge-pathnames (format nil "~d.txt" run) dir) "written 0"))
               (b (tuatara.io:visit-file path)) (own '()) (count 0))
          (flet ((text () (tuatara.buffer:buffer-string b))
                 (read-it (&optional way)
                   (tuatara.io:call-as-unasked-reading
                    b (lambda ()
                        (ecase way
                          ((nil) (tuatara.io:revert-buffer-file b))
                          (:fails (error "The drive is gone"))
                          (:changed-then-fails (tuatara.io:revert-buffer-file b) (error "The drive is gone"))
                          (:given-up (throw :given-up nil))
                          (:refused (let ((tuatara.buffer:*before-edit-functions*
                                            (list (lambda (&rest arguments)
                                                    (declare (ignore arguments))
                                                    (tuatara.runtime:refuse "Busy")))))
                                      (tuatara.io:revert-buffer-file b)))
                          (:nothing nil))))))
            (unwind-protect
                 (progn
                   (dotimes (step 24)
                     (case (random 10)
                       ((0 1) (push (text) own)
                        (tuatara.buffer:buffer-insert b 0 (format nil "mine ~d " (incf count)))
                        (push (text) own)
                        (when (zerop (random 2)) (save-buffer-file b :force t)))
                       (2 (when (tuatara.buffer:buffer-undo-stack b)
                            (tuatara.buffer:buffer-undo b)
                            (tuatara.buffer:buffer-redo b)))
                       (3 (append-on-disk path (format nil " more ~d" (incf count)))
                        (unless (tuatara.buffer:buffer-modified-p b) (tuatara.io:append-from-disk b)))
                       (t (replace-by-rename path (format nil "written ~d" (incf count)))
                        (let ((way (nth (random 9) '(:fails :changed-then-fails :given-up :refused :nothing))))
                          (when way (incf ended-early))
                          (catch :given-up (ignore-errors (read-it way)))))))
                   (let ((reached (cons (text) (loop while (tuatara.buffer:buffer-undo-stack b)
                                                     do (tuatara.buffer:buffer-undo b)
                                                     collect (text)))))
                     (is equal '() (set-difference own reached :test #'string=) "run ~d" run)))
              (tuatara.buffer:kill-buffer b))))))
    (true (> ended-early 100) "~d" ended-early)))

(define-test (files-changed-on-disk revert-reads-away-from-the-editor)
  ;; \[revert-buffer] returns with the file being read on a thread of its own; the text comes in at take-in
  (with-slow-polling
    (with-test-directory (dir)
      (let* ((path (put-file (merge-pathnames "lines.txt" dir) (format nil "l1~%l2~%")))
             (release (sb-thread:make-semaphore))
             (me sb-thread:*current-thread*)
             (on-editor nil) (running nil) (text-then nil))
        (sb-int:encapsulate 'tuatara.io:open-file-text 'held
                            (lambda (function &rest arguments)
                              (if (eq sb-thread:*current-thread* me)
                                  (setf on-editor t)
                                  (sb-thread:wait-on-semaphore release :timeout 10))
                              (apply function arguments)))
        (unwind-protect
             (multiple-value-bind (f editor)
                 (run-keys (list (lambda ()
                                   (setf on-editor nil)
                                   (replace-by-rename path (format nil "l0~%l1~%l2~%")))
                                 "M-x r e v e r t - b u f f e r RET"
                                 (lambda ()
                                   (setf running (and (find-if #'tuatara.defaults::reload-job-p
                                                               tuatara.runtime:*jobs*)
                                                      t)
                                         text-then (session-text tuatara.command:*editor*))
                                   (sb-thread:signal-semaphore release)))
                           :file path :width 100)
               (declare (ignore f))
               (false on-editor "not read on the editor's thread")
               (true running "a reload job runs when the command returns")
               (is string= (format nil "l1~%l2~%") text-then "not read yet")
               (is string= (format nil "l0~%l1~%l2~%") (session-text editor) "taken in once read")
               (tuatara.buffer:kill-buffer (session-buffer editor)))
          (sb-int:unencapsulate 'tuatara.io:open-file-text 'held))))))

(define-test (files-changed-on-disk link-turned-to-another-file)
  ;; a link visited is turned to a file in another directory and read again: that directory is watched from then on
  (with-test-directory (dir)
    (let ((link (namestring (merge-pathnames "latest.log" dir)))
          (directories (make-hash-table :test 'equal))
          (wds (make-hash-table)))
      (dolist (name '("a/one" "b/two"))
        (ensure-directories-exist (merge-pathnames name dir))
        (put-file (merge-pathnames name dir) name))
      (sb-posix:symlink "a/one" link)
      (with-inotify (inotify)
        (flet ((request () (list (list :a-buffer link (tuatara.io:path-stamp link) :local))))
          (let ((items (tuatara.io::rewatch '() (request) inotify directories wds)))
            (true (gethash (namestring (merge-pathnames "a/" dir)) directories))
            (sb-posix:unlink link)
            (sb-posix:symlink "b/two" link)
            (setf items (tuatara.io::rewatch items (request) inotify directories wds))
            (is = 1 (length items))
            (true (gethash (namestring (merge-pathnames "b/" dir)) directories))
            (false (gethash (namestring (merge-pathnames "a/" dir)) directories))))))))
