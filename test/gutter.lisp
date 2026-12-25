;;;; test/gutter.lisp --- Line numbers and the version-control gutter.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test gutter
  :description "Line numbers absolute and relative in the margin, cursor offset, and git marks for added, changed and deleted lines.")

(define-modal-test (gutter line-numbers)
  (multiple-value-bind (f editor)
      (run-keys "M-x d i s p l a y - l i n e - n u m b e r s - m o d e RET j" :text (format nil "aa~%bb~%cc"))
    (declare (ignore editor))
    (is string= "1 aa" (tuatara.frontend.fake:fake-screen-line f 0))
    (is string= "2 bb" (tuatara.frontend.fake:fake-screen-line f 1))
    ;; cursor sits after the margin
    (is equal '(1 . 2) (tuatara.frontend.fake:fake-cursor f))
    ;; the current line's number is bold, the others dim
    (is equal '((0 1 :current-line-number)) (aref (tuatara.frontend.fake:fake-spans f) 1))
    (is equal '((0 1 :line-number)) (aref (tuatara.frontend.fake:fake-spans f) 0)))
  (multiple-value-bind (f editor)
      (run-keys "M-x d i s p l a y - r e l a t i v e - l i n e - n u m b e r s - m o d e RET j j"
                :text (format nil "~{l~a~%~}" (loop for i below 12 collect i)))
    (declare (ignore editor))
    ;; width follows the 13 lines; row 2 is current and shows 3, the others their distance
    (is string= " 2 l0" (tuatara.frontend.fake:fake-screen-line f 0))
    (is string= " 1 l1" (tuatara.frontend.fake:fake-screen-line f 1))
    (is string= " 3 l2" (tuatara.frontend.fake:fake-screen-line f 2))
    (is string= " 1 l3" (tuatara.frontend.fake:fake-screen-line f 3)))
  ;; the default for every buffer, as the init file sets it; a buffer's own choice wins
  (let ((tuatara-user:*line-numbers-default* :relative))
    (multiple-value-bind (f editor) (run-keys "j j" :text (format nil "l0~%l1~%l2~%l3~%"))
      (declare (ignore editor))
      (is string= "2 l0" (tuatara.frontend.fake:fake-screen-line f 0))
      (is string= "3 l2" (tuatara.frontend.fake:fake-screen-line f 2))
      (is string= "1 l3" (tuatara.frontend.fake:fake-screen-line f 3)))
    (multiple-value-bind (f editor)
        (run-keys "M-x d i s p l a y - r e l a t i v e - l i n e - n u m b e r s - m o d e RET" :text "x")
      (declare (ignore editor))
      (is string= "x" (tuatara.frontend.fake:fake-screen-line f 0))))
  ;; the line after the last newline has no number: ~ there, in the plain
  ;; colour when point rests on it, and the width counts the numbered lines
  (let ((tuatara-user:*line-numbers-default* :absolute))
    (multiple-value-bind (f editor)
        (run-keys "g e" :text (format nil "~{l~a~%~}" (loop for i below 9 collect i)) :height 14)
      (declare (ignore editor))
      (is string= "1 l0" (tuatara.frontend.fake:fake-screen-line f 0))
      (is string= "~" (tuatara.frontend.fake:fake-screen-line f 9))
      (is equal '((0 1 :line-number)) (aref (tuatara.frontend.fake:fake-spans f) 9))
      (is equal '(9 . 2) (tuatara.frontend.fake:fake-cursor f)))
    (is string= "~" (tuatara.frontend.fake:fake-screen-line (run-keys "" :text "") 0))
    ;; the last line with text numbered as ever
    (is string= "2 b" (tuatara.frontend.fake:fake-screen-line (run-keys "" :text (format nil "a~%b")) 1)))
  (let ((tuatara-user:*line-numbers-default* :relative))
    (is string= "~" (tuatara.frontend.fake:fake-screen-line (run-keys "" :text (format nil "a~%")) 1)))
  ;; toggling off restores the plain rows
  (multiple-value-bind (f editor) (run-keys "M-x t o g g l e - l i n e - n u m b e r s RET M-x t o g g l e - l i n e - n u m b e r s RET M-x t o g g l e - l i n e - n u m b e r s RET" :text "x")
    (declare (ignore editor))
    (is string= "x" (tuatara.frontend.fake:fake-screen-line f 0))))

(defun git (directory &rest args)
  "Run git in DIRECTORY with ARGS; return its output."
  (uiop:run-program (list* "git" "-C" (namestring directory) args)
                    :output :string
                    :error-output nil
                    :ignore-error-status t))

(defun vc-session (keys file)
  "Run KEYS on FILE once the version-control marks, worked out in the
background, are in; return the frontend and the editor."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width 40 :height 8)))
    (tuatara.frontend.fake:fake-queue-event
     f (session-awaited (lambda (f)
                          (declare (ignore f))
                          (notany (lambda (b) (tuatara.buffer:buffer-local b 'tuatara.defaults::vc-refresh))
                                  tuatara.buffer:*buffers*))
                        :then keys :seconds 10))
    (let ((editor (tuatara.command:run-editor f :files (list file) :setup #'tuatara.defaults:install-defaults)))
      (values f editor))))

(define-modal-test (gutter vc-marks)
  (let ((dir (uiop:ensure-directory-pathname (merge-pathnames (format nil "tuatara-vc-~a/" (random 1000000))
                                                              (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (unwind-protect
         (let ((file (merge-pathnames "data.txt" dir)))
           (git dir "init" "-q")
           (git dir "config" "user.email" "t@example.com") (git dir "config" "user.name" "t")
           (git dir "config" "commit.gpgsign" "false")
           (with-open-file (o file :direction :output) (format o "one~%two~%three~%four~%"))
           (git dir "add" "data.txt") (git dir "commit" "-q" "-m" "base")
           ;; on disk: line 1 changed, line 3 deleted (not adjacent to the change, or git merges
           ;; the two into one change hunk), a line added at the end; marks come from git
           (with-open-file (o file :direction :output :if-exists :supersede) (format o "onex~%two~%four~%new~%"))
           (multiple-value-bind (f editor) (vc-session "j" file)
             (is string= "~ onex" (tuatara.frontend.fake:fake-screen-line f 0))
             (is string= "  two" (tuatara.frontend.fake:fake-screen-line f 1))
             (is string= "- four" (tuatara.frontend.fake:fake-screen-line f 2))
             (is string= "+ new" (tuatara.frontend.fake:fake-screen-line f 3))
             (is equal '((0 1 :vc-changed)) (aref (tuatara.frontend.fake:fake-spans f) 0))
             (is equal '((0 1 :vc-deleted)) (aref (tuatara.frontend.fake:fake-spans f) 2))
             (is equal '((0 1 :vc-added)) (aref (tuatara.frontend.fake:fake-spans f) 3))
             (is equal '(1 . 2) (tuatara.frontend.fake:fake-cursor f))
             (tuatara.buffer:kill-buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
           ;; before a save, an edited line is marked as changed at once
           (multiple-value-bind (f editor) (vc-session "j A y C-g" file)
             (is string= "~ twoy" (tuatara.frontend.fake:fake-screen-line f 1))
             (tuatara.buffer:kill-buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
      (forget-committed-lines)
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(define-test (gutter git-in-odd-directories)
  ;; git is run in the directory of a file whose directory's name holds [ ] * or \,
  ;; characters, not patterns
  (with-test-directory (dir)
    (dolist (name '("notes [1]*" "back\\slash"))
      (let* ((directory (concatenate 'string (tuatara.io:native dir) name "/"))
             (file (concatenate 'string directory "data.txt")))
        (sb-posix:mkdir directory #o700)
        (put-file (sb-ext:parse-native-namestring file) "data")
        (uiop:run-program (list "git" "-C" directory "init" "-q") :output nil :error-output nil :ignore-error-status t)
        (true (nth-value 1 (tuatara.git:run-git (tuatara.io:parent-path file) '("rev-parse" "--is-inside-work-tree")))
              "~a" name)))))

(define-test (gutter committed-text-bounded)
  ;; a committed text larger than the gutter compares is never read whole, however small the file is now
  (with-test-directory (dir)
    (let ((file (merge-pathnames "data.txt" dir)))
      (git dir "init" "-q")
      (git dir "config" "user.email" "t@example.com") (git dir "config" "user.name" "t")
      (git dir "config" "commit.gpgsign" "false")
      (put-file file (make-string 5000 :initial-element #\x))
      (git dir "add" "data.txt") (git dir "commit" "-q" "-m" "base")
      (put-file file "small")
      (let ((tuatara.defaults::*vc-gutter-max-bytes* 1000))
        (multiple-value-bind (octets too-large) (tuatara.defaults::committed-text file)
          (false octets)
          (true too-large)))
      (let ((tuatara.defaults::*vc-gutter-max-bytes* 10000))
        (is = 5000 (length (tuatara.defaults::committed-text file)))))))

(define-test (gutter committed-lines-read-once)
  ;; the committed text is read and its lines hashed once while HEAD holds the same text;
  ;; a commit changing it has it read again
  (with-test-directory (dir)
    (let ((file (merge-pathnames "data.txt" dir))
          (read 0))
      (git dir "init" "-q")
      (git dir "config" "user.email" "t@example.com") (git dir "config" "user.name" "t")
      (git dir "config" "commit.gpgsign" "false")
      (put-file file (format nil "one~%two~%"))
      (git dir "add" "data.txt") (git dir "commit" "-q" "-m" "base")
      (sb-int:encapsulate 'tuatara.git:run-git 'counted
                          (lambda (function directory arguments &rest keys)
                            (when (equal (first arguments) "cat-file") (incf read))
                            (apply function directory arguments keys)))
      (unwind-protect
           (let ((first (tuatara.defaults::committed-line-hashes file)))
             (is = 2 (length first))
             (is equalp first (tuatara.defaults::committed-line-hashes file))
             (is equalp first (tuatara.defaults::committed-line-hashes file))
             (is = 1 read)
             (put-file file (format nil "one~%two~%three~%"))
             (git dir "commit" "-q" "-a" "-m" "more")
             (is = 3 (length (tuatara.defaults::committed-line-hashes file)))
             (is = 2 read))
        (sb-int:unencapsulate 'tuatara.git:run-git 'counted)))))

(define-test (gutter test-directories-leave-no-committed-lines)
  ;; what a test commits is not found read already by the next one that commits the same text
  (forget-committed-lines)
  (with-test-directory (dir)
    (let ((file (merge-pathnames "data.txt" dir)))
      (git dir "init" "-q")
      (git dir "config" "user.email" "t@example.com") (git dir "config" "user.name" "t")
      (git dir "config" "commit.gpgsign" "false")
      (put-file file (format nil "one~%two~%"))
      (git dir "add" "data.txt") (git dir "commit" "-q" "-m" "base")
      (is = 2 (length (tuatara.defaults::committed-line-hashes file)))
      (is = 1 (hash-table-count tuatara.defaults::**committed-lines**))))
  (is = 0 (hash-table-count tuatara.defaults::**committed-lines**)))

(define-test (gutter vc-marks-after-a-save)
  ;; a save has the marks worked out again: a line edited back to what git has is unmarked
  (with-test-directory (dir)
    (let ((file (merge-pathnames "data.txt" dir))
          (marks :unread))
      (git dir "init" "-q")
      (git dir "config" "user.email" "t@example.com") (git dir "config" "user.name" "t")
      (git dir "config" "commit.gpgsign" "false")
      (put-file file (format nil "one~%two~%"))
      (git dir "add" "data.txt") (git dir "commit" "-q" "-m" "base")
      (put-file file (format nil "onex~%two~%"))
      (flet ((visited () (tuatara.buffer:find-buffer "data.txt"))
             (settled () (let ((b (tuatara.buffer:find-buffer "data.txt")))
                           (and b (tuatara.buffer:buffer-local b 'tuatara.defaults::vc-tracked)
                                (null (tuatara.buffer:buffer-local b 'tuatara.defaults::vc-refresh))))))
        (let ((tuatara.defaults::*modal-editing* nil))
          (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (namestring file)))
                                   (list :until #'settled)
                                   (list :until
                                         (lambda ()
                                           (tuatara.buffer:buffer-local (visited) 'tuatara.defaults::vc-marks)))
                                   "C-e DEL C-x C-s" (list :wait 0.1)
                                   (list :until #'settled)
                                   (list :until
                                         (lambda ()
                                           (setf marks
                                                 (tuatara.buffer:buffer-local (visited) 'tuatara.defaults::vc-marks))
                                           (null marks))))))
        (is equal nil marks)))))

(define-test (gutter refresh-says-the-gutter-is-off)
  ;; with the gutter off no marks are worked out, and none are said to be
  (let ((tuatara.defaults::*vc-gutter-enabled* nil) (tuatara-user:*modal-editing* nil))
    (let ((f (auto-save-session (list "M-x v c - g u t t e r - r e f r e s h RET") :width 120)))
      (true (tuatara.frontend.fake:fake-frame-showing f "The version-control gutter is off"))
      (false (tuatara.frontend.fake:fake-frame-showing f "marks being worked out again")))))

(define-test (gutter no-git-beside-a-file-opened-safely)
  ;; a file opened safely in a repository: git is never run for it, asked by vc-gutter-refresh or not
  (with-test-directory (dir)
    (let ((file (merge-pathnames "data.txt" dir)) (runs 0))
      (git dir "init" "-q")
      (put-file file (format nil "one~%"))
      (let ((buffer (tuatara.io:visit-file (namestring file) :safe t))
            (tuatara.defaults::*vc-gutter-enabled* t))
        (unwind-protect
             (progn
               (sb-int:encapsulate 'tuatara.git:run-git 'counted
                                   (lambda (function &rest arguments) (incf runs) (apply function arguments)))
               (tuatara.defaults::vc-attach buffer)
               (false (tuatara.buffer:buffer-local buffer 'tuatara.defaults::vc-refresh))
               (is = 0 runs)
               (true (search "opened safely" (tuatara.defaults::surroundings-refusal buffer))))
          (sb-int:unencapsulate 'tuatara.git:run-git 'counted)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (gutter vc-refresh-makes-no-file-call-on-the-editor-thread)
  ;; a file on a mount that stopped answering must not hold the editor up: starting the look stats nothing
  (with-test-directory (dir)
    (let ((file (merge-pathnames "data.txt" dir)) (stats 0) (editor sb-thread:*current-thread*))
      (git dir "init" "-q")
      (put-file file (format nil "one~%"))
      (let ((buffer (tuatara.io:visit-file (namestring file)))
            (tuatara.defaults::*vc-gutter-enabled* t))
        (unwind-protect
             (progn
               (sb-int:encapsulate 'tuatara.io:path-stamp 'counted
                                   (lambda (function &rest arguments)
                                     (when (eq sb-thread:*current-thread* editor) (incf stats))
                                     (apply function arguments)))
               (tuatara.defaults::vc-start-refresh buffer)
               (is = 0 stats))
          (sb-int:unencapsulate 'tuatara.io:path-stamp 'counted)
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (gutter vc-marks-after-undo)
  ;; undo back to the text as it was read has the marks worked out again: only
  ;; the line that differs from git keeps one
  (with-test-directory (dir)
    (let ((file (merge-pathnames "data.txt" dir))
          (kinds :unread))
      (git dir "init" "-q")
      (git dir "config" "user.email" "t@example.com") (git dir "config" "user.name" "t")
      (git dir "config" "commit.gpgsign" "false")
      (put-file file (format nil "one~%two~%three~%"))
      (git dir "add" "data.txt") (git dir "commit" "-q" "-m" "base")
      (put-file file (format nil "onex~%two~%three~%"))
      (flet ((visited () (tuatara.buffer:find-buffer "data.txt"))
             (settled () (let ((b (tuatara.buffer:find-buffer "data.txt")))
                           (and b (tuatara.buffer:buffer-local b 'tuatara.defaults::vc-tracked)
                                (null (tuatara.buffer:buffer-local b 'tuatara.defaults::vc-refresh)))))
             (kinds () (loop for line below 3 collect (tuatara.defaults::vc-mark-at (tuatara.buffer:find-buffer "data.txt") line))))
        (let ((tuatara.defaults::*modal-editing* nil))
          (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (namestring file)))
                                   (list :until #'settled)
                                   (list :until
                                         (lambda ()
                                           (tuatara.buffer:buffer-local (visited) 'tuatara.defaults::vc-marks)))
                                   "C-n C-e y C-n C-e z" (list :wait 0.1)
                                   (list :until (lambda () (equal (kinds) '(:changed :changed :changed))))
                                   "C-x u C-x u" (list :wait 0.1)
                                   (list :until #'settled)
                                   (list :until (lambda () (setf kinds (kinds)) (equal kinds '(:changed nil nil)))))))
        (is equal '(:changed nil nil) kinds)))))

(define-test (gutter vc-marks-many-edits)
  ;; marks from git's hunks follow the text, lines typed in widen them, and
  ;; each line an edit touches is marked once, however many marks there are
  (let ((b (tuatara.buffer:make-buffer "vc-many-edits"
                                       :text (format nil "~{line ~d~%~}" (loop for i below 20000 collect i)))))
    (flet ((kind (line) (tuatara.defaults::vc-mark-at b line))
           (type-at-lines (lines)
             (tuatara.buffer:buffer-edit b (loop for l in lines
                                                 for at = (tuatara.buffer:buffer-goto-line b l)
                                                 collect (tuatara.text:make-edit at at (tuatara.text:string-octets "x")))))
           (marks () (length (tuatara.buffer:buffer-local b 'tuatara.defaults::vc-marks))))
      (unwind-protect
           (progn
             (tuatara.buffer::ensure-indexed b)
             (setf (tuatara.buffer:buffer-local b 'tuatara.defaults::vc-tracked) t
                   (tuatara.buffer:buffer-local b 'tuatara.defaults::vc-marks)
                   (tuatara.defaults::span-marks (tuatara.buffer:buffer-version b)
                                                 (tuatara.defaults::hunk-spans (tuatara.buffer:buffer-text b)
                                                                               '((1 0 3 2) (5 1 10 0) (8 1 20 1)))))
             (push #'tuatara.defaults::vc-note-edit (tuatara.buffer:buffer-change-functions b))
             (is equal '(nil nil :added :added nil) (mapcar #'kind '(0 1 2 3 4)))
             (is eq :deleted (kind 10))
             (is eq :changed (kind 19))
             ;; 5,000 cursors typing on every fourth line, twice: a mark for each line not
             ;; marked yet, none more the second time, in well under a second each
             (let ((start (monotonic-seconds)))
               (type-at-lines (loop for l from 0 below 20000 by 4 collect l))
               (is = 5003 (marks))
               (type-at-lines (loop for l from 0 below 20000 by 4 collect l))
               (is = 5003 (marks))
               (true (< (- (monotonic-seconds) start) 1)))
             (is equal '(:changed nil :added :added :changed nil) (mapcar #'kind '(0 1 2 3 4 5)))
             (is eq :deleted (kind 10))
             (is eq :changed (kind 19))
             (is eq :changed (kind 19996))
             ;; a line broken in two within an added one: both halves added, the line after too
             (let ((at (+ (tuatara.buffer:buffer-goto-line b 2) 3)))
               (tuatara.buffer:buffer-insert b at (string #\Newline)))
             (is equal '(nil :added :added :added :changed) (mapcar #'kind '(1 2 3 4 5)))
             (is = 5003 (marks))
             ;; edits on neighbouring lines in one batch are one mark
             (type-at-lines '(1 6 7))
             (is = 5005 (marks))
             (is equal '(:changed :added :changed :changed) (mapcar #'kind '(1 2 6 7))))
        (tuatara.buffer:kill-buffer b)))))

(define-test (gutter vc-marks-taken-in-after-edits)
  ;; marks worked out from a text edited since are put where those lines are now, the lines edited since marked as
  ;; edits mark them, and the look is not started again
  (let ((b (tuatara.buffer:make-buffer "vc-taken-after-edits" :text (format nil "a~%b~%c~%d~%")))
        (started 0))
    (unwind-protect
         (progn
           (tuatara.buffer::ensure-indexed b)
           (setf (tuatara.buffer:buffer-local b 'tuatara.defaults::vc-tracked) t)
           (let* ((job (tuatara.defaults::make-vc-job b nil))
                  (version (tuatara.buffer:buffer-version b)))
             (setf (tuatara.defaults::vc-job-version job) version
                   (tuatara.defaults::vc-job-rope job) (tuatara.buffer:buffer-text b)
                   (tuatara.defaults::vc-job-result job)
                   (list t (tuatara.defaults::hunk-spans (tuatara.buffer:buffer-text b) '((2 1 2 1))))
                   (tuatara.runtime:job-status job) :done
                   (tuatara.buffer:buffer-local b 'tuatara.defaults::vc-refresh) job)
             ;; a line typed at the top while the look ran
             (tuatara.buffer:buffer-insert b 0 (format nil "new~%"))
             (sb-int:encapsulate 'tuatara.defaults::vc-start-refresh 'counted
                                 (lambda (function buffer) (declare (ignore function buffer)) (incf started)))
             (unwind-protect (tuatara.runtime:job-take-in job)
               (sb-int:unencapsulate 'tuatara.defaults::vc-start-refresh 'counted)))
           (is = 0 started)
           (is equal '(:changed :changed :changed nil nil)
               (loop for line below 5 collect (tuatara.defaults::vc-mark-at b line))))
      (tuatara.buffer:kill-buffer b))))

(define-test (gutter line-numbers-reuse-their-strings)
  ;; a number is the same string each time it is drawn, and the width is the digits of the last number
  (flet ((shown (line) (tuatara.defaults::line-numbers-cell nil nil 0 line '(nil nil nil nil))))
    (is string= "42" (shown 41))
    (is eq (shown 41) (shown 41))
    (is string= "123456" (shown 123455))
    ;; past the numbers kept, the same string too while the rows drawn stay near it
    (is eq (shown 123455) (shown 123455))
    (let ((rows (loop for line from 5000000 below 5000100 collect (shown line))))
      (true (every #'eq rows (loop for line from 5000000 below 5000100 collect (shown line))))))
  (is = 1 (tuatara.defaults::digit-count 0))
  (is = 1 (tuatara.defaults::digit-count 9))
  (is = 2 (tuatara.defaults::digit-count 10))
  (is = 5 (tuatara.defaults::digit-count 99999))
  (is = 6 (tuatara.defaults::digit-count 100000)))

(define-test (gutter separating-column-core-s-own)
  ;; the column between the gutter and the text is drawn by core alone: a package's provider takes
  ;; columns of its own, and add-gutter-provider has no key for that column
  (is equal '(name width cell &key prepare first)
      (mapcar (lambda (x) (if (symbolp x) (intern (symbol-name x) :tuatara.tests) x))
              (sb-introspect:function-lambda-list 'tuatara.command:add-gutter-provider)))
  (true (getf tuatara.command::*gutter-separator* :cell)))

(define-test (gutter link-compared-with-the-file-it-leads-to)
  ;; git keeps for a link the path it leads to: the marks of a file opened by a link are against what git has of
  ;; the file itself
  (with-test-directory (dir)
    (let ((file (merge-pathnames "real.txt" dir))
          (link (concatenate 'string (tuatara.io:native dir) "link.txt")))
      (git dir "init" "-q")
      (git dir "config" "user.email" "t@example.com") (git dir "config" "user.name" "t")
      (git dir "config" "commit.gpgsign" "false")
      (put-file file (format nil "one~%two~%three~%"))
      (sb-posix:symlink "real.txt" link)
      (git dir "add" "real.txt" "link.txt") (git dir "commit" "-q" "-m" "base")
      (with-visited (buffer link)
        (let ((tuatara.defaults::*vc-gutter-enabled* t))
          (flet ((kinds ()
                   (tuatara.defaults::vc-start-refresh buffer)
                   (let ((job (tuatara.buffer:buffer-local buffer 'tuatara.defaults::vc-refresh)))
                     (loop repeat 1000 while (tuatara.runtime:job-running-p job) do (sleep 0.01))
                     (tuatara.runtime:take-in-jobs (lambda (taken) (eq taken job))))
                   (map 'list #'tuatara.defaults::vc-mark-kind
                        (tuatara.buffer:buffer-local buffer 'tuatara.defaults::vc-marks))))
            (is equal '() (kinds))
            (true (tuatara.buffer:buffer-local buffer 'tuatara.defaults::vc-tracked))
            (tuatara.buffer:buffer-insert buffer 0 "x")
            (is equal '(:changed) (kinds))))))))
