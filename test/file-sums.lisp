;;;; test/file-sums.lisp --- SHA-256 sums of the files chosen in a list, told in a report.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test file-sums
  :description "In a list of files M-x sha256-sum sums the files marked, or the one on the line, and of a directory
every file below it, never the list's text. The sums come in a report that stays, shown beside the list's preview.
A preview and a file's metadata are summed as the file they show.")

(defparameter *sum-keys* "M-x s h a 2 5 6 - s u m RET"
  "The keys of M-x sha256-sum.")

(defun report-buffers ()
  "The buffers of reports there are, by name."
  (sort (remove-if-not (lambda (buffer) (tuatara.buffer:buffer-local buffer 'tuatara.defaults::sums-report))
                       tuatara.buffer:*buffers*)
        #'string< :key #'tuatara.buffer:buffer-name))

(defmacro with-no-report-buffers (() &body body)
  "Run BODY with no buffer of a report from before, and none left after."
  `(flet ((forget () (mapc #'tuatara.buffer:kill-buffer (report-buffers))))
     (forget)
     (unwind-protect (progn ,@body) (forget))))

(defun first-report-text ()
  "The text of the first buffer of a report."
  (tuatara.buffer:buffer-string (first (report-buffers))))

(defun sums-of (paths)
  "The text of the report M-x sha256-sum makes of PATHS, native names, as its job makes it, with no editor."
  (let ((job (tuatara.defaults::file-sums-job-for nil paths)))
    (tuatara.runtime:start-job-thread job #'tuatara.defaults::work-out-file-sums)
    (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 30)
    (tuatara.runtime:forget-job job)
    (report-text (tuatara.defaults::file-sums-job-report job))))

(defun directory-sums (dir)
  "The report M-x sha256-sum makes of the directory DIR."
  (sums-of (list (string-right-trim "/" (tuatara.io:native dir)))))

(defun after-sums (text)
  "The sums under After in TEXT, a report, in order."
  (loop for line in (uiop:split-string text :separator '(#\Newline))
        when (and (uiop:string-prefix-p "  After:        " line) (search "(SHA-256, " line))
          collect (subseq line 16 80)))

(defun program-sum (path)
  "The sum the program sha256sum gives for the file at PATH, a native name, read as its input."
  (subseq (uiop:run-program (list "sha256sum") :input (pathname (sb-ext:parse-native-namestring path)) :output :string)
          0 64))

(define-test (file-sums one-file-in-a-list)
  ;; the file on the line, not the list's text: a report, the sum on the kill ring and said; q puts the report away and
  ;; keeps it, and a second run makes a second one
  (with-operations-tree (dir)
    (with-no-report-buffers ()
      (let ((sum (program-sum (tuatara.io:native (here dir "a.txt")))))
        (multiple-value-bind (f editor) (ops-session dir (format nil "g f a . t x t RET ~a" *sum-keys*) :width 160)
          (is string= sum (first (tuatara.command:editor-kill-ring editor)))
          (true (tuatara.frontend.fake:fake-frame-showing
                 f (format nil "Files summed: a.txt: SHA-256 ~a (copied)" sum)))
          (true (search sum (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))))
          (is equal (list sum) (after-sums (first-report-text)))
          (true (search (format nil "~%Directory: ~a~%" (tuatara.io:native dir)) (first-report-text)))
          (true (search (format nil "~%  Before:       none kept~%") (first-report-text))))
        (ops-session dir (format nil "g f a . t x t RET ~a C-x o q" *sum-keys*) :width 160)
        (is equal '("*Files summed: a.txt*" "*Files summed: a.txt*<2>")
            (mapcar #'tuatara.buffer:buffer-name (report-buffers)))))))

(define-test (file-sums marked-files-and-directories)
  ;; the files marked, a directory with all below it, the link named and not followed
  (with-operations-tree (dir)
    (with-no-report-buffers ()
      (ops-session dir (format nil "g f b . t x t RET m g f s u b RET m g f l i n k RET m ~a" *sum-keys*) :width 160)
      (let ((text (first-report-text)))
        (true (search "1 link not followed, 2 summed" text))
        (true (search "End of the report: 2 files, 1 link." text))
        (true (< (search "Name: link" text) (search "Name: b.txt" text) (search "Name: sub/c.txt" text)))
        (false (search "Name: a.txt" text))
        (is equal (mapcar (lambda (name) (program-sum (tuatara.io:native (here dir name)))) '("b.txt" "sub/c.txt"))
            (after-sums text))))))

(define-test (file-sums odd-names-and-what-is-no-file)
  ;; names with a backslash, line ends, an octet that is no UTF-8 and characters that hide: each file summed, each name
  ;; on a line; a pipe named, what cannot be read told, the gravest first
  (with-test-directory (dir)
    (let ((names (list "plain" "back\\slash" (format nil "new~%line") (format nil "return~cx" #\Return) "-" " space "
                       (format nil "raw~cx" (code-char #xDCFF)) (format nil "turned~cx" (code-char #x202E)) "[a]*"))
          (native (tuatara.io:native dir)) (sums '()))
      (dolist (name names)
        (let ((fd (tuatara.io:create-free-file native (lambda (n) (declare (ignore n)) name)))
              (octets (tuatara.text:string-octets name)))
          (tuatara.io:write-octets fd octets :path name)
          (sb-posix:close fd)
          (push (tuatara.defaults::octets-sha256 octets) sums)))
      (sb-posix:mkfifo (concatenate 'string native "pipe") #o600)
      (put-file (merge-pathnames "closed" dir) "x")
      (sb-posix:chmod (concatenate 'string native "closed") 0)
      (sb-posix:mkdir (concatenate 'string native "shut") 0)
      (let ((text (unwind-protect (directory-sums dir)
                    (sb-posix:chmod (concatenate 'string native "shut") #o700)
                    ;; a name that is no UTF-8 is more than what clears a test's directory can take
                    (dolist (name names) (tuatara.io:remove-file (concatenate 'string native name))))))
        (is equal (sort sums #'string<) (sort (after-sums text) #'string<))
        (is = 12 (count-if (lambda (line) (uiop:string-prefix-p "Name: " line))
                           (uiop:split-string text :separator '(#\Newline))))
        (true (search "Result:    1 NOT SUMMED, 1 directory NOT READ, 1 not a file, 9 summed" text))
        (true (< (search "/closed" text) (search "/shut/" text) (search "/pipe" text) (search "/plain" text)))
        (true (search "  Note:         a named pipe" text))
        (true (search "End of the report: 10 files, 1 directory not read, 1 other." text))))))

(define-test (file-sums changed-gone-and-swapped)
  ;; a file that changes while it is summed, one taken away after it was met and one with another in its place are
  ;; told, the rest summed
  (with-test-directory (dir)
    (dolist (name '("1-first" "2-changes" "3-gone" "4-swapped" "5-last"))
      (put-file (merge-pathnames name dir) name))
    (let ((count 0))
      (sb-int:encapsulate 'tuatara.defaults::sum-source 'meanwhile
                          (lambda (function &rest arguments)
                            (prog1 (apply function arguments)
                              (case (incf count)
                                (1 (delete-file (merge-pathnames "3-gone" dir))
                                 (rename-file (put-file (merge-pathnames "new" dir) "4-swapped")
                                              (merge-pathnames "4-swapped" dir)))
                                (2 (put-file (merge-pathnames "2-changes" dir) "changed")))))))
    (let ((text (unwind-protect (directory-sums dir)
                  (sb-int:unencapsulate 'tuatara.defaults::sum-source 'meanwhile))))
      (true (search "Result:    3 NOT SUMMED, 2 summed" text))
      (true (search "2-changes changed while being summed" text))
      (is = 2 (length (after-sums text)))
      (true (< (search "/4-swapped" text) (search "Name: " text :start2 (search "Summed (2)" text))
               (search "/1-first" text) (search "/5-last" text)))))
  ;; one gone before it was looked at
  (with-test-directory (dir)
    (true (search "it is not there now" (sums-of (list (tuatara.io:native (merge-pathnames "none" dir))))))))

(define-test (file-sums stopped-part-of-the-way)
  ;; stopped, the report says it is not finished and has what was summed
  (with-test-directory (dir)
    (dolist (name '("a" "b" "c")) (put-file (merge-pathnames name dir) name))
    (sb-int:encapsulate 'tuatara.defaults::file-sum 'stopping
                        (lambda (function path digest &rest arguments)
                          (multiple-value-prog1 (apply function path digest arguments)
                            (setf (car (getf arguments :cancel)) t))))
    (let ((text (unwind-protect (directory-sums dir)
                  (sb-int:unencapsulate 'tuatara.defaults::file-sum 'stopping))))
      (true (search "Result:    NOT FINISHED, 1 summed" text))
      (true (search "NOT FINISHED. Stopped: the rest was not summed. There were 3 to tell of, and 1 is told of here"
                    text))
      (is = 1 (length (after-sums text))))))

(define-test (file-sums made-up-files-and-nothing)
  ;; a directory the system makes up is told, not read; an empty one says that no file was found
  (true (search "the system makes up what is in it" (sums-of (list "/proc/sys"))))
  (with-test-directory (dir)
    (true (search "Result:    no file found" (directory-sums dir)))))

(define-test (file-sums access-times-kept)
  ;; neither a file's, nor a link's, nor a directory's access time changes, and nothing is written
  (with-test-directory (dir)
    (let ((sub (concatenate 'string (tuatara.io:native dir) "sub")))
      (sb-posix:mkdir sub #o700)
      (put-file (merge-pathnames "sub/file" dir) "x")
      (sb-posix:symlink "file" (concatenate 'string sub "/link"))
      (let ((paths (list sub (concatenate 'string sub "/file") (concatenate 'string sub "/link"))))
        (flet ((times () (uiop:run-program (list* "stat" "-c" "%n %x %y %z" paths) :output :string)))
          (uiop:run-program (list* "touch" "-h" "-a" "-d" "2001-01-01" paths))
          (let ((before (times)))
            (true (search "1 link not followed, 1 summed" (sums-of (list sub))))
            (is string= before (times))))))))

(define-test (file-sums not-from-other-sources)
  ;; a list of another machine's directory, or of one as a commit left it, says why it does not sum
  (true (member 'tuatara.defaults::sha256-sum tuatara.defaults::*rimu-disk-commands*)))

(define-test (file-sums things-in-the-trash)
  ;; in the list of the trash, the thing on the line where it lies, not the list's text
  (with-operations-tree (dir)
    (with-no-report-buffers ()
      (put-in-trash "kea" (format nil "[Trash Info]~%Path=/x/kea~%DeletionDate=2026-10-07T10:00:00~%"))
      (ops-session dir (format nil "g t ~a" *sum-keys*) :width 160 :height 40)
      (true (search (format nil "Name: kea~%") (first-report-text)))
      (is equal (list (tuatara.defaults::octets-sha256 (to-octets "kea"))) (after-sums (first-report-text))))))

(define-test (file-sums preview-and-metadata-as-their-file)
  ;; with the cursor in a preview, or in a file's metadata, the whole file is summed, and said so; a text that is no
  ;; file's is said to be that
  (with-operations-tree (dir)
    (let ((sum (program-sum (tuatara.io:native (put-file (here dir "a.txt")
                                                         (make-string 3000000 :initial-element #\a))))))
      (let ((f (rimu-session-then dir "g f a . t x t RET" (format nil "C-x o ~a" *sum-keys*) :width 200)))
        (true (tuatara.frontend.fake:fake-frame-showing f (format nil "a.txt on disk: ~a" sum))))
      (let ((f (ops-session dir (format nil "g f a . t x t RET M-x ~a RET ~a" (rimu-typed "show-file-metadata")
                                              *sum-keys*)
                            :width 200)))
        (true (tuatara.frontend.fake:fake-frame-showing f (format nil "a.txt on disk: ~a" sum)))))
    (let ((f (run-keys *sum-keys* :text "abc" :width 160)))
      (true (tuatara.frontend.fake:fake-frame-showing f "SHA-256 of *scratch*'s text (3 octets), not of a file: ")))))

(define-test (file-sums beside-the-preview)
  ;; shown across the bottom, the list and its preview left as they are, the next report in the same place, the preview
  ;; still following the list, in a wide and a narrow window; with no room, said so and nothing covered
  (with-operations-tree (dir)
    (dolist (size '((160 . 40) (70 . 40)))
      (with-no-report-buffers ()
        (let* ((editor (nth-value 1 (rimu-session-then dir "g f a . t x t RET"
                                                       (list *sum-keys* "g f b . t x t RET" *sum-keys*)
                                                       :width (car size) :height (cdr size))))
               (shown (mapcar (lambda (window) (tuatara.buffer:buffer-name (tuatara.display:window-buffer window)))
                              (tuatara.command:editor-windows editor))))
          (is = 2 (length (report-buffers)))
          (true (find-if (lambda (name) (search "b.txt (preview" name)) shown) "~a: ~a" size shown)
          (true (member "*Files summed: b.txt*" shown :test #'string=) "~a: ~a" size shown)
          (is = 3 (length shown)))))
    (with-no-report-buffers ()
      (multiple-value-bind (f editor) (ops-session dir (format nil "g f a . t x t RET ~a" *sum-keys*)
                                              :width 160 :height 6)
        (true (tuatara.frontend.fake:fake-frame-showing f "no room to show it"))
        (is = 1 (length (report-buffers)))
        (false (find (first (report-buffers)) (tuatara.command:editor-windows editor)
                     :key #'tuatara.display:window-buffer))))))

(define-test (sums-report saved-by-hand)
  ;; C-x C-s in the report asks for a name and writes a new file, never over one, and says its sum; not in evidence
  (with-operations-tree (dir)
    (with-no-report-buffers ()
      (flet ((save (name)
               (ops-session dir (list (format nil "g f a . t x t RET ~a C-x o C-x C-s" *sum-keys*)
                                      (lambda () nil)
                                      (format nil "C-a C-k ~a C-j" (rimu-typed (tuatara.io:native (here dir name)))))
                            :width 250 :height 40)))
        (put-file (here dir "taken.txt") "mine")
        (let ((f (save "taken.txt")) (path (tuatara.io:native (here dir "taken (2).txt"))))
          (is string= "mine" (file-text (here dir "taken.txt")))
          (true (search "Name: a.txt" (file-text path)))
          (true (tuatara.frontend.fake:fake-frame-showing f (format nil "its SHA-256 ~a" (program-sum path)))))
        (ensure-directories-exist (here dir "case/evidence/"))
        (let ((old tuatara-user:*evidence-directories*))
          (setf tuatara-user:*evidence-directories* (list (tuatara.io:native (here dir "case/evidence/"))))
          (unwind-protect (save "case/evidence/r.txt")
            (setf tuatara-user:*evidence-directories* old)))
        (is equal '() (directory-names (here dir "case/evidence/")))))))

(defun with-each-summed (function made)
  "Call MADE with no arguments, FUNCTION called with 1, 2 and so on just after each file it sums."
  (let ((count 0))
    (sb-int:encapsulate 'tuatara.defaults::file-sum 'between
                        (lambda (file-sum &rest arguments)
                          (multiple-value-prog1 (apply file-sum arguments) (funcall function (incf count)))))
    (unwind-protect (funcall made)
      (sb-int:unencapsulate 'tuatara.defaults::file-sum 'between))))

;; Regression: a sum stood beside the size the file had when its directory was listed.
(define-test (file-sums size-of-what-was-summed)
  ;; a file that grew after it was listed is told with the size it had when it was summed; one the system makes up,
  ;; whose size it gives as 0, with the octets read
  (with-test-directory (dir)
    (put-file (merge-pathnames "1-first" dir) "x")
    (put-file (merge-pathnames "2-log" dir) "short")
    (uiop:run-program (list "touch" "-d" "2001-01-01" (tuatara.io:native (merge-pathnames "2-log" dir))))
    (let* ((text (with-each-summed (lambda (count)
                                     (when (= count 1)
                                       (put-file (merge-pathnames "2-log" dir)
                                                 (make-string 5005 :initial-element #\y))))
                   (lambda () (directory-sums dir))))
           (log (subseq text (search "/2-log" text))))
      (true (search "  Size:         5,005 octets" log))
      (false (search "2001-01-01" log))
      (is string= (program-sum (tuatara.io:native (merge-pathnames "2-log" dir))) (second (after-sums text)))))
  (let ((text (sums-of (list "/proc/version"))))
    (true (search (format nil "  Size:         ~:d octets~%"
                          (length (alexandria:read-file-into-byte-vector "/proc/version")))
                  text))))

;; Regression: a file taken away between two readings of its directory was told of nowhere.
(define-test (file-sums gone-since-listed)
  ;; taken away once it was listed, before anything is summed: named, and why
  (with-test-directory (dir)
    (dolist (name '("a" "b" "c")) (put-file (merge-pathnames name dir) name))
    (sb-int:encapsulate 'tuatara.defaults::sum-listed-files 'gone
                        (lambda (function &rest arguments)
                          (delete-file (merge-pathnames "b" dir))
                          (apply function arguments)))
    (let ((text (unwind-protect (directory-sums dir)
                  (sb-int:unencapsulate 'tuatara.defaults::sum-listed-files 'gone))))
      (true (search "Result:    1 NOT SUMMED, 2 summed" text))
      (true (< (search "/b" text) (search "none made" text) (search "/a" text)))
      (true (search "End of the report: 3 files." text)))))

(define-test (file-sums came-after-it-was-looked-for)
  ;; as the head of the report says: a file that comes once the directories are listed and those chosen are looked for
  ;; is not in the report, and one chosen by name is told as not there
  (with-test-directory (dir)
    (put-file (ensure-directories-exist (merge-pathnames "sub/there" dir)) "x")
    (sb-int:encapsulate 'tuatara.defaults::sum-listed-files 'came
                        (lambda (function &rest arguments)
                          (dolist (name '("sub/new" "chosen")) (put-file (merge-pathnames name dir) name))
                          (apply function arguments)))
    (let ((text (unwind-protect (sums-of (loop for name in '("sub" "chosen")
                                               collect (tuatara.io:native (merge-pathnames name dir))))
                  (sb-int:unencapsulate 'tuatara.defaults::sum-listed-files 'came))))
      (true (search "Result:    1 NOT SUMMED, 1 summed" text) "~a" text)
      (true (< (search "Name: chosen" text) (search "it is not there now" text) (search "Name: sub/there" text)))
      (false (search "sub/new" text)))))

(define-test (file-sums chosen-in-a-directory-also-chosen)
  ;; a file chosen by itself and with its directory is told of once, and also when it is gone, or when its directory
  ;; cannot be read
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames "sub/" dir))
    (put-file (merge-pathnames "sub/there" dir) "x")
    (flet ((path (name) (tuatara.io:native (merge-pathnames name dir))))
      (let ((text (sums-of (list (path "sub") (path "sub/there") (path "sub/gone")))))
        (true (search "Result:    1 NOT SUMMED, 1 summed" text))
        (true (< (search "Name: sub/gone" text) (search "it is not there now" text) (search "Name: sub/there" text)))
        (true (search "End of the report: 2 files." text)))
      (sb-posix:chmod (path "sub") #o300)
      (let ((text (unwind-protect (sums-of (list (path "sub") (path "sub/there")))
                    (sb-posix:chmod (path "sub") #o700))))
        (true (search "Result:    1 directory NOT READ, 1 summed" text))))))

(define-test (file-sums another-directory-in-its-place)
  ;; a directory put in the place of the one met, before it is read, is not read
  (with-test-directory (dir)
    (dolist (name '("sub/mine" "other/secret"))
      (put-file (ensure-directories-exist (merge-pathnames name dir)) "x"))
    (flet ((path (name) (tuatara.io:native (merge-pathnames name dir))))
      (sb-int:encapsulate 'tuatara.io:directory-entries 'swapped
                          (lambda (function directory &rest arguments)
                            (when (uiop:string-suffix-p directory "/sub/")
                              (sb-posix:rename (path "sub") (path "away"))
                              (sb-posix:rename (path "other") (path "sub")))
                            (apply function directory arguments)))
      (let ((text (unwind-protect (sums-of (list (path "sub")))
                    (sb-int:unencapsulate 'tuatara.io:directory-entries 'swapped))))
        (false (search "secret" text))
        (true (search "Result:    1 directory NOT READ" text))
        (true (search "it is another directory now" text))))))

(define-test (file-sums what-could-not-be-examined)
  ;; an entry the system tells nothing of is named
  (with-test-directory (dir)
    (dolist (name '("a" "b")) (put-file (merge-pathnames name dir) name))
    (sb-int:encapsulate 'tuatara.io:directory-entries 'unexamined
                        (lambda (function &rest arguments)
                          (mapcar (lambda (entry) (if (string= "a" (first entry)) (list "a" :other 0 :other nil) entry))
                                  (apply function arguments))))
    (let ((text (unwind-protect (directory-sums dir)
                  (sb-int:unencapsulate 'tuatara.io:directory-entries 'unexamined))))
      (true (search "Result:    1 NOT SUMMED, 1 summed" text))
      (true (search "  Note:         it could not be examined" text)))))

(define-test (file-sums list-longer-than-memory-holds)
  ;; the files listed are kept on the disk past what memory holds, and each is summed all the same; when the disk takes
  ;; no more, the report is not finished and says why
  (with-test-directory (dir)
    (dotimes (i 300) (put-file (merge-pathnames (format nil "file-~3,'0d" i) dir) (princ-to-string i)))
    (let ((tuatara.defaults::*spool-held-octets* 5000))
      (let ((job (tuatara.defaults::file-sums-job-for nil (list (string-right-trim "/" (tuatara.io:native dir))))))
        (tuatara.defaults::work-out-file-sums job)
        (let ((text (report-text (tuatara.defaults::file-sums-job-report job))))
          (is = 300 (length (after-sums text)))
          (true (search "End of the report: 300 files." text))))
      (sb-int:encapsulate 'tuatara.io:open-scratch-file 'full
                          (lambda (function &rest arguments)
                            (declare (ignore function arguments))
                            (error 'tuatara.io:file-system-error :operation "write" :path "x"
                                                                 :reason "the drive is full")))
      (let ((job (tuatara.defaults::file-sums-job-for nil (list (string-right-trim "/" (tuatara.io:native dir))))))
        (unwind-protect (fail (tuatara.defaults::work-out-file-sums job) 'tuatara.io:file-system-error)
          (sb-int:unencapsulate 'tuatara.io:open-scratch-file 'full))
        (let ((text (report-text (tuatara.defaults::file-sums-job-report job))))
          (true (search "Result:    NOT FINISHED" text))
          (true (search "the drive is full" text)))))))

;; Regression: a file marked in another directory and gone since was left out without a word.
(define-test (file-sums marked-and-gone)
  ;; every file marked is told of: one marked in another directory and gone, one marked here and gone when the list was
  ;; read again, and one not shown; with marks elsewhere alone, the file on the line is not summed
  (with-operations-tree (dir)
    (put-file (here dir "sub/.hidden") "h")
    (with-no-report-buffers ()
      (let ((tuatara-user:*rimu-dotfiles* t) (gone (lambda () (delete-file (here dir "a.txt")) nil)))
        (ops-session dir (list "g f a . t x t RET m g f b . t x t RET m" gone
                               (format nil "g f s u b RET RET g f c . t x t RET m ~a" *sum-keys*))
                     :width 160)
        (let ((text (first-report-text)))
          (true (search "Result:    1 NOT SUMMED, 2 summed" text) "~a" text)
          (true (< (search "Name: a.txt" text) (search "Name: b.txt" text) (search "Name: sub/c.txt" text)))
          (true (search "End of the report: 3 files." text)))))
    (with-no-report-buffers ()
      (put-file (here dir "a.txt") "alpha")
      (ops-session dir (list "g f a . t x t RET m" (lambda () (delete-file (here dir "a.txt")) nil)
                             "r" (laid-out-again) (format nil "g f b . t x t RET ~a" *sum-keys*))
                   :width 160)
      (let ((text (first-report-text)))
        (true (search "Name: a.txt" text) "~a" text)
        (false (search "Name: b.txt" text))))))
