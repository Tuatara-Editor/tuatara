;;;; test/rimu-found.lisp --- Rimu lists of files found: by name, by text, and duplicates.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test rimu-found
  :description "M-x rimu-find lists the files under a directory whose names match a pattern,
rimu-find-text those whose text matches, rimu-duplicates the files the same as another in groups:
rimu lists whose names are paths, found in the background, the operations working on them, g r
finding them again, a file gone leaving the list.")

(defun searches-done ()
  "True when no rimu search runs or waits to be shown."
  (notany (lambda (job) (typep job 'tuatara.defaults::rimu-search)) tuatara.runtime:*jobs*))

(defun after-searches (keys)
  "An action for QUEUE-TEST-KEYS that waits for the rimu searches to be shown,
then has KEYS typed."
  (let ((start (get-internal-real-time)))
    (labels ((check ()
               (let ((f (tuatara.command:editor-frontend tuatara.command:*editor*)))
                 (if (and (not (searches-done))
                          (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second)))
                     (progn (sleep 0.02) (tuatara.frontend.fake:fake-queue-event f #'check))
                     ;; one tick more, for the job to be taken in
                     (progn (tuatara.frontend.fake:fake-queue-event f (lambda () nil))
                            (tuatara.frontend.fake:fake-queue-keys f keys))))))
      #'check)))

(defun found-session (command directory answer &optional (then "") (prefix ""))
  "Run M-x COMMAND on DIRECTORY with ANSWER to its second question (none when
NIL), wait for what it finds, then type THEN; PREFIX typed before M-x.
Returns the frontend and the editor."
  (rimu-forget)
  (let ((tuatara-user:*rimu-preview* nil))
    (run-keys (list (format nil "~@[~a ~]M-x ~a RET C-a C-k ~a C-j~@[ ~a RET~]"
                            (and (plusp (length prefix)) prefix) (rimu-typed command)
                            (rimu-typed (namestring directory)) (and answer (rimu-typed answer)))
                    (after-searches (if (plusp (length then)) then "C-l")))
              :width 120 :height 30)))

(defmacro with-found-tree ((directory) &body body)
  "Run BODY with DIRECTORY a new directory holding box/ with notes.txt
\(\"apple pie\"), copy.txt and deep/again.txt (\"same text\"), other.txt
\(\"same size\"), .hidden.txt and deep/report.TXT, and a trash of its own
\(XDG_DATA_HOME in it, outside box/), no drive's trash seen."
  (let ((old (gensym "OLD")))
    `(with-test-directory (,directory)
       (ensure-directories-exist (merge-pathnames "box/deep/" ,directory))
       (loop for (name text) in '(("box/notes.txt" "apple pie") ("box/copy.txt" "same text")
                                  ("box/deep/again.txt" "same text") ("box/other.txt" "same size")
                                  ("box/.hidden.txt" "same text") ("box/deep/report.TXT" "pear"))
             do (alexandria:write-string-into-file text (merge-pathnames name ,directory)))
       (let ((,old (sb-posix:getenv "XDG_DATA_HOME")))
         (sb-posix:setenv "XDG_DATA_HOME" (namestring (merge-pathnames "data/" ,directory)) 1)
         (unwind-protect (let ((tuatara.defaults::*mounts-file* (namestring (merge-pathnames "no-drives" ,directory))))
                           ,@body)
           (if ,old (sb-posix:setenv "XDG_DATA_HOME" ,old 1) (sb-posix:unsetenv "XDG_DATA_HOME")))))))

(defun line-with (lines text)
  "The first of LINES holding TEXT."
  (find-if (lambda (l) (search text l)) lines))

(define-test (rimu-found search-stopped-as-any-job)
  ;; a list no longer of files found stops its search as any job is stopped, a matcher in the middle of a
  ;; file cut short with it
  (let* ((buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "found")))
         (job (tuatara.defaults::make-rimu-search buffer '(:kind :name)))
         (stopped '()))
    (setf (tuatara.buffer:buffer-local buffer 'tuatara.defaults::rimu-search) job
          (tuatara.buffer:buffer-local buffer 'tuatara.defaults::rimu-found) '(:kind :name))
    (sb-int:encapsulate 'tuatara.runtime:job-stop 'stops-seen (lambda (function job)
                                                            (push job stopped)
                                                            (funcall function job)))
    (unwind-protect (tuatara.defaults::rimu-forget-found buffer)
      (sb-int:unencapsulate 'tuatara.runtime:job-stop 'stops-seen)
      (tuatara.buffer:kill-buffer buffer))
    (is equal (list job) stopped)
    (true (car (tuatara.runtime:job-cancel job)))
    (false (tuatara.defaults::rimu-found-p buffer))))

(define-test (rimu-found by-name)
  (with-found-tree (dir)
    (let ((box (merge-pathnames "box/" dir)))
      ;; any case, paths from the directory, hidden names left out
      (multiple-value-bind (f editor) (found-session "rimu-find" box "*.txt")
        (declare (ignore f))
        (let ((lines (rimu-lines editor)))
          (true (line-with lines "5 found: *.txt in"))
          (true (line-with lines "deep/again.txt"))
          (true (line-with lines "deep/report.TXT"))
          (true (line-with lines "notes.txt"))
          (false (line-with lines ".hidden.txt"))))
      ;; a capital letter asks for that case; directories match too
      (multiple-value-bind (f editor) (found-session "rimu-find" box "*.TXT")
        (declare (ignore f))
        (let ((lines (rimu-lines editor)))
          (true (line-with lines "deep/report.TXT"))
          (false (line-with lines "notes.txt"))))
      (multiple-value-bind (f editor) (found-session "rimu-find" box "de*")
        (declare (ignore f))
        (true (line-with (rimu-lines editor) "  deep")))
      ;; C-u: hidden names too
      (multiple-value-bind (f editor) (found-session "rimu-find" box "*.txt" "" "C-u")
        (declare (ignore f))
        (true (line-with (rimu-lines editor) ".hidden.txt"))))))

(define-test (rimu-found by-text)
  (with-found-tree (dir)
    (multiple-value-bind (f editor) (found-session "rimu-find-text" (merge-pathnames "box/" dir) "apple")
      (declare (ignore f))
      (let ((lines (rimu-lines editor)))
        (true (line-with lines "1 found: files holding apple"))
        (true (line-with lines "notes.txt"))
        (false (line-with lines "copy.txt"))))))

(define-test (rimu-found works-as-a-list)
  (with-found-tree (dir)
    (let ((box (merge-pathnames "box/" dir)))
      ;; RET opens a file found by its path
      (multiple-value-bind (f editor) (found-session "rimu-find" box "again*" "g f d e e p / a g a i n . t x t RET RET")
        (declare (ignore f))
        (is string= "same text" (session-text editor)))
      ;; D puts it in the trash, and the list keeps up
      (multiple-value-bind (f editor) (found-session "rimu-find" box "*.txt" "g f d e e p / a g a i n . t x t RET D y")
        (declare (ignore f))
        (loop repeat 200 while (find-if #'tuatara.defaults::rimu-operation-p tuatara.runtime:*jobs*) do (sleep 0.02))
        (false (probe-file (merge-pathnames "deep/again.txt" box)))
        (true (line-with (rimu-lines editor) "notes.txt")))
      ;; C-x C-q is for a directory's own list
      (multiple-value-bind (f editor) (found-session "rimu-find" box "*.txt" "C-x C-q")
        (declare (ignore editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "Names are edited in a directory's own list"))))))

(define-test (rimu-found renamed-and-recorded)
  ;; a file renamed in a list of files found, its name there its path from the directory searched, stays in the list
  ;; under its new name with point on it, so that a play goes on with it, and as often as asked; a new file is none of
  ;; those found, and leaves point where it was
  (loop for (keys count marked) in '(("R C-e 2 C-j d" 1 ("deep/again.txt2")) ("a n e w C-j d" 1 ("deep/again.txt"))
                                     ("R C-e 2 C-j d k k" 2 ("copy.txt2" "deep/again.txt2")))
        do (with-found-tree (dir)
             (let ((box (namestring (merge-pathnames "box/" dir))) (tuatara.defaults::*save-wait* 10))
               (tuatara-user:define-recorded-keys 'tuatara-user::test-recorded-found keys)
               (let* ((editor (nth-value 1 (found-session
                                            "rimu-find" box "*.txt"
                                            (format nil "g f d e e p / a g a i n . t x t RET C-u ~d M-x ~a RET" count
                                                    (rimu-typed "test-recorded-found")))))
                      (said (session-message editor)))
                 (false (search "topped" said) "~a: ~a" keys said)
                 (is equal marked (sort (mapcar (lambda (path) (enough-namestring path box))
                                                (alexandria:hash-table-keys
                                                 (tuatara.defaults::rimu-marks (session-buffer editor))))
                                        #'string<)
                     "~a: ~a" keys said))))))

(define-test (rimu-found shown-in-the-preview-window)
  ;; C-o with the preview on shows the file found in the preview's window: the list and that one window
  (with-found-tree (dir)
    (rimu-forget)
    (unwind-protect
         (let ((tuatara-user:*rimu-preview* t)
               (tuatara-user:*rimu-preview-delay* 0))
           (multiple-value-bind (f editor)
               (run-keys (list (format nil "M-x ~a RET C-a C-k ~a C-j ~a RET" (rimu-typed "rimu-find")
                                       (rimu-typed (namestring (merge-pathnames "box/" dir))) (rimu-typed "*.txt"))
                               (after-searches "g f n o t e s . t x t RET C-o"))
                         :width 120 :height 30)
             (declare (ignore f))
             (is = 2 (length (tuatara.command:editor-windows editor)))
             (is equal '("notes.txt") (loop for window in (tuatara.command:editor-windows editor)
                                            unless (eq window (tuatara.command:editor-window editor))
                                              collect (tuatara.buffer:buffer-name (tuatara.display:window-buffer window))))
             (true (tuatara.defaults::rimu-found-p (tuatara.display:window-buffer (tuatara.command:editor-window editor))))))
      (kill-buffers-under dir)
      (rimu-forget))))

(define-test (rimu-found same-files-grouped)
  (with-found-tree (dir)
    (let ((box (merge-pathnames "box/" dir)))
      ;; same size and same text: a group; same size alone is not enough
      (multiple-value-bind (f editor) (found-session "rimu-duplicates" box nil)
        (declare (ignore f))
        (let ((lines (rimu-lines editor)))
          (true (line-with lines "2 files the same as another, in 1 group; the copies take 9 B"))
          (true (line-with lines "copy.txt"))
          (true (line-with lines "deep/again.txt"))
          (false (line-with lines "other.txt"))
          (false (line-with lines "notes.txt"))))
      ;; C-u: the hidden one joins the group
      (multiple-value-bind (f editor) (found-session "rimu-duplicates" box nil "" "C-u")
        (declare (ignore f))
        (true (line-with (rimu-lines editor) "3 files the same as another")))
      ;; a group left with one file leaves the list
      (let* ((directory (namestring box))
             (entries (vector (tuatara.defaults::rimu-found-entry directory "copy.txt")
                              (tuatara.defaults::rimu-found-entry directory "deep/again.txt")))
             (listing (tuatara.defaults::make-rimu-listing directory entries nil nil "" (vector 1 1))))
        (delete-file (merge-pathnames "copy.txt" box))
        (is = 0 (length (tuatara.defaults::rimu-listing-entries (tuatara.defaults::rimu-found-again listing))))))))

(defun copies-listed (directory masters &key hidden)
  "The search for copies of MASTERS, full names, under DIRECTORY, done here: what
it lists, each (NAME MASTER), and the line under the list."
  (let* ((spec (list :kind :duplicates :directory directory :roots (list directory) :hidden hidden
                     :masters masters :same (make-hash-table :test 'equal)))
         (listing (tuatara.defaults::rimu-search-found (tuatara.defaults::make-rimu-search nil spec))))
    (values (loop for entry across (tuatara.defaults::rimu-listing-entries listing)
                  for name = (tuatara.io:listed-name entry)
                  collect (list name (tuatara.io:native-file-name (gethash name (getf spec :same)))))
            (tuatara.defaults::rimu-listing-found listing)
            listing spec)))

(define-test (rimu-found copies-of-masters)
  ;; with masters given only the files the same as one are listed, a master and its hard links never
  (with-found-tree (dir)
    (let* ((box (namestring (merge-pathnames "box/" dir)))
           (copy (concatenate 'string box "copy.txt"))
           (apart (put-file (merge-pathnames "apart.txt" dir) "apple pie")))
      (multiple-value-bind (listed words) (copies-listed box (list copy))
        (is equal '(("deep/again.txt" "copy.txt")) listed)
        (is string= "1 file the same as copy.txt; names starting with a dot not looked at" words))
      (multiple-value-bind (listed words) (copies-listed box (list copy) :hidden t)
        (is equal '(".hidden.txt" "deep/again.txt") (sort (mapcar #'first listed) #'string<))
        (is string= "2 files the same as copy.txt" words))
      ;; several, one outside the directory; a link to a master is the master
      (sb-posix:link (namestring apart) (concatenate 'string box "link.txt"))
      (multiple-value-bind (listed words) (copies-listed box (list (namestring apart) copy))
        (is equal '(("deep/again.txt" "copy.txt") ("notes.txt" "apart.txt")) (sort listed #'string< :key #'first))
        (true (search "2 files the same as one of the 2 masters" words) "~a" words))
      ;; an empty master has empty copies
      (put-file (merge-pathnames "none.txt" dir) "")
      (put-file (merge-pathnames "box/empty.txt" dir) "")
      (is equal '(("empty.txt" "none.txt")) (copies-listed box (list (namestring (merge-pathnames "none.txt" dir)))))
      ;; none
      (multiple-value-bind (listed words) (copies-listed box (list (concatenate 'string box "other.txt")))
        (false listed)
        (true (uiop:string-prefix-p "No file the same as other.txt" words) "~a" words))
      ;; looked at again, a lone copy stays and those gone are not counted
      (multiple-value-bind (listed words listing spec) (copies-listed box (list copy) :hidden t)
        (declare (ignore listed words))
        (delete-file (concatenate 'string box "deep/again.txt"))
        (is string= "1 file the same as copy.txt"
            (tuatara.defaults::rimu-listing-found (tuatara.defaults::rimu-found-again listing spec)))))))

(define-test (rimu-found copies-not-read-are-counted)
  ;; a file of a master's size that cannot be read is said, as it may be a copy; a master not read is refused
  (with-found-tree (dir)
    (let* ((box (namestring (merge-pathnames "box/" dir))) (unread "again.txt"))
      (sb-int:encapsulate 'tuatara.defaults::file-sha256 'not-read
                          (lambda (function path &rest arguments)
                            (unless (string= unread (tuatara.io:native-file-name path))
                              (apply function path arguments))))
      (unwind-protect
           (flet ((copies () (copies-listed box (list (concatenate 'string box "copy.txt")))))
             (multiple-value-bind (listed words) (copies)
               (false listed)
               (true (search "copy.txt; 1 could not be read" words) "~a" words))
             (setf unread "copy.txt")
             (fail (copies) 'tuatara.runtime:refusal))
        (sb-int:unencapsulate 'tuatara.defaults::file-sha256 'not-read)))))

(define-test (rimu-found copies-of-a-master-marked)
  ;; a master marked with C-c * in a list: M-x rimu-duplicates names it and lists its copies
  (with-found-tree (dir)
    (let ((box (namestring (merge-pathnames "box/" dir))) (tuatara-user:*rimu-preview* nil))
      (rimu-forget)
      (multiple-value-bind (f editor)
          (run-keys (list (format nil "C-x d C-a C-k ~a C-j g f c o p y . t x t RET C-c * M-x ~a RET C-a C-k ~a C-j"
                                  (rimu-typed box) (rimu-typed "rimu-duplicates") (rimu-typed box))
                          (after-searches "C-l"))
                    :width 120 :height 30)
        (declare (ignore f))
        (true (uiop:string-prefix-p "*Copies of copy.txt in " (tuatara.buffer:buffer-name (session-buffer editor))))
        (let ((lines (rimu-lines editor)))
          (true (line-with lines "1 file the same as copy.txt") "~{~a~%~}" lines)
          (true (line-with lines "deep/again.txt"))))
      (rimu-forget))))

(define-test (rimu-found from-marked-directories)
  (with-found-tree (dir)
    (let ((box (merge-pathnames "box/" dir)))
      (alexandria:write-string-into-file "same text" (merge-pathnames "box/deep/third.txt" dir))
      ;; with deep/ marked, only what is under it is compared
      (multiple-value-bind (f editor)
          (let ((tuatara-user:*rimu-preview* nil))
            (rimu-forget)
            (run-keys (list (format nil "C-x d C-a C-k ~a C-j g f d e e p RET m M-x ~a RET"
                                    (rimu-typed (namestring box)) (rimu-typed "rimu-duplicates"))
                            (after-searches "C-l"))
                      :width 120 :height 30))
        (declare (ignore f))
        (let ((lines (rimu-lines editor)))
          (true (line-with lines "2 files the same as another"))
          (true (line-with lines "deep/again.txt"))
          (true (line-with lines "deep/third.txt"))
          (false (line-with lines "copy.txt")))))))

(define-test (rimu-found given-files-in-order)
  (with-found-tree (dir)
    ;; given files of two directories, in groups and an order of their own (not by name), the
    ;; first group alone a line apart; each named by its path from the directory both are in
    (let ((box (namestring (merge-pathnames "box/" dir))))
      (rimu-forget)
      (multiple-value-bind (f editor)
          (run-keys (list (lambda ()
                            (tuatara.defaults::rimu-show-paths
                             (list (list (concatenate 'string box "other.txt"))
                                   (list (concatenate 'string box "notes.txt")
                                         (concatenate 'string box "deep/again.txt")))
                             :name "*given*" :words "Three files given" :safe t))
                          (after-searches "g r")
                          (after-searches "C-l"))
                    :width 120 :height 30)
        (declare (ignore f))
        (let* ((lines (rimu-lines editor))
               (other (position-if (lambda (l) (search "other.txt" l)) lines))
               (notes (position-if (lambda (l) (search "notes.txt" l)) lines))
               (again (position-if (lambda (l) (search "deep/again.txt" l)) lines)))
          ;; read again (g r), the words given kept, the group of one and the order with it
          (true (line-with lines "Three files given") "~{~a~%~}" lines)
          (true (and other notes again (< other notes again)) "~{~a~%~}" lines)
          (is string= "" (string-trim " " (nth (1- notes) lines)))
          (true (tuatara.io:safe-visit-p (session-buffer editor)))
          (false (line-with lines "copy.txt"))
          ;; looked at again, as after an operation: the words given stay
          (is string= "Three files given"
              (tuatara.defaults::rimu-listing-found
               (tuatara.defaults::rimu-found-again
                (tuatara.buffer:buffer-local (session-buffer editor) 'tuatara.defaults::rimu-listing)))))))))

(define-test (rimu-found update-before-anything-found)
  ;; a list of files found with nothing found yet is left as it is: no work begun, no newer
  ;; generation making the work under way look stale
  (let ((buffer (tuatara.buffer:make-buffer "*found-nothing-yet*")))
    (unwind-protect
         (progn
           (setf (tuatara.buffer:buffer-local buffer 'tuatara.defaults::rimu-found) (list :kind :name)
                 (tuatara.buffer:buffer-local buffer 'tuatara.defaults::rimu-generation) 5)
           (tuatara.defaults::rimu-update buffer)
           (is = 5 (tuatara.buffer:buffer-local buffer 'tuatara.defaults::rimu-generation))
           (false (tuatara.buffer:buffer-local buffer 'tuatara.defaults::rimu-job)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (rimu-found duplicates-differing-early-not-read-whole)
  ;; files of one size whose starts differ are never summed whole; those alike are
  (with-test-directory (dir)
    (let* ((directory (namestring dir))
           (size (* 3 tuatara.defaults::*rimu-head-octets*))
           (sums '()))
      (flet ((file (name first)
               (put-file (merge-pathnames name dir)
                         (concatenate 'string (string first) (make-string (1- size) :initial-element #\x)))))
        (file "a.bin" #\a)
        (file "b.bin" #\b)
        (file "c.bin" #\c)
        (file "c-again.bin" #\c))
      (sb-int:encapsulate 'tuatara.defaults::file-sha256 'count-sums
                          (lambda (function path &rest arguments)
                            (push (tuatara.io:native-file-name path) sums)
                            (apply function path arguments)))
      (unwind-protect
           (let ((listing (tuatara.defaults::rimu-search-found
                           (tuatara.defaults::make-rimu-search
                            nil (list :kind :duplicates :directory directory :roots (list directory))))))
             (is equal '("c-again.bin" "c.bin")
                 (sort (map 'list #'tuatara.io:listed-name (tuatara.defaults::rimu-listing-entries listing))
                       #'string<)))
        (sb-int:unencapsulate 'tuatara.defaults::file-sha256 'count-sums))
      (is equal '("c-again.bin" "c.bin") (sort sums #'string<)))))

(define-test (rimu-found text-search-leaves-links-to-files-out)
  ;; a search for files by their text never reads a link in the tree to a file outside it
  (with-test-directory (outside)
    (with-test-directory (dir)
      (let ((directory (namestring dir))
            (secret (put-file (merge-pathnames "secret.txt" outside) (format nil "kiwi from outside~%"))))
        (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%"))
        (sb-posix:symlink (namestring secret) (concatenate 'string directory "notes.txt"))
        (let ((listing (tuatara.defaults::rimu-search-found
                        (tuatara.defaults::make-rimu-search nil (list :kind :text :directory directory :text "kiwi")))))
          (is equal '("a.txt") (map 'list #'tuatara.io:listed-name (tuatara.defaults::rimu-listing-entries listing))))))))

;; A file that may hold the text and was not searched whole is counted in the line under the list, once each search.
(define-test (rimu-found files-not-searched-said)
  (with-test-directory (dir)
    (let ((directory (namestring dir)) (tuatara.defaults::*search-disk-longest-line* 1000)
          (tuatara.defaults::*search-disk-piece* 4096))
      (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%"))
      (put-file (merge-pathnames "b.bin" dir) (format nil "kiwi~c~c" (code-char 0) (code-char 1)))
      (let* ((spec (list :kind :text :directory directory :text "kiwi" :unread (list 0)))
             (words "1 found: "))
        (loop repeat 2
              for listing = (tuatara.defaults::rimu-search-found (tuatara.defaults::make-rimu-search nil spec))
              for found = (tuatara.defaults::rimu-listing-found listing)
              do (is eql 0 (search words found) "~a" found)
                 (true (search "; 1 not searched whole: no text, unreadable or a line too long" found) "~a" found)
                 ;; and again once its files are looked at
                 (is string= found (tuatara.defaults::rimu-listing-found
                                    (tuatara.defaults::rimu-found-again listing spec))))))))

(define-test (rimu-found count-said-again)
  ;; a list of files found, looked at again after one went, says how many it lists now
  (with-test-directory (dir)
    (let* ((directory (namestring dir))
           (spec (list :kind :name :pattern "*.txt" :directory directory)))
      (put-file (merge-pathnames "a.txt" dir) "a")
      (put-file (merge-pathnames "b.txt" dir) "b")
      (let ((listing (tuatara.defaults::make-rimu-listing
                      directory
                      (vector (tuatara.defaults::rimu-found-entry directory "a.txt")
                              (tuatara.defaults::rimu-found-entry directory "b.txt"))
                      nil nil (tuatara.defaults::rimu-found-words 2 spec t) nil t)))
        (delete-file (merge-pathnames "b.txt" dir))
        (let ((again (tuatara.defaults::rimu-found-again listing spec)))
          (is string= (tuatara.defaults::rimu-found-words 1 spec t) (tuatara.defaults::rimu-listing-found again))
          ;; and once more, still said to be stopped
          (is string= (tuatara.defaults::rimu-found-words 1 spec t)
              (tuatara.defaults::rimu-listing-found (tuatara.defaults::rimu-found-again again spec))))))))

(define-test (rimu-found directory-named-stopped)
  ;; a search that ran to its end in a directory whose name ends as the words for a stopped one do is not said to be
  ;; stopped once its files are looked at again
  (with-test-directory (dir)
    (let* ((directory (ensure-directories-exist (concatenate 'string (tuatara.io:native dir) "work (stopped)/")))
           (spec (list :kind :name :pattern "*.txt" :directory (string-right-trim "/" directory))))
      (put-file (concatenate 'string directory "a.txt") "a")
      (let ((words (tuatara.defaults::rimu-found-words 1 spec nil)))
        (is string= words
            (tuatara.defaults::rimu-listing-found
             (tuatara.defaults::rimu-found-again
              (tuatara.defaults::make-rimu-listing
               directory (vector (tuatara.defaults::rimu-found-entry directory "a.txt")) nil nil words)
              spec)))))))

(define-test (rimu-found nothing-found-on-another-machine)
  ;; a directory on another machine typed for a search is refused, not searched here and said empty
  (sb-int:encapsulate 'tuatara.defaults::read-native-path 'typed (lambda (function prompt &rest keys)
                                                                    (declare (ignore function prompt keys))
                                                                    "/ssh:host:/x/"))
  (unwind-protect (fail (tuatara.defaults::rimu-search-directory "Find in: "))
    (sb-int:unencapsulate 'tuatara.defaults::read-native-path 'typed)))

(define-test (rimu-found given-file-renamed)
  ;; a file given twice has both its lines follow it under its new name; files renamed by hand while the list is still
  ;; being read again after the one before all stay in it
  (with-found-tree (dir)
    (let ((box (namestring (merge-pathnames "box/" dir))) (free nil) (began nil))
      (flet ((in-box (name) (concatenate 'string box name))
             (shown () (rimu-lines tuatara.command:*editor*))
             (times (text lines) (count-if (lambda (line) (search text line)) lines)))
        (let ((lines nil))
          (run-keys (list (lambda ()
                            (tuatara.defaults::rimu-show-paths
                             (list (list (in-box "notes.txt") (in-box "other.txt")) (list (in-box "notes.txt")))
                             :name "*given*"))
                          (work-taken-in) "g f n o t e s RET R C-a C-k p e a r . t x t C-j" (work-taken-in)
                          (lambda () (setf lines (shown))))
                    :width 120 :height 30)
          (is = 2 (times "pear.txt" lines) "~{~a~%~}" lines)
          (is = 0 (times "notes.txt" lines) "~{~a~%~}" lines))
        (rimu-forget)
        (sb-int:encapsulate 'tuatara.defaults::rimu-found-again 'held
                            (lambda (inner &rest arguments)
                              (when began (loop until free do (sleep 0.01)))
                              (apply inner arguments)))
        (unwind-protect
             (let ((lines nil))
               (run-keys (list (lambda ()
                                 (tuatara.defaults::rimu-show-paths
                                  (list (list (in-box "pear.txt") (in-box "other.txt") (in-box "copy.txt")))
                                  :name "*given*"))
                               (work-taken-in)
                               (lambda () (setf began t))
                               "g f p e a r RET R C-a C-k f i r s t . t x t C-j"
                               "g f o t h e r RET R C-a C-k s e c o n d . t x t C-j"
                               "g f c o p y RET R C-a C-k t h i r d . t x t C-j"
                               (lambda () (setf free t))
                               (work-taken-in)
                               (lambda () (setf lines (shown))))
                         :width 120 :height 30)
               (is equal '(1 1 1) (mapcar (lambda (name) (times name lines)) '("first.txt" "second.txt" "third.txt"))
                   "~{~a~%~}" lines))
          (setf free t)
          (sb-int:unencapsulate 'tuatara.defaults::rimu-found-again 'held))))))
