;;;; test/search-results.lisp --- Lines a search of files found, changed in place and written back into their files.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test search-results
  :description "The lines found by a search of files listed in a buffer. The text after
path:line: is changed and written back into the files, a line only while the
file still holds what was found. Nothing is written in evidence, a file that
may not be written or a read-only buffer. Changes are thrown away. Many files
are changed at once. A file open in a buffer is changed there.")

(defun found-candidate (path line text)
  "The candidate a search of files lists for the line LINE of the file PATH, holding TEXT."
  (let ((shown (string-left-trim '(#\Space #\Tab) text)))
    (tuatara.command:make-candidate (format nil "~a:~d: ~a" (tuatara.io:native-file-name path) line shown)
                                    :value (list path line 0 shown))))

(defun results-done-p ()
  "True when no job is writing lines found back into files."
  (notany (lambda (job) (and (tuatara.defaults::write-back-job-p job) (tuatara.runtime:job-running-p job)))
          tuatara.runtime:*jobs*))

(defun results-wait (&optional (until #'results-done-p))
  "Turns that let the editor deal with files handed over by a job writing lines back, until UNTIL
is true, a tenth of a second between two looks at most fifty times."
  (loop repeat 150 append (list (lambda () (unless (funcall until) (sleep 0.02))) :tick)))

(defun file-says-p (path format-control &rest arguments)
  "True when the file at PATH holds the text FORMAT-CONTROL makes of ARGUMENTS."
  (string= (file-text path) (apply #'format nil format-control arguments)))

(defun results-lines-in (editor)
  "The text of the buffer of lines found the session ends with."
  (session-text editor))

(defun change-found-line (index text)
  "A turn that puts TEXT in the place of the text after path:line: of the INDEXth (from 0) line found
shown, by an ordinary change of the buffer."
  (lambda ()
    (let* ((buffer (tuatara.command:current-buffer))
           (start (tuatara.buffer:buffer-goto-line
                   buffer (+ index (tuatara.buffer:buffer-local buffer 'tuatara.defaults::list-first-line 0))))
           (entry (tuatara.defaults::list-entry-at buffer start)))
      (tuatara.buffer:buffer-replace buffer (+ start (tuatara.defaults::result-line-prefix-octets entry))
                                     (tuatara.buffer:buffer-line-end buffer start) text))))

(defun refused-p (change)
  "True when CHANGE, a function of no arguments making a change, is refused with an error."
  (handler-case (progn (funcall change) nil) (error () t)))

(defun said-so (text)
  "True when *Messages* has TEXT in it; with no text, what it holds."
  (let ((all (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Messages*"))))
    (if (zerop (length text)) all (search text all))))

(defun list-found (&rest candidates)
  "A turn that lists CANDIDATES as a search of files lists the lines it found."
  (lambda () (tuatara.defaults::show-search-results candidates "kiwi")))

(define-test (search-results edits-are-written-back)
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi one~%second~%kiwi two~%")))
          (b (put-file (merge-pathnames "b.txt" dir) (format nil "  indented kiwi~%other~%"))))
      (multiple-value-bind (f editor)
          (run-keys (append (list (list-found (found-candidate (tuatara.io:native a) 1 "alpha kiwi one")
                                              (found-candidate (tuatara.io:native a) 3 "kiwi two")
                                              (found-candidate (tuatara.io:native b) 1 "  indented kiwi"))
                                  "C-x C-q"
                                  (change-found-line 0 "alpha fig one")
                                  (change-found-line 2 "indented fig")
                                  "C-c C-c")
                            (results-wait (lambda () (and (results-done-p)
                                                          (string= (file-text b) (format nil "  indented fig~%other~%"))
                                                          (file-says-p a "alpha fig one~%second~%kiwi two~%")))))
                    :width 120 :height 10)
        (declare (ignorable f editor))
        (is string= (format nil "alpha fig one~%second~%kiwi two~%") (file-text a))
        (is string= (format nil "  indented fig~%other~%") (file-text b))
        (true (said-so "Wrote 2 lines in 2 files") "~a" (said-so ""))
        ;; nothing waits to be written: the lines are read-only again
        (false (tuatara.defaults::results-editing-p (session-buffer editor)))
        (true (tuatara.buffer:buffer-local (session-buffer editor) :read-only))))))

(define-test (search-results prefix-and-line-breaks-stay)
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%"))))
      (multiple-value-bind (f editor)
          (run-keys (list (list-found (found-candidate (tuatara.io:native a) 1 "alpha kiwi"))
                          "C-x C-q"
                          (lambda ()
                            (let ((buffer (tuatara.command:current-buffer)))
                              ;; the path and line number
                              (true (refused-p (lambda () (tuatara.buffer:buffer-replace buffer 0 1 "x"))))
                              (true (refused-p (lambda () (tuatara.buffer:buffer-insert buffer 0 "x"))))
                              ;; a line broken or joined
                              (let ((end (tuatara.buffer:buffer-line-end buffer 0)))
                                (true (refused-p (lambda ()
                                                       (tuatara.buffer:buffer-insert buffer end (string #\Newline)))))
                                (true (refused-p (lambda () (tuatara.buffer:buffer-delete buffer end (1+ end))))))
                              ;; the text itself changes
                              (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-line-end buffer 0) "!"))))
                    :width 100)
        (declare (ignorable f editor))
        (true (search "alpha kiwi!" (results-lines-in editor)))
        (is string= (format nil "alpha kiwi~%") (file-text a))))))

(define-test (search-results stale-line-is-refused)
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%kiwi two~%"))))
      (multiple-value-bind (f editor)
          (run-keys (append (list (list-found (found-candidate (tuatara.io:native a) 1 "alpha kiwi")
                                              (found-candidate (tuatara.io:native a) 2 "kiwi two"))
                                  "C-x C-q"
                                  (change-found-line 0 "alpha fig")
                                  (change-found-line 1 "fig two")
                                  ;; the file changes meanwhile: its first line is another
                                  (lambda () (put-file a (format nil "something else~%kiwi two~%")))
                                  "C-c C-c")
                            (results-wait))
                    :width 160 :height 10)
        (declare (ignorable f editor))
        (is string= (format nil "something else~%fig two~%") (file-text a))
        (true (said-so "Wrote 1 line in 1 file; 1 not written") "~a" (said-so ""))
        ;; the line not written stays changed here, still to be written or thrown away
        (true (tuatara.defaults::results-editing-p (session-buffer editor)))
        (true (search "alpha fig" (results-lines-in editor)))))))

(define-test (search-results evidence-is-refused)
  (with-case-directory (root evidence work)
    (let ((kept (concatenate 'string evidence "a.txt"))
          (loose (put-file (concatenate 'string work "w.txt") (format nil "kiwi~%"))))
      (put-file kept (format nil "kiwi kept~%"))
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (multiple-value-bind (f editor)
            (run-keys (append (list (list-found (found-candidate kept 1 "kiwi kept") (found-candidate loose 1 "kiwi"))
                                    "C-x C-q"
                                    (change-found-line 0 "fig kept")
                                    (change-found-line 1 "fig")
                                    "C-c C-c")
                              (results-wait (lambda () (and (results-done-p) (file-says-p loose "fig~%")))))
                      :width 160 :height 10)
        (declare (ignorable f editor))
          (is string= (format nil "kiwi kept~%") (file-text kept))
          (is string= (format nil "fig~%") (file-text loose))
          (true (said-so "Wrote 1 line in 1 file; 1 not written") "~a" (said-so ""))
          ;; the evidence file was not even opened
          (false (tuatara.io:buffer-for-file kept)))))))

(define-test (search-results unwritable-file-is-refused)
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "kiwi~%"))))
      (sb-posix:chmod (namestring a) #o444)
      (multiple-value-bind (f editor)
          (run-keys (append (list (list-found (found-candidate (tuatara.io:native a) 1 "kiwi"))
                                  "C-x C-q" (change-found-line 0 "fig") "C-c C-c")
                            (results-wait))
                    :width 160 :height 10)
        (declare (ignorable f editor))
        (is string= (format nil "kiwi~%") (file-text a))
        (true (said-so "Wrote 0 lines in 0 files; 1 not written") "~a" (said-so ""))))))

(define-test (search-results changes-can-be-thrown-away)
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "kiwi~%"))))
      (multiple-value-bind (f editor)
          (run-keys (append (list (list-found (found-candidate (tuatara.io:native a) 1 "kiwi"))
                                  "C-x C-q" (change-found-line 0 "fig") "C-c C-k")
                            (results-wait))
                    :width 100)
        (declare (ignorable f editor))
        (let ((buffer (session-buffer editor)))
          (true (search "kiwi" (results-lines-in editor)))
          (false (search "fig" (results-lines-in editor)))
          (false (tuatara.defaults::results-editing-p buffer))
          (true (tuatara.buffer:buffer-local buffer :read-only))
          (false (tuatara.buffer:buffer-modified-p buffer)))
        (is string= (format nil "kiwi~%") (file-text a))))))

(define-test (search-results many-files-are-written-in-the-background)
  (with-test-directory (dir)
    (let* ((count 60)
           (paths (loop for i below count
                        collect (put-file (merge-pathnames (format nil "f~2,'0d.txt" i) dir)
                                          (format nil "kiwi ~d~%" i)))))
      (multiple-value-bind (f editor)
          (run-keys (append (list (lambda ()
                                    (tuatara.defaults::show-search-results
                                     (loop for path in paths for i from 0
                                           collect (found-candidate (tuatara.io:native path) 1
                                                                   (format nil "kiwi ~d" i)))
                                     "kiwi"))
                                  "C-x C-q")
                            (loop for i below count collect (change-found-line i (format nil "fig ~d" i)))
                            (list "C-c C-c")
                            (results-wait (lambda () (and (results-done-p)
                                                          (every (lambda (path i) (file-says-p path "fig ~d~%" i))
                                                                 paths (loop for i below count collect i))))))
                    :width 120 :height 10)
        (declare (ignorable f editor))
        (true (said-so "Wrote 60 lines in 60 files") "~a" (said-so ""))
        (loop for path in paths for i from 0
              do (is string= (format nil "fig ~d~%" i) (file-text path)))
        ;; none of the buffers made to change them is left
        (false (some #'tuatara.io:buffer-for-file (mapcar #'tuatara.io:native paths)))))))

(define-test (search-results open-buffer-is-changed-there)
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "kiwi~%rest~%"))))
      (dolist (save '(t nil))
        (put-file a (format nil "kiwi~%rest~%"))
        (let ((tuatara.defaults::*search-results-save-files* save)
              (buffer (tuatara.io:visit-file (tuatara.io:native a))))
          (unwind-protect
               (progn
                 (run-keys (append (list (list-found (found-candidate (tuatara.io:native a) 1 "kiwi"))
                                         "C-x C-q" (change-found-line 0 "fig") "C-c C-c")
                                   (results-wait (lambda () (and (results-done-p)
                                                                 (or (not save) (file-says-p a "fig~%rest~%"))))))
                           :width 100)
                 (is string= (format nil "fig~%rest~%") (tuatara.buffer:buffer-string buffer))
                 (is string= (if save (format nil "fig~%rest~%") (format nil "kiwi~%rest~%")) (file-text a))
                 ;; the change is a step of the buffer's own undo
                 (tuatara.buffer:buffer-undo buffer)
                 (is string= (format nil "kiwi~%rest~%") (tuatara.buffer:buffer-string buffer)))
            (tuatara.buffer:kill-buffer buffer)))))))

(define-test (search-results listed-from-the-search-of-files)
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%other~%kiwi two~%"))))
      (multiple-value-bind (f editor)
          (run-keys (list (format nil "C-x C-f ~a RET M-s g k i w i" (key-string (tuatara.io:native a)))
                          :wait "C-c C-l")
                    :width 100 :height 12)
        (declare (ignorable f editor))
        (let ((buffer (session-buffer editor)))
          (true (uiop:string-prefix-p "*Found: kiwi" (tuatara.buffer:buffer-name buffer)))
          (is = 2 (length (tuatara.buffer:buffer-local buffer 'tuatara.defaults::list-entries)))
          (true (search "a.txt:1: alpha kiwi" (session-text editor)))
          (true (search "a.txt:3: kiwi two" (session-text editor)))
          (is string= (format nil "alpha kiwi~%other~%kiwi two~%") (file-text a)))))))

(define-test (search-results files-search-without-a-question)
  ;; a search of files worked through its own functions, with no minibuffer: the lines of the input,
  ;; none for one too short, searched again when switched to literal text
  (with-test-directory (dir)
    (put-file (merge-pathnames "a.txt" dir) (format nil "alpha ki.i~%other~%kiwi two~%"))
    (let ((results '()))
      (flet ((lines-of (search input)
               (tuatara.defaults::files-search-lines search input)
               (loop repeat 250
                     while (nth-value 1 (tuatara.defaults::files-search-take search))
                     do (sleep 0.02))
               (mapcar (lambda (candidate) (second (tuatara.command:candidate-value candidate)))
                       (tuatara.defaults::files-search-lines search input))))
        (run-keys (list (lambda ()
                          (let ((search (tuatara.defaults::make-files-search dir)))
                            (unwind-protect
                                 (setf results
                                       (list (lines-of search "ki")
                                             (lines-of search "ki.i")
                                             (tuatara.defaults::files-search-more-p search)
                                             (progn (tuatara.defaults::files-search-toggle search)
                                                    (lines-of search "ki.i"))))
                              (tuatara.defaults::files-search-stop search)))))))
      (is equal '(() (1 3) nil (1)) results))))

(define-test (search-results cut-list-said-so)
  ;; lines listed past *search-files-lines-limit*: the list says it holds the first ones only, in its
  ;; text (so that a copy of it says so too), its header and the echo area; a whole list says nothing
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%other~%kiwi two~%kiwi three~%")))
          (said "The first 2 lines found only: the search stops there, and more may be found"))
      (let ((tuatara.defaults::*search-files-lines-limit* 2))
        (multiple-value-bind (f editor)
            (run-keys (list (format nil "C-x C-f ~a RET M-s g k i w i" (key-string (tuatara.io:native a)))
                            :wait "C-c C-l")
                      :width 200 :height 12)
          (let ((buffer (session-buffer editor)))
            (is = 2 (length (tuatara.buffer:buffer-local buffer 'tuatara.defaults::list-entries)))
            (true (uiop:string-prefix-p said (session-text editor)) "~s" (session-text editor))
            (true (search said (tuatara.defaults::results-header buffer)))
            (true (tuatara.frontend.fake:fake-frame-showing f "(*search-files-lines-limit* to see more)"))
            ;; the lines below the note are still the entries, one each
            (true (search "a.txt:1: alpha kiwi" (session-text editor))))))
      (multiple-value-bind (f editor)
          (run-keys (list (format nil "C-x C-f ~a RET M-s g k i w i" (key-string (tuatara.io:native a)))
                          :wait "C-c C-l")
                    :width 200 :height 12)
        (declare (ignore f))
        (is = 3 (length (tuatara.buffer:buffer-local (session-buffer editor) 'tuatara.defaults::list-entries)))
        (false (search "found only" (session-text editor)))
        (false (search "so far" (session-text editor)))))))

(define-test (search-results files-past-the-most-searched-from-disk)
  ;; a directory of more files than the text kept is searched whole, those past the most read from disk
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%")))
          (most tuatara-user:*indexed-files-most*))
      (put-file (merge-pathnames "b.txt" dir) (format nil "beta kiwi~%"))
      (put-file (merge-pathnames "c.txt" dir) (format nil "gamma kiwi~%"))
      (setf tuatara-user:*indexed-files-most* 1)
      (unwind-protect
           (let ((f (run-keys `(,(format nil "C-x C-f ~a RET M-s g" (key-string (tuatara.io:native a))) :wait "k i w i")
                              :width 200 :height 12)))
             (true (tuatara.frontend.fake:fake-frame-showing f "a.txt:1: alpha kiwi"))
             (true (tuatara.frontend.fake:fake-frame-showing f "b.txt:1: beta kiwi"))
             (true (tuatara.frontend.fake:fake-frame-showing f "c.txt:1: gamma kiwi"))
             (false (tuatara.frontend.fake:fake-frame-showing f "files only")))
        (setf tuatara-user:*indexed-files-most* most)))))

(define-test (search-results unfinished-list-said-so)
  ;; lines listed before the search of files ended: the list says they are only those found so far
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%other~%kiwi two~%")))
          (entered (list nil)) (release (list nil))
          (said "Only the 2 lines found so far: the search had not ended")
          (bound 60))
      ;; the files too large to keep, searched last, are held up until the list is made; the
      ;; hold and the turns wait for that, BOUND seconds at most, however slow the machine is
      (sb-int:encapsulate 'tuatara.defaults::lines-on-disk-many 'held
                          (lambda (function &rest arguments)
                            (setf (car entered) t)
                            (let ((cancel (getf (nthcdr 3 arguments) :cancel)))
                              (loop repeat (* bound 100)
                                    until (or (car release) (and cancel (car cancel)))
                                    do (sleep 0.01)))
                            (apply function arguments)))
      (unwind-protect
           (multiple-value-bind (f editor)
               (run-keys (append (list (format nil "C-x C-f ~a RET M-s g k i w i" (key-string (tuatara.io:native a))))
                                 ;; turns of the editor's own, each taking in the files read, then the lines
                                 ;; found, until the search waits on the files too large to keep
                                 (loop repeat (* bound 100)
                                       collect (lambda ()
                                                 (unless (car entered) (sleep 0.01))
                                                 (tuatara.command::take-in-source tuatara.command:*editor*)))
                                 (list "C-c C-l"))
                         :width 200 :height 12)
             (let ((buffer (session-buffer editor)))
               (is = 2 (length (tuatara.buffer:buffer-local buffer 'tuatara.defaults::list-entries)))
               (true (uiop:string-prefix-p said (session-text editor)) "~s" (session-text editor))
               (true (search said (tuatara.defaults::results-header buffer)))
               (true (tuatara.frontend.fake:fake-frame-showing f said))))
        (setf (car release) t)
        (sb-int:unencapsulate 'tuatara.defaults::lines-on-disk-many 'held)))))

(defun put-point-at-text-end (index)
  "A turn that puts point at the end of the INDEXth (from 0) line found shown."
  (lambda ()
    (let ((buffer (tuatara.command:current-buffer)))
      (setf (tuatara.buffer:buffer-point buffer)
            (tuatara.buffer:buffer-line-end buffer (tuatara.buffer:buffer-goto-line buffer index))))))

(define-test (search-results keys-of-lists-are-typed-text-while-changing)
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "kiwi~%"))))
      (dolist (modal '(nil t))
        (let ((tuatara.defaults::*modal-editing* modal))
          (multiple-value-bind (f editor)
              (run-keys (append (list (list-found (found-candidate (tuatara.io:native a) 1 "kiwi"))
                                      "C-x C-q" (change-found-line 0 "fig") (put-point-at-text-end 0))
                                (if modal (list "i") '())
                                (list "q r g r"))
                        :width 100 :height 10)
            (declare (ignorable f))
            ;; q did not close the list, r and g r did not make it again: the changes stand
            (let ((buffer (session-buffer editor)))
              (true (tuatara.defaults::results-editing-p buffer) "modal ~s" modal)
              (true (search "a.txt:1: figqrgr" (session-text editor)) "modal ~s: ~a" modal (session-text editor)))))))))

(define-test (search-results line-listed-twice)
  (with-test-directory (dir)
    (let* ((a (put-file (merge-pathnames "a.txt" dir) (format nil "kiwi and kiwi~%rest~%")))
           (p (tuatara.io:native a))
           (b (put-file (merge-pathnames "b.txt" dir) (format nil "kiwi and kiwi~%rest~%")))
           (q (tuatara.io:native b)))
      (multiple-value-bind (f editor)
          (run-keys (append (list (list-found (found-candidate p 1 "kiwi and kiwi")
                                              (found-candidate p 1 "kiwi and kiwi")
                                              (found-candidate q 1 "kiwi and kiwi")
                                              (found-candidate q 1 "kiwi and kiwi"))
                                  "C-x C-q"
                                  (change-found-line 0 "fig and kiwi") (change-found-line 1 "fig and kiwi")
                                  (change-found-line 2 "fig and kiwi") (change-found-line 3 "kiwi and plum")
                                  "C-c C-c")
                            (results-wait (lambda () (and (results-done-p)
                                                          (file-says-p a "fig and kiwi~%rest~%")))))
                    :width 160 :height 10)
        (declare (ignorable f editor))
        ;; the same change twice: written once; two different changes to one line: neither written
        (is string= (format nil "fig and kiwi~%rest~%") (file-text a))
        (is string= (format nil "kiwi and kiwi~%rest~%") (file-text b))
        (true (said-so "listed more than once"))
        (false (said-so "overlap"))))))

(define-test (search-results link-to-evidence-is-refused)
  (with-case-directory (root evidence work)
    (let ((kept (concatenate 'string evidence "a.txt"))
          (link (concatenate 'string work "link.txt")))
      (put-file kept (format nil "kiwi kept~%"))
      (sb-posix:symlink kept link)
      (with-evidence-directories ((list (concatenate 'string root "cases/*/evidence/")))
        (multiple-value-bind (f editor)
            (run-keys (append (list (list-found (found-candidate link 1 "kiwi kept"))
                                    "C-x C-q" (change-found-line 0 "fig kept") "C-c C-c")
                              (results-wait))
                      :width 160 :height 10)
          (declare (ignorable f editor))
          (is string= (format nil "kiwi kept~%") (file-text kept))
          (true (said-so "not written: it would open safely")))))))

(define-test (search-results save-from-a-tick-asks-nothing)
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "kiwi~%"))))
      (sb-posix:chmod (namestring a) #o444)
      (let ((buffer (tuatara.io:visit-file (tuatara.io:native a))))
        (unwind-protect
             (with-questions (prompts nil)
               (setf (tuatara.buffer:buffer-local buffer :read-only) nil)
               (tuatara.buffer:buffer-insert buffer 0 "x")
               (false (tuatara.defaults::save-buffer-with-care buffer :quiet t))
               (is equal '() prompts)
               (is string= (format nil "kiwi~%") (file-text a)))
          (tuatara.buffer:kill-buffer buffer))))))

(define-test (search-results lines-listed-narrowed-are-all-drawn-again)
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%beta kiwi~%gamma kiwi~%"))))
      (multiple-value-bind (f editor)
          (run-keys (list (list-found (found-candidate (tuatara.io:native a) 1 "alpha kiwi")
                                      (found-candidate (tuatara.io:native a) 2 "beta kiwi")
                                      (found-candidate (tuatara.io:native a) 3 "gamma kiwi"))
                          "C-x / s b e t a RET" :tick
                          "C-x C-q" (change-found-line 0 "beta fig") "C-c C-k" "C-x / r" :tick)
                    :width 100 :height 10)
        (declare (ignorable f))
        (let ((text (session-text editor)))
          (true (search "alpha kiwi" text) "~a" text)
          (true (search "gamma kiwi" text) "~a" text)
          (false (search "fig" text) "~a" text))))))

(define-test (search-results big-file-is-written)
  (with-test-directory (dir)
    (let* ((lines 7000000)
           (a (merge-pathnames "big.txt" dir))
           (target (- lines 3)))
      (with-open-file (out a :direction :output :external-format :utf-8)
        (dotimes (i lines) (format out "line ~d~%" i)))
      (multiple-value-bind (f editor)
          (run-keys (append (list (list-found (found-candidate (tuatara.io:native a) (1+ target)
                                                                      (format nil "line ~d" target)))
                                  "C-x C-q" (change-found-line 0 "line fig") "C-c C-c")
                            (results-wait (lambda () (and (results-done-p) (search "Wrote 1 line" (said-so ""))))))
                    :width 120 :height 10)
        (declare (ignorable f editor))
        (true (said-so "Wrote 1 line in 1 file"))
        (with-open-file (in a :external-format :utf-8)
          (file-position in (- (file-length in) 100))
          (read-line in)
          (is equal (list (format nil "line ~d" (- lines 4)) "line fig" (format nil "line ~d" (- lines 2))
                          (format nil "line ~d" (1- lines)))
              (last (loop for line = (read-line in nil) while line collect line) 4)))))))

(define-test (search-results lone-carriage-returns-end-lines)
  (with-test-directory (dir)
    (let ((a (merge-pathnames "a.txt" dir)))
      (alexandria:write-byte-vector-into-file
       (to-octets (format nil "kiwi a~cmore kiwi~c~%last kiwi" #\Return #\Return)) a :if-exists :supersede)
      (multiple-value-bind (f editor)
          (run-keys (append (list (list-found (found-candidate (tuatara.io:native a) 1 "kiwi a")
                                              (found-candidate (tuatara.io:native a) 2 "more kiwi")
                                              (found-candidate (tuatara.io:native a) 3 "last kiwi"))
                                  "C-x C-q" (change-found-line 0 "fig a") (change-found-line 1 "more fig")
                                  (change-found-line 2 "last fig") "C-c C-c")
                            (results-wait))
                    :width 120 :height 10)
        (declare (ignorable f editor))
        (is string= (format nil "fig a~cmore fig~c~%last fig" #\Return #\Return) (file-text a))))))

(define-test (search-results written-back-once-remote-copies-are-kept)
  ;; once a file read from another machine has had its copy made in the cache, the files
  ;; written back are still told apart from such copies by their names, links followed
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "kiwi~%")))
          (tuatara-user:*cache-directory* (tuatara.io:native (ensure-directories-exist (merge-pathnames "cache/" dir)))))
      ;; a copy is told by its name alone, before anything has asked where the copies are
      (true (tuatara.defaults::remote-copy-p (tuatara.io:native (merge-pathnames "cache/remote/x" dir))))
      (false (tuatara.defaults::remote-copy-p (tuatara.io:native a)))
      (run-keys (append (list (list-found (found-candidate (tuatara.io:native a) 1 "kiwi"))
                              "C-x C-q" (change-found-line 0 "fig") "C-c C-c")
                        (results-wait (lambda () (and (results-done-p) (file-says-p a "fig~%")))))
                :width 100)
      (is string= (format nil "fig~%") (file-text a)))))

(define-test (search-results saves-from-the-job-do-not-wait)
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "kiwi~%")))
          (waits '()))
      ;; the seconds each save of the job is waited for, as the editor's thread waits for it
      (sb-int:encapsulate 'tuatara.defaults::take-in-soon 'waiting
                          (lambda (f job seconds &rest arguments)
                            (when (typep job 'tuatara.io:save-job) (push seconds waits))
                            (apply f job seconds arguments)))
      (unwind-protect
           (run-keys (append (list (list-found (found-candidate (tuatara.io:native a) 1 "kiwi"))
                                   "C-x C-q" (change-found-line 0 "fig") "C-c C-c")
                             (results-wait (lambda () (and (results-done-p) (file-says-p a "fig~%")))))
                     :width 100)
        (sb-int:unencapsulate 'tuatara.defaults::take-in-soon 'waiting))
      (is equal '(0) waits))))

(define-test (search-results stopped-job-writes-nothing-more)
  ;; a file handed over just as the job was stopped is not written, its thread let go all the same
  (let ((written '()))
    (sb-int:encapsulate 'tuatara.defaults::write-back-file 'noting-files
                        (lambda (function job given &rest arguments)
                          (push given written) (apply function job given arguments)))
    (unwind-protect
         (run-keys (list (lambda ()
                           (let ((job (tuatara.defaults::make-write-back-job nil '())))
                             (setf (tuatara.defaults::write-back-job-request job)
                                   (list "/nonexistent/a.txt" "/nonexistent/a.txt" '())
                                   (car (tuatara.runtime:job-cancel job)) t)
                             (push job tuatara.runtime:*jobs*)
                             (unwind-protect (tuatara.defaults::write-back-tick nil)
                               (setf tuatara.runtime:*jobs* (remove job tuatara.runtime:*jobs*)))
                             (false (tuatara.defaults::write-back-job-request job))
                             (true (sb-thread:try-semaphore (tuatara.defaults::write-back-job-answered job)))))))
      (sb-int:unencapsulate 'tuatara.defaults::write-back-file 'noting-files))
    (is equal '() written)))

(define-test (search-results lines-not-written-said-alike)
  ;; each line not written is kept as path:line not written: why
  (let ((job (tuatara.defaults::make-write-back-job nil '())))
    (tuatara.defaults::note-not-written job "/nonexistent/a.txt" '((3) (7)) "the file is not there")
    (is equal '("/nonexistent/a.txt:7 not written: the file is not there"
                "/nonexistent/a.txt:3 not written: the file is not there")
        (tuatara.defaults::write-back-job-refused job))))

(define-test (search-results look-only-waits-while-pending)
  ;; a project still being looked through for evidence directories is waited for by the second value
  ;; the trust check gives, :PENDING, whatever its words say; then its answer counts
  (let ((asked 0)
        (job (tuatara.defaults::make-write-back-job nil '())))
    (sb-int:encapsulate 'tuatara.defaults::directory-holds-evidence-p 'looking
                        (lambda (f directory &rest keys)
                          (declare (ignore f directory keys))
                          (if (< (incf asked) 3) (values "still being read" :looking) nil)))
    (unwind-protect
         (progn
           (is eq :pending (nth-value 1 (tuatara.defaults::project-look-only-reason "/nonexistent/project/")))
           (false (tuatara.defaults::look-only-reason-of job "/nonexistent/project/"))
           (is = 3 asked))
      (sb-int:unencapsulate 'tuatara.defaults::directory-holds-evidence-p 'looking))))

(define-test (search-results look-only-waits-while-pending-with-nothing-found)
  ;; a project still being looked through, no evidence directory found in it yet, is waited for too; one
  ;; still being looked through when the wait ends is not written into
  (let ((asked 0)
        (job (tuatara.defaults::make-write-back-job nil '())))
    (sb-int:encapsulate 'tuatara.defaults::directory-holds-evidence-p 'looking
                        (lambda (f directory &rest keys)
                          (declare (ignore f directory keys))
                          (if (< (incf asked) 3) (values nil :looking) nil)))
    (unwind-protect
         (progn
           (is eq :pending (nth-value 1 (tuatara.defaults::project-look-only-reason "/nonexistent/project/")))
           (false (tuatara.defaults::look-only-reason-of job "/nonexistent/project/"))
           (is = 3 asked))
      (sb-int:unencapsulate 'tuatara.defaults::directory-holds-evidence-p 'looking))
    (sb-int:encapsulate 'tuatara.defaults::directory-holds-evidence-p 'looking
                        (lambda (f directory &rest keys)
                          (declare (ignore f directory keys))
                          (values nil :looking)))
    (unwind-protect
         (let ((tuatara.defaults::*evidence-look-wait-seconds* 0.2))
           (true (tuatara.defaults::look-only-reason-of job "/nonexistent/other/")))
      (sb-int:unencapsulate 'tuatara.defaults::directory-holds-evidence-p 'looking))))

(define-test (search-results line-unreadable-is-one-line-not-written)
  ;; a line that cannot be read as it was found is said not to hold the text found, not an error that ends
  ;; the writing back of the file's other lines
  (let ((buffer (tuatara.buffer:make-buffer "unreadable line" :text (format nil "one~%two~%"))))
    (sb-int:encapsulate 'tuatara.buffer:buffer-string 'broken
                        (lambda (function &rest arguments) (declare (ignore function arguments)) (error "half a character")))
    (unwind-protect
         (is equal "the line no longer holds the text found"
             (nth-value 1 (tuatara.defaults::line-write-edit buffer nil "new" 0 3)))
      (sb-int:unencapsulate 'tuatara.buffer:buffer-string 'broken)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (search-results link-to-a-file-outside-not-searched)
  ;; a link in the tree to a file outside it is neither searched nor kept in an index: lines of the
  ;; examiner's own files are never shown as found in the tree
  (with-test-directory (outside)
    (with-test-directory (dir)
      (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%")))
            (secret (put-file (merge-pathnames "secret.txt" outside) (format nil "kiwi from outside~%"))))
        (sb-posix:symlink (tuatara.io:native secret) (tuatara.io:native (merge-pathnames "notes.txt" dir)))
        (let ((f (run-keys `(,(format nil "C-x C-f ~a RET M-s g" (key-string (tuatara.io:native a))) :wait "k i w i")
                           :width 200 :height 12)))
          (true (tuatara.frontend.fake:fake-frame-showing f "a.txt:1: alpha kiwi"))
          (false (tuatara.frontend.fake:fake-frame-showing f "from outside")))
        (let* ((index (tuatara.defaults::make-directory-index (tuatara.io:native dir)))
               (corpora (second (tuatara.defaults::read-directory-index index :all (* 1024 1024) 64))))
          (is equal '("a.txt") (loop for corpus across corpora
                                     append (coerce (tuatara.defaults::file-corpus-paths corpus) 'list))))
        (false (tuatara.defaults::read-text-file (tuatara.io:native (merge-pathnames "notes.txt" dir))))))))

(define-test (search-results files-not-searched-counted)
  ;; files a search of files cannot read as text are counted on the question and on the list, those
  ;; searched from disk past the most files too
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%")))
          (most tuatara-user:*indexed-files-most*))
      (alexandria:write-byte-vector-into-file
       (coerce (list 107 0 105 0 119 0 105 0 10 0) '(vector (unsigned-byte 8))) (merge-pathnames "b.log" dir))
      (alexandria:write-byte-vector-into-file
       (coerce (list 0 1 2 107 105 119 105) '(vector (unsigned-byte 8))) (merge-pathnames "c.bin" dir))
      (dolist (files-most (list most 1))
        (setf tuatara-user:*indexed-files-most* files-most)
        (unwind-protect
             (multiple-value-bind (f editor)
                 (run-keys (list (format nil "C-x C-f ~a RET M-s g" (key-string (tuatara.io:native a)))
                                 :wait "k i w i" :wait "C-c C-l")
                           :width 200 :height 12)
               (true (tuatara.frontend.fake:fake-frame-showing f "[2 files not searched whole]") "most ~d" files-most)
               (true (search "2 files not searched whole: no text" (session-text editor)) "~s" (session-text editor))
               (true (search "a.txt:1: alpha kiwi" (session-text editor))))
          (setf tuatara-user:*indexed-files-most* most))))))

(define-test (search-results lines-limit-said-while-asking)
  ;; the question says when the lines listed are the first *search-files-lines-limit* only, and so does
  ;; going through them afterwards
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%kiwi two~%kiwi three~%"))))
      (let ((tuatara.defaults::*search-files-lines-limit* 2))
        (let ((f (run-keys `(,(format nil "C-x C-f ~a RET M-s g" (key-string (tuatara.io:native a))) :wait "k i w i" :wait)
                           :width 200 :height 12)))
          (true (tuatara.frontend.fake:fake-frame-showing f "[first 2 lines only]")))
        (let ((f (run-keys `(,(format nil "C-x C-f ~a RET M-s g" (key-string (tuatara.io:native a))) :wait "k i w i" :wait
                             "RET M-g n")
                           :width 200 :height 12)))
          (true (tuatara.frontend.fake:fake-frame-showing f "Line 2 of the first 2 found"))))
      (let ((f (run-keys `(,(format nil "C-x C-f ~a RET M-s g" (key-string (tuatara.io:native a))) :wait "k i w i" :wait
                           "RET M-g n")
                         :width 200 :height 12)))
        (false (tuatara.frontend.fake:fake-frame-showing f "lines only"))
        (true (tuatara.frontend.fake:fake-frame-showing f "Line 2 of 3 found"))))))

(define-test (search-results lines-listed-under-the-pattern-they-match)
  ;; the lines of the pattern before, still shown while the pattern typed since is searched, are listed
  ;; under the pattern they were found for
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%other~%")))
          (release (list nil)))
      ;; the search for kiwix is held up until the list is made
      (sb-int:encapsulate 'tuatara.defaults::corpus-lines 'held
                          (lambda (function corpus input &rest arguments)
                            (when (search "kiwix" input)
                              (let ((stop (getf arguments :stop)))
                                (loop repeat 6000
                                      until (or (car release) (and stop (funcall stop)))
                                      do (sleep 0.01))))
                            (apply function corpus input arguments)))
      (unwind-protect
           (multiple-value-bind (f editor)
               (run-keys `(,(format nil "C-x C-f ~a RET M-s g" (key-string (tuatara.io:native a)))
                           :wait "k i w i" :wait "x C-c C-l")
                         :width 200 :height 12)
             (declare (ignore f))
             (let ((buffer (session-buffer editor)))
               (is string= "*Found: kiwi*" (tuatara.buffer:buffer-name buffer))
               (true (search "a.txt:1: alpha kiwi" (session-text editor)))))
        (setf (car release) t)
        (sb-int:unencapsulate 'tuatara.defaults::corpus-lines 'held)))))

(define-test (search-results search-keeps-the-kind-it-began-with)
  ;; a search of files going on when the pattern is switched between a regular expression and literal
  ;; text reads the rest of the files as it began, not the other way
  (with-test-directory (dir)
    (let ((a (put-file (merge-pathnames "a.txt" dir) (format nil "alpha kiwi~%")))
          (most tuatara-user:*indexed-files-most*)
          (held (list nil)) (release (list nil)) (on-disk (list :none)))
      (put-file (merge-pathnames "b.txt" dir) (format nil "beta kiwi~%"))
      (setf tuatara-user:*indexed-files-most* 1)
      ;; the first piece of the search is held up until the pattern is switched; then the files past
      ;; the most, searched from disk by that search, say the kind they were given
      (sb-int:encapsulate 'tuatara.defaults::corpus-lines 'held
                          (lambda (function &rest arguments)
                            (setf (car held) t)
                            (loop repeat 6000 until (car release) do (sleep 0.01))
                            (apply function arguments)))
      (sb-int:encapsulate 'tuatara.defaults::lines-on-disk-many 'kind
                          (lambda (function &rest arguments)
                            (when (and (car release) (eq (car on-disk) :none))
                              (setf (car on-disk) (getf (nthcdr 3 arguments) :regex)))
                            (apply function arguments)))
      (unwind-protect
           (run-keys `(,(format nil "C-x C-f ~a RET M-s g" (key-string (tuatara.io:native a)))
                       :wait "k i w i"
                       ,(lambda ()
                          (loop repeat 6000 until (car held) do (sleep 0.01))
                          (funcall tuatara.defaults::*toggle-pattern-kind*)
                          (setf (car release) t)
                          (loop repeat 6000 while (eq (car on-disk) :none) do (sleep 0.01))))
                     :width 200 :height 12)
        (setf (car release) t tuatara-user:*indexed-files-most* most)
        (sb-int:unencapsulate 'tuatara.defaults::corpus-lines 'held)
        (sb-int:unencapsulate 'tuatara.defaults::lines-on-disk-many 'kind))
      (is eq t (car on-disk)))))

(define-test (search-results text-like-a-binary-mark-searched)
  ;; a search through files reads a text holding the letters of a binary kind's mark, and counts a file
  ;; of such a kind among those not searched
  (with-test-directory (dir)
    (let ((texts '(("a.csv" . "0707011234;needle") ("b.txt" . "MMORPG needle") ("c.txt" . "IIRO needle")
                   ("d.txt" . "the ftyp box, needle") ("e.txt" . "GIF89a needle") ("f.txt" . "RIFF to WAVE needle")))
          (cancel (list nil)))
      (loop for (name . text) in texts do (put-file (merge-pathnames name dir) (format nil "~a~%" text)))
      (put-file (merge-pathnames "z.bin" dir) (format nil "GIF89a needle~c~%" (code-char 0)))
      (multiple-value-bind (found unread)
          (tuatara.defaults::lines-on-disk-many
           (loop for name in (append (mapcar #'car texts) '("z.bin"))
                 collect (list name (tuatara.io:native (merge-pathnames name dir))))
           (tuatara.io:native dir) "needle" :cancel cancel)
        (is = (length texts) (length found))
        (is = 1 unread)))))

(define-test (search-results index-answers-for-what-it-holds)
  ;; a search started in a directory an index left out, hidden or ignored, reads that directory itself
  (with-test-directory (dir)
    (flet ((file (name text)
             (let ((path (merge-pathnames name dir))) (ensure-directories-exist path) (put-file path text))))
      (file ".gitignore" (format nil "out/~%"))
      (file "a.txt" (format nil "kiwi a~%"))
      (file "out/b.txt" (format nil "kiwi b~%"))
      (file ".hid/c.txt" (format nil "kiwi c~%"))
      (file "in/d.txt" (format nil "kiwi d~%")))
    (let ((index (tuatara.defaults::make-directory-index
                  (tuatara.defaults::directory-name (tuatara.io:native dir)))))
      (tuatara.defaults::take-index-result
       index (tuatara.defaults::read-directory-index index :all (* 1024 1024) (* 1024 1024)))
      (let ((tuatara.defaults::*directory-indexes* (list index)) (found '()))
        (loop for (name . indexed) in '(("" . t) ("in/" . t) ("out/" . nil) (".hid/" . nil))
              for under = (tuatara.io:native (merge-pathnames name dir))
              do (is eq indexed (nth-value 1 (tuatara.defaults::indexed-files under)) "~s" name))
        (run-keys (list (lambda ()
                          (dolist (name '("" "in/" "out/" ".hid/"))
                            (let ((search (tuatara.defaults::make-files-search
                                           (tuatara.io:native (merge-pathnames name dir)))))
                              (unwind-protect
                                   (progn (tuatara.defaults::files-search-lines search "kiwi")
                                          (loop repeat 500
                                                while (nth-value 1 (tuatara.defaults::files-search-take search))
                                                do (sleep 0.01))
                                          (push (length (tuatara.defaults::files-search-lines search "kiwi")) found))
                                (tuatara.defaults::files-search-stop search)))))))
        (is equal '(2 1 1 1) (reverse found))))))

;; An index kept on disk is not taken away, as a test's directory is, while a thread still writes in it.
(define-test (search-results index-still-written-is-waited-for)
  (let ((entered nil) (tuatara-user:*indexes-kept-on-disk* t))
    (sb-int:encapsulate 'tuatara.defaults::save-index-now 'slowly
                        (lambda (function index directory)
                          (setf entered t)
                          (sleep 0.3)
                          (funcall function index directory)))
    (unwind-protect
         (progn
           (with-test-directory (dir)
             (put-file (merge-pathnames "a.txt" dir) (format nil "kiwi~%"))
             (tuatara.defaults::start-reading-index
              (tuatara.defaults::make-directory-index (tuatara.defaults::directory-name (tuatara.io:native dir))))
             (true (tuatara.runtime:wait-until (lambda () entered) 20)))
           (false (find "tuatara reading an indexed directory" (sb-thread:list-all-threads)
                        :key #'sb-thread:thread-name :test #'equal)))
      (sb-int:unencapsulate 'tuatara.defaults::save-index-now 'slowly))))

;; A file whose lines the pattern is too deep for is passed over and named, in memory and from disk, the files after it
;; searched all the same.
(define-test (search-results file-too-deep-named)
  (with-test-directory (dir)
    (loop for (name rows) in '(("a.log" 1) ("b.log" 20000) ("c.log" 1))
          do (put-file (merge-pathnames name dir)
                       (format nil "START~%~{ERROR ~7,'0d something wrong~%~}END~%" (loop for i below rows collect i))))
    (let ((input "START\\n(?:ERROR.*\\n)+END") (results '()))
      (dolist (largest (list tuatara.defaults::*search-files-limit* 1000))
        (run-keys (list (lambda ()
                          (let* ((tuatara.defaults::*search-files-limit* largest)
                                 (search (tuatara.defaults::make-files-search dir)))
                            (unwind-protect
                                 (progn
                                   (tuatara.defaults::files-search-lines search input)
                                   (loop repeat 1000
                                         while (nth-value 1 (tuatara.defaults::files-search-take search))
                                         do (sleep 0.01))
                                   (push (list (mapcar (lambda (candidate)
                                                         (let ((line (tuatara.command:candidate-string candidate)))
                                                           (subseq line 0 (position #\: line :start 6))))
                                                       (tuatara.defaults::files-search-lines search input))
                                               (and (tuatara.defaults::files-search-more-p search) t))
                                         results))
                              (tuatara.defaults::files-search-stop search)))))
                  :text "x"))
      (dolist (result results)
        (is equal '(("a.log:1" "a.log:2" "a.log:3" "c.log:1" "c.log:2" "c.log:3") t) result)))))

(define-test (search-results every-reason-said)
  ;; each reason lines were not written is in *Messages*; more than it has room for are counted
  (loop for (reasons kept said more named) in '((30 1000 30 nil "first") (30 20 10 "and 20 more not written" "second"))
        do (let ((tuatara-user:*messages-kept* kept) (text ""))
             (run-keys (list (lambda ()
                               (let ((job (tuatara.defaults::make-write-back-job (tuatara.command:current-buffer) '())))
                                 (setf (tuatara.runtime:job-status job) :done)
                                 (dotimes (i reasons)
                                   (push (format nil "~a reason ~d." named i)
                                         (tuatara.defaults::write-back-job-refused job)))
                                 (tuatara.runtime:job-take-in job)
                                 (setf text (tuatara.buffer:buffer-string (tuatara.command::messages-buffer))))))
                       :text "x")
             (is = said (loop for i below reasons count (search (format nil "~a reason ~d." named i) text)))
             (is eq (and more t) (and (search "more not written" text) t))
             (when more (true (search more text))))))
