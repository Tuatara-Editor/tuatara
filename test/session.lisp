;;;; test/session.lisp --- The session kept: files and windows opened again as they were.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test session
  :description "With *keep-session* the editor writes the files, directories and windows it shows as it
stops, for you alone, and opens them again as they were when started without files: points, splits
and their sizes, the selected window, a file opened safely opened safely again, a file gone left out.
A session file not of its own kind is left alone, nothing in it evaluated. Off, nothing is written.")

(defun forget-session-buffers ()
  "Kill every buffer visiting a file or listing a directory, as a new start of the editor has none."
  (dolist (buffer (copy-list tuatara.buffer:*buffers*))
    (when (or (tuatara.buffer:buffer-file buffer)
              (tuatara.buffer:buffer-local buffer 'tuatara.defaults::rimu-directory))
      (tuatara.buffer:kill-buffer buffer)))
  (setf tuatara.command::*buffer-order* (remove-if-not #'tuatara.command:live-buffer-p tuatara.command::*buffer-order*)))

(defun session-start (keys &key (width 120) (height 30))
  "Start the editor without files, type KEYS, and stop it. Returns the frontend and the editor."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width width :height height)))
    (when keys (queue-test-keys f (list keys)))
    (values f (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults))))

(define-test (session kept-and-opened-again)
  (with-test-directory (dir)
    (let ((one (namestring (merge-pathnames "one.txt" dir)))
          (two (namestring (merge-pathnames "two.txt" dir)))
          (evidence (namestring (merge-pathnames "evidence.txt" dir)))
          (tuatara-user:*keep-session* t)
          (tuatara.defaults::*modal-editing* nil))
      (alexandria:write-string-into-file (format nil "one~%line two~%line three~%") one)
      (alexandria:write-string-into-file (format nil "two~%second~%") two)
      (alexandria:write-string-into-file "evidence" evidence)
      (ignore-errors (delete-file (tuatara.defaults::session-path)))
      (forget-session-buffers)
      ;; one.txt on the left at its third line, two.txt on the right, selected; evidence opened safely, not shown
      (session-start (format nil "C-u C-x C-f C-a C-k ~a RET C-x C-f C-a C-k ~a RET M-> C-p C-x 3 C-x o C-x C-f C-a C-k ~a RET C-n"
                             (rimu-typed evidence) (rimu-typed one) (rimu-typed two)))
      (let ((kept (alexandria:read-file-into-string (tuatara.defaults::session-path))))
        (true (uiop:string-prefix-p "tuatara session 1" kept))
        (true (search "split side-by-side 2" kept))
        (true (search (format nil "window 1 0 file 4 ~a" two) kept) "~a" kept)
        (true (search (format nil "buffer safe 0 ~a" evidence) kept) "~a" kept)
        (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (tuatara.defaults::session-path))))))
      ;; started again without files: as it was
      (forget-session-buffers)
      (delete-file two)
      (alexandria:write-string-into-file (format nil "two~%second~%") two)
      (multiple-value-bind (f editor) (session-start nil)
        (let* ((windows (tuatara.command:editor-windows editor))
               (selected (tuatara.command:editor-window editor)))
          (is = 2 (length windows))
          (is string= "two.txt" (tuatara.buffer:buffer-name (tuatara.display:window-buffer selected)))
          (is = 4 (tuatara.display:window-point selected))
          (let ((left (find selected windows :test-not #'eq)))
            (is string= "one.txt" (tuatara.buffer:buffer-name (tuatara.display:window-buffer left)))
            (true (< (tuatara.display:area-left left) (tuatara.display:area-left selected)))
            (true (<= 55 (tuatara.display:area-width left) 62)))
          (let ((safe (tuatara.buffer:find-buffer "evidence.txt")))
            (true safe)
            (true (and safe (tuatara.io:safe-visit-p safe))))
          (true (tuatara.frontend.fake:fake-frame-showing f "Session opened again"))))
      ;; started with a file: the session's files opened behind it, its windows its own
      (forget-session-buffers)
      (let ((f (tuatara.frontend.fake:make-fake-frontend :width 120 :height 30)))
        (let ((editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults :files (list two))))
          (is = 1 (length (tuatara.command:editor-windows editor)))
          (is string= "two.txt"
              (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
          (true (tuatara.buffer:find-buffer "one.txt"))
          (true (tuatara.frontend.fake:fake-frame-showing f "of the session kept opened again"))))
      ;; a view kept by the file it shows
      (let ((view (tuatara.buffer:make-buffer "kea.pdf")))
        (setf (tuatara.buffer:buffer-local view :viewed-file) one)
        (is equal (list :file 0 one) (tuatara.defaults::session-entry view))
        (tuatara.buffer:kill-buffer view))
      ;; a file no longer there: left out, said
      (forget-session-buffers)
      (delete-file evidence)
      (let ((f (session-start nil)))
        (true (tuatara.frontend.fake:fake-frame-showing f "1 file no longer there")))
      (forget-session-buffers))))

(define-test (session directory-listed-safely-kept-so)
  ;; a directory listed safely is kept by the session, and by a place set in it, as listed safely, and opened so
  (with-test-directory (dir)
    (let* ((native (tuatara.io:native dir))
           (list (tuatara.defaults::rimu-show-directory native :safe t :show #'identity))
           (entry (tuatara.defaults::session-entry list))
           (place (tuatara.defaults::file-place-here list)))
      (is eq :safe-directory (first entry))
      (is equal entry (tuatara.defaults::session-line-entry
                       (tuatara.defaults::session-words (tuatara.defaults::session-entry-words entry))))
      (tuatara.buffer:kill-buffer list)
      ;; opened again in an editor, its views in place
      (let ((opened nil) (gone-to nil))
        (flet ((safe-p (buffer) (and buffer (tuatara.io:safe-visit-p buffer) t))
               (done (buffer) (when (and buffer (tuatara.buffer:live-buffer-p buffer)) (tuatara.buffer:kill-buffer buffer))))
          (auto-save-session
           (list (list :until (lambda ()
                                (let ((buffer (tuatara.defaults::session-open entry)))
                                  (setf opened (safe-p buffer))
                                  (done buffer))
                                (let ((buffer (tuatara.defaults::go-to-file-place "place" place)))
                                  (setf gone-to (safe-p buffer))
                                  (done buffer))
                                t))))
          (true opened)
          (true gone-to))))))

(define-test (session frames-kept-and-opened-again)
  ;; each frame's windows kept in a section of its own, the frame worked in first; opened again
  ;; as frames, in a window and in a terminal alike
  (with-test-directory (dir)
    (let ((one (namestring (put-file (merge-pathnames "one.txt" dir) "one")))
          (two (namestring (put-file (merge-pathnames "two.txt" dir) "two")))
          (tuatara-user:*keep-session* t)
          (tuatara.defaults::*modal-editing* nil))
      (ignore-errors (delete-file (tuatara.defaults::session-path)))
      (forget-session-buffers)
      (let ((f (tuatara.frontend.fake:make-fake-frontend :width 120 :height 30 :font-steps 0)))
        (queue-test-keys f (list (format nil "C-x C-f C-a C-k ~a RET C-x 5 f C-a C-k ~a RET"
                                         (rimu-typed one) (rimu-typed two))))
        (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults))
      (let ((kept (alexandria:read-file-into-string (tuatara.defaults::session-path))))
        (true (search (format nil "frame~%window 1 0 file 0 ~a~%frame~%window 1 0 file 0 ~a~%end" two one) kept)
              "~a" kept))
      (multiple-value-bind (buffers tree others) (tuatara.defaults::read-session)
        (declare (ignore buffers))
        (is equal (list :window t 0 (list :file 0 two)) tree)
        (is equal (list (list :window t 0 (list :file 0 one))) others))
      ;; in a window: both frames, the one worked in first
      (forget-session-buffers)
      (let* ((f (tuatara.frontend.fake:make-fake-frontend :width 120 :height 30 :font-steps 0))
             (editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults)))
        (is equal '("two.txt" "one.txt")
            (mapcar (lambda (frame)
                      (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:frame-window frame))))
                    (tuatara.command:editor-frames editor)))
        (is eq (first (tuatara.command:editor-frames editor)) (tuatara.command:editor-frame editor)))
      ;; in a terminal: both frames, taking turns on it, the one worked in shown
      (forget-session-buffers)
      (multiple-value-bind (f editor) (session-start nil)
        (is equal '("two.txt" "one.txt")
            (mapcar (lambda (frame)
                      (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:frame-window frame))))
                    (tuatara.command:editor-frames editor)))
        (is eq (first (tuatara.command:editor-frames editor)) (tuatara.command:editor-frame editor))
        (true (tuatara.frontend.fake:fake-frame-showing f "] F1 two.txt")))
      (let ((kept (alexandria:read-file-into-string (tuatara.defaults::session-path))))
        (true (search (format nil "frame~%window 1 0 file 0 ~a~%frame~%window 1 0 file 0 ~a~%end" two one) kept)
              "~a" kept))
      ;; and so in a window again: both frames
      (forget-session-buffers)
      (let* ((f (tuatara.frontend.fake:make-fake-frontend :width 120 :height 30 :font-steps 0))
             (editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults)))
        (is = 2 (length (tuatara.command:editor-frames editor))))
      (forget-session-buffers))))

(define-test (session frames-of-a-session-bounded)
  ;; a session of a thousand frames opens sixteen, in a window; the others are kept as they
  ;; were, never dropped, and the session written back never holds more frames than it had
  (let ((tuatara-user:*keep-session* t)
        (tuatara.defaults::*modal-editing* nil)
        (text (with-output-to-string (out)
                (format out "tuatara session 1~%")
                (dotimes (i 1000) (format out "frame~%window 1 ~d scratch 0 *scratch*~%" i))
                (format out "end~%"))))
    (flet ((frames-written ()
             (count "frame" (uiop:split-string (alexandria:read-file-into-string (tuatara.defaults::session-path))
                                               :separator '(#\Newline))
                    :test #'string=)))
      (forget-session-buffers)
      (alexandria:write-string-into-file text (tuatara.defaults::session-path) :if-exists :supersede)
      (let* ((f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 20 :font-steps 0))
             (editor (progn (queue-test-keys f (list "C-x 5 2"))
                            (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults))))
        ;; sixteen opened, and one more by C-x 5 2
        (is = 17 (length (tuatara.command:editor-frames editor))))
      (is = 1000 (frames-written))
      ;; the sections not opened are those read, as they were, but the last, which the frame
      ;; opened since took the room of
      (let ((written (alexandria:read-file-into-string (tuatara.defaults::session-path))))
        (true (search (format nil "frame~%window 1 998 scratch 0 *scratch*~%end") written))
        (false (search "window 1 999 " written)))
      ;; in a terminal: sixteen too, every other section kept
      (multiple-value-bind (f editor) (session-start nil)
        (declare (ignore f))
        (is = 16 (length (tuatara.command:editor-frames editor))))
      (is = 1000 (frames-written))
      (forget-session-buffers))))

(define-test (session frames-that-cannot-open-kept)
  ;; a frame of the session that cannot open (a window refused by the desktop) leaves its section
  ;; and those after it in the session as they were
  (let ((tuatara-user:*keep-session* t)
        (tuatara.defaults::*modal-editing* nil)
        (text (with-output-to-string (out)
                (format out "tuatara session 1~%")
                (dotimes (i 3) (format out "frame~%window 1 ~d scratch 0 *scratch*~%" i))
                (format out "end~%"))))
    (forget-session-buffers)
    (alexandria:write-string-into-file text (tuatara.defaults::session-path) :if-exists :supersede)
    (let ((editor (with-functions-replaced ((tuatara.command:open-frame
                                             (lambda (&rest arguments)
                                               (declare (ignore arguments))
                                               (error "No window could be opened"))))
                    (let ((f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 20 :font-steps 0)))
                      (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults)))))
      (is = 1 (length (tuatara.command:editor-frames editor))))
    (let ((written (alexandria:read-file-into-string (tuatara.defaults::session-path))))
      (true (search (format nil "frame~%window 1 1 scratch 0 *scratch*~%frame~%window 1 2 scratch 0 *scratch*~%end")
                    written)
            "~a" written))
    (forget-session-buffers)))

(define-test (session never-evaluated-and-off)
  (with-test-directory (dir)
    (let ((one (namestring (merge-pathnames "one.txt" dir))))
      (alexandria:write-string-into-file "one" one)
      ;; not of its own kind: left alone, nothing in it evaluated, the editor starts as usual
      (let ((tuatara-user:*keep-session* t))
        (dolist (text (list (format nil "(progn (setf *session-file-evaluated* t))~%")
                            (format nil "tuatara session 1~%frame~%split stacked 2 #.(setf *session-file-evaluated* t) 0.5~%")
                            (format nil
                                    "tuatara session 1~%frame~%window 1 0 file 0 ~a~%window 0 0 file 0 ~a~%" one one)
                            (format nil "tuatara session 1~%frame~%split stacked 100000 0.5 0.5~%")
                            ;; shares of a split that are none or less
                            (format nil "tuatara session 1~%frame~%split stacked 2 0 1~%~
                                         window 1 0 scratch 0 *scratch*~%window 0 0 scratch 0 *scratch*~%end~%")
                            (format nil "tuatara session 1~%frame~%split stacked 2 -0.5 1.5~%~
                                         window 1 0 scratch 0 *scratch*~%window 0 0 scratch 0 *scratch*~%end~%")))
          (forget-session-buffers)
          (alexandria:write-string-into-file text (tuatara.defaults::session-path) :if-exists :supersede)
          (multiple-value-bind (f editor) (session-start nil)
            (declare (ignore f))
            (is = 1 (length (tuatara.command:editor-windows editor))))
          (false (boundp '*session-file-evaluated*))))
      ;; off: nothing written, nothing opened again
      (forget-session-buffers)
      (ignore-errors (delete-file (tuatara.defaults::session-path)))
      (let ((tuatara-user:*keep-session* nil))
        (session-start (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed one)))
        (false (probe-file (tuatara.defaults::session-path))))
      (forget-session-buffers))))

(define-test (session startup-file-that-cannot-open)
  ;; a file given at the start that cannot be read is said, and the others open
  (with-test-directory (dir)
    (let ((locked (put-file (merge-pathnames "locked.txt" dir) "hidden"))
          (open (put-file (merge-pathnames "open.txt" dir) "shown")))
      (sb-posix:chmod (namestring locked) 0)
      (unwind-protect
           (let ((f (tuatara.frontend.fake:make-fake-frontend :width 120 :height 8)))
             (tuatara.frontend.fake:fake-queue-keys f "C-g")
             (let ((editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                                         :files (list (namestring locked) (namestring open)))))
               (is string= "open.txt" (tuatara.buffer:buffer-name (session-buffer editor)))
               (true (tuatara.frontend.fake:fake-frame-showing f "locked.txt:"))))
        (sb-posix:chmod (namestring locked) #o600)))))

(define-test (session named-file-keeps-its-place)
  ;; a file named at the start that the session holds too stays where it opened, not at the session's point
  (with-test-directory (dir)
    (let ((one (namestring (put-file (merge-pathnames "one.txt" dir) (format nil "one~%two~%three~%"))))
          (tuatara-user:*keep-session* t))
      (forget-session-buffers)
      (alexandria:write-string-into-file (format nil "tuatara session 1~%buffer file 8 ~a~%frame~%window 1 0 file 8 ~a~%end~%"
                                                 one one)
                                         (tuatara.defaults::session-path) :if-exists :supersede)
      (let* ((f (tuatara.frontend.fake:make-fake-frontend :width 120 :height 30))
             (editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults :files (list one))))
        (is = 0 (tuatara.buffer:buffer-point (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
      (forget-session-buffers))))

(define-test (session sleeps-while-left-alone)
  ;; with nothing done since the last look, the session is not looked at and no wake is asked for
  (let ((tuatara-user:*keep-session* t)
        (tuatara.defaults::*session-looked* (get-internal-real-time))
        (tuatara.defaults::*session-written* '("tuatara session 1" "end"))
        (tuatara.command:*last-input-time* (- (get-internal-real-time) internal-time-units-per-second)))
    (false (tuatara.defaults::session-tick nil))))

(define-test (session writing-that-failed-tried-again)
  ;; a session that could not be written is written at the next look, though nothing was done meanwhile
  (let ((tuatara-user:*keep-session* t)
        (tuatara-user:*keep-session-interval* 1)
        (tuatara.command:*last-input-time* (get-internal-real-time))
        (path (tuatara.defaults::session-path))
        (failed 0))
    (setf tuatara.defaults::*session-looked* nil tuatara.defaults::*session-written* nil)
    (tuatara.io:ensure-private-directory (tuatara.io:parent-path (tuatara.io:native path)))
    (ignore-errors (delete-file path))
    (sb-int:encapsulate 'tuatara.defaults::session-lines 'lines-test
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (list "tuatara session 1" "end")))
    (sb-int:encapsulate 'tuatara.io:write-private-file 'full-test
                        (lambda (function file &rest arguments)
                          (if (and (equal (tuatara.io:native file) (tuatara.io:native path)) (zerop failed))
                              (progn (incf failed) (error "no space left"))
                              (apply function file arguments))))
    (unwind-protect
         (progn
           (tuatara.defaults::session-tick nil)
           (true (wait-until (lambda () (and (= 1 failed) (null tuatara.defaults::*session-written*))) 10))
           (false (probe-file path))
           (setf tuatara.command:*last-input-time* 0
                 tuatara.defaults::*session-looked* (- (get-internal-real-time)
                                                       (* 2 internal-time-units-per-second)))
           (tuatara.defaults::session-tick nil)
           (true (wait-until (lambda () (probe-file path)) 10) "tried again"))
      (sb-int:unencapsulate 'tuatara.defaults::session-lines 'lines-test)
      (sb-int:unencapsulate 'tuatara.io:write-private-file 'full-test)
      (setf tuatara.defaults::*session-looked* nil tuatara.defaults::*session-written* nil))))

(define-test (session interval-below-one-second-acts-as-one)
  ;; with the interval 0, two looks within a second at changed sessions write the session once
  (let ((tuatara-user:*keep-session* t)
        (tuatara-user:*keep-session-interval* 0)
        (tuatara.defaults::*session-looked* nil)
        (tuatara.defaults::*session-written* nil)
        (tuatara.defaults::*session-time* nil)
        (tuatara.command:*last-input-time* (get-internal-real-time))
        (writes 0)
        (counter 0))
    (sb-int:encapsulate 'tuatara.defaults::session-lines 'count-test
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (list (format nil "look ~d" (incf counter)))))
    (sb-int:encapsulate 'tuatara.defaults::session-writer 'count-test
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (lambda () (incf writes))))
    (unwind-protect
         (progn
           (tuatara.defaults::session-tick nil)
           (sleep 0.1)
           (setf tuatara.command:*last-input-time* (get-internal-real-time))
           (is eql 1 (tuatara.defaults::session-tick nil))
           (sleep 0.2)
           (is = 1 writes))
      (sb-int:unencapsulate 'tuatara.defaults::session-lines 'count-test)
      (sb-int:unencapsulate 'tuatara.defaults::session-writer 'count-test)
      (setf tuatara.defaults::*session-written* nil))))

(define-test (session time-alone-not-written-again)
  ;; a session whose only change is the time going on, as the end of a client still running, is not written again
  (let ((tuatara-user:*keep-session* t)
        (tuatara.defaults::*session-looked* nil)
        (tuatara.defaults::*session-written* nil)
        (tuatara.defaults::*session-time* nil)
        (tuatara.command:*last-input-time* (get-internal-real-time))
        (writes 0))
    (sb-int:encapsulate 'tuatara.defaults::session-lines 'time-test
                        (lambda (function editor &optional (now (get-universal-time)))
                          (declare (ignore function editor))
                          (list (format nil "client 1 0 ~d -" now))))
    (sb-int:encapsulate 'tuatara.defaults::session-writer 'time-test
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (lambda () (incf writes))))
    (unwind-protect
         (progn
           (tuatara.defaults::session-tick nil)
           (sleep 1.1)
           (setf tuatara.defaults::*session-looked* nil
                 tuatara.command:*last-input-time* (get-internal-real-time))
           (tuatara.defaults::session-tick nil)
           (sleep 0.2)
           (is = 1 writes))
      (sb-int:unencapsulate 'tuatara.defaults::session-lines 'time-test)
      (sb-int:unencapsulate 'tuatara.defaults::session-writer 'time-test))))

(define-test (session scratch-buffers-kept-as-listed)
  ;; every scratch buffer listed is kept in the session as a scratch buffer, one added to the list too
  (let ((tuatara.defaults::*scratch-buffers*
          (append tuatara.defaults::*scratch-buffers* '(("*markdown-scratch*" fundamental-mode "")))))
    (let ((buffer (tuatara.buffer:make-buffer "*markdown-scratch*")))
      (unwind-protect (is equal (list :scratch 0 "*markdown-scratch*") (tuatara.defaults::session-entry buffer))
        (tuatara.buffer:kill-buffer buffer)))
    (true (tuatara.defaults::scratch-buffer-name-p "*lisp-scratch*"))
    (true (tuatara.defaults::scratch-buffer-name-p "*scratch*"))
    (let ((buffer (tuatara.buffer:make-buffer "*not-scratch*")))
      (unwind-protect (false (tuatara.defaults::session-entry buffer))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (session buffer-wheel-kept-and-opened-again)
  (with-test-directory (dir)
    (let ((one (namestring (merge-pathnames "one.txt" dir)))
          (two (namestring (merge-pathnames "two.txt" dir)))
          (tuatara-user:*keep-session* t)
          (tuatara.defaults::*buffer-wheels* '())
          (tuatara.defaults::*modal-editing* nil))
      (alexandria:write-string-into-file "one" one)
      (alexandria:write-string-into-file "two" two)
      (ignore-errors (delete-file (tuatara.defaults::session-path)))
      (forget-session-buffers)
      ;; two.txt put on the wheel first, then one.txt, which is shown last
      (session-start (format nil "C-x C-f C-a C-k ~a RET C-x C C-x C-f C-a C-k ~a RET C-x C"
                             (rimu-typed two) (rimu-typed one)))
      (let* ((kept (alexandria:read-file-into-string (tuatara.defaults::session-path)))
             (lines (uiop:split-string kept :separator '(#\Newline)))
             (first-wheel (position-if (lambda (line) (uiop:string-prefix-p "wheel " line)) lines)))
        (true first-wheel "~a" kept)
        (is equal (list (format nil "wheel file 0 ~a" two) (format nil "wheel file 0 ~a" one) "end" "")
            (subseq lines first-wheel) "~a" kept)
        ;; the wheel lines come after every frame, so a reader that stops at a line it does not know has them
        (false (find-if (lambda (line) (or (uiop:string-prefix-p "frame" line) (uiop:string-prefix-p "window" line)))
                        (subseq lines first-wheel))))
      ;; started again without files: the same buffers on the wheel, in the same order
      (forget-session-buffers)
      (is equal '() (tuatara.defaults::buffer-wheel nil))
      (session-start nil)
      (is equal '("two.txt" "one.txt") (mapcar #'tuatara.buffer:buffer-name (tuatara.defaults::buffer-wheel nil))))))

(define-test (session session-without-a-wheel-still-reads)
  (with-test-directory (dir)
    (let ((one (namestring (merge-pathnames "one.txt" dir)))
          (tuatara-user:*keep-session* t)
          (tuatara.defaults::*buffer-wheels* '())
          (tuatara.defaults::*modal-editing* nil))
      (alexandria:write-string-into-file "one" one)
      (forget-session-buffers)
      ;; a session as releases before the wheel wrote it
      (alexandria:write-string-into-file (format nil "tuatara session 1~%frame~%window 1 0 file 0 ~a~%end~%" one)
                                         (tuatara.defaults::session-path) :if-exists :supersede)
      (multiple-value-bind (buffers tree others sections clients wheel) (tuatara.defaults::read-session)
        (declare (ignore buffers others sections clients))
        (true tree)
        (is equal '() wheel))
      (let ((editor (nth-value 1 (session-start nil))))
        (is string= "one.txt" (tuatara.buffer:buffer-name
                               (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
      (is equal '() (tuatara.defaults::buffer-wheel nil))
      ;; one with a wheel line for a file no longer there leaves it off, and one with an unreadable line is read
      (alexandria:write-string-into-file
       (format nil "tuatara session 1~%frame~%window 1 0 file 0 ~a~%wheel file 0 ~a~%wheel nonsense~%end~%" one
               (namestring (merge-pathnames "gone.txt" dir)))
       (tuatara.defaults::session-path) :if-exists :supersede)
      (forget-session-buffers)
      (session-start nil)
      (is equal '() (tuatara.defaults::buffer-wheel nil)))))

(defun kept-group-session-text (one two)
  "A session file of an editor running in the background that holds two groups of clients that ended, with
a wheel each, and one wheel of an editor of its own."
  (format nil "tuatara session 1~%client 1 100 200 -~%buffer file 0 ~a~%buffer file 0 ~a~%client 2 150 250 -~%~
               buffer file 0 ~a~%wheel file 0 ~a~%client-wheel 1 file 0 ~a~%client-wheel 1 file 0 ~a~%~
               client-wheel 2 file 0 ~a~%end~%"
          one two two one two one two))

(define-test (session client-wheels-kept-and-come-back)
  ;; each kept group has its wheel, written after the groups so that an older reader stops before it, read
  ;; back with the group, and given to the client that takes the group up
  (with-test-directory (dir)
    (let ((one (namestring (merge-pathnames "one.txt" dir)))
          (two (namestring (merge-pathnames "two.txt" dir)))
          (tuatara-user:*keep-session* t)
          (tuatara.defaults::*buffer-wheels* '())
          (tuatara.defaults::*client-layouts* '())
          (tuatara.defaults::*evidence-waiting* '())
          (tuatara.defaults::*modal-editing* nil))
      (alexandria:write-string-into-file "one" one)
      (alexandria:write-string-into-file "two" two)
      (forget-session-buffers)
      (alexandria:write-string-into-file (kept-group-session-text one two) (tuatara.defaults::session-path)
                                         :if-exists :supersede)
      ;; read: the groups are as they were without the wheels, the wheels by the number of the group
      (multiple-value-bind (buffers tree others sections clients wheel client-wheels) (tuatara.defaults::read-session)
        (declare (ignore buffers tree others sections))
        (is = 2 (length clients))
        (is equal (list :file 0 two) (first (getf (second clients) :entries)))
        (is equal (list (list :file 0 one)) wheel)
        (is equal (list (list 1 (list :file 0 two) (list :file 0 one)) (list 2 (list :file 0 two))) client-wheels))
      ;; opened again by the editor running in the background: each group's wheel with it, numbered as the groups are
      (let ((groups '()) (taken nil))
        (run-keys (list (lambda ()
                          (let ((editor tuatara.command:*editor*))
                            (tuatara.defaults::open-ended-groups editor)
                            (setf groups (remove-if-not #'tuatara.command:client-remote
                                                        (tuatara.command:editor-clients editor)))
                            (let ((client (tuatara.command:make-client :number 9 :remote t)))
                              (setf (tuatara.command:editor-clients editor)
                                    (append (tuatara.command:editor-clients editor) (list client)))
                              (tuatara.defaults::take-up-ended-group editor client (first groups))
                              (setf taken client)))))
                  :text "" :width 60)
        (is = 2 (length groups))
        (flet ((names (client) (mapcar #'tuatara.buffer:buffer-name (tuatara.defaults::buffer-wheel client))))
          (is equal '() (names (first groups)))
          (is equal '("two.txt") (names (second groups)))
          (is equal '("two.txt" "one.txt") (names taken)))))))

(define-test (session client-wheels-written-after-the-groups)
  ;; the lines of a client's wheel come after every group and the editor's own wheel, so that a reader that stops
  ;; at a line it does not know has everything else
  (with-test-directory (dir)
    (let ((one (namestring (merge-pathnames "one.txt" dir)))
          (c2 (tuatara.command:make-client :number 2 :remote t))
          (tuatara.defaults::*buffer-wheels* '())
          (lines nil))
      (alexandria:write-string-into-file "one" one)
      (forget-session-buffers)
      (let ((buffer (tuatara.io:visit-file one)))
        (setf (tuatara.buffer:buffer-local buffer :clients) (list c2)
              (tuatara.defaults::buffer-wheel c2) (list buffer)
              (tuatara.defaults::buffer-wheel nil) (list buffer)))
      (run-keys (list (as-daemon-client c2 '()) (lambda () (setf lines (tuatara.defaults::session-lines tuatara.command:*editor*))))
                :text "" :width 60)
      (let ((first-wheel (position-if (lambda (line) (uiop:string-prefix-p "wheel " line)) lines)))
        (true first-wheel "~{~a~%~}" lines)
        (is equal (list (format nil "wheel file 0 ~a" one) (format nil "client-wheel 2 file 0 ~a" one) "end")
            (subseq lines first-wheel))
        (true (< (position-if (lambda (line) (uiop:string-prefix-p "client 2" line)) lines) first-wheel))))))

(define-test (session key-directories-kept-and-come-back)
  ;; where the clients of an editor running in the background keep gpg's keys is written last, past all an older reader
  ;; reads, and kept from programs shut in once the session is opened again, before its files are, even when the rest of
  ;; it cannot be read; a directory not named from the root is none
  (with-test-directory (dir)
    (let* ((one (namestring (put-file (merge-pathnames "one.txt" dir) "one")))
           (keys (namestring (ensure-directories-exist (merge-pathnames "project/keys/" dir))))
           (line (format nil "@key-directory ~a" keys))
           (tuatara-user:*keep-session* t)
           (tuatara.defaults::*client-layouts* '())
           (tuatara.defaults::*evidence-waiting* '()))
      (flet ((opened-again (text)
               ;; what the session TEXT is read to, and whether the keys were shown as its file was opened and after
               (alexandria:write-string-into-file text (tuatara.defaults::session-path) :if-exists :supersede)
               (forget-session-buffers)
               (let ((shown '()) (lines nil))
                 (flet ((look (&rest ignored)
                          (declare (ignore ignored))
                          (push (and (tuatara.io:shown-place-p keys) t) shown)))
                   (let ((tuatara.buffer:*find-file-functions* (cons #'look tuatara.buffer:*find-file-functions*)))
                     (run-keys (list (lambda ()
                                       (tuatara.defaults::open-ended-groups tuatara.command:*editor*)
                                       (look)
                                       (setf lines (tuatara.defaults::session-lines tuatara.command:*editor*))))
                               :text "" :width 60)))
                 (values (reverse shown) lines))))
        (let ((group (format nil "tuatara session 1~%client 1 100 200 -~%buffer file 0 ~a~%wheel file 0 ~a~%" one one)))
          (multiple-value-bind (shown lines)
              (opened-again (format nil "~a~a~%@key-directory keys/~%@later line~%end~%" group line))
            (is equal '(nil nil) shown)
            (is equal (list line "end") (last lines 2))
            (is = 1 (count-if (lambda (line) (uiop:string-prefix-p "@key-directory" line)) lines)))
          (is equal '(t t) (opened-again (format nil "~aend~%" group))))
        (is equal '(nil) (opened-again (format nil "tuatara session 1~%client x~%~a~%end~%" line)))
        (is equal '(t) (opened-again (format nil "another program's file~%~a~%" line)))
        ;; a name with a line's end in it stays one line
        (let ((odd (format nil "/tmp/a b~%@key-directory /c\\d/")))
          (alexandria:write-string-into-file
           (format nil "tuatara session 1~%@key-directory ~a~%end~%" (tuatara.defaults::escape-path odd))
           (tuatara.defaults::session-path) :if-exists :supersede)
          (is equal (list odd) (nth-value 1 (tuatara.defaults::session-file-lines))))))))

(defun key-directories-taken-up (text)
  "The directories of keys the editor holds once it has opened again TEXT, a session of an editor running in the
background, and the lines it then writes."
  (alexandria:write-string-into-file text (tuatara.defaults::session-path) :if-exists :supersede)
  (forget-session-buffers)
  (let ((held '()) (lines '()) (tuatara.defaults::*client-layouts* '()) (tuatara.defaults::*evidence-waiting* '())
        ;; the test's own editor neither opens nor writes it
        (tuatara-user:*keep-session* nil))
    (run-keys (list (lambda ()
                      (let ((editor tuatara.command:*editor*))
                        (tuatara.defaults::open-ended-groups editor)
                        (setf held (tuatara.command:editor-key-directories editor)
                              lines (tuatara.defaults::session-lines editor)))))
              :text "" :width 60)
    (values held lines)))

(define-test (session key-directories-gone-from-temporary-ones-dropped)
  ;; one gone from a temporary directory is dropped, any other kept, there or not, each once; a temporary directory not
  ;; there itself drops nothing, nor does one leading by a link to a drive not mounted
  (with-test-directory (dir)
    (let* ((own (namestring (ensure-directories-exist (merge-pathnames "own/" dir))))
           (there (concatenate 'string own "there")) (link (concatenate 'string own "link"))
           (away "/run/media/nobody/no-such-drive/keys") (elsewhere "/no-such-place/keys"))
      (ensure-directories-exist (concatenate 'string there "/"))
      (sb-posix:symlink "/run/media/nobody/no-such-drive" link)
      (flet ((held (&rest directories)
               (multiple-value-bind (held lines)
                   (key-directories-taken-up (format nil "tuatara session 1~%~{@key-directory ~a~%~}end~%" directories))
                 (is equal held (loop for line in lines
                                      when (uiop:string-prefix-p "@key-directory " line)
                                        collect (subseq line (length "@key-directory "))))
                 held)))
        (is equal (list there away elsewhere (concatenate 'string link "/keys"))
            (held there "/tmp/no-such-keys" away "/var/tmp/no-such/keys" there elsewhere
                  (concatenate 'string link "/keys")))
        (with-environment-variable ("XDG_RUNTIME_DIR" own)
          (is equal (list there) (held (concatenate 'string own "gone") there)))
        (with-environment-variable ("TMPDIR" "/no-such-place")
          (is equal (list elsewhere) (held elsewhere)))
        (with-environment-variable ("TMPDIR" "/")
          (is equal (list elsewhere) (held elsewhere)))))))

(define-test (session key-directories-read-as-they-were-named)
  ;; a name that is not UTF-8 comes back as its octets, its keys shown to no program; a line with a null (NUL) in it is
  ;; passed over, other places looked at as ever, and not written back
  (with-test-directory (dir)
    (let* ((tuatara-user:*keep-session* nil)
           (odd (concatenate 'string (tuatara.io:native dir) "project/" (string (code-char #xDCFF)) "keys"))
           (nul (format nil "/a~ab" (code-char 0))))
      (tuatara.io:ensure-directories (concatenate 'string odd "/"))
      (forget-session-buffers)
      (let ((shown :not-looked) (other :not-looked) (held '()))
        (funcall (tuatara.defaults::session-writer (list "tuatara session 1" (format nil "@key-directory ~a" nul)
                                                         (format nil "@key-directory ~a" odd) "end")))
        (run-keys (list (lambda ()
                          (tuatara.defaults::open-ended-groups tuatara.command:*editor*)
                          (setf held (tuatara.command:editor-key-directories tuatara.command:*editor*)
                                shown (ignore-errors (tuatara.io:shown-place-p odd))
                                other (ignore-errors (tuatara.io:shown-place-p "/usr/share")))))
                  :text "" :width 60)
        ;; the tests' own cleaning up reads no such name
        (sb-posix:rmdir odd)
        (is equal (list odd) held)
        (is eq nil shown)
        (is eq t other)))))

(define-test (session key-directories-never-cost-the-session)
  ;; more of them than a session may be long: the files are opened again all the same, and all the directories held
  (with-test-directory (dir)
    (let* ((one (namestring (put-file (merge-pathnames "one.txt" dir) "one")))
           (name (make-string 200 :initial-element #\k))
           (long (format nil "~{/~a~}" (loop repeat 15 collect name)))
           (group (format nil "client 1 100 200 -~%buffer file 0 ~a" one)))
      (multiple-value-bind (held lines)
          (key-directories-taken-up (format nil "tuatara session 1~%~a~%~{@key-directory ~a~%~}end~%" group
                                            (loop for i below 1500 collect (format nil "/no-such-place/~d~a" i long))))
        (true (> (length (file-text (tuatara.defaults::session-path))) (* 4 1024 1024)))
        (is = 1500 (length held))
        (true (member (format nil "buffer file 0 ~a" one) lines :test #'string=))))))

;; Regression: a line longer than a session may be ended the reading, and the directories after it were lost.
(define-test (session key-directories-read-past-a-long-line)
  (let ((keys "/no-such-place/keys") (long (make-string (* 5 1024 1024) :initial-element #\k)))
    (is equal (list keys)
        (key-directories-taken-up (format nil "tuatara session 1~%buffer file 0 /~a~%@key-directory ~a~%end~%"
                                          long keys)))
    (is eq nil (tuatara.defaults::read-session))
    (is equal '() (key-directories-taken-up (format nil "~a~%@key-directory ~a~%end~%" long keys)))))

(define-test (session key-directories-kept-by-an-editor-started-with-files)
  ;; the session's files opened behind those named: the directories of keys are taken up and written again
  (with-test-directory (dir)
    (let ((tuatara-user:*keep-session* t) (keys "/no-such-place/keys")
          (one (namestring (put-file (merge-pathnames "one.txt" dir) "one"))))
      (alexandria:write-string-into-file (format nil "tuatara session 1~%@key-directory ~a~%end~%" keys)
                                         (tuatara.defaults::session-path) :if-exists :supersede)
      (forget-session-buffers)
      (let ((editor (tuatara.command:run-editor (tuatara.frontend.fake:make-fake-frontend :width 80 :height 20)
                                                :setup #'tuatara.defaults:install-defaults :files (list one))))
        (is equal (list keys) (tuatara.command:editor-key-directories editor))
        (true (search (format nil "~%@key-directory ~a~%" keys) (file-text (tuatara.defaults::session-path))))))))
