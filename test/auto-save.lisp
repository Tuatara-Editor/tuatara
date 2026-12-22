;;;; test/auto-save.lisp --- Changes not saved kept in a copy of their own, and taken back with M-x recover-file.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test auto-save
  :description "Changes not saved are copied after a pause into a directory of their own, for you alone,
never into the file; a save deletes the copy, quitting without one keeps it, the next visit says
so and M-x recover-file takes it back as one edit; nothing opened safely is copied; a name too
long is kept beside its copy.")

(defvar *session-messages-start* 0
  "Where in *Messages* what was said since the step before the one
AUTO-SAVE-SESSION waits on now began starts: a message said as a step's work
went on is there for the step after, however soon another followed it.")

(defvar *until-bound* 120
  "The most seconds a step (:until FUNCTION) of AUTO-SAVE-SESSION waits when
it names none: a bound on a wait that never ends, never what a test waits for;
a loaded machine, a suite running, may make a step wait long.")

(defun auto-save-session (steps &key (width 100) (height 20) pending cell-pixels)
  "Run an editor session on STEPS, each a string of keys, (:wait SECONDS), or
\(:until FUNCTION [SECONDS]) waiting until FUNCTION of no arguments is true:
for that, never for a time, SECONDS (*UNTIL-BOUND* when not given) only a
bound on a wait that never ends, the test failing past it. As a step begins,
*SESSION-MESSAGES-START* is where the step before it began. With PENDING,
what is queued counts as typed meanwhile, as keys pressed while the editor
waits are. CELL-PIXELS has the frontend show pictures. Returns the frontend
and the editor."
  (let* ((tuatara.command:*messages-kept* most-positive-fixnum)
         (f (tuatara.frontend.fake:make-fake-frontend :width width :height height :cell-pixels cell-pixels))
         (log (lambda () (tuatara.buffer:buffer-size (tuatara.command::messages-buffer))))
         (begun nil)
         (step-start (funcall log)))
    (when pending
      (setf (tuatara.frontend.fake:fake-pending f) (lambda (f) (tuatara.frontend.fake::fake-events f))))
    (setf *session-messages-start* step-start)
    (labels ((take (steps start)
               (let ((step (first steps)))
                 (unless (eq steps begun)
                   (setf begun steps
                         *session-messages-start* step-start
                         step-start (funcall log)))
                 (cond ((null steps))
                       ((and (consp step) (eq (first step) :wait))
                        (if (> (- (get-internal-real-time) start) (* (second step) internal-time-units-per-second))
                            (take (rest steps) (get-internal-real-time))
                            (progn
                              (sleep 0.02)
                              (tuatara.frontend.fake:fake-queue-event f (lambda () (take steps start))))))
                       ((and (consp step) (eq (first step) :until))
                        (let ((bound (or (third step) *until-bound*)))
                          (cond ((funcall (second step))
                                 (take (rest steps) (get-internal-real-time)))
                                ((> (- (get-internal-real-time) start) (* bound internal-time-units-per-second))
                                 (waited-in-vain (second step) bound)
                                 (take (rest steps) (get-internal-real-time)))
                                (t
                                 (sleep 0.02)
                                 (tuatara.frontend.fake:fake-queue-event f (lambda () (take steps start)))))))
                       (t (queue-test-keys f (list step))
                          (tuatara.frontend.fake:fake-queue-event f
                                                                   (lambda ()
                                                                     (take (rest steps) (get-internal-real-time)))))))))
      (tuatara.frontend.fake:fake-queue-event f (lambda () (take steps (get-internal-real-time))))
      (values f (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults)))))

(defun messages-since-step ()
  "What *Messages* says since the step before the one AUTO-SAVE-SESSION waits
on began (*SESSION-MESSAGES-START*, an octet position); after the session,
since its last step but one began."
  (let ((log (tuatara.command::messages-buffer)))
    (tuatara.buffer:buffer-string log :start (min *session-messages-start* (tuatara.buffer:buffer-size log)))))

(defun recovered-p ()
  "True once notes.txt has been recovered, its buffer changed by the copy taken in."
  (let ((buffer (tuatara.buffer:find-buffer "notes.txt")))
    (and buffer (tuatara.buffer:buffer-modified-p buffer))))

(defun auto-saves-listed-p ()
  "True once the list of auto-saved copies is filled, its copies looked at in the background."
  (let ((list (tuatara.buffer:find-buffer "*Auto-saves*")))
    (and list (search "Auto-saved changes in" (tuatara.buffer:buffer-string list)))))

(defun copies-in (directory)
  "The names of the files in DIRECTORY."
  (mapcar #'file-namestring (uiop:directory-files directory)))

(define-test (auto-save kept-when-the-terminal-goes)
  ;; the editor stopping with no one asked, its terminal gone or hung up, writes the changes not saved as
  ;; auto-saved copies first, long before the pause that would copy them
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "notes.txt" dir)))
           (copies (namestring (merge-pathnames "copies/" dir)))
           (tuatara-user:*auto-save* t)
           (tuatara-user:*auto-save-directory* copies)
           (tuatara-user:*auto-save-idle* 3600)
           (tuatara.defaults::*modal-editing* nil))
      (alexandria:write-string-into-file "first line" file)
      (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) "M-> SPC k e a"))
      (let ((copy (first (uiop:directory-files copies))))
        (true copy)
        (when copy (is string= "first line kea" (alexandria:read-file-into-string copy))))
      (let ((buffer (tuatara.buffer:find-buffer "notes.txt")))
        (when buffer (tuatara.buffer:kill-buffer buffer))))))

(define-test (auto-save copied-and-recovered)
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "notes.txt" dir)))
           (copies (namestring (merge-pathnames "copies/" dir)))
           (tuatara-user:*auto-save* t)
           (tuatara-user:*auto-save-directory* copies)
           (tuatara-user:*auto-save-idle* 0.2)
           (tuatara.defaults::*modal-editing* nil))
      (alexandria:write-string-into-file "first line" file)
      (flet ((copy () (first (uiop:directory-files copies))))
        ;; typed, then a pause: copied, the file as it was
        (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) "M-> SPC k e a"
                                 (list :until (lambda () (copy)))))
        ;; killed with its changes not saved: the copy kept
        (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer "notes.txt"))
        (true (copy))
        (when (copy)
          (is string= "first line kea" (alexandria:read-file-into-string (copy)))
          (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (namestring (copy))))))
          (is = #o700 (logand #o777 (sb-posix:stat-mode (sb-posix:stat copies))))
          (true (search "notes.txt" (file-namestring (copy)))))
        (is string= "first line" (alexandria:read-file-into-string file))
        ;; the editor started again says so; the list shows it, newer than its file
        ;; (counted in the background, said a moment after the start)
        (let ((f (auto-save-session (list (list :wait 0.3)
                                          (format nil "M-x ~{~a~^ ~} RET" (map 'list #'string "auto-saves-manager"))
                                          (list :until #'auto-saves-listed-p)))))
          (true (tuatara.frontend.fake:fake-frame-showing f "1 file has changes auto-saved and not saved"))
          (true (tuatara.frontend.fake:fake-frame-showing f "Newer than the file"))
          (let ((list (tuatara.buffer:find-buffer "*Auto-saves*")))
            (true (and list (search "notes.txt" (tuatara.buffer:buffer-string list))))
            (when list (tuatara.buffer:kill-buffer list))))
        ;; visited again: said; recovered as one edit, which undo takes back; a save deletes the copy
        (multiple-value-bind (f editor)
            (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                     (format nil "M-x ~{~a~^ ~} RET y" (map 'list #'string "recover-file"))
                                     (list :until #'recovered-p)))
          (declare (ignore editor))
          (true (tuatara.frontend.fake:fake-frame-showing f "has changes auto-saved"))
          (true (tuatara.frontend.fake:fake-frame-showing f "notes.txt recovered"))
          (let ((buffer (tuatara.buffer:find-buffer "notes.txt")))
            (is string= "first line kea" (tuatara.buffer:buffer-string buffer))
            (true (tuatara.buffer:buffer-modified-p buffer))
            (tuatara.buffer:kill-buffer buffer)))
        (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                 (format nil "M-x ~{~a~^ ~} RET y" (map 'list #'string "recover-file"))
                                 (list :until #'recovered-p)
                                 "C-x C-s" (list :until (lambda () (null (copy))))))
        (is string= "first line kea" (alexandria:read-file-into-string file))
        (false (copy))
        (let ((buffer (tuatara.buffer:find-buffer "notes.txt")))
          (when buffer (tuatara.buffer:kill-buffer buffer)))
        ;; an open list follows the copies as they are written
        (auto-save-session (list (format nil "M-x ~{~a~^ ~} RET" (map 'list #'string "auto-saves-manager"))
                                 (list :until #'auto-saves-listed-p)
                                 (format nil "C-x b ~a RET" (rimu-typed "*lisp-scratch*"))
                                 (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                             "M-> SPC o w l"
                             (list :until (lambda () (copy)))
                                 (list :wait 0.2)))
        (let ((list (tuatara.buffer:find-buffer "*Auto-saves*")))
          (true (and list (search "Newer than the file" (tuatara.buffer:buffer-string list))))
          (when list (tuatara.buffer:kill-buffer list)))
        (let ((buffer (tuatara.buffer:find-buffer "notes.txt")))
          (when buffer
            (setf (tuatara.buffer:buffer-saved-number buffer) (tuatara.buffer:buffer-content-number buffer))
            (tuatara.buffer:kill-buffer buffer)))
        ;; from the list: RET opens the file and takes its changes in, d marks a copy for deletion and x
        ;; deletes it, after asking; R is not a second RET
        (false (tuatara.command:lookup-key tuatara.defaults::*auto-saves-keymap*
                 (tuatara.frontend:parse-key-sequence "R")))
        (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                             "M-> SPC b i r d"
                             (list :until (lambda () (copy)))))
        (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer "notes.txt"))
        (auto-save-session (list (format nil "M-x ~{~a~^ ~} RET" (map 'list #'string "auto-saves-manager"))
                                 (list :until #'auto-saves-listed-p) "RET y"))
        (let ((buffer (tuatara.buffer:find-buffer "notes.txt")))
          (true buffer)
          (when buffer
            (is string= "first line kea bird" (tuatara.buffer:buffer-string buffer))
            (setf (tuatara.buffer:buffer-saved-number buffer) (tuatara.buffer:buffer-content-number buffer))
            (tuatara.buffer:kill-buffer buffer)))
        ;; a copy again, its buffer killed with the changes not saved; the list made afresh
        (let ((list (tuatara.buffer:find-buffer "*Auto-saves*"))) (when list (tuatara.buffer:kill-buffer list)))
        (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file))
                             "M-> SPC o w l"
                             (list :until (lambda () (copy)))))
        (tuatara.buffer:kill-buffer (tuatara.buffer:find-buffer "notes.txt"))
        (true (copy))
        ;; x asks a short question, the path beside it, and the list has the M column title
        (let ((f (auto-save-session (list (format nil "M-x ~{~a~^ ~} RET" (map 'list #'string "auto-saves-manager"))
                                          (list :until #'auto-saves-listed-p)
                                          "d x"))))
          (true (tuatara.frontend.fake:fake-frame-showing-across-rows f "Delete the auto-saved changes of notes.txt?"))
          (true (tuatara.frontend.fake:fake-frame-showing f " M Written")))
        (let ((list (tuatara.buffer:find-buffer "*Auto-saves*"))) (when list (tuatara.buffer:kill-buffer list)))
        (let ((editor (nth-value 1
                                 (auto-save-session (list (format nil
                                                                  "M-x ~{~a~^ ~} RET"
                                                                  (map 'list #'string "auto-saves-manager"))
                                                          (list :until #'auto-saves-listed-p)
                                                          "d x y RET")))))
          (is string= "Deleted 1 auto-saved copy" (tuatara.command:editor-message editor)))
        (false (copy))
        (let ((list (tuatara.buffer:find-buffer "*Auto-saves*"))) (when list (tuatara.buffer:kill-buffer list)))))))

(define-test (auto-save copy-previewed-beside-the-list)
  ;; P in the list of auto-saved copies shows the copy on the line beside it, read only; P again takes it away
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "notes.txt" dir)))
           (copies (namestring (merge-pathnames "copies/" dir)))
           (tuatara-user:*auto-save-directory* copies)
           (tuatara.defaults::*modal-editing* nil))
      (alexandria:write-string-into-file "the file" file)
      (tuatara.io:ensure-private-directory copies)
      (alexandria:write-string-into-file "the words kept in the copy" (tuatara.defaults::auto-save-path file copies))
      (flet ((session ()
               (auto-save-session (list (format nil "M-x ~{~a~^ ~} RET" (map 'list #'string "auto-saves-manager"))
                                        (list :until #'auto-saves-listed-p)
                                        "P"
                                        (list :wait 0.1))
                                  :width 120)))
        (true (tuatara.frontend.fake:fake-frame-showing (session) "the words kept in the copy")
              "the copy shown beside the list")
        (true (notany (lambda (row) (search "the words kept in the copy" row))
                      (tuatara.frontend.fake:fake-screen (session)))
              "the preview gone once P is pressed again")
        (let ((list (tuatara.buffer:find-buffer "*Auto-saves*"))) (when list (tuatara.buffer:kill-buffer list)))))))

(define-test (auto-save following-the-file)
  ;; renamed, the copy follows the name; written as another file, saved, or its changes thrown away by a revert: gone
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "orig.txt" dir)))
           (copies (namestring (merge-pathnames "copies/" dir)))
           (tuatara-user:*auto-save* t)
           (tuatara-user:*auto-save-directory* copies)
           (tuatara-user:*auto-save-idle* 0.2)
           (tuatara.defaults::*modal-editing* nil))
      (alexandria:write-string-into-file "text" file)
      (flet ((copy-of (name) (find-if (lambda (copy) (search name copy)) (ignore-errors (copies-in copies))))
             (no-copies () (null (ignore-errors (copies-in copies))))
             (command (name) (format nil "M-x ~{~a~^ ~} RET" (map 'list #'string name))))
        (auto-save-session (list (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed file)) "M-> SPC a"
                                 (list :until (lambda () (copy-of "orig.txt")))
                                 (format nil "~a C-a C-k ~a RET" (command "rename-visited-file") (rimu-typed "new.txt"))
                                 (list :until (lambda () (and (copy-of "new.txt") (not (copy-of "orig.txt")))))))
        (true (copy-of "new.txt"))
        (false (copy-of "orig.txt"))
        (auto-save-session (list (format nil "C-x b ~a RET" (rimu-typed "new.txt")) "C-x C-s" (list :until #'no-copies)
                                 "SPC b" (list :until (lambda () (copy-of "new.txt")))
                                 (format nil
                                         "C-x C-w C-a C-k ~a RET"
                                         (rimu-typed (namestring (merge-pathnames "other.txt" dir))))
                                 (list :until #'no-copies)))
        (true (no-copies))
        (auto-save-session (list (format nil "C-x b ~a RET" (rimu-typed "other.txt"))
                             "SPC c"
                             (list :until (lambda () (copy-of "other.txt")))
                                 (format nil "~a y RET" (command "revert-buffer"))
                                 (list :until #'no-copies)))
        (true (no-copies))
        (kill-buffers-visiting dir)))))

(define-test (auto-save name-file-only-beside-a-shortened-copy)
  ;; the copies of /w/unit and /w/unit.path are two: deleting the first leaves the second, and the list reads
  ;; neither as the other's name; a shortened copy keeps its file's name beside it, deleted with it
  (with-test-directory (dir)
    (let* ((tuatara-user:*auto-save-directory* (namestring (merge-pathnames "copies/" dir)))
           (copies (tuatara.defaults::auto-save-directory))
           (long (format nil "/w/~a" (make-string 300 :initial-element #\n))))
      (tuatara.io:ensure-private-directory copies)
      (flet ((save (file text)
               (tuatara.defaults::write-auto-save (tuatara.text:string->rope text) file
                                                  (tuatara.defaults::auto-save-path file)))
             (listed ()
               (sort (mapcar (lambda (copy) (getf copy :file)) (tuatara.defaults::auto-save-copies)) #'string<)))
        (save "/w/unit" "changes of unit")
        (save "/w/unit.path" (format nil "/etc/shadow~%changes of unit.path"))
        (save long "changes of a long name")
        (is equal (sort (list "/w/unit" "/w/unit.path" long) #'string<) (listed))
        (tuatara.defaults::delete-auto-save-of "/w/unit")
        (is equal (sort (list "/w/unit.path" long) #'string<) (listed))
        (tuatara.defaults::delete-auto-save-of long)
        (is equal (list "/w/unit.path") (listed))
        (is equal (list "%2Fw%2Funit.path") (copies-in copies))))))

(define-test (auto-save failure-tried-again-after-the-longest-wait)
  ;; a copy that cannot be written is said once, and the same text is tried again only once the longest wait
  ;; has gone by
  (with-test-directory (dir)
    (let* ((file (put-file (namestring (merge-pathnames "f.txt" dir)) "text"))
           (blocker (put-file (namestring (merge-pathnames "blocker" dir)) "a file, no directory"))
           (tuatara-user:*auto-save* t)
           (tuatara-user:*auto-save-directory* (concatenate 'string blocker "/copies/"))
           (tuatara-user:*auto-save-idle* 0)
           (buffer (tuatara.io:visit-file file)))
      (unwind-protect
           (flet ((tick-and-wait ()
                    (prog1 (tuatara.defaults::auto-save-tick nil)
                      (let ((job (tuatara.buffer:buffer-local buffer 'tuatara.defaults::auto-save-job)))
                        (when job
                          (loop repeat 500 while (tuatara.runtime:job-running-p job) do (sleep 0.01))
                          (tuatara.runtime:take-in-jobs (lambda (taken) (eq taken job))))))))
             (tuatara.buffer:buffer-insert buffer 0 "x")
             (is eq t (tick-and-wait))
             (true (tuatara.buffer:buffer-local buffer 'tuatara.defaults::auto-save-failed))
             (false (eq t (tick-and-wait)))
             (false (tuatara.buffer:buffer-local buffer 'tuatara.defaults::auto-save-job))
             (let ((tuatara-user:*auto-save-interval* 0))
               (is eq t (tick-and-wait) "the same text tried again")))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (auto-save file-told-without-its-name-made)
  ;; a file not renamed since its auto-save is told at each key without making its name again
  (with-test-directory (dir)
    (let* ((file (put-file (namestring (merge-pathnames "g.txt" dir)) "text"))
           (buffer (tuatara.io:visit-file file)))
      (unwind-protect
           (progn
             (setf (tuatara.buffer:buffer-local buffer 'tuatara.defaults::auto-save-file)
                   (tuatara.io:native (tuatara.buffer:buffer-file buffer)))
             (tuatara.defaults::auto-save-follow-file buffer)
             (let ((names 0) (here sb-thread:*current-thread*))
               ;; counted on this thread alone: the file's watcher names files of its own
               (sb-int:encapsulate 'tuatara.io:native 'counted
                                   (lambda (function &rest arguments)
                                     (when (eq sb-thread:*current-thread* here) (incf names))
                                     (apply function arguments)))
               (unwind-protect (dotimes (i 1000) (tuatara.defaults::auto-save-follow-file buffer))
                 (sb-int:unencapsulate 'tuatara.io:native 'counted))
               (is = 0 names))
             (true (tuatara.buffer:buffer-local buffer 'tuatara.defaults::auto-save-file)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (auto-save never-for-evidence)
  ;; a file opened safely, a read-only one, a buffer too large: never copied; a name too long kept beside its copy
  (with-test-directory (dir)
    (let* ((copies (namestring (merge-pathnames "copies/" dir)))
           (tuatara-user:*auto-save* t)
           (tuatara-user:*auto-save-directory* copies))
      (let ((buffer (tuatara.buffer:make-buffer "evidence" :text "x")))
        (setf (tuatara.buffer:buffer-file buffer) (namestring (merge-pathnames "evidence.txt" dir)))
        (true (tuatara.defaults::auto-save-wanted-p buffer))
        (setf (tuatara.buffer:buffer-local buffer :read-only) t)
        (false (tuatara.defaults::auto-save-wanted-p buffer))
        (setf (tuatara.buffer:buffer-local buffer :read-only) nil)
        (let ((tuatara-user:*auto-save-size-limit* 0))
          (false (tuatara.defaults::auto-save-wanted-p buffer)))
        (let ((tuatara-user:*auto-save* nil))
          (false (tuatara.defaults::auto-save-wanted-p buffer)))
        (tuatara.buffer:kill-buffer buffer))
      (let ((file (namestring (merge-pathnames "kept.txt" dir))))
        (alexandria:write-string-into-file "kept" file)
        (sb-posix:utimes file 946681200 946681200)
        (let ((tuatara.defaults::*modal-editing* nil))
          (auto-save-session (list (format nil "C-u C-x C-f C-a C-k ~a RET" (rimu-typed file))
                                   "C-x C-q M-> SPC x"
                                   (list :wait 0.3))))
        (let ((buffer (tuatara.buffer:find-buffer "kept.txt"))) (when buffer (tuatara.buffer:kill-buffer buffer)))
        (false (and (probe-file copies) (uiop:directory-files copies)))
        (is = 946681200 (sb-posix:stat-atime (sb-posix:stat file))))
      ;; a name too long for one name: its start and a number, the name beside it
      (let* ((long (format nil "/tmp/~a/notes.txt" (make-string 300 :initial-element #\a)))
             (copy (tuatara.defaults::auto-save-path long)))
        (true (< (length (file-namestring copy)) 255))
        (true (uiop:string-prefix-p copies copy))))))

(define-test (auto-save startup-count-in-the-background)
  ;; the files with newer auto-saved changes are counted away from the editor's thread, so that
  ;; a drive not answering cannot hold the start up; the count is said once they are
  (let ((thread nil) (here sb-thread:*current-thread*)
        (tuatara.defaults::*auto-saves-counting* nil)
        (tuatara.command:*tick-functions* (list 'tuatara.defaults::auto-saves-startup-notice)))
    (sb-int:encapsulate 'tuatara.defaults::auto-save-copies 'where
                        (lambda (f) (setf thread sb-thread:*current-thread*) (funcall f)))
    (unwind-protect
         (progn
           (loop repeat 500
                 while (tuatara.defaults::auto-saves-startup-notice nil)
                 do (sleep 0.01))
           (true thread)
           (false (eq thread here)))
      (sb-int:unencapsulate 'tuatara.defaults::auto-save-copies 'where))
    (false (member 'tuatara.defaults::auto-saves-startup-notice tuatara.command:*tick-functions*))))

(define-test (auto-save waiting-ticks-draw-nothing)
  ;; a tick function whose thread wakes the editor says :WAITING while it runs, not T or a number of seconds,
  ;; so that a drive that never answers does not keep the editor drawing; the session still counts it as work
  (let* ((release (sb-thread:make-semaphore))
         (held (lambda () (sb-thread:wait-on-semaphore release :timeout 10)))
         (gathering (tuatara.defaults::start-gathering "tuatara test held"
                                                       (lambda (give cancel)
                                                         (declare (ignore give cancel))
                                                         (funcall held))))
         (thread (tuatara.runtime:make-guarded-thread held :name "tuatara test held")))
    (unwind-protect
         (let ((tuatara.defaults::*auto-saves-counting* gathering)
               (tuatara.defaults::*recent-files-cleaner* thread)
               (tuatara.defaults::*recent-files-gone* :looking)
               (tuatara.defaults::*openings* (list (cons thread nil)))
               (tuatara.defaults::*path-listing* (list nil 0 "/" gathering)))
           (is eq :waiting (tuatara.defaults::auto-saves-startup-notice nil))
           (is eq :waiting (tuatara.defaults::recent-files-tick nil))
           (is eq :waiting (tuatara.defaults::openings-tick nil))
           (is eq :waiting (tuatara.defaults::path-completion-tick nil))
           ;; the recent files' answer is taken once given, though its thread has not yet ended
           (let ((tuatara.defaults::*recent-files-gone* '()))
             (is eq nil (tuatara.defaults::recent-files-tick nil))
             (false tuatara.defaults::*recent-files-cleaner*))
           (let ((tuatara.command:*tick-functions* (list (constantly :waiting)))
                 (tuatara.command:*background-work* nil))
             (is eq nil (tuatara.command:run-tick-functions nil) "no call wanted before a wake")
             (true tuatara.command:*background-work*)))
      (sb-thread:signal-semaphore release 2)
      (sb-thread:join-thread thread :default nil))))

(define-test (auto-save recovered-away-from-the-editor)
  ;; the copy is read on a thread of its own, never on the editor's
  (with-test-directory (dir)
    (let* ((file (namestring (put-file (merge-pathnames "kept.txt" dir) "old")))
           (copy (namestring (put-file (merge-pathnames "kept.txt.copy" dir) "new")))
           (b (tuatara.io:visit-file file))
           (threads '()))
      (sb-int:encapsulate 'tuatara.io:file-octets 'where
                          (lambda (function path &rest keys)
                            (push sb-thread:*current-thread* threads) (apply function path keys)))
      (unwind-protect
           (progn
             (tuatara.defaults::recover-in-background b copy (* 1024 1024))
             (loop repeat 500 until threads do (sleep 0.01))
             (true threads)
             (false (member sb-thread:*current-thread* threads)))
        (sb-int:unencapsulate 'tuatara.io:file-octets 'where)
        (tuatara.buffer:kill-buffer b)))))

(define-test (auto-save said-since-step-after-other-letters)
  ;; *Messages* is read from an octet position: a message in letters of more
  ;; than one octet said before the step moves nothing
  (let ((tuatara.command:*messages-kept* most-positive-fixnum))
    (tuatara.command:log-message "Fichier écrit — ā")
    (let ((*session-messages-start* (tuatara.buffer:buffer-size (tuatara.command::messages-buffer))))
      (tuatara.command:log-message "said after")
      (is string= (format nil "said after~%") (messages-since-step)))))

(define-test (auto-save copy-of-a-buffer-killed-meanwhile-deleted)
  ;; a copy whose writing ends after its buffer, with nothing to save, was killed is deleted, not left newer than
  ;; the file
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "notes.txt" dir)))
           (copies (namestring (merge-pathnames "copies/" dir)))
           (tuatara-user:*auto-save-directory* copies)
           (copy (tuatara.defaults::auto-save-path file copies))
           (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "notes.txt"))))
      (alexandria:write-string-into-file "the file" file)
      (tuatara.io:ensure-private-directory copies)
      (alexandria:write-string-into-file "older words" copy)
      (let ((job (tuatara.defaults::make-auto-save-job buffer 1 copy)))
        (setf (tuatara.runtime:job-status job) :done)
        (tuatara.buffer:kill-buffer buffer)
        (tuatara.runtime:job-take-in job))
      (false (probe-file copy)))))

(define-test (auto-save copy-of-a-buffer-saved-as-another-file-deleted)
  ;; a copy whose writing ends after its buffer was saved under another name is deleted, not left newer than the
  ;; file it was named after
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "notes.txt" dir)))
           (other (namestring (merge-pathnames "other.txt" dir)))
           (copies (namestring (merge-pathnames "copies/" dir)))
           (tuatara-user:*auto-save-directory* copies)
           (copy (tuatara.defaults::auto-save-path file copies))
           (buffer (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "other.txt"))))
      (unwind-protect
           (progn
             (alexandria:write-string-into-file "the file" file)
             (tuatara.io:ensure-private-directory copies)
             (alexandria:write-string-into-file "older words" copy)
             (setf (tuatara.buffer:buffer-file buffer) other)
             (let ((job (tuatara.defaults::make-auto-save-job buffer 1 copy)))
               (setf (tuatara.runtime:job-status job) :done
                     (tuatara.buffer:buffer-local buffer 'tuatara.defaults::auto-save-job) job)
               (tuatara.runtime:job-take-in job))
             (false (probe-file copy)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (auto-save why-not-said-once)
  ;; a copy that cannot be written is said in one sentence, its reason once
  (with-test-directory (dir)
    (with-visited (buffer (put-file (namestring (merge-pathnames "moa.txt" dir)) "text"))
      (tuatara.buffer:buffer-insert buffer 0 "x")
      (let ((job (tuatara.defaults::make-auto-save-job buffer 1 "/x/copy")) (said '()))
        (setf (tuatara.buffer:buffer-local buffer 'tuatara.defaults::auto-save-job) job
              (tuatara.runtime:job-status job) :failed
              (tuatara.runtime:job-error job) "no room left")
        (is string= "Could not finish auto-saving: no room left" (tuatara.runtime:job-ending-words job))
        (sb-int:encapsulate 'tuatara.command:message 'kept
                            (lambda (function control &rest arguments)
                              (declare (ignore function))
                              (push (apply #'format nil control arguments) said)))
        (unwind-protect (tuatara.runtime:job-take-in job)
          (sb-int:unencapsulate 'tuatara.command:message 'kept))
        (is equal '("moa.txt could not be auto-saved: no room left") said)))))

(define-test (auto-save recovered-past-a-lowered-limit)
  ;; a copy made while the size limit was higher is read back once it is lower, as far as the size asked about
  (with-test-directory (dir)
    (let ((copy (namestring (put-file (merge-pathnames "copy" dir) "the changes kept"))) (read '())
          (limit tuatara-user:*auto-save-size-limit*))
      (with-visited (buffer (put-file (namestring (merge-pathnames "ruru.txt" dir)) "old"))
        (sb-int:encapsulate 'tuatara.io:file-octets 'limit
                            (lambda (function path &rest keys)
                              (let ((octets (ignore-errors (apply function path keys))))
                                (when (string= path copy) (push (or octets :refused) read))
                                octets)))
        (unwind-protect
             ;; set for every thread: the copy is read on one of its own
             (progn (setf tuatara-user:*auto-save-size-limit* 4)
                    (tuatara.defaults::recover-in-background buffer copy 16)
                    (loop repeat 300 until read do (sleep 0.01))
                    (true (vectorp (first read)) "the copy was refused")
                    (setf read '())
                    (tuatara.defaults::recover-in-background buffer copy 8)
                    (loop repeat 300 until read do (sleep 0.01))
                    (is eq :refused (first read) "more was read than asked about"))
          (setf tuatara-user:*auto-save-size-limit* limit)
          (sb-int:unencapsulate 'tuatara.io:file-octets 'limit))))))

(define-test (auto-save opened-in-another-window)
  ;; the key that opens an entry in another window does so from the list of auto-saved copies
  (with-test-directory (dir)
    (let ((file (namestring (put-file (merge-pathnames "weka.txt" dir) "the file"))) (windows 0))
      (run-keys (list (lambda ()
                        (tuatara.defaults::visit-entry (make-instance 'tuatara.defaults::auto-saves-mode) nil
                                                       (list :file file) t)
                        (setf windows (length (tuatara.command:editor-windows tuatara.command:*editor*)))))
                :width 100 :height 30)
      (is = 2 windows)
      (forget-file-buffers))))
