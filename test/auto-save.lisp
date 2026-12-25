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

(defun copies-gone-p ()
  "Wait, ten seconds at most, until no auto-saved copy is being deleted; true then."
  (wait-until (lambda () (not (tuatara.defaults::copies-going-p))) 10))

(defun delete-copy-of (file)
  "Delete the auto-saved copy of the native FILE, and wait until that is over."
  (tuatara.defaults::delete-auto-save-copies (list (tuatara.defaults::auto-save-path file)))
  (copies-gone-p))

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
        (delete-copy-of "/w/unit")
        (is equal (sort (list "/w/unit.path" long) #'string<) (listed))
        (delete-copy-of long)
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
      (is string= (format nil "said after~%") (subseq (messages-since-step) 27)))))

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
        (setf (tuatara.runtime:job-status job) :done
              (tuatara.defaults::kept-copy-newest (tuatara.defaults::kept-copy copy)) job)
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
                     (tuatara.defaults::kept-copy-newest (tuatara.defaults::kept-copy copy)) job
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

(defmacro with-changed-buffer ((buffer directory) &body body)
  "Run BODY with BUFFER visiting a new file in DIRECTORY, one change in it not
saved, its auto-saved copies going to copies/ there."
  `(let ((tuatara-user:*auto-save* t)
         (tuatara-user:*auto-save-directory* (namestring (merge-pathnames "copies/" ,directory))))
     (with-visited (,buffer (put-file (namestring (merge-pathnames "toroa.txt" ,directory)) "text"))
       (tuatara.buffer:buffer-insert ,buffer 0 "changed ")
       (unwind-protect (progn ,@body)
         (tuatara.buffer:buffer-mark-saved ,buffer)))))

(defun auto-saved-text (buffer)
  "The text of BUFFER's auto-saved copy, or NIL when it has none."
  (let ((copy (tuatara.defaults::auto-save-path (tuatara.io:native (tuatara.buffer:buffer-file buffer)))))
    (and (probe-file copy) (file-text copy))))

(define-test (auto-save copy-deleted-made-again)
  ;; the copy of a buffer still holding its changes, deleted from the list or by another program: written again
  (with-test-directory (dir)
    (with-changed-buffer (b dir)
      (let ((copy (tuatara.defaults::auto-save-path (tuatara.io:native (tuatara.buffer:buffer-file b)))))
        (is = 1 (tuatara.defaults::auto-save-every-change))
        (is = 0 (tuatara.defaults::auto-save-every-change))
        (delete-copy-of (tuatara.io:native (tuatara.buffer:buffer-file b)))
        (false (probe-file copy))
        (let ((tuatara-user:*auto-save-idle* 0))
          (is eq t (tuatara.defaults::auto-save-tick nil) "not begun by the tick")
          (let ((job (tuatara.buffer:buffer-local b 'tuatara.defaults::auto-save-job)))
            (true (wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 10))
            (tuatara.runtime:take-in-jobs (lambda (taken) (eq taken job)))))
        (is string= "changed text" (auto-saved-text b))
        (delete-file copy)
        (is = 1 (tuatara.defaults::auto-save-every-change))
        (is string= "changed text" (auto-saved-text b))))))

(define-test (auto-save older-copy-under-way-not-the-last)
  ;; leaving while an older text is still being copied in the background: the copy left holds the newest text
  (with-test-directory (dir)
    (with-changed-buffer (b dir)
      (let ((go-on (sb-thread:make-semaphore)) (first t) (older nil))
        (sb-int:encapsulate 'tuatara.defaults::write-auto-save 'slow
                            (lambda (function &rest arguments)
                              (when (shiftf first nil) (sb-thread:wait-on-semaphore go-on :timeout 10) (sleep 1/5))
                              (apply function arguments)))
        (unwind-protect
             (progn (tuatara.defaults::start-auto-save b)
                    (setf older (tuatara.buffer:buffer-local b 'tuatara.defaults::auto-save-job))
                    (true (wait-until (lambda () (not first)) 10))
                    (tuatara.buffer:buffer-insert b 0 "newest ")
                    (sb-thread:signal-semaphore go-on)
                    (tuatara.defaults::auto-save-every-change)
                    (false (tuatara.runtime:job-running-p older))
                    (tuatara.runtime:take-in-jobs (lambda (job) (eq job older)))
                    (is string= "newest changed text" (auto-saved-text b)))
          (sb-int:unencapsulate 'tuatara.defaults::write-auto-save 'slow))))))

(define-test (auto-save copy-that-never-ends-not-waited-for)
  ;; the drive of the copies does not answer as the editor is left: it is waited for so long and no longer, and the
  ;; changes count as not kept
  (with-test-directory (dir)
    (with-changed-buffer (b dir)
      (let ((go-on (sb-thread:make-semaphore)) (start (get-internal-real-time)))
        (sb-int:encapsulate 'tuatara.defaults::write-auto-save 'held
                            (lambda (function &rest arguments)
                              (sb-thread:wait-on-semaphore go-on :timeout 20)
                              (apply function arguments)))
        (unwind-protect
             (progn
               (is equal '(0 ()) (multiple-value-list (tuatara.defaults::auto-save-every-change :seconds 1/5)))
               (true (< (tuatara.runtime:seconds-since start) 5))
               ;; the drive answers again: written
               (sb-thread:signal-semaphore go-on 2)
               (is equal (list 1 (list b)) (multiple-value-list (tuatara.defaults::auto-save-every-change))))
          (sb-int:unencapsulate 'tuatara.defaults::write-auto-save 'held))))))

(defmacro with-drive-not-answering ((directory go-on) &body body)
  "Run BODY with what is asked of the files in DIRECTORY not answered until GO-ON,
a semaphore bound here, is signalled, as on a drive that has gone."
  (let ((name (gensym "DIRECTORY")))
    `(let ((,go-on (sb-thread:make-semaphore)) (,name (string-right-trim "/" (tuatara.io:native ,directory))))
       (dolist (asking '(tuatara.io:path-stamp tuatara.io:path-kind tuatara.io:remove-file-if-there))
         (sb-int:encapsulate asking 'not-answering
                             (lambda (function path &rest more)
                               (when (tuatara.io:path-within-p (tuatara.io:native path) ,name)
                                 (sb-thread:wait-on-semaphore ,go-on :timeout 60))
                               (apply function path more))))
       (unwind-protect (progn ,@body)
         (dolist (asking '(tuatara.io:path-stamp tuatara.io:path-kind tuatara.io:remove-file-if-there))
           (sb-int:unencapsulate asking 'not-answering))
         (sb-thread:signal-semaphore ,go-on 10000)))))

(defmacro taking-less-than (seconds &body body)
  "Test that BODY takes less than SECONDS, and give its values."
  (let ((start (gensym)))
    `(let ((,start (get-internal-real-time)))
       (multiple-value-prog1 (progn ,@body)
         (true (< (tuatara.runtime:seconds-since ,start) ,seconds) "in ~a s" ,seconds)))))

(define-test (auto-save drive-of-the-copies-never-answers)
  ;; a copy that holds the changes, its drive gone since: leaving, saving, killing and visiting wait for it for a
  ;; moment alone, its changes count as not kept, and the copy is deleted once the drive answers
  (with-test-directory (dir)
    (with-changed-buffer (b dir)
      (let* ((file (tuatara.io:native (tuatara.buffer:buffer-file b))) (copy (tuatara.defaults::auto-save-path file)))
        (is equal (list 1 (list b)) (multiple-value-list (tuatara.defaults::auto-save-every-change)))
        (is equal (list 0 (list b)) (multiple-value-list (tuatara.defaults::auto-save-every-change)))
        (with-drive-not-answering (tuatara-user:*auto-save-directory* go-on)
          (is equal '(0 ()) (multiple-value-list
                             (taking-less-than 5 (tuatara.defaults::auto-save-every-change :seconds 1))))
          (let ((asked '()))
            (with-functions-replaced ((tuatara.defaults::yes-or-no-p*
                                       (lambda (question &rest more)
                                         (declare (ignore more))
                                         (push question asked)
                                         nil)))
              (let ((tuatara.defaults::*auto-save-wait* 1))
                (false (taking-less-than 5 (tuatara.defaults::save-before-going (list b) "exiting")))))
            (true (search "Lose" (first asked)) "~s" asked))
          (taking-less-than 3 (tuatara.defaults::auto-save-visited b))
          (taking-less-than 3 (tuatara.defaults::delete-auto-save b))
          (taking-less-than 3 (tuatara.defaults::auto-save-killed b))
          (sb-thread:signal-semaphore go-on 10000)
          (true (copies-gone-p)))
        ;; what was being written as it stopped answering may have come after
        (let ((job (tuatara.buffer:buffer-local b 'tuatara.defaults::auto-save-job)))
          (when job
            (true (wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 10))
            (tuatara.runtime:take-in-jobs (lambda (taken) (eq taken job)))))
        (delete-copy-of file)
        (false (probe-file copy))))))

(define-test (auto-save copy-written-anew-not-deleted)
  ;; a copy being deleted on a slow drive, the text changed and copied again meanwhile: the new copy stays
  (with-test-directory (dir)
    (with-changed-buffer (b dir)
      (is = 1 (tuatara.defaults::auto-save-every-change))
      (with-drive-not-answering (tuatara-user:*auto-save-directory* go-on)
        (taking-less-than 3 (tuatara.defaults::delete-auto-save b))
        (tuatara.buffer:buffer-insert b 0 "again ")
        (tuatara.defaults::start-auto-save b)
        (sb-thread:signal-semaphore go-on 10000)
        (let ((job (tuatara.buffer:buffer-local b 'tuatara.defaults::auto-save-job)))
          (true (wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 10))
          (tuatara.runtime:take-in-jobs (lambda (taken) (eq taken job))))
        (true (copies-gone-p)))
      (is string= "again changed text" (auto-saved-text b)))))

;; true when the changes of a new file in DIR are in their copy after typing, copying them and deleting the copy in
;; the order RANDOM, a function of a number, gives, several deletions on their way at once, and copying them at last
(defun changes-kept-after-random-steps-p (dir random)
  (let ((file (put-file (merge-pathnames (format nil "r~36r.txt" (random (expt 36 9))) dir) "old")))
    (with-visited (b file)
      (flet ((take-in () (tuatara.runtime:take-in-jobs (constantly t)))
             (job () (tuatara.buffer:buffer-local b 'tuatara.defaults::auto-save-job)))
        (flet ((copy-now ()
                 (true (wait-until (lambda () (take-in) (null (job))) 20))
                 (tuatara.defaults::start-auto-save b)))
          (dotimes (i 12)
            (case (funcall random 4)
              (0 (tuatara.buffer:buffer-insert b 0 "x"))
              (1 (when (and (tuatara.buffer:buffer-modified-p b) (null (job))) (tuatara.defaults::start-auto-save b)))
              (2 (tuatara.defaults::delete-auto-save b))
              (3 (sleep (funcall random 0.05)) (take-in))))
          (tuatara.buffer:buffer-insert b 0 "x")
          (copy-now)
          (true (wait-until (lambda () (take-in) (null (job))) 20))
          (true (copies-gone-p))
          (and (tuatara.defaults::text-copied-p b)
               (equal (tuatara.buffer:buffer-string b) (ignore-errors (auto-saved-text b)))))))))

(define-test (auto-save older-text-never-over-one-copied-apart)
  ;; a copy begun of an older text, held up before it is written, finds the newer one written apart and leaves it; one
  ;; of a buffer saved meanwhile is not written
  (with-test-directory (dir)
    (let ((gate (sb-thread:make-semaphore)) (mine sb-thread:*current-thread*))
      (with-changed-buffer (b dir)
        (flet ((copied () (auto-saved-text b)))
          (sb-int:encapsulate 'tuatara.io:ensure-private-directory 'held-up
                              (lambda (function &rest arguments)
                                (multiple-value-prog1 (apply function arguments)
                                  (unless (eq sb-thread:*current-thread* mine)
                                    (sb-thread:wait-on-semaphore gate :timeout 20)))))
          (unwind-protect
               (progn
                 (tuatara.defaults::start-auto-save b)
                 (tuatara.buffer:buffer-insert b 0 "newest ")
                 (let ((mark (tuatara.defaults::copy-changes-apart b)))
                   (true mark)
                   (is eql 0 (search "newest " (copied)))
                   (sb-thread:signal-semaphore gate 100)
                   (sleep 1)
                   (tuatara.runtime:take-in-jobs (constantly t))
                   (is eql 0 (search "newest " (copied)) "the older text not written over it")))
            (sb-thread:signal-semaphore gate 100)
            (sb-int:unencapsulate 'tuatara.io:ensure-private-directory 'held-up)))
        (tuatara.buffer:buffer-mark-saved b)
        (false (tuatara.defaults::copy-changes-apart b))))))

(define-test (auto-save copies-kept-when-files-saved-together-are-not)
  ;; what went from one buffer to another, the save of both failing as the other's directory may not be written in,
  ;; while a deletion of each copy and a newer copy wait: neither file changes, both stay unsaved, their copies whole;
  ;; once it may be written in, both are saved and the copies gone
  (with-test-directory (dir)
    (let ((away (namestring (ensure-directories-exist (merge-pathnames "away/" dir)))))
      (with-changed-buffer (source dir)
        (with-visited (target (put-file (concatenate 'string away "target.txt") "there"))
          (tuatara.buffer:buffer-insert target 0 "moved ")
          (flet ((saved ()
                   (tuatara.io:start-saves (list target source))
                   (true (wait-until (lambda ()
                                       (tuatara.runtime:take-in-jobs (constantly t))
                                       (notany #'tuatara.io:saving-p (list target source)))
                                     20))))
            (is = 2 (tuatara.defaults::auto-save-every-change))
            (sb-int:encapsulate 'tuatara.io:writing-refusal 'slowed
                                (lambda (function &rest arguments) (sleep 1/50) (apply function arguments)))
            (unwind-protect
                 (progn
                   (sb-posix:chmod away #o500)
                   (dolist (buffer (list source target))
                     (tuatara.defaults::delete-auto-save buffer)
                     (tuatara.buffer:buffer-insert buffer 0 "newest ")
                     (tuatara.defaults::start-auto-save buffer))
                   (saved)
                   (true (wait-until (lambda ()
                                       (tuatara.runtime:take-in-jobs (constantly t))
                                       (notany (lambda (b)
                                                 (tuatara.buffer:buffer-local b 'tuatara.defaults::auto-save-job))
                                               (list source target)))
                                     20))
                   (sleep 1/2)
                   (dolist (buffer (list source target))
                     (true (tuatara.buffer:buffer-modified-p buffer))
                     (true (tuatara.defaults::text-copied-p buffer))
                     (is string= (tuatara.buffer:buffer-string buffer) (auto-saved-text buffer)))
                   (is equal '("text" "there")
                       (mapcar (lambda (b) (file-text (tuatara.buffer:buffer-file b))) (list source target)))
                   (sb-posix:chmod away #o700)
                   (saved)
                   (dolist (buffer (list source target))
                     (false (tuatara.buffer:buffer-modified-p buffer))
                     (is string= (tuatara.buffer:buffer-string buffer) (file-text (tuatara.buffer:buffer-file buffer)))
                     (tuatara.defaults::delete-auto-save buffer))
                   (true (copies-gone-p))
                   (is equal '(nil nil) (mapcar #'auto-saved-text (list source target))))
              (sb-posix:chmod away #o700)
              (sb-int:unencapsulate 'tuatara.io:writing-refusal 'slowed))))))))

(define-test (auto-save changes-kept-however-many-deletions-wait)
  ;; two deletions of one copy on their way and a new copy written, first in that order, then in random ones with every
  ;; look, writing and deleting slowed: what was copied last is there, and what is not there counts as not copied
  (with-test-directory (dir)
    (let* ((state (sb-ext:seed-random-state 24)) (lock (sb-thread:make-mutex))
           (tuatara-user:*auto-save* t) (looks (sb-thread:make-semaphore))
           (tuatara-user:*auto-save-directory* (namestring (merge-pathnames "copies/" dir))))
      (flet ((any (n) (sb-thread:with-mutex (lock) (random n state)))
             (slowed (names seconds body)
               (dolist (name names)
                 (sb-int:encapsulate name 'slowed (lambda (function &rest arguments)
                                                    (funcall seconds)
                                                    (apply function arguments))))
               (unwind-protect (funcall body)
                 (dolist (name names) (sb-int:unencapsulate name 'slowed)))))
        (with-changed-buffer (b dir)
          (is = 1 (tuatara.defaults::auto-save-every-change))
          (slowed '(tuatara.io:writing-refusal)
                  (lambda ()
                    ;; the deletions' own look alone, not the writer's
                    (when (equal (sb-thread:thread-name sb-thread:*current-thread*) "tuatara auto-saved copies")
                      (sb-thread:wait-on-semaphore looks :timeout 20)))
                  (lambda ()
                    (tuatara.defaults::delete-auto-save b)
                    (tuatara.defaults::delete-auto-save b)
                    (tuatara.buffer:buffer-insert b 0 "newer ")
                    (tuatara.defaults::start-auto-save b)
                    (sleep 1/5)
                    (sb-thread:signal-semaphore looks 1000)
                    (true (wait-until (lambda ()
                                        (tuatara.runtime:take-in-jobs (constantly t))
                                        (null (tuatara.buffer:buffer-local b 'tuatara.defaults::auto-save-job)))
                                      20))
                    (true (copies-gone-p))))
          (true (tuatara.defaults::text-copied-p b))
          (is string= "newer changed text" (auto-saved-text b)))
        (slowed '(tuatara.io:writing-refusal tuatara.defaults::write-auto-save tuatara.defaults::delete-auto-save-files)
                (lambda () (sleep (any 0.02)))
                (lambda ()
                  (is = 40 (loop repeat 40 count (changes-kept-after-random-steps-p dir #'any)))))))))

(define-test (auto-save directory-made-before-the-first-copy)
  ;; the directory of the copies is made as the editor starts and as a setting names it; a copy written while it is
  ;; not there, a look for links to evidence never over, is written at once or given up in the time leaving gives it
  (with-test-directory (dir)
    (with-changed-buffer (b dir)
      (let ((tuatara-user:*auto-save-directory* (namestring (merge-pathnames "a/b/copies/" dir)))
            (tuatara-user:*auto-save-idle* 1000) (tuatara-user:*auto-save-interval* 1000))
        (tuatara.defaults::auto-save-tick nil)
        (true (wait-until (lambda () (uiop:directory-exists-p tuatara-user:*auto-save-directory*)) 10)))
      (let ((tuatara.defaults::*auto-save-wait* 1))
        (sb-int:encapsulate 'tuatara.io:check-writing 'looking
                            (lambda (function path operation &rest more &key (wait t) &allow-other-keys)
                              ;; what waits for a look waits as long as it may
                              (when (eq t (tuatara.io::writing-wait (tuatara.io:native path) wait))
                                (sleep tuatara.defaults::*evidence-writing-wait*)
                                (error 'tuatara.io:writing-refused :operation operation :path (tuatara.io:native path)
                                                                   :reason "still looking"))
                              (apply function path operation more)))
        (unwind-protect
             (progn
               (is equal (list 1 (list b)) (multiple-value-list
                                            (taking-less-than 5 (tuatara.defaults::auto-save-every-change :seconds 3))))
               (let ((tuatara-user:*auto-save-directory* (namestring (merge-pathnames "c/d/copies/" dir))))
                 (tuatara.buffer:buffer-insert b 0 "again ")
                 (taking-less-than 5 (tuatara.defaults::auto-save-every-change :seconds 3))
                 (false (tuatara.buffer:buffer-local b 'tuatara.defaults::auto-save-job))))
          (sb-int:unencapsulate 'tuatara.io:check-writing 'looking))))))

(define-test (auto-save newer-copy-said-later-on-a-slow-drive)
  ;; a file with a newer copy on a drive slow to answer: the file is there at once, and the copy said once known
  (with-test-directory (dir)
    (let* ((tuatara-user:*auto-save-directory* (namestring (merge-pathnames "copies/" dir)))
           (file (tuatara.io:native (put-file (merge-pathnames "toroa.txt" dir) "text"))) (later '()) (said '()))
      (sb-posix:utimes file 1000000000 1000000000)
      (tuatara.io:ensure-private-directory tuatara-user:*auto-save-directory*)
      (tuatara.defaults::write-auto-save (tuatara.text:string->rope "newer") file
                                         (tuatara.defaults::auto-save-path file))
      (with-visited (b file)
        (with-functions-replaced ((tuatara.command:defer-action
                                   (lambda (function &rest more) (declare (ignore more)) (push function later)))
                                  (tuatara.command:message
                                   (lambda (control &rest arguments)
                                     (push (apply #'format nil control arguments) said))))
          (with-drive-not-answering (tuatara-user:*auto-save-directory* go-on)
            (taking-less-than 3 (tuatara.defaults::auto-save-visited b))
            (is equal '() said)
            (sb-thread:signal-semaphore go-on 10000)
            (true (wait-until (lambda () later) 10))
            (mapc #'funcall later))
          (is = 1 (length said))
          (true (search "has changes auto-saved" (first said)) "~s" said))))))

(define-test (auto-save directory-chosen-on-a-drive-that-never-answers)
  ;; the state directory is on a drive that stopped answering: the editor's thread keeps its files in memory
  ;; meanwhile, waiting once, and uses it again as it answers
  (with-test-directory (dir)
    (let ((tuatara-user:*state-directory* (namestring (ensure-directories-exist (merge-pathnames "state/" dir))))
          (tuatara.io::*directory-answer-seconds* 1/2) (runtime (namestring (ensure-directories-exist
                                                                             (merge-pathnames "runtime/" dir)))))
      (with-functions-replaced ((tuatara.io::own-directory
                                 (lambda (variable)
                                   (and (string= variable "XDG_RUNTIME_DIR") (uiop:ensure-directory-pathname runtime))))
                                (tuatara.runtime:host-waits-briefly-p (constantly t)))
        (with-drive-not-answering (tuatara-user:*state-directory* go-on)
          (let ((memory (taking-less-than 5 (tuatara.io:native (tuatara.io:state-directory)))))
            (true (tuatara.io:path-within-p memory (string-right-trim "/" runtime)) "~a" memory)
            (taking-less-than 1/4 (tuatara.io:state-directory)))
          ;; the copies made there meanwhile keep nothing, and the person is told once, as when the drive is back
          (with-visited (b (put-file (merge-pathnames "toroa.txt" dir) "text"))
            (tuatara.buffer:buffer-insert b 0 "changed ")
            (let ((tuatara-user:*auto-save* t) (tuatara-user:*auto-save-directory* nil) (said '()) (asked '())
                  (tuatara.defaults::*directories-told* '()))
              (is equal '(0 ()) (multiple-value-list (tuatara.defaults::auto-save-every-change)))
              (true (search "changed" (auto-saved-text b)) "copied all the same")
              (is equal (list b) (tuatara.defaults::unsaved-not-kept '()))
              (with-functions-replaced ((tuatara.command:message
                                         (lambda (control &rest arguments)
                                           (push (apply #'format nil control arguments) said)))
                                        (tuatara.defaults::yes-or-no-p*
                                         (lambda (question &key details &allow-other-keys)
                                           (push (format nil "~a ~a" question details) asked)
                                           nil)))
                (tuatara.defaults::tell-directories-in-memory nil)
                (tuatara.defaults::tell-directories-in-memory nil)
                (is = 1 (length said))
                (true (search "*auto-save-directory*" (first said)) "the standard directory offered: ~s" said)
                (false (tuatara.defaults::save-before-going (list b) "exiting"))
                (true (search "in memory alone" (first asked)) "~s" asked)
                (sb-thread:signal-semaphore go-on 10000)
                (true (wait-until (lambda () (tuatara.defaults::tell-directories-in-memory nil) (rest said)) 20))
                (true (search "is there again" (first said)) "~s" said)
                (is equal (list 1 (list b)) (multiple-value-list (tuatara.defaults::auto-save-every-change)))
                (tuatara.defaults::delete-auto-save b)
                (true (copies-gone-p))
                (is equal '() (tuatara.defaults::auto-save-copies) "the one in memory deleted too")))
            (tuatara.buffer:buffer-mark-saved b))
          (is string= tuatara-user:*state-directory*
              (progn (wait-until (lambda ()
                                   (string= tuatara-user:*state-directory*
                                            (tuatara.io:native (tuatara.io:state-directory))))
                                 10)
                     (tuatara.io:native (tuatara.io:state-directory)))))))))

(define-test (auto-save leaving-asked-again-when-no-copy-is-made)
  ;; the answer n as the editor is left, the copies not to be written: asked whether the changes are to be lost
  (with-test-directory (dir)
    (with-changed-buffer (b dir)
      (put-file (merge-pathnames "blocker" dir) "a file, no directory")
      (dolist (lose '(t nil))
        (let ((tuatara-user:*auto-save-directory* (namestring (merge-pathnames "blocker/copies/" dir))) (asked '()))
          (with-functions-replaced ((tuatara.defaults::yes-or-no-p*
                                     (lambda (question &rest more)
                                       (declare (ignore more))
                                       (push question asked)
                                       (and (search "Lose" question) lose))))
            (is eq lose (and (tuatara.defaults::save-before-going (list b) "exiting") t)))
          (is = 2 (length asked) "~s" asked)
          (true (search "toroa.txt" (first asked)))))
      ;; written, nothing more is asked
      (with-functions-replaced ((tuatara.defaults::yes-or-no-p* (constantly nil)))
        (true (tuatara.defaults::save-before-going (list b) "exiting"))))))

(define-test (auto-save leaving-says-what-each-answer-does)
  ;; beside the question whether to save, y and n are said to do what they do for each buffer: a file opened safely is
  ;; never saved and no copy keeps its changes, nor does one of a buffer with no file; the others are saved, or copied
  (with-test-directory (dir)
    (with-changed-buffer (b dir)
      (let ((safe (tuatara.buffer:make-buffer "karoro.txt" :text "gull"))
            (new (tuatara.buffer:make-buffer "new.txt" :text "tui")))
        (unwind-protect
             (flet ((words (&rest buffers)
                      (joined-words (format nil "~{~a~}" (mapcar (lambda (piece) (if (consp piece) (car piece) piece))
                                                                 (tuatara.defaults::leaving-answers buffers))))))
               (setf (tuatara.buffer:buffer-file safe) (tuatara.io:native (merge-pathnames "karoro.txt" dir))
                     (tuatara.io:safe-visit-p safe) t)
               (is string= "y saves them n leaves them; M-x recover-file takes the changes back C-g stays" (words b))
               (is string= (concatenate 'string "y saves nothing, and stays karoro.txt: opened safely, never saved "
                                        "C-x C-w there first saves one as another file "
                                        "n loses the changes: no copy keeps them "
                                        "C-g stays")
                   (words safe))
               (let ((all (words b safe new)))
                 (dolist (part '("y saves the others, and stays karoro.txt: opened safely, never saved"
                                 "never saved new.txt: no file yet"
                                 "n loses the changes of karoro.txt and new.txt, which no copy keeps;"
                                 "M-x recover-file takes back those of the others"))
                   (true (search part all) "no ~s in ~a" part all)))
               ;; and the question shows them
               (tuatara.buffer:buffer-insert safe 0 "a ")
               (let ((shown nil))
                 (with-functions-replaced ((tuatara.defaults::yes-or-no-p*
                                            (lambda (&rest asked)
                                              (setf shown (format nil "~s" asked))
                                              t)))
                   (ignore-errors (tuatara.defaults::save-before-going (list safe) "exiting")))
                 (true (search "opened safely" shown) "~a" shown)
                 (false (search "recover-file" shown) "~a" shown)))
          (tuatara.buffer:kill-buffer safe)
          (tuatara.buffer:kill-buffer new))))))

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

(define-test (auto-save changes-copied-when-memory-runs-short)
  ;; each time a collection first leaves more than half the heap in use, the changes that may be copied are, and one
  ;; message says how much is in use and what to do; then nothing until there is room again. A text kept from the
  ;; disk is not copied, a copy written of what was saved meanwhile is deleted, and with room again nothing is said
  (with-test-directory (dir)
    (let* ((short t) (root (tuatara.io:native dir)) (copies (concatenate 'string root "copies/"))
           (tuatara-user:*untrusted-directories* '()) (tuatara-user:*auto-save* t)
           (tuatara-user:*auto-save-directory* copies)
           (buffers (loop for name in '("changed" "secret" "saved" "same")
                          collect (tuatara.io:visit-file (put-file (concatenate 'string root name) "first"))))
           (tuatara.buffer:*buffers* buffers))
      (flet ((copied () (sort (mapcar #'first (ignore-errors (tuatara.io:directory-entries copies))) #'string<))
             (copy-of (name) (tuatara.io:path-file-name (concatenate 'string root name)))
             (tick () (with-messages-said (said) (tuatara.defaults::memory-short-tick nil) (said))))
        (setf tuatara.defaults::**memory-alarm** nil)
        (sb-int:encapsulate 'tuatara.runtime:heap-short-p 'test (lambda (f &rest used) (declare (ignore f used)) short))
        (sb-int:encapsulate 'tuatara.io:call-on-watcher 'test (lambda (f work) (declare (ignore f)) (funcall work) t))
        (unwind-protect
             (destructuring-bind (changed secret saved same) buffers
               (declare (ignore same))
               (dolist (buffer (list changed secret saved))
                 (tuatara.buffer:buffer-insert buffer 0 "new "))
               (setf (tuatara.io:buffer-plaintext-p secret) t)
               (tuatara.defaults::watch-memory)
               (is equal (sort (mapcar #'copy-of '("changed" "saved")) #'string<) (copied))
               (tuatara.buffer:buffer-mark-saved saved)
               (let ((said (tick)))
                 (is = 1 (count #\Newline said))
                 (true (search "Memory is running short (" said) "~a" said)
                 (true (search "save your files now (C-x s)" said) "~a" said)
                 (true (search "C-x j" said) "~a" said))
               (is equal (list (copy-of "changed")) (copied))
               (is eql (tuatara.buffer:buffer-content-number changed)
                   (tuatara.buffer:buffer-local changed 'tuatara.defaults::auto-save-written))
               ;; the copy deleted, or another asked for, before what was written is noted: not taken for copied
               (let ((copy (tuatara.defaults::auto-save-path (concatenate 'string root "changed")))
                     (text (tuatara.buffer:buffer-content-number changed)))
                 (setf (tuatara.buffer:buffer-local changed 'tuatara.defaults::auto-save-written) nil)
                 (tuatara.defaults::note-copied-at-once changed text (concatenate 'string root "changed") copy
                                                        (list :apart))
                 (is eq nil (tuatara.buffer:buffer-local changed 'tuatara.defaults::auto-save-written))
                 (setf (tuatara.buffer:buffer-local changed 'tuatara.defaults::auto-save-written) text))
               ;; still short: neither copied nor told again
               (tuatara.buffer:buffer-insert saved 0 "newer ")
               (tuatara.defaults::watch-memory)
               (is string= "" (tick))
               (is equal (list (copy-of "changed")) (copied))
               ;; room again, then short once more
               (setf short nil)
               (tuatara.defaults::watch-memory)
               (setf short t)
               (tuatara.defaults::watch-memory)
               (is = 2 (length (copied)))
               ;; what took the memory was let go before anything could be said
               (setf short nil)
               (is string= "" (tick)))
          (sb-int:unencapsulate 'tuatara.runtime:heap-short-p 'test)
          (sb-int:unencapsulate 'tuatara.io:call-on-watcher 'test)
          (setf tuatara.defaults::**memory-alarm** nil)
          (mapc #'tuatara.buffer:kill-buffer buffers))))))

(define-test (auto-save changes-copied-before-memory-is-short)
  ;; the changes are copied while three collections more are sure to find room, though all made until then is kept:
  ;; memory taken fast fills one in some 0.1 s, about as long as writing a copy takes; you are
  ;; told only once half the heap is in use, and the copies are made anew when there was room between
  (let* ((half (floor (sb-ext:dynamic-space-size) 2)) (made (sb-ext:bytes-consed-between-gcs))
         (in-use 0) (copied 0))
    (flet ((after-collection (used)
             (setf in-use used)
             (tuatara.defaults::watch-memory used)
             (with-messages-said (said) (tuatara.defaults::memory-short-tick nil) (said))))
      (setf tuatara.defaults::**memory-alarm** nil)
      (sb-int:encapsulate 'tuatara.runtime:heap-short-p 'test (lambda (f &optional (used in-use)) (funcall f used)))
      (sb-int:encapsulate 'tuatara.io:call-on-watcher 'test (lambda (f work) (declare (ignore f)) (funcall work) t))
      (sb-int:encapsulate 'tuatara.defaults::copy-changes-at-once 'test
                          (lambda (f alarm)
                            (declare (ignore f))
                            (incf copied)
                            (setf (tuatara.defaults::memory-alarm-copied alarm) t)))
      (unwind-protect
           (progn
             (is string= "" (after-collection (- half (* 4 made))))
             (is = 0 copied)
             (is string= "" (after-collection (- half (* 3 made))))
             (is = 1 copied)
             ;; and once more then, for what was typed since
             (true (search "Memory is running short" (after-collection (+ half 1))))
             (is = 2 copied)
             (is string= "" (after-collection (+ half 2)))
             (is = 2 copied)
             (is string= "" (after-collection 0))
             (is string= "" (after-collection (- half (* 3 made))))
             (is = 3 copied))
        (sb-int:unencapsulate 'tuatara.runtime:heap-short-p 'test)
        (sb-int:unencapsulate 'tuatara.io:call-on-watcher 'test)
        (sb-int:unencapsulate 'tuatara.defaults::copy-changes-at-once 'test)
        (setf tuatara.defaults::**memory-alarm** nil)))))
