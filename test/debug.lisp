;;;; test/debug.lisp --- Debug mode: reports in *Debug*.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test debug-reports
  :description "Debug mode: off, a report costs a look at a variable and evaluates nothing. M-x
debug-mode switches it on, the mode line says Debug, and reports go to *Debug*, each line with
its time, thread and topic: an error in a command with the calls under way, a collection of
garbage. *Debug* keeps *debug-log-limit* lines. C-h E shows it. *debug-mode* in the init file
starts the editor with it on.")

(defparameter *test-debug-log*
  (setf tuatara.runtime:*debug-log-path*
        (namestring (merge-pathnames (format nil
                                             "tuatara-debug-test-~36r.log"
                                             (random (expt 36 8) (make-random-state t)))
                                     (uiop:temporary-directory))))
  "Where the tests' debug log goes: never the debug log of the editor in use.")

(defun drain-debug-reports ()
  "Switch debug mode off, for the editors started after too, and forget the
reports not yet shown."
  (setf tuatara-user:*debug-mode* nil)
  (tuatara.runtime:set-debug nil)
  (dolist (type '("log" "log.1" "log.2" "log.3"))
    (ignore-errors (delete-file (make-pathname :type type :defaults *test-debug-log*))))
  (loop while (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)))

(defun debug-texts ()
  "The texts of the debug reports not yet shown, taken from where they wait,
but for those of garbage collected, which may come at any time while debug
mode is on."
  (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
        while report
        unless (eq (third report) :gc)
          collect (princ-to-string (fourth report))))

(define-test (debug-reports off-costs-nothing)
  (drain-debug-reports)
  (let ((evaluated nil))
    (tuatara.runtime:debug-report :test "~a" (setf evaluated t))
    (false evaluated)
    (true (sb-concurrency:queue-empty-p tuatara.runtime:*debug-reports*))))

(define-test (debug-reports wake-names-no-buffer)
  ;; a report has the editor look again, and no frame painted but for what *Debug* then shows
  (let* ((named '())
         (tuatara.runtime:*host* (make-answering-host 'tuatara.runtime:host-wake
                                                      (lambda (buffers ranges)
                                                        (declare (ignore ranges))
                                                        (push buffers named)))))
    (drain-debug-reports)
    (unwind-protect (tuatara.runtime:queue-debug-report :test "a kiwi")
      (drain-debug-reports))
    (is equal '(()) named)))

(define-test (debug-reports kept-to-a-bound-while-unshown)
  ;; with nothing showing them, the reports kept for *Debug* stop growing; the newest are kept, and a note says
  ;; how many went
  (let ((tuatara.runtime:*debug-reports* (sb-concurrency:make-queue))
        (tuatara.runtime::*debug-log-stream* nil)
        (most tuatara.runtime::+debug-reports-most+))
    (dotimes (i (* 3 most))
      (tuatara.runtime:queue-debug-report :test (princ-to-string i)))
    (let ((held (sb-concurrency:list-queue-contents tuatara.runtime:*debug-reports*)))
      (true (<= (length held) (1+ most)) "~:d held" (length held))
      (is string= (princ-to-string (1- (* 3 most))) (fourth (car (last held))))
      (true (find-if (lambda (report) (search "earlier reports left out" (fourth report))) held)))
    ;; once shown, counting begins again
    (loop while (sb-concurrency:dequeue tuatara.runtime:*debug-reports*))
    (dotimes (i 10) (tuatara.runtime:queue-debug-report :test (princ-to-string i)))
    (is = 10 (sb-concurrency:queue-count tuatara.runtime:*debug-reports*))))

(define-test (debug-reports stops-go-past-ignored-errors)
  ;; a job's stop is no error that work giving up quietly swallows; a step of a cleanup goes past it
  (fail (tuatara.runtime:ignoring-errors-reported ("a step") (error 'tuatara.runtime:job-stopped))
        'tuatara.runtime:job-stopped)
  (is eq nil (tuatara.runtime:ignoring-errors-reported ("a step") (error "it failed")))
  (is eq nil (tuatara.runtime:ignoring-errors-and-stops ("a step") (error 'tuatara.runtime:job-stopped))))

(define-test (debug-reports tick-without-reports-makes-no-buffer)
  (drain-debug-reports)
  (let ((b (tuatara.buffer:find-buffer "*Debug*"))) (when b (tuatara.buffer:kill-buffer b)))
  (tuatara.defaults::show-debug-reports nil)
  (false (tuatara.buffer:find-buffer "*Debug*")))

(define-test (debug-reports nested-data-refused-past-its-depth)
  ;; a reader going into nested data counts its levels, and is refused past the limit
  (labels ((reader (levels) (tuatara.runtime:with-depth-limit (5 "The list")
                              (if (zerop levels) :done (reader (1- levels))))))
    (is eq :done (reader 4))
    (let ((refusal (handler-case (reader 5) (tuatara.runtime:refusal (r) r))))
      (true (typep refusal 'tuatara.runtime:refusal))
      (is string= "The list is nested more than 5 deep" (princ-to-string refusal)))))

(define-test (debug-reports switched-on)
  (drain-debug-reports)
  (unwind-protect
       (progn
         (let ((b (tuatara.buffer:find-buffer "*Debug*"))) (when b (tuatara.buffer:kill-buffer b)))
         (multiple-value-bind (f editor) (run-keys "M-x d e b u g - m o d e RET" :text "" :width 100 :height 12)
           (declare (ignore editor))
           (true tuatara.runtime:*debug-on*)
           ;; the mode line says so
           (true (tuatara.frontend.fake:fake-frame-showing f "Debug"))
           (let ((text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Debug*"))))
             (true (search "debug mode on" text))
             ;; the line's time, thread and topic before the text
             (true (cl-ppcre:scan "(?m)^\\S+ +[0-9]+\\.[0-9]{3}  \\S.* debug +debug mode on: Tuatara " text)
                   "~a" text)))
         ;; again: off, said too
         (drain-debug-reports)
         (multiple-value-bind (f editor)
             (run-keys "M-x d e b u g - m o d e RET M-x d e b u g - m o d e RET" :text "" :width 100)
           (declare (ignore f editor))
           (false tuatara.runtime:*debug-on*)
           (true (search "debug mode off" (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Debug*"))))))
    (drain-debug-reports)))

(define-test (debug-reports errors-and-collections)
  ;; an error in a command, with the calls under way
  (drain-debug-reports)
  (setf (gethash 'debug-test-failing tuatara.command::*commands*) (lambda () (error "boom from a test")))
  (unwind-protect
       (multiple-value-bind (f editor)
           (run-keys "M-x d e b u g - m o d e RET M-x d e b u g - t e s t - f a i l i n g RET" :text "" :width 100)
         (declare (ignore f editor))
         (let ((text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Debug*"))))
           (true (search "debug-test-failing: boom from a test" text) "~a" text)
           (true (search "    (" text) "the calls under way: ~a" text)))
    (remhash 'debug-test-failing tuatara.command::*commands*)
    (drain-debug-reports))
  ;; a collection of garbage
  (drain-debug-reports)
  (unwind-protect
       (progn
         (tuatara.runtime:set-debug t)
         (sb-ext:gc :full t)
         ;; reported from the finalizer thread, which runs the hooks after a collection: waited for
         (let ((report (loop repeat 500
                             thereis (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                                           while report when (eq (third report) :gc) return report)
                             do (sleep 0.01))))
           (true report)
           ;; how long, the heap in use, and what each generation holds
           (true (cl-ppcre:scan "garbage collected in [0-9.]+ ms; [0-9.]+ MB of the heap in use; generations 0-5 hold( [0-9.]+){6} MB"
                                (princ-to-string (fourth report)))
                 "~s" report)))
    (drain-debug-reports)))

(define-test (debug-reports lines-kept)
  (let ((b (tuatara.buffer:find-buffer "*Debug*"))) (when b (tuatara.buffer:kill-buffer b)))
  (multiple-value-bind (f editor) (run-keys "" :text "" :width 80)
    (declare (ignore f))
    (unwind-protect
         (let ((tuatara-user:*debug-log-limit* 5))
           (tuatara.runtime:set-debug t)
           (dotimes (i 12) (tuatara.runtime:debug-report :test "report ~d" i))
           (tuatara.defaults::show-debug-reports editor)
           (let ((text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Debug*"))))
             (is = 5 (count #\Newline text))
             (true (search "report 11" text))
             (false (search "report 6" text))))
      (drain-debug-reports))))

(define-test (debug-reports shown-and-started)
  ;; C-h E shows *Debug*
  (multiple-value-bind (f editor) (run-keys "C-h E" :text "" :width 80 :height 20)
    (declare (ignore f))
    (is string= "*Debug*"
        (tuatara.buffer:buffer-name (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
  ;; *debug-mode* in the init file starts the editor with it on
  (unwind-protect
       (let ((tuatara-user:*debug-mode* t))
         (multiple-value-bind (f editor) (run-keys "" :text "" :width 80)
           (declare (ignore f editor))
           (true tuatara.runtime:*debug-on*)))
    (drain-debug-reports)))

(define-test (debug-reports rules-named)
  ;; a report of rules compiled says which language's and what they are for
  (drain-debug-reports)
  (unwind-protect
       (let ((grammar (tuatara.syntax:find-grammar "rust")))
         (tuatara.runtime:set-debug t)
         (tuatara.syntax:compile-query grammar "(identifier) @variable" "colouring")
         (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                            while report collect (fourth report))))
           (true (find-if (lambda (text) (search "rust colouring rules, 22 characters, compiled in" text)) texts)
                 "~a" texts)))
    (drain-debug-reports)))

(define-test (debug-reports log-and-commands)
  ;; the commands run and their keys, typing aside; the same lines in the debug
  ;; log at once, the log of the session before kept aside
  (drain-debug-reports)
  (with-test-directory (dir)
    (let ((log (merge-pathnames "debug.log" dir)))
      (put-file log (format nil "a session before~%"))
      (unwind-protect
           (let ((tuatara.runtime:*debug-log-path* (namestring log))
                 (tuatara.runtime::*debug-log-begun* nil))
             (multiple-value-bind (f editor)
                 (run-keys "M-x d e b u g - m o d e RET i x C-g C-e M-x b e g i n n i n g - o f - l i n e RET"
                           :text "abc" :width 100)
               (declare (ignore f editor))
               (let ((text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Debug*"))))
                 (true (search "command    end-of-line (C-e)" text) "~a" text)
                 (true (search "beginning-of-line (M-x)" text) "~a" text)
                 (false (search "self-insert" text)))
               ;; the same lines in the log, the one before kept aside
               (tuatara.runtime:set-debug nil)
               (let ((written (file-text log)))
                 (true (search "debug mode on: Tuatara" written) "~a" written)
                 (true (search "end-of-line (C-e)" written)))
               (is string= (format nil "a session before~%") (file-text (merge-pathnames "debug.log.1" dir)))))
        (drain-debug-reports)))))

(define-test (debug-reports errors-in-the-background)
  ;; an error in a job of the background, with the calls under way; and in Lisp evaluated
  (drain-debug-reports)
  (unwind-protect
       (progn
         (tuatara.runtime:set-debug t)
         (ignore-errors (tuatara.runtime:reporting-errors ("sorting ~a" "a test") (error "a sort gone wrong")))
         (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                            while report collect (fourth report))))
           (true (find-if (lambda (text)
                            (and (search "sorting a test failed: a sort gone wrong" text) (search "    (" text)))
                          texts)
                 "~a" texts)))
    (drain-debug-reports))
  (unwind-protect
       (multiple-value-bind (f editor)
           (run-keys "M-x d e b u g - m o d e RET M-: ( e r r o r SPC \" o o p s \" ) RET" :text "" :width 100)
         (declare (ignore f editor))
         (let ((text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Debug*"))))
           (true (search "evaluating Lisp: oops" text) "~a" text)))
    (drain-debug-reports)))


(define-test (debug-reports thread-ended-with-its-calls)
  ;; an error that ends a thread of work reaches the log with the calls under way; work left
  ;; running is said with the seconds it was given
  (drain-debug-reports)
  (unwind-protect
       (progn
         (tuatara.runtime:set-debug t)
         (sb-thread:join-thread (tuatara.runtime:make-guarded-thread (lambda () (error "a thread gone wrong"))
                                                                     :name "test thread")
                                :default nil)
         (tuatara.runtime:left-running sb-thread:*current-thread* "Test work" 7)
         (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                            while report collect (fourth report))))
           (true (find-if (lambda (text) (and (search "a thread gone wrong" text) (search "    (" text))) texts)
                 "~a" texts)
           (true (find-if (lambda (text) (search "Test work did not stop within 7 s" text)) texts) "~a" texts)))
    (drain-debug-reports)))

(define-test (debug-reports logs-rotated-one-session-at-a-time)
  ;; a session putting a log aside holds its directory from the look to the new log's lock, so
  ;; one beginning at the same moment waits and then finds the new log in use
  (with-test-directory (dir)
    (let* ((log (tuatara.io:native (merge-pathnames "shared.log" dir)))
           (before (concatenate 'string log ".1"))
           (directory (sb-posix:open (tuatara.io:native dir) sb-posix:o-rdonly))
           (thread nil))
      (put-file log (format nil "the session before~%"))
      (unwind-protect
           (progn
             (true (tuatara.runtime:lock-fd directory))
             (setf thread (sb-thread:make-thread (lambda () (tuatara.runtime:open-rotated-log log :rotate t))))
             (sleep 0.3)
             (false (probe-file before))
             (tuatara.runtime:unlock-fd directory)
             (let ((fd (sb-thread:join-thread thread)))
               (setf thread nil)
               (unwind-protect
                    (progn (true (probe-file before))
                           (true (tuatara.runtime:lock-held-p log :shared t)))
                 (sb-posix:close fd))))
        (when thread (ignore-errors (sb-posix:close (sb-thread:join-thread thread :default -1))))
        (sb-posix:close directory)))))

(define-test (debug-reports lock-refused-for-a-bad-descriptor)
  ;; a lock that fails for another reason than another holder is an error, not "held"
  (let ((fd (sb-posix:open "/dev/null" sb-posix:o-rdonly)))
    (sb-posix:close fd)
    (fail (tuatara.runtime:lock-fd fd))))

(define-test (debug-reports places-in-a-lock-file)
  ;; places in one file are locked each for itself, shared or alone, all that are asked for or none; they go when the
  ;; file is closed, and a lock on the whole file is another thing
  (with-test-directory (dir)
    (let ((path (tuatara.io:native (merge-pathnames "names.lock" dir))) (large (1- (expt 2 62))))
      (flet ((take (&rest places) (tuatara.io:open-lock-file path :places places)))
        (let ((first (take '(7 . nil) (cons large t))))
          (true first)
          (false (take '(7 . t)))
          (false (take (cons large nil)))
          ;; what was had of those refused is let go of, while the one refused waits too
          (let ((refused (tuatara.io:open-lock-file path :places '((9 . t)))))
            (false (tuatara.runtime:lock-fd-places refused '((8 . nil) (7 . t))))
            (let ((eighth (take '(8 . nil))))
              (true eighth)
              (when eighth (sb-posix:close eighth)))
            (sb-posix:close refused))
          (let ((others (list (take '(8 . nil)) (take (cons large t) '(6 . nil)) (tuatara.io:open-lock-file path))))
            (true (every #'identity others))
            (mapc #'sb-posix:close (remove nil others)))
          (sb-posix:close first)
          (let ((again (take '(7 . nil) (cons large nil))))
            (true again)
            (when again (sb-posix:close again))))))))

(define-test (debug-reports log-private-and-kept-while-live)
  ;; the debug log is made readable by you alone from the start; while another session
  ;; writes to it, a session beginning writes after its lines, never putting it aside
  (drain-debug-reports)
  (with-test-directory (dir)
    (let ((log (merge-pathnames "debug.log" dir))
          (before (merge-pathnames "debug.log.1" dir)))
      (unwind-protect
           (let ((tuatara.runtime:*debug-log-path* (namestring log)))
             (put-file log (format nil "another session writing~%"))
             (let ((fd (sb-posix:open (tuatara.io:native log) sb-posix:o-rdonly)))
               (unwind-protect
                    (let ((tuatara.runtime::*debug-log-begun* nil))
                      (true (tuatara.runtime:lock-fd fd :shared t))
                      (tuatara.runtime:set-debug t)
                      (tuatara.runtime:debug-report :test "a line of this session")
                      (tuatara.runtime:set-debug nil)
                      (false (probe-file before))
                      (let ((written (file-text log)))
                        (true (search "another session writing" written) "~a" written)
                        (true (search "a line of this session" written) "~a" written)))
                 (sb-posix:close fd)))
             ;; that session gone: the next begins a new log, the old kept aside, the new for you alone
             (let ((tuatara.runtime::*debug-log-begun* nil))
               (tuatara.runtime:set-debug t)
               (tuatara.runtime:debug-report :test "the next session")
               (tuatara.runtime:set-debug nil))
             (true (search "another session writing" (file-text before)))
             (false (search "another session writing" (file-text log)))
             (is = #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat (tuatara.io:native log))))))
        (drain-debug-reports)))))

(define-test (debug-reports log-kept-from-programs-and-links)
  ;; a shared log's descriptor is not given to a program started, the editor started again among
  ;; them; a symbolic link put where the log goes is not written through
  (with-test-directory (dir)
    (let* ((log (tuatara.io:native (merge-pathnames "shared.log" dir)))
           (fd (tuatara.runtime:open-rotated-log log)))
      (unwind-protect (true (logtest 1 (sb-posix:fcntl fd sb-posix:f-getfd))) ; FD_CLOEXEC
        (sb-posix:close fd))
      (let ((elsewhere (tuatara.io:native (merge-pathnames "elsewhere.txt" dir)))
            (link (tuatara.io:native (merge-pathnames "linked.log" dir))))
        (put-file elsewhere "")
        (sb-posix:symlink elsewhere link)
        (fail (tuatara.runtime:open-rotated-log link))
        (false (tuatara.runtime:lock-held-p link :shared t))
        (is = 0 (sb-posix:stat-size (sb-posix:stat elsewhere)))))))

(define-test (debug-reports named-pipe-at-the-log-never-waited-on)
  ;; a named pipe where a log goes is put aside when the log is begun anew, never opened and waited on
  (with-test-directory (dir)
    (let* ((log (tuatara.io:native (merge-pathnames "stderr.log" dir)))
           (opening (progn (sb-posix:mkfifo log #o600)
                           (sb-thread:make-thread (lambda () (tuatara.runtime:open-rotated-log log :rotate t))
                                                  :name "opening a log")))
           (fd (sb-thread:join-thread opening :timeout 5 :default nil)))
      (unless fd
        ;; opened both ways, the pipe lets a waiting open go on, so that the thread ends
        (ignore-errors (sb-posix:close (sb-posix:open log sb-posix:o-rdwr)))
        (let ((late (sb-thread:join-thread opening :timeout 5 :default nil)))
          (when late (sb-posix:close late))))
      (true fd "the log was opened")
      (when fd
        (unwind-protect (true (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:fstat fd))))
          (sb-posix:close fd))))))

(define-test (debug-reports busy-editor-leaves-a-trace)
  ;; a thread busy past *hang-report-seconds* writes the calls under way in it, once
  (let ((was tuatara.runtime:*hang-report-seconds*)
        (out (make-string-output-stream)))
    (setf tuatara.runtime:*hang-report-seconds* 1)
    (waiting-on-purpose
     (unwind-protect
          (let ((busy (sb-thread:make-thread
                       (lambda ()
                         (let ((*error-output* out))
                           (tuatara.runtime:note-editor-busy t)
                           (let ((until (+ (get-internal-real-time) (* 3 internal-time-units-per-second))))
                             (loop while (< (get-internal-real-time) until)))
                           (tuatara.runtime:note-editor-busy nil)))
                       :name "busy test")))
            (let ((end-watch (tuatara.runtime:start-hang-watch busy)))
              (sb-thread:join-thread busy)
              (funcall end-watch))
            (let ((said (get-output-stream-string out)))
              (true (search "the editor has been busy for" said))
              (is = 1 (count-matches "the editor has been busy" said))))
       (setf tuatara.runtime:*hang-report-seconds* was)))))

(define-test (debug-reports hang-watch-sleeps-at-rest)
  ;; with the editor at rest the hang watch does not wake each second: it waits
  ;; for work to start, then looks
  (let* ((looks 0) (going t)
         (rest (sb-thread:make-thread (lambda () (loop while going do (sleep 0.05))) :name "resting test"))
         (watch nil))
    (tuatara.runtime:note-editor-busy nil)
    (setf watch (tuatara.runtime:start-hang-watch rest :while (lambda () (incf looks) going)))
    (unwind-protect
         (progn
           (sleep 3)
           (is = 0 looks)
           (tuatara.runtime:note-editor-busy t)
           (tuatara.runtime:note-editor-busy nil)
           (loop repeat 300 while (zerop looks) do (sleep 0.01))
           (true (plusp looks)))
      (setf going nil)
      (funcall watch)
      (sb-thread:join-thread rest :default nil :timeout 5))))

(define-test (debug-reports hang-watch-looks-once-a-second-while-keys-come)
  ;; keys coming fast while the editor works wake the hang watch from its rest once, then it looks once
  ;; a second, not at each key
  (let* ((looks 0) (going t)
         (rest (sb-thread:make-thread (lambda () (loop while going do (sleep 0.05))) :name "typing test"))
         (watch nil))
    (tuatara.runtime:note-editor-busy nil)
    (setf watch (tuatara.runtime:start-hang-watch rest :while (lambda () (incf looks) going)))
    (unwind-protect
         (progn
           (loop repeat 200
                 do (tuatara.runtime:note-editor-busy t)
                    (sleep 0.01)
                    (tuatara.runtime:note-editor-busy nil))
           (true (<= 1 looks 8) "~d looks for 200 keys in two seconds" looks))
      (setf going nil)
      (funcall watch)
      (sb-thread:join-thread rest :default nil :timeout 5))))

(define-test (debug-reports left-out-said-after-a-short-burst)
  ;; failures left out in the second the timer fires in are said once that second has passed, though
  ;; no failure comes after them
  (drain-debug-reports)
  (clrhash tuatara.runtime::*error-report-places*)
  (unwind-protect
       (flet ((fraction ()
                (/ (mod (get-internal-real-time) internal-time-units-per-second)
                   (float internal-time-units-per-second)))
              (burst ()
                (dotimes (i 8)
                  (tuatara.runtime:ignoring-errors-reported ("failing in a burst ~a" "here") (error "boom")))))
         (tuatara.runtime:set-debug t)
         (loop until (< 0.5 (fraction) 0.55) do (sleep 0.002))
         (burst)
         (loop until (< 0.1 (fraction) 0.15) do (sleep 0.002))
         (burst)
         (sleep 2.5)
         (is = 0 (loop for place being the hash-values of tuatara.runtime::*error-report-places* sum (third place))
             "failures left out and never said"))
    (drain-debug-reports)))

(define-test (debug-reports report-text-written-safe-for-a-terminal)
  ;; a report naming a file with an escape sequence and a line end in its name moves no cursor and makes no line
  ;; that reads as a report of its own: every line after a report's first begins with a tab
  (flet ((line (text) (tuatara.runtime:debug-report-line (list tuatara.runtime::*debug-start* "editor" :file text 0))))
    (let ((written (line (format nil "opened ~c[2Jx~c    12.000  editor     error      forged~ctab"
                                 (code-char 27) #\Newline #\Tab))))
      (false (find (code-char 27) written))
      (true (search "^[[2Jx" written))
      (true (search (format nil "~%~c    12.000" #\Tab) written))
      (true (search (format nil "forged~ctab" #\Tab) written)))
    (is string= (format nil "first~%~c    second" #\Tab) (subseq (line (format nil "first~%    second")) 66))
    (is string= "plain" (subseq (line "plain") 66))
    ;; nor does a line separator break the line, or a direction control turn the rest round
    (is string= "a<2028>b<202E>c" (subseq (line (format nil "a~cb~cc" (code-char #x2028) (code-char #x202E))) 66))))

(define-test (debug-reports one-line-keeps-the-order-written)
  ;; text kept to one line for a file or a log has its line separators and direction controls written as their codes
  (is string= "a<2029>b<2066><202E>c<200F>d"
      (tuatara.runtime:one-line (format nil "a~cb~c~cc~cd" (code-char #x2029) (code-char #x2066)
                                        (code-char #x202E) (code-char #x200F))))
  (is string= "a <202E>b" (tuatara.runtime:one-line (format nil "a~%~c~cb" #\Tab (code-char #x202E))))
  (is string= "Arabic عربي text" (tuatara.runtime:one-line (format nil "Arabic عربي~%text"))))

(define-test (debug-reports report-times-keep-their-thousandths)
  ;; the time of a report is given to the thousandth of a second however long the session has run
  (let ((start tuatara.runtime::*debug-start*))
    (flet ((at (seconds)
             (let ((time (+ start (round (* seconds internal-time-units-per-second)))))
               (subseq (tuatara.runtime:debug-report-line (list time "editor" :error "x" 0)) 30 40))))
      (is string= "100000.123" (string-trim " " (at 100000.123d0)))
      (is string= "300000.127" (string-trim " " (at 300000.127d0))))))

(define-test (debug-reports hang-watch-ends-with-its-session)
  ;; a session's hang watch ends as the session does, not up to a minute later, so that sessions one
  ;; after another leave no watches behind
  (flet ((watches ()
           (count "tuatara hang watch" (sb-thread:list-all-threads) :key #'sb-thread:thread-name :test #'equal)))
    (let ((before (watches)))
      (run-keys "a")
      (run-keys "b")
      (is = before (watches)))))

(define-test (debug-reports failures-at-one-place-kept-few)
  ;; failures at one place: the calls under way the first time, one line after, a few a second,
  ;; those left out counted once their second has passed; a C-g is no failure
  (drain-debug-reports)
  (clrhash tuatara.runtime::*error-report-places*)
  (unwind-protect
       (flet ((reports ()
                (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                      while report collect (princ-to-string (fourth report)))))
         (tuatara.runtime:set-debug t)
         (dotimes (i 50)
           (tuatara.runtime:ignoring-errors-reported ("failing in a test ~d" i) (error "boom")))
         (let ((texts (reports)))
           (true (<= 1 (length texts) (* 2 tuatara.runtime::*error-reports-per-second*)) "~s" texts)
           (true (search (format nil "~%    ") (first texts)) "the calls the first time: ~s" (first texts))
           (true (every (lambda (text) (not (find #\Newline text))) (rest texts)) "~s" texts))
         ;; the count of those left out is said once the second has passed, with no report to carry it
         (sleep 1.5)
         (let ((texts (reports)))
           (true (find-if (lambda (text) (and (search "more times" text) (search "left out" text))) texts) "~s" texts))
         (tuatara.runtime:ignoring-errors-reported ("quitting in a test") (error 'tuatara.runtime:quit))
         (is equal '() (reports)))
    (drain-debug-reports)))

(define-test (debug-reports new-kind-of-failure-gets-its-calls)
  ;; a place's routine failures do not hide a different one there: a type error after many file
  ;; errors gets its calls; a failure while a secret was at hand leaves the calls still to be given
  (drain-debug-reports)
  (clrhash tuatara.runtime::*error-report-places*)
  (unwind-protect
       (flet ((reports ()
                (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                      while report collect (princ-to-string (fourth report))))
              (calls-p (text) (search (format nil "~%    ") text)))
         (tuatara.runtime:set-debug t)
         (dotimes (i 3)
           (tuatara.runtime:ignoring-errors-reported ("reading in a test")
             (error 'file-error :pathname "/nowhere")))
         (reports)
         (tuatara.runtime:ignoring-errors-reported ("reading in a test")
           (error 'type-error :datum 1 :expected-type 'string))
         (let ((texts (reports)))
           (is = 1 (length texts))
           (true (calls-p (first texts)) "~s" texts))
         (let ((tuatara.runtime:*secret-at-hand* t))
           (tuatara.runtime:ignoring-errors-reported ("opening in a test") (error "secret words")))
         (let ((texts (reports)))
           (false (calls-p (first texts)) "~s" texts)
           (false (search "secret words" (first texts)) "~s" texts))
         (tuatara.runtime:ignoring-errors-reported ("opening in a test") (error "plain words"))
         (let ((texts (reports)))
           (true (calls-p (first texts)) "~s" texts)))
    (drain-debug-reports)))

(define-test (debug-reports failing-report-keeps-the-error)
  ;; a report that cannot be made never takes the place of the error being reported
  (drain-debug-reports)
  (unwind-protect
       (progn
         (tuatara.runtime:set-debug t)
         (let ((condition (make-condition 'simple-error :format-control "~a" :format-arguments '())))
           (is eq condition
               (nth-value 1 (tuatara.runtime:ignoring-errors-reported ("failing in a test")
                              (error condition))))))
    (drain-debug-reports)))

(define-test (debug-reports long-thread-name-keeps-columns)
  (let* ((start tuatara.runtime::*debug-start*)
         (column (lambda (thread)
                   (search " error " (tuatara.runtime:debug-report-line (list start thread :error "text" 0))))))
    (is = (funcall column "editor") (funcall column "tuatara syntax helpers starting"))
    (is = (funcall column "editor") (funcall column "syntax helper starting in the background"))
    (is = (funcall column "editor") (funcall column nil))))

(define-test (debug-reports missing-auto-save-is-no-error)
  (drain-debug-reports)
  (with-test-directory (dir)
    (let* ((tuatara-user:*auto-save-directory* (namestring (merge-pathnames "copies/" dir)))
           (file (namestring (merge-pathnames "notes.txt" dir)))
           (copy (tuatara.defaults::auto-save-path file)))
      (ensure-directories-exist copy)
      (alexandria:write-string-into-file "kea" copy)
      (unwind-protect
           (progn
             (tuatara.runtime:set-debug t)
             (delete-copy-of file)
             (false (probe-file copy))
             (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                                while report collect (princ-to-string (fourth report)))))
               (false (find "deleting" texts :test #'search) "~s" texts)))
        (drain-debug-reports)))))

(define-test (debug-reports refusals-said-whole-under-a-secret)
  ;; under a secret, the editor's own refusals keep their words for the person, any other error
  ;; says its kind alone; a character among the arguments of what was being done still prints
  (let ((tuatara.runtime:*secret-at-hand* t))
    (is string= "nothing chosen to encrypt it to"
        (tuatara.runtime:failure-words (nth-value 1 (ignore-errors (tuatara.runtime:refuse "nothing chosen to encrypt it to")))
                                       :said t))
    (is string= "a simple-error"
        (tuatara.runtime:failure-words (nth-value 1 (ignore-errors (error "plain kiwi words"))) :said t))
    (is string= "a type-error"
        (tuatara.runtime:failure-words (make-condition 'type-error :datum "plain kiwi words" :expected-type 'integer))))
  (drain-debug-reports)
  (clrhash tuatara.runtime::*error-report-places*)
  (unwind-protect
       (progn
         (tuatara.runtime:set-debug t)
         (let ((tuatara.runtime:*secret-at-hand* t))
           (tuatara.runtime:ignoring-errors-reported ("typing ~c in a test" #\k) (error "plain kiwi words")))
         (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                            while report collect (princ-to-string (fourth report)))))
           (true (find "typing ? in a test failed: a simple-error" texts :test #'search) "~s" texts)
           (false (find "kiwi" texts :test #'search) "~s" texts)))
    (drain-debug-reports)))

(define-test (debug-reports log-on-no-plain-file-goes-without)
  ;; a debug log that is no plain file (a named pipe somebody reads) is not opened, and debugging goes on
  (with-test-directory (dir)
    (let ((pipe (namestring (merge-pathnames "log" dir))))
      (sb-posix:mkfifo pipe #o600)
      (let ((reader (sb-posix:open pipe (logior sb-posix:o-rdonly sb-posix:o-nonblock))))
        (unwind-protect
             (let ((tuatara.runtime:*debug-log-path* pipe) (tuatara.runtime::*debug-log-begun* t))
               (is eq nil (handler-case (tuatara.runtime::open-debug-log) (error (e) (princ-to-string e)))))
          (sb-posix:close reader))))))
