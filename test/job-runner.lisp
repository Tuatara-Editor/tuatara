;;;; test/job-runner.lisp --- Every kind of job in the background runs, stops, ends and is asked about alike.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test job-runner
  :description "Every kind of job runs on one runner: M-x stop-job stops each with one question, each
says how it stopped or failed in one form, one question before a kill or an exit names every job. A
list's files copied light P in the mode line and are listed with the agenda and the calendar's
marks. A job whose work runs out of memory ends as failed.")

(defun job-kinds ()
  "Each kind of job, as (NAME MAKE STOP-QUESTION STOPPED): MAKE a function of a
buffer giving a new job of that kind for it, nothing done yet; what stop-job
asks before stopping it, and what is said once it has stopped."
  (list (list "rewrite" (lambda (b) (tuatara.defaults::%make-match-rewrite
                                     :buffer b :words "in the buffer"
                                     :pieces (vector (tuatara.defaults::make-rewrite-piece 0 3))))
              "Stop replacing at 0%?" "Stopped: nothing replaced")
        (list "sort" (lambda (b) (tuatara.defaults::%make-sort-job :buffer b :words "Sorting"))
              "Stop sorting at 0%?" "Stopped: nothing was changed")
        (list "sum" (lambda (b) (tuatara.defaults::%make-hash-job :buffer b :what "the text" :total 10))
              "Stop summing at 0%?" "Stopped: nothing summed")
        (list "count" (lambda (b) (tuatara.defaults::%make-count-job :buffer b :what "Buffer" :total 10))
              "Stop counting at 0%?" "Stopped: nothing counted")
        (list "dynamic blocks"
              (lambda (b) (tuatara.defaults::make-dblock-job b '() "Making the dynamic blocks again" nil))
              "Stop making blocks at 0%?" "Stopped: the dynamic blocks are as they were")
        (list "copy"
              (lambda (b)
                (tuatara.defaults::make-rimu-operation :copy (list (cons "/nonexistent/a" "/nonexistent/b")) b nil))
              "Stop copying at 0%?" "Stopped: copied 0 files")
        (list "save" (lambda (b) (tuatara.io::%make-save-job :buffer b :path "/nonexistent/saved.txt" :total 10))
              "Stop saving at 0%?" "Stopped: the file is as it was")
        (list "agenda" (lambda (b)
                         (let ((job (tuatara.defaults::make-agenda-refresh b nil nil)))
                           (setf (tuatara.buffer:buffer-local b 'tuatara.defaults::org-agenda-refresh) job)
                           job))
              "Stop working out the agenda?" "Stopped: the agenda is as it was")
        (list "calendar marks" (lambda (b)
                                 (let ((job (tuatara.defaults::make-calendar-marks b '())))
                                   (setf (tuatara.buffer:buffer-local b 'tuatara.defaults::calendar-marks-job) job)
                                   job))
              "Stop marking the days?" "Stopped: the days are not marked")))

(defun until-stopped (job)
  "A job's work that does nothing until JOB is asked to stop, ten seconds at most."
  (loop repeat 1000 until (car (tuatara.runtime:job-cancel job)) do (sleep 0.01)))

(defun job-session (make keys &key (work #'until-stopped) (width 120) (height 10) after)
  "A session on a scratch buffer whose first event starts the job MAKE, a
function of the buffer, gives, doing WORK, then types KEYS, then calls AFTER,
when given, with the job. Returns the frontend, the editor and the job."
  (let ((f (tuatara.frontend.fake:make-fake-frontend :width width :height height))
        (job nil))
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
      (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text "abc")
    (tuatara.frontend.fake:fake-queue-event
     f (lambda ()
         (setf job (funcall make (tuatara.command:current-buffer)))
         (tuatara.runtime:start-job-thread job work :name "tuatara test job")))
    (queue-test-keys f keys)
    (when after
      (tuatara.frontend.fake:fake-queue-event f (lambda () (funcall after job))))
    (let ((editor (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                                :buffer (tuatara.buffer:find-buffer "*scratch*"))))
      (values f editor job))))

(define-test (job-runner stopping-every-kind)
  ;; M-x stop-job stops each kind, after one question of one form; how it stopped is said in one form
  (loop for (name make question stopped) in (job-kinds)
        do (multiple-value-bind (f editor job) (job-session make "M-x s t o p - j o b RET y")
             (declare (ignore editor))
             (true (tuatara.frontend.fake:fake-frame-showing f question) "~a asked ~s" name question)
             (true (tuatara.frontend.fake:fake-frame-showing f stopped) "~a said ~s" name stopped)
             (is eq :stopped (tuatara.runtime:job-status job) "~a" name)
             (false (member job tuatara.runtime:*jobs*) "~a taken in" name))))

(define-test (job-runner failing-alike)
  ;; a lack of memory in any kind's work: the job ends failed, never left running, and says so in one form
  (let ((b (tuatara.buffer:make-buffer "job-runner failing" :text "abc")))
    (unwind-protect
         (loop for (name make) in (job-kinds)
               do (let ((job (funcall make b)))
                    (tuatara.runtime:start-job-thread job
                                                      (lambda (job) (declare (ignore job)) (error 'storage-condition)))
                    (is eq :failed (wait-for-status (lambda () (tuatara.runtime:job-status job))) "~a" name)
                    (true (search "Could not " (tuatara.runtime:job-ending-words job)) "~a: ~a"
                          name (tuatara.runtime:job-ending-words job))
                    (tuatara.runtime:forget-job job)))
      (tuatara.buffer:kill-buffer b)))
  ;; and the editor says it as it takes the job in
  (let ((f (job-session (second (find "count" (job-kinds) :key #'first :test #'string=)) ""
                        :work (lambda (job) (declare (ignore job)) (error 'storage-condition)))))
    (true (tuatara.frontend.fake:fake-frame-showing f "Could not count the words: "))))

(define-test (job-runner wordings)
  ;; the words of the end, the question before stopping, and the state in the list
  (let ((b (tuatara.buffer:make-buffer "job-runner wordings" :text "abc")))
    (unwind-protect
         (let ((sort (tuatara.defaults::%make-sort-job :buffer b :words "Sorting" :total 200)))
           (setf (car (tuatara.defaults::sort-job-progress sort)) 84)
           (is equal '("Stop sorting at 42%?" nil) (multiple-value-list (tuatara.runtime:job-stop-question sort)))
           (is string= "Sorting 42%" (tuatara.runtime:job-state-words sort))
           (setf (tuatara.defaults::sort-job-counting sort) (cons 21 50))
           (is string= "Sorting: counting lines 42%" (tuatara.runtime:job-state-words sort))
           (setf (tuatara.runtime:job-status sort) :stopped)
           (is string= "Stopped: nothing was changed" (tuatara.runtime:job-ending-words sort))
           (setf (tuatara.runtime:job-status sort) :failed (tuatara.runtime:job-error sort) "no room")
           (is string= "Could not sort: no room" (tuatara.runtime:job-ending-words sort))
           ;; a job running, or done, has no words for an ending
           (setf (tuatara.runtime:job-status sort) :done)
           (false (tuatara.runtime:job-ending-words sort)))
      (tuatara.buffer:kill-buffer b)))
  ;; two phases: writing the first half, counting the lines of what was written the second
  (is = 21 (tuatara.runtime:two-phase-percent 42 nil))
  (is = 42 (tuatara.runtime:two-phase-percent 42 nil :halves nil))
  (is = 71 (tuatara.runtime:two-phase-percent 100 (cons 42 100)))
  (is = 99 (tuatara.runtime:two-phase-percent 100 (cons 100 100)))
  (is = 50 (tuatara.runtime:two-phase-percent 100 (cons 0 0))))

(define-modal-test (job-runner one-question-to-kill)
  ;; a job running and one waiting its turn: one question names both
  (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.3))))
    (with-background ()
      (with-questions (prompts)
        (multiple-value-bind (f editor) (run-keys "% r r a / b RET % r r b / c RET C-x k" :text "a a a" :width 150)
          (declare (ignore f))
          (is = 1 (length prompts) "~s" prompts)
          (is equal '("Stop them, then kill the buffer?") prompts)
          (true (search "  *scratch*: Replacing" (first *question-details*)) "~s" *question-details*)
          (true (search "  1 queued" (first *question-details*)) "~s" *question-details*)
          ;; answered no: the buffer and both jobs go on
          (is string= "c c c" (session-text editor)))))))

(define-modal-test (job-runner one-question-to-exit)
  ;; running and waiting jobs: one question before exiting; a save is waited for, the rest stopped
  (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.3))))
    (with-background ()
      (with-questions (prompts)
        (multiple-value-bind (f editor) (run-keys "% r r a / b RET % r r b / c RET C-x C-c" :text "a a a" :width 150)
          (declare (ignore f))
          (is = 1 (length prompts) "~s" prompts)
          (is equal '("Stop them, then exit?") prompts)
          (true (search "  *scratch*: Replacing" (first *question-details*)) "~s" *question-details*)
          (true (search "  1 queued" (first *question-details*)) "~s" *question-details*)
          (is string= "c c c" (session-text editor))))))
  (let ((b (tuatara.buffer:make-buffer "job-runner exit" :text "abc")))
    (unwind-protect
         (let ((tuatara.runtime:*jobs* (list (tuatara.io::%make-save-job :buffer b :path "/nonexistent/x" :total 10)
                                             (tuatara.defaults::%make-sort-job :buffer b :words "Sorting")))
               (tuatara.defaults::*job-queue* (list :one :two)))
           (with-questions (prompts)
             (false (tuatara.defaults::jobs-quit-query))
             (is equal '("Wait for the saving, stop the rest, then exit?") prompts)
             (is equal (list (format nil "In the background:~%~%  job-runner exit: Saving 0%~%  job-runner exit: ~
                                          Sorting 0%~%  2 queued"))
                 *question-details*)))
      (tuatara.buffer:kill-buffer b))))

(define-test (job-runner quiet-jobs-not-asked)
  ;; what only shows something is stopped at a kill or an exit without a question
  (let ((b (tuatara.buffer:make-buffer "job-runner quiet" :text "abc")))
    (unwind-protect
         (let ((tuatara.runtime:*jobs* (list (tuatara.defaults::%make-hash-job :buffer b :what "abc" :total 3)
                                             (tuatara.defaults::%make-count-job :buffer b :what "Buffer" :total 3)))
               (tuatara.defaults::*job-queue* '()))
           (with-questions (prompts)
             (true (tuatara.defaults::jobs-kill-query b))
             (let ((then (tuatara.defaults::jobs-quit-query)))
               (true (functionp then))
               (funcall then))
             (is equal '() prompts)
             (true (every (lambda (job) (car (tuatara.runtime:job-cancel job))) tuatara.runtime:*jobs*)))
           ;; with a job that is asked about beside them, the question names only that one
           (let ((tuatara.runtime:*jobs* (list (tuatara.defaults::%make-hash-job :buffer b :what "abc" :total 3)
                                               (tuatara.defaults::%make-sort-job :buffer b :words "Sorting"))))
             (with-questions (prompts)
               (false (tuatara.defaults::jobs-kill-query b))
               (is equal '("Stop it, then kill the buffer?") prompts))))
      (tuatara.buffer:kill-buffer b))))

;; Regression: work whose end matters, done later for a package, was stopped at an exit without a question.
(define-test (job-runner work-later-asked-at-exit)
  ;; work done later is stopped at an exit without asking unless it is said to be asked about
  (let* ((go-on (list nil))
         (quiet (tuatara.defaults::work-later nil "only showing" (lambda () (loop until (car go-on) do (sleep 0.01)))
                                              (lambda (result) (declare (ignore result)))))
         (asked (tuatara.defaults::work-later nil "changing the pairs"
                                              (lambda () (loop until (car go-on) do (sleep 0.01)))
                                              (lambda (result) (declare (ignore result)))
                                              :at-exit :stop)))
    (unwind-protect
         (let ((tuatara.runtime:*jobs* (list quiet asked))
               (tuatara.defaults::*job-queue* '()))
           (with-questions (prompts)
             (false (tuatara.defaults::jobs-quit-query))
             (is equal '("Stop it, then exit?") prompts)
             (true (search "no buffer: changing the pairs" (first *question-details*)) "~s" *question-details*)
             (false (search "only showing" (first *question-details*)))))
      (setf (car go-on) t)
      (dolist (job (list quiet asked))
        (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil)
        (tuatara.runtime:forget-job job)))
    (fail (tuatara.defaults::work-later nil "waiting" (constantly nil) #'identity :at-exit :wait))))

(define-test (job-runner exports-asked)
  ;; an export makes a file and takes long to do again: killing its buffer, or leaving,
  ;; asks first, and no keeps the buffer and the export going
  (let ((b (tuatara.buffer:make-buffer "job-runner export" :text "* Note")))
    (unwind-protect
         (let ((tuatara.runtime:*jobs*
                 (list (tuatara.export::make-pdf-export b "/nonexistent/note.org" :org :file nil nil t)
                       (tuatara.export::make-note-export b "" "/nonexistent/note.org" :file
                                                         (first tuatara.export::*note-export-formats*))))
               (tuatara.defaults::*job-queue* '()))
           (with-questions (prompts)
             (false (tuatara.defaults::jobs-kill-query b))
             (false (tuatara.defaults::jobs-quit-query))
             (is = 2 (length prompts))
             (true (search "Stop them, then kill the buffer?" (first prompts)) "~s" prompts)
             (true (search "Stop them, then exit?" (second prompts)) "~s" prompts)
             (true (notany (lambda (job) (car (tuatara.runtime:job-cancel job))) tuatara.runtime:*jobs*))))
      (tuatara.buffer:kill-buffer b))))

(define-modal-test (job-runner files-copied-processing)
  ;; a list's files copied: P lit in the mode line, never the copying's own words;
  ;; listed with the other jobs, and stopped there
  (multiple-value-bind (f editor job)
      (job-session (second (find "copy" (job-kinds) :key #'first :test #'string=))
                   "M-x j o b s - m a n a g e r RET" :height 12
                   :after (lambda (job) (tuatara.runtime:job-stop job)))
    (declare (ignore editor))
    (true (processing-shown f "TUATARA["))
    (false (tuatara.frontend.fake:fake-frame-showing f "Copying 0/1"))
    (true (tuatara.frontend.fake:fake-frame-showing f "Copying 0%" "Copying 1 file to"))
    (true (tuatara.frontend.fake:fake-frame-showing f "▾ *scratch* ("))
    (is eq :stopped (tuatara.runtime:job-status job))))

(define-modal-test (job-runner agenda-and-marks-listed)
  ;; an agenda worked out and a calendar's days marked are jobs like the others: listed, and stoppable
  (multiple-value-bind (f editor job)
      (job-session (second (find "agenda" (job-kinds) :key #'first :test #'string=))
                   "M-x j o b s - m a n a g e r RET" :height 12
                   :after (lambda (job) (tuatara.runtime:job-stop job)))
    (declare (ignore editor job))
    (true (tuatara.frontend.fake:fake-frame-showing f "Working out the agenda"))
    (true (tuatara.frontend.fake:fake-frame-showing f "▾ *scratch* ("))
    ;; P lit, as for any job
    (true (processing-shown f "TUATARA[")))
  ;; the calendar's marks, as the calendar starts them
  (let ((tuatara.defaults::*calendar-mark-functions*
          (list (lambda (first last)
                  (declare (ignore first last))
                  (lambda () (loop repeat 50 do (sleep 0.01) (tuatara.runtime:job-check-stop)) '())))))
    (let ((f (run-keys "M-x c a l e n d a r RET M-x j o b s - m a n a g e r RET" :width 120 :height 24)))
      (true (tuatara.frontend.fake:fake-frame-showing f "Marking the days"))
      (true (tuatara.frontend.fake:fake-frame-showing f "▾ *Calendar* (")))))

(define-test (job-runner no-thread-to-be-had)
  ;; a job whose thread cannot be made ends at once, failed, never left running
  (let ((b (tuatara.buffer:make-buffer "job-runner no thread" :text "abc")))
    (unwind-protect
         (let ((job (tuatara.defaults::%make-sort-job :buffer b :words "Sorting")))
           (sb-int:encapsulate 'tuatara.runtime:make-guarded-thread 'none
                               (lambda (original &rest arguments)
                                 (declare (ignore original arguments))
                                 (error "Could not create new OS thread.")))
           (unwind-protect (tuatara.runtime:start-job-thread job (lambda (job) (declare (ignore job))))
             (sb-int:unencapsulate 'tuatara.runtime:make-guarded-thread 'none))
           (is eq :failed (tuatara.runtime:job-status job))
           (true (search "Could not create" (tuatara.runtime:job-error job)))
           ;; waited for, it has ended already, with or without a command loop
           (finish (tuatara.runtime:host-wait-for-job (make-instance 'tuatara.runtime:host) job "Sorting"))
           (finish (tuatara.runtime:host-wait-for-job (make-instance 'tuatara.defaults::defaults-host) job "Sorting"))
           (true (tuatara.runtime:stop-and-settle job))
           (tuatara.runtime:forget-job job))
      (tuatara.buffer:kill-buffer b))))

(define-test (job-runner background-result-with-no-thread)
  ;; work for a result in the background whose thread cannot be made fails at once, the editor woken, rather than
  ;; signalling in the middle of the command that asked for it
  (let ((woken 0) cell)
    (sb-int:encapsulate 'tuatara.runtime:make-guarded-thread 'none
                        (lambda (original &rest arguments)
                          (declare (ignore original arguments))
                          (error "Could not create new OS thread.")))
    (unwind-protect
         (setf cell (tuatara.runtime:start-background-result (lambda () 1) "no thread" (lambda () (incf woken))))
      (sb-int:unencapsulate 'tuatara.runtime:make-guarded-thread 'none))
    (is eq :error (first (car cell)))
    (true (search "Could not create" (second (car cell))))
    (is = 1 woken)))

(define-test (job-runner taking-in-makes-nothing-for-running-jobs)
  ;; looking for jobs to take in, while many run, makes nothing for each of them
  (let ((b (tuatara.buffer:make-buffer "job-runner taking in" :text "abc")))
    (unwind-protect
         (flet ((made (count)
                  (let ((tuatara.runtime:*jobs*
                          (loop repeat count collect (tuatara.defaults::%make-sort-job :buffer b :words "Sorting"))))
                    (nth-value 2 (measuring (dotimes (i 100) (tuatara.runtime:take-in-jobs)))))))
           (true (tuatara.runtime:job-running-p (tuatara.defaults::%make-sort-job :buffer b :words "Sorting")))
           (let ((each (/ (- (made 1000) (made 100)) 900 100)))
             (true (< each 1) "~,2f octets for each running job" each)))
      (tuatara.buffer:kill-buffer b))))

(define-test (job-runner background-result-out-of-stack)
  ;; a result worked out in the background that runs out of stack is delivered, as an error
  (let* ((woken nil)
         (cell (tuatara.runtime:start-background-result
                (lambda () (labels ((deep (n) (if (< n 0) 0 (1+ (deep (1+ n)))))) (deep 0)))
                "tuatara test deep" (lambda () (setf woken t)))))
    (loop repeat 1000 until (car cell) do (sleep 0.01))
    (is eq :error (first (car cell)))
    (true (search "stack" (second (car cell))))
    (true woken)))

(define-test (job-runner background-result-failure-reported)
  ;; a result worked out in the background that fails is delivered as an error, and
  ;; debug mode keeps the failure in its log, with the calls under way
  (drain-debug-reports)
  (unwind-protect
       (progn
         (tuatara.runtime:set-debug t)
         (let ((cell (tuatara.runtime:start-background-result (lambda ()
                                                                (error "No figures to add.")) "tuatara adding" nil)))
           (loop repeat 1000 until (car cell) do (sleep 0.01))
           (is equal '(:error "No figures to add.") (car cell))
           (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                              while report collect (princ-to-string (fourth report)))))
             (true (find-if (lambda (text) (search "tuatara adding failed: No figures to add." text)) texts)
                   "~s" texts))))
    (drain-debug-reports)))

(define-test (job-runner stop-questions-short)
  ;; the question before a stop is the question alone; what stopping does is shown beside it
  (let ((b (tuatara.buffer:make-buffer "job-runner stop questions" :text "abc")))
    (unwind-protect
         (let ((save (tuatara.io::%make-save-job :buffer b :path "/nonexistent/saved.txt" :total 10)))
           (is equal '("Stop saving at 0%?" "The file stays as it was.")
               (multiple-value-list (tuatara.runtime:job-stop-question save)))
           (is equal '("Stop saving to change this text?" "Saving works on this text (0%). The file stays as it was.")
               (multiple-value-list (tuatara.runtime:job-guard-question save))))
      (tuatara.buffer:kill-buffer b))))

(define-test (job-runner long-questions-short)
  ;; a question needing more than a line is asked short, what it is about shown below it
  (with-questions (prompts)
    (false (tuatara.git::git-push-allowed-p '("--force")))
    (is equal '("Force the push?") prompts)
    (is equal '("Commits the remote has that this branch has not are taken away.") *question-details*)))

(defstruct (runner-test-job (:include tuatara.runtime:job) (:constructor make-runner-test-job ()))
  "A job of no kind, for the tests of the list of jobs alone.")

(define-test (job-runner jobs-added-from-two-threads-kept)
  ;; a job's thread may start a job while the editor's thread takes one in:
  ;; neither loses the other's
  (let ((saved (symbol-value 'tuatara.runtime:*jobs*))
        (lost (list 0)))
    (setf (symbol-value 'tuatara.runtime:*jobs*) '())
    (unwind-protect
         (flet ((churn ()
                  (loop repeat 50000
                        do (let ((job (make-runner-test-job)))
                             (tuatara.runtime::remember-job job)
                             (unless (member job (symbol-value 'tuatara.runtime:*jobs*))
                               (sb-ext:atomic-incf (car lost)))
                             ;; the list alone: what waits for a job is called on the editor's thread
                             (tuatara.runtime::drop-job job)))))
           (mapc #'sb-thread:join-thread (list (sb-thread:make-thread #'churn) (sb-thread:make-thread #'churn))))
      (setf (symbol-value 'tuatara.runtime:*jobs*) saved))
    (is = 0 (car lost))))

(define-test (job-runner never-started-jobs-let-go-when-forgotten)
  ;; a job forgotten before its work began has nothing to wait for: it is let go at once, what waits for it
  ;; called, and taking in the jobs after looks at none of them
  (let ((saved (symbol-value 'tuatara.runtime:*jobs*))
        (forgotten tuatara.runtime::*forgotten-jobs*)
        (ended 0) (looked 0))
    (setf (symbol-value 'tuatara.runtime:*jobs*) '()
          tuatara.runtime::*forgotten-jobs* '())
    (unwind-protect
         (progn
           (dotimes (i 100000)
             (let ((job (make-runner-test-job)))
               (tuatara.runtime::remember-job job)
               (tuatara.runtime:when-job-taken-in job (lambda () (incf ended)))
               (tuatara.runtime:forget-job job)))
           (is = 0 (length tuatara.runtime::*forgotten-jobs*))
           (is = 100000 ended)
           (sb-int:encapsulate 'tuatara.runtime:job-running-p 'counted
                               (lambda (original job) (incf looked) (funcall original job)))
           (unwind-protect (tuatara.runtime:take-in-jobs)
             (sb-int:unencapsulate 'tuatara.runtime:job-running-p 'counted))
           (true (< looked 10) "~:d jobs looked at" looked))
      (setf (symbol-value 'tuatara.runtime:*jobs*) saved
            tuatara.runtime::*forgotten-jobs* forgotten))))

(define-test (job-runner endings-wait-for-the-work-to-return)
  ;; a work that sets its job's status and then still lets go of what it holds: what waits for the job, forgotten
  ;; or taken in, is called only once the work has returned
  (dolist (how '(:forgotten :taken-in))
    (let* ((gate (sb-thread:make-semaphore)) (returned nil) (ended nil)
           (job (tuatara.defaults::work-later nil "letting go"
                                              (lambda ()
                                                (unwind-protect
                                                     (setf (tuatara.runtime:job-status tuatara.runtime::*job*) :done)
                                                  (sb-thread:wait-on-semaphore gate :timeout 10)
                                                  (setf returned t)))
                                              (lambda (result) (declare (ignore result))))))
      (tuatara.runtime:when-job-taken-in job (lambda () (setf ended (if returned :after :before))))
      (true (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime:job-running-p job))) 10))
      (if (eq how :forgotten)
          (tuatara.runtime:forget-job job)
          (tuatara.runtime:take-in-jobs (lambda (other) (eq other job))))
      (false ended "~(~a~): nothing called while the work goes on" how)
      (sb-thread:signal-semaphore gate)
      (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil)
      (tuatara.runtime:take-in-jobs (constantly nil))
      (is eq :after ended "~(~a~): called once it returned" how))))

(define-test (job-runner job-forgotten-before-its-work-never-does-it)
  ;; a job forgotten while its thread has not yet begun the work: what waits for it is called at once, and the
  ;; work never runs after
  (let ((b (tuatara.buffer:make-buffer "job-runner forgotten early" :text "abc"))
        (gate (sb-thread:make-semaphore))
        (ran nil) (ended nil) job)
    (unwind-protect
         (progn
           (sb-int:encapsulate 'tuatara.runtime:make-guarded-thread 'held
                               (lambda (original function &rest arguments)
                                 (apply original (lambda () (sb-thread:wait-on-semaphore gate) (funcall function))
                                        arguments)))
           (unwind-protect
                (setf job (tuatara.runtime:start-job-thread
                           (tuatara.defaults::%make-sort-job :buffer b :words "Sorting")
                           (lambda (job) (declare (ignore job)) (setf ran t))))
             (sb-int:unencapsulate 'tuatara.runtime:make-guarded-thread 'held))
           (tuatara.runtime:when-job-taken-in job (lambda () (setf ended t)))
           (tuatara.runtime:forget-job job)
           (true ended "called when forgotten")
           (sb-thread:signal-semaphore gate)
           (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil)
           (false ran "the work never ran")
           (is eq :stopped (tuatara.runtime:job-status job))
           (tuatara.runtime:take-in-jobs (constantly nil))
           (false (member job tuatara.runtime::*forgotten-jobs*)))
      (sb-thread:signal-semaphore gate)
      (tuatara.buffer:kill-buffer b))))

(define-test (job-runner work-later-finally-when-forgotten)
  ;; FINALLY lets go of what the work took even when the job is forgotten, before its work began or while it runs
  (dolist (when '(:before :while))
    (let* ((gate (sb-thread:make-semaphore)) (begun (list nil)) (finally 0) job)
      (sb-int:encapsulate 'tuatara.runtime:make-guarded-thread 'held
                          (lambda (original function &rest arguments)
                            (apply original (lambda () (when (eq when :before) (sb-thread:wait-on-semaphore gate))
                                              (funcall function))
                                   arguments)))
      (unwind-protect
           (setf job (tuatara.defaults::work-later nil "waiting"
                                                   (lambda ()
                                                     (setf (car begun) t)
                                                     (when (eq when :while) (sb-thread:wait-on-semaphore gate)))
                                                   (lambda (result) (declare (ignore result)))
                                                   :finally (lambda () (incf finally))))
        (sb-int:unencapsulate 'tuatara.runtime:make-guarded-thread 'held))
      (when (eq when :while)
        (tuatara.runtime:wait-until (lambda () (car begun)) 10))
      (tuatara.runtime:forget-job job)
      (sb-thread:signal-semaphore gate)
      (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil)
      (tuatara.runtime:take-in-jobs (constantly nil))
      (is = 1 finally "forgotten ~(~a~) its work began" when))))

(define-test (job-runner waiting-for-the-saves)
  ;; one wait serves the kill or exit query and the daemon stopping: it waits for the saves alone (the
  ;; sort, stopped at an exit, is not waited for), and for SECONDS at most
  (let* ((b (tuatara.buffer:make-buffer "job-runner saves" :text "abc"))
         (ended (sb-thread:make-thread (lambda () nil)))
         (hanging (sb-thread:make-thread (lambda () (sleep 30)))))
    (unwind-protect
         (progn
           (sb-thread:join-thread ended)
           (let ((done (tuatara.io::%make-save-job :buffer b :thread ended))
                 (sort (tuatara.defaults::%make-sort-job :buffer b :words "Sorting")))
             (true (tuatara.defaults::wait-for-saving '()))
             (true (tuatara.defaults::wait-for-saving (list sort done))))
           (let ((start (get-internal-real-time)))
             (false (tuatara.defaults::wait-for-saving
                     (list (tuatara.io::%make-save-job :buffer b :thread hanging)) :seconds 1/5))
             ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
             (true (< (- (get-internal-real-time) start) (* 5 internal-time-units-per-second)))))
      (ignore-errors (sb-thread:terminate-thread hanging))
      (tuatara.buffer:kill-buffer b))))

(define-test (job-runner jobs-listed-by-their-buffer)
  ;; in *Jobs*, a job of a buffer killed and one of a new buffer of the same name have sections of their own;
  ;; RET on a job of no buffer says so
  (let* ((old (tuatara.buffer:make-buffer "*job-runner sections*"))
         (new (progn (tuatara.buffer:kill-buffer old) (tuatara.buffer:make-buffer "*job-runner sections*")))
         (jobs (list (make-runner-test-job) (make-runner-test-job) (make-runner-test-job))))
    (unwind-protect
         (progn
           (setf (tuatara.runtime:job-buffer (first jobs)) old
                 (tuatara.runtime:job-buffer (second jobs)) new
                 (tuatara.runtime:job-buffer (third jobs)) nil)
           (is equal (list old new nil)
               (mapcar #'car (tuatara.defaults::group-sections jobs #'tuatara.defaults::job-entry-buffer)))
           (let ((list (tuatara.defaults::buffer-in-mode "*Jobs*" 'tuatara.defaults::jobs-mode)))
             (unwind-protect
                  (is string= "This job has no buffer"
                      (tuatara.command:editor-message
                       (nth-value 1 (run-keys (list (lambda ()
                                                      (let ((mode (tuatara.modes:buffer-major-mode list)))
                                                        (tuatara.defaults::visit-entry mode list (third jobs) nil))))))))
               (tuatara.buffer:kill-buffer list))))
      (tuatara.buffer:kill-buffer new))))

(define-test (job-runner queued-job-of-killed-buffer-let-go)
  ;; a job waiting in a buffer killed meanwhile leaves the queue as any other does, its undo place let go
  (let* ((b (tuatara.buffer:make-buffer "job-runner killed queue" :text "text"))
         (place (tuatara.buffer:make-undo-place b))
         (job (tuatara.defaults::make-queued-job b "Sorting" (lambda (&rest offsets) offsets) '()
                                                 (constantly '()) nil place))
         (tuatara.defaults::*job-queue* (list job)))
    (tuatara.buffer:kill-buffer b)
    (tuatara.defaults::job-queue-tick nil)
    (false tuatara.defaults::*job-queue*)
    (false (member place (tuatara.buffer:buffer-local b 'tuatara.buffer::undo-places)))))

;;; Stress tests for processors that may make writes and reads seen out of order (aarch64): each hands fresh
;;; results from a thread to this one many times and checks every one is whole. They pass on x86-64 whatever the
;;; code does, which orders writes and reads itself.

(defun stress-hand-overs (round &key (seconds 1) (most 5000))
  "Call ROUND, a function of a round's number counted from 1, until SECONDS
have passed or MOST rounds are done; two values: the rounds for which ROUND
returned false, and the rounds done."
  (loop with deadline = (tuatara.runtime:deadline-in seconds)
        for number from 1
        until (or (> number most) (tuatara.runtime:deadline-passed-p deadline))
        count (not (funcall round number)) into broken
        finally (return (values broken (1- number)))))

(define-test (job-runner background-result-whole-on-arrival)
  ;; stress test for aarch64: a result worked out in the background (START-BACKGROUND-RESULT) is whole as soon
  ;; as it is seen, never a position read as 0 or a list whose words are not there yet
  (multiple-value-bind (broken rounds)
      (stress-hand-overs
       (lambda (number)
         (let ((cell (tuatara.runtime:start-background-result (lambda () (list :match number (1+ number) (list number)))
                                                              "tuatara test hand-over" nil))
               (deadline (tuatara.runtime:deadline-in 10)))
           (loop until (or (car cell) (tuatara.runtime:deadline-passed-p deadline)))
           (equal (car cell) (list :match number (1+ number) (list number))))))
    (is = 0 broken "~a of ~a results seen half made" broken rounds)
    (true (> rounds 10) "~a rounds" rounds)))

(define-test (job-runner job-result-whole-once-ended)
  ;; stress test for aarch64: what a job's work returned is whole when the job is taken in, read after its status
  ;; is seen ended (WORK-LATER, TAKE-IN-JOBS)
  (multiple-value-bind (broken rounds)
      (stress-hand-overs
       (lambda (number)
         (let* ((got nil)
                (job (tuatara.defaults::work-later nil "hand-over" (lambda () (list :whole number (1+ number)))
                                                   (lambda (result) (setf got (list result)))
                                                   :failed (lambda (words) (setf got (list words)))))
                (deadline (tuatara.runtime:deadline-in 10)))
           (loop until (or got (tuatara.runtime:deadline-passed-p deadline))
                 do (tuatara.runtime:take-in-jobs (lambda (other) (eq other job))))
           (equal got (list (list :whole number (1+ number)))))))
    (is = 0 broken "~a of ~a results seen half made" broken rounds)
    (true (> rounds 10) "~a rounds" rounds)))

(tuatara.runtime:define-record (filing-job (:include tuatara.runtime:job) (:constructor make-filing-job (buffer)))
  "A job for the tests that files a report as it ends, as a package's would.")

(tuatara.runtime:define-job-words filing-job :doing "Summing" :description "summing the evidence" :at-exit :finish)

(defun start-filing-job (directory &key (deaf nil))
  "Start a FILING-JOB that works until it is stopped, then takes a while to file r.txt in DIRECTORY; one DEAF, a cons,
does not end before its car is true."
  (tuatara.runtime:start-job-thread
   (make-filing-job nil)
   (lambda (job)
     (declare (ignore job))
     (let ((report (tuatara:make-sums-report "Filed" *report-outcomes*)))
       (handler-bind ((serious-condition
                        (lambda (condition)
                          (declare (ignore condition))
                          (loop while (and deaf (not (car deaf))) do (sleep 0.01))
                          (sleep 1/2)
                          (tuatara:finish-sums-report report :ending "Stopped" :directory directory :name "r.txt"))))
         (loop (tuatara.runtime:job-check-stop) (sleep 0.01)))))
   :name "tuatara test filing"))

(defun forget-reports-not-shown ()
  "Forget the reports that would be said as the editor ends."
  (setf (sb-ext:symbol-global-value 'tuatara.defaults::*reports-not-shown*) '()))

(defun said-at-the-end (function)
  "What the editor says of its ending (SAY-ENDING) while FUNCTION runs, in order; the reports of other tests forgotten
before, and those of this one after."
  (let ((said '()))
    (forget-reports-not-shown)
    (unwind-protect
         (with-functions-replaced ((tuatara.defaults::say-ending
                                    (lambda (control &rest arguments)
                                      (push (apply #'format nil control arguments) said))))
           (funcall function))
      (forget-reports-not-shown))
    (nreverse said)))

;; Regression: a report being filed was lost, unsaid, when the editor was left.
(define-test (job-runner leaving-waits-for-a-report)
  ;; asked about once, stopped only once the exit is certain, and the exit then waits until its report is filed, as not
  ;; finished; one that does not end is said to be cut short
  (with-test-directory (dir)
    (with-editor-session (editor)
      (let* ((native (tuatara.io:native dir)) (job (start-filing-job native))
             (tuatara.runtime:*jobs* (list job)) (tuatara.defaults::*job-queue* '()))
        (with-questions (prompts t)
          (let ((leave (tuatara.defaults::jobs-quit-query)))
            (is equal '("Stop it, then exit?") prompts)
            (true (functionp leave))
            (false (car (tuatara.runtime:job-cancel job)))
            (funcall leave)))
        (true (search "Result:    NOT FINISHED" (file-text (concatenate 'string native "r.txt")))))
      (let* ((deaf (list nil)) (job (start-filing-job (tuatara.io:native dir) :deaf deaf)))
        (unwind-protect
             (let ((said (said-at-the-end
                          (lambda ()
                            (is equal (list job) (tuatara.defaults::finish-jobs (list job) :seconds 1/10))
                            (setf tuatara.defaults::*jobs-not-waited-for* (list job))
                            (tuatara.defaults::say-jobs-not-waited-for)
                            (tuatara.defaults::say-jobs-not-waited-for)))))
               (is = 1 (length said))
               (true (search "look whether what it was to write down is there: summing the evidence" (first said))))
          (setf (car deaf) t)
          (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil)
          (tuatara.runtime:forget-job job))))))

;; Regression: asked to end by the system while an exit waited for a report, the editor went without it.
(define-test (job-runner a-signal-while-leaving-waits-for-a-report)
  ;; the exit being certain, the wait goes on, within the time the system's asking gives; past that it is given up, and
  ;; said
  (with-test-directory (dir)
    (with-editor-session (editor)
      ;; an editor at work, which gives up what it waits for when asked to end
      (setf (tuatara.command:editor-running editor) t)
      (flet ((left (native deaf then)
               "What is said when the editor is left, asked to end soon after, THEN called with what tells of its end."
               (let* ((job (start-filing-job native :deaf deaf)) (end (tuatara.defaults::make-editor-end))
                      (tuatara.defaults::*editor-end* end)
                      (tuatara.runtime:*jobs* (list job)) (tuatara.defaults::*job-queue* '()))
                 (unwind-protect
                      (said-at-the-end
                       (lambda ()
                         (with-questions (prompts t)
                           (let ((leave (tuatara.defaults::jobs-quit-query))
                                 (asking (sb-thread:make-thread
                                          (lambda ()
                                            (sleep 1/5)
                                            (funcall then end)
                                            (setf (tuatara.defaults::editor-end-asked end) t)))))
                             (with-functions-replaced ((tuatara.defaults::guard-leaving (constantly nil)))
                               (funcall leave))
                             (true (tuatara.defaults::editor-end-begun end) "it is not taken for one not heard")
                             (sb-thread:join-thread asking)
                             (tuatara.defaults::say-jobs-not-waited-for)))))
                   (when deaf (setf (car deaf) t))
                   (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil)
                   (forget-reports-not-shown)))))
        (let ((native (tuatara.io:native dir)))
          (is equal '() (left native nil (lambda (end)
                                           (setf (tuatara.defaults::editor-end-until end)
                                                 (tuatara.runtime:deadline-in 35)))))
          (true (search "Result:    NOT FINISHED" (file-text (concatenate 'string native "r.txt"))))
          ;; 8 seconds of the 40 are left to the rest
          (let* ((began (get-internal-real-time))
                 (said (left native (list nil) (lambda (end)
                                                 (setf (tuatara.defaults::editor-end-until end)
                                                       (tuatara.runtime:deadline-in 17/2))))))
            (true (< (tuatara.runtime:seconds-since began) 5))
            (is = 1 (length said))
            (true (search "look whether what it was to write down is there: summing the evidence" (first said)))))))))

(defun ended-unasked (native &optional deaf)
  "What is said when the editor is ended with no one to ask, as its terminal is gone, while a report is made that goes
to the directory NATIVE, DEAF as START-FILING-JOB takes it."
  (let* ((job (start-filing-job native :deaf deaf))
         (tuatara.runtime:*jobs* (list job)) (tuatara.defaults::*job-queue* '())
         (tuatara.defaults::*editor-end* (tuatara.defaults::make-editor-end))
         (tuatara.defaults::*changes-answered-for* nil) (tuatara.defaults::*waiting-save-functions* '())
         (tuatara.defaults::*no-one-to-ask-save-seconds* (if deaf 1 22))
         (tuatara.defaults::*finishing-seconds* (if deaf 1 5)))
    (unwind-protect
         (with-functions-replaced ((tuatara.defaults::guard-leaving (constantly nil))
                                   (tuatara.defaults::auto-save-at-exit (constantly nil))
                                   (tuatara.defaults::say-changes-lost (constantly nil))
                                   (tuatara.defaults::wait-for-copies-deleted (constantly nil)))
           (said-at-the-end (lambda () (tuatara.defaults::changes-at-exit nil))))
      (setf (car (tuatara.runtime:job-cancel job)) t)
      (when deaf (setf (car deaf) t))
      (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil)
      (forget-reports-not-shown))))

;; Regression: ended as its terminal went, the editor neither had a report filed nor said that there was none.
(define-test (job-runner a-report-is-filed-with-no-one-to-ask)
  (with-test-directory (dir)
    (with-editor-session (editor)
      (let* ((native (tuatara.io:native dir)) (said (ended-unasked native)))
        (true (probe-file (concatenate 'string native "r.txt")))
        (is = 1 (length said) "~s" said)
        (true (search "before a report was shown, or signed. Stopped. Filed: no file was looked at; filed as "
                      (first said))
              "~s" said))
      (let ((said (ended-unasked (tuatara.io:native dir) (list nil))))
        (is = 1 (length said) "~s" said)
        (true (search "look whether what it was to write down is there: summing the evidence" (first said)))))))

;; Regression: a report that could not be filed as the editor ended was told of nowhere.
(define-test (job-runner a-report-not-filed-at-the-end-is-said)
  ;; and one that was shown is not said again
  (with-test-directory (dir)
    (with-editor-session (editor)
      (let* ((native (tuatara.io:native (ensure-directories-exist (merge-pathnames "closed/" dir)))) (said nil))
        (sb-posix:chmod native #o500)
        (unwind-protect (setf said (ended-unasked native))
          (sb-posix:chmod native #o700))
        (is = 1 (length said) "~s" said)
        (true (search "; NOT FILED: " (first said)) "~s" said))
      (is equal '()
          (said-at-the-end
           (lambda ()
             (let ((report (tuatara:finish-sums-report (tuatara:make-sums-report "Shown" *report-outcomes*)
                                                       :directory (tuatara.io:native dir) :name "s.txt")))
               (tuatara.buffer:kill-buffer (tuatara:show-sums-report report))
               (tuatara.defaults::say-reports-not-shown))))))))

(tuatara.runtime:define-record (saving-job (:include tuatara.runtime:job) (:constructor make-saving-job (buffer)))
  "A job for the tests that is waited for as a save is.")

(tuatara.runtime:define-job-words saving-job :doing "Saving" :description "saving the text" :at-exit :wait)

;; Regression: a save was cut short for the seconds kept for a report, long filed.
(define-test (job-runner a-save-loses-no-time-to-a-report)
  ;; ended with no one to ask: the saves are waited for first, for all the time there is, the report told to stop
  ;; before; then the report, for what is left, 5 seconds at least
  (with-test-directory (dir)
    (with-editor-session (editor)
      (let ((waits '()) (tuatara.defaults::*waiting-save-functions* '()) (tuatara.defaults::*job-queue* '())
            (tuatara.defaults::*jobs-not-waited-for* '()))
        (dolist (seconds '(20 0))
          (let* ((job (start-filing-job (tuatara.io:native dir))) (tuatara.runtime:*jobs* (list job)))
            (with-functions-replaced ((tuatara.defaults::wait-for-saving
                                       (lambda (jobs &key seconds)
                                         (declare (ignore jobs))
                                         (true (car (tuatara.runtime:job-cancel job)) "told to stop by then")
                                         (push (list :saves (round seconds)) waits)
                                         t))
                                      (tuatara.defaults::finish-jobs
                                       (lambda (jobs &key seconds)
                                         (is equal (list job) jobs)
                                         (push (list :reports (round seconds)) waits)
                                         '()))
                                      (tuatara.defaults::wait-for-copies-deleted (constantly nil)))
              (tuatara.defaults::end-saves-unasked seconds))
            (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil)))
        (is equal '((:saves 20) (:reports 20) (:saves 0) (:reports 5)) (reverse waits)))
      ;; a save of 2 of the 4 seconds there are
      (let* ((report (start-filing-job (tuatara.io:native dir)))
             (saved nil)
             (save (tuatara.runtime:start-job-thread (make-saving-job (tuatara.buffer:make-buffer "text"))
                                                     (lambda (job) (declare (ignore job)) (sleep 2) (setf saved t))
                                                     :name "tuatara test saving"))
             (tuatara.runtime:*jobs* (list save report)) (tuatara.defaults::*job-queue* '())
             (tuatara.defaults::*waiting-save-functions* '()) (tuatara.defaults::*jobs-not-waited-for* '()))
        (unwind-protect
             (with-functions-replaced ((tuatara.defaults::wait-for-copies-deleted (constantly nil)))
               (is equal '() (said-at-the-end (lambda () (tuatara.defaults::end-saves-unasked 4))))
               (true saved))
          (sb-thread:join-thread (tuatara.runtime:job-thread save) :default nil)
          (sb-thread:join-thread (tuatara.runtime:job-thread report) :default nil)
          (forget-reports-not-shown)
          (tuatara.buffer:kill-buffer (tuatara.runtime:job-buffer save)))))))

(define-test (job-runner the-time-of-an-ending)
  ;; the saves and a report's 5 seconds fit in what an editor asked to end may wait: 35 seconds less the 8 for the rest
  (let ((tuatara.defaults::*editor-end* (tuatara.defaults::make-editor-end)))
    (is eq nil (tuatara.defaults::end-seconds-left))
    (setf (tuatara.defaults::editor-end-until tuatara.defaults::*editor-end*) (tuatara.runtime:deadline-in 35))
    (is = 27 (round (tuatara.defaults::end-seconds-left)))
    (is = 5 tuatara.defaults::*finishing-seconds*)
    (true (<= (+ tuatara.defaults::*no-one-to-ask-save-seconds* tuatara.defaults::*finishing-seconds*) 27))))

;; Regression: a report filed after its wait was given up was said not to be there, and beside that to be filed.
(define-test (job-runner given-up-and-filed-all-the-same)
  (with-test-directory (dir)
    (with-editor-session (editor)
      (let* ((deaf (list nil)) (job (start-filing-job (tuatara.io:native dir) :deaf deaf))
             (tuatara.runtime:*jobs* (list job)) (tuatara.defaults::*job-queue* '())
             (tuatara.defaults::*waiting-save-functions* '()) (tuatara.defaults::*jobs-not-waited-for* '())
             (tuatara.defaults::*finishing-seconds* 1/10) (tuatara.defaults::*editor-end* nil)
             (said (with-functions-replaced ((tuatara.defaults::auto-save-at-exit (constantly nil))
                                             (tuatara.defaults::wait-for-copies-deleted (constantly nil)))
                     (said-at-the-end
                      (lambda ()
                        (tuatara.defaults::end-saves-unasked 0)
                        (true (tuatara.runtime:job-running-p job) "given up")
                        (setf (car deaf) t)
                        (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil)
                        (tuatara.defaults::changes-at-exit nil))))))
        (is = 1 (length said) "~s" said)
        (true (search "; filed as " (first said)) "~s" said)))))

;; Regression: left while a report never ended, a daemon whose client's terminal went waited on for ever.
(define-test (job-runner nobody-there-to-stop-the-waiting)
  ;; the terminal gone, or tuatara --stop: the editor is given the time to end by that a signal gives
  (with-test-directory (dir)
    (with-editor-session (editor)
      (setf (tuatara.command:editor-running editor) t)
      (dolist (stop-asked '(nil t))
        (let* ((deaf (list nil)) (job (start-filing-job (tuatara.io:native dir) :deaf deaf))
               (tuatara.runtime:*jobs* (list job)) (tuatara.defaults::*job-queue* '())
               (tuatara.defaults::*jobs-not-waited-for* '()) (tuatara.defaults::*daemon* t)
               (tuatara.defaults::*editor-end* (tuatara.defaults::make-editor-end))
               ;; the test ends whatever becomes of the waiting
               (late (sb-thread:make-thread (lambda ()
                                              (loop repeat 80 until (car deaf) do (sleep 1/10))
                                              (setf (car deaf) t)))))
          (unwind-protect
               (with-functions-replaced ((tuatara.defaults::daemon-stop-waits-p (constantly stop-asked))
                                         (tuatara.defaults::guard-leaving
                                          (lambda (end &rest rest)
                                            (declare (ignore rest))
                                            (unless (tuatara.defaults::editor-end-until end)
                                              (setf (tuatara.defaults::editor-end-until end)
                                                    (tuatara.runtime:deadline-in 9))))))
                 (with-questions (prompts t)
                   (let ((leave (tuatara.defaults::jobs-quit-query)))
                     (unless stop-asked
                       (push (tuatara.frontend:make-event :detached) (tuatara.command:editor-deferred editor)))
                     (funcall leave)))
                 (is equal (list job) tuatara.defaults::*jobs-not-waited-for* "asked to stop: ~a" stop-asked))
            (setf (car deaf) t (tuatara.command:editor-deferred editor) '())
            (sb-thread:join-thread late)
            (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil)
            (forget-reports-not-shown)))))))
