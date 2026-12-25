;;;; test/job-endings.lisp --- Work in the background always ends, and waiting for it never freezes the editor.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test job-endings
  :description "A job whose thread runs out of memory or stack ends as failed, never left running; waiting for a save that does not end can be stopped with C-g, the kill or exit then not done.")

(defun wait-for-status (read &optional (seconds 5))
  "Wait until READ, a function of no arguments, gives something other than :RUNNING; what it gave."
  (loop repeat (* seconds 100)
        for status = (funcall read)
        while (eq status :running) do (sleep 0.01)
        finally (return status)))

(define-test (job-endings out-of-memory-ends-the-job)
  ;; a lack of memory (a storage condition, which is no error) in a job's work: failed, said
  (multiple-value-bind (f editor) (run-keys "" :text (format nil "b~%a~%") :width 80 :height 8)
    (declare (ignore f))
    (let ((tuatara.command:*editor* editor)
          (tuatara.defaults::*sort-wait* 1/100)
          (b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
      (let ((job (tuatara.defaults::start-sort b 0 (tuatara.buffer:buffer-size b) "Sorting"
                                               (lambda (job rope start end)
                                                 (declare (ignore job rope start end))
                                                 (error 'storage-condition)))))
        (is eq :failed (wait-for-status (lambda () (tuatara.defaults::sort-job-status job))))
        (tuatara.runtime:forget-job job))
      ;; a sum likewise
      (let ((job (tuatara.defaults::start-hash b "the test" 10 (lambda (&rest arguments) (declare (ignore arguments))
                                                                  (error 'storage-condition)))))
        (is eq :failed (wait-for-status (lambda () (tuatara.defaults::hash-job-status job))))
        (tuatara.runtime:forget-job job)))))

(define-test (job-endings called-once-taken-in)
  ;; what is to be done once a job is taken in waits for that, however it ends; given later, it is done at once
  (let* ((go-on (list nil)) (said '())
         (job (tuatara.defaults::work-later nil "waiting" (lambda () (loop until (car go-on) do (sleep 0.01)) :done)
                                            (lambda (result) (push result said)))))
    (tuatara.runtime:when-job-taken-in job (lambda () (push :first said)))
    (tuatara.runtime:when-job-taken-in job (lambda () (push :second said)))
    (tuatara.runtime:take-in-jobs (lambda (other) (eq other job)))
    (is equal '() said "not while it runs")
    (setf (car go-on) t)
    (is eq :done (wait-for-status (lambda () (tuatara.runtime:job-status job))))
    (tuatara.runtime:take-in-jobs (lambda (other) (eq other job)))
    (is equal '(:first :second :done) said "taken in, then each in turn, the last given first")
    (tuatara.runtime:when-job-taken-in job (lambda () (push :after said)))
    (is eq :after (first said) "at once once taken in")))

(define-test (job-endings failing-ending-keeps-none-from-being-called)
  ;; an error in one function waiting for a job leaves the others called, those of the job and those of the jobs
  ;; that ended with it
  (flet ((job (go-on)
           (let ((job (tuatara.defaults::work-later nil "waiting" (lambda () (sb-thread:wait-on-semaphore go-on))
                                                    #'identity)))
             (true (tuatara.runtime:wait-until (lambda () (tuatara.runtime::job-working-p job)) 10) "its work begun")
             job)))
    (let* ((said '()) (go-on (sb-thread:make-semaphore)) (job (job go-on)))
      (tuatara.runtime:when-job-taken-in job (lambda () (push :first said)))
      (tuatara.runtime:when-job-taken-in job (lambda () (error "an ending that fails")))
      (sb-thread:signal-semaphore go-on)
      (true (tuatara.runtime:wait-until (lambda () (not (tuatara.runtime::job-working-p job))) 10))
      (finish (tuatara.runtime:take-in-jobs (lambda (other) (eq other job))))
      (is equal '(:first) said "the other function of the same job"))
    (let* ((said '()) (go-on (sb-thread:make-semaphore)) (jobs (loop repeat 3 collect (job go-on))))
      (loop for job in jobs for i from 0
            do (let ((i i))
                 (tuatara.runtime:when-job-taken-in job (lambda () (push i said) (error "an ending that fails"))))
               (tuatara.runtime:forget-job job))
      (sb-thread:signal-semaphore go-on 3)
      (true (tuatara.runtime:wait-until (lambda () (notany #'tuatara.runtime::job-working-p jobs)) 10))
      (finish (tuatara.runtime:take-in-jobs (constantly nil)))
      (is equal '(0 1 2) (sort said #'<) "every forgotten job's"))))

(define-test (job-endings failing-ending-is-said)
  ;; an error in a function waiting for a job is said where it is seen, once for each, and is in the debug log
  ;; with the calls under way
  (let* ((said '()) (log '()) (go-on (sb-thread:make-semaphore))
         (job (tuatara.defaults::work-later nil "waiting" (lambda () (sb-thread:wait-on-semaphore go-on)) #'identity)))
    (tuatara.runtime:when-job-taken-in job (lambda () (error "the second fails")))
    (tuatara.runtime:when-job-taken-in job (lambda () (tuatara.runtime:refuse "the first is refused")))
    (sb-thread:signal-semaphore go-on)
    (isnt eq :running (wait-for-status (lambda () (tuatara.runtime:job-status job))))
    (sb-int:encapsulate 'tuatara.runtime::report-error 'noting
                        (lambda (original control arguments condition)
                          (declare (ignore original))
                          (push (list (apply #'format nil control arguments) (princ-to-string condition)) log)))
    (unwind-protect
         (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.runtime:host-say-problem
                                                            (lambda (text) (push text said))))
               (tuatara.runtime:*debug-on* t))
           (tuatara.runtime:take-in-jobs (lambda (other) (eq other job))))
      (sb-int:unencapsulate 'tuatara.runtime::report-error 'noting))
    (is = 2 (length said))
    (is equal "the first is refused" (second said))
    (true (search "the second fails" (first said)) "~a" said)
    (true (find "the second fails" log :key #'second :test #'equal) "~a" log)))

(define-test (job-endings forgotten-running-job-ends-its-waiting-once-ended)
  ;; a job forgotten while it runs calls what waits for it only once it has ended, and a function given meanwhile
  ;; waits too
  (let* ((go-on (list nil)) (said '()) (begun (list nil))
         (job (tuatara.defaults::work-later nil "waiting"
                                            (lambda ()
                                              (setf (car begun) t)
                                              (loop until (car go-on) do (sleep 0.01))
                                              :done)
                                            (lambda (result) (push result said)))))
    (tuatara.runtime:when-job-taken-in job (lambda () (push :first said)))
    (true (tuatara.runtime:wait-until (lambda () (car begun)) 10) "its work begun")
    (tuatara.runtime:forget-job job)
    (tuatara.runtime:when-job-taken-in job (lambda () (push :later said)))
    (is equal '() said "not while it runs")
    (setf (car go-on) t)
    (is eq :done (wait-for-status (lambda () (tuatara.runtime:job-status job))))
    (tuatara.runtime:take-in-jobs (constantly nil))
    (is equal '(:first :later) said)))

(define-test (job-endings forgotten-running-jobs-cost-nothing-to-look-at)
  ;; while no forgotten job has ended, looking for those that have makes nothing
  ;; (the jobs wait blocked, making nothing meanwhile, since every thread's garbage is counted)
  (let* ((go-on (sb-thread:make-semaphore))
         (begun (list 0))
         (jobs (loop repeat 50
                     collect (tuatara.defaults::work-later nil "waiting"
                                                           (lambda ()
                                                             (sb-ext:atomic-incf (car begun))
                                                             (sb-thread:wait-on-semaphore go-on))
                                                           (lambda (result) (declare (ignore result)))))))
    (unwind-protect
         (progn
           ;; forgotten once their work has begun: a job forgotten before is let go at once
           (true (tuatara.runtime:wait-until (lambda () (= (car begun) 50)) 10))
           (mapc #'tuatara.runtime:forget-job jobs)
           (tuatara.runtime::end-forgotten-jobs)
           (let ((before (bytes-consed)))
             ;; the count is taken a region at a time: far below the 32 MB two lists a call would make
             (dotimes (i 20000) (tuatara.runtime::end-forgotten-jobs))
             (true (< (- (bytes-consed) before) (* 8 1024 1024)))))
      (sb-thread:signal-semaphore go-on 50)
      (dolist (job jobs) (sb-thread:join-thread (tuatara.runtime:job-thread job) :default nil))
      (tuatara.runtime::end-forgotten-jobs))))

(define-test (job-endings forgotten-job-ends-its-waiting)
  ;; a job forgotten, never to be taken in, still lets go of what was waiting for it to end
  (let* ((go-on (list nil)) (said '())
         (job (tuatara.defaults::work-later nil "waiting" (lambda () (loop until (car go-on) do (sleep 0.01)) :done)
                                            (lambda (result) (push result said)))))
    (tuatara.runtime:when-job-taken-in job (lambda () (push :ended said)))
    (setf (car go-on) t)
    (is eq :done (wait-for-status (lambda () (tuatara.runtime:job-status job))))
    (tuatara.runtime:forget-job job)
    (is equal '(:ended) said)
    (tuatara.runtime:take-in-jobs (lambda (other) (eq other job)))
    (is equal '(:ended) said "never taken in after")))

(define-test (job-endings waiting-for-a-save-can-be-stopped)
  ;; a save that does not end (a file system that does not answer): C-g stops the waiting,
  ;; the exit or kill not done, the editor never frozen
  (let* ((thread (sb-thread:make-thread (lambda () (sleep 30)) :name "a save that hangs"))
         (result :not-asked))
    (unwind-protect
         (let ((f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 8)))
           ;; keys queued count as pressed while the editor waits
           (setf (tuatara.frontend.fake:fake-pending f) (lambda (f) (tuatara.frontend.fake::fake-events f)))
           (let ((old (tuatara.buffer:find-buffer "*scratch*"))) (when old (tuatara.buffer:kill-buffer old)))
           (tuatara.buffer:make-buffer "*scratch*" :text "")
           (tuatara.frontend.fake:fake-queue-event
            f (lambda ()
                (let ((job (tuatara.io::%make-save-job :buffer
                                                       (tuatara.buffer:find-buffer "*scratch*")
                                                       :thread thread)))
                  (setf result (tuatara.defaults::wait-for-saves (list job))))))
           (tuatara.frontend.fake:fake-queue-keys f "C-g")
           (let ((start (get-internal-real-time)))
             (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                           :buffer (tuatara.buffer:find-buffer "*scratch*"))
             (is eq nil result)
             ;; well before the save would have ended
             ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
             (true (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second)))
             (true (tuatara.frontend.fake:fake-frame-showing f "Waiting for *scratch* to be saved"))))
      (ignore-errors (sb-thread:terminate-thread thread)))))

(define-test (job-endings stopped-program-killed-when-it-will-not-end)
  ;; a job's program that will not end when asked is killed once the grace has passed
  (let ((job (tuatara.defaults::make-vc-job nil 0))
        (sh (tuatara.io:find-program "sh"))
        (tuatara.io::*program-end-grace* 1))
    (true (tuatara.io:call-with-program (list sh "-c" "trap '' TERM; sleep 30; :")
                                        (lambda (process)
                                          ;; the trap set before TERM is sent
                                          (sleep 0.3)
                                          (tuatara.runtime:job-stop job)
                                          (tuatara.runtime:wait-until
                                           (lambda () (not (sb-ext:process-alive-p process)))
                                           (+ tuatara.io::*program-end-grace* 5)))
                                        :job job))))
