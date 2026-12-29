;;;; test/pool.lisp --- The worker pool.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test pool
  :description "The worker pool runs tasks in parallel, keeps result order, re-signals errors, and allows nesting.")

(define-test (pool basics)
  (is equalp #() (tuatara.runtime:run-tasks #()))
  (is equalp #(1) (tuatara.runtime:run-tasks (vector (lambda () 1))))
  (let ((tasks (coerce (loop for i below 200 collect (let ((i i)) (lambda () (* i i)))) 'simple-vector)))
    (is equalp (coerce (loop for i below 200 collect (* i i)) 'simple-vector) (tuatara.runtime:run-tasks tasks))
    (is equalp
        (coerce (loop for i below 200 collect (* i i)) 'simple-vector)
        (tuatara.runtime:run-tasks tasks :parallelism 1)))
  ;; tasks really run on more than one thread
  (let* ((threads (tuatara.runtime:run-tasks (coerce (loop repeat 64 collect (lambda () (sleep 0.005) sb-thread:*current-thread*)) 'simple-vector))))
    (true (> (length (remove-duplicates (coerce threads 'list))) 1)))
  ;; an error in one task is signalled once all have run
  (fail (tuatara.runtime:run-tasks (vector (lambda () 1) (lambda () (error "boom")) (lambda () 3))))
  ;; and the others' results let go first (a run's open file, say)
  (let ((discarded '()))
    (fail (tuatara.runtime:run-tasks (vector (lambda () 1) (lambda () (error "boom")) (lambda () 3))
                                     :discard (lambda (result) (push result discarded))))
    (is equal '(1 3) (sort discarded #'<)))
  ;; nesting: tasks that run their own parallel batches finish even when every worker is busy
  (let ((outer (coerce (loop for i below (* 2 (tuatara.runtime:cpu-count))
                             collect (let ((i i))
                                       (lambda ()
                                         (reduce #'+ (tuatara.runtime:run-tasks
                                                      (coerce (loop for j below 8 collect (let ((j j)) (lambda () (+ i j)))) 'simple-vector))))))
                       'simple-vector)))
    (is equalp (coerce (loop for i below (* 2 (tuatara.runtime:cpu-count)) collect (+ (* 8 i) 28)) 'simple-vector)
        (tuatara.runtime:run-tasks outer))))

(define-test (pool waiting-with-a-limit)
  (let ((mutex (sb-thread:make-mutex :name "test")) (queue (sb-thread:make-waitqueue :name "test")))
    ;; the time runs out: false, and the mutex held again
    (sb-thread:with-mutex (mutex)
      (false (tuatara.runtime:wait-on queue mutex 0.001))
      (true (sb-thread:holding-mutex-p mutex)))
    ;; many short waits in a row never lose it
    (sb-thread:with-mutex (mutex)
      (true (loop repeat 500
                  always (progn (tuatara.runtime:wait-on queue mutex 0.0001)
                                (sb-thread:holding-mutex-p mutex)))))
    ;; woken by another thread: true, the mutex held
    (let ((flag nil))
      (sb-thread:with-mutex (mutex)
        (sb-thread:make-thread (lambda ()
                                 (sleep 0.05)
                                 (sb-thread:with-mutex (mutex)
                                   (setf flag t)
                                   (sb-thread:condition-notify queue))))
        (loop until flag do (tuatara.runtime:wait-on queue mutex 2))
        (true flag)
        (true (sb-thread:holding-mutex-p mutex))))))

(define-test (pool serious-conditions-end-the-batch)
  ;; a task failing with more than an error (a lack of memory, say) still ends its batch: the
  ;; condition is told where the tasks are waited for, and nothing waits for ever
  (is eq
      :caught (handler-case (tuatara.runtime:run-tasks (vector (lambda () 1)
                                                               (lambda () (error 'storage-condition))
                                                               (lambda () 3)))
                (storage-condition () :caught))))

(define-test (pool leaves-room)
  ;; the workers are nine in ten of the processors, at least one: work in the
  ;; background leaves the editor's thread room
  (is = (max 1 (floor (* 9 (tuatara.runtime:cpu-count)) 10)) (tuatara.runtime::pool-size (tuatara.runtime::ensure-pool))))

(define-test (pool batch-leaves-room)
  ;; one batch runs on no more threads than the pool has workers, the calling thread among them,
  ;; so that a batch asked for by a job in the background leaves the editor's thread a processor
  (let* ((lock (sb-thread:make-mutex :name "threads seen"))
         (seen '()))
    (tuatara.runtime:run-tasks (coerce (loop repeat 64
                                             collect (lambda ()
                                                       (sb-thread:with-mutex (lock)
                                                         (pushnew sb-thread:*current-thread* seen))
                                                       (sleep 0.02)))
                                       'vector))
    (true (<= (length seen) (tuatara.runtime::worker-count))
          "~d threads for ~d workers" (length seen) (tuatara.runtime::worker-count))))

(define-test (pool stoppable-work)
  ;; a call that never looks whether to stop is cut short once its work is stopped, on the
  ;; pool's workers as on the thread that runs the work
  (let ((cancel (list nil)) (start (get-internal-real-time)))
    (sb-thread:make-thread (lambda () (sleep 0.1) (tuatara.runtime:stop-work cancel)) :name "tuatara test stopper")
    (multiple-value-bind (value reason)
        (tuatara.runtime:stoppable-work (cancel)
          (tuatara.runtime:run-tasks (vector (lambda () (tuatara.runtime:stoppable (loop)))
                                             (lambda () (tuatara.runtime:stoppable (loop))))
                                     :parallelism 2)
          :finished)
      (false value)
      (is eq t reason))
    ;; a hang guard, not a budget: on the coarse clock so that it fails wherever it runs
    (true (< (- (get-internal-real-time) start) (* internal-time-units-per-second (machine-slowdown)))))
  ;; work given seconds is cut short as slow when one call runs longer
  (multiple-value-bind (value reason)
      (tuatara.runtime:stoppable-work ((list nil) :slow 1/20)
        (tuatara.runtime:stoppable (loop))
        :finished)
    (false value)
    (is eq :slow reason))
  ;; and else gives what it made, however long it took between its calls
  (is eq :finished (tuatara.runtime:stoppable-work ((list nil) :slow 1/20)
                     (dotimes (i 4) (tuatara.runtime:stoppable (sleep 0.01)))
                     :finished)))

;; A stoppable call that runs out of control stack ends as an error told in words, as often as it happens on one
;; thread, and on the pool's workers; work given seconds for its calls ends as slow.
(define-test (pool too-deep-told-each-time)
  (labels ((deep (n) (1+ (the fixnum (deep (1+ n)))))
           (outcome (function)
             (handler-case (progn (funcall function) :nothing)
               (error (condition) (princ-to-string condition))
               (storage-condition () :not-an-error))))
    (let ((told "the pattern is too deep for this text"))
      (is equal (list told told told :nothing told)
          (append (loop repeat 3 collect (outcome (lambda () (tuatara.runtime:stoppable (deep 0)))))
                  (list (outcome (lambda () (tuatara.runtime:stoppable 1)))
                        (outcome (lambda () (tuatara.runtime:stoppable (deep 0)))))))
      (dotimes (i 3)
        (is equal told (outcome (lambda ()
                                  (tuatara.runtime:run-tasks
                                   (coerce (loop repeat 6 collect (lambda () (tuatara.runtime:stoppable (deep 0))))
                                           'vector)
                                   :parallelism 3)))))
      (is equal '(nil :slow) (handler-case (multiple-value-list
                                            (tuatara.runtime:stoppable-work ((list nil) :slow 10)
                                              (tuatara.runtime:stoppable (deep 0))
                                              :finished))
                               (storage-condition () :not-an-error))))))

(define-test (pool stopped-work-lets-go-of-results)
  ;; what the tasks finished before the work was stopped is let go of, as when one errs
  (let ((cancel (list nil)) (discarded '()))
    (tuatara.runtime:stoppable-work (cancel)
      (tuatara.runtime:run-tasks (vector (lambda () 1) (lambda () 2)
                                         (lambda () (sleep 0.2) (tuatara.runtime:stop-work cancel)
                                           (tuatara.runtime:stoppable (loop (sleep 0.01)))))
                                 :parallelism 3 :discard (lambda (result) (push result discarded))))
    (is equal '(1 2) (sort discarded #'<))))

(defun thread-wakings (thread)
  "How many times THREAD has given up the processor of its own accord (waiting or
asleep), as Linux counts it."
  (with-open-file (in (format nil "/proc/self/task/~d/status" (sb-thread::thread-os-tid thread)))
    (loop for line = (read-line in nil)
          while line
          when (eql 0 (search "voluntary_ctxt_switches:" line))
            return (parse-integer line :start (1+ (position #\: line))))))

(define-test (pool watch-asleep-while-a-prompt-waits)
  ;; a prompt reads its keys inside the work of the key that opened it, which is given
  ;; seconds; with no stoppable call under way the watching thread waits, never waking
  (let ((wakings nil))
    (run-keys (list "M-x" :wait
                    (lambda ()
                      (sleep 0.1)
                      (let* ((watch tuatara.runtime::**stop-watch**)
                             (before (thread-wakings watch)))
                        (sleep 0.5)
                        (setf wakings (- (thread-wakings watch) before))))
                    "C-g"))
    (true (< wakings 3))))

(define-test (pool watch-told-once-per-wait)
  ;; while the watching thread is held up between its waits, many short stoppable calls of
  ;; work given seconds tell it of themselves at most once each time it begins to wait
  (let ((told nil))
    (tuatara.runtime:stoppable-work ((list nil) :slow 10)
      (tuatara.runtime:stoppable nil)
      (sb-thread:with-mutex (tuatara.runtime::**stop-lock**)
        (dotimes (i 2000)
          (tuatara.runtime:stoppable (loop repeat 2000 sum i)))
        (setf told (sb-thread:semaphore-count tuatara.runtime::**stop-watch-wake**))))
    (true (< told 4) "the watching thread was told ~d times" told)))

(define-test (pool watch-wakes-after-a-call-it-missed)
  ;; a short call that begins and ends as the watching thread starts its look, its wake-up taken
  ;; by the watch emptying its wakes, still leaves the watch woken by the next call: a slow one
  ;; after it is cut short
  (let ((watch-start nil) (played (list nil)))
    (tuatara.runtime:stoppable-work ((list nil) :slow 1/20)
      (tuatara.runtime:stoppable nil))
    (setf watch-start tuatara.runtime::**stop-watch**)
    (sb-int:encapsulate 'sb-thread:try-semaphore 'call-missed
                        (lambda (function semaphore &rest arguments)
                          (when (and (eq sb-thread:*current-thread* watch-start)
                                     (eq semaphore tuatara.runtime::**stop-watch-wake**)
                                     (null (car played)))
                            (setf (car played) t)
                            ;; what a short call does as it begins
                            (when (sb-ext:compare-and-swap (symbol-value 'tuatara.runtime::**stop-watch-waiting**)
                                                           t nil)
                              (sb-thread:signal-semaphore semaphore)))
                          (apply function semaphore arguments)))
    (unwind-protect
         (multiple-value-bind (value reason)
             (tuatara.runtime:stoppable-work ((list nil) :slow 1/20)
               ;; wakes the watch, which then looks
               (tuatara.runtime:stoppable nil)
               (loop repeat 200 until (car played) do (sleep 0.01))
               ;; the watch asleep again before the slow call
               (sleep 0.2)
               (let ((deadline (+ (get-internal-real-time) (* 3 internal-time-units-per-second))))
                 (tuatara.runtime:stoppable (loop until (> (get-internal-real-time) deadline))))
               :finished)
           (true (car played) "the short call was played")
           (false value)
           (is eq :slow reason))
      (sb-int:unencapsulate 'sb-thread:try-semaphore 'call-missed))))

(define-test (pool stopped-call-left-once)
  ;; a stoppable call cut short goes on leaving with its own clean-up done to the end, though
  ;; it is interrupted again on the way out, as the watch interrupts a thread still in a
  ;; call of stopped work
  (let* ((cancel (list nil))
         (cleaned (list nil))
         (worker (sb-thread:make-thread (lambda ()
                                          (tuatara.runtime:stoppable-work (cancel)
                                            (tuatara.runtime:stoppable
                                              (unwind-protect (loop)
                                                (sleep 0.2)
                                                (setf (car cleaned) t)))))
                                        :name "tuatara test worker")))
    (sleep 0.05)
    (tuatara.runtime:stop-work cancel)
    (sb-thread:join-thread worker :default nil :timeout 10)
    (true (car cleaned))))

(define-test (pool nested-work-stopped-each-in-turn)
  ;; work begun inside a stoppable call of other work, and stopped, leaves the other work
  ;; stoppable: stopping it afterwards still cuts its call short
  (let* ((outer (list nil))
         (inner (list nil))
         (between (list nil))
         (worker (sb-thread:make-thread (lambda ()
                                          (tuatara.runtime:stoppable-work (outer)
                                            (tuatara.runtime:stoppable
                                              (tuatara.runtime:stoppable-work (inner)
                                                (tuatara.runtime:stoppable (loop)))
                                              (setf (car between) t)
                                              (loop))))
                                        :name "tuatara test worker")))
    (sleep 0.05)
    (tuatara.runtime:stop-work inner)
    (true (loop repeat 500 thereis (car between) do (sleep 0.01)))
    (tuatara.runtime:stop-work outer)
    (let ((left (sb-thread:join-thread worker :default :running :timeout 2)))
      (when (eq :running left)
        (sb-thread:terminate-thread worker))
      (false (eq :running left)))))

(defun thread-niceness ()
  "The calling thread's standing for the processor, as nice counts it."
  (let ((stat (uiop:read-file-string "/proc/thread-self/stat")))
    (parse-integer (nth 17 (uiop:split-string (subseq stat (1+ (position #\) stat :from-end t))) :separator " ")))))

(define-test (pool stopped-work-passes-over-the-rest)
  ;; work stopped by its first task passes over the tasks left at once, well under a
  ;; microsecond each: a stopped search of a large text gives the editor back however many
  ;; pieces it was cut into
  (flet ((seconds (n)
           (let* ((cancel (list nil))
                  (ran (list 0))
                  (tasks (coerce (loop for i below n
                                       collect (let ((i i))
                                                 (lambda ()
                                                   (sb-ext:atomic-incf (car ran))
                                                   (when (zerop i) (tuatara.runtime:stop-work cancel))
                                                   i)))
                                 'simple-vector))
                  (start (monotonic-seconds)))
             (multiple-value-bind (results stopped)
                 (tuatara.runtime:stoppable-work (cancel) (tuatara.runtime:run-tasks tasks))
               (false results)
               (true stopped))
             (true (< (car ran) n))
             (- (monotonic-seconds) start))))
    (seconds 1000)
    (let ((many (seconds 80000)))
      (true (< many (* 80000 1/1000000)) "80,000 tasks ~,4f s" many))))

(define-test (pool background-stands-below)
  ;; work in the background stands below the thread that starts it for the
  ;; processor, the programs it starts too, so that the editor's thread is
  ;; given the processor first; a thread whose work is looked at as it comes
  ;; (a terminal's output) stands as high
  (let* ((here (thread-niceness))
         (below (min 19 (+ here tuatara.runtime::*background-niceness*))))
    (flet ((in-thread (function &rest keys)
             (sb-thread:join-thread (apply #'tuatara.runtime:make-guarded-thread function :name "niceness" keys))))
      (is = below (in-thread #'thread-niceness))
      (is = here (in-thread #'thread-niceness :niceness 0))
      ;; a program a background thread starts
      (is = below (in-thread (lambda ()
                               (parse-integer (uiop:run-program '("sh" "-c" "cut -d' ' -f19 /proc/self/stat")
                                                                :output '(:string :stripped t)))))))
    ;; the pool's workers; the calling thread, which works too, as it was
    (let ((seen (remove-duplicates
                 (coerce (tuatara.runtime:run-tasks (coerce (loop repeat 16 collect (lambda () (sleep 0.05) (thread-niceness))) 'vector)
                                                    :parallelism 8)
                         'list))))
      (true (member below seen) "no worker below: ~a" seen)
      (true (subsetp seen (list here below)) "~a" seen))))

(define-test (pool background-stands-below-editor-alone)
  ;; a thread made by a background thread stands as far below the editor as
  ;; one the editor makes, not further: shared threads (the pool's workers)
  ;; stand the same whoever makes them first
  (let* ((here (thread-niceness))
         (below (min 19 (+ here tuatara.runtime::*background-niceness*))))
    (flet ((in-thread (function)
             (sb-thread:join-thread (tuatara.runtime:make-guarded-thread function :name "niceness"))))
      (is = below (in-thread (lambda () (in-thread #'thread-niceness)))))))

(define-test (pool source-tree-not-kept)
  ;; a saved program keeps no source tree of the machine it was built on, and
  ;; finds its own from where it stands: the tree whose build/ it is in, else
  ;; its own directory
  (true (member 'tuatara.runtime::forget-source-tree sb-ext:*save-hooks*))
  (true (member 'tuatara.runtime::find-source-tree sb-ext:*init-hooks*))
  (let ((tuatara.runtime:*source-tree* tuatara.runtime:*source-tree*))
    (tuatara.runtime::forget-source-tree)
    (false tuatara.runtime:*source-tree*)
    (true (tuatara.runtime:resource-directories "grammars/" "build/grammars/") "beside the program alone"))
  (let* ((dir (uiop:ensure-directory-pathname (format nil "/tmp/tuatara-source-tree-~d/" (sb-posix:getpid))))
         (tree (ensure-directories-exist (merge-pathnames "tree/build/" dir)))
         (release (ensure-directories-exist (merge-pathnames "release/" dir))))
    (unwind-protect
         (progn
           (alexandria:write-string-into-file "" (merge-pathnames "tree/tuatara.asd" dir))
           (is equal (namestring (merge-pathnames "tree/" dir))
               (namestring (tuatara.runtime::program-source-tree (merge-pathnames "tuatara" tree))))
           (is equal (namestring release)
               (namestring (tuatara.runtime::program-source-tree (merge-pathnames "tuatara" release)))))
      (uiop:delete-directory-tree dir :validate (lambda (p) (search "/tuatara-source-tree-" (namestring p)))))))

(define-test (pool processors-allowed)
  ;; the processors counted are those the thread may run on, as a container or taskset leaves
  ;; them: a thread let run on one processor alone counts one
  (let ((counted nil))
    (sb-thread:join-thread
     (sb-thread:make-thread
      (lambda ()
        (sb-alien:with-alien ((mask (array (sb-alien:unsigned 8) 128)))
          (dotimes (i 128) (setf (sb-alien:deref mask i) 0))
          (setf (sb-alien:deref mask 0) 1)
          (when (zerop (sb-alien:alien-funcall
                        (sb-alien:extern-alien "sched_setaffinity"
                                               (function sb-alien:int sb-alien:int sb-alien:unsigned-long
                                                         (* (array (sb-alien:unsigned 8) 128))))
                        0 128 (sb-alien:addr mask)))
            (setf counted (tuatara.runtime::count-processors)))))))
    (is eql 1 counted)))

(define-test (pool watch-told-seldom-by-short-calls)
  ;; work given seconds that makes many short stoppable calls, a little work between them, tells
  ;; the watching thread of itself about once for each few milliseconds, not for each call
  (let ((told 0))
    (tuatara.runtime:stoppable-work ((list nil) :slow 10)
      (tuatara.runtime:stoppable nil))
    (sb-int:encapsulate 'sb-thread:signal-semaphore 'told
                        (lambda (function semaphore &rest arguments)
                          (when (eq semaphore tuatara.runtime::**stop-watch-wake**)
                            (incf told))
                          (apply function semaphore arguments)))
    (unwind-protect
         (tuatara.runtime:stoppable-work ((list nil) :slow 10)
           (dotimes (i 5000)
             (tuatara.runtime:stoppable (loop repeat 200 sum i))
             (loop repeat 40000 sum i)))
      (sb-int:unencapsulate 'sb-thread:signal-semaphore 'told))
    (true (< 0 told 500) "the watching thread was told ~d times" told)))

(define-test (pool inner-work-left-whole-when-outer-stopped)
  ;; stoppable work begun inside a stoppable call of other work, the other work stopped: the inner
  ;; work's leaving is never cut short by the interrupts that stop the outer, its entry gone
  (let* ((outer (list nil)) (inner (list nil)) (ready (sb-thread:make-semaphore))
         (thread (sb-thread:make-thread
                  (lambda ()
                    (tuatara.runtime:stoppable-work (outer)
                      (tuatara.runtime:stoppable
                        (tuatara.runtime:stoppable-work (inner)
                          (sb-thread:signal-semaphore ready)
                          (tuatara.runtime:stoppable (sleep 10))))))
                  :name "tuatara test nested work")))
    (sb-thread:wait-on-semaphore ready)
    (sleep 0.05)
    ;; the inner work's leaving waits for the lock while the outer is stopped and the thread
    ;; interrupted a second time, as the watch does
    (sb-thread:with-mutex (tuatara.runtime::**stop-lock**)
      (setf (car outer) t)
      (sb-thread:interrupt-thread thread #'tuatara.runtime::stop-stoppable-call)
      (sleep 0.1)
      (sb-thread:interrupt-thread thread #'tuatara.runtime::stop-stoppable-call)
      (sleep 0.1))
    (sb-thread:join-thread thread :default nil :timeout 5)
    (false (sb-thread:thread-alive-p thread))
    (sb-thread:with-mutex (tuatara.runtime::**stop-lock**)
      (false (gethash inner tuatara.runtime::**stop-entries**) "the inner work's entry is gone")
      (false (gethash outer tuatara.runtime::**stop-entries**) "the outer work's entry is gone"))))

(defun tasks-on-workers (function)
  "What FUNCTION, of no arguments, returned in tasks run on the pool's own threads,
none where the calling thread ran them all."
  (let ((here sb-thread:*current-thread*))
    (loop for (thread . value) across (tuatara.runtime:run-tasks
                                       (coerce (loop repeat 64
                                                     collect (lambda ()
                                                               (sleep 0.005)
                                                               (cons sb-thread:*current-thread* (funcall function))))
                                               'simple-vector))
          unless (eq thread here) collect value)))

(define-test (pool tasks-hold-the-secret-at-hand)
  ;; a task run by a worker works with the secret at hand where it was handed over, and the worker with none after,
  ;; though the pool was made while there was one
  (let ((tuatara.runtime::*pool* nil))
    (flet ((secrets () (remove-duplicates (tasks-on-workers (lambda () tuatara.runtime:*secret-at-hand*)))))
      (unwind-protect
           (progn
             (let ((tuatara.runtime:*secret-at-hand* t)) (is equal '(t) (secrets)))
             (is equal '(nil) (secrets)))
        (when tuatara.runtime::*pool*
          (mapc #'sb-thread:terminate-thread (tuatara.runtime::pool-threads tuatara.runtime::*pool*)))))))

(define-test (pool tasks-let-go-once-run)
  ;; an idle worker keeps the last batch it helped with, but not its tasks nor what they were given
  (let ((batch (tuatara.runtime::make-batch (vector (lambda () 1) (lambda () (error "boom"))))))
    (tuatara.runtime::work-on batch)
    (true (sb-thread:wait-on-semaphore (tuatara.runtime::batch-done batch) :timeout 5))
    (is equalp #() (tuatara.runtime::batch-tasks batch))
    (is = 1 (aref (tuatara.runtime::batch-results batch) 0))
    (true (typep (aref (tuatara.runtime::batch-errors batch) 1) 'error))
    ;; a worker coming late finds nothing to do
    (tuatara.runtime::work-on batch)
    (is = 0 (sb-thread:semaphore-count (tuatara.runtime::batch-done batch)))))

(define-test (pool idle-workers-keep-nothing-of-a-task)
  ;; what tasks were given is garbage once they have run, though the workers that ran them only wait
  (let ((pool nil) (given '()))
    (flet ((hand-over ()
             ;; on a thread of its own, whose stack goes with it
             (let ((tuatara.runtime::*pool* nil))
               (loop repeat 20
                     do (let ((thing (make-array 100 :initial-element 0)))
                          (push (sb-ext:make-weak-pointer thing) given)
                          (tuatara.runtime:run-tasks
                           (coerce (loop repeat 16 collect (lambda () (sleep 0.001) (incf (aref thing 0)) nil))
                                   'simple-vector))))
               (setf pool tuatara.runtime::*pool*)
               nil)))
      (unwind-protect
           (progn
             (sb-thread:join-thread (sb-thread:make-thread #'hand-over))
             (true pool)
             (true (wait-until (lambda ()
                                 (sb-ext:gc :full t)
                                 (notany #'sb-ext:weak-pointer-value given))
                               10)
                   "~d of ~d kept" (count-if #'sb-ext:weak-pointer-value given) (length given)))
        (when pool (mapc #'sb-thread:terminate-thread (tuatara.runtime::pool-threads pool)))))))
