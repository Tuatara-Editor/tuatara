;;;; src/runtime/pool.lisp --- The worker pool: long-lived threads for parallel work.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Work that splits into independent pieces (indexing a mapped file, finding
;;;; every match, later parsing and scanning) runs on a pool of threads made
;;;; once and kept, instead of threads made and joined per call: creating and
;;;; joining 32 threads costs milliseconds and makes timings wander.
;;;;
;;;; A batch of tasks is offered to as many workers as it can use; the calling
;;;; thread works on the batch too and waits only for pieces already started
;;;; elsewhere. So a task may itself run a parallel batch without deadlock:
;;;; even with every worker busy, the caller finishes its own batch alone.
;;;; Workers never touch editor state.

(in-package #:tuatara.runtime)

(defun wait-on (waitqueue mutex seconds)
  "Wait on WAITQUEUE at most SECONDS, MUTEX held before and after, as
SB-THREAD:CONDITION-WAIT does, except that MUTEX is held again even when the
time runs out (CONDITION-WAIT then returns without it, and a loop around it
would wait again, or read and write, without the lock). True when woken."
  (or (sb-thread:condition-wait waitqueue mutex :timeout seconds)
      (progn (unless (sb-thread:holding-mutex-p mutex)
               (sb-thread:grab-mutex mutex))
             nil)))

(defun wait-on-until (waitqueue mutex done-p seconds)
  "Wait on WAITQUEUE, MUTEX held before and after (WAIT-ON), until DONE-P, a
function called with MUTEX held, returns true or SECONDS have passed (NIL: as
long as it takes). Returns what DONE-P last returned."
  (let ((deadline (and seconds (deadline-in seconds))))
    (loop
      (let ((done (funcall done-p)))
        (when done (return done))
        (let ((left (and deadline (seconds-left deadline))))
          (when (and left (<= left 0)) (return nil))
          (wait-on waitqueue mutex left))))))

(sb-ext:defglobal **cpu-count** nil
  "The number of processors Tuatara may run on, once asked (CPU-COUNT).")

(defun forget-cpu-count ()
  "Have the processors counted again when next asked, as for a program saved
to run on another machine."
  (setf **cpu-count** nil))

(pushnew 'forget-cpu-count sb-ext:*save-hooks*)

(defun count-processors ()
  "Count the processors the calling thread may run on, asking the system: those
its affinity allows, as a container or taskset leaves them, else those online,
or 4 if neither can be told."
  (handler-case
      (let ((allowed (sb-alien:with-alien ((mask (array (sb-alien:unsigned 8) 128)))
                       (when (zerop (%sched-getaffinity 0 128 (sb-alien:alien-sap mask)))
                         (loop for i below 128 sum (logcount (sb-alien:deref mask i))))))
            (online (%sysconf 84)))     ; _SC_NPROCESSORS_ONLN on Linux
        (cond ((and allowed (plusp allowed)) allowed)
              ((plusp online) online)
              (t 4)))
    (error (e)
      (when *debug-on* (report-error "counting the processors" '() e))
      4)))

(defun cpu-count ()
  "Number of processors Tuatara may run on (COUNT-PROCESSORS), asked of the
system once: each batch of work run in parallel asks."
  (or **cpu-count** (setf **cpu-count** (count-processors))))

(defun worker-count ()
  "How many worker threads the pool runs: nine in ten of the processors,
rounded down, at least one. One batch of work (RUN-TASKS) runs on no more
threads than that, the thread that asks for it among them, so that work in
the background (counting a file's lines, searching) always leaves the
editor's own thread room to answer keys, on a machine with few processors as
on one with many."
  (max 1 (floor (* 9 (cpu-count)) 10)))

(define-record (batch (:constructor make-batch (tasks &aux (results (make-array (length tasks) :initial-element nil))
                                                      (errors (make-array (length tasks) :initial-element nil))
                                                      (remaining (list (length tasks)))))
                     (:copier nil))
  "A set of TASKS (thunks) being run: RESULTS and ERRORS by task index, NEXT
the index the next worker takes, REMAINING the tasks not yet finished, and
DONE, signalled when REMAINING reaches zero."
  (tasks #() :type simple-vector :documentation "The thunks of the batch; none once all have run.")
  (results #() :type simple-vector :documentation "The results of the batch's tasks, by index.")
  (errors #() :type simple-vector :documentation "The errors the batch's tasks signalled, by index, or NIL.")
  (next (list 0) :read-only t :documentation "A cons whose car is the index of the next task to take.")
  (remaining (list 0) :read-only t :documentation "A cons whose car counts the tasks not yet finished.")
  (done (sb-thread:make-semaphore :count 0) :read-only t
        :documentation "The semaphore signalled when the last task finishes."))

(setf (documentation 'make-batch 'function) "Return a batch for TASKS, a simple-vector of thunks.")

(define-record (pool (:constructor %make-pool (size)) (:copier nil))
  "The worker pool: SIZE threads waiting on MAILBOX for batches to help with."
  (size 1 :type fixnum :read-only t :documentation "How many worker threads the pool has.")
  (mailbox (sb-concurrency:make-mailbox :name "tuatara pool") :read-only t
           :documentation "Where batches wait for a free worker.")
  (threads '() :documentation "The pool's worker threads."))

(defvar *pool* nil
  "The worker pool, made on first use with as many workers as WORKER-COUNT says.")

(defvar *pool-lock* (sb-thread:make-mutex :name "tuatara pool creation")
  "Guards making the pool, so two threads asking at once make one.")

(defun work-on (batch)
  "Take tasks from BATCH until none are left, recording results and errors;
signal DONE when the last task of the batch finishes. The tasks are let go of
first: a worker with nothing more to do keeps its last batch in reach, and so
what the tasks were given."
  (let* ((tasks (batch-tasks batch)) (n (length tasks)))
    ;; ATOMIC-INCF returns the value before the increment: the index this worker takes
    (loop for i = (sb-ext:atomic-incf (car (batch-next batch)))
          while (< i n)
          do (unwind-protect
                  ;; a lack of memory too: the batch must end, and say so where it is waited for
                  (handler-case (setf (aref (batch-results batch) i) (funcall (aref tasks i)))
                    (serious-condition (e)
                      (make-room-after e)
                      (setf (aref (batch-errors batch) i) e)))
               ;; ATOMIC-DECF also returns the value before: 1 means this was the last task
               (when (= 1 (sb-ext:atomic-decf (car (batch-remaining batch))))
                 (setf (batch-tasks batch) #())
                 (sb-thread:signal-semaphore (batch-done batch)))))))

(defun worker-loop (pool)
  "What a pool thread does: wait for a batch, help with it, repeat. What a task
left on the thread's stack is wiped before the wait, or the garbage collector
would take it to be in use until a later task wrote over it."
  (loop
    (work-on (sb-concurrency:receive-message (pool-mailbox pool)))
    (sb-sys:scrub-control-stack)))

(defun ensure-pool ()
  "The worker pool, made with WORKER-COUNT threads the first time it is needed."
  (or *pool*
      (sb-thread:with-mutex (*pool-lock*)
        (or *pool*
            (let ((pool (%make-pool (worker-count))))
              (setf (pool-threads pool)
                    (loop for i below (pool-size pool)
                          collect (make-guarded-thread #'worker-loop :name (format nil "tuatara worker ~a" i)
                                                                     :arguments (list pool) :kept t)))
              (setf *pool* pool))))))

(defvar *task-wrappers* '()
  "Functions of a task (a function of no arguments), each called on the thread
calling RUN-TASKS with every one of its tasks and giving the function to run
in its place: the parts of the editor that keep something for the work under
way on that thread carry it to the tasks so.")

(defun wrap-tasks (tasks cut)
  "TASKS, a simple-vector of thunks, made ready to run for the work this
thread does (TASKS itself when nothing wraps them): each holds the secret at
hand here (*SECRET-AT-HAND*), is part of the same work (HOST-WORK-HERE), is
passed over once that work is stopped (*STOP-CELLS*, CUT's car then set), and
runs as *TASK-WRAPPERS* make it, they outermost, so that each wrapper runs for
every task, one passed over too."
  (let* ((cells *stop-cells*)
         (secret *secret-at-hand*)
         (work (host-work-here *host*))
         (tasks (if (or secret work)
                    (map 'simple-vector
                         (lambda (task)
                           (lambda ()
                             (let ((*secret-at-hand* secret) (*work-carried* work)) (funcall task))))
                         tasks)
                    tasks))
         (tasks (if cells
                    (map 'simple-vector
                         (lambda (task)
                           (lambda ()
                             (if (some #'car cells)
                                 ;; the work was stopped: the tasks left are passed over at once
                                 (progn (setf (car cut) t) nil)
                                 (let ((value nil))
                                   (unless (call-within-stop-cells cells (lambda () (setf value (funcall task))))
                                     (setf (car cut) t))
                                   value))))
                         tasks)
                    tasks)))
    (dolist (wrapper *task-wrappers* tasks)
      (setf tasks (map 'simple-vector wrapper tasks)))))

(defun run-tasks (tasks &key (parallelism (cpu-count)) discard)
  "Run TASKS, a simple-vector of thunks, in parallel on the worker pool and the
calling thread, at most PARALLELISM at a time, and return a simple-vector of
their results in order; no more than WORKER-COUNT threads run them, the
calling thread among them. An error in a task is signalled here once all tasks
have finished, DISCARD, when given, called first with each result of the
others, so that what they hold (an open file) is let go; so too when the work
is stopped part way. With one task, or
PARALLELISM 1, runs on the calling thread. The tasks are part of the work
the calling thread does (STOPPABLE-WORK): a stoppable call of theirs is cut
short when it is stopped, on every thread, the tasks not yet begun are passed
over, and the calling thread then leaves that work here. Each task, one
passed over too, is run as *TASK-WRAPPERS* make it."
  (let* ((n (length tasks))
         (helpers (min (1- n) (1- (max 1 parallelism))))
         ;; made before the tasks are wrapped, so that each wrapped task runs
         (pool (and (plusp n) (plusp helpers) (ensure-pool)))
         (cut (list nil))
         (batch (make-batch (wrap-tasks tasks cut))))
    (when (plusp n)
      (when pool
        (loop repeat (min helpers (1- (pool-size pool)))
              do (sb-concurrency:send-message (pool-mailbox pool) batch)))
      (work-on batch)
      ;; pieces taken by workers may still be running
      (sb-thread:wait-on-semaphore (batch-done batch)))
    (flet ((let-go ()
             (when discard
               (loop for result across (batch-results batch)
                     when result
                       do (ignoring-errors-reported ("letting go of what a task made") (funcall discard result))))))
      (let ((e (find-if #'identity (batch-errors batch))))
        (when e
          (let-go)
          (error e)))
      (when (car cut)
        (let-go)
        (check-stopped)))
    (batch-results batch)))
