;;;; src/runtime/threads.lisp --- Threads that never take the editor down, deadlines, and waiting for work to stop.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

;;; Deadlines

(defun deadline-in (seconds)
  "The internal real time SECONDS from now: a deadline for SECONDS-LEFT."
  (+ (get-internal-real-time) (round (* seconds internal-time-units-per-second))))

(defun seconds-left (deadline)
  "The seconds until DEADLINE (DEADLINE-IN), less than 0 once it has passed."
  (/ (- deadline (get-internal-real-time)) internal-time-units-per-second))

(defun milliseconds-left (deadline)
  "The whole milliseconds until DEADLINE (DEADLINE-IN), rounded up; 0 once it
has passed."
  (max 0 (ceiling (- deadline (get-internal-real-time)) (floor internal-time-units-per-second 1000))))

(defun deadline-passed-p (deadline)
  "True once DEADLINE (DEADLINE-IN), an internal real time, has come."
  (>= (get-internal-real-time) deadline))

(defun wait-until (test seconds &key (interval 1/50))
  "Call TEST, a function of no arguments, every INTERVAL seconds until it
returns true or SECONDS have passed (NIL: as long as it takes), asleep in
between, never past the end of SECONDS: what it returned, or NIL when the
time ran out first."
  (loop with deadline = (and seconds (deadline-in seconds))
        for value = (funcall test)
        when value return value
        when (and deadline (deadline-passed-p deadline)) return nil
        do (sleep (if deadline (max 0 (min interval (seconds-left deadline))) interval))))

(defun seconds-since (time)
  "The seconds since TIME, in internal time units, as a ratio."
  (/ (- (get-internal-real-time) time) internal-time-units-per-second))

(defun waited-microseconds ()
  "The microseconds this thread has spent waiting since the system started, for
anything but its own computing: a lock, another thread, a program, the disk, a
key. Only the difference of two readings means something. Makes no garbage."
  (flet ((microseconds (clock)
           (multiple-value-bind (seconds nanoseconds) (sb-unix:clock-gettime clock)
             (+ (* seconds 1000000) (floor nanoseconds 1000)))))
    (- (microseconds sb-unix:clock-monotonic) (microseconds sb-unix:clock-thread-cputime-id))))

(defun milliseconds-since (time)
  "The milliseconds since TIME, in internal time units, as a number with a fraction."
  (/ (* 1000.0 (- (get-internal-real-time) time)) internal-time-units-per-second))

;;; Waiting to be woken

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

;;; Threads

(defmacro publish (place value)
  "Set PLACE to VALUE, something just made, such as a new list, for threads
that read PLACE without a lock: what VALUE holds is written out before PLACE
is set, so that a thread finding it in PLACE finds it whole, on a processor
that may make writes seen out of order (many ARM ones) too. Returns VALUE."
  (let ((made (gensym "MADE")))
    `(let ((,made ,value))
       (sb-thread:barrier (:write))
       (setf ,place ,made))))

(defmacro published (place)
  "The value of PLACE, read without a lock where another thread sets it by
PUBLISH, such as a mark that work is done: what that thread wrote before it
set PLACE is seen whole by every read after this one, of other places too, on
a processor that may take reads out of order (many ARM ones) too. Reading
PLACE and then only what it holds needs no PUBLISHED; reading it and then
another place does."
  `(prog1 ,place (sb-thread:barrier (:read))))

(defmacro with-lisp-float-traps (&body body)
  "Run BODY with the floating-point traps Lisp code is written for: a division
by zero, an overflow or an operation with no answer signals an error rather
than giving an infinity or not-a-number, whatever the thread that calls it
had (a window's thread masks them for the libraries it calls, and a thread
takes the traps of the thread that made it). The exceptions noted while they
were masked are cleared first, so that an error names what BODY did, not
what a library did before. The modes of before, traps and exceptions noted,
are back after. A processor with no floating-point traps (many ARM ones)
gives the infinity or not-a-number all the same: code that must not go on
with one checks its result."
  (let ((modes (gensym "MODES")))
    `(let ((,modes (sb-int:get-floating-point-modes)))
       (unwind-protect
            (progn (sb-int:set-floating-point-modes :traps '(:overflow :invalid :divide-by-zero)
                                                    :accrued-exceptions '() :current-exceptions '())
                   ,@body)
         (apply #'sb-int:set-floating-point-modes ,modes)))))

(defmacro with-thread-guard ((name) &body body)
  "Run BODY, the work of the thread called NAME: whatever goes wrong in it, a
lack of memory too, ends that work and is reported in the debug log, never
ending the editor with it; an error with the calls under way when debug mode
is on (REPORTING-ERRORS). NIL then, else what BODY returns."
  `(handler-case (reporting-errors ("the thread ~a" ,name) ,@body)
     (serious-condition (e)
       (make-room-after e)
       (ignore-errors (debug-report :thread "~a stopped: ~a" ,name (failure-words e)))
       nil)))

(defparameter *background-niceness* 5
  "How far below the editor's thread a thread of work in the background stands
for the processor (as nice counts it, to 19 at most): with every core busy,
the editor's thread and the window's are given it first, so that keys are
answered at once while a job runs. The programs such a thread starts stand as
low, as a process takes the standing of the thread that starts it.")

(defun stand-below-editor (niceness)
  "Have the calling thread stand NICENESS below the program's first thread
\(where the editor runs, or the window), for the processor (setpriority for
this thread alone, 19 at most), whichever thread started it; nothing where
that cannot be done, as a thread may not stand higher than the one that
started it without leave."
  (ignoring-errors-reported ("standing ~d below the editor" niceness)
    (let* ((tid (%gettid))
           ;; PRIO_PROCESS by a thread id: that thread alone; the process's own id is its first thread's
           (wanted (min 19 (+ (%getpriority 0 (sb-posix:getpid)) niceness))))
      (unless (= wanted (%getpriority 0 tid))
        (%setpriority 0 tid wanted)))))

;; SBCL starts a program by a fork, in which the C library holds the lock of its memory.
;; A thread is started with the collector's signal held off and asks for memory. When the
;; collector stops the first meanwhile, the second never comes to its stop: all wait for ever.

(define-record (start (:constructor make-start ()) (:copier nil))
  "A thread or a program being started (STARTING-ALONE)."
  (thread sb-thread:*current-thread* :read-only t :documentation "The thread that starts it.")
  (looked (get-internal-real-time) :documentation "When a thread waiting for START last looked at it.")
  (waited 0 :documentation "The seconds START was waited for, by all together."))

(sb-ext:defglobal **start** nil
  "The START under way, NIL for none. Changed under **START-LOCK**.")

(sb-ext:defglobal **start-lock** (sb-thread:make-mutex :name "tuatara start of a thread or a program")
  "Held while **START** is looked at or changed, never while something is started.")

(sb-ext:defglobal **start-over** (sb-thread:make-waitqueue :name "tuatara start over")
  "Where threads wait for the START under way to be over.")

(defparameter *longest-start* 1/2
  "The seconds one start is waited for before the next goes on without it. A program's fork,
which alone is dangerous, took 0.03 seconds at most with a small heap and 0.18 with 8 GB in
use, on a busy machine; what takes longer is a drive that does not answer the program's
change to its directory.")

(defun start-waited-enough-p (start)
  "Count the time since START was last looked at, and tell whether it was waited for as long
as *LONGEST-START* says. A fiftieth of a second counts at most at a time: while the whole
program is stopped, by the collector or the system, a fork gets no further either."
  (let ((now (get-internal-real-time)))
    (incf (start-waited start)
          (min 1/50 (/ (- now (shiftf (start-looked start) now)) internal-time-units-per-second)))
    (>= (start-waited start) *longest-start*)))

(defun begin-start ()
  "Wait for the START under way to be over, or waited for long enough (*LONGEST-START*), by
this thread or others before it, and return a new one in its place; NIL at once inside a start
of the calling thread's own."
  (sb-thread:with-mutex (**start-lock**)
    (loop
      (let ((start **start**))
        (cond ((and start (eq (start-thread start) sb-thread:*current-thread*)) (return nil))
              ((or (null start) (start-waited-enough-p start)) (return (setf **start** (make-start))))
              (t (wait-on **start-over** **start-lock** 1/100)))))))

(defun end-start (start)
  "Have START be over, unless another has taken its place."
  (sb-thread:with-mutex (**start-lock**)
    (when (eq start **start**)
      (setf **start** nil)
      (sb-thread:condition-notify **start-over**))))

(defun call-starting-alone (function)
  "Call FUNCTION, which starts a thread or a program, as STARTING-ALONE does."
  (let ((start (begin-start)))
    (unwind-protect (funcall function)
      (when start (end-start start)))))

(defmacro starting-alone (&body body)
  "Evaluate BODY, which starts a thread or a program, while no other thread of the editor
starts either: a program and a thread started at once can stop the whole editor for ever,
when memory is collected just then. Whatever starts one goes through here. A start that takes
long, as of a program in a directory on a drive that does not answer, holds the others up for
*LONGEST-START* seconds, once for them all."
  `(call-starting-alone (lambda () ,@body)))

(defun make-guarded-thread (function &rest keys &key name (niceness *background-niceness*) kept
                                                   (secret (and (not kept) *secret-at-hand*)) &allow-other-keys)
  "A thread running FUNCTION as SB-THREAD:MAKE-THREAD runs it, with KEYS (its
:NAME, its :ARGUMENTS), whatever goes wrong in it, a lack of memory too,
ending its work alone (WITH-THREAD-GUARD), never the editor. It stands
NICENESS below the editor's thread for the processor, whichever thread makes
it (*BACKGROUND-NICENESS*, STAND-BELOW-EDITOR): 0 for a thread whose work is
looked at as it comes, as a terminal's output is. What it does stays part of
the work it is made in (HOST-WORK-HERE): what it says and hands on goes where
that work is done. SECRET is *SECRET-AT-HAND* in it, as standard whether a
secret is at hand where it is made. With KEPT, for a thread kept for all work,
whoever happens to make it first, it carries neither. FUNCTION lends scratch
vectors from a store of the thread's own (WITH-SCRATCH-STORE)."
  (let ((keys (loop for (key value) on keys by #'cddr
                    unless (member key '(:niceness :kept :secret)) append (list key value)))
        (work (unless kept (host-work-here *host*))))
    (starting-alone
      (apply #'sb-thread:make-thread
             (lambda (&rest arguments)
               (let ((*secret-at-hand* secret)
                     (*work-carried* work))
                 (stand-below-editor niceness)
                 (with-thread-guard ((or name "a thread"))
                   (with-scratch-store (apply function arguments)))))
             keys))))

(define-record (kept-answer (:constructor make-kept-answer ()) (:copier nil))
  "An answer that asks the file system or another slow source, kept by
KEPT-ANSWER and let go of by FORGET-KEPT-ANSWER."
  (found (list nil) :type cons :documentation "The answer kept, as (KEY TIME . ANSWER): the answer for
KEY found at the internal real TIME. When there is none, a list of NIL alone, a new one each time the answer is let
go of (FORGET-KEPT-ANSWER), so that one looked for before then is not kept.")
  (looking nil :documentation "True while a thread of its own looks for the answer again."))

(defun kept-answer (kept key seconds look)
  "The answer LOOK, a function of KEY, gives for KEY, kept in KEPT (a
KEPT-ANSWER). When KEPT holds none for KEY (EQUAL), LOOK is called now. When
the one kept is SECONDS old or more, it is given and LOOK is called again on
a thread of its own, one at a time: the caller waits on LOOK only the first
time. An answer is kept only when KEPT was not let go of while it was looked
for (FORGET-KEPT-ANSWER), nor given another key meanwhile. LOOK runs on any
thread, so it reads only what is safe there. O(1) besides LOOK."
  (let ((found (kept-answer-found kept)))
    (flet ((keep (answer)
             ;; only in place of what was kept as it was asked for
             (sb-ext:compare-and-swap (kept-answer-found kept) found
                                      (list* key (get-internal-real-time) answer))))
      (cond ((not (and (rest found) (equal (first found) key)))
             (let ((answer (funcall look key)))
               (keep answer)
               answer))
            (t
             (when (and (>= (- (get-internal-real-time) (second found)) (* seconds internal-time-units-per-second))
                        ;; the value before: NIL when this call is the one that set it
                        (null (sb-ext:compare-and-swap (kept-answer-looking kept) nil t)))
               (handler-case
                   (make-guarded-thread
                    (lambda ()
                      (unwind-protect (keep (funcall look key))
                        (setf (kept-answer-looking kept) nil)))
                    :name "tuatara answer looked for again")
                 (error () (setf (kept-answer-looking kept) nil))))
             (cddr found))))))

(defun forget-kept-answer (kept)
  "Have KEPT (a KEPT-ANSWER) hold nothing, so that the next KEPT-ANSWER looks
for its answer at once; an answer being looked for meanwhile, here or on
another thread, is not kept."
  (setf (kept-answer-found kept) (list nil)))

(defun carry-settings (settings function)
  "FUNCTION made ready to run on a thread of its own: the function returned
calls it with the same arguments, each of SETTINGS (a list of special
variables, a kind of work's carried settings) bound to the value it has here
and now. A new thread sees only the settings' global values, not what the
command that started it bound; work that starts a thread gives it its
settings this way, taken as it starts. Takes time in the number of SETTINGS."
  (let ((values (mapcar #'symbol-value settings)))
    (lambda (&rest arguments)
      (progv settings values (apply function arguments)))))

(defvar *stop-wait* 2
  "The seconds a buffer being killed waits for work in the background on its
text to stop, once told to: work that does not stop in that time (a pattern
that backtracks without end, a grammar that loops) is left to end on its own,
the buffer's file kept mapped for it until nothing reads it.")

(defun thread-result (thread seconds)
  "Wait at most SECONDS for THREAD, made by MAKE-GUARDED-THREAD, to end: two
values, what its function returned and T when it ended in time (NIL and T
when its work went wrong), else NIL and NIL, THREAD still running."
  (let* ((running '#:running)
         (result (sb-thread:join-thread thread :timeout seconds :default running)))
    (cond ((not (eq result running)) (values result t))
          ((sb-thread:thread-alive-p thread) (values nil nil))
          ;; ended without returning (cut short from outside), or just after the wait
          (t (let ((late (sb-thread:join-thread thread :timeout 0 :default running)))
               (values (if (eq late running) nil late) t))))))

(sb-ext:defglobal **pending-work** (list 0)
  "A cons whose car counts the pieces of work running in the background that
are no job but whose results the editor shows once they are in
\(COUNTING-PENDING-WORK), counted atomically.")

(defmacro counting-pending-work (&body body)
  "Run BODY, work in the background whose result the editor shows once it is
in (a parse of text in another language for its colours), counted while it
runs (PENDING-WORK-P), and return what it returns."
  `(progn (sb-ext:atomic-incf (car **pending-work**))
          (unwind-protect (progn ,@body)
            (sb-ext:atomic-decf (car **pending-work**)))))

(defun pending-work-p ()
  "True while work counted by COUNTING-PENDING-WORK runs."
  (plusp (car **pending-work**)))

(defun locked-table-entries (table)
  "Each key of TABLE, a hash table any thread may change, with its value, as
a cons of the two, read while TABLE is locked, so that a key added or taken
away meanwhile by another thread neither stops the reading nor is half seen."
  (let ((entries '()))
    (sb-ext:with-locked-hash-table (table)
      (maphash (lambda (key value) (push (cons key value) entries)) table))
    entries))

(defun join-within (thread &optional (seconds *stop-wait*))
  "Wait at most SECONDS for THREAD to end; true when it has ended, or when
THREAD is NIL, work that never had one."
  (or (null thread) (nth-value 1 (thread-result thread seconds))))

(defun left-running (thread what &optional (seconds *stop-wait*))
  "Report in the debug log that THREAD, doing WHAT, was told to stop and did
not end within SECONDS, and is left to end on its own."
  (debug-report :job "~a did not stop within ~a s (thread ~a); left to end on its own"
                what seconds (sb-thread:thread-name thread)))
