;;;; src/runtime/stopping.lisp --- Work that is stopped at once, even inside one long call.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Most work looks now and then whether it has been asked to stop: the car
;;;; of a cons, its cancel, turned true. One call that never looks, a regular
;;;; expression's matcher stuck on a line it can match in a great many ways,
;;;; would never hear it. So such a call runs as STOPPABLE, and the work it is
;;;; part of as STOPPABLE-WORK on its cancel: STOP-WORK then interrupts every
;;;; thread inside a stoppable call of that work, which leaves the work at
;;;; once, as though it had looked. Only the stoppable calls are cut short,
;;;; never code that holds a lock or is half-way through changing something,
;;;; so nothing is left behind. Work given a number of seconds is also cut
;;;; short, as slow, when one of its stoppable calls runs longer than that, so
;;;; that what the editor's thread does never holds it up; the caller then
;;;; carries the work on in the background. Batches on the worker pool are part
;;;; of the work that runs them (RUN-TASKS).

(in-package #:tuatara.runtime)

(define-condition job-stopped (serious-condition) ()
  (:documentation "Signalled in a job's work where it finds it was asked to stop (JOB-CHECK-STOP):
the job ends :STOPPED."))

(define-condition too-deep (refusal) ()
  (:default-initargs :format-control "the pattern is too deep for this text"
                     :format-arguments '())
  (:documentation "Signalled where a stoppable call (STOPPABLE) ran out of stack or memory, as a regular
expression repeating a group over a great many lines does, once the call is left
and its stack is free again. It is an error, so that the work the call is part
of ends as work that failed, told in words; work given seconds for its calls is
stopped as slow instead (STOPPABLE-WORK)."))

(defvar *stop-cells* '()
  "On a thread, the cancels of the work it does (STOPPABLE-WORK), the
innermost first.")

(defvar *stoppable-call* nil
  "On a thread inside a stoppable call (STOPPABLE), which of the thread's
calls it is, a number; NIL elsewhere.")

(defvar *stoppable-calls* nil
  "On a thread doing stoppable work, a cons made for that work whose car
counts its stoppable calls, so that each call is told from any other, of this
work or another, without reading the clock.")

(defvar *watched-work* nil
  "True on a thread doing work given seconds for its calls (STOPPABLE-WORK
with :SLOW), or a piece of such work: its stoppable calls wake the watching
thread.")

(defvar *slow-call-seconds* 1/40
  "Seconds one stoppable call of work run on the editor's thread may take
\(STOPPABLE-WORK with :SLOW) before the work is cut short as slow and carried
on in the background: a regular expression stuck on one line answers no key
for longer than this.")

(define-record (stop-entry (:constructor make-stop-entry (slow)) (:copier nil))
  "The threads doing the work of one cancel (STOPPABLE-WORK), one entry for
each time a thread began it, and SLOW, the seconds one stoppable call of it
may take, or NIL."
  (threads '() :documentation "The threads doing a cancel's work.")
  (slow nil :documentation "Seconds one stoppable call of a cancel's work may take, or NIL."))

(setf (documentation 'make-stop-entry 'function) "Return a stop entry for work whose calls may take
SLOW seconds, or NIL for no limit.")

(sb-ext:defglobal **stop-entries** (make-hash-table :test 'eq)
  "For each cancel whose work runs now (STOPPABLE-WORK), its STOP-ENTRY.")

(sb-ext:defglobal **stop-lock** (sb-thread:make-mutex :name "tuatara stoppable work")
  "Guards **STOP-ENTRIES** and the watching thread.")

(sb-ext:defglobal **stop-watch** nil
  "The thread watching work that is slow or asked to stop (WATCH-STOPPABLE-WORK), once made.")

(sb-ext:defglobal **stop-watch-wake** (sb-thread:make-semaphore :name "tuatara stoppable work")
  "Signalled when there is work for the watching thread to watch.")

(sb-ext:defglobal **stop-watch-waiting** nil
  "True while the watching thread waits for a stoppable call to watch, from
just before it last looked for one, until the first call begun since tells it.")

(defun stopped-cell ()
  "The cancel of the outermost work this thread does that has been asked to
stop (STOP-WORK), or NIL."
  (let ((outermost nil))
    (dolist (cell *stop-cells*)
      (when (car cell) (setf outermost cell)))
    outermost))

(defun check-stopped ()
  "Leave the work this thread does as soon as any of it has been asked to stop
\(STOP-WORK): to the outermost STOPPABLE-WORK whose cancel's car is true. Else
nothing."
  (let ((outermost (stopped-cell)))
    (when outermost (throw outermost (car outermost)))))

(defun stop-stoppable-call ()
  "What an interrupted thread does (STOP-WORK): leave its work when it is in a
stoppable call of work asked to stop. The call is left once: interrupted
again on the way out, the thread goes on leaving it."
  (let ((outermost (and *stoppable-call* (stopped-cell))))
    (when outermost
      (setf *stoppable-call* nil)
      (throw outermost (car outermost)))))

(defun call-stoppable (function)
  "Call FUNCTION as STOPPABLE does. Running out of stack is told as TOO-DEEP only
where FUNCTION asks for no memory as it goes deeper, as cl-ppcre's matcher does
not; SBCL ends the process when the stack ends while memory is asked for, so
other code counts how deep it goes (WITH-DEPTH-LIMIT)."
  (flet ((call ()
           (handler-case (funcall function)
             (storage-condition () (error 'too-deep)))))
    (cond (*stoppable-call* (funcall function))
          ((null *stop-cells*) (call))
          (t (let ((*stoppable-call* (incf (the fixnum (car *stoppable-calls*)))))
               (when *watched-work*
                 ;; the watching thread looks at this call, or the first call since it began to wait tells it
                 (sb-thread:barrier (:memory))
                 (when (sb-ext:compare-and-swap (symbol-value '**stop-watch-waiting**) t nil)
                   (sb-thread:signal-semaphore **stop-watch-wake**)))
               (check-stopped)
               (call))))))

(defmacro stoppable (&body body)
  "Run BODY, a call that may take long without looking whether it is to
stop (a regular expression's matcher), so that it is cut short as soon as the
work it is part of is stopped (STOPPABLE-WORK, STOP-WORK). BODY must change
nothing outside itself and hold no lock: it may be left at any point. Running
out of stack or memory it is left too, TOO-DEEP signalled in its place, also
outside stoppable work, where nothing else is done."
  (let ((name (gensym "STOPPABLE")))
    `(flet ((,name () ,@body))
       (declare (dynamic-extent #',name))
       (call-stoppable #',name))))

(defun ensure-stop-watch ()
  "Start the thread watching stoppable work, unless it runs; **STOP-LOCK** held.
It stands level with the editor's thread, whose calls it cuts short, not with
the work in the background, which may take every processor."
  (unless (and **stop-watch** (sb-thread:thread-alive-p **stop-watch**))
    (setf **stop-watch** (make-guarded-thread #'watch-stoppable-work :name "tuatara stoppable work" :secret nil
                                                                      :niceness 0))))

(defun enter-stoppable-work (cancel slow)
  "Note that this thread begins the work of CANCEL, whose calls may take SLOW
seconds (or NIL). True when its calls are given seconds."
  (sb-thread:with-mutex (**stop-lock**)
    (let ((entry (or (gethash cancel **stop-entries**)
                     (setf (gethash cancel **stop-entries**) (make-stop-entry slow)))))
      (push sb-thread:*current-thread* (stop-entry-threads entry))
      (when (stop-entry-slow entry)
        (ensure-stop-watch)
        t))))

(defun leave-stoppable-work (cancel)
  "Note that this thread has left the work of CANCEL."
  (sb-thread:with-mutex (**stop-lock**)
    (let ((entry (gethash cancel **stop-entries**)))
      (when entry
        (setf (stop-entry-threads entry) (remove sb-thread:*current-thread* (stop-entry-threads entry) :count 1))
        (unless (stop-entry-threads entry)
          (remhash cancel **stop-entries**))))))

(defvar *around-long-work* '()
  "Functions of one argument, a function, each calling it as work that may take
long and returning what it returns, the first outermost: around the work of a
job (START-JOB-THREAD) and of a background result (START-BACKGROUND-RESULT).
The text layer has each read large files through once
\(TUATARA.TEXT:WITH-READ-PASS).")

(defun call-as-long-work (function)
  "Call FUNCTION as work that may take long, within each of *AROUND-LONG-WORK*,
and return what it returns."
  (labels ((within (arounds)
             (if arounds
                 (funcall (first arounds) (lambda () (within (rest arounds))))
                 (funcall function))))
    (within *around-long-work*)))

(defun call-stoppable-work (cancel slow function)
  "Call FUNCTION as STOPPABLE-WORK does, a call that went TOO-DEEP taken for a
slow one when SLOW is given."
  (if slow
      (handler-case (call-within-stoppable-work cancel slow function)
        (too-deep () (values nil (setf (car cancel) :slow))))
      (call-within-stoppable-work cancel nil function)))

(defun call-within-stoppable-work (cancel slow function)
  "Call FUNCTION as the work CANCEL stops (STOPPABLE-WORK). Begun inside a stoppable call of other
work that is stopped meanwhile, this work's entry and leaving are never cut
short: interrupts wait until they are done, only FUNCTION taking them."
  (sb-sys:without-interrupts
    (let ((watched (enter-stoppable-work cancel slow)))
      (unwind-protect
           (sb-sys:with-local-interrupts
             (let ((values nil) (done nil))
               (let ((reason (catch cancel
                               ;; its calls its own, even inside a stoppable call of other work
                               (let ((*stop-cells* (cons cancel *stop-cells*))
                                     (*watched-work* (or watched *watched-work*))
                                     (*stoppable-call* nil)
                                     (*stoppable-calls* (or *stoppable-calls* (list 0))))
                                 (setf values (multiple-value-list (funcall function)) done t)))))
                 (if done (values-list values) (values nil reason)))))
        (leave-stoppable-work cancel)))))

(defmacro stoppable-work ((cancel &key slow) &body body)
  "Run BODY as the work CANCEL, a cons, stops: once STOP-WORK turns CANCEL's
car true, a stoppable call (STOPPABLE) of BODY's, under way or begun after,
on this thread or on the worker pool for it, ends BODY at once; what BODY
does between such calls goes on until it looks at CANCEL itself. Returns
BODY's values, or NIL and CANCEL's car when BODY was stopped so. With SLOW,
seconds, BODY is also stopped, CANCEL's car :SLOW, when one of its stoppable
calls takes longer, or goes TOO-DEEP: for work on the editor's thread, which
then goes on with it in the background, where a call too deep fails in words."
  `(call-stoppable-work ,cancel ,slow (lambda () ,@body)))

(defun call-stoppable-for (seconds function)
  "Call FUNCTION as STOPPABLE runs its body, for SECONDS at the most, and return
its value and NIL; or NIL and :SLOW when it was cut short, for the time or as it
went too deep. For a pattern from outside, which may never end on some text. The
work this call is part of stops it too (STOP-WORK); when that was given seconds
for its calls (STOPPABLE-WORK with :SLOW), those hold instead of SECONDS."
  (if *watched-work*
      (values (stoppable (funcall function)) nil)
      (stoppable-work ((list nil) :slow seconds)
        (values (stoppable (funcall function)) nil))))

(defun call-within-stop-cells (cells function)
  "Call FUNCTION as part of the work of each of CELLS, cancels the innermost
first (as *STOP-CELLS* holds them): on another thread, a piece of the work a
thread with those cells does. True when FUNCTION returned, NIL when it was cut
short."
  (if (null cells)
      (progn (funcall function) t)
      (call-stoppable-work (car (last cells)) nil
                           (lambda () (call-within-stop-cells (butlast cells) function)))))

(defun stop-work (cancel &optional (reason t))
  "Ask the work of CANCEL, a cons, to stop: its car turns REASON (when it is not
true already), which the work looks at between its pieces, and every thread in
a stoppable call of it (STOPPABLE-WORK) leaves the work at once. Returns
CANCEL."
  (unless (car cancel) (setf (car cancel) reason))
  (sb-thread:barrier (:memory))
  (interrupt-stoppable cancel)
  (sb-thread:with-mutex (**stop-lock**)
    (when (gethash cancel **stop-entries**)
      ;; the watch repeats it for a thread that was just entering a call
      (ensure-stop-watch)
      (sb-thread:signal-semaphore **stop-watch-wake**)))
  cancel)

(defun interrupt-stoppable (cancel)
  "Interrupt the threads doing CANCEL's work that are in a stoppable call, this
one aside, to leave it (STOP-STOPPABLE-CALL)."
  (let ((self sb-thread:*current-thread*))
    (dolist (thread (sb-thread:with-mutex (**stop-lock**)
                      (let ((entry (gethash cancel **stop-entries**)))
                        (and entry (copy-list (stop-entry-threads entry))))))
      (unless (or (eq thread self) (not (thread-in-stoppable-call thread)))
        (handler-case (sb-thread:interrupt-thread thread #'stop-stoppable-call)
          (sb-thread:interrupt-thread-error () nil))))))

(defun thread-in-stoppable-call (thread)
  "Which of THREAD's stoppable calls it is in (*STOPPABLE-CALL*), or NIL when it is in none."
  (values (sb-thread:symbol-value-in-thread '*stoppable-call* thread nil)))

(sb-ext:defglobal **calls-seen** (make-hash-table :test 'eq)
  "For the watching thread: each thread seen in a stoppable call of work given
seconds, as (COUNTER CALL TIME); the call, told by its work's counter
\(*STOPPABLE-CALLS*) and number, and the internal real time it was first seen
in it.")

(defun stoppable-call-seconds (thread call now)
  "The seconds THREAD has been seen in its stoppable call CALL, up to NOW, an
internal real time, kept for the next look in **CALLS-SEEN**."
  (let ((seen (gethash thread **calls-seen**))
        (counter (values (sb-thread:symbol-value-in-thread '*stoppable-calls* thread nil))))
    (if (and seen (eq (first seen) counter) (eql (second seen) call))
        (/ (- now (third seen)) internal-time-units-per-second)
        (progn (setf (gethash thread **calls-seen**) (list counter call now)) 0))))

(defun innermost-slow-cancel (thread)
  "The innermost cancel of THREAD's work given seconds for its calls; **STOP-LOCK** held."
  (find-if (lambda (cancel)
             (let ((entry (gethash cancel **stop-entries**)))
               (and entry (stop-entry-slow entry))))
           (values (sb-thread:symbol-value-in-thread '*stop-cells* thread nil))))

(defun leave-as-slow ()
  "Take the work this thread does for slow, as if one stoppable call of it had
taken longer than it may: the innermost work given seconds (STOPPABLE-WORK with
:SLOW) is stopped, on every thread, and left at once. For a call that can tell
sooner than the clock that it will take long. Does nothing, and returns NIL,
when none of the work under way was given seconds."
  (when *watched-work*
    (let ((cancel (sb-sys:without-interrupts
                    (sb-thread:with-mutex (**stop-lock**) (innermost-slow-cancel sb-thread:*current-thread*)))))
      (when cancel
        (sb-sys:without-interrupts (stop-work cancel :slow))
        (check-stopped)))))

(defun watch-stoppable-work ()
  "What the watching thread does, for as long as the editor runs. Every few
milliseconds while a stoppable call runs, it stops as slow the innermost work
given seconds whose stoppable call on some thread has been seen to run longer.
It interrupts again a thread still in a stoppable call of work asked to stop.
Once two looks a few milliseconds apart find no thread in a stoppable call,
it waits until one of work given seconds begins (CALL-STOPPABLE) or work is
asked to stop: work making many short calls tells it once, not for each call."
  (let ((quiet 0))
    (loop
      ;; what it was told before, it looks at now; told of every call begun from here on, the wake-up
      ;; left standing, so that a call begun and ended before the look cannot have eaten the next one's
      (loop while (sb-thread:try-semaphore **stop-watch-wake**))
      (setf **stop-watch-waiting** t)
      (sb-thread:barrier (:memory))
      (let ((slow '()) (stopped '()) (calling nil) (looked '()) (now (get-internal-real-time)))
        (sb-thread:with-mutex (**stop-lock**)
          (maphash (lambda (cancel entry)
                     (cond ((car cancel)
                            (when (some #'thread-in-stoppable-call (stop-entry-threads entry))
                              (setf calling t)
                              (push cancel stopped)))
                           ((stop-entry-slow entry)
                            (dolist (thread (stop-entry-threads entry))
                              (let ((call (thread-in-stoppable-call thread)))
                                (when call
                                  (setf calling t)
                                  (push thread looked)
                                  (when (and (> (stoppable-call-seconds thread call now) (stop-entry-slow entry))
                                             (eq (innermost-slow-cancel thread) cancel))
                                    (pushnew cancel slow))))))))
                   **stop-entries**))
        ;; a thread no longer in a call is forgotten
        (maphash (lambda (thread seen)
                   (declare (ignore seen))
                   (unless (member thread looked) (remhash thread **calls-seen**)))
                 **calls-seen**)
        (dolist (cancel slow) (stop-work cancel :slow))
        (dolist (cancel stopped) (interrupt-stoppable cancel))
        (cond ((or calling (< (incf quiet) 2))
               (when calling (setf quiet 0))
               ;; no call tells it of itself while it looks again
               (setf **stop-watch-waiting** nil)
               (sleep 0.005))
              (t (setf quiet 0)
                 (sb-thread:wait-on-semaphore **stop-watch-wake**)))))))

(defun interrupted-in-lisp-p (outer)
  "Called in a function another thread has this one run (INTERRUPT-THREAD): true
when what it interrupted was Lisp code, with no C function under way in any
call out to the innermost one of the function named OUTER, a symbol. Only then
may the function leave what it interrupted by a THROW out of OUTER: C code left
half-way keeps its locks and is never run to its end. Complexity: O(calls under
way inside OUTER)."
  (let ((context (sb-di::nth-interrupt-context (1- sb-kernel:*free-interrupt-context-index*))))
    (and (sb-di::code-header-from-pc (sb-vm:context-pc context))
         (loop for frame = (sb-di::signal-context-frame (sb-alien:alien-sap context)) then (sb-di:frame-down frame)
               for function = (and frame (sb-di:frame-debug-fun frame))
               when (or (null function) (typep function 'sb-di::bogus-debug-fun))
                 return nil
               when (eq outer (sb-di:debug-fun-name function))
                 return t))))
