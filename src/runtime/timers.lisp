;;;; src/runtime/timers.lisp --- Functions called later, on kept threads.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

;; SBCL's own timers start a thread each time one fires, past STARTING-ALONE.

(define-record (timed-call (:constructor make-timed-call (function name due every)) (:copier nil))
  "A function to be called later (CALL-LATER)."
  (function nil :read-only t :documentation "The function of no arguments TIMED-CALL calls.")
  (name nil :read-only t :documentation "What TIMED-CALL is for, a string, for the debug log.")
  (due 0 :documentation "The internal real time TIMED-CALL is made at.")
  (every nil :read-only t :documentation "The seconds from the end of one call to the next, or NIL for one call alone.")
  (cancelled nil :documentation "True once TIMED-CALL is not to be made any more (CANCEL-CALL)."))

(sb-ext:defglobal **timed-calls** '()
  "Every TIMED-CALL yet to be made, the first due first. Changed under **TIMED-CALLS-LOCK**.")

(sb-ext:defglobal **timed-calls-lock** (sb-thread:make-mutex :name "tuatara timed calls")
  "Held while **TIMED-CALLS** is looked at or changed.")

(sb-ext:defglobal **timed-calls-wake** (sb-thread:make-waitqueue :name "tuatara timed calls")
  "Where the threads that make timed calls sleep until the first is due.")

(sb-ext:defglobal **timed-calls-waiting** (list 0)
  "A cons whose car counts the threads that wait for a timed call to come due, or are started
to, counted atomically.")

(defparameter *timer-threads-kept* 2
  "How many threads are kept waiting for timed calls: another is there when a call takes long.")

(defun keep-timed-call (call)
  "Put CALL, a TIMED-CALL, among those to be made, behind those due as early; a thread that
waits is woken when CALL is the first. **TIMED-CALLS-LOCK** is held."
  (let ((later (member-if (lambda (other) (> (timed-call-due other) (timed-call-due call))) **timed-calls**)))
    (setf **timed-calls** (append (ldiff **timed-calls** later) (list call) later))
    (when (eq call (first **timed-calls**))
      (sb-thread:condition-notify **timed-calls-wake**))))

(defun next-timed-call ()
  "Wait until a timed call is due, asleep all the while, and take it. The calling thread is
counted in **TIMED-CALLS-WAITING** already, and no longer once this returns."
  (unwind-protect
       (sb-thread:with-mutex (**timed-calls-lock**)
         (loop
           (let* ((call (first **timed-calls**))
                  (left (and call (seconds-left (timed-call-due call)))))
             (when (and call (<= left 0))
               (pop **timed-calls**)
               ;; another thread is to wait for the next, which it may not know of
               (when **timed-calls** (sb-thread:condition-notify **timed-calls-wake**))
               (return call))
             (wait-on **timed-calls-wake** **timed-calls-lock** left))))
    (sb-ext:atomic-decf (car **timed-calls-waiting**))))

(defun make-timed-call-now (call)
  "Call the function of CALL, a TIMED-CALL, unless it is cancelled; what goes wrong in it ends
that call alone. One made again and again is put among those to be made once more."
  (unless (timed-call-cancelled call)
    (with-thread-guard ((timed-call-name call))
      (funcall (timed-call-function call)))
    (when (timed-call-every call)
      (sb-thread:with-mutex (**timed-calls-lock**)
        (unless (timed-call-cancelled call)
          (setf (timed-call-due call) (deadline-in (timed-call-every call)))
          (keep-timed-call call))))))

(defun timed-calls-loop ()
  "What a thread that makes timed calls does: wait for one, see that another thread waits for
the next, make it, repeat. It ends when enough others wait (*TIMER-THREADS-KEPT*)."
  (loop
    (let ((call (next-timed-call)))
      (attend-timed-calls)
      (make-timed-call-now call))
    (sb-sys:scrub-control-stack)
    (when (> (sb-ext:atomic-incf (car **timed-calls-waiting**)) (1- *timer-threads-kept*))
      (sb-ext:atomic-decf (car **timed-calls-waiting**))
      ;; the others may have left to make a call since they were counted
      (attend-timed-calls)
      (return))))

(defun attend-timed-calls ()
  "Start a thread that makes timed calls when there are some and no thread waits for them."
  (when (and **timed-calls**
             (eql 0 (sb-ext:compare-and-swap (car **timed-calls-waiting**) 0 1)))
    (let ((made nil))
      (unwind-protect (setf made (make-guarded-thread #'timed-calls-loop :name "tuatara timed calls" :niceness 0
                                                                         :kept t))
        (unless made (sb-ext:atomic-decf (car **timed-calls-waiting**)))))))

(defun call-later (seconds function &key (name "a timed call") every)
  "Have FUNCTION, of no arguments, called once SECONDS have passed, on a thread kept for such
calls, and with EVERY, seconds, again and again, that long after the call before has ended.
Returns what CANCEL-CALL takes. One that takes long holds up no other, and one that fails
ends that call alone, reported in the debug log for NAME. FUNCTION sees the settings' global
values and carries neither the work nor the secret of the caller (MAKE-GUARDED-THREAD's
KEPT). Takes time in the number of calls waited for."
  (let ((call (make-timed-call function name (deadline-in seconds) every)) (attended nil))
    (sb-thread:with-mutex (**timed-calls-lock**) (keep-timed-call call))
    (unwind-protect (progn (attend-timed-calls) (setf attended t))
      ;; no thread to be had: signalled here, and CALL not made at some later time
      (unless attended (cancel-call call)))
    call))

(defun cancel-call (call)
  "Have CALL, from CALL-LATER, or NIL for none, not made any more. One being made now goes on."
  (when call
    (sb-thread:with-mutex (**timed-calls-lock**)
      (setf (timed-call-cancelled call) t
            **timed-calls** (remove call **timed-calls**)))
    nil))
