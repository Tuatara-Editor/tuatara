;;;; src/runtime/error-reports.lisp --- Errors handled quietly, reported while debug mode is on.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

(defparameter *error-reports-per-second* 4
  "The most reports of one kind of failure made at one place (REPORTING-ERRORS)
in a second; those beyond are counted, and the count said with the next
report or once the second has passed.")

(defvar *error-report-places* (make-hash-table :test 'equal)
  "For each place and kind of failure reported, by (CONTROL . KIND), CONTROL
the words saying what was being done there: (SECOND COUNT LEFT-OUT SEEN DOING),
the second of its latest reports, how many were made in it, how many were left
out since one was kept, whether its calls under way were given, and what was
being done the last time, in words.")

(defvar *error-report-lock* (sb-thread:make-mutex :name "tuatara error reports")
  "Held while *ERROR-REPORT-PLACES* is looked at or changed.")

(defvar *left-out-to-say* nil
  "True while the counts of failures left out are to be said once their second
has passed (SAY-LEFT-OUT).")

(defun left-out-lines (now)
  "The lines saying how many failures were left out at each place, for those
whose second is not NOW, their counts then cleared; called with
*ERROR-REPORT-LOCK* held."
  (let ((lines '()))
    (maphash (lambda (key place)
               (when (and (plusp (third place)) (/= (first place) now))
                 (push (format nil "~a failed ~d more times (a ~(~a~)), left out" (fifth place) (third place) (cdr key))
                       lines)
                 (setf (third place) 0)))
             *error-report-places*)
    lines))

(defun say-left-out ()
  "Report how many failures were left out at each place whose second has
passed (LEFT-OUT-LINES). Those of the second it runs in are said once that
second has passed."
  (ignore-errors
   (let* ((ticks (get-internal-real-time))
          (pending nil)
          (lines (sb-thread:with-mutex (*error-report-lock*)
                   (prog1 (left-out-lines (floor ticks internal-time-units-per-second))
                     (setf pending (loop for place being the hash-values of *error-report-places*
                                         thereis (plusp (third place)))
                           *left-out-to-say* pending)))))
     (when lines
       (queue-debug-report :error (format nil "~{~a~^~%    ~}" lines)))
     (when pending
       (call-later (+ 0.05 (- 1 (/ (mod ticks internal-time-units-per-second)
                                   (float internal-time-units-per-second))))
                   #'say-left-out :name "failures left out")))))

(defun report-error (control arguments condition)
  "Put CONDITION, an error signalled while doing what CONTROL and ARGUMENTS
say, in the debug log. The calls under way are written the first time that
kind of error comes from that place, and one line after, at most
*ERROR-REPORTS-PER-SECOND* times a second for each. How many were left out is
said with the next report, or once the second has passed. While a secret is
at hand (*SECRET-AT-HAND*) only the kind of error and the lengths of the
strings in ARGUMENTS are written, never the calls, and the place's calls are
still to be given. \\`C-g' (QUIT) is no error to report, and a failure to
report never takes the place of the error itself."
  (unless (typep condition 'quit)
    (ignore-errors
     (let* ((now (floor (get-internal-real-time) internal-time-units-per-second))
            (secret *secret-at-hand*)
            (key (cons control (type-of condition)))
            (doing (handler-case (apply #'format nil control (if secret (mapcar #'secret-free arguments) arguments))
                     (error () control)))
            (kept nil) (calls nil) (left-out nil) (own-left-out 0) (others '()))
       (sb-thread:with-mutex (*error-report-lock*)
         (let ((place (or (gethash key *error-report-places*)
                          (setf (gethash key *error-report-places*) (list now 0 0 nil doing)))))
           (setf (fifth place) doing)
           (if (/= (first place) now)
               (setf (first place) now (second place) 1)
               (incf (second place)))
           (cond ((> (second place) *error-reports-per-second*)
                  (incf (third place))
                  (unless (shiftf *left-out-to-say* t) (setf left-out t)))
                 (t
                  (setf kept t
                        calls (and (not secret) (not (fourth place)))
                        own-left-out (shiftf (third place) 0)
                        others (left-out-lines now))
                  (unless secret (setf (fourth place) t))))))
       ;; a thread may be started for it, which reports failures too: the lock is free by now
       (when (and left-out (not (ignore-errors (call-later 1.1 #'say-left-out :name "failures left out"))))
         (setf *left-out-to-say* nil))
       (when kept
         (queue-debug-report
          :error (format nil "~a failed: ~a~@[ (~d more like it left out)~]~{~%    ~a~}~{~%    ~a~}"
                         doing (failure-words condition)
                         (and (plusp own-left-out) own-left-out)
                         others
                         ;; with the stack or the memory run out there is no room to take down the calls
                         (and calls (not (typep condition 'storage-condition)) (backtrace-lines)))))))))

(defmacro reporting-errors ((control &rest arguments) &body body)
  "Run BODY; when an error is signalled in it while debug mode is on, report it
in the debug log, CONTROL and ARGUMENTS saying what was being done
\(REPORT-ERROR), and let it go on to whatever handles it. \\`C-g' (QUIT) is
no error to report."
  `(handler-bind ((error (lambda (condition)
                           (when *debug-on*
                             (report-error ,control (list ,@arguments) condition)))))
     ,@body))

(defmacro handling-errors-reported ((control &rest arguments) form &rest clauses)
  "Run FORM as HANDLER-CASE does, with its CLAUSES; while debug mode is on, an
error signalled in FORM is reported first, with the calls under way and
CONTROL and ARGUMENTS saying what was being done (REPORTING-ERRORS), whichever
clause then handles it."
  `(handler-case (reporting-errors (,control ,@arguments) ,form)
     ,@clauses))

(defmacro %ignoring-reported ((type control &rest arguments) &body body)
  "IGNORING-ERRORS-REPORTED's work, ending BODY on a condition of TYPE."
  `(handling-errors-reported (,control ,@arguments)
       (progn ,@body)
     (,type (condition) (values nil condition))))

(defmacro ignoring-errors-reported ((control &rest arguments) &body body)
  "Run BODY as IGNORE-ERRORS does, NIL and the condition when an error is
signalled in it; while debug mode is on, the error is reported first, with the
calls under way and CONTROL and ARGUMENTS saying what was being done
\(REPORTING-ERRORS), so that work in the background that gives up quietly
still leaves a trace. A job's stop (JOB-STOPPED) is no error: it goes on to
end the job."
  `(%ignoring-reported (error ,control ,@arguments) ,@body))

(defmacro ignoring-errors-and-stops ((control &rest arguments) &body body)
  "Run BODY as IGNORING-ERRORS-REPORTED does, and end it the same way,
unreported, on a job's stop found in it (JOB-STOPPED): for a step of a
cleanup, which is still tried while the job is being stopped. The stop stays
asked for, and the job's next look (JOB-CHECK-STOP) ends it."
  `(%ignoring-reported ((or error job-stopped) ,control ,@arguments) ,@body))
