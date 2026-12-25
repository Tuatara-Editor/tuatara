;;;; test/lean-report.lisp --- What a run of the tests keeps of them, and when their garbage is collected.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Loaded once the tests are: by test/run.lisp, and by whatever else runs many of them in one Lisp.

(defclass lean-report (parachute:plain) ()
  (:documentation "The plain report, keeping of each check that passed only what
the summary counts: its value, what it was compared with, its words and the
closure that ran it are let go once it is printed, so that a run of some
hundred thousand checks holds no more than the tests themselves do."))

(defmethod parachute:eval-in-context :around ((report lean-report) (result parachute:result))
  (multiple-value-prog1 (call-next-method)
    (when (eq (parachute:status result) :passed)
      (setf (parachute:description result) nil)
      (when (typep result 'parachute:value-result)
        (setf (parachute:value result) nil
              (parachute:body result) nil))
      (when (typep result 'parachute:comparison-result)
        (setf (parachute:expected result) nil))
      (when (typep result 'parachute:group-result)
        (setf (parachute:body result) nil)))
    ;; what a group of tests leaves is collected before the next, rather than when the heap is too full to copy it
    (when (and (typep result 'parachute:test-result)
               (null (parachute:parent (parachute:expression result)))
               (> (sb-kernel:dynamic-usage) (floor (sb-ext:dynamic-space-size) 4)))
      (sb-ext:gc :full t))))
