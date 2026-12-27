;;;; test/limits.lisp --- Fixed limits on text from outside, tried at their edges: what is left out is said.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test fixed-limits
  :description "A limit the editor sets itself on text it did not make: taken up to it, and past it refused, left
as it is or cut, and said so.")

(defun limit-run (length)
  "A string of LENGTH nines."
  (make-string length :initial-element #\9))

(define-test (fixed-limits long-numbers-and-wide-formats-refused)
  (true (integerp (tuatara.text:json-read (limit-run 1000))))
  (fail (tuatara.text:json-read (limit-run 1001)))
  (is = 1000 (length (funcall (tuatara.text:number-formatter "%1000d") 7)))
  (fail (tuatara.text:number-formatter "%1001d"))
  (fail (tuatara.text:number-formatter (format nil "%~ad" (limit-run 30))))
  (let ((tuatara.defaults::*org-calc-largest* 10))
    (is = 10 (tuatara.defaults::org-calc-bounded 10))
    (is = -10 (tuatara.defaults::org-calc-bounded -10))
    (fail (tuatara.defaults::org-calc-bounded 11))))

(define-test (fixed-limits noweb-reference-past-the-limit-left-as-written)
  ;; what a reference would add past *noweb-limit* is not added: the reference stays, to be seen in the file
  (let ((names (make-hash-table :test 'equal)))
    (tuatara.defaults::org-walk-tree
     (tuatara.defaults::org-parse (format nil "#+begin_src sh~%abcdefgh~%#+end_src~%"))
     (lambda (node)
       (when (eq (tuatara.defaults::org-node-type node) 'tuatara.defaults::src-block)
         (setf (gethash "x" names) node))))
    (flet ((expanded (limit)
             (let ((tuatara.defaults::*noweb-limit* limit))
               (tuatara.defaults::org-expand-noweb "<<x>>" names))))
      (is string= "abcdefgh" (expanded 8))
      (is string= "<<x>>" (expanded 7)))))

(define-test (fixed-limits clock-table-stops-at-its-most-steps-and-says-so)
  (let ((text (format nil "* A~%:LOGBOOK:~%~{CLOCK: [2026-10-0~d 08:00]--[2026-10-0~:*~d 09:00] =>  1:00~%~}~
                           :END:~%#+BEGIN: clocktable :step day :tstart \"<2026-10-01 Thu>\" :tend \"<2026-10-04 Sun>\"~%#+END:~%"
                      '(1 2 3))))
    (flet ((made (most)
             ;; set, not bound: the table is made by a job of its own
             (let ((standard tuatara.defaults::*clocktable-most-steps*))
               (unwind-protect
                    (progn
                      (setf tuatara.defaults::*clocktable-most-steps* most)
                      (multiple-value-bind (f editor)
                          (run-keys "M-x o r g - m o d e RET C-u 6 j C-c C-c" :text text :width 120 :height 30)
                        (let ((after (session-text editor)))
                          (list (loop for day from 1 to 3
                                      count (search (format nil "[2026-10-0~d" day) after
                                                    :start2 (search "#+BEGIN" after)))
                                (and (tuatara.frontend.fake:fake-frame-showing f "stops at") t)))))
                 (setf tuatara.defaults::*clocktable-most-steps* standard)))))
      (is equal '(3 nil) (made 3))
      (is equal '(2 t) (made 2)))))

(define-test (fixed-limits report-places-past-the-most-counted)
  ;; a file with more faults than the report lists: how many more is said
  (flet ((fields (faults)
           (let ((tuatara.defaults::*part-endings* (tuatara.defaults::make-part-endings))
                 (tuatara.defaults::*part-endings-most* 3))
             (tuatara.defaults::reading-part ("A part")
               (dotimes (i faults)
                 (tuatara.defaults::part-ended :damaged nil "has fault ~d" i)))
             (tuatara.defaults::part-ending-fields tuatara.defaults::*part-endings*))))
    (is = 3 (length (fields 3)))
    (false (assoc "Not listed" (fields 3) :test #'string=))
    (is equal '("Not listed" . "1 more such place") (first (last (fields 4))))
    (is equal '("Not listed" . "6 more such places") (first (last (fields 9))))))

(define-test (fixed-limits a-cut-value-of-a-report-says-how-long-it-was)
  (let ((text (make-string 500 :initial-element #\k)))
    (is string= text (tuatara.defaults::text-words text))
    (let ((cut (tuatara.defaults::text-words (format nil "~aZ" text))))
      (true (search "(501 characters)" cut) "~a" cut)
      (true (<= (length cut) 500))
      (false (search "Z" cut)))))
