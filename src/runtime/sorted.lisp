;;;; src/runtime/sorted.lisp --- Searching a sorted run by halves.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.runtime)

(defmacro bisect ((var low high) before)
  "The first index from LOW below HIGH for which BEFORE, a form evaluated with
VAR bound to an index, is false, BEFORE being true for every index before
that one and false for every one after (a sorted run searched by halves);
HIGH when it is true for all. LOW and HIGH are evaluated once; no function is
called for each step."
  (let ((lo (gensym "LO")) (hi (gensym "HI")))
    `(let ((,lo ,low) (,hi ,high))
       (declare (type fixnum ,lo ,hi))
       (loop while (< ,lo ,hi)
             do (let ((,var (ash (+ ,lo ,hi) -1)))
                  (declare (type fixnum ,var))
                  (if ,before (setf ,lo (1+ ,var)) (setf ,hi ,var))))
       ,lo)))

(defun first-index-at-or-after (vector value)
  "The first index of VECTOR, integers never decreasing, whose element is at
least VALUE; its length when none."
  (bisect (mid 0 (length vector)) (< (aref vector mid) value)))

(defun last-index-at-or-before (vector value)
  "The last index of VECTOR, integers never decreasing, whose element is at
most VALUE; 0 when none is (or VECTOR is empty)."
  (max 0 (1- (bisect (mid 0 (length vector)) (<= (aref vector mid) value)))))
