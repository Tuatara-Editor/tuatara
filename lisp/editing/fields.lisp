;;;; lisp/editing/fields.lisp --- A line's fields: apart by blanks or by columns, and the numbers in them.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.defaults)

(defvar *sort-numeric-base* 10
  "The base sort-numeric-fields reads numbers in, unless they begin with 0x.")

(declaim (inline fold-octet))
(defun fold-octet (octet)
  "OCTET with an ASCII capital letter made small."
  (if (<= 65 octet 90) (+ octet 32) octet))

(defmacro define-field-bounds (name type blank-p)
  "Define NAME, a function finding a field of a line held in a vector of TYPE,
BLANK-P telling apart what separates its fields."
  `(defun ,name (text start end n)
     ,(format nil "Where field N of the line from START below END of TEXT~@
                   (~(~a~)) begins and ends: fields are separated by spaces and~@
                   tabs and counted from 1, or from the end of the line when N is~@
                   negative. NIL when the line has too few." type)
     (declare (type ,type text) (type fixnum start end n))
     (if (plusp n)
         (let ((p start))
           (declare (type fixnum p))
           (loop repeat (1- n)
                 do (loop while (and (< p end) (,blank-p (aref text p))) do (incf p))
                    (loop while (and (< p end) (not (,blank-p (aref text p)))) do (incf p)))
           (loop while (and (< p end) (,blank-p (aref text p))) do (incf p))
           (when (< p end)
             (let ((e p))
               (declare (type fixnum e))
               (loop while (and (< e end) (not (,blank-p (aref text e)))) do (incf e))
               (values p e))))
         (let ((p end))
           (declare (type fixnum p))
           (loop repeat (1- (- n))
                 do (loop while (and (> p start) (,blank-p (aref text (1- p)))) do (decf p))
                    (loop while (and (> p start) (not (,blank-p (aref text (1- p))))) do (decf p)))
           (loop while (and (> p start) (,blank-p (aref text (1- p)))) do (decf p))
           (when (> p start)
             (let ((s p))
               (declare (type fixnum s))
               (loop while (and (> s start) (not (,blank-p (aref text (1- s))))) do (decf s))
               (values s p)))))))

(define-field-bounds field-bounds tuatara.text:octets space-or-tab-octet-p)
(define-field-bounds text-field-bounds simple-string space-or-tab-char-p)

(defun digit-value (octet)
  "The value of OCTET as a digit of up to base 36, or NIL."
  (cond ((<= 48 octet 57) (- octet 48))
        ((<= 97 (fold-octet octet) 122) (+ 10 (- (fold-octet octet) 97)))
        (t nil)))

(defun field-number (octets start end)
  "The number written at START of OCTETS, read no further than END, as a
double-float: 0x and hexadecimal digits, else an optional sign and digits in
*SORT-NUMERIC-BASE*, in base 10 with a fraction and an exponent too; 0 when
none is there. A leading zero does not make a number octal, so zero-padded
numbers sort as the numbers they are."
  (declare (type tuatara.text:octets octets) (type fixnum start end))
  (let ((p start) (sign 1) (base *sort-numeric-base*))
    (declare (type fixnum p))
    (when (and (< p end) (member (aref octets p) '(43 45)))
      (when (= (aref octets p) 45) (setf sign -1))
      (incf p))
    (when (and (< (1+ p) end) (= (aref octets p) 48) (member (aref octets (1+ p)) '(120 88)))
      (setf base 16)
      (incf p 2))
    ;; past 20 significant digits, more than a double holds, only their count matters
    (let ((whole 0) (digits 0) (kept 0) (shift 0))
      (declare (type fixnum digits kept shift))
      (loop while (< p end)
            do (let ((d (digit-value (aref octets p))))
                 (unless (and d (< d base)) (return))
                 (if (< kept 20)
                     (progn (setf whole (+ (* whole base) d))
                            (when (plusp whole) (incf kept)))
                     (incf shift))
                 (incf digits)
                 (incf p)))
      (let ((value whole) (exponent 0))
        (when (= base 10)
          (when (and (< p end) (= (aref octets p) 46))
            (incf p)
            (let ((scale 1))
              (loop while (and (< p end) (<= 48 (aref octets p) 57))
                    do (when (< kept 20)
                         (setf scale (* scale 10) value (+ value (/ (- (aref octets p) 48) scale)))
                         (when (plusp value) (incf kept)))
                       (incf digits)
                       (incf p))))
          (when (and (plusp digits) (< (1+ p) end) (member (aref octets p) '(101 69)))
            (let ((q (1+ p)) (exponent-sign 1) (exponent-digits 0))
              (declare (type fixnum q))
              (when (and (< q end) (member (aref octets q) '(43 45)))
                (when (= (aref octets q) 45) (setf exponent-sign -1))
                (incf q))
              (loop while (and (< q end) (<= 48 (aref octets q) 57))
                    do (setf exponent (min 400 (+ (* exponent 10) (- (aref octets q) 48)))
                             exponent-digits (1+ exponent-digits))
                       (incf q))
              (unless (plusp exponent-digits) (setf exponent 0))
              (setf exponent (* exponent-sign exponent)))))
        (setf value (* value (expt base (max -400 (min 1100 (+ shift (if (= base 10) exponent 0)))))))
        (cond ((zerop digits) 0d0)
              ;; past what a double holds: the largest there is, of the sign
              ((> value most-positive-double-float)
               (if (minusp sign) most-negative-double-float most-positive-double-float))
              (t (coerce (* sign value) 'double-float)))))))

(defun column-bounds (octets start end from to &optional (tab-width 8))
  "Where the text in display columns FROM below TO of the line from START below
END of OCTETS begins and ends: a tab reaches the next multiple of TAB-WIDTH,
other characters take the columns the display gives them."
  (declare (type tuatara.text:octets octets) (type fixnum start end from to tab-width))
  (let ((column 0) (p start) (key-start nil) (before 0))
    (declare (type fixnum column p before))
    (loop while (< p end)
          do (when (and (null key-start) (>= column from)) (setf key-start p))
             (when (>= column to) (return))
             (multiple-value-bind (code length) (tuatara.text:octets-decode octets p end)
               (multiple-value-bind (columns next) (tuatara.display:advance-column code column before tab-width nil)
                 (incf column columns)
                 (setf before next))
               (incf p length)))
    (values (or key-start p) p)))
