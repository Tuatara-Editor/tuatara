;;;; src/runtime/stamp.lisp --- The time before each line of a log, as RFC 3339 writes it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; *Messages*, *Debug*, *Notifications*, the debug log and a session's log
;;;; begin their lines with the local time and its offset from universal time,
;;;; 2026-12-24T10:11:35+01:00, from here. The C library works it out, its time
;;;; zone read again first (tzset), so summer time and a zone changed while the
;;;; editor runs are seen. The text of the latest second asked for is kept, so
;;;; a line costs that once a second at most.

(in-package #:tuatara.runtime)

(define-c-function ("tzset" %tzset) :void)
(define-c-function ("localtime_r" %localtime-r) :pointer (seconds :pointer) (broken-down :pointer))

(defun clock-milliseconds ()
  "The time now by the system's clock, in milliseconds since the start of 1970
in universal time."
  (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
    (+ (* seconds 1000) (floor microseconds 1000))))

(defun local-stamp-text (seconds)
  "SECONDS since the start of 1970 as local time and its offset,
2026-12-24T10:11:35+01:00, in universal time +00:00."
  (%tzset)
  (sb-alien:with-alien ((at (sb-alien:signed 64))
                        ;; struct tm: nine ints, then from octet 40 the offset in seconds
                        (tm (array (sb-alien:signed 64) 8)))
    (setf at seconds)
    (%localtime-r (sb-alien:alien-sap (sb-alien:addr at)) (sb-alien:alien-sap tm))
    (let ((sap (sb-alien:alien-sap tm)))
      (flet ((field (index) (sb-sys:signed-sap-ref-32 sap (* 4 index))))
        (let ((offset (round (sb-sys:signed-sap-ref-64 sap 40) 60)))
          (multiple-value-bind (hours minutes) (floor (abs offset) 60)
            (coerce (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d~c~2,'0d:~2,'0d"
                            (+ 1900 (field 5)) (1+ (field 4)) (field 3) (field 2) (field 1) (field 0)
                            (if (minusp offset) #\- #\+) hours minutes)
                    'simple-base-string)))))))

(sb-ext:defglobal **latest-stamp** (cons nil "")
  "The second TIME-STAMP was last asked for and its text, (SECONDS . TEXT),
replaced whole, so that any thread may read it.")

(defun time-stamp (at &optional milliseconds-too)
  "The time AT, milliseconds since the start of 1970 (CLOCK-MILLISECONDS), as
RFC 3339 writes local time: 2026-12-24T10:11:35+01:00, or with
MILLISECONDS-TOO, 2026-12-24T10:11:35.408+01:00. The offset is that of the
moment itself, summer time counted. The text is shared: it must not be
changed. Complexity: O(1), with nothing made in a second already asked for
but the 29 characters that MILLISECONDS-TOO takes."
  (multiple-value-bind (seconds milliseconds) (floor at 1000)
    (let* ((latest **latest-stamp**)
           (text (if (eql (car latest) seconds)
                     (cdr latest)
                     (cdr (setf **latest-stamp** (cons seconds (local-stamp-text seconds)))))))
      (declare (type simple-base-string text))
      (if milliseconds-too
          (let ((long (make-string 29 :element-type 'base-char)))
            (replace long text :end2 19)
            (setf (char long 19) #\.
                  (char long 20) (digit-char (floor milliseconds 100))
                  (char long 21) (digit-char (mod (floor milliseconds 10) 10))
                  (char long 22) (digit-char (mod milliseconds 10)))
            (replace long text :start1 23 :start2 19))
          text))))

(defun stamped (text &optional (at (clock-milliseconds)))
  "TEXT as a log keeps it: the time AT (TIME-STAMP), two blanks, TEXT, and each
line of TEXT after the first indented to line up with the first. O(length of
TEXT)."
  (let ((stamp (time-stamp at)))
    (if (find #\Newline text)
        (with-output-to-string (out)
          (write-string stamp out)
          (write-string "  " out)
          (loop for (c next) on (coerce text 'list)
                do (write-char c out)
                   (when (and (char= c #\Newline) next (char/= next #\Newline))
                     (loop repeat (+ (length stamp) 2) do (write-char #\Space out)))))
        (concatenate 'string stamp "  " text))))

(defun stamp-length (char-at)
  "How many characters the time and the two blanks before a line of a log take
\(STAMPED), with or without milliseconds; NIL when the line begins with no
time. CHAR-AT is a function of an index giving the line's character there, or
NIL past its end."
  (declare (type function char-at))
  (flet ((at-p (index c) (eql (funcall char-at index) c)))
    (when (and (at-p 4 #\-) (at-p 7 #\-) (at-p 10 #\T) (at-p 13 #\:) (at-p 16 #\:))
      (let ((sign (if (at-p 19 #\.) 23 19)))
        (when (and (or (at-p sign #\+) (at-p sign #\-))
                   (at-p (+ sign 3) #\:) (at-p (+ sign 6) #\Space) (at-p (+ sign 7) #\Space))
          (+ sign 8))))))
