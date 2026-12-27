;;;; test/stamps.lisp --- The time before each line of *Messages*, the debug log and a session's log.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defmacro with-time-zone ((name) &body body)
  "Run BODY with the C library keeping local time in the zone NAME, TZ then put back."
  (let ((old (gensym "OLD")))
    `(let ((,old (sb-posix:getenv "TZ")))
       (sb-posix:setenv "TZ" ,name 1)
       (unwind-protect (progn ,@body)
         (if ,old (sb-posix:setenv "TZ" ,old 1) (sb-posix:unsetenv "TZ"))
         (sb-alien:alien-funcall (sb-alien:extern-alien "tzset" (function sb-alien:void)))))))

(defun stamp-of (hour minute second day month year &optional (milliseconds 0))
  "The time stamp of the moment given in universal time."
  (uiop:symbol-call '#:tuatara.runtime '#:time-stamp
                    (* 1000 (- (encode-universal-time second minute hour day month year 0) 2208988800))
                    (plusp milliseconds)))

(define-test stamps)

(define-test (stamps zones)
  ;; local time with the offset of the moment itself: winter and summer, a zone half an hour off, one
  ;; behind universal time, universal time itself as +00:00
  (with-time-zone ("Europe/Stockholm")
    (is string= "2026-12-24T10:11:35+01:00" (stamp-of 9 11 35 24 12 2026))
    (is string= "2026-07-01T14:00:00+02:00" (stamp-of 12 0 0 1 7 2026))
    ;; the second before summer time and the first of it
    (is string= "2026-03-29T01:59:59+01:00" (stamp-of 0 59 59 29 3 2026))
    (is string= "2026-03-29T03:00:00+02:00" (stamp-of 1 0 0 29 3 2026))
    ;; a clock set back gives the earlier time
    (is string= "2026-03-29T01:59:58+01:00" (stamp-of 0 59 58 29 3 2026)))
  (with-time-zone ("Asia/Kolkata")
    (is string= "2026-12-24T14:41:36+05:30" (stamp-of 9 11 36 24 12 2026)))
  (with-time-zone ("America/St_Johns")
    (is string= "2026-12-24T05:41:37-03:30" (stamp-of 9 11 37 24 12 2026)))
  (with-time-zone ("UTC")
    (is string= "2026-12-24T09:11:38+00:00" (stamp-of 9 11 38 24 12 2026))))

(define-test (stamps milliseconds)
  (with-time-zone ("Europe/Stockholm")
    (is string= "2026-12-24T10:11:39.008+01:00"
        (uiop:symbol-call '#:tuatara.runtime '#:time-stamp
                          (+ 8 (* 1000 (- (encode-universal-time 39 11 9 24 12 2026 0) 2208988800))) t))))

(define-test (stamps messages)
  ;; a line: the time, two blanks, the message, which is shown without it in the echo area
  (fresh-log "*Messages*")
  (is string= "Saved" (tuatara.command:message "Saved"))
  (is = 1 (length (log-lines)))
  (true (cl-ppcre:scan (format nil "^~a  Saved$" *stamp-pattern*) (first (log-lines))) "~s" (first (log-lines)))
  ;; said again: counted, with the time it was last said
  (let ((first (subseq (first (log-lines)) 0 25)))
    (sleep 1.1)
    (tuatara.command:message "Saved")
    (is = 1 (length (log-lines)))
    (true (cl-ppcre:scan (format nil "^~a  Saved \\[2 times\\]$" *stamp-pattern*) (first (log-lines))))
    (true (string< first (first (log-lines)))))
  (tuatara.command:message "Saved")
  (tuatara.command:message "Other")
  (tuatara.command:message "Saved")
  (is equal '("Saved [3 times]" "Other" "Saved") (mapcar (lambda (line) (subseq line 27)) (log-lines))))

(define-test (stamps messages-of-several-lines)
  ;; the time on the first line, the others lined up under it
  (fresh-log "*Messages*")
  (tuatara.command:log-message (format nil "one~%two~%~%three"))
  (tuatara.command:log-message "three")
  (let ((pad (make-string 27 :initial-element #\Space))
        (lines (log-lines)))
    (is = 5 (length lines))
    (true (cl-ppcre:scan (format nil "^~a  one$" *stamp-pattern*) (first lines)))
    (is equal (list (format nil "~atwo" pad) "" (format nil "~athree" pad)) (subseq lines 1 4))
    (true (cl-ppcre:scan (format nil "^~a  three$" *stamp-pattern*) (fifth lines)))))

(define-test (stamps said-on-another-thread)
  ;; a message from another thread has the time it was said, not the time it was taken in
  (multiple-value-bind (f editor) (run-keys "" :text "")
    (declare (ignore f))
    ;; begun once the session is over: what an editor says as it starts, the first of a process more, is not counted
    (fresh-log "*Messages*")
    (setf tuatara.command::*running-editor* (cons editor sb-thread:*current-thread*))
    (unwind-protect
         (progn
           (sb-thread:join-thread
            (sb-thread:make-thread (lambda ()
                                     (tuatara.command:message "shown from a thread")
                                     (tuatara.command:log-message "kept from a thread"))))
           (sleep 1.1)
           (tuatara.command::take-in-thread-messages editor))
      (setf tuatara.command::*running-editor* nil)))
  (tuatara.command:message "said after")
  (let ((lines (log-lines)))
    (is = 3 (length lines))
    (true (every (lambda (line) (cl-ppcre:scan (format nil "^~a  " *stamp-pattern*) line)) lines))
    (true (string< (subseq (first lines) 0 25) (subseq (third lines) 0 25)))
    (true (string< (subseq (second lines) 0 25) (subseq (third lines) 0 25)))))

(define-test (stamps gathered-by-a-job)
  ;; a job's messages, said once it is taken in, keep the time they were said
  (let ((tuatara.command::*messages-gathered* (list '())))
    (tuatara.command:message "from the job")
    (let ((said (first (car tuatara.command::*messages-gathered*))))
      (true (consp said))
      (is string= "from the job" (and (consp said) (cdr said)))
      (true (and (consp said) (integerp (car said)))))))

(define-test (stamps times-set-back)
  ;; the times in a log are in the dim face of lists, the words are not
  (fresh-log "*Messages*")
  (tuatara.command:message "Saved")
  (multiple-value-bind (f editor) (run-keys "C-h e" :text "" :width 60 :height 10)
    (declare (ignore editor))
    (let ((row (loop for row below 10
                     when (search "  Saved" (tuatara.frontend.fake:fake-screen-line f row)) return row)))
      (true row)
      (when row
        (true (member :list-dim (faces-at f row 0)))
        (true (member :list-dim (faces-at f row 24)))
        (false (member :list-dim (faces-at f row 27)))))))

(define-test (stamps debug-log-columns)
  ;; the time to the millisecond, then the seconds since the start, the thread and the topic in columns
  (drain-debug-reports)
  (let ((tuatara.runtime:*debug-on* t))
    (tuatara.runtime:debug-report :command "save-buffer (C-x C-s)"))
  (let ((line (tuatara.runtime:debug-report-line (sb-concurrency:dequeue tuatara.runtime:*debug-reports*))))
    (true (cl-ppcre:scan (concatenate 'string "^\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\d\\.\\d{3}[+-]\\d\\d:\\d\\d"
                                      " [ \\d]{5}\\d\\.\\d{3}  .{12} command    save-buffer \\(C-x C-s\\)$")
                         line)
          "~s" line))
  (drain-debug-reports))

(define-test (stamps session-and-ending)
  ;; the lines a session's log gets from Tuatara begin with the time too
  (with-test-directory (dir :in-cache t)
    (let ((tuatara-user:*cache-directory* (namestring dir)))
      (sb-posix:close (tuatara.io:session-log "a test"))
      (let ((text (file-text (merge-pathnames "stderr.log" dir))))
        (true (cl-ppcre:scan (format nil "^~a  Tuatara .*, a test, process \\d+, began\\n" *stamp-pattern*) text)
              "~s" text))))
  (let ((written (with-output-to-string (*error-output*)
                   (tuatara.defaults::say-ending "~a ends" "Tuatara"))))
    (true (cl-ppcre:scan (format nil "^~a  Tuatara ends\\n$" *stamp-pattern*) written) "~s" written)))
