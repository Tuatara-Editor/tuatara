;;;; src/runtime/debug.lisp --- Reports for debug mode: what the machinery says when asked.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; While debug mode is on, code anywhere says what it is doing with
;;;; DEBUG-REPORT: the report is queued, stamped with the time and the thread
;;;; that made it, and the editor shows it in *Debug*; it is written at once to
;;;; the debug log in the cache directory too, which a crash or a hang cannot
;;;; keep it from. While it is off a report costs one look at a variable, its
;;;; text not even made, so reports stay in the code for good.

(in-package #:tuatara.runtime)

(defvar *debug-on* nil
  "True while debug mode is on: what DEBUG-REPORT is given is kept, to be shown
in *Debug*.")

(defvar *debug-start* (get-internal-real-time)
  "When the reports' times count from, in internal time units: the start of the
editor.")

(defvar *debug-reports* (sb-concurrency:make-queue :name "debug reports")
  "The reports made and not yet shown in *Debug*, oldest first: each (TIME
THREAD TOPIC TEXT AT), TIME in internal time units, THREAD the name of the
thread that made it, AT the time of day (CLOCK-MILLISECONDS).")

(defconstant +debug-reports-most+ 5000
  "The most reports kept for *Debug* while nothing shows them; the oldest go
first, the debug log on disk keeping them all.")

(sb-ext:defglobal **debug-reports-counted** (list 0)
  "About how many reports *DEBUG-REPORTS* holds, in its car: counted up as
they are queued, from 0 again when it is found empty, and counted afresh
when it passes +DEBUG-REPORTS-MOST+.")

(defun hold-debug-reports-down ()
  "When *DEBUG-REPORTS* holds more than +DEBUG-REPORTS-MOST+ reports, nothing
having shown them, take the oldest tenth away and queue a report saying how
many went. Counted afresh only once in a tenth of the most, so a report
costs O(1) on the whole."
  (let ((counted **debug-reports-counted**))
    (when (> (sb-ext:atomic-incf (car counted)) +debug-reports-most+)
      (let ((held (sb-concurrency:queue-count *debug-reports*)))
        (if (<= held +debug-reports-most+)
            (setf (car counted) held)
            (let ((dropped (loop repeat (floor +debug-reports-most+ 10)
                                 while (sb-concurrency:dequeue *debug-reports*)
                                 count t)))
              (setf (car counted) (- held dropped -1))
              (sb-concurrency:enqueue (list (get-internal-real-time) (sb-thread:thread-name sb-thread:*current-thread*)
                                            :debug (format nil "~:d earlier reports left out here, nothing showing ~
                                                                them; the debug log holds them" dropped)
                                            (clock-milliseconds))
                                      *debug-reports*)))))))

(defvar *debug-log-path* nil
  "The file the reports of debug mode are written to as they are made, the
debug log (debug.log in the cache directory); NIL for none.")

(defvar *debug-log-stream* nil
  "The debug log, open while debug mode is on; NIL otherwise.")

(defvar *debug-log-lock* (sb-thread:make-mutex :name "debug log")
  "Held while a report is written to the debug log.")

(defvar *debug-log-begun* nil
  "True once this session began its debug log, the ones before kept aside.")

(defmacro debug-report (topic control &rest arguments)
  "While debug mode is on, keep a report for *Debug*: TOPIC, a keyword saying
what it is about (:parse, :rules, :job, :file, :redisplay, :gc, :error), and
the text FORMAT makes of CONTROL and ARGUMENTS. While it is off nothing is
evaluated but the look at *DEBUG-ON*. While a secret is at hand
\(*SECRET-AT-HAND*) each text among ARGUMENTS is written as its length alone
\(SECRET-FREE); one that holds no secret is kept when written as
\(SAFE-TO-REPORT FORM), and so is what (FAILURE-WORDS ...) gives."
  `(when *debug-on*
     (queue-debug-report ,topic (format nil ,control
                                        ,@(loop for argument in arguments
                                                collect (cond ((constantp argument) argument)
                                                              ((and (consp argument)
                                                                    (member (first argument)
                                                                            '(safe-to-report failure-words)))
                                                               argument)
                                                              (t `(shown-in-report ,argument))))))))

(declaim (inline safe-to-report))
(defun safe-to-report (value)
  "VALUE itself. Around an argument of DEBUG-REPORT it says that VALUE holds
nothing of a secret, so that it is written as it is with one at hand: the
names of the calls under way, a word of the editor's own."
  value)

(defun debug-report-line (report)
  "REPORT, as DEBUG-REPORT queues it (TIME THREAD TOPIC TEXT AT), as a line of
*Debug* and the debug log: the time of day to the millisecond (TIME-STAMP), the
seconds since the start, the thread (without a leading \"tuatara \", what a
variable marked secret holds left out, then cut to the 12 columns it has), the
topic and the text, its control characters shown and its lines after the first
begun with a tab (ESCAPE-CONTROLS)."
  (destructuring-bind (time thread topic text at) report
    (format nil "~a ~10,3f  ~12a ~10a ~a"
            (time-stamp at t)
            (float (/ (- time *debug-start*) internal-time-units-per-second) 1d0)
            (let* ((name (secrets-hidden (or thread "")))
                   (name (if (and (> (length name) 8) (string= "tuatara " name :end2 8)) (subseq name 8) name)))
              (subseq name 0 (min 12 (length name))))
            (string-downcase (symbol-name topic)) (escape-controls text nil :lines))))

(defun queue-debug-report (topic text)
  "Queue TEXT about TOPIC to be shown in *Debug*, stamped with the time and the
thread (DEBUG-REPORT), write it to the debug log at once, and wake the editor
to show it. A text held by a variable marked secret is left out of it
\(SECRETS-HIDDEN). While nothing shows them, at most about
+DEBUG-REPORTS-MOST+ are kept for *Debug*."
  (let ((report (list (get-internal-real-time) (sb-thread:thread-name sb-thread:*current-thread*) topic
                      (secrets-hidden text) (clock-milliseconds))))
    (when (sb-concurrency:queue-empty-p *debug-reports*)
      (setf (car **debug-reports-counted**) 0))
    (sb-concurrency:enqueue report *debug-reports*)
    (hold-debug-reports-down)
    (let ((stream *debug-log-stream*))
      (when stream
        ;; made inside error handlers too: a write that fails in any way is let
        ;; go, as raising here would hide the error being reported
        (ignore-errors
         (sb-thread:with-mutex (*debug-log-lock*)
           (write-line (debug-report-line report) stream)
           (finish-output stream))))))
  ;; reports are made inside error handlers: a wake that fails is let go, as
  ;; saying it would make another report
  (ignore-errors (host-wake *host* '()))
  nil)

(defvar *secret-at-hand* nil
  "True while a secret is in the calls under way (a passphrase, a text to be
encrypted or just decrypted): the calls written to the debug log then show
their strings and octets by their length alone (BACKTRACE-LINES).")

(defgeneric host-secret-buffer-p (host buffer)
  (:documentation "True when BUFFER's text is kept secret (decrypted), so that work on it counts as
a secret at hand (SECRET-BUFFER-P). Without the files' code, which keeps that
of a buffer, none is.")
  (:method ((host host) buffer)
    (declare (ignore buffer))
    nil))

(defun secret-buffer-p (buffer)
  "True when BUFFER, a buffer or NIL, holds text kept secret (decrypted), so
that work on it is to keep it out of the debug log as *SECRET-AT-HAND* does."
  (and buffer (host-secret-buffer-p *host* buffer) t))

(defun secret-free (value &optional (depth 0))
  "VALUE with each string or vector of octets in it written as its length
alone, a character as ?, and every other object but a number or a symbol as
its kind, as what the debug log shows while a secret is at hand. A list ends
at its last whole element, what follows a dot left out."
  (typecase value
    (string (make-symbol (format nil "#<~d characters>" (length value))))
    ((vector (unsigned-byte 8)) (make-symbol (format nil "#<~d octets>" (length value))))
    (cons (if (> depth 3)
              (make-symbol "#<...>")
              (loop for rest = value then (cdr rest)
                    while (consp rest) collect (secret-free (car rest) (1+ depth)))))
    ((or number symbol) value)
    (character #\?)
    (t (make-symbol (format nil "#<a ~(~a~)>" (type-of value))))))

(defun shown-in-report (value)
  "VALUE, an argument of DEBUG-REPORT, as the report shows it: itself, or while
a secret is at hand (*SECRET-AT-HAND*) without its texts (SECRET-FREE)."
  (if *secret-at-hand* (secret-free value) value))

(defun write-error-log (words)
  "Write WORDS, one line or more, on the standard error, which while the editor
runs is a log that is kept: stderr.log, or a daemon's own. A text held by a
variable marked secret is left out (SECRETS-HIDDEN). What a condition says is
in WORDS only as FAILURE-WORDS gives it."
  (format *error-output* "~&~a~%" (secrets-hidden words))
  (finish-output *error-output*))

(defun backtrace-lines (&key (count 60) stop (package *package*))
  "The calls under way now, innermost first, as a list of strings, each printed
short, names as PACKAGE sees them, at most COUNT; those of the signalling
itself left out, and those from the first whose call is to the function named
STOP, a symbol, or to a function made inside it, on. While a secret is at
hand (*SECRET-AT-HAND*), each call shows its function alone, never what it
was given; a text held by a variable marked secret is never shown
\(SECRETS-HIDDEN)."
  (let ((lines '()))
    (ignore-errors
     (let ((*print-length* 8) (*print-level* 3) (*print-circle* t) (*print-pretty* nil) (*print-readably* nil)
           (*package* package))
       (dolist (call (sb-debug:list-backtrace :count (+ count 12) :argument-limit 8))
         (push (handler-case
                   ;; a call's line of the log: its first 300 characters
                   (let ((text (prin1-to-string (if (and *secret-at-hand* (consp call)) (list (first call)) call))))
                     (substitute #\Space #\Newline
                                 (told-start 300 (lambda (most) (subseq text 0 (min (length text) most))))))
                 (error () "#<a call that cannot be printed>"))
               lines))))
    (let* ((lines (nreverse lines))
           (signalled (position-if (lambda (line)
                                     (or (eql 0 (search "(SB-KERNEL::%SIGNAL " line)) (eql 0 (search "(SIGNAL " line))
                                         (eql 0 (search "(ERROR " line))))
                                   lines :end (min 12 (length lines))))
           (lines (if signalled (nthcdr (1+ signalled) lines) lines))
           (call (and stop (cl-ppcre:create-scanner
                            (let ((name (format nil
                                                "(?:[^\\s():]+::?)?~a"
                                                (cl-ppcre:quote-meta-chars (symbol-name stop)))))
                              ;; (STOP ...), or ((LAMBDA () :IN STOP)) and the like
                              (format nil "^\\((?:~a[\\s)]|\\((?:LAMBDA|FLET|LABELS) [^\\n]*:IN ~a\\))" name name)))))
           (end (or (and call (position-if (lambda (line) (cl-ppcre:scan call line)) lines)) (length lines))))
      (subseq lines 0 (min count end)))))

(defun set-debug (on)
  "Switch debug mode on when ON is true, else off: on, the debug log is opened
(OPEN-DEBUG-LOG), off, closed. Returns ON."
  (sb-thread:with-mutex (*debug-log-lock*)
    (cond ((and on (null *debug-log-stream*))
           (setf *debug-log-stream* (open-debug-log)))
          ((and (not on) *debug-log-stream*)
           (handler-case (close *debug-log-stream*)
             (stream-error () nil))
           (setf *debug-log-stream* nil))))
  (setf *debug-on* (and on t)))
