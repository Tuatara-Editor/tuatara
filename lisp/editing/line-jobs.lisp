;;;; lisp/editing/line-jobs.lisp --- Work over the lines of a text, in the background when large.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The pieces a job over lines is made of: the line it reads at a time
;;;; (LINE-SLICE), the records of several lines made of those
;;;; (MAP-PIECE-RECORDS), and the functions that give each line a new text or none
;;;; (CHANGE-LINES, REWRITE-LINES), which flush-lines, keep-lines, join-line
;;;; and the case and comment commands use on large text. START-LINE-JOB, which
;;;; runs them, is in lisp/editing/rewrites.lisp.

(in-package #:tuatara.defaults)

;;; The line read at a time

(declaim (inline block-octet))
(defun block-octet (rope block block-start block-end p)
  "The octet at offset P of ROPE: from BLOCK, the octets from BLOCK-START below
BLOCK-END, when it holds it."
  (if (and (>= p block-start) (< p block-end))
      (aref block (- p block-start))
      (tuatara.text:rope-octet rope p)))

(define-record (line-slice (:constructor make-line-slice (rope)) (:copier nil))
  "A line of ROPE as work over lines reads it (START-LINE-JOB, MAP-PIECE-LINES):
START its first octet, END where its text ends (before its newline, or the
carriage return before that), NEXT the next line's start. BLOCK holds the
octets read around it, ROPE's from BLOCK-START below BLOCK-END, which
SLICE-OCTET and SLICE-OCTETS read the line from. One slice is filled again for
each line in turn: it is not kept."
  (rope nil :documentation "The text SLICE is a line of.")
  (start 0 :type fixnum :documentation "Where the line of SLICE starts.")
  (end 0 :type fixnum :documentation "Where the text of the line of SLICE ends, before its line end.")
  (next 0 :type fixnum :documentation "Where the line after the one of SLICE starts, or the end of the text.")
  (block nil :documentation "The octets read around the line of SLICE.")
  (block-start 0 :type fixnum :documentation "Where the octets read around the line of SLICE start in its text.")
  (block-end 0 :type fixnum :documentation "Where the octets read around the line of SLICE end in its text."))

(declaim (inline slice-octet))
(defun slice-octet (slice p)
  "The octet at offset P of the text SLICE is a line of: from the octets read
around the line when they hold it."
  (block-octet (line-slice-rope slice) (line-slice-block slice)
               (line-slice-block-start slice) (line-slice-block-end slice) p))

(defun slice-octets (slice &optional (from (line-slice-start slice)) (to (line-slice-end slice)))
  "Three values, octets holding the text SLICE is a line of from FROM below
TO and where that starts and ends in them. By default it is the line's text
without its line end. The octets are those read around the line when they
hold it, else the text read now."
  (declare (type fixnum from to))
  (let ((block-start (line-slice-block-start slice)))
    (if (and (>= from block-start) (<= to (line-slice-block-end slice)))
        (values (line-slice-block slice) (- from block-start) (- to block-start))
        (values (tuatara.text:rope-octets (line-slice-rope slice) :start from :end to) 0 (- to from)))))

(declaim (inline slice-next-line))
(defun slice-next-line (rope total crlf line-end block block-start block-end)
  "Where the line after the one ending at LINE-END of ROPE starts: past its
newline, and past the carriage return before it when carriage return and line
feed (CRLF); TOTAL, ROPE's length, after the last line. BLOCK holds ROPE's
octets from BLOCK-START below BLOCK-END."
  (declare (type fixnum total line-end))
  (cond ((>= line-end total) total)
        ((and crlf
              (= 13 (block-octet rope block block-start block-end line-end))
              ;; a carriage return no newline follows ends its line alone
              (< (1+ line-end) total)
              (= 10 (block-octet rope block block-start block-end (1+ line-end))))
         (+ line-end 2))
        (t (1+ line-end))))

(defun map-piece-lines (function rope start end crlf &optional halt)
  "Call FUNCTION with a LINE-SLICE for each line of ROPE starting from START
below END, read a block at a time (carriage return and line feed (CRLF) when a
carriage return before a newline ends them). The slice and the block it holds,
one of a megabyte kept for reading into (TUATARA.TEXT:WITH-OCTET-BLOCK), are
filled again for each line: FUNCTION must not keep them. Stop when HALT,
checked now and then, answers true."
  (let ((n 0) (total (tuatara.text:rope-octet-length rope)) (slice (make-line-slice rope)))
    (declare (type fixnum n total))
    (tuatara.text:with-octet-block (reused (* 1024 1024))
      (block lines
        (tuatara.text:map-line-slices
         (lambda (line s e sc ec line-end block block-start block-end)
           (declare (ignore s e sc ec) (type fixnum line line-end block-start block-end))
           (when (and halt (zerop (logand (incf n) 1023)) (funcall halt)) (return-from lines))
           (setf (line-slice-start slice) line
                 (line-slice-end slice) line-end
                 (line-slice-next slice) (slice-next-line rope total crlf line-end block block-start block-end)
                 (line-slice-block slice) block
                 (line-slice-block-start slice) block-start
                 (line-slice-block-end slice) block-end)
           (funcall function slice))
         rope start end 0 0 :crlf crlf :octets t :block reused)))))

;;; The record read at a time

(defvar *rewrite-line-limit* (* 16 1024 1024)
  "Octets of a line a filter trying a column reads (LINES-DECODED): a longer
line is tried on its first that many, so that a line of gigabytes is never
held in memory whole. A search filter counts such lines on the mode line,
and flush-lines and keep-lines by a column then delete nothing.")

(defun csv-goes-on (delimiter)
  "A function telling whether a record of a CSV text, its fields separated by
DELIMITER, an octet, goes on past a line: given the line, a LINE-SLICE, and
whether a quoted field is open where it starts, true when one is open where it
ends. The line is read once, however long."
  (lambda (slice open)
    (let* ((rope (line-slice-rope slice)) (end (line-slice-end slice)) (line (line-slice-start slice))
           (start (if (zerop line) (min end (byte-order-mark-length rope 0)) line))
           (block-start (line-slice-block-start slice)))
      (declare (type fixnum start end line block-start))
      (if (and (>= start block-start) (<= end (line-slice-block-end slice)))
          (csv-octets-open-p (line-slice-block slice) (- start block-start) (- end block-start) delimiter open)
          (let ((quoted open))
            (do-csv-octets (b at quoted) (rope line end :delimiter delimiter))
            quoted)))))

(defun map-piece-records (function rope start end high crlf goes-on &optional halt (limit *rewrite-line-limit*))
  "Call FUNCTION with a LINE-SLICE for each record of ROPE that begins from START,
where one does, below END, as MAP-PIECE-LINES does for lines: the slice's start
is the record's, its end and next those of its last line. GOES-ON
\(RECORD-GOES-ON) tells whether a record goes on past a line. A record is read to
its end, past END too, but not past HIGH. Two values: where the last record
ended, and NIL, or where one begins that is not told, FUNCTION called neither
for it nor for any after it: a quoted field still open at HIGH, or more than
LIMIT octets further. Each line is read once. Stop when HALT answers true, as
there; the values then say nothing."
  (declare (type fixnum start end high limit) (type function function goes-on))
  (let ((open nil) (record start) (at start) (whole (make-line-slice rope)))
    (declare (type fixnum record at))
    (flet ((lines (from below)
             (map-piece-lines
              (lambda (slice)
                (let ((inside open) (next (line-slice-next slice)))
                  (setf open (funcall goes-on slice open))
                  (cond (open
                         (when (> (- next record) limit) (return-from map-piece-records (values record record))))
                        (inside
                         (setf (line-slice-start whole) record
                               (line-slice-end whole) (line-slice-end slice)
                               (line-slice-next whole) next
                               (line-slice-block whole) (line-slice-block slice)
                               (line-slice-block-start whole) (line-slice-block-start slice)
                               (line-slice-block-end whole) (line-slice-block-end slice))
                         (funcall function whole)
                         ;; the one that went on past END was the last
                         (when (>= next end) (return-from map-piece-records (values next nil))))
                        (t (funcall function slice)))
                  (setf at next)
                  (unless open (setf record next))))
              rope from below crlf halt)))
      (lines start (min end high))
      ;; the last record goes on past END
      (when (and open (< at high)) (lines at high)))
    (values record (and open record))))

;;; Lines given a new text or none

(defvar *sort-wait* 1/2
  "Seconds a sort or filter is waited for before it carries on in the background.")

(defun decode-into (octets start end holder)
  "Decode OCTETS from START below END into the string in the car of HOLDER,
a larger one put there first when it may not hold them; the number of
characters."
  (declare (type tuatara.text:octets octets) (type fixnum start end) (optimize speed))
  (assert (<= 0 start end (length octets)))
  (let ((needed (- end start)))
    (declare (type fixnum needed))
    (when (< (length (the (simple-array character (*)) (car holder))) needed)
      (setf (car holder) (make-string (min (* 2 needed) (+ needed 1048576)))))
    (let ((string (car holder)) (n 0) (i start))
      (declare (type (simple-array character (*)) string) (type fixnum n i))
      (loop while (< i end)
            ;; I is below END and N no more than NEEDED below, so nothing is looked up out of its bounds
            do (let ((b (locally (declare (optimize (safety 0))) (aref octets i))))
                 (declare (type (unsigned-byte 8) b))
                 (if (< b #x80)
                     (locally (declare (optimize (safety 0)))
                       (setf (schar string n) (code-char b) i (1+ i) n (1+ n)))
                     (multiple-value-bind (code length) (tuatara.text:octets-decode octets i end)
                       (declare (type fixnum code length))
                       (setf (schar string n) (code-char code) i (+ i length) n (1+ n))))))
      n)))

(defvar *reading-again* nil
  "True while a job's mapper is called again over text its pieces have done,
to follow positions onto what they wrote (REWRITE-WALK): what it counts was
counted then already.")

(defun thread-own (owned make)
  "This thread's own thing among OWNED, a cons whose car lists (THREAD .
THING): made by calling MAKE the first time a thread asks."
  (let ((thread sb-thread:*current-thread*))
    (or (cdr (assoc thread (car owned) :test #'eq))
        (let ((thing (funcall make)))
          (sb-ext:atomic-push (cons thread thing) (car owned))
          thing))))

(defun fate-line (fate limit gone changed long)
  "A function changing each line for START-LINE-JOB as FATE decides
\(REWRITE-LINES): the line's text decoded into a string each thread keeps,
FATE called on it, and the line deleted with its line end, given its new
text, or left as it is. A line of more than LIMIT octets is left as it is,
unread. The cars of GONE, CHANGED and LONG count the lines deleted, changed
and too long (TALLY-WITH-PIECE), but not when they are read again to follow positions onto
the job's result (*READING-AGAIN*). The rest of LONG is where the first line too
long starts, NIL when none is. Where the job goes by whole records
\(MAP-PIECE-RECORDS), a record is what a line is here."
  (let ((holders (list '()))
        (none (tuatara.text:make-octets 0)))
    (lambda (function slice)
      (let ((line (line-slice-start slice))
            (line-end (line-slice-end slice))
            (next (line-slice-next slice))
            (counting (not *reading-again*))
            (holder (thread-own holders (lambda () (list (make-string 256))))))
        (if (> (- line-end line) limit)
            (when counting
              (tally-with-piece long)
              (sb-ext:atomic-update (cdr long) (lambda (first) (if first (min first line) line))))
            (multiple-value-bind (octets at end) (slice-octets slice)
              (let* ((length (decode-into octets at end holder))
                     (new (funcall fate (car holder) length)))
                ;; a string grown for a long line is not kept for the short ones after it
                (when (> (length (car holder)) 1048576)
                  (setf (car holder) (make-string 256)))
                (cond ((null new)
                       (when counting (tally-with-piece gone))
                       (funcall function line next none))
                      ((stringp new)
                       (when counting (tally-with-piece changed))
                       (funcall function line line-end (tuatara.text:string-octets new)))))))))))

(defun too-long-words (count &optional (noun "line") line)
  "What is said of COUNT lines too long to read, after what was done to the
others: \"; N lines too long to look at left as they are\", or \"\" for none. NOUN
is what a line is called, and LINE, when given, the number of the line the first
of them was."
  (if (zerop count)
      ""
      (format nil "; ~:d ~a~p too long to look at left as ~:[they are~;it is~]~@[, ~a line ~:d~]"
              count noun count (= count 1) (and line (if (= count 1) "it was" "the first was")) line)))

(defun rewritten-edits (rope start end crlf per-line goes-on halt)
  "The changes PER-LINE (START-LINE-JOB) makes to the lines of ROPE from START
below END, a vector of edits in order (TUATARA.TEXT:MAKE-EDIT), or with GOES-ON
\(RECORD-GOES-ON) to its whole records there, up to the first that is not told
\(MAP-PIECE-RECORDS), whose start is then the second value, else NIL. Stops when
HALT, asked every few lines, as PER-LINE may take its time, answers true; the
values then say nothing."
  (let ((edits (make-array 16 :adjustable t :fill-pointer 0)) (untold nil) (n 0))
    (declare (type fixnum n))
    (flet ((change (slice)
             (when (and (zerop (logand (incf n) 15)) (funcall halt)) (return-from rewritten-edits nil))
             (funcall per-line
                      (lambda (a z new)
                        (when (or (< a z) (plusp (length new)))
                          (vector-push-extend (tuatara.text:make-edit a z (and (plusp (length new)) new)) edits)))
                      slice)))
      (if goes-on
          (setf untold (nth-value 1 (map-piece-records #'change rope start end end crlf goes-on halt)))
          (map-piece-lines #'change rope start end crlf halt)))
    (values (coerce edits 'simple-vector) untold)))

(defun rewrite-lines-here (buffer edits untold)
  "Make EDITS (REWRITTEN-EDITS), worked out from the text BUFFER has, at once on this
thread, as one change to undo: each an edit of its own, so that point and the
marks stay by the text they were at. Returns where UNTOLD, a place of the text
before them that nothing from there on was changed, is now, or NIL."
  (let ((size (tuatara.buffer:buffer-size buffer)))
    (when (plusp (length edits)) (tuatara.buffer:buffer-edit buffer edits))
    ;; nothing changed from there on: as far from the text's end as it was
    (and untold (- (tuatara.buffer:buffer-size buffer) (- size untold)))))

(defparameter *rewrite-lines-at-once* 1000
  "The most lines REWRITE-LINES changes at once on the editor's thread; more
are changed in the background, waited for a moment so that quick work looks
done at once, since the function asked of each line, a package's, may take
its time.")

(defun record-around (rope line goes-on)
  "Where the record of ROPE holding the line that starts at LINE begins, and
where the line after it starts, two values: read from a megabyte before LINE at
most, a record taken to begin there (RECORD-SCAN-ANCHOR). GOES-ON
\(RECORD-GOES-ON) tells whether a record goes on past a line. One that is not
told is the one line. Complexity: O(the octets read)."
  (let ((start line) (after nil))
    (map-piece-records (lambda (record)
                         (when (> (line-slice-next record) line)
                           (setf start (line-slice-start record) after (line-slice-next record))))
                       rope (record-scan-anchor rope line nil) (1+ line) (tuatara.text:rope-octet-length rope)
                       nil goes-on)
    (values start (or after (min (tuatara.text:rope-octet-length rope) (1+ (tuatara.text:rope-line-end rope line)))))))

(defun lines-touched (rope from to)
  "Where the lines of ROPE from the one holding FROM to the one holding TO start
and end, two values."
  (values (tuatara.text:rope-line-start rope from)
          (min (tuatara.text:rope-octet-length rope) (1+ (tuatara.text:rope-line-end rope to)))))

(defun rewritten-edits-waiting (rope low high crlf per-line goes-on prepare ends cut-slow)
  "What REWRITTEN-EDITS gives for the lines of ROPE from LOW below HIGH, as a list,
PREPARE, when not NIL, called first (CHANGE-LINES-FITTING): worked out on this
thread while that is quick, else on one of its own, waited for with the editor
reading keys (LOOKED-FOR-WAITING). What PER-LINE counts (TALLY-WITH-PIECE) is
counted once all is worked out. NIL, said, when \\`C-g' stopped it; with CUT-SLOW
true, :SLOW when one call of a pattern takes long or goes too deep."
  (flet ((work (halt)
           (counting-once-done
            (lambda ()
              (when prepare (funcall prepare rope low high halt ends))
              (let ((worked (multiple-value-list (rewritten-edits rope low high crlf per-line goes-on halt))))
                (and (not (funcall halt)) worked))))))
    (handler-case
        (multiple-value-bind (worked stopped)
            (looked-for-waiting (lambda (halt)
                                  (if cut-slow
                                      (multiple-value-bind (worked cut)
                                          (tuatara.runtime:stoppable-work
                                              ((list nil) :slow tuatara.runtime:*slow-call-seconds*)
                                            (work halt))
                                        (or worked (and (eq cut :slow) :slow)))
                                      (work halt)))
                                "Looking through the lines")
          (cond ((or (null worked) (eq stopped :stopped)) (message "Stopped: the lines are as they were") nil)
                (t worked)))
      (tuatara.runtime:too-deep (why)
        (refuse "Could not change the lines: ~a" (tuatara.runtime:failure-words why :said t))))))

(defun change-lines-fitting (buffer from to make-per-line
                             &rest job &key prepare doing (here *rewrite-threshold*) lines ends goes-on ask
                             &allow-other-keys)
  "Change the lines of BUFFER from the one holding FROM to the one holding TO
as START-LINE-JOB does, JOB its other arguments, where it fits: at once on this
thread up to HERE octets (REWRITE-LINES-HERE), *REWRITE-THRESHOLD* as standard,
and LINES lines when given, else in the background on all but two cores. A
buffer whose text never goes to disk (an encrypted file's) is changed at once
up to HERE octets whatever its lines, and past them not in the background, but
refused, saying so (TOO-LARGE-HERE-P with DOING). PREPARE, when given, is
called first with the text, where its lines start and end, a function of none
answering true once the work is stopped, and how records end when ENDS is given
\(RECORD-ENDS), else NIL. A pattern slow on the text, or too deep for it, has all
of it done in the background, or for a text that never goes to disk, waited for.
What is done at once is worked out before anything is changed; when it takes
long it is waited for (LOOKED-FOR-WAITING), and \\`C-g' stops it with the lines
as they were. One change to undo either way. With ENDS true (RECORD-ENDS), the
lines are those of whole records, told from the text's start (RECORDS-TOLD), in
the background when that takes long; with GOES-ON PER-LINE is given each record
whole (START-LINE-JOB). From a record that is not told on, nothing is changed.
ASK, when given, is called on the editor's thread once it is known what changes
and before it is changed, when anything is: a function of a function of none that
answers true when the text is no longer the one looked at. It returns NIL for the
change to be made, or words saying why it is not, which are said; \\`C-g' in a
question of its own leaves the lines as they are.
Returns :DONE once done at once, the job, :QUEUED (QUEUE-IF-BUSY), or NIL when
refused or stopped, which is said. With :DONE, where a record that is not told
begins, or NIL, is the second value (REWRITE-LINES-HERE)."
  (let* ((version (tuatara.buffer:buffer-version buffer))
         (rope (tuatara.text:version-rope version))
         (in-memory (tuatara.io:buffer-plaintext-p buffer))
         (scratch (tuatara.io:buffer-scratch-directory buffer))
         (known (list nil))
         (ends (and ends (record-ends buffer known))))
    (multiple-value-bind (low high) (lines-touched rope from to)
      (let* ((told (cond ((null ends) (list low high nil nil))
                         ((> (- high low) here) (and (not scratch) (list low high nil nil)))
                         ((records-told-soon rope low high (buffer-crlf-p buffer) (record-goes-on buffer)
                                             (null goes-on)))
                         ((not scratch)
                          (or (records-told-waiting rope low high (buffer-crlf-p buffer) (record-goes-on buffer)
                                                    (null goes-on))
                              (return-from change-lines-fitting nil)))))
             (fits (and told
                        (destructuring-bind (first last untold starts) told
                          (declare (ignore untold))
                          (setf low first high last (car known) starts)
                          (and (<= (- high low) here)
                               (or in-memory (null lines)
                                   ;; read no further than one line past the limit
                                   (null (tuatara.text:rope-nth-newline rope low high (1+ lines))))))))
             (worked (and fits
                          (rewritten-edits-waiting rope low high (buffer-crlf-p buffer)
                                                   (funcall make-per-line rope from to)
                                                   goes-on prepare ends (and scratch t))))
             (why (and ask (consp worked) (plusp (length (first worked)))
                       (funcall ask (lambda () (not (text-unchanged-since version buffer)))))))
        (cond (why (message "~a" why) nil)
              ((consp worked)
               (values :done (rewrite-lines-here buffer (first worked) (or (second worked) (third told)))))
              ((and fits (not (eq worked :slow))) nil)
              ((not scratch)
               (too-large-here-p low high doing)
               nil)
              (t (apply #'start-line-job buffer from to make-per-line
                        :prepare (and prepare
                                      (lambda (job)
                                        (declare (notinline rewrite-rope rewrite-low rewrite-high rewrite-cancel
                                                            rewrite-ends))
                                        (funcall prepare (rewrite-rope job) (rewrite-low job) (rewrite-high job)
                                                 (lambda () (car (rewrite-cancel job)))
                                                 (rewrite-ends job))))
                        (alexandria:remove-from-plist job :here :lines))))))))

(defun change-lines (buffer start end words per-line report &key prepare lines ends goes-on ask)
  "Change the lines of BUFFER from START below END, octets at line starts, as
PER-LINE says (START-LINE-JOB), as every command changing lines does
\(CHANGE-LINES-FITTING): at once up to *REWRITE-THRESHOLD* octets, else in the
background on all but two cores, waited for *SORT-WAIT* seconds so that quick
work looks done at once, edits made to the lines meanwhile kept. PREPARE,
LINES, ENDS, GOES-ON and ASK are as there. One step to undo either way. REPORT gives
what is said once done: a function of the words saying how long the job took,
NIL when done at once, and how many of the changes were kept as the lines were
edited meanwhile. WORDS names the work (\"Filtering\"). Returns the job, :QUEUED
\(QUEUE-IF-BUSY), or NIL. Refused when search filters hide any of those lines
\(CHECK-HIDDEN-LINES)."
  (check-writable buffer)
  (check-hidden-lines buffer start end)
  (when (< start end)
    (let ((what (lines-done-words words buffer start end)))
      (setf (tuatara.buffer:buffer-mark-active-p buffer) nil)
      ;; TO is on the last line: END is that line's end, or the next one's start
      (multiple-value-bind (job untold)
          (change-lines-fitting buffer start (1- end) (constantly per-line)
                                :prepare prepare :lines lines :ends ends :goes-on goes-on :ask ask
                                :doing words :what what
                                :verb "change the lines" :leaves "the lines are as they were"
                                :report (lambda (job status changes seconds kept)
                                          (declare (ignore job changes))
                                          (unless (eq status :stopped)
                                            (funcall report (job-done-words seconds kept) kept))))
        (case job
          (:done
           (message "~@[~a~]~a" (and untold (untold-records-words (tuatara.buffer:buffer-text buffer) untold))
                    (funcall report nil 0))
           nil)
          ((nil :queued) job)
          (t (await-line-job job what) job))))))

(defun rewrite-lines (buffer start end words fate report &key ends)
  "Give each line of BUFFER from START below END, octets at line starts, what
FATE gives it. FATE, a function of a string and how many of its first
characters are the line's text (without its line end), gives NIL to delete
the line, T to keep it, or a string, its new text. The string it is given is
used again for the next line. A line of more than *REWRITE-LINE-LIMIT* octets
is left as it is, FATE never asked. The lines are done as CHANGE-LINES does
them, in the background when large or more than *REWRITE-LINES-AT-ONCE*, one
step to undo. FATE runs on other
threads, several at once, so it changes nothing outside itself. REPORT, a
function of how many lines went and how many changed, gives what is said
once done, followed by how many were too long to look at. WORDS names the
work (\"Rearranging\"). Returns the job, :QUEUED (QUEUE-IF-BUSY), or NIL.

With ENDS true, the work goes by whole records, as BUFFER's mode ends them: in a
CSV or TSV a quoted field may hold line breaks, and FATE is then given the
record's text with those in it, as they are in the file; in any other buffer a
record is a line. A record any line from START below END touches is taken whole.
From a record that cannot be told on, one whose quoted field is never closed or
is still open *REWRITE-LINE-LIMIT* octets on, nothing is changed; its line is
said before what REPORT gives. GONE and CHANGED then count records."
  (let* ((gone (list 0)) (changed (list 0)) (long (list 0))
         (ends (and ends (record-ends buffer)))
         (rope (tuatara.buffer:buffer-text buffer)))
    (change-lines buffer start end words
                  (fate-line fate *rewrite-line-limit* gone changed long)
                  (lambda (done kept)
                    ;; those kept as edited meanwhile were counted, and which they were is known when all were alike
                    (cond ((zerop kept))
                          ((zerop (car changed)) (decf (car gone) kept))
                          ((zerop (car gone)) (decf (car changed) kept)))
                    (format nil "~a~@[ ~a~]~a" (funcall report (car gone) (car changed)) done
                            (if (and ends (cdr long))
                                (too-long-words (car long) "record"
                                                (user-count-number (tuatara.text:byte->line rope (cdr long)) :line))
                                (too-long-words (car long)))))
                  :lines *rewrite-lines-at-once* :ends ends :goes-on (and ends (record-goes-on buffer)))))
