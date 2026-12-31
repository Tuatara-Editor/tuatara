;;;; lisp/jobs.lisp --- Jobs in the background: taken in, stopped, asked about, queued, and listed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Every job in the background runs on the one runner (TUATARA.RUNTIME:JOB):
;;;; a replacement or a count, a sort or a filter, a sum, a count of words, a
;;;; split's search, a change at a large rectangle or at cursors past their
;;;; limit, dynamic blocks made, a save, a list's files copied, an agenda
;;;; worked out, a calendar's days marked. Here the editor takes them in as
;;;; they end, lights P in the mode line while the buffer has its own, stops
;;;; one with C-x J (stop-job), asks once about all of them before a buffer is
;;;; killed or the editor left, asks before an edit spoils the work of one
;;;; running over the text edited, and lists them with C-x j (jobs-manager).
;;;;
;;;; A buffer runs one job of most kinds at a time. Another asked for meanwhile
;;;; waits its turn instead of being refused, first in first out, and starts
;;;; once the one before has ended and been taken in, on the text as it leaves
;;;; it. The text a waiting job will read is followed by anchors, which follow
;;;; every change made to the buffer meanwhile, the jobs' own included, and it
;;;; is painted while it waits. Jobs of different buffers do not wait for one
;;;; another.

(in-package #:tuatara.defaults)

(define-record (queued-job (:constructor make-queued-job (buffer words starter anchors shade counted place
                                                       &optional frame))
                           (:copier nil))
  "A job waiting its turn in BUFFER. WORDS say what it will do. STARTER is a
function of the offsets its ANCHORS stand at when its turn comes, and starts
the job. SHADE is a function of those offsets and the offsets FROM and TO of
the text shown, and gives the (START END) stretches it will change, painted
while it waits. COUNTED is true when it needs BUFFER's lines counted first
\(LINES-UNCOUNTED-P). PLACE is where in BUFFER's undo history it was given
\(TUATARA.BUFFER:MAKE-UNDO-PLACE), for its change to stand there
\(JOB-BEGINS-WHERE-GIVEN). FRAME is the frame it was asked for in, where it is
begun (CALL-FOR-FRAME)."
  (buffer nil :documentation "The buffer QUEUED-JOB waits in.")
  (words nil :documentation "What QUEUED-JOB will do, in words.")
  (starter nil
           :documentation "The function that starts QUEUED-JOB from the offsets its ANCHORS stand at when its turn
comes.")
  (anchors nil
           :documentation "The anchors that follow the text QUEUED-JOB will read through every change made to its buffer
meanwhile.")
  (shade nil
         :documentation "The function that gives the (START END) stretches QUEUED-JOB will change, painted while it
waits.")
  (counted nil :documentation "True when QUEUED-JOB needs its buffer's lines counted before it starts.")
  (place nil :documentation "Where in its buffer's undo history QUEUED-JOB was given, for its change to stand there.")
  (frame nil :documentation "The frame QUEUED-JOB was asked for in, or NIL without an editor."))

(defvar *job-queue* '()
  "The jobs waiting their turn, in every buffer, the oldest first.")

(defvar *starting-queued-job* nil
  "True while a job whose turn has come is started: it starts, not queued again.")

(defvar *queued-job-since* nil
  "While a job whose turn has come is started, its buffer's undo stack where it
was given (QUEUED-JOB-PLACE), else NIL.")

(defun running-jobs ()
  "The jobs running in the background, of every buffer, the oldest first."
  (remove-if-not #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*))

(defun killed-job-buffer-p (job)
  "True when the buffer JOB belongs to has been killed: what it did is no
longer said there."
  (let ((buffer (tuatara.runtime:job-buffer job)))
    (and buffer (not (live-buffer-p buffer)))))

(defun lines-uncounted-p (buffer)
  "True while BUFFER's lines are still being counted in the background, a file
of gigabytes just opened: a job that needs line numbers waits its turn until
they are (QUEUE-IF-BUSY with :COUNTED), rather than holding the editor. A
counting that failed is not waited for."
  (and (not (tuatara.buffer:buffer-indexed-p buffer))
       (not (eq (tuatara.buffer:buffer-local buffer :index-failed) (tuatara.buffer:buffer-text buffer)))))

(defun job-busy-p (buffer)
  "True while a job in the background holds BUFFER's queue
\(TUATARA.RUNTIME:JOB-HOLDS-QUEUE-P): running, or ended and its result not yet
taken in."
  (and (find-if #'tuatara.runtime:job-holds-queue-p (jobs-of buffer)) t))

(defun say-in-background (words &optional then)
  "Say that the work WORDS name goes on in the background, as every kind of job
says it: Sorting in the background; carry on, THEN when given, and the key that
stops it."
  (message "~a in the background; carry on~@[, ~a~] (\\[stop-job] stops it)" words then))

(defparameter *job-verbs*
  '(((:search) "Searching" "Searched" "search" nil)
    ((:type :append) "Writing" "Wrote" "write" "at")
    ((:change) "Changing" "Changed" "change" nil)
    ((:delete) "Deleting" "Deleted" "delete" nil)
    ((:cut) "Cutting" "Cut" "cut" nil)
    ((:wrap) "Wrapping" "Wrapped" "wrap" nil)
    ((:unwrap) "Unwrapping" "Unwrapped" "unwrap" nil)
    ((:paste) "Pasting" "Pasted" "paste" nil)
    ((:clear) "Clearing" "Cleared" "clear" nil)
    ((:number :number-in) "Numbering" "Numbered" "number" nil))
  "The words of every kind of work done at many places in the background: a
split's search and its writing out of sight, the cursors' and a rectangle's.
Each is (KINDS DOING DONE VERB PREPOSITION): what it is doing (the list of
jobs, the mode line's questions, what is said as it starts or waits), what it
did (its report), what it does as a verb (Could not ...), and the word between
those and the places named, if any.")

(defun job-words (kind form &optional words)
  "The word of *JOB-VERBS* for KIND in FORM, :DOING (Cutting), :DONE (Cut) or
:VERB (cut); with WORDS, the places named, followed by them, after the kind's
preposition when it has one: Writing at the other lines."
  (destructuring-bind (doing done verb preposition)
      (rest (or (find kind *job-verbs* :key #'first :test #'member) (refuse "No words for ~s" kind)))
    (let ((word (ecase form (:doing doing) (:done done) (:verb verb))))
      (if words (format nil "~a~@[ ~a~] ~a" word preposition words) word))))

(defun job-done-words (seconds kept &optional detail)
  "How long a job in the background took, as every job's report says it: in
SECONDS (DURATION-WORDS), followed by DETAIL when given, then how many of its
changes were KEPT as you edited them meanwhile, when any were."
  (format nil "in ~a~@[: ~a~]~[~:;; ~:*~:d kept as you edited them~]" (duration-words seconds) detail kept))

(defun job-report (kind counted whole &key (refused (list 0)) (hidden (list 0)))
  "A job's REPORT (REWRITE) for doing KIND (JOB-WORDS) at many places in the
background, as every such job says how it ended. It says what was done to the
places COUNTED names (a function of the changes made giving them in words), in
how long, then how many were kept as edited meanwhile. It says how many were
left as they were because the text beside them was not what was deleted beside
the places in sight (the car of REFUSED) or because a fold hides part of what
would go (the car of HIDDEN). It says too how many a fold hides any of were
left alone (HIDDEN-LEFT-WORDS). With no change, it says instead that doing it
at WHOLE, the places in words, changed nothing."
  (lambda (job how changes seconds kept)
    (case how
      (:done (format nil "~a ~a~[~:;; ~:*~:d left as they were, the text beside them not the same~]~
~[~:;; ~:*~:d left as they were, partly hidden in a fold~]~a"
                     (job-words kind :done (funcall counted changes))
                     (job-done-words seconds kept)
                     (car refused)
                     (car hidden)
                     (hidden-left-words job)))
      (:none (format nil "~a changed nothing~a" (job-words kind :doing whole) (hidden-left-words job))))))

(defun spans-followed (buffer spans)
  "A function of no arguments giving SPANS of BUFFER, a vector of (START .
END), where they stand when it is called: anchors follow them through every
change made meanwhile, for a job that waits its turn."
  (let* ((version (tuatara.buffer:buffer-version buffer))
         (held (map 'simple-vector (lambda (span) (cons (tuatara.text:make-anchor version (car span) :bias :before)
                                                        (tuatara.text:make-anchor version (cdr span) :bias :after)))
                    spans)))
    (lambda ()
      (let ((now (tuatara.buffer:buffer-version buffer)))
        (map 'simple-vector (lambda (anchors) (cons (tuatara.text:anchor-position (car anchors) now)
                                                    (tuatara.text:anchor-position (cdr anchors) now)))
             held)))))

(defvar *give-way-after* 1/20
  "Seconds work just started is waited for (TAKE-IN-SOON) before a key you
typed meanwhile is answered first, the work going on behind it: work quicker
than this is done before the key, as if it had taken no time.")

(defun take-in-soon (job seconds &optional words then)
  "Wait up to SECONDS for JOB, just started, to end, or, after
*GIVE-WAY-AFTER*, until a key is pressed, whichever comes first. When it has
ended, take it in now, with the other jobs of its kind that have ended, so
that quick work looks done at once. Else, with WORDS, say that it goes on in
the background, and THEN after it when given (SAY-IN-BACKGROUND). A key
pressed meanwhile is answered then, the work going on behind it; but not while
keys are recorded or played, when the whole of SECONDS is waited, so that a
question of the work comes at the same place in both."
  (let ((deadline (tuatara.runtime:deadline-in seconds))
        (patient (tuatara.runtime:deadline-in (min seconds *give-way-after*))))
    (loop for left = (tuatara.runtime:seconds-left deadline)
          while (and (plusp left) (tuatara.runtime:job-running-p job)
                     (not (and (tuatara.runtime:deadline-passed-p patient)
                               (not (or (keys-playing-p) (keys-recording-p)))
                               (key-waiting-p))))
          do (sb-thread:join-thread (tuatara.runtime:job-thread job) :timeout (min left 1/100) :default nil)))
  (if (tuatara.runtime:job-running-p job)
      (progn (note-work-goes-on)
             (when words (say-in-background words then)))
      (let ((kind (tuatara.runtime:job-kind job)))
        (tuatara.runtime:take-in-jobs (lambda (other) (typep other kind))))))

(defun wait-in-play (ready-p words pause)
  "While recorded keys play, wait until READY-P, a function of no arguments, is
true, however long it takes, the echo area saying WORDS, a string or a function
giving one, once it takes a while (WAIT-WHILE-INTERRUPTIBLY). PAUSE, a function of
some seconds, waits that long at most for the work to get further. \\`C-g' stops the
waiting and the play, the work going on. Refused, which stops the play too, when
work in the background asks something meanwhile (QUESTION-FROM-WORK-P): none of
the recorded keys is to answer that, and the work goes on once you have."
  (unless (wait-while-interruptibly (lambda (seconds)
                                      (loop with deadline = (tuatara.runtime:deadline-in seconds)
                                            for left = (tuatara.runtime:seconds-left deadline)
                                            until (or (question-from-work-p) (funcall ready-p))
                                            unless (plusp left) return t
                                              do (funcall pause (min left 1/50))))
                                    :message words)
    (quit-play)
    (give-up-waiting))
  (unless (funcall ready-p)
    (refuse "A question waits for your answer (~a)" (if (functionp words) (funcall words) words))))

(defun finish-in-play (job)
  "While recorded keys play, wait for JOB, just started, to end, however long it
takes, and take it in, so that the keys after it act on what it leaves; \\`C-g',
and a question from work in the background, stop the play, JOB going on
\(WAIT-IN-PLAY). Returns JOB."
  (wait-in-play (lambda () (not (tuatara.runtime:job-running-p job)))
                (lambda () (tuatara.runtime:job-told job))
                (lambda (seconds)
                  (sb-thread:join-thread (tuatara.runtime:job-thread job) :timeout seconds :default nil)))
  (unless (member job (tuatara.runtime:take-in-jobs (lambda (other) (eq other job))))
    (refuse "A question waits for your answer (~a)" (tuatara.runtime:job-told job)))
  job)

(defun ask-unrecorded (why function)
  "Call FUNCTION, which asks what comes up only for what work in the background found,
such as a password or whether to lose changes. Recorded keys may hold no answer to it,
and one meant for another question is never to be taken: while they play, the play
stops, WHY, a string, said, and FUNCTION is called after it. No key typed before the
question shows answers it then."
  (cond ((keys-playing-p)
         (message "~a" why)
         (note-command-failed)
         (defer-action (lambda ()
                         (let ((*typed-ahead-answers* nil))
                           (funcall function)))))
        (t (funcall function))))

(defun result-refusal (buffer what &optional (change 0))
  "Why BUFFER may no longer take the result of a job that ended in the
background, in words, or NIL when it may, WHAT that result is (\"the
replacement of a\"): BUFFER became read-only meanwhile, or is shown in the hex
view now and the result would change its size by CHANGE octets, where octets
are only typed over (TUATARA.BUFFER:HEX-VIEW-REFUSES-P)."
  (let ((why (cond ((buffer-read-only-p buffer) "became read-only")
                   ((tuatara.buffer:hex-view-refuses-p buffer change)
                    "turned to the hex view, which only types over octets,"))))
    (when why
      (format nil "~a ~a meanwhile; ~a was not applied: run it again" (tuatara.buffer:buffer-name buffer) why what))))

(defun result-refused-p (buffer what &optional (change 0))
  "True, once it is said, when BUFFER may no longer take the result WHAT of a job
that ended in the background, CHANGE as for RESULT-REFUSAL. Every job that puts
its result in a buffer asks one of the two before it does, so that the result is
left out calmly, said in one way, rather than refused with an error."
  (let ((why (result-refusal buffer what change)))
    (when why
      (message "~a" why)
      t)))

(defvar *edit-asked-about* nil
  "While an edit of a buffer is asked about (GUARD-JOB-EDITS), that buffer: its
jobs that end meanwhile are taken in once the question is answered, so that its
text stays as it was asked about.")

(defun jobs-tick (editor)
  "Tick function: take in the jobs in the background that have ended, the
oldest first (TUATARA.RUNTIME:TAKE-IN-JOBS), but for those of a buffer whose
edit is being asked about; true while some still run, or ended too late to
be taken in now."
  (declare (ignore editor))
  (let ((ended (remove-if #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*)))
    (if *edit-asked-about*
        (tuatara.runtime:take-in-jobs (lambda (job) (not (eq (tuatara.runtime:job-buffer job) *edit-asked-about*))))
        (tuatara.runtime:take-in-jobs))
    ;; one left that had not ended before runs on, or has ended since and waits for the next tick
    (notevery (lambda (job) (member job ended)) tuatara.runtime:*jobs*)))

(defun queued-in (buffer)
  "The jobs waiting their turn in BUFFER, the first first."
  (remove-if-not (lambda (job) (eq (queued-job-buffer job) buffer)) *job-queue*))

(defun ranges-shade (positions from to)
  "The stretches POSITIONS make taken two by two, (START END), as far as they
reach into the text from FROM below TO."
  (loop for (start end) on positions by #'cddr
        when (and end (< start to) (> end from) (< start end))
          collect (list (max start from) (min end to))))

(defun block-shade (buffer left right &key wide (tab-width (tuatara.display:tab-width-of buffer)))
  "A SHADE for a job waiting its turn over a rectangle's rows in BUFFER. It
runs from the line its first offset starts to the one its second starts, and
covers the text between the columns LEFT and RIGHT of each row shown, or with
WIDE the whole line. The columns are those on the screen, a tab TAB-WIDTH
columns at most, or with TAB-WIDTH NIL characters."
  (lambda (positions from to)
    (destructuring-bind (top bottom &rest more) positions
      (declare (ignore more))
      (let* ((rope (tuatara.buffer:buffer-text buffer))
             (start (max top (tuatara.text:rope-line-start rope (min from (tuatara.text:rope-octet-length rope)))))
             (end (min (1+ bottom) to))
             (ranges '()))
        (when (< start end)
          (apply
           #'tuatara.text:map-line-slices
           (lambda (line s e start-column end-column line-end)
             (declare (ignore start-column end-column))
             (let ((s (if wide line s)) (e (if wide line-end e)))
               (when (and (< s e) (< s to) (> e from))
                 (push (list (max s from) (min e to)) ranges))))
           rope start end (if wide 0 left) (if wide 0 right)
           (tuatara.display:screen-slice-keys (buffer-crlf-p buffer) tab-width)))
        (nreverse ranges)))))

(defun queue-if-busy (buffer words positions starter &key (shade #'ranges-shade) counted)
  "When a job runs in BUFFER, or others wait their turn there, or with COUNTED
its lines are still being counted (LINES-UNCOUNTED-P), queue the job STARTER
starts, saying WORDS of it, and return true; else return NIL, for it to start
at once. POSITIONS, each (OFFSET . BIAS), are what the job reads its text by:
anchors follow them while it waits, and STARTER is called with where they
stand when its turn comes. SHADE, a function of those offsets and the offsets
FROM and TO of the text shown, gives the stretches it will change, painted
meanwhile; by default the offsets taken two by two."
  (when (and (not *starting-queued-job*)
             (or (job-busy-p buffer) (queued-in buffer) (and counted (lines-uncounted-p buffer))))
    (let* ((version (tuatara.buffer:buffer-version buffer))
           ;; a job asked for by a thorough command stays thorough when its turn comes
           (starter (if tuatara.syntax:*regex-thorough*
                        (lambda (&rest positions)
                          (let ((tuatara.syntax:*regex-thorough* t)) (apply starter positions)))
                        starter))
           (job (make-queued-job buffer words starter
                                 (mapcar (lambda (p) (tuatara.text:make-anchor version (car p) :bias (cdr p)))
                                         positions)
                                 shade counted (tuatara.buffer:make-undo-place buffer)
                                 (and *editor* (editor-frame *editor*)))))
      (setf *job-queue* (append *job-queue* (list job)))
      (tuatara.runtime:debug-report :job "~a in ~a queued, ~:r in line" (queued-job-told job)
                                    (tuatara.buffer:buffer-name buffer)
                                    (length (queued-in buffer)))
      (message "Queued, ~:r in line: ~a (\\[jobs-manager] lists the jobs)" (length (queued-in buffer)) words)
      t)))

(defun run-or-queue (buffer words positions starter &key (shade #'ranges-shade) counted)
  "Start the job STARTER starts: at once, STARTER called with the offsets of
POSITIONS as they are now, returning what it returns; or, when a job runs or
waits in BUFFER (QUEUE-IF-BUSY, with WORDS, SHADE and COUNTED), queued, called
with where they stand when its turn comes, returning true. So STARTER alone
works out what the job needs from its positions."
  (or (queue-if-busy buffer words positions starter :shade shade :counted counted)
      (apply starter (mapcar #'car positions))))

(defun job-begins-where-given (buffer low high &key untouched)
  "Where a job changing BUFFER from LOW below HIGH begins: on the text now, or,
for a job queued whose turn has come, on the text as it stood where it was
given (TUATARA.BUFFER:BUFFER-TEXT-AT), its change to stand there in the undo
history, before the changes made since. Five values: that text, LOW and HIGH
there, the undo stack there, and the changes made since, the batches oldest
first, for the job to follow as made meanwhile. On the text now when that
text can no longer be told, or with UNTOUCHED when a change made since
touched the job's text (TUATARA.BUFFER:SPAN-AFTER-BATCH)."
  (let ((stack (tuatara.buffer:buffer-undo-stack buffer)))
    (when (and *queued-job-since* (not (eq *queued-job-since* stack)))
      (multiple-value-bind (text made back) (tuatara.buffer:buffer-text-at buffer *queued-job-since*)
        (when text
          (let* ((from (funcall back low :before)) (to (funcall back high :after)) (span (cons from to)))
            (when (or (not untouched)
                      (loop for batch in made always (setf span (tuatara.buffer:span-after-batch span batch))))
              (return-from job-begins-where-given (values text from to *queued-job-since* made)))))))
    (values (tuatara.buffer:buffer-text buffer) low high stack '())))

(defun queued-positions (job)
  "Where the anchors of JOB, waiting its turn, stand in its buffer now."
  (let ((version (tuatara.buffer:buffer-version (queued-job-buffer job))))
    (mapcar (lambda (anchor) (tuatara.text:anchor-position anchor version)) (queued-job-anchors job))))

(defun job-queue-tick (editor)
  "Tick function: drop the jobs of buffers killed, and start the first job
waiting in each buffer that has none running, its result taken in, once the
buffer's lines are counted when it needs them, in the frame it was asked for
in; true while jobs wait, or one has started."
  (let ((started nil))
    (dolist (job (copy-list *job-queue*))
      (let ((buffer (queued-job-buffer job)))
        (cond ((not (live-buffer-p buffer))
               (unqueue-job job "its buffer was killed"))
              ((and (not (job-busy-p buffer)) (eq job (first (queued-in buffer)))
                    (not (and (queued-job-counted job) (lines-uncounted-p buffer))))
               (unqueue-job job "its turn")
               (setf started t)
               (let ((*starting-queued-job* t)
                     (*queued-job-since* (car (queued-job-place job))))
                 (flet ((start () (apply (queued-job-starter job) (queued-positions job))))
                   (if (and editor (queued-job-frame job))
                       (call-for-frame editor (queued-job-frame job) #'start)
                       (start))))))))
    (and (or started *job-queue*) t)))

(defun processing-job (buffer)
  "The job running in BUFFER whose progress its mode line shows
\(TUATARA.RUNTIME:JOB-SHOWS-PROCESSING-P), the one holding its queue first; NIL
when none runs there."
  (let ((running (remove-if-not #'tuatara.runtime:job-shows-processing-p (jobs-of buffer :running t))))
    (or (find-if #'tuatara.runtime:job-holds-queue-p running) (first running))))

(defvar *outside-work-functions* '()
  "Functions giving the work other programs do for Tuatara: called with a
buffer, the work done for it, else with no argument, all of it; each a list
of (WORDS PERCENT WHO), WORDS what is being done, PERCENT how far it has got
or NIL, WHO what does it (a language server indexing a project). The mode
line shows it as a job of the buffer, the list of jobs (\\[jobs-manager])
what it is.")

(defun outside-work (&optional (buffer nil buffer-p))
  "The work *OUTSIDE-WORK-FUNCTIONS* give for BUFFER, or with none given all of it."
  (loop for f in *outside-work-functions*
        append (if buffer-p (call-hook-function f buffer) (call-hook-function f))))

(define-setting *processing-indicator* "P"
  "What the mode line shows first, before [-] and the signs of directories
kept read (*INDEXING-INDICATOR*).
It is always in the same place: in :mode-line-sign while a job runs or waits
its turn in the buffer, or another program works for it (a language server
indexing), else faint, in :mode-line-sign-idle, so that nothing after it
moves as work starts and ends. What each job does, and how far it has got,
are in the list of jobs (\\[jobs-manager]).
- \"P\": P (for processing), which any font has (the standard).
- any other text, such as ⚙, or for a Nerd Font its cog, nf-fa-cog, written
  (string (code-char #xf013)).
- nil: nothing."
  :values (or (member nil) string))

(defun buffer-working-p (buffer)
  "True while work for BUFFER runs or waits its turn: a job whose progress its
mode line shows (PROCESSING-JOB), the work of another program for it
\(*OUTSIDE-WORK-FUNCTIONS*), or a job queued there."
  (and (or (processing-job buffer) (outside-work buffer) (find buffer *job-queue* :key #'queued-job-buffer)) t))

(defun processing-mode-line (editor buffer)
  "The mode line's sign of work for BUFFER, *PROCESSING-INDICATOR*: lit while
it runs or waits (BUFFER-WORKING-P), else faint (MODE-LINE-SIGN); NIL with no
indicator."
  (declare (ignore editor))
  (and *processing-indicator* (mode-line-sign *processing-indicator* (buffer-working-p buffer))))

(defun queue-highlights (editor window rows)
  "Job highlight function: the text the jobs waiting their turn in WINDOW's
buffer will change, in ROWS only, in :job-waiting, only what the rows show
looked at (SHOWN-RANGES: not the lines search filters hide between them); a
running job's shading is laid over it."
  (declare (ignore editor))
  (let ((buffer (tuatara.display:window-buffer window)))
    (when (and (plusp (length rows)) (queued-in buffer))
      (loop for (from . to) in (tuatara.display:shown-ranges rows :buffer buffer)
            nconc (loop for job in (queued-in buffer)
                        nconc (loop for (start end) in (funcall (queued-job-shade job) (queued-positions job) from to)
                                    collect (list start end :job-waiting)))))))

(defun queued-job-told (job)
  "What JOB, waiting its turn, will do, for the list of jobs and the reports,
left out of it what TUATARA.RUNTIME:JOB-TOLD leaves out."
  (if (tuatara.runtime:secret-buffer-p (queued-job-buffer job))
      tuatara.runtime:*secret-job-words*
      (tuatara.runtime:secrets-hidden (queued-job-words job))))

(defun unqueue-job (job why)
  "Take JOB out of the queue, its place in its buffer's undo list let go, WHY
written in the debug log."
  (setf *job-queue* (remove job *job-queue*))
  (tuatara.buffer:forget-undo-place (queued-job-buffer job) (queued-job-place job))
  (tuatara.runtime:debug-report :job "~a in ~a: ~a" (queued-job-told job)
                                (tuatara.buffer:buffer-name (queued-job-buffer job)) why))

(defun drop-queued-job (job)
  "Take JOB out of the queue, never to run."
  (unqueue-job job "dropped from the queue"))

(defun jobs-question-words (running waiting)
  "The jobs RUNNING, each as BUFFER: state on a line of its own, left out of it
what TUATARA.RUNTIME:JOB-STATE-TOLD leaves out, and how many are WAITING their
turn, as the lines shown below the question before a kill or an exit."
  (append (list "In the background:" "")
          (mapcar (lambda (job) (format nil "  ~a: ~a"
                                        (tuatara.runtime:secrets-hidden (tuatara.runtime:job-buffer-name job))
                                        (tuatara.runtime:job-state-told job)))
                  running)
          (and (plusp waiting) (list (format nil "  ~d queued" waiting)))))

(defun job-waited-for-p (job)
  "True when JOB, a save or what follows one, is waited for at a kill or an exit."
  (tuatara.runtime:job-at-exit-p job :waits))

(defun jobs-ask (running waiting then)
  "Ask once before the jobs RUNNING are stopped, or waited for when they save
\(TUATARA.RUNTIME:JOB-AT-EXIT), and the WAITING jobs queued dropped, THEN (kill
the buffer, exit) being done, as in `Stop them, then exit?', the jobs listed
below the question (JOBS-QUESTION-WORDS). True to go on."
  (let ((waits (find-if #'job-waited-for-p running))
        (stops (or (find-if-not #'job-waited-for-p running) (plusp waiting)))
        (many (> (+ (length running) waiting) 1)))
    (y-or-n-p* (format nil "~a, then ~a?"
                       (cond ((not waits) (if many "Stop them" "Stop it"))
                             (stops "Wait for the saving, stop the rest")
                             (t "Wait for the saving"))
                       then)
               :details (jobs-question-words running waiting))))

(defun wait-for-saving (running &key seconds)
  "Wait for those of the jobs RUNNING that are waited for at a kill or an exit
\(JOB-WAITED-FOR-P), the saves (WAIT-FOR-SAVES), and for those of the same buffers that
begin as they end, as the sending of a file on another machine does, each once and at most
SECONDS in all when given: true when they all ended and were taken in, or there are none.
NIL too when one is held back for a question (TUATARA.RUNTIME:HOST-JOB-WAITS-P), as what
follows it has not begun."
  (flet ((saves (jobs) (remove-if-not #'job-waited-for-p jobs)))
    (let* ((deadline (and seconds (tuatara.runtime:deadline-in seconds)))
           (waits (saves running))
           (waited waits)
           (buffers (mapcar #'tuatara.runtime:job-buffer waits)))
      (loop while waits
            always (and (wait-for-saves waits :seconds (and deadline (tuatara.runtime:seconds-left deadline)))
                        (notany (lambda (job) (member job tuatara.runtime:*jobs*)) waits))
            ;; one that has ended and is not taken in counts too: others may begin once it is
            do (setf waits (remove-if-not (lambda (job)
                                            (and (member (tuatara.runtime:job-buffer job) buffers)
                                                 (not (member job waited))))
                                          (saves tuatara.runtime:*jobs*))
                     waited (append waits waited))))))

(defun job-asked-about-p (job)
  "True when a kill or an exit asks about JOB first."
  (tuatara.runtime:job-at-exit-p job :asks))

(defun job-finishes-p (job)
  "True when JOB, told to stop, is waited for before the editor goes, as it writes down
how far it came."
  (tuatara.runtime:job-at-exit-p job :finishes))

(defvar *jobs-not-waited-for* '()
  "The jobs FINISH-JOBS gave up waiting for as the editor ends, said once it does the
last it has to (SAY-JOBS-NOT-WAITED-FOR).")

(defun finish-jobs (jobs &key seconds)
  "Stop those of JOBS that write down as they end how far they came
\(TUATARA.RUNTIME:JOB-AT-EXIT :FINISH), and wait for them to have done so, saying
so meanwhile, at most SECONDS in all when given, and no longer than an editor given a
time to end by has (END-SECONDS-LEFT), as it is once nobody is there to stop the
waiting (GUARD-LEAVING-UNATTENDED). Returns those that had not ended then, or when
\\[keyboard-quit] stopped the waiting, as for one reading a drive that does not
answer."
  (let ((deadline (and seconds (tuatara.runtime:deadline-in seconds)))
        (finishing (remove-if-not #'job-finishes-p jobs)))
    (flet ((time-left-p ()
             ;; the editor may be given a time to end by while this waits
             (guard-leaving-unattended)
             (let ((left (end-seconds-left)))
               (and (or (null deadline) (plusp (tuatara.runtime:seconds-left deadline)))
                    (or (null left) (plusp left))))))
      (dolist (job finishing)
        (unless (car (tuatara.runtime:job-cancel job)) (tuatara.runtime:job-stop job)))
      (loop for (job . rest) on finishing
            for thread = (tuatara.runtime:job-thread job)
            do (wait-while-interruptibly (lambda (wait)
                                           (sb-thread:join-thread thread :timeout wait :default nil)
                                           (and (sb-thread:thread-alive-p thread) (time-left-p)))
                                         :message (format nil "Waiting for its report: ~a"
                                                          (tuatara.runtime:job-told job))
                                         :grace 1/20)
            when (sb-thread:thread-alive-p thread)
              return (cons job (remove-if-not #'tuatara.runtime:job-running-p rest))))))

(defun jobs-kill-query (buffer)
  "Kill-buffer query: when jobs of BUFFER run or wait their turn, ask once
whether to stop them, a save waited for, and kill the buffer; true to go on.
SETTLE-JOBS stops them once the buffer is killed, and those that only show
something (TUATARA.RUNTIME:JOB-AT-EXIT :QUIET) without asking."
  (let ((running (remove-if-not #'job-asked-about-p (jobs-of buffer :running t)))
        (waiting (length (queued-in buffer))))
    (or (and (null running) (zerop waiting))
        (and (jobs-ask running waiting "kill the buffer")
             (or (wait-for-saving running)
                 (progn (message "Not killed: ~a is still being saved" (tuatara.buffer:buffer-name buffer)) nil))))))

(defun job-stopped-at-exit-p (job)
  "True when a kill or an exit tells JOB to stop."
  (tuatara.runtime:job-at-exit-p job :stops))

(defun jobs-quit-query ()
  "Quit query: when jobs run or wait their turn, ask once whether to stop
them, the saves waited for at once, and exit; the others are stopped and those
waiting dropped once the exit is certain, those that only show something
\(TUATARA.RUNTIME:JOB-AT-EXIT :QUIET) without asking. One that writes down as it
ends how far it came is then waited for (FINISH-JOBS). NIL to stay, as when a save
waited for was not made."
  (let* ((*saves-given-up* (list :buffers))
         (all (running-jobs))
         (running (remove-if-not #'job-asked-about-p all))
         (waiting (length *job-queue*)))
    (or (and (null all) (zerop waiting))
        (and (or (and (null running) (zerop waiting))
                 (jobs-ask running waiting "exit"))
             (or (and (wait-for-saving running) (null (rest *saves-given-up*)))
                 (progn (message "Not left: ~a" (saves-left-words (rest *saves-given-up*))) nil))
             (let ((stops (remove-if-not #'job-stopped-at-exit-p all)))
               (lambda ()
                 (mapc #'tuatara.runtime:job-stop stops)
                 (mapc #'drop-queued-job (copy-list *job-queue*))
                 (when (some #'job-finishes-p stops)
                   ;; asked to end by the system meanwhile, the editor goes on with this
                   (end-has-begun)
                   (let ((*ending-under-way* t))
                     (setf *jobs-not-waited-for* (finish-jobs stops))))))))))

(defun say-jobs-not-waited-for ()
  "Say, where it is found once the editor has ended (SAY-ENDING), which of
*JOBS-NOT-WAITED-FOR* still run: nothing when none does, as what one that has ended
since wrote down is said by itself (SAY-REPORTS-NOT-SHOWN)."
  (let ((jobs (remove-if-not #'tuatara.runtime:job-running-p (shiftf *jobs-not-waited-for* '()))))
    (when jobs
      (say-ending "~a did not wait for this to end; look whether what it was to write down is there: ~{~a~^, ~}"
                  (ending-words-name) (mapcar #'tuatara.runtime:job-told jobs)))))

(defun settle-jobs (buffer)
  "Kill-buffer function: stop the jobs running in BUFFER and wait for them to
end, so that none reads the buffer's text once its file is unmapped; one that
does not stop in time (TUATARA.RUNTIME:*STOP-WAIT*) is left to end on its own,
the file kept mapped for it (BUFFER-LENT-P). One that never reads the text
\(TUATARA.RUNTIME:JOB-READS-TEXT-P) is told to stop and not waited for. A
save is not stopped here: it is waited for to the end as the buffer's file
is let go."
  (dolist (job (jobs-of buffer :running t))
    (when (job-stopped-at-exit-p job)
      (cond ((not (tuatara.runtime:job-reads-text-p job)) (tuatara.runtime:job-stop job))
            ((not (tuatara.runtime:stop-and-settle job)) (setf (tuatara.buffer:buffer-lent-p buffer) t))))))

(define-command stop-job (:cursors :once)
  "Stop the work running in the background in the current buffer, after
asking. The work may be a replacement or count, a search for a split, a change
at a rectangle or at cursors past their limit, a sort or filter, a SHA-256
sum, a count of words, dynamic blocks made, a save, a list's copying, moving
or deleting, an agenda worked out, a calendar's days marked. The buffer stays
as it is, and a file being saved as it was (a file written in place is
finished first, since stopping half-way would spoil it). The jobs waiting
their turn behind it then start, one after another; \\[jobs-manager] lists
them, and drops those not wanted. Changing the text a sort, a filter or
dynamic blocks being made work on asks first whether to stop them, since the
change would spoil their work. A job already asked to stop, and ending, is not
asked about again. A buffer that is the output of its own work (*compile*) has
that work stopped first."
  (let* ((running (remove-if (lambda (job) (car (tuatara.runtime:job-cancel job)))
                             (jobs-of (current-buffer) :running t)))
         (first-type (tuatara.buffer:buffer-local (current-buffer) :stopped-first))
         (job (or (and first-type (find-if (lambda (job) (typep job first-type)) running))
                  (find-if #'tuatara.runtime:job-holds-queue-p running)
                  (first running))))
    (cond ((null job) (refuse "Nothing is running in this buffer"))
          ((multiple-value-bind (question details) (tuatara.runtime:job-stop-question job)
             (y-or-n-p* question :details (and details (list details))))
           (tuatara.runtime:job-stop job)
           (message "Stopping")))))

;;; Edits that would spoil a job's work

(defun guard-job-edits (buffer edits)
  "Before-edit function (TUATARA.BUFFER:*BEFORE-EDIT-FUNCTIONS*): when EDITS of
BUFFER, made by a command, touch text a job running there works on and would
spoil its work (TUATARA.RUNTIME:JOB-GUARDED-SPANS), a sort or filter over its
lines or dynamic blocks being made, ask whether to stop the job. Yes stops it
and lets the edits through; no refuses them, the text left as it was and the
job going on, and the command's later edits are refused without asking. Asked
once a command. Nothing is asked of the edits a job's own result makes as it
is taken in, of those made outside a command or while the minibuffer reads,
nor of edits elsewhere: the job then gives up its work by itself when they
spoil it. O(jobs of BUFFER) when none of them guards text."
  (let ((notes *command-notes*))
    (when (and notes (null tuatara.runtime:*job-taken-in*) *editor* (not (editor-minibuffer-active *editor*)))
      (let* ((guards (tuatara.runtime:job-guards buffer))
             (job (and guards
                       (loop for edit across edits
                             for start = (tuatara.text:edit-start edit) and end = (tuatara.text:edit-end edit)
                             thereis (and (or (< start end) (plusp (tuatara.text:edit-insert-length edit)))
                                          (tuatara.runtime:guard-touched guards start end))))))
        (when job
          (when (getf (car notes) :spoiling-edits-refused)
            (refuse "~a" (tuatara.runtime:job-guard-refusal job)))
          (let ((version (tuatara.buffer:buffer-version buffer)))
            (if (let ((*edit-asked-about* buffer))
                  (multiple-value-bind (question details) (tuatara.runtime:job-guard-question job)
                    (y-or-n-p* question :fresh t :details (list details))))
                (tuatara.runtime:job-stop job)
                (progn (setf (getf (car notes) :spoiling-edits-refused) t)
                       (refuse "~a" (tuatara.runtime:job-guard-refusal job))))
            (unless (eq version (tuatara.buffer:buffer-version buffer))
              (refuse "Not changed: the text changed meanwhile; do it again"))))))))

;;; The list of jobs

(define-major-mode jobs-mode sectioned-list-mode
  "The list of jobs in the background (\\[jobs-manager]): a section for each
buffer, its heading the buffer's name, with the job running there and how far it
has got, then those waiting their turn, in the order they will run.
\\<jobs-mode>\\[list-visit] goes to the buffer of the job on the line, on a
heading folds or unfolds its section, \\[list-fold-heading] folds it.
\\[list-mark-for-deletion] marks the job on the line for deletion,
\\[list-mark-entry] marks it, \\[list-unmark-entry] unmarks it.
\\[list-execute] drops the jobs marked for deletion that wait and stops
those running, after asking. \\[list-delete-marked] does the same to the
marked ones, or the one on the line. \\[revert-buffer] lists them again, as
the list does by itself while it is shown, when they have changed.
\\[quit-window] returns."
  :lighter "Jobs" :interactive nil)

(defun jobs-entries ()
  "What *Jobs* lists, in order: each running job (TUATARA.RUNTIME:JOB), then
its buffer's jobs waiting their turn, each a QUEUED-JOB; then the jobs waiting
in buffers with none running."
  (let ((entries '()))
    (dolist (job (running-jobs))
      (push job entries)
      (dolist (queued (queued-in (tuatara.runtime:job-buffer job)))
        (unless (member queued entries) (push queued entries))))
    (dolist (job *job-queue*)
      (unless (member job entries) (push job entries)))
    (nreverse entries)))

(defparameter *jobs-columns*
  '((" M" :width 2) ("State" :width 26 :shade t) ("Job"))
  "The columns of *Jobs*, as TABLE-HEADING-PIECES takes them: the mark (> or D),
the state, shaded as the job's text is, and what the job does.")

(defun job-entry-buffer (entry)
  "The buffer of ENTRY, a job of JOBS-ENTRIES, or NIL for a job of none: what
its section in *Jobs* is kept by, a buffer killed while its job ends apart
from a new one of the same name."
  (if (queued-job-p entry) (queued-job-buffer entry) (tuatara.runtime:job-buffer entry)))

(defun queue-places ()
  "The place in line of each job waiting its turn in its buffer, 1 for the next,
in a table by the job."
  (let ((places (make-hash-table :test 'eq)) (waiting (make-hash-table :test 'eq)))
    (dolist (job *job-queue* places)
      (setf (gethash job places) (incf (gethash (queued-job-buffer job) waiting 0))))))

(defun jobs-render (list &optional (point :line))
  "Fill LIST, a *Jobs* buffer, with a section for each buffer with jobs
\(JOBS-ENTRIES), a line for each job, marks kept on the jobs still there,
point on the same job or line, at its start, or with POINT :keep at its column."
  (let* ((key (jobs-key list))
         (entries (jobs-entries))
         (places (queue-places)))
    (render-table-list
     list *jobs-columns* (group-sections entries #'job-entry-buffer)
     (lambda (entry mark section)
       (declare (ignore section))
       (if (queued-job-p entry)
           (list (format nil " ~a" (list-mark-sign mark))
                 (cons (format nil "waiting, ~:r in line" (gethash entry places)) :job-waiting)
                 (cons (queued-job-told entry) (list-mark-face mark)))
           (list (format nil " ~a" (list-mark-sign mark))
                 (cons (tuatara.runtime:job-state-told entry) :job-queued)
                 (cons (tuatara.runtime:job-told entry) (list-mark-face mark)))))
     :sections t :section-title (lambda (buffer)
                                    (if buffer
                                        (tuatara.runtime:secrets-hidden (tuatara.buffer:buffer-name buffer))
                                        "No buffer"))
     ;; what other programs do, listed after, never marked
     :after (let ((outside (outside-work)))
              (append (loop for (words percent who) in outside
                            append (table-row-pieces *jobs-columns*
                                                     (list "  "
                                                           (cons (if percent (format nil "~d%" percent) "working")
                                                                 :job-queued)
                                                           (tuatara.runtime:secrets-hidden
                                                            (format nil "~a: ~a" who words)))))
                      (and (null entries) (null outside) (list (format nil "~%   No jobs in the background~%")))))
     :point point :key key
     :refill (lambda (list) (jobs-render list :keep)))))

(defun jobs-key (list)
  "What *Jobs* shows, cheaply: each job listed, with its buffer's name and the
words that say how far it has got and what it does, and the work of other
programs; another key means the list is out of date (KEEP-SHOWN-CURRENT)."
  (declare (ignore list))
  (append (mapcar (lambda (entry)
                    (if (queued-job-p entry)
                        (list entry (tuatara.buffer:buffer-name (queued-job-buffer entry)) (queued-job-told entry))
                        (list entry (tuatara.runtime:job-buffer-name entry) (tuatara.runtime:job-state-told entry)
                              (tuatara.runtime:job-told entry))))
                  (jobs-entries))
          (outside-work)))

(keep-shown-current 'jobs-mode 'jobs-key)

(define-command jobs-manager (:cursors :once)
  "List the jobs in the background in *Jobs*, a section for each buffer: the
job running there, with how far it has got, and those waiting their turn, in
the order they will run, their text painted in the buffer meanwhile. The keys
there are jobs-mode's."
  (let ((list (buffer-in-mode "*Jobs*" 'jobs-mode)))
    (show-buffer list)
    (jobs-render list :first-entry)))

(defmethod list-entry-noun ((mode jobs-mode))
  "A job."
  "job")

(defmethod visit-entry ((mode jobs-mode) list entry other)
  "Show the buffer of ENTRY, a job of the list, or with OTHER show it in another
window and go there, the list staying in its own."
  (declare (ignore list))
  (let ((buffer (job-entry-buffer entry)))
    (cond ((null buffer) (refuse "This job has no buffer"))
          ((not (live-buffer-p buffer)) (refuse "The job's buffer has been killed"))
          (other (pop-to-buffer buffer :other t))
          (t (show-buffer buffer)))))

(defun jobs-ended-words (waiting running)
  "What is said after WAITING jobs were dropped and RUNNING ones stopped:
\"Dropped 1 waiting job; stopping 2 jobs\", each part left out for none."
  (format nil "~@(~{~a~^; ~}~)"
          (remove nil (list (and (plusp waiting) (format nil "dropped ~d waiting job~:p" waiting))
                            (and (plusp running) (format nil "stopping ~d job~:p" running))))))

(defmethod delete-entries ((mode jobs-mode) list jobs mark)
  "Drop JOBS waiting their turn and stop those running, after asking: a job
dropped never runs, one stopped leaves the text as it was. The jobs waiting
after one stopped move up."
  (declare (ignore mark))
  (let ((waiting (remove-if-not #'queued-job-p jobs))
        (running (remove-if #'queued-job-p jobs)))
    (when (ask-list-question (y-or-n-p*)
            (list-question (cond ((and waiting running) "Drop or stop") (waiting "Drop") (t "Stop"))
                           "job" jobs
                           :name-of (lambda (job)
                                      (let ((buffer (job-entry-buffer job)))
                                        (if buffer (tuatara.buffer:buffer-name buffer) "without a buffer")))))
      (mapc #'drop-queued-job waiting)
      (mapc #'tuatara.runtime:job-stop running)
      (unmark-list list)
      (message "~a" (jobs-ended-words (length waiting) (length running))))))

(defun install-jobs ()
  "Have the jobs in the background be taken in as they end. Have the jobs
waiting their turn start as each buffer's job ends, their text painted. Have
the jobs running or waiting asked about before their buffer is killed or the
editor left, and stopped when their buffer is killed. Have an edit by a
command that would spoil the work of a job running over the text it touches
asked about first (GUARD-JOB-EDITS). The mode line's sign of the work
\(PROCESSING-MODE-LINE) is shown with those of directories kept read
\(MODE-LINE-SIGNS)."
  (pushnew 'job-queue-tick *tick-functions*)
  (pushnew 'jobs-tick *tick-functions*)
  (pushnew 'queue-highlights *job-highlight-functions*)
  (pushnew 'jobs-kill-query *kill-buffer-query-functions*)
  (pushnew 'settle-jobs tuatara.buffer:*kill-buffer-functions*)
  (pushnew 'jobs-quit-query *quit-query-functions*)
  (pushnew 'guard-job-edits tuatara.buffer:*before-edit-functions*)
  (entry-list-keys 'jobs-mode "the list of jobs (\\[jobs-manager])"))

;;; Work done in the background, then taken in on the editor's thread

(define-record (later-job (:include tuatara.runtime:job)
                          (:constructor make-later-job (buffer words work then failed))
                          (:copier nil))
  "WORK, a function of no arguments, run in the background for BUFFER; then
THEN, a function of what it returned, on the editor's thread, or FAILED, a
function of the words saying why it gave nothing (WORK-LATER)."
  (words nil :documentation "What LATER-JOB is doing, in words: \"reading the colours\".")
  (work nil :documentation "The function LATER-JOB runs in the background.")
  (then nil :documentation "The function LATER-JOB calls on the editor's thread with what its work returned.")
  (failed nil :documentation "The function LATER-JOB calls on the editor's thread with why its work gave
nothing, or NIL.")
  (result nil :documentation "What the work of LATER-JOB returned, once done.")
  (between-commands nil :documentation "True when LATER-JOB is taken in only between commands.")
  (at-exit :quiet :type (member :quiet :stop)
           :documentation "What is done to LATER-JOB, running, at a kill of its buffer or an exit:
:QUIET or :STOP (TUATARA.RUNTIME:JOB-AT-EXIT)."))

(defmethod tuatara.runtime:job-between-commands-p ((job later-job))
  "True for JOB made to be taken in only between commands (WORK-LATER)."
  (later-job-between-commands job))

(tuatara.runtime:define-job-words later-job
  :at-exit (later-job-at-exit job)
  :doing (later-job-words job)
  :description (later-job-words job)
  :verb (later-job-words job)
  :left-words "not done")

(defun work-later (buffer words work then &key failed finally between-commands (at-exit :quiet))
  "Run WORK, a function of no arguments, in the background as a job of BUFFER
\(NIL for none), WORDS saying what it does (\"reading the colours\") in the
mode line's P sign and \\[jobs-manager]; then call THEN with what WORK
returned, on the editor's thread. When WORK gives nothing (an error, the job
stopped), FAILED is called there with the words saying why instead, and
without FAILED they are said in the echo area. Neither is called once BUFFER
has been killed. FINALLY, a function of no arguments, is called there last
in every case, a killed BUFFER or the job forgotten too, once WORK has
returned or will never begin (TUATARA.RUNTIME:WHEN-JOB-TAKEN-IN), to let go
of what WORK took. With BETWEEN-COMMANDS, THEN is called only between
commands, never inside one taking jobs in (TAKE-IN-SOON). AT-EXIT says what
is done to WORK still running at a kill of BUFFER or an exit: :QUIET, as
standard, stops it without asking, for work that only shows something; :STOP
asks first, for work whose end matters, a change to be kept. Returns the job,
for TAKE-IN-SOON. Called on the editor's thread. Complexity: O(1); returns at
once."
  (check-type at-exit (member :quiet :stop))
  (let ((job (tuatara.runtime:start-job-thread (let ((job (make-later-job buffer words work then failed)))
                                                 (setf (later-job-between-commands job) between-commands
                                                       (later-job-at-exit job) at-exit)
                                                 job)
                                               (lambda (job)
                                                 (setf (later-job-result job) (funcall (later-job-work job))))
                                               :name "tuatara work")))
    (when finally
      (tuatara.runtime:when-job-taken-in job finally))
    job))

(defparameter *matches-later-rounds* 8
  "How many times one piece of work is done again after its matches of the
code were found in the background (MATCHES-LATER), each time asking for
others: past that it is refused.")

(defun matches-later (condition words again &key (buffer (current-buffer)) copy
                                                 (state (lambda () (tuatara.buffer:buffer-point buffer))))
  "Find the matches of the code CONDITION, a TUATARA.SYNTAX:MATCHES-GIVEN-UP,
says were given up on the editor's thread in the background, with the full
time, on a copy of the syntax tree, as a job of BUFFER said in WORDS
\(WORK-LATER), taken in between commands; then call AGAIN, a function of no
arguments, with them at hand (TUATARA.SYNTAX:*MATCHES-AT-HAND*), when BUFFER is
still the one shown with its text as it was and STATE, a function of no
arguments (its point unless given), giving what it gave now (EQUAL), else say
it was not done. True when that is under way, or such work for WORDS is there
already, running or waiting to be taken in (said then). NIL, nothing started,
past *MATCHES-LATER-ROUNDS* rounds, for matches asked once already, or when the
tree cannot be copied. COPY, when given, is a copy of the tree made already
\(TUATARA.SYNTAX:COPY-TREE-POINTER), let go once done with, or at once when
nothing is started."
  (let ((request (tuatara.syntax:matches-given-up-request condition))
        (at-hand tuatara.syntax:*matches-at-hand*))
    (cond ((find-if (lambda (job) (and (later-job-p job) (equal words (later-job-words job))))
                    ;; running, or ended and waiting for a command to end
                    (tuatara.runtime:jobs-of buffer))
           (message "Still ~a" words)
           (when copy (tuatara.syntax:free-tree copy))
           t)
          ((or (>= (length at-hand) *matches-later-rounds*)
               (nth-value 1 (apply #'tuatara.syntax:found-matches request)))
           (when copy (tuatara.syntax:free-tree copy))
           nil)
          (t
           (destructuring-bind (query tree rope start end) request
             (let ((copy (or copy (tuatara.syntax:copy-tree-pointer tree))))
               (when copy
                 (let ((version (tuatara.buffer:buffer-version buffer))
                       (now (funcall state)))
                   (work-later buffer words
                               (lambda () (tuatara.syntax:matches-found query copy rope start end))
                               (lambda (matches)
                                 (if (and (eq buffer (current-buffer))
                                          (eq version (tuatara.buffer:buffer-version buffer))
                                          (equal now (funcall state)))
                                     (let ((tuatara.syntax:*matches-at-hand*
                                             (cons (tuatara.syntax:found-matches-entry request matches) at-hand)))
                                       (funcall again))
                                     (message "~@(~a~) was not done: the text changed meanwhile" words)))
                               :finally (lambda () (tuatara.syntax:free-tree copy))
                               :between-commands t)
                   (echo "~@(~a~) in the background" words)
                   t))))))))

(defmethod tuatara.command:host-matches-later ((host defaults-host) command condition state)
  "Run COMMAND again, its prefix argument and key as they were, once the
matches CONDITION says were given up on are found in the background
\(MATCHES-LATER), when the buffer's point, mark and selection are still
STATE (TUATARA.COMMAND:HOST-COMMAND-STATE)."
  (let ((prefix (prefix-given))
        (key (editor-this-key *editor*))
        (buffer (current-buffer)))
    (matches-later condition (format nil "reading the code for ~(~a~)" command)
                   (lambda ()
                     (let ((typed (editor-this-key *editor*)))
                       (set-prefix *editor* (car prefix) (cdr prefix))
                       (setf (editor-this-key *editor*) key)
                       (unwind-protect (run-command *editor* command)
                         (setf (editor-this-key *editor*) typed)
                         (set-prefix *editor* nil))))
                   :buffer buffer
                   :state (lambda () (tuatara.command:host-command-state host buffer)))))

(defmethod tuatara.command:host-command-state ((host defaults-host) buffer)
  "The point, mark and active region of BUFFER, and its line selection, its
cursors and its rectangle, so that a command may be run again from where it
began (TUATARA.COMMAND:RUN-COMMAND-BODY)."
  (list (call-next-method)
        (line-selection-anchor buffer)
        (and (split-here-p buffer) :cursors)
        (and (rectangle-live-p buffer) :rectangle)))

(defmethod tuatara.command:host-restore-command-state ((host defaults-host) buffer state)
  "Put BUFFER's point, mark, active region and line selection back as STATE
has them; NIL, nothing put back, while it has cursors or a rectangle, or had
them then."
  (destructuring-bind (core line cursors rectangle) state
    (unless (or cursors rectangle (split-here-p buffer) (rectangle-live-p buffer))
      (setf (tuatara.buffer:buffer-local buffer 'line-selection-anchor) line)
      (call-next-method host buffer core))))

(defmethod tuatara.runtime:job-take-in ((job later-job))
  "Give what JOB's work returned to the function waiting for it, or say why it
gave nothing (WORK-LATER)."
  (unless (killed-job-buffer-p job)
    (if (eq (tuatara.runtime:job-status job) :done)
        (funcall (later-job-then job) (later-job-result job))
        (let ((words (format nil "~a was ~:[not done: ~a~;stopped~]"
                             ;; the first letter alone changed: a file's name in the words stays as it is
                             (string-upcase (later-job-words job) :end 1)
                             (eq (tuatara.runtime:job-status job) :stopped)
                             (or (tuatara.runtime:job-error job) "it ended unexpectedly"))))
          (if (later-job-failed job)
              (funcall (later-job-failed job) words)
              (message "~a" words))))))
