;;;; lisp/org/clock.lisp --- Org's clock: time spent on a task, kept in its LOGBOOK, shown while it runs.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; C-c C-x I clocks in on the headline point is under: a line CLOCK:
;;;; [2026-10-01 Thu 17:30] goes into its :LOGBOOK: drawer, the newest first,
;;;; after its planning line and properties, as Org puts it. C-c C-x O
;;;; clocks out, the line finished with the time it ended and how long it
;;;; ran (=> 1:12); C-c C-x C cancels it, the line taken away; C-c C-x J
;;;; goes to the task. While it runs the mode line and the window's title
;;;; show [0:22] (Task); quitting asks whether to clock out first.

(in-package #:tuatara.defaults)

(define-setting *org-clock-into-drawer* t
  "Where clock lines go.
- t: into a :LOGBOOK: drawer of their headline.
- nil: right under the headline."
  :values boolean)

(define-record (org-clock (:conc-name org-clock-))
  "The clock running: the BUFFER of the task, an anchor on the start of its
CLOCK: LINE, when it STARTED (universal time, whole minutes), the TASK's
title and the PATH of its file, where its line is found again when the
buffer is killed (ORG-CLOCK-LIVE-BUFFER)."
  (buffer nil :documentation "The buffer of the task ORG-CLOCK is running for.")
  (line nil
        :documentation "An anchor on the start of the CLOCK: line of ORG-CLOCK, following the edits made in its
buffer.")
  (started nil :documentation "When ORG-CLOCK started, in universal time and whole minutes.")
  (task nil :documentation "The title of the task ORG-CLOCK is running for.")
  (path nil
        :documentation "The path of the file the task of ORG-CLOCK is in, where its line is found again when the
buffer is killed.")
  (shown nil
         :documentation "What the mode line last showed of ORG-CLOCK: (MINUTES TASK ITEM), ITEM its text and face,
made again only when the minutes or the task change."))

(defvar *org-clock* nil
  "The clock running, an ORG-CLOCK, or NIL.")

(defun org-duration-text (minutes)
  "MINUTES as a clock line writes its duration: \" 1:12\", \"39:35\"."
  (multiple-value-bind (hours minutes) (floor (max 0 minutes) 60)
    (format nil "~2d:~2,'0d" hours minutes)))

(defun org-minute (time)
  "The universal TIME without its seconds, as a timestamp keeps it."
  (* 60 (floor time 60)))

(defun org-clock-display (clock now)
  "What the mode line shows of CLOCK at the universal time NOW, its text,
[0:22] (Task), with its face, as a list; the same list while the minute is
the same."
  (let ((minutes (floor (- now (org-clock-started clock)) 60))
        (shown (org-clock-shown clock)))
    (if (and shown (eql (first shown) minutes) (eq (second shown) (org-clock-task clock)))
        (third shown)
        (third (setf (org-clock-shown clock)
                     (list minutes (org-clock-task clock)
                           (list (format nil "[~a] (~a)" (string-left-trim " " (org-duration-text minutes))
                                         (org-clock-task clock))
                                 :org-mode-line-clock)))))))

(defun org-clock-line-start (clock)
  "Where CLOCK's line begins now in its buffer (octets), or NIL when it is gone."
  (let ((buffer (org-clock-buffer clock)))
    (and (live-buffer-p buffer)
         (ignoring-errors-reported ("finding the line of the clock in ~a" (tuatara.buffer:buffer-name buffer))
           (tuatara.text:anchor-position (org-clock-line clock) (tuatara.buffer:buffer-version buffer))))))

(defun org-clock-hold (clock buffer octet)
  "Hold CLOCK to its CLOCK: line beginning at OCTET of BUFFER, BUFFER's file
kept as its own, where it is found again (ORG-CLOCK-LIVE-BUFFER). The copy
here of a file on another machine is not kept: that clock stops with its
buffer, as one in a buffer of no file does."
  (setf (org-clock-buffer clock) buffer
        (org-clock-path clock) (and (not (buffer-remote buffer)) (tuatara.buffer:buffer-file buffer))
        (org-clock-line clock) (tuatara.text:make-anchor (tuatara.buffer:buffer-version buffer) octet :bias :after)))

(defun org-clock-task-start (clock)
  "Where the task CLOCK runs for begins, as two values: its buffer, live
\(ORG-CLOCK-LIVE-BUFFER), and the octet of the first line of the list item
with a checkbox whose :LOGBOOK: holds the clock's line, else of the headline
it is under. NIL when the line or the buffer is gone."
  (let* ((buffer (org-clock-live-buffer clock))
         (octet (and buffer (org-clock-line-start clock)))
         (parse (and octet (org-parse-now buffer))))
    (when parse
      (let* ((tree (org-parse-tree parse))
             (position (org-parse-char parse octet))
             (item (org-node-at tree position
                                (lambda (node)
                                  (and (eq (org-node-type node) 'item) (org-property node :checkbox)
                                       (< position (org-item-own-end node))))
                                :innermost t))
             (owner (or item (org-current-headline tree position))))
        (and owner (values buffer (org-parse-octet parse (org-node-begin owner))))))))

(defun org-clock-line-within (buffer start end)
  "Which line of BUFFER from the octet START, counted from 0, the running
clock's line is, when it is there below the octet END; else NIL."
  (let ((at (and *org-clock* (eq (org-clock-buffer *org-clock*) buffer) (org-clock-line-start *org-clock*))))
    (and at (<= start at) (< at end)
         (tuatara.text:rope-count-newlines (tuatara.buffer:buffer-text buffer) start at))))

(defun org-clock-follow (buffer start line)
  "Hold the running clock to the line LINE (from 0) of BUFFER from the octet
START, where an entry moved with it went (ORG-CLOCK-LINE-WITHIN)."
  (let ((at start))
    (dotimes (i line) (setf at (next-line-start buffer at)))
    (org-clock-hold *org-clock* buffer at)))

(defun org-clock-live-buffer (clock)
  "CLOCK's buffer, live: when the buffer it ran in was killed, its file
visited again, unseen, and its open CLOCK: line, of the time it started,
held again (ORG-CLOCK-HOLD). NIL, the clock stopped and that said, when the
file or the line is no longer there, or the buffer had no file."
  (let ((buffer (org-clock-buffer clock))
        (path (org-clock-path clock)))
    (if (live-buffer-p buffer)
        buffer
        (let* ((buffer (and path (eq (tuatara.io:path-kind path) :regular) (tuatara.io:visit-file path)))
               (parse (and buffer (org-parse-now buffer)))
               (text (and parse (org-parse-text parse)))
               (line (format nil "CLOCK: ~a" (org-timestamp-text (org-clock-started clock))))
               (at (and text (loop for at = (search line text :test #'char-equal)
                                   then (search line text :start2 (1+ at) :test #'char-equal)
                                   while at
                                   do (multiple-value-bind (from to)
                                          (org-read-clock-line text (string-line-start text at))
                                        (when (and from (not to)) (return at)))))))
          (if at
              (progn (org-clock-hold clock buffer (org-parse-octet parse (string-line-start text at)))
                     buffer)
              (progn (when (eq *org-clock* clock) (setf *org-clock* nil))
                     (message "The clock's open CLOCK: line is no longer ~:[there~;~:*in ~a~]: the clock stopped (~a)"
                              (and path (abbreviated-path path)) (org-clock-task clock))
                     nil))))))

(defparameter *org-clocks-named* 5
  "How many clocks left open, besides the one taken up, are named when
Tuatara finds them (ORG-CLOCK-TAKE-UP); the rest are counted.")

(defun org-clock-take-up (open)
  "Of OPEN, the clocks left running (ORG-CLOCKS-LEFT-OPEN), have the one
started last run again from when it started, unless a clock runs already,
and say so; name the others left open, in *Notifications* too, so that none
is forgotten with only its start. The clock running, or NIL."
  (let* ((last (first open))
         (running (or *org-clock*
                      (and last (progn (setf *org-clock* last) (and (org-clock-live-buffer last) last)))))
         (others (remove-if (lambda (clock) (and running (equal (org-clock-path clock) (org-clock-path running))
                                                 (eql (org-clock-started clock) (org-clock-started running))))
                            open)))
    (when (and running (eq running last))
      (message "The clock open since ~a runs again: ~a"
               (format-time "%F %R" (org-clock-started running))
               (org-clock-task running)))
    (when others
      (let ((words (names-shown others :most *org-clocks-named* :separator :words
                                       :name-of (lambda (clock)
                                                  (format nil "~a since ~a" (org-clock-task clock)
                                                          (format-time "%F %R" (org-clock-started clock)))))))
        (notify (format nil "~d CLOCK: line~:p left open, with only a start" (length others)) words
                :source "Clock" :desktop nil)
        (message "Open CLOCK: lines left as well, with only a start: ~a" words)))
    running))

(defvar *org-clocks-none-open* nil
  "The agenda files as they were (ORG-AGENDA-SOURCES-KEY) when they were last
found to have no clock left running, or NIL.")

(sb-ext:defglobal **org-clocks-looking** nil
  "The thread looking in the agenda files for clocks left running
\(ORG-CLOCKS-LOOK-IN-BACKGROUND) while it runs; once it has found them, the
editor whose session they were handed to, to be taken up on its thread; else
NIL.")

(defun org-clocks-look-in-background ()
  "Look in the agenda files for clocks left running (ORG-CLOCKS-LEFT-OPEN) on a
thread of their own, the files open taken here, and take them up on the
editor's thread (ORG-CLOCK-TAKE-UP), or note that there are none
\(*ORG-CLOCKS-NONE-OPEN*). Not started again while it looks, nor while what it
found waits to be taken up in the session it was handed to: once that session
has ended, it is looked for again."
  (let ((looking **org-clocks-looking**))
    (unless (if (typep looking 'sb-thread:thread)
                (sb-thread:thread-alive-p looking)
                (and looking (eq looking (running-editor))))
      ;; the thread is noted only when the job has not noted the editor already: its word is the later one
      (sb-ext:compare-and-swap
       (symbol-value '**org-clocks-looking**) looking
       (org-agenda-in-background "tuatara clocks left open"
                                 (lambda (snapshot)
                                   (let ((found (org-clocks-left-open))
                                         (key (mapcar #'third snapshot)))
                                     (setf **org-clocks-looking** (running-editor))
                                     (defer-action (lambda ()
                                                     (unwind-protect
                                                          (if found
                                                              (org-clock-take-up found)
                                                              (setf *org-clocks-none-open* key))
                                                       (setf **org-clocks-looking** nil)))))))))))

(defun org-clocks-left-open-noted (&optional (now (org-now)))
  "ORG-CLOCKS-LEFT-OPEN at NOW, looked for again only when an agenda file
changed since none was found (*ORG-CLOCKS-NONE-OPEN*). When the agenda files
to read again are not small (ORG-AGENDA-FILES-READ-SOON-P), they are looked
through in the background instead (ORG-CLOCKS-LOOK-IN-BACKGROUND), and that is
said in a refusal."
  (let ((key (org-agenda-sources-key)))
    (cond ((and *org-clocks-none-open* (equal key *org-clocks-none-open*)) nil)
          ((org-agenda-files-read-soon-p (org-agenda-file-paths))
           (or (org-clocks-left-open now)
               (progn (setf *org-clocks-none-open* key) nil)))
          (t (org-clocks-look-in-background)
             (refuse "Looking for a clock left running in the agenda files: ask again in a moment")))))

(defun org-clock-running ()
  "The clock running: *ORG-CLOCK*, else the one left running in the agenda
files that was started last (ORG-CLOCK-TAKE-UP), as after a restart,
running again from when it started; NIL when there is none."
  (or *org-clock* (org-clock-take-up (org-clocks-left-open-noted))))

(sb-ext:defglobal **org-clock-looked-for** nil
  "True once Tuatara, as it started, began looking in the agenda files for
clocks left running (ORG-CLOCK-START-TICK): it looks once a session.")

(defun org-clock-start-tick (editor)
  "Tick function: once, as Tuatara starts, look in the agenda files for
clocks left running in the background (ORG-CLOCKS-LOOK-IN-BACKGROUND), so
that the mode line shows the clock from the start. NIL: not again."
  (declare (ignore editor))
  (unless **org-clock-looked-for**
    (setf **org-clock-looked-for** t)
    (org-clocks-look-in-background))
  nil)

(defun org-clock-open-line (clock)
  "CLOCK's line in its buffer as two values, its start and end (octets), when
it is still an open CLOCK: line; else NIL."
  (let* ((buffer (org-clock-buffer clock))
         (start (org-clock-line-start clock)))
    (when start
      (let* ((end (tuatara.buffer:buffer-line-end buffer start))
             (line (tuatara.buffer:buffer-string buffer :start start :end end)))
        (multiple-value-bind (from to duration) (org-read-clock-line line)
          (when (and from (not to) (not duration))
            (values start end)))))))

(defun org-clock-in-here (buffer &key (now (org-now)))
  "Clock in on the task at BUFFER's point, the clock running clocked out
first: the list item with a checkbox whose first line point is on, else the
headline it is under. CLOCK: and the time go at the top of its :LOGBOOK:
drawer (ORG-LOG-EDIT), made when it has none; a headline's with no drawer
when *ORG-CLOCK-INTO-DRAWER* is NIL, though BUFFER is narrowed to a part
below the headline. Saved when that is BUFFER's only change
\(ORG-SAVE-CHANGED), so that the clock runs again after a restart."
  (flet ((task-at-point ()
           ;; the parse, the checkbox item or headline point is under, and the item when it is one
           (let* ((parse (org-parse-now buffer))
                  (tree (and parse (org-parse-tree parse)))
                  (text (and parse (org-parse-text parse)))
                  (position (and parse (org-parse-point parse)))
                  (item (and tree (org-checkbox-item-at tree text position))))
             (values parse item (or item (and tree (org-current-headline tree position)))))))
    (multiple-value-bind (parse item owner) (task-at-point)
      (when (and owner *org-clock*)
        ;; the clock running is stopped only when there is a task to clock in on; its line changes the
        ;; text the new one goes into, so the parse is made again
        (org-clock-out-now :now now)
        (multiple-value-setq (parse item owner) (task-at-point)))
      (if (null owner)
          (message "Not under a headline: clock in on a task")
          (let* ((text (org-parse-text parse))
                 (position (org-parse-point parse))
                 (started (org-minute now))
                 (line (format nil "CLOCK: ~a" (org-timestamp-text started)))
                 (title (if item (org-checkbox-title item text) (or (org-property owner :raw-value) "")))
                 (edit (org-log-edit owner text (list line) :drawer (or item *org-clock-into-drawer*)))
                 (at (search line (third edit)))
                 ;; where the clock's line begins in the text after the edit
                 (line-start (+ (first edit) (string-line-start (third edit) at)))
                 (modified (tuatara.io:changes-unsaved-p buffer)))
            ;; the task's headline may be above the part of the buffer shown
            (tuatara.buffer:with-narrowing-lifted (buffer)
              (org-apply-edits parse (list edit) :point position))
            (setf *org-clock* (make-org-clock :started started :task title))
            (org-clock-hold *org-clock* buffer (org-parse-octet parse line-start))
            (org-save-changed buffer modified :existing t)
            (message "Clock starts at ~a: ~a" (format-time "%R" started) title))))))

(define-command org-clock-in (:cursors :once)
  "Clock in on the task point is under (\\`C-c C-x I'): CLOCK: and the time go into its :LOGBOOK: drawer, made
when it has none, after its planning line and properties; a clock running is
clocked out first. While it runs, the mode line and the window's title show
how long, and the task. On a list item's line with a checkbox, on that item:
its CLOCK: line goes into a :LOGBOOK: drawer under it. The note is saved at
once when the clock's line is its only change, so that the clock runs again
after a restart; with changes of yours not saved in it, it is left for you
to save."
  (org-clock-in-here (current-buffer)))

(defun org-clock-out-now (&key (now (org-now)))
  "Clock out of the clock running: its line finished with the time it ended
and how long it ran (=> 1:12), and saved when that is its buffer's only
change (ORG-SAVE-CHANGED). The line is finished wherever it is, though its
buffer is narrowed to another part; the clock stops only once it is."
  (let ((clock *org-clock*))
    (unless (and clock (org-clock-live-buffer clock))
      (return-from org-clock-out-now nil))
    ;; a buffer that may not be written keeps the clock running, its line open
    (check-writable (org-clock-buffer clock))
    (multiple-value-bind (start end) (org-clock-open-line clock)
      (if (null start)
          (progn (setf *org-clock* nil)
                 (message "The clock's line is gone: nothing to finish"))
          (let* ((buffer (org-clock-buffer clock))
                 (ended (org-minute now))
                 (minutes (floor (- ended (org-clock-started clock)) 60))
                 (line (tuatara.buffer:buffer-string buffer :start start :end end))
                 (indent (subseq line 0 (or (position-if-not #'space-or-tab-char-p line) 0)))
                 (new (format nil "~aCLOCK: ~a--~a => ~a" indent (org-timestamp-text (org-clock-started clock))
                              (org-timestamp-text ended) (org-duration-text minutes)))
                 (point (tuatara.buffer:buffer-point buffer))
                 (modified (tuatara.io:changes-unsaved-p buffer)))
            ;; the task's line may be outside the part of its buffer shown
            (tuatara.buffer:with-narrowing-lifted (buffer)
              (tuatara.buffer:buffer-replace buffer start end new))
            ;; point on the line stays on it, as far in as the new line goes
            (setf (tuatara.buffer:buffer-point buffer)
                  (if (> point end)
                      (+ point (- (tuatara.text:string-octet-length new) (- end start)))
                      (min point (+ start (tuatara.text:string-octet-length new)))))
            ;; the clock is let go only once its line is finished
            (setf *org-clock* nil)
            (org-save-changed buffer modified :existing t)
            (message "Clock stopped at ~a after ~a: ~a" (format-time "%R" ended)
                     (string-left-trim " " (org-duration-text minutes)) (org-clock-task clock)))))))

(define-command org-clock-out (:cursors :once)
  "Clock out (\\`C-c C-x O', from any buffer \\`C-x a o'):
the clock's line finished with the time it ended and how long it ran; with
none running, of the one left open in the agenda files (ORG-CLOCK-RUNNING).
The note is saved at once when the clock's line is its only change, so
that the clock stays stopped after a restart; with changes of yours not
saved in it, it is left for you to save."
  (if (org-clock-running) (org-clock-out-now) (message "No clock is running")))

(define-command org-clock-cancel (:cursors :once)
  "Stop the clock running and take its line away
(\\`C-c C-x C'): its :LOGBOOK: drawer too, when nothing else is in it;
saved when that is its buffer's only change, as \\[org-clock-out] does."
  (let ((clock (org-clock-running)))
    (cond
      ((null clock) (message "No clock is running"))
      ((null (org-clock-live-buffer clock)))
      (t
       (check-writable (org-clock-buffer clock))
       (multiple-value-bind (start end) (org-clock-open-line clock)
         (if (null start)
             (progn (setf *org-clock* nil)
                    (message "The clock's line is gone: clock cancelled"))
             (let* ((buffer (org-clock-buffer clock))
                    (after (next-line-start buffer end))
                    (before (tuatara.buffer:buffer-line-start buffer (max 0 (1- start))))
                    (above (and (plusp start) (tuatara.buffer:buffer-string buffer :start before :end start)))
                    (below (tuatara.buffer:buffer-line-text buffer after))
                    (blank '(#\Space #\Tab #\Return #\Newline))
                    (empty-drawer (and above (string= (string-trim blank above) ":LOGBOOK:")
                                       (string= (string-trim blank below) ":END:")))
                    (modified (tuatara.io:changes-unsaved-p buffer)))
               ;; the task's line may be outside the part of its buffer shown
               (tuatara.buffer:with-narrowing-lifted (buffer)
                 (if empty-drawer
                     (tuatara.buffer:buffer-delete buffer before (next-line-start buffer after))
                     (tuatara.buffer:buffer-delete buffer start after)))
               ;; the clock is let go only once its line is gone
               (setf *org-clock* nil)
               (org-save-changed buffer modified :existing t)
               (message "Clock cancelled: ~a" (org-clock-task clock)))))))))

(define-command org-clock-goto (:cursors :once)
  "Go to the task the clock runs on (\\`C-c C-x J', in the agenda \\`C-c J',
from any buffer \\`C-x a j'): its file opened again when its buffer was
killed; with none running, one left open in the agenda files, as after a
restart, runs again (ORG-CLOCK-RUNNING)."
  (let* ((clock (org-clock-running))
         (start (and clock (org-clock-live-buffer clock) (org-clock-line-start clock))))
    (if (null start)
        (unless (and clock (null *org-clock*)) (message "No clock is running"))
        (let ((buffer (org-clock-buffer clock)))
          (show-buffer buffer)
          ;; the task's headline: the nearest headline above, the clock's line shown
          (goto-shown buffer (loop with rope = (tuatara.buffer:buffer-text buffer)
                                   for line = (tuatara.buffer:buffer-line-start buffer start)
                                     then (tuatara.buffer:buffer-line-start buffer (1- line))
                                   when (or (zerop line) (org-stars rope line))
                                     return line)
                      :open start)))))

(defun org-update-clock-line (parse position)
  "When the line of the character POSITION of PARSE (an ORG-PARSE) is a
finished CLOCK: line, write its duration again from its two times; true when it was."
  (let* ((text (org-parse-text parse))
         (start (string-line-start text position))
         (line (org-line-at text start)))
    (multiple-value-bind (from-text to-text duration to-end) (org-read-clock-line line)
      (declare (ignore duration))
      (let ((from (and to-text (org-ts-universal-time from-text))) (to (and to-text (org-ts-universal-time to-text))))
        (when (and from to)
          (let* ((minutes (floor (- to from) 60))
                 (new (format nil "~a => ~a" (subseq line 0 to-end) (org-duration-text minutes))))
            (org-replace-chars parse start (+ start (length line)) new :point (min position (+ start (length new))))
            (message "Clock line: ~a" (string-left-trim " " (org-duration-text minutes)))
            t))))))

(defun org-clock-mode-line (editor buffer)
  "For the mode line: the clock running, how long and on what task."
  (declare (ignore editor buffer))
  (and *org-clock* (org-clock-display *org-clock* (org-now))))

(defun org-clock-title (editor)
  "For the window's title: the clock running, how long and on what task."
  (declare (ignore editor))
  (and *org-clock* (first (org-clock-display *org-clock* (org-now)))))

(defun org-clock-tick (editor)
  "While a clock runs, ask to be called again when the minute changes, for the mode line to show it."
  (declare (ignore editor))
  (and *org-clock* (- 60 (mod (org-now) 60))))

(defun org-clock-quit-query ()
  "Before quitting: with a clock running, ask whether to clock out first."
  (when (and *org-clock*
             (y-or-n-p* (format nil "The clock runs on ~a: clock out before quitting?" (org-clock-task *org-clock*))))
    (org-clock-out-now))
  t)

(defun install-org-clock ()
  "Bind Org's clock keys in Org buffers, \\`C-c C-x I' clocking in, \\`C-c C-x O'
out, \\`C-c C-x C' cancelling and \\`C-c C-x J' going to the task, show the
clock running, and ask about it before quitting."
  (let ((keymap (mode-keymap 'org-mode)))
    (define-key keymap "C-c C-x I" 'org-clock-in)
    (define-key keymap "C-c C-x O" 'org-clock-out)
    (define-key keymap "C-c C-x C" 'org-clock-cancel)
    (define-key keymap "C-c C-x J" 'org-clock-goto))
  (pushnew 'org-clock-mode-line *mode-line-functions*)
  (pushnew 'org-clock-title *title-functions*)
  (pushnew 'org-clock-tick *tick-functions*)
  (pushnew 'org-clock-quit-query *quit-query-functions*)
  (pushnew 'org-clock-buffer-killed tuatara.buffer:*kill-buffer-functions*))

(defun org-clock-buffer-killed (buffer)
  "When BUFFER, being killed, holds the clock running: one in a file runs on,
its file opened again when it is asked for (ORG-CLOCK-LIVE-BUFFER); one in a
buffer of no file stops, its line left as it is, open. Either is said."
  (let ((clock *org-clock*))
    (when (and clock (eq (org-clock-buffer clock) buffer))
      (if (org-clock-path clock)
          (message "The clock on ~a runs on; \\[org-clock-goto] opens its file again" (org-clock-task clock))
          (progn
            (setf *org-clock* nil)
            (message "The clock on ~a stopped with its buffer; its CLOCK: line stays open" (org-clock-task clock)))))))
