;;;; test/org-agenda.lisp --- Org's clock, scheduling, tags and agenda.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defun org-masked-times (text)
  "TEXT with its timestamps written [T] and its clock durations D, to compare clock lines made at any time."
  (cl-ppcre:regex-replace-all "=> +\\d+:\\d\\d" (cl-ppcre:regex-replace-all "\\[\\d{4}-\\d\\d-\\d\\d [A-Za-z]+ \\d\\d:\\d\\d\\]" text "[T]") "=> D"))

(define-modal-test (org clock)
  (flet ((clocked (keys text)
           (prog1 (org-masked-times (org-text-after keys text))
             (setf tuatara.defaults::*org-clock* nil))))
    ;; into a :LOGBOOK: drawer made after the headline, its planning line and properties, as Org puts it
    (is string= (format nil "* TODO Task~%:LOGBOOK:~%CLOCK: [T]--[T] => D~%:END:~%Body~%* Next~%")
        (clocked "C-c C-x I C-c C-x O" (format nil "* TODO Task~%Body~%* Next~%")))
    (is string= (format nil "* TODO Task~%SCHEDULED: <2026-10-02 Fri>~%:PROPERTIES:~%:ID: x~%:END:~%:LOGBOOK:~%CLOCK: [T]--[T] => D~%:END:~%Body~%")
        (clocked "C-c C-x I C-c C-x O"
                 (format nil "* TODO Task~%SCHEDULED: <2026-10-02 Fri>~%:PROPERTIES:~%:ID: x~%:END:~%Body~%")))
    ;; into the drawer there, the newest first; from the body too
    (is string= (format nil "* Task~%:LOGBOOK:~%CLOCK: [T]--[T] => D~%CLOCK: [T]--[T] => D~%- Note~%:END:~%Body~%")
        (clocked "j j j C-c C-x I C-c C-x O"
                 (format nil "* Task~%:LOGBOOK:~%CLOCK: [2026-09-30 Wed 10:00]--[2026-09-30 Wed 11:15] =>  1:15~%- Note~%:END:~%Body~%")))
    ;; running: an open line; cancelled: gone, with the drawer it made
    (is string=
        (format nil "* Task~%:LOGBOOK:~%CLOCK: [T]~%:END:~%Body~%")
        (clocked "C-c C-x I" (format nil "* Task~%Body~%")))
    (is string= (format nil "* Task~%Body~%") (clocked "C-c C-x I C-c C-x C" (format nil "* Task~%Body~%")))
    ;; a headline at the end of the text, no newline after it
    (is string= (format nil "* Task~%:LOGBOOK:~%CLOCK: [T]~%:END:~%") (clocked "C-c C-x I" "* Task"))
    ;; clocking in elsewhere clocks out first
    (is string= (format nil "* A~%:LOGBOOK:~%CLOCK: [T]--[T] => D~%:END:~%* B~%:LOGBOOK:~%CLOCK: [T]~%:END:~%")
        (clocked "C-c C-x I g e C-c C-x I" (format nil "* A~%* B~%"))))
  ;; C-c C-c on a clock line writes its duration again, as Org does
  (is string= (format nil "* Task~%CLOCK: [2026-10-01 Thu 17:30]--[2026-10-01 Thu 19:00] =>  1:30~%")
      (org-text-after "j C-c C-c"
                      (format nil "* Task~%CLOCK: [2026-10-01 Thu 17:30]--[2026-10-01 Thu 19:00] =>  0:12~%")))
  (is string= (format nil "* T~%CLOCK: [2026-10-01 Thu 17:30]--[2026-10-03 Sat 09:05] => 39:35~%")
      (org-text-after "j C-c C-c" (format nil "* T~%CLOCK: [2026-10-01 Thu 17:30]--[2026-10-03 Sat 09:05]~%")))
  ;; before the first headline: said
  (true (tuatara.frontend.fake:fake-frame-showing
         (run-keys "M-x o r g - m o d e RET C-c C-x I" :text (format nil "Text~%") :width 80 :height 8)
         "Not under a headline"))
  (setf tuatara.defaults::*org-clock* nil)
  ;; while it runs, the mode line shows it; SPC a O clocks out from anywhere
  (let ((f (run-keys "M-x o r g - m o d e RET C-c C-x I C-x b o t h e r C-j SPC a O"
                     :text (format nil "* TODO Write the report~%")
                     :width 80
                     :height 8)))
    (true (tuatara.frontend.fake:fake-frame-showing f "[0:00] (Write the report)"))
    (true (tuatara.frontend.fake:fake-frame-showing f "Clock stopped")))
  (is eq nil tuatara.defaults::*org-clock*)
  ;; quitting with a clock running asks first
  (let ((f (run-keys "M-x o r g - m o d e RET C-c C-x I C-x C-c" :text (format nil "* Task~%") :width 100 :height 8)))
    (true (tuatara.frontend.fake:fake-frame-showing f "clock out before quitting?")))
  (setf tuatara.defaults::*org-clock* nil))

(define-modal-test (org repeating-tasks)
  ;; C-c C-t on a task done: as Org writes it, every case of test/org/repeats.sexp
  (let ((cases (with-open-file (in (asdf:system-relative-pathname :tuatara "test/org/repeats.sexp")
                                   :external-format :utf-8)
                 (let ((*read-eval* nil)) (loop for form = (read in nil in) until (eq form in) collect form))))
        (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
        ;; Org's own TODO and DONE, as the cases were written from Org
        (tuatara-user:*org-standard-todo-keywords* '(("TODO") . ("DONE")))
        (tuatara.defaults::*org-log-done* :time)
        (tuatara.defaults::*org-log-into-drawer* t)
        (tuatara.defaults::*org-log-repeat* :time))
    (dolist (case cases)
      (destructuring-bind (name line text expected) case
        (is string= expected
            (org-text-after (format nil "~{~a ~}C-c C-t" (make-list line :initial-element "j")) text) "~a" name)))
    ;; one u undoes it
    (is string= (format nil "* TODO W~%SCHEDULED: <2026-09-28 Mon +1w>~%")
        (org-text-after "C-c C-t u" (format nil "* TODO W~%SCHEDULED: <2026-09-28 Mon +1w>~%"))))
  ;; the standard: CLOSED: noted when a task is done, the note of a repeat right under the planning line
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
        (tuatara-user:*org-standard-todo-keywords* '(("TODO") . ("DONE"))))
    (is string=
        (format nil "* DONE Once~%CLOSED: [2026-10-01 Thu 18:00]~%Body~%")
        (org-text-after "C-c C-t" (format nil "* TODO Once~%Body~%")))
    (let ((tuatara.defaults::*org-log-done* nil))
      (is string= (format nil "* DONE Once~%Body~%") (org-text-after "C-c C-t" (format nil "* TODO Once~%Body~%"))))
    ;; a repeater of 0 repeats nothing (Org's org-auto-repeat-maybe): done, and never a loop
    (is string= (format nil "* DONE Z~%CLOSED: [2026-10-01 Thu 18:00] SCHEDULED: <2026-09-28 Mon ++0d>~%")
        (org-text-after "C-c C-t" (format nil "* TODO Z~%SCHEDULED: <2026-09-28 Mon ++0d>~%")))
    (is string= (format nil "* TODO W~%SCHEDULED: <2026-10-05 Mon +1w>~%:PROPERTIES:~%:LAST_REPEAT: [2026-10-01 Thu 18:00]~%:END:~%- State \"DONE\"       from \"TODO\"       [2026-10-01 Thu 18:00]~%Body~%")
        (org-text-after "C-c C-t" (format nil "* TODO W~%SCHEDULED: <2026-09-28 Mon +1w>~%Body~%")))))

(define-modal-test (org scheduling)
  ;; dates read as Org's org-read-date reads them, on Thursday 2026-10-01 at 18:00 (Emacs's answers)
  (let ((now (encode-universal-time 0 0 18 1 10 2026)))
    (flet ((read-date (input) (let ((ts (tuatara.defaults::org-read-date-text input now)))
                                (and ts (tuatara.defaults::org-ts-text ts)))))
      (loop for (input expected) in '(("" "<2026-10-01 Thu>") ("." "<2026-10-01 Thu>") ("fri" "<2026-10-02 Fri>")
                                      ("mon" "<2026-10-05 Mon>") ("+3d" "<2026-10-04 Sun>") ("+2w" "<2026-10-15 Thu>")
                                      ("-1d" "<2026-09-30 Wed>") ("5" "<2026-10-05 Mon>") ("10-15" "<2026-10-15 Thu>")
                                      ("2026-12-24" "<2026-12-24 Thu>") ("14:00" "<2026-10-01 Thu 14:00>")
                                      ("fri 9am" "<2026-10-02 Fri 09:00>") ("3pm" "<2026-10-01 Thu 15:00>")
                                      ("+1m" "<2026-11-01 Sun>")
                                      ("2026-10-05 10:00-11:30" "<2026-10-05 Mon 10:00-11:30>")
                                      ("thu" "<2026-10-08 Thu>")
                                      ("sep 30" "<2027-09-30 Thu>")
                                      ("2027" "<2027-10-01 Fri>"))
            do (is equal expected (read-date input) "~s" input))
      (false (read-date "someday"))
      (false (read-date "2026-02-30"))))
  ;; C-c C-s and C-c C-d as Org writes them, with your Emacs's logging of changed dates
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
        (tuatara.defaults::*org-log-into-drawer* t)
        (tuatara.defaults::*org-log-reschedule* :time)
        (tuatara.defaults::*org-log-redeadline* :time))
    (flet ((date-keys (date)
             (format nil "~{~a~^ ~}" (map 'list (lambda (c) (if (char= c #\Space) "SPC" (string c))) date))))
      (loop for (keys text expected)
              in `((,(format nil "C-c C-s ~a RET RET" (date-keys "2026-10-05"))
                     "* TODO Task~%Body~%"
                     "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%Body~%")
                   (,(format nil "C-c C-s ~a RET" (date-keys "2026-10-05 14:00"))
                     "* TODO Task~%"
                     "* TODO Task~%SCHEDULED: <2026-10-05 Mon 14:00>~%")
                   (,(format nil "C-c C-s ~a RET RET" (date-keys "2026-10-05"))
                     "* TODO Task~%DEADLINE: <2026-10-09 Fri>~%"
                     "* TODO Task~%SCHEDULED: <2026-10-05 Mon> DEADLINE: <2026-10-09 Fri>~%")
                   (,(format nil "C-c C-d ~a RET RET" (date-keys "2026-10-09"))
                     "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%"
                     "* TODO Task~%DEADLINE: <2026-10-09 Fri> SCHEDULED: <2026-10-05 Mon>~%")
                   (,(format nil "C-c C-s ~a RET RET" (date-keys "2026-10-05"))
                     "* DONE Task~%CLOSED: [2026-09-30 Wed 10:00]~%"
                     "* DONE Task~%SCHEDULED: <2026-10-05 Mon>~%")
                   (,(format nil "C-c C-s ~a RET RET" (date-keys "2026-10-07"))
                    "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%"
                    "* TODO Task~%SCHEDULED: <2026-10-07 Wed>~%:LOGBOOK:~%- Rescheduled from \"[2026-10-05 Mon]\" on [2026-10-01 Thu 18:00]~%:END:~%")
                   (,(format nil "C-c C-s s ~a RET RET" (date-keys "2026-10-07"))
                     "* TODO Task~%SCHEDULED: <2026-10-05 Mon +1w>~%"
                    "* TODO Task~%SCHEDULED: <2026-10-07 Wed +1w>~%:LOGBOOK:~%- Rescheduled from \"[2026-10-05 Mon +1w]\" on [2026-10-01 Thu 18:00]~%:END:~%")
                   (,(format nil "C-c C-d ~a RET RET" (date-keys "2026-10-12"))
                     "* TODO Task~%DEADLINE: <2026-10-09 Fri -3d>~%"
                    "* TODO Task~%DEADLINE: <2026-10-12 Mon -3d>~%:LOGBOOK:~%- New deadline from \"[2026-10-09 Fri -3d]\" on [2026-10-01 Thu 18:00]~%:END:~%")
                   ("C-u C-c C-s" "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%Body~%"
                    "* TODO Task~%:LOGBOOK:~%- Not scheduled, was \"[2026-10-05 Mon]\" on [2026-10-01 Thu 18:00]~%:END:~%Body~%")
                   ("C-u C-c C-d" "* TODO Task~%DEADLINE: <2026-10-09 Fri> SCHEDULED: <2026-10-05 Mon>~%"
                    "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%:LOGBOOK:~%- Removed deadline, was \"[2026-10-09 Fri]\" on [2026-10-01 Thu 18:00]~%:END:~%")
                   (,(format nil "C-c C-s ~a RET RET" (date-keys "2026-10-05"))
                     "* TODO Task~%:PROPERTIES:~%:ID: x~%:END:~%"
                     "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%:PROPERTIES:~%:ID: x~%:END:~%")
                   ;; C-c . and C-c ! put a timestamp in at point, or change the one point is on
                   (,(format nil "j C-c . ~a RET RET" (date-keys "2026-10-05"))
                    "* Task~%~%" "* Task~%<2026-10-05 Mon>~%")
                   (,(format nil "j C-c ! ~a RET" (date-keys "2026-10-05 14:00"))
                     "* Task~%~%"
                     "* Task~%[2026-10-05 Mon 14:00]~%")
                   (,(format nil "j C-c . ~a RET RET" (date-keys "2026-10-07"))
                     "* Task~%<2026-10-05 Mon +1w>~%"
                     "* Task~%<2026-10-07 Wed +1w>~%")
                   (,(format nil "g l C-c . ~a RET RET" (date-keys "2026-10-07"))
                     "* Meet <2026-10-05 Mon>~%"
                     "* Meet <2026-10-07 Wed>~%")
                   ;; on a planning line's date: that date changed, no second put in
                   (,(format nil "j g l C-c . ~a RET RET" (date-keys "2026-10-07"))
                     "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%"
                    "* TODO Task~%SCHEDULED: <2026-10-07 Wed>~%")
                   ;; its time there as typed, kept by RET
                   (,(format nil "j g l C-c . ~a RET RET" (date-keys "2026-10-07"))
                     "* Task~%<2026-10-05 Mon 09:00>~%"
                     "* Task~%<2026-10-07 Wed 09:00>~%")
                   ;; one date of a range alone
                   (,(format nil "j C-c . ~a RET RET" (date-keys "2026-10-01"))
                     "* Task~%<2026-10-05 Mon>--<2026-10-06 Tue>~%"
                    "* Task~%<2026-10-01 Thu>--<2026-10-06 Tue>~%"))
            do (is string= (format nil expected) (org-text-after keys (format nil text)) "~a on ~s" keys text))
      ;; what is typed read as it is typed; fri on Thursday is tomorrow
      (true (tuatara.frontend.fake:fake-frame-showing
             (run-keys "M-x o r g - m o d e RET C-c C-s f r i" :text (format nil "* Task~%") :width 80 :height 10)
             "<2026-10-02 Fri>"))
      ;; one u undoes it
      (is string=
          (format nil "* TODO Task~%")
          (org-text-after (format nil "C-c C-s ~a RET RET u" (date-keys "2026-10-05")) (format nil "* TODO Task~%"))))))

(defun org-agenda-test-rows (items)
  "ITEMS as the rows of test/org/agenda/agenda.expected: (DAY TYPE EXTRA TIME TODO TITLE TAGS CATEGORY)."
  (mapcar (lambda (item)
            (let ((entry (tuatara.defaults::org-item-entry item))
                  (type (tuatara.defaults::org-item-type item)))
              (list (and (tuatara.defaults::org-item-day item)
                         (tuatara.dates:format-day "%F" (tuatara.defaults::org-item-day item)))
                    type
                    (string-trim " " (tuatara.defaults::org-item-extra item))
                    (tuatara.defaults::org-item-time item)
                    (and (not (member type '("closed" "clock") :test #'string=))
                         (tuatara.defaults::agenda-entry-todo entry))
                    (tuatara.defaults::org-item-title item)
                    (tuatara.defaults::agenda-entry-tags entry)
                    (tuatara.defaults::agenda-entry-category entry))))
          items))

(defun org-agenda-expected-views ()
  "The views of test/org/agenda/views.expected, what Org 9.7.11 shows in its agenda buffer for the test
files on 2026-10-01, 80 columns wide: an alist of (NAME . LINES), the time now and the TODO list's
help left out."
  (with-open-file (in (asdf:system-relative-pathname :tuatara "test/org/agenda/views.expected") :external-format :utf-8)
    (let ((views '()) (name nil) (lines '()))
      (loop for line = (read-line in nil) while line
            do (cond ((string= line "=== end") (push (cons name (nreverse lines)) views) (setf name nil lines '()))
                     ((uiop:string-prefix-p "=== " line) (setf name (subseq line 4)))
                     (name (push line lines))))
      (nreverse views))))

(define-test (org agenda-views)
  ;; the agenda's buffer, line for line as Org's, at 80 columns: the days, the TODO list, a match, a view of one's own;
  ;; laid out as Org lays it out, no time column on a line with no time of day
  (let* ((directory (asdf:system-relative-pathname :tuatara "test/org/agenda/"))
         (tuatara.defaults::*org-agenda-untimed-text* nil)
         (tuatara.defaults::*org-agenda-event-kind-text* nil)
         (tuatara.defaults::*org-agenda-date-in-title* t)
         (tuatara.defaults::*org-agenda-files* (list (namestring (merge-pathnames "tasks.org" directory))
                                                     (namestring (merge-pathnames "notes.org" directory))))
         (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
         (tuatara.defaults::*org-agenda-time-grid* '((:daily :today :require-timed) (800 1000 1200 1400 1600 1800 2000)
                                                     "......" "----------------"))
         (tuatara.defaults::*org-agenda-current-time-string* nil)
         (monday (tuatara.dates:day-number 2026 9 28))
         (expected (org-agenda-expected-views)))
    (flet ((check (name view)
             (let* ((wanted (rest (assoc name expected :test #'string=)))
                    (lines (loop for (pieces) in (tuatara.defaults::org-agenda-view-lines view 80)
                                 for text = (string-right-trim " " (tuatara.defaults::org-agenda-pieces-text pieces))
                                 unless (or (uiop:string-prefix-p "Press " text) (cl-ppcre:scan "^ +\\(\\d+\\)" text))
                                   collect text)))
               (true wanted "~a is in views.expected" name)
               (is = (length wanted) (length lines) "~a: ~d lines, Org shows ~d" name (length lines) (length wanted))
               (loop for want in wanted for got in lines for i from 1
                     do (is string= want got "~a, line ~d" name i)))))
      (check "week-log" (list :kind :agenda :span :week :start monday :log t))
      (check "week" (list :kind :agenda :span :week :start monday :log nil))
      (check "day" (list :kind :agenda :span :day :start (+ monday 3)))
      (check "month" (list :kind :agenda :span :month :start (+ monday 3)))
      (check "todo" (list :kind :todo))
      (check "match work" (list :kind :match :match "work"))
      (check "untagged" (list :kind :match :match "-{.*}" :todo-only t :header "Untagged tasks")))))

(define-test (org agenda-line-parts-told-apart)
  ;; each part of an agenda line in a face of its own, the kind in the face of what it is; a line done faint throughout
  (with-test-directory (dir)
    (let ((file (merge-pathnames "parts.org" dir))
          (dated (merge-pathnames "dated.org" dir)))
      (alexandria:write-string-into-file
       (format nil "* Dentist <2026-10-27 Tue 15:00> today~%* TODO Pay bills [0/1]~%SCHEDULED: <2026-10-27 Tue>~%- [ ] Power bill <2026-10-27 Tue 10:00>~%")
       dated)
      (alexandria:write-string-into-file
       (format nil "* TODO [#A] Send the report :work:~%SCHEDULED: <2026-10-26 Mon>~%* Meeting :work:~%<2026-10-26 Mon 14:00-15:00>~%* DONE Booked :travel:~%CLOSED: [2026-10-26 Mon 11:02] SCHEDULED: <2026-10-26 Mon>~%~
                    * TODO Call back~%<2026-10-26 Mon 16:00>~%")
       file)
      (let ((tuatara.defaults::*org-agenda-files* (list (namestring file)))
            (tuatara.defaults::*org-now* (encode-universal-time 0 30 10 26 10 2026))
            (tuatara.defaults::*org-agenda-time-grid* nil))
        (flet ((faces (title)
                 (loop for (pieces) in (tuatara.defaults::org-agenda-view-lines
                                        (list :kind :agenda :span :day :start (tuatara.dates:day-number 2026 10 26)) 80)
                       when (search title (tuatara.defaults::org-agenda-pieces-text pieces))
                         return (loop for (text . face) in pieces
                                      unless (zerop (length (string-trim " " text)))
                                        collect (list (string-trim " " text) face)))))
          (is equal
              '(("parts:" :org-agenda-category)
                ("all day" :org-agenda-untimed)
                ("Scheduled:" :org-scheduled-today)
                ("TODO" :org-todo)
                ("[#A]" :org-priority) ("Send the report" nil) (":work:" :org-agenda-tags))
              (faces "Send the report"))
          ;; a line with no time of day: all day in the time column, or the column empty, lined up with
          ;; the timed lines either way; or no column, as Org's
          (flet ((column (setting title)
                   (let ((tuatara.defaults::*org-agenda-untimed-text* setting))
                     (loop for (pieces) in (tuatara.defaults::org-agenda-view-lines
                                            (list :kind :agenda :span :day :start (tuatara.dates:day-number 2026 10 26)) 80)
                           for text = (tuatara.defaults::org-agenda-pieces-text pieces)
                           when (search title text)
                             return (search (if (string= title "Meeting") "Meeting" "Scheduled:") text)))))
            (is = 26 (column "all day" "Send the report"))
            (is = 26 (column "" "Send the report"))
            ;; an event: Event: where the kind would be, its heading in the column of
            ;; the others' headings (TODO at 38); or that column empty; or none, as Org's
            (is = 38 (column "all day" "Meeting"))
            (let ((tuatara.defaults::*org-agenda-event-kind-text* ""))
              (is = 38 (column "all day" "Meeting")))
            (let ((tuatara.defaults::*org-agenda-event-kind-text* nil))
              (is = 26 (column "all day" "Meeting")))
            (is = 14 (column nil "Send the report"))
            (false (search "all day" (let ((tuatara.defaults::*org-agenda-untimed-text* ""))
                                       (format nil "~{~a~}"
                                               (mapcar (lambda (line)
                                                         (tuatara.defaults::org-agenda-pieces-text (first line)))
                                                       (tuatara.defaults::org-agenda-view-lines
                                                        (list :kind :agenda
                                                              :span :day
                                                              :start (tuatara.dates:day-number 2026 10 26)) 80)))))))
          (is equal '(("parts:" :org-agenda-category) ("14:00-15:00" :org-agenda-time) ("Event:" :org-agenda-event-kind)
                      ("Meeting" nil) (":work:" :org-agenda-tags))
              (faces "Meeting"))
          ;; dates written in a heading or a checkbox's line taken out of its title on a day's line;
          ;; kept with *org-agenda-date-in-title*, and in the TODO list
          (is equal '("Power bill" "Dentist today" "Pay bills [0/1]")
              (mapcar #'tuatara.defaults::org-item-title
                      (let ((tuatara.defaults::*org-agenda-files* nil))
                        (remove-if-not (lambda (item)
                                         (member (tuatara.defaults::org-item-type item)
                                                 '("timestamp" "scheduled")
                                                 :test #'string=))
                                       (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 27)
                                                                         :files (list (namestring dated))
                                                                         :log nil)))))
          (is equal "Dentist <2026-10-27 Tue 15:00> today"
              (let ((tuatara.defaults::*org-agenda-date-in-title* t))
                (find "Dentist" (mapcar #'tuatara.defaults::org-item-title
                                        (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 27)
                                                                          :files (list (namestring dated))
                                                                          :log nil))
                      :test (lambda (word title) (search word title)))))
          (true (find "Dentist <2026-10-27 Tue 15:00> today"
                      (tuatara.defaults::org-agenda-match "-{.*}" :files (list (namestring dated)))
                      :key #'tuatara.defaults::org-item-title :test #'string=))
          ;; a date in a task's text: Task:, not Event:
          (is equal '(("parts:" :org-agenda-category) ("16:00......" :org-agenda-time) ("Task:" :org-agenda-event-kind)
                      ("TODO" :org-todo) ("Call back" nil))
              (faces "Call back"))
          (true (every (lambda (part) (member (second part) '(:org-agenda-done :org-done))) (faces "Booked"))
                "~s" (faces "Booked")))))))

(define-test (org time-range-ending-before-it-starts-runs-past-midnight)
  (let ((ts (tuatara.defaults::org-read-ts "<2026-12-01 Tue 22:00-06:00>"))
        (rule (tuatara.defaults::org-read-rule "<%%(diary-float t 1 1) 22:00-06:00>")))
    (true (tuatara:org-ts-get ts :ends-next-day))
    (true (tuatara:org-rule-get rule :ends-next-day))
    (false (tuatara:org-ts-get (tuatara.defaults::org-read-ts "<2026-12-01 Tue 09:00-10:00>") :ends-next-day))
    (false (tuatara:org-ts-get (tuatara.defaults::org-read-ts "<2026-12-01 Tue 22:00-24:00>") :ends-next-day))
    (false (tuatara:org-ts-get (tuatara.defaults::org-read-ts "<2026-12-01 Tue 22:00>") :ends-next-day)))
  (uiop:with-temporary-file (:pathname path :type "org")
    (alexandria:write-string-into-file (format nil "* Night shift~%<2026-10-26 Mon 22:00-06:00>~%") path
                                       :if-exists :supersede)
    (let* ((tuatara.defaults::*org-agenda-files* nil)
           (day (tuatara.dates:day-number 2026 10 26))
           (item (find "timestamp" (tuatara.defaults::org-agenda-day day :files (list (namestring path)) :log nil)
                       :key #'tuatara.defaults::org-item-type :test #'string=)))
      (flet ((face-at (hour day-of-month)
               (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 hour day-of-month 10 2026)))
                 (tuatara.defaults::org-agenda-item-face item (tuatara.dates:day-number 2026 10 day-of-month)))))
        (is eq :org-agenda-calendar-event (face-at 23 26) "still on at 23:00 of its day")
        (is eq :org-agenda-calendar-event (face-at 5 27) "still on at 05:00 the next day")
        (is eq :org-agenda-done (face-at 7 27) "over at 07:00 the next day")
        (is eq :org-agenda-done (face-at 0 28) "over two days on")))))

(define-test (org timestamps-read-and-found-alike)
  ;; every way of finding a timestamp finds what ORG-READ-TS reads, whole, and nothing it does not
  (let ((stamps '("<2026-10-05 Mon>" "[2026-10-05 Mon]" "<2026-10-05>" "<2026-10-05 Mon 09:00>"
                  "<2026-10-05 Mon 9:05-10:30>" "<2026-10-05 Mon +1w>" "<2026-10-05 Mon .+1d/3d>"
                  "<2026-10-05 Mon ++2m -3d>" "<2026-10-05 Mon 09:00 +1w --2d>" "<2026-10-05 Mon -3d +1w>"
                  "<2026-10-05 lun.>" "<2026-10-05 Mon >"))
        (others '("<2026-1-05>" "<2026-10-05 Mon 25>" "<2026-10-05 Mon +1>" "<2026-10-05 Mon 9:00 junk>")))
    (dolist (stamp stamps)
      (let ((line (format nil "Meet ~a then" stamp)))
        (true (tuatara.defaults::org-read-ts stamp) "~a read" stamp)
        (is equal
            (list stamp)
            (cl-ppcre:all-matches-as-strings tuatara.defaults::*org-timestamp-re* line) "~a found" stamp)
        (is equal (list stamp) (cl-ppcre:all-matches-as-strings tuatara.defaults::*org-one-timestamp-scanner* line))
        (is equal
            (list stamp)
            (cl-ppcre:all-matches-as-strings tuatara.defaults::*org-timestamp-or-range-scanner* line))
        (is equal (and (char= (char stamp 0) #\<) (list stamp))
            (cl-ppcre:all-matches-as-strings tuatara.defaults::*org-active-timestamp-scanner* line))))
    (dolist (other others)
      (false (tuatara.defaults::org-read-ts other) "~a not read" other)
      (false (cl-ppcre:scan tuatara.defaults::*org-one-timestamp-scanner* other) "~a not found" other)))
  ;; timestamps by rule likewise: found whole by each pattern that finds them, and read
  (dolist (stamp '("<%%(diary-float t 1 1)>" "<%%(diary-float t 1 1) 10:00>" "<%%(diary-cyclic 2 2026 10 1) 9:05-10:30>"
                   "<%%(diary-cyclic 2 2026 10 1) 22:00-24:00>" "<%%(memq (calendar-day-of-week date) '(1 2 3 4 5))>"
                   "<%%(and (diary-block 2026 11 1 2026 11 10) (memq (calendar-day-of-week date) '(1)))>"
                   "<%%(or (diary-cyclic 14 2026 11 2) (diary-cyclic 14 2026 11 4)) 18:00>"))
    (let ((line (format nil "Meet ~a then" stamp)))
      (true (tuatara.defaults::org-read-rule stamp) "~a read" stamp)
      (is equal
          (list stamp)
          (cl-ppcre:all-matches-as-strings tuatara.defaults::*org-timestamp-re* line) "~a found" stamp)
      (is equal (list stamp) (cl-ppcre:all-matches-as-strings tuatara.defaults::*org-rule-timestamp-scanner* line))
      (is equal (list stamp) (cl-ppcre:register-groups-bind (k text) (tuatara.defaults::*org-planning-item-scanner* (format nil "SCHEDULED: ~a" stamp))
                               (declare (ignore k)) (list text)))))
  (dolist (other '("<%%(diary-float t 1 1) 25:00>" "<%%(diary-float t 1 1) 10:00-25:00>" "<%%(diary-float t 1 1) 9:60>"))
    (false (tuatara.defaults::org-read-rule other) "~a not read" other)
    (false (cl-ppcre:scan tuatara.defaults::*org-timestamp-re* other) "~a not found" other)
    (false (cl-ppcre:scan tuatara.defaults::*org-rule-timestamp-scanner* other) "~a not found" other))
  ;; what is read of one
  (let ((ts (tuatara.defaults::org-read-ts "<2026-10-05 Mon 09:00-10:30 .+1d -3d>")))
    (is equal '(2026 10 5 9 0 10 30 :restart 1 #\d :all 3 #\d)
        (list (tuatara.defaults::org-ts-year ts) (tuatara.defaults::org-ts-month ts) (tuatara.defaults::org-ts-day ts)
              (tuatara.defaults::org-ts-hour ts) (tuatara.defaults::org-ts-minute ts)
              (tuatara.defaults::org-ts-end-hour ts) (tuatara.defaults::org-ts-end-minute ts)
              (tuatara.defaults::org-ts-repeater ts)
              (tuatara.defaults::org-ts-repeat-value ts)
              (tuatara.defaults::org-ts-repeat-unit ts)
              (tuatara.defaults::org-ts-warning ts)
              (tuatara.defaults::org-ts-warning-value ts)
              (tuatara.defaults::org-ts-warning-unit ts))))
  ;; a range is found whole, and each of its dates alone
  (let ((range "<2026-10-05 Mon>--<2026-10-07 Wed>"))
    (is equal (list range) (cl-ppcre:all-matches-as-strings tuatara.defaults::*org-timestamp-re* range))
    (is equal
        '("<2026-10-05 Mon>" "<2026-10-07 Wed>")
        (cl-ppcre:all-matches-as-strings tuatara.defaults::*org-one-timestamp-scanner* range)))
  ;; a repeater of 0 repeats nothing; an inactive timestamp never repeats
  (true (tuatara.defaults::org-repeating-timestamp-in-p "SCHEDULED: <2026-10-05 Mon +1w>" 0 31))
  (false (tuatara.defaults::org-repeating-timestamp-in-p "SCHEDULED: <2026-10-05 Mon +0d>" 0 31))
  (false (tuatara.defaults::org-repeating-timestamp-in-p "[2026-10-05 Mon +1w]" 0 20))
  ;; a clock line: running, stopped without how long yet, and stopped with it, and where its stop time ends
  (is equal '("[2026-10-01 Thu 17:30]" nil nil nil)
      (multiple-value-list (tuatara.defaults::org-read-clock-line "CLOCK: [2026-10-01 Thu 17:30]")))
  (is equal '("[2026-10-01 Thu 17:30]" "[2026-10-03 Sat 09:05]" nil 53)
      (multiple-value-list (tuatara.defaults::org-read-clock-line "CLOCK: [2026-10-01 Thu 17:30]--[2026-10-03 Sat 09:05]")))
  (is equal '("[2026-10-01 Thu 17:30]" "[2026-10-03 Sat 09:05]" "39:35" 53)
      (multiple-value-list (tuatara.defaults::org-read-clock-line "CLOCK: [2026-10-01 Thu 17:30]--[2026-10-03 Sat 09:05] =>  39:35")))
  ;; the agenda's notes: when an entry became DONE, and a CLOSED: line
  (is string= "[2026-10-05 Mon 09:00]"
      (aref (nth-value 1 (cl-ppcre:scan-to-strings tuatara.defaults::*org-done-note-scanner*
                                                   "- State \"DONE\"       from \"TODO\"       [2026-10-05 Mon 09:00]"))
            1))
  (is string= "[2026-10-05 Mon 09:00]"
      (aref (nth-value 1
                       (cl-ppcre:scan-to-strings tuatara.defaults::*org-closed-or-clock-scanner*
                                                 "CLOSED: [2026-10-05 Mon 09:00]")) 1)))

(define-test (org dates-before-1900)
  ;; timestamps before 1900 read, moved and written: 1900 has no 29 February
  (is string= "<1850-03-04 Mon>" (tuatara.defaults::org-ts-text (tuatara.defaults::org-read-ts "<1850-03-04>")))
  (is =
      (tuatara.dates:day-number 1850 3 4)
      (tuatara.defaults::org-ts-day-number (tuatara.defaults::org-read-ts "<1850-03-04 Mon>")))
  (is string= "<1900-03-01 Thu>" (tuatara.defaults::org-ts-text (tuatara.defaults::org-ts-shift (tuatara.defaults::org-read-ts "<1896-02-29 Sat>") 4 #\y)))
  (is string= "<1900-03-01 Thu>" (tuatara.defaults::org-ts-text (tuatara.defaults::org-ts-shift (tuatara.defaults::org-read-ts "<1900-02-28 Wed>") 1 #\d)))
  (is string= "<1899-12-31 Sun 23:30>" (tuatara.defaults::org-ts-text (tuatara.defaults::org-ts-shift (tuatara.defaults::org-read-ts "<1900-01-01 Mon 00:30>") -1 #\h)))
  ;; the times of timestamps count on below 1900, and are written back as they were
  (flet ((at (y m d &optional (h 0) (mi 0))
           (tuatara.dates:day-universal-time (tuatara.dates:day-number y m d) h mi)))
    (is = (at 1850 3 4 9 30) (tuatara.defaults::org-ts-time (tuatara.defaults::org-read-ts "<1850-03-04 Mon 09:30>")))
    (is = (at 1850 3 4 9 30) (tuatara.defaults::org-ts-universal-time "[1850-03-04 Mon 09:30]"))
    (false (tuatara.defaults::org-ts-universal-time "[2026-02-31 Tue 09:30]"))
    (false (tuatara.defaults::org-ts-universal-time "[2026-02-03 Tue]"))
    (is string= "[1850-03-04 Mon 09:30]" (tuatara.defaults::org-timestamp-text (at 1850 3 4 9 30)))
    (is string= "<1850-03-04 Mon 09:30>" (tuatara.defaults::org-timestamp-text (at 1850 3 4 9 30) :active t))
    (is = (tuatara.dates:day-number 1850 3 4) (tuatara.defaults::org-today (at 1850 3 4 23 59))))
  ;; Org's date prompt on a day before 1900
  (let ((now (tuatara.dates:day-universal-time (tuatara.dates:day-number 1899 12 30) 18)))
    (flet ((read-date (input) (tuatara.defaults::org-ts-text (tuatara.defaults::org-read-date-text input now))))
      (is string= "<1899-12-30 Sat>" (read-date ""))
      (is string= "<1900-01-01 Mon>" (read-date "mon"))
      (is string= "<1900-01-02 Tue>" (read-date "+3d"))
      (is string= "<1900-02-28 Wed>" (read-date "feb 28"))))
  ;; an agenda of a week in 1850, its entry on its day, and that entry overdue in this week's
  (with-test-directory (dir)
    (let ((file (merge-pathnames "voyage.org" dir)))
      (alexandria:write-string-into-file (format nil "* TODO Old voyage~%SCHEDULED: <1850-03-05 Tue>~%") file)
      (let ((tuatara.defaults::*org-agenda-files* (list (namestring file)))
            (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
            (tuatara.defaults::*org-agenda-time-grid* nil))
        (flet ((lines (view)
                 (loop for (pieces) in (tuatara.defaults::org-agenda-view-lines view 80)
                       collect (string-right-trim " " (tuatara.defaults::org-agenda-pieces-text pieces)))))
          ;; line for line as Emacs's Org shows it (org-read-date-force-compatible-dates nil)
          (is equal '("Week-agenda (W10):" "Monday      4 March 1850 W10" "Tuesday     5 March 1850"
                      "  voyage:     all day     Scheduled:  TODO Old voyage" "Wednesday   6 March 1850" "Thursday    7 March 1850"
                      "Friday      8 March 1850" "Saturday    9 March 1850" "Sunday     10 March 1850")
              (lines (list :kind :agenda :span :week :start (tuatara.dates:day-number 1850 3 4))))
          (true (find-if (lambda (line) (search "Old voyage" line))
                         (lines (list :kind :agenda :span :day :start (tuatara.defaults::org-today)))))))))
  ;; a clock table of clocks before 1900 is in test/org/dblock/before-1900.org, made as Org makes it
  (true (probe-file (asdf:system-relative-pathname :tuatara "test/org/dblock/before-1900.expected"))))

(define-modal-test (org agenda-buffer)
  ;; SPC a a and a key, the views, their keys, the entries opened from them, and the agenda kept current
  (with-test-directory (dir)
    (let* ((source (asdf:system-relative-pathname :tuatara "test/org/agenda/"))
           (tasks (merge-pathnames "tasks.org" dir))
           (notes (merge-pathnames "notes.org" dir)))
      (uiop:copy-file (merge-pathnames "tasks.org" source) tasks)
      (uiop:copy-file (merge-pathnames "notes.org" source) notes)
      (let ((tuatara.defaults::*org-agenda-files* (list (namestring tasks) (namestring notes)))
            (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
            (tuatara.defaults::*org-agenda-log-mode* nil))
        (labels ((agenda (keys)
                   (multiple-value-bind (f editor) (run-keys keys :width 100 :height 60)
                     (values f editor (tuatara.display:window-buffer (tuatara.command:editor-window editor)))))
                 (point-line (b)
                   (let ((p (tuatara.buffer:buffer-point b)))
                     (tuatara.buffer:buffer-string b
                                                   :start (tuatara.buffer:buffer-line-start b p)
                                                   :end (tuatara.buffer:buffer-line-end b p))))
                 (showing (keys &rest texts)
                   (multiple-value-bind (f editor b) (agenda keys)
                     (declare (ignore editor))
                     (dolist (text texts)
                       (true (or (tuatara.frontend.fake:fake-frame-showing f text)
                                 (search text (tuatara.buffer:buffer-string b)))
                             "~a shows ~s" keys text)))))
          ;; the week, from Monday, point on today's date, today's grid and the entries coloured as Org colours them
          (multiple-value-bind (f editor b) (agenda "SPC a a a")
            (declare (ignore editor))
            (is string= "*Org Agenda*" (tuatara.buffer:buffer-name b))
            (true (tuatara.frontend.fake:fake-frame-showing f "Week-agenda (W40):"))
            (true (tuatara.frontend.fake:fake-frame-showing f "Monday     28 September 2026 W40"))
            (true (tuatara.frontend.fake:fake-frame-showing f "18:00 ┄┄┄┄┄ ← now"))
            (is string= "Thursday    1 October 2026" (point-line b))
            (dolist (face '(:org-agenda-structure :org-agenda-date-today :org-agenda-date-weekend :org-scheduled-today
                            :org-scheduled-previously :org-imminent-deadline :org-upcoming-deadline :org-agenda-done
                            :org-time-grid :org-agenda-current-time :org-todo))
              (true (find face (tuatara.defaults::made-spans-list b) :key #'third) "~a used" face)))
          ;; the next week and back, the day, the log
          (showing "SPC a a a l" "Week-agenda (W41):" "Monday      5 October 2026 W41")
          (showing "SPC a a a l h h" "Week-agenda (W39):")
          (showing "SPC a a a C-c D" "Day-agenda (W40):" "Thursday    1 October 2026")
          ;; a day's agenda of another day has its time grid too
          (showing "SPC a a a C-c D l" "Friday      2 October 2026" "8:00 ┄┄┄┄┄ ┄┄┄")
          (showing "SPC a a a L" "Closed:     DONE Deadline done" "Log mode is on")
          (multiple-value-bind (f editor b) (agenda "SPC a a a l g h")
            (declare (ignore editor))
            (true (tuatara.frontend.fake:fake-frame-showing f "Week-agenda (W40):"))
            (is string= "Thursday    1 October 2026" (point-line b)))
          ;; a list of lines: j and k move, the keys that move by words or select are not bound
          (multiple-value-bind (f editor b) (agenda "SPC a a a j")
            (declare (ignore f editor))
            (true (search "8:00 ┄┄┄┄┄ ┄┄┄" (point-line b))))
          (dolist (key '("b" "v" "M" "%"))
            (showing (format nil "SPC a a a ~a" key) (format nil "~a is undefined" key)))
          ;; whole lines selected, grown and copied
          (multiple-value-bind (f editor b) (agenda "SPC a a a V J J y")
            (declare (ignore f b))
            (is string= (format nil "Thursday    1 October 2026~%               8:00 ┄┄┄┄┄ ┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄~%              10:00 ┄┄┄┄┄ ┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄~%")
                (first (tuatara.command:editor-kill-ring editor))))
          ;; g g the top, G the end
          (multiple-value-bind (f editor b) (agenda "SPC a a a g g")
            (declare (ignore f editor))
            (is = 0 (tuatara.buffer:buffer-point b)))
          (multiple-value-bind (f editor b) (agenda "SPC a a a g e")
            (declare (ignore f editor))
            (is = (tuatara.buffer:buffer-line-number b (tuatara.buffer:buffer-size b))
                (tuatara.buffer:buffer-line-number b (tuatara.buffer:buffer-point b))))
          ;; g l back to the view before, as cd -, on the line it was on; again, forth
          (flet ((header-and-line (keys)
                   (multiple-value-bind (f editor b) (agenda keys)
                     (declare (ignore f editor))
                     (list (subseq (tuatara.buffer:buffer-string b) 0
                                   (position #\Newline (tuatara.buffer:buffer-string b)))
                           (point-line b)))))
            (is equal '("Week-agenda (W40):" "Thursday    1 October 2026") (header-and-line "SPC a a a l g l"))
            (is string= "Week-agenda (W41):" (first (header-and-line "SPC a a a l g l g l")))
            (let ((back (header-and-line "SPC a a a j j C-c D g l")))
              (is string= "Week-agenda (W40):" (first back))
              (true (search "10:00 ┄┄┄┄┄ ┄┄┄" (second back))))
            (is string=
                "Global list of TODO items of type: ALL"
                (first (header-and-line "SPC a a a SPC a a t g l g l")))
            (let ((old (tuatara.buffer:find-buffer "*Org Agenda*")))
              (when old (tuatara.buffer:kill-buffer old)))
            (showing "SPC a a a g l" "No view before this one"))
          ;; a week, a month and a year, and the agenda drawn again, from anywhere
          (showing "SPC a w" "Week-agenda (W40):")
          (showing "SPC a m" "Month-agenda (W40-W44):" "Saturday   31 October 2026")
          (showing "SPC a y" "Year-agenda (W01-W53):")
          ;; and in the agenda, on their own: C-c W C-c M C-c Y the spans, C-c D the day, a the views to choose from
          (showing "SPC a a a C-c M" "Month-agenda (W40-W44):")
          (showing "SPC a a a C-c D C-c W" "Week-agenda (W40):")
          (showing "SPC a a a C-c Y" "Year-agenda (W01-W53):")
          (showing "SPC a a a a t" "Global list of TODO items of type: ALL")
          (showing "SPC a s" "SPC a s is undefined")
          ;; the TODO list, a match, the untagged tasks; C-u 2 r the tasks with the second keyword
          (multiple-value-bind (f editor b) (agenda "SPC a a t")
            (declare (ignore editor))
            (true (tuatara.frontend.fake:fake-frame-showing f "Global list of TODO items of type: ALL"))
            (true (search "TODO Plain scheduled" (point-line b))))
          (showing "SPC a a t C-u 2 r" "Global list of TODO items of type: NEXT" "NEXT Deadline this week")
          (showing "SPC a a u" "Untagged tasks" "errands:    TODO Second untagged")
          (showing "SPC a a m w o r k RET" "Headlines with TAGS match: work" "notes:      DONE Done work")
          (showing "SPC a a z" "Answer a, t, m, c")
          ;; the question goes once answered; C-g leaves it
          (multiple-value-bind (f editor b) (agenda "SPC a a a")
            (declare (ignore b))
            (false (search "Agenda: (" (tuatara.frontend.fake:fake-screen-line f 59)))
            (true (tuatara.command:editor-windows editor)))
          (multiple-value-bind (f editor b) (agenda "SPC a a C-g")
            (declare (ignore f editor))
            (is string= "*scratch*" (tuatara.buffer:buffer-name b)))
          ;; RET opens the entry on the line, TAB in the other window; q leaves
          (multiple-value-bind (f editor b) (agenda "SPC a a t RET")
            (declare (ignore f editor))
            (is string= "tasks.org" (tuatara.buffer:buffer-name b))
            (true (uiop:string-prefix-p "* TODO Plain scheduled" (point-line b))))
          (multiple-value-bind (f editor b) (agenda "SPC a a t TAB")
            (declare (ignore f))
            (is string= "tasks.org" (tuatara.buffer:buffer-name b))
            (is = 2 (length (tuatara.command:editor-windows editor))))
          (showing "SPC a a a RET" "No entry on this line")
          (multiple-value-bind (f editor b) (agenda "SPC a a a q")
            (declare (ignore f editor))
            (is string= "*scratch*" (tuatara.buffer:buffer-name b)))
          ;; a task added in its file's buffer appears in the agenda shown
          (multiple-value-bind (f editor b) (agenda "SPC a a t RET o * SPC T O D O SPC B r a n d SPC n e w C-g SPC b")
            (declare (ignore f editor))
            (is string= "*Org Agenda*" (tuatara.buffer:buffer-name b))
            (true (search "TODO Brand new" (tuatara.buffer:buffer-string b))))
          (dolist (name '("tasks.org" "notes.org" "*Org Agenda*"))
            (let ((buffer (tuatara.buffer:find-buffer name)))
              (when buffer
                (tuatara.buffer:buffer-mark-saved buffer)
                (tuatara.buffer:kill-buffer buffer)))))))))

(define-modal-test (org agenda-edits)
  ;; the entry on the agenda's line changed from the agenda, in its file's buffer: keyword, dates, tags, note, clock
  (with-test-directory (dir)
    (let* ((tuatara-user:*org-tags-column* -77)
           (source (asdf:system-relative-pathname :tuatara "test/org/agenda/"))
           (tasks (merge-pathnames "tasks.org" dir))
           (notes (merge-pathnames "notes.org" dir)))
      (uiop:copy-file (merge-pathnames "notes.org" source) notes)
      (let ((tuatara.defaults::*org-agenda-files* (list (namestring tasks) (namestring notes)))
            (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
            (tuatara.defaults::*org-agenda-log-mode* nil)
            (tuatara.defaults::*org-log-into-drawer* nil))
        (labels ((fresh ()
                   (dolist (name '("tasks.org" "notes.org" "*Org Agenda*"))
                     (let ((buffer (tuatara.buffer:find-buffer name)))
                       (when buffer (tuatara.buffer:buffer-mark-saved buffer) (tuatara.buffer:kill-buffer buffer))))
                   (setf tuatara.defaults::*org-clock* nil)
                   (uiop:copy-file (merge-pathnames "tasks.org" source) tasks))
                 (after (keys)
                   (fresh)
                   (multiple-value-bind (f editor) (run-keys keys :width 100 :height 60)
                     (values (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "tasks.org")) f editor))))
          ;; t: the next keyword; the agenda shows it at once, the file's buffer holds it, not yet saved
          (multiple-value-bind (text f) (after "SPC a a t C-c C-t")
            (true (search (format nil "* NEXT Plain scheduled~%") text))
            (true (tuatara.frontend.fake:fake-frame-showing f "NEXT Plain scheduled"))
            (true (tuatara.buffer:buffer-modified-p (tuatara.buffer:find-buffer "tasks.org")))
            (false (search "NEXT Plain scheduled" (alexandria:read-file-into-string tasks))))
          ;; saved at once when the file is one of *org-agenda-autosave-files* (t: every agenda file); others not
          (dolist (setting (list t (list (namestring tasks)) (list (concatenate 'string (namestring dir) "*.org"))))
            (let ((tuatara-user:*org-agenda-autosave-files* setting))
              (after "SPC a a t C-c C-t")
              (false (tuatara.buffer:buffer-modified-p (tuatara.buffer:find-buffer "tasks.org")))
              (true (search "NEXT Plain scheduled" (alexandria:read-file-into-string tasks)))))
          (let ((tuatara-user:*org-agenda-autosave-files* (list (namestring notes))))
            (after "SPC a a t C-c C-t")
            (true (tuatara.buffer:buffer-modified-p (tuatara.buffer:find-buffer "tasks.org")))
            (false (search "NEXT Plain scheduled" (alexandria:read-file-into-string tasks))))
          ;; clocking out from the agenda saves the clock's file too
          (let ((tuatara-user:*org-agenda-autosave-files* t))
            (after "SPC a a t C-c I C-c O")
            (true (search "=>  0:00" (alexandria:read-file-into-string tasks))))
          ;; with large agenda files (here: any), the agenda is drawn in the background, at first and again
          ;; after a change from it
          (let ((tuatara.defaults::*org-agenda-at-once* 0))
            (fresh)
            (let ((f (tuatara.frontend.fake:make-fake-frontend :width 100 :height 60))
                  (start (get-internal-real-time))
                  (shown nil))
              (labels ((wait-for (text then)
                         (if (and (not (tuatara.frontend.fake:fake-frame-showing f text))
                                  (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second)))
                             (progn
                               (sleep 0.02)
                               (tuatara.frontend.fake:fake-queue-event f (lambda () (wait-for text then))))
                             (funcall then)))
                       (wait-for-next ()
                         (wait-for "NEXT Plain scheduled"
                                   (lambda () (setf shown (tuatara.frontend.fake:fake-frame-showing f "NEXT Plain scheduled"))))))
                (tuatara.frontend.fake:fake-queue-keys f "SPC a a t")
                (tuatara.frontend.fake:fake-queue-event
                 f (lambda ()
                     (wait-for "TODO Plain scheduled"
                               (lambda ()
                                 (tuatara.frontend.fake:fake-queue-keys f "C-c C-t")
                                 (tuatara.frontend.fake:fake-queue-event f #'wait-for-next))))))
              (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                            :buffer (or (tuatara.buffer:find-buffer "*scratch*")
                                                        (tuatara.buffer:make-buffer "*scratch*" :text "")))
              (true shown)
              (true (search "* NEXT Plain scheduled"
                            (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "tasks.org"))))))
          ;; scheduled, a deadline (C-c C-d), tags (C-c C-q), a note (C-c C-z)
          (true (search (format nil "* TODO Plain scheduled~%SCHEDULED: <2026-10-09 Fri>")
                        (after "SPC a a t C-c C-s 2 0 2 6 - 1 0 - 0 9 RET RET")))
          (true (search (format nil "* TODO Plain scheduled~%DEADLINE: <2026-10-20 Tue> SCHEDULED: <2026-09-30 Wed>")
                        (after "SPC a a t C-c C-d 2 0 2 6 - 1 0 - 2 0 RET RET")))
          (true (search (format nil "* TODO Plain scheduled~55@a~%" ":urgent:")
                        (after "SPC a a t C-c C-q u r g e n t RET")))
          (true (search (format nil "SCHEDULED: <2026-09-30 Wed>~%- Note taken on [2026-10-01 Thu 18:00] \\\\~%  Called back~%")
                        (after "SPC a a t C-c C-z C a l l e d SPC b a c k RET")))
          ;; C-c I clocks in on the entry, C-c O clocks out
          (true (search (format nil "SCHEDULED: <2026-09-30 Wed>~%:LOGBOOK:~%CLOCK: [2026-10-01 Thu 18:00]--[2026-10-01 Thu 18:00] =>  0:00~%:END:")
                        (after "SPC a a t C-c I C-c O")))
          ;; s saves the agenda files changed, an Org buffer not on the agenda left unsaved
          (let* ((other-path (merge-pathnames "other.org" dir))
                 (other (progn
                          (alexandria:write-string-into-file (format nil "* Other~%") other-path :if-exists :supersede)
                          (tuatara.buffer:make-buffer "other.org" :text (format nil "* Other~%")
                                                                   :file (namestring other-path)))))
            (unwind-protect
                 (progn
                   (tuatara.defaults::set-major-mode other 'tuatara.defaults::org-mode)
                   (tuatara.buffer:buffer-insert other 0 "x")
                   (multiple-value-bind (text f) (after "SPC a a t C-c C-t s")
                     (declare (ignore text))
                     (true (tuatara.frontend.fake:fake-frame-showing f "Saved 1 agenda file"))
                     (true (search "* NEXT Plain scheduled" (alexandria:read-file-into-string tasks)))
                     (true (tuatara.buffer:buffer-modified-p other))
                     (is string= (format nil "* Other~%") (alexandria:read-file-into-string other-path)))
                   ;; M-x org-save-all-org-buffers saves it too
                   (true (tuatara.frontend.fake:fake-frame-showing
                          (run-keys "M-x o r g - s a v e - a l l - o r g - b u f f e r s RET" :width 100 :height 10)
                          "Saved 1 Org buffer"))
                   (is string= (format nil "x* Other~%") (alexandria:read-file-into-string other-path)))
              (tuatara.buffer:buffer-mark-saved other)
              (tuatara.buffer:kill-buffer other)))
          ;; a file that may not be written is not changed
          (fresh)
          (sb-posix:chmod (namestring tasks) #o444)
          (multiple-value-bind (f editor) (run-keys "SPC a a t C-c C-t" :width 100 :height 60)
            (declare (ignore editor))
            (true (tuatara.frontend.fake:fake-frame-showing f "read-only"))
            (false (search "NEXT Plain" (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "tasks.org")))))
          (sb-posix:chmod (namestring tasks) #o644)
          ;; not on an entry, and elsewhere
          (fresh)
          (true (tuatara.frontend.fake:fake-frame-showing (run-keys "SPC a a a C-c C-t" :width 100 :height 60) "No entry on this line"))
          (true (tuatara.frontend.fake:fake-frame-showing (run-keys "M-x o r g - a g e n d a - d e a d l i n e RET"
                                                                    :width 100
                                                                    :height 10)
                                                          "org-deadline works on an entry of the agenda or an Org file"))
          (fresh))))))

(define-modal-test (org agenda-repeat-menu-writes-the-entry)
  ;; C-c C-s C-r from the agenda: the repeat menu writes the entry on the agenda's line, in its file, which
  ;; is saved when it is one of *org-agenda-autosave-files*, and the agenda shows it
  (with-test-directory (dir)
    (let* ((source (asdf:system-relative-pathname :tuatara "test/org/agenda/"))
           (tasks (merge-pathnames "tasks.org" dir)))
      (uiop:copy-file (merge-pathnames "tasks.org" source) tasks)
      (let ((tuatara.defaults::*org-agenda-files* (list (namestring tasks)))
            (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
            (tuatara.defaults::*org-agenda-log-mode* nil)
            (tuatara-user:*org-agenda-autosave-files* t))
        (unwind-protect
             (multiple-value-bind (f editor)
                 (run-keys (format nil "SPC a a t C-c C-s C-r r ~a RET RET" (typed-keys "Weekly"))
                           :width 100 :height 60)
               (declare (ignore editor))
               (true (search (format nil "* TODO Plain scheduled~%SCHEDULED: <2026-09-30 Wed +1w>")
                             (alexandria:read-file-into-string tasks)))
               (false (tuatara.frontend.fake:fake-frame-showing f "Not under a headline")))
          (dolist (name '("tasks.org" "*Org Agenda*"))
            (let ((buffer (tuatara.buffer:find-buffer name)))
              (when buffer (tuatara.buffer:buffer-mark-saved buffer) (tuatara.buffer:kill-buffer buffer)))))))))

(define-modal-test (org agenda-views-worked-out-in-the-background)
  ;; with large agenda files (here: any), every view and span is worked out in the background: opening the
  ;; agenda, l and h, g h, L, g l, r, C-u N r; never on the editor's thread, point put where each asks
  (let* ((directory (asdf:system-relative-pathname :tuatara "test/org/agenda/"))
         (tuatara.defaults::*org-agenda-files* (list (namestring (merge-pathnames "tasks.org" directory))
                                                     (namestring (merge-pathnames "notes.org" directory))))
         (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
         (tuatara.defaults::*org-agenda-log-mode* nil)
         (tuatara.defaults::*org-agenda-at-once* 0)
         (compose (fdefinition 'tuatara.defaults::org-agenda-compose))
         (editor-thread sb-thread:*current-thread*)
         (on-editor 0) (in-background 0)
         (f (tuatara.frontend.fake:make-fake-frontend :width 100 :height 60))
         (start (get-internal-real-time))
         (placeholder nil)
         (seen '()))
    (labels ((agenda () (tuatara.buffer:find-buffer "*Org Agenda*"))
             (point-line ()
               (let* ((b (agenda)) (p (tuatara.buffer:buffer-point b)))
                 (tuatara.buffer:buffer-string b
                                               :start (tuatara.buffer:buffer-line-start b p)
                                               :end (tuatara.buffer:buffer-line-end b p))))
             (holds (text) (and (agenda) (search text (tuatara.buffer:buffer-string (agenda)))))
             (wait (text rest)
               (if (and (not (holds text)) (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second)))
                   (progn (sleep 0.02) (tuatara.frontend.fake:fake-queue-event f (lambda () (wait text rest))))
                   (progn (push (list text (and (holds text) t) (point-line)) seen)
                          (steps rest))))
             (steps (list)
               (when list
                 (destructuring-bind (keys text) (first list)
                   (tuatara.frontend.fake:fake-queue-keys f keys)
                   (tuatara.frontend.fake:fake-queue-event f (lambda () (wait text (rest list))))))))
      (let ((old (agenda))) (when old (tuatara.buffer:kill-buffer old)))
      (unwind-protect
           (progn
             (setf (fdefinition 'tuatara.defaults::org-agenda-compose)
                   (lambda (&rest arguments)
                     (if (eq sb-thread:*current-thread* editor-thread)
                         (incf on-editor)
                         (progn (incf in-background) (sleep 0.1)))
                     (apply compose arguments)))
             (tuatara.frontend.fake:fake-queue-keys f "SPC a a a")
             ;; while it is worked out, the agenda says so
             (tuatara.frontend.fake:fake-queue-event f (lambda () (setf placeholder (holds "Working out the agenda"))))
             (tuatara.frontend.fake:fake-queue-event f (lambda () (wait "Week-agenda (W40):"
                                                                         '(("l" "Week-agenda (W41):")
                                                                           ("g h" "Week-agenda (W40):")
                                                                           ("h" "Week-agenda (W39):")
                                                                           ("g l" "Week-agenda (W40):")
                                                                           ("L" "Closed:")
                                                                           ("SPC a a t" "type: ALL")
                                                                           ("C-u 2 r" "type: NEXT")
                                                                           ("r" "type: NEXT")))))
             (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                           :buffer (or (tuatara.buffer:find-buffer "*scratch*")
                                                       (tuatara.buffer:make-buffer "*scratch*" :text ""))))
        (setf (fdefinition 'tuatara.defaults::org-agenda-compose) compose))
      (setf seen (reverse seen))
      (true placeholder)
      (is = 9 (length seen))
      (is = 0 on-editor "the agenda was worked out ~d times on the editor's thread" on-editor)
      (true (>= in-background 8))
      (loop for (text shown) in seen do (true shown "~a shown" text))
      (flet ((line-of (n) (third (nth n seen))))
        ;; today's date, the first date of another week, back on today, the line g l left
        (is string= "Thursday    1 October 2026" (line-of 0))
        (true (uiop:string-prefix-p "Monday      5 October 2026" (line-of 1)))
        (is string= "Thursday    1 October 2026" (line-of 2))
        (true (uiop:string-prefix-p "Monday     21 September 2026" (line-of 3)))
        (is string= "Thursday    1 October 2026" (line-of 4))
        ;; the TODO list on its first task
        (true (search "TODO Plain scheduled" (line-of 6)))
        (true (search "NEXT " (line-of 7))))
      (let ((old (agenda)))
        (when old (tuatara.buffer:kill-buffer old))))))

(define-test (org tags-and-notes)
  ;; C-c C-q sets a headline's tags at column 77, C-c C-z adds a note, as Org does
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
        (tuatara.defaults::*org-log-into-drawer* nil)
        (tuatara-user:*org-tags-column* -77))
    (is string= (format nil "* TODO Task~66@a~%Body~%" ":work:urgent:")
        (org-text-after "C-c C-q w o r k SPC u r g e n t RET" (format nil "* TODO Task~%Body~%")))
    (is string= (format nil "* TODO Task~%Body~%")
        (org-text-after "C-c C-q C-u RET" (format nil "* TODO Task      :old:~%Body~%")))
    (is string= (format nil "* A very long headline that runs on and on past the column the tags go at :x:~%")
        (org-text-after "C-c C-q x RET"
                        (format nil "* A very long headline that runs on and on past the column the tags go at~%")))
    (is string= (format nil "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%- Note taken on [2026-10-01 Thu 18:00] \\\\~%  Hello~%Body~%")
        (org-text-after "C-c C-z H e l l o RET" (format nil "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%Body~%")))
    (let ((tuatara.defaults::*org-log-into-drawer* t))
      (is string= (format nil "* Task~%:LOGBOOK:~%- Note taken on [2026-10-01 Thu 18:00] \\\\~%  Hi~%:END:~%")
          (org-text-after "C-c C-z H i RET" (format nil "* Task~%"))))
    (is string= (format nil "* Task~%") (org-text-after "C-c C-z RET" (format nil "* Task~%")))))

(define-test (org agenda-beside-typing)
  ;; typing in an agenda file of 3,000 tasks with the agenda shown beside it: no key waits for the
  ;; agenda, which is worked out in the background and shows what was typed
  (with-test-directory (dir)
    (let ((file (merge-pathnames "big.org" dir)))
      (alexandria:write-string-into-file
       (with-output-to-string (out)
         (dotimes (i 3000) (format out "* TODO Task ~d :work:~%SCHEDULED: <2026-10-~2,'0d Thu>~%" i (1+ (mod i 28)))))
       file)
      (let ((tuatara.defaults::*org-agenda-files* (list (namestring file)))
            (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
            (f (tuatara.frontend.fake:make-fake-frontend :width 100 :height 40))
            (times '()) (last nil))
        (flet ((stamp () (let ((now (monotonic-seconds))) (when last (push (- now last) times)) (setf last now))))
          (tuatara.frontend.fake:fake-queue-keys f
                                                 (format nil
                                                         "SPC a a a C-x 2 C-x o C-x C-f C-a C-k ~a RET g g o"
                                                         (rimu-typed (namestring file))))
          (tuatara.frontend.fake:fake-queue-event f #'stamp)
          (dolist (key '("N" "e" "w" "T" "a" "s" "k"))
            (tuatara.frontend.fake:fake-queue-keys f key)
            (tuatara.frontend.fake:fake-queue-event f #'stamp))
          (tuatara.frontend.fake:fake-queue-keys f "C-g")
          (let ((start (get-internal-real-time)))
            (labels ((wait () (if (and (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second))
                                       (not (tuatara.frontend.fake:fake-frame-showing f "NewTask")))
                                  (progn (sleep 0.05) (tuatara.frontend.fake:fake-queue-event f #'wait))
                                  (tuatara.frontend.fake:fake-queue-keys f ""))))
              (tuatara.frontend.fake:fake-queue-event f #'wait)))
          (let ((old (tuatara.buffer:find-buffer "*scratch*"))) (when old (tuatara.buffer:kill-buffer old)))
          (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                        :buffer (tuatara.buffer:make-buffer "*scratch*" :text ""))
          (true (< (reduce #'max times) (* 1/10 (machine-slowdown))) "slowest key ~d ms"
                (floor (* 1000 (reduce #'max times))))
          (true (tuatara.frontend.fake:fake-frame-showing f "NewTask") "the agenda shows what was typed")))
      (dolist (name '("big.org" "*Org Agenda*" "*scratch*"))
        (let ((buffer (tuatara.buffer:find-buffer name)))
          (when buffer (tuatara.buffer:buffer-mark-saved buffer) (tuatara.buffer:kill-buffer buffer)))))))

(define-modal-test (org clock-runs-on-when-its-buffer-is-killed)
  ;; the clock of a file goes on running when its buffer is killed: C-x a j opens the file again
  ;; on its task, C-x a o finishes its line there; one whose line is not in the file stops, said
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "work.org" dir)))
          (tuatara.defaults::*org-now* (encode-universal-time 0 40 14 26 10 2026)))
      (alexandria:write-string-into-file (format nil "* Other~%* Write the minutes~%Body~%") file)
      (unwind-protect
           (progn
             (multiple-value-bind (f editor) (run-keys "j C-c C-x I C-x C-s C-x k C-x a j"
                                                       :file file
                                                       :width 80
                                                       :height 12)
               (declare (ignore f))
               (true tuatara.defaults::*org-clock*)
               (multiple-value-bind (line name) (org-line-of-point editor)
                 (is string= "* Write the minutes" line)
                 (is string= "work.org" name)))
             (run-keys "C-x k C-x a o C-x a j" :file file :width 80 :height 12)
             (false tuatara.defaults::*org-clock*)
             (is string= (format nil "* Other~%* Write the minutes~%:LOGBOOK:~%CLOCK: [2026-10-26 Mon 14:40]--[2026-10-26 Mon 14:40] =>  0:00~%:END:~%Body~%")
                 (tuatara.buffer:buffer-string (tuatara.io:visit-file file)))
             (true (search "No clock is running" (messages-text)))
             ;; after a restart: none running, the line left open in an agenda file runs again from when it started
             (setf tuatara.defaults::*org-clock* nil)
             (let ((later (namestring (merge-pathnames "later.org" dir))))
               (alexandria:write-string-into-file
                (format nil "* Other~%* Write the minutes~%:LOGBOOK:~%CLOCK: [2026-10-26 Mon 14:40]~%:END:~%Body~%") later)
               (let ((tuatara-user:*org-agenda-files* (list later))
                     (tuatara.defaults::*org-now* (encode-universal-time 0 55 14 26 10 2026)))
                 (multiple-value-bind (f editor) (run-keys "C-x a j" :width 80 :height 12)
                   (declare (ignore f))
                   (true tuatara.defaults::*org-clock*)
                   (is eql (encode-universal-time 0 40 14 26 10 2026)
                       (and tuatara.defaults::*org-clock*
                            (tuatara.defaults::org-clock-started tuatara.defaults::*org-clock*)))
                   (is string= "* Write the minutes" (org-line-of-point editor))
                   (true (search "The clock open since 2026-10-26 14:40 runs again: Write the minutes" (messages-text))))
                 (run-keys "C-x a o" :width 80 :height 12)
                 (false tuatara.defaults::*org-clock*)
                 (true (search "CLOCK: [2026-10-26 Mon 14:40]--[2026-10-26 Mon 14:55] =>  0:15"
                               (tuatara.buffer:buffer-string (tuatara.io:visit-file later))))
                 ;; and saved: the clock's line its buffer's only change, the clock stays stopped after a restart
                 (true (search "CLOCK: [2026-10-26 Mon 14:40]--[2026-10-26 Mon 14:55] =>  0:15"
                               (alexandria:read-file-into-string later)))))
             ;; clocking in saves too, its line the note's only change: the clock runs again after a restart
             (setf tuatara.defaults::*org-clock* nil)
             (let ((start (namestring (merge-pathnames "start.org" dir))))
               (alexandria:write-string-into-file (format nil "* Task~%") start)
               (run-keys "C-c C-x I" :file start :width 80 :height 12)
               (true tuatara.defaults::*org-clock*)
               (is string= (format nil "* Task~%:LOGBOOK:~%CLOCK: [2026-10-26 Mon 14:40]~%:END:~%")
                   (alexandria:read-file-into-string start))
               (run-keys "C-x a o" :width 80 :height 12)
               (true (search "--[2026-10-26 Mon 14:40]" (alexandria:read-file-into-string start))))
             ;; clocked out while clocking in's save is still being written: saved once more after it
             (setf tuatara.defaults::*org-clock* nil)
             (let ((slow (namestring (merge-pathnames "slow.org" dir)))
                   (held (sb-thread:make-semaphore)))
               (alexandria:write-string-into-file (format nil "* Task~%") slow)
               (sb-int:encapsulate 'tuatara.io::write-text-file 'held
                                   (lambda (write text path &rest options)
                                     (when (search "slow.org" (namestring path))
                                       (sb-thread:wait-on-semaphore held :timeout 10))
                                     (apply write text path options)))
               (unwind-protect
                    (let ((tuatara.defaults::*save-wait* 0))
                      (run-keys "C-c C-x I C-x a o" :file slow :width 80 :height 12))
                 (sb-int:unencapsulate 'tuatara.io::write-text-file 'held)
                 (sb-thread:signal-semaphore held 2))
               (false tuatara.defaults::*org-clock*)
               (run-keys (list (lambda ()
                                 (loop repeat 500 while (tuatara.io::saves) do (tuatara.io:finish-saves) (sleep 0.01))))
                         :width 80 :height 12)
               (true (search "CLOCK: [2026-10-26 Mon 14:40]--[2026-10-26 Mon 14:40]"
                             (alexandria:read-file-into-string slow)))
               (let ((b (tuatara.io:visit-file slow)))
                 (false (tuatara.buffer:buffer-modified-p b))
                 (tuatara.buffer:kill-buffer b)))
             ;; cancelling saves too: the note on disk as it was before the clock
             (setf tuatara.defaults::*org-clock* nil)
             (let ((undone (namestring (merge-pathnames "undone.org" dir))))
               (alexandria:write-string-into-file (format nil "* Task~%") undone)
               (run-keys "C-c C-x I C-c C-x C" :file undone :width 80 :height 12)
               (false tuatara.defaults::*org-clock*)
               (is string= (format nil "* Task~%") (alexandria:read-file-into-string undone)))
             ;; a note with changes of your own not saved is left for you to save
             (setf tuatara.defaults::*org-clock* nil)
             (let ((mine (namestring (merge-pathnames "mine.org" dir))))
               (alexandria:write-string-into-file
                (format nil "* Draft~%:LOGBOOK:~%CLOCK: [2026-10-26 Mon 14:40]~%:END:~%") mine)
               (let ((tuatara-user:*org-agenda-files* (list mine))
                     (tuatara.defaults::*org-now* (encode-universal-time 0 55 14 26 10 2026)))
                 (run-keys "C-x a j" :width 80 :height 12)
                 (tuatara.buffer:buffer-insert (tuatara.io:visit-file mine) 0 "#+title: Draft
")
                 (run-keys "C-x a o" :width 80 :height 12)
                 (false tuatara.defaults::*org-clock*)
                 (true (tuatara.buffer:buffer-modified-p (tuatara.io:visit-file mine)))
                 (is string= (format nil "* Draft~%:LOGBOOK:~%CLOCK: [2026-10-26 Mon 14:40]~%:END:~%")
                     (alexandria:read-file-into-string mine))
                 (let ((b (tuatara.io:visit-file mine)))
                   (tuatara.buffer:buffer-mark-saved b)
                   (tuatara.buffer:kill-buffer b))))
             ;; as Tuatara starts: looked for in the background, the one started last running again at
             ;; once, the other open line named, kept in *Notifications* too
             (setf tuatara.defaults::*org-clock* nil
                   tuatara.defaults::**org-clock-looked-for** nil)
             (let ((two (namestring (merge-pathnames "two.org" dir))))
               (alexandria:write-string-into-file
                (format nil "* Forgotten~%:LOGBOOK:~%CLOCK: [2026-10-20 Tue 09:00]~%:END:~%* Minutes~%:LOGBOOK:~%CLOCK: [2026-10-26 Mon 14:40]~%:END:~%") two)
               (let ((tuatara-user:*org-agenda-files* (list two)))
                 (run-keys (list :tick
                                 (lambda ()
                                   (loop repeat 500
                                         while (find "tuatara clocks left open" (sb-thread:list-all-threads)
                                                     :key #'sb-thread:thread-name :test #'equal)
                                         do (sleep 0.01)))
                                 :tick)
                           :width 80 :height 12)
                 (true tuatara.defaults::*org-clock*)
                 (is eql (encode-universal-time 0 40 14 26 10 2026)
                     (and tuatara.defaults::*org-clock*
                          (tuatara.defaults::org-clock-started tuatara.defaults::*org-clock*)))
                 (true (search "The clock open since 2026-10-26 14:40 runs again: Minutes" (messages-text)))
                 (true (search "Forgotten since 2026-10-20 09:00"
                               (tuatara.buffer:buffer-string (tuatara.defaults::notifications-buffer))))))
             ;; a CLOCK: line started later than now is never taken up
             (let ((future (namestring (merge-pathnames "future.org" dir))))
               (alexandria:write-string-into-file
                (format nil "* Example~%:LOGBOOK:~%CLOCK: [9999-12-31 Fri 23:59]~%:END:~%") future)
               (let ((tuatara-user:*org-agenda-files* (list future)))
                 (is equal '() (tuatara.defaults::org-clocks-left-open (encode-universal-time 0 0 12 26 10 2026)))))
             ;; its line gone from the file: the clock stops, and that is said
             (setf tuatara.defaults::*org-clock*
                   (tuatara.defaults::make-org-clock :buffer nil
                                                     :path file
                                                     :task "Lost"
                                                     :started (encode-universal-time 0 0 9 26 10 2026)))
             (false (tuatara.defaults::org-clock-live-buffer tuatara.defaults::*org-clock*))
             (false tuatara.defaults::*org-clock*))
        (setf tuatara.defaults::*org-clock* nil)))))

(define-test (org clock-and-subtrees-at-their-edges)
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 9 2 10 2026)))
    ;; M-k on the first subtree says there is none before it, no error
    (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET M-k"
                                              :text (format nil "* A~%* B~%")
                                              :width 80
                                              :height 10)
      (is string= (format nil "* A~%* B~%") (session-text editor))
      (false (tuatara.frontend.fake:fake-frame-showing f "UNSIGNED-BYTE")))
    ;; the clock's messages show the time of day
    (true (tuatara.frontend.fake:fake-frame-showing
           (run-keys "M-x o r g - m o d e RET C-c C-x I" :text (format nil "* Task~%") :width 80 :height 10)
           "Clock starts at 09:00: Task"))
    (setf tuatara.defaults::*org-clock* nil)
    ;; clocking out in a buffer made read-only keeps the clock running
    (run-keys "M-x o r g - m o d e RET C-c C-x I M-x r e a d - o n l y - m o d e RET C-c C-x O"
              :text (format nil "* Task~%")
              :width 80
              :height 10)
    (true tuatara.defaults::*org-clock*)
    (setf tuatara.defaults::*org-clock* nil)
    ;; and so does cancelling it there, its line kept
    (is string= (format nil "* Task~%:LOGBOOK:~%CLOCK: [T]~%:END:~%")
        (org-masked-times (session-text (nth-value 1 (run-keys "M-x o r g - m o d e RET C-c C-x I M-x r e a d - o n l y - m o d e RET C-c C-x C"
                                                               :text (format nil "* Task~%") :width 80 :height 10)))))
    (true tuatara.defaults::*org-clock*)
    (setf tuatara.defaults::*org-clock* nil)
    ;; killing the buffer of the clock stops it
    (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET C-c C-x I"
                                              :text (format nil "* Task~%")
                                              :width 120
                                              :height 10)
      (declare (ignore f))
      (let ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
        (true tuatara.defaults::*org-clock*)
        (tuatara.buffer:buffer-mark-saved buffer)
        (tuatara.buffer:kill-buffer buffer)
        (false tuatara.defaults::*org-clock*)))
    (setf tuatara.defaults::*org-clock* nil)))

(define-modal-test (org tags-one-space-after)
  ;; by default tags stand one space after the headline's text; C-u C-c C-q and M-x org-align-all-tags put them all so
  (let ((lined-up (format nil "* Top~%** TODO Garden shed roof repair H2 2026~27@a~%Body~%** DONE Install Doom [0/6] [0%] :projects:~%*** Wide~70@a~%"
                          ":projects:" ":a:b:"))
        (one-space (format nil "* Top~%** TODO Garden shed roof repair H2 2026 :projects:~%Body~%** DONE Install Doom [0/6] [0%] :projects:~%*** Wide :a:b:~%")))
    (is string= (format nil "* TODO Task :work:~%") (org-text-after "C-c C-q w o r k RET" (format nil "* TODO Task~%")))
    ;; the tags the file uses offered, as a capture template's %^g offers them, the next after a colon
    (is string=
        (format nil "* A :urgent:~%* B :urgent:~%")
        (org-text-after "j C-c C-q u r g RET" (format nil "* A :urgent:~%* B~%")))
    (is string= (format nil "* A :urgent:home:~%* B :home:urgent:~%")
        (org-text-after "j C-c C-q h o m e : u r g RET" (format nil "* A :urgent:home:~%* B~%")))
    (is string= one-space (org-text-after "C-u C-c C-q" lined-up))
    (is string= one-space (org-text-after "M-x o r g - a l i g n - a l l - t a g s RET" lined-up))
    ;; one headline: the one point is under
    (is string= (format nil "* Top~%** TODO Garden shed roof repair H2 2026 :projects:~%Body~%** DONE Install Doom [0/6] [0%] :projects:~%*** Wide~70@a~%" ":a:b:")
        (org-text-after "j j M-x o r g - a l i g n - t a g s RET" lined-up))
    ;; and back out to column 77, as Org's own
    (let ((tuatara-user:*org-tags-column* -77))
      (is string= (format nil "* Top~%** TODO Garden shed roof repair H2 2026~38@a~%Body~%** DONE Install Doom [0/6] [0%]~46@a~%*** Wide~69@a~%"
                          ":projects:" ":projects:" ":a:b:")
          (org-text-after "M-x o r g - a l i g n - a l l - t a g s RET" one-space)))
    ;; point stays on the tags it was on, and one undo takes it all back
    (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET l l l l l l l l l l l l M-x o r g - a l i g n - t a g s RET"
                                              :text (format nil "* Head      :tag:~%") :width 100 :height 10)
      (declare (ignore f))
      (is = 7 (session-point editor)))
    (is string= lined-up (org-text-after "M-x o r g - a l i g n - a l l - t a g s RET u" lined-up))))

(define-modal-test (org tags-aligned-with-folds-and-clock)
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 40 15 2 10 2026))
        (tuatara-user:*org-startup-indented* nil) (tuatara-user:*org-bullets* nil)
        (lined-up (format nil
                          "* One~63@a~%body one~%* Two~63@a~%body two~%* Three~61@a~%body three~%" ":a:" ":b:" ":c:")))
    ;; aligning every headline's tags is one edit a line: a fold between them stays folded
    (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET j j TAB g g M-x o r g - a l i g n - a l l - t a g s RET"
                                              :text lined-up :width 100 :height 12)
      (is string=
          (format nil "* One :a:~%body one~%* Two :b:~%body two~%* Three :c:~%body three~%")
          (session-text editor))
      (is string= "* Two :b:..." (string-right-trim " " (tuatara.frontend.fake:fake-screen-line f 2)))
      (is string= "* Three :c:" (string-right-trim " " (tuatara.frontend.fake:fake-screen-line f 3))))
    ;; and the clock running on a headline between them keeps its line: clocking out finishes it
    (let ((editor (nth-value 1 (run-keys "M-x o r g - m o d e RET j j C-c C-x I g g M-x o r g - a l i g n - a l l - t a g s RET C-c C-x O"
                                         :text lined-up :width 100 :height 12))))
      (true (search "=>  0:00" (session-text editor)))
      (false tuatara.defaults::*org-clock*))
    ;; tags moved right, point on them: point stays on them, nothing past the text
    (let ((tuatara-user:*org-tags-column* -77))
      (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET M-x e n d - o f - l i n e RET M-x o r g - a l i g n - t a g s RET"
                                                :text (format nil "* Head :tag:~%next~%") :width 100 :height 12)
        (declare (ignore f))
        (let ((text (session-text editor)))
          (true (search (format nil "* Head~71@a~%" ":tag:") text))
          (is = (position #\Newline text) (session-point editor)))))))

(define-modal-test (org agenda-and-tags-corners)
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
        (tuatara.defaults::*org-log-into-drawer* nil)
        (tuatara-user:*org-tags-column* -77))
    ;; the tags of a headline of stars alone taken away: still a headline; wide tags lined up by their columns
    (is string= (format nil "* ~%") (org-text-after "C-c C-q C-u RET" (format nil "* :old:~%")))
    (is string= (format nil "* T~72@a~%" ":日本:") (org-text-after "C-c C-q 日 本 RET" (format nil "* T~%")))
    ;; point stays by its text after C-c C-q and C-c C-z
    (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET j j C-c C-q x RET"
                                              :text (format nil "* Task~%one~%two~%")
                                              :width 100
                                              :height 10)
      (declare (ignore f))
      (let ((b (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
        (is = 2 (tuatara.buffer:buffer-line-number b (tuatara.buffer:buffer-point b))))))
  ;; a whole headline found again, never one that only begins the same; none, and nothing is changed
  (let ((b (tuatara.buffer:make-buffer "entry-start-test"
                                       :text (format nil "* New~%* Other~%* TODO Task two~%* TODO Task~%"))))
    (unwind-protect
         (let ((entry (tuatara.defaults::make-org-agenda-entry :level 1 :heading "TODO Task" :position 8
                                                               :text (format nil "* Other~%* TODO Task~%"))))
           (is = 3 (tuatara.buffer:buffer-line-number b (tuatara.defaults::org-agenda-entry-start b entry)))
           (setf (tuatara.defaults::agenda-entry-heading entry) "TODO Renamed")
           (false (tuatara.defaults::org-agenda-entry-start b entry)))
      (tuatara.buffer:kill-buffer b)))
  ;; a file's MIME type by its name's ending, whatever else is in the name
  (is string= "video/webm" (tuatara.defaults::file-mime-type :matroska "x\\.webm"))
  (is string= "video/mp4" (tuatara.defaults::file-mime-type :mp4 "clip\\")))

(define-test (org agenda-engine)
  ;; what Org's agenda lists for the test files on Thursday 2026-10-01 at 18:00, view by view, line by line
  (let* ((directory (asdf:system-relative-pathname :tuatara "test/org/agenda/"))
         (files (list (namestring (merge-pathnames "tasks.org" directory))
                      (namestring (merge-pathnames "notes.org" directory))))
         (expected (with-open-file (in (merge-pathnames "agenda.expected" directory) :external-format :utf-8)
                     (let ((*read-eval* nil)) (loop for form = (read in nil in) until (eq form in) collect form))))
         (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
         (monday (tuatara.dates:day-number 2026 9 28))
         (today (tuatara.dates:day-number 2026 10 1)))
    (flet ((check (name rows)
             (let ((wanted (rest (assoc name expected :test #'equal))))
               (is = (length wanted) (length rows) "~a: ~d lines, Org lists ~d" name (length rows) (length wanted))
               (loop for want in wanted for got in rows for i from 1
                     do (is equal want got "~a, line ~d" name i)))))
      (check "week" (org-agenda-test-rows (tuatara.defaults::org-agenda-span monday 7 :files files :log nil)))
      (check "week-log" (org-agenda-test-rows (tuatara.defaults::org-agenda-span monday 7 :files files :log t)))
      (check "day" (org-agenda-test-rows (tuatara.defaults::org-agenda-day today :files files :log nil)))
      (check "todo" (org-agenda-test-rows (tuatara.defaults::org-agenda-todo-list :files files)))
      ;; the week after (repeats to come), a month, a week long past
      (check "next-week"
             (org-agenda-test-rows (tuatara.defaults::org-agenda-span (+ monday 7) 7 :files files :log nil)))
      (check "month" (org-agenda-test-rows (tuatara.defaults::org-agenda-span today 31 :files files :log nil)))
      (check "past-week"
             (org-agenda-test-rows (tuatara.defaults::org-agenda-span (- monday 14) 7 :files files :log nil)))
      (dolist (match '("work" "+home-work" "work|proj" "TODO=\"NEXT\"" "CATEGORY=\"errands\"" "LEVEL=2" "proj+TODO=\"TODO\""))
        (check (format nil "tags ~a" match)
               (org-agenda-test-rows (tuatara.defaults::org-agenda-match match :files files))))
      (dolist (match '("-{.*}" "work"))
        (check (format nil "tags-todo ~a" match)
               (org-agenda-test-rows (tuatara.defaults::org-agenda-match match :todo-only t :files files))))))
  ;; a file of 3,000 tasks: read once, then a year of days at once
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "many.org" dir)))
          (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026)))
      (with-open-file (out path :direction :output :external-format :utf-8)
        (dotimes (i 3000)
          (format out "* TODO Task ~d :t~d:~%~a: <2026-~2,'0d-~2,'0d Thu~@[ ~a~]>~%Body <2026-~2,'0d-~2,'0d Mon +1w>~%"
                  i
                  (mod i 7)
                  (if (evenp i) "SCHEDULED" "DEADLINE")
                  (1+ (mod i 12))
                  (1+ (mod i 28))
                  (and (zerop (mod i 5)) "+1m")
                  (1+ (mod i 12)) (1+ (mod i 28)))))
      (tuatara.defaults::org-agenda-span (tuatara.defaults::org-today) 7 :files (list path))
      (let ((start (thread-cpu-time)) (reads 0))
        (sb-int:encapsulate 'tuatara.defaults::org-agenda-file-entries 'count-reads
                            (lambda (function &rest arguments) (incf reads) (apply function arguments)))
        (unwind-protect (tuatara.defaults::org-agenda-span (tuatara.defaults::org-today) 365 :files (list path))
          (sb-int:unencapsulate 'tuatara.defaults::org-agenda-file-entries 'count-reads))
        ;; the file is not read again for any of the days
        (is = 0 reads)
        ;; nearly a second of processor time on a quiet machine; three times that allowed for
        ;; processors shared with other programs
        (true (< (- (thread-cpu-time) start) (* 3 internal-time-units-per-second)))))))

(define-modal-test (org schedule-keeps-point-in-the-entry-text)
  ;; C-c C-s with point in the text under a task leaves point there, not on the headline's first star
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026)))
    (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET j l l C-c C-s 2 0 2 6 - 1 0 - 0 5 RET RET"
                                              :text (format nil "* TODO Task~%Body text~%") :width 100 :height 10)
      (declare (ignore f))
      (is string= "Body text" (org-line-of-point editor))
      (is = (+ 2 (length (format nil "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%"))) (session-point editor)))))

(define-test (org date-marks-outside-the-date-question)
  ;; marking a day with no date question open does nothing, and fails in nothing
  (let ((tuatara.defaults::*org-date-choosing* nil) (tuatara.defaults::*org-date-calendar* nil))
    (false (tuatara.defaults::org-date-choose-mark))
    (false (tuatara.defaults::org-date-choose-unmark))))

(define-modal-test (org rule-deadline-refusal-names-its-own-key)
  ;; a deadline by rule given one date is refused, the key that takes a deadline away named
  (let ((f (run-keys "M-x o r g - m o d e RET C-c C-d 2 0 2 6 - 1 0 - 0 5 RET RET"
                     :text (format nil "* TODO Pay~%DEADLINE: <%%(diary-cyclic 7 10 27 2026)>~%")
                     :width 400 :height 10)))
    (true (tuatara.frontend.fake:fake-frame-showing f "C-c C-d takes it away"))))

(define-modal-test (org checkbox-tasks-in-agenda)
  ;; the agenda's TODO list holds checkbox items, their TODO in a colour of their own; T ticks one, logged; d is refused
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "errands.org" dir))
           (tuatara.defaults::*org-agenda-files* (list (namestring file)))
           (tuatara.defaults::*org-now* (encode-universal-time 0 5 14 2 10 2026)))
      (flet ((fresh ()
               (dolist (name '("errands.org" "*Org Agenda*"))
                 (let ((b (tuatara.buffer:find-buffer name)))
                   (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b))))
               (alexandria:write-string-into-file (format nil "* Errands~%- [ ] call Anna~%") file
                                                  :if-exists :supersede)))
        (fresh)
        (let ((f (run-keys "SPC a a t" :width 100 :height 20)))
          (true (tuatara.frontend.fake:fake-frame-showing f "TODO call Anna"))
          (true (loop for row below 18 thereis (org-faces-include f row "TODO" :org-checkbox-todo))))
        (fresh)
        (run-keys "SPC a a t C-c C-t" :width 100 :height 20)
        (true (search (format nil "- [X] call Anna~%  :LOGBOOK:~%  - State \"DONE\"")
                      (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "errands.org"))))
        (fresh)
        (true (tuatara.frontend.fake:fake-frame-showing (run-keys "SPC a a t C-c C-d" :width 100 :height 20)
                                                        "checkbox has no deadline"))
        (fresh)
        ;; refiling from a checkbox's line is refused: its heading would go with it; refused before its file is read
        (true (tuatara.frontend.fake:fake-frame-showing (run-keys "SPC a a t C-c C-w" :width 100 :height 20)
                                                        "checkbox is not refiled"))
        (false (tuatara.buffer:find-buffer "errands.org"))
        (is string= (format nil "* Errands~%- [ ] call Anna~%") (alexandria:read-file-into-string file))
        (fresh)))))

(define-test (org agenda-g-e)
  ;; g e in the agenda goes to its end, g g to its top; G is not bound
  (run-keys "SPC a a w" :width 100 :height 20)
  (let ((keymap (tuatara.modes:mode-keymap 'tuatara.defaults::org-agenda-mode)))
    (flet ((bound (keys) (tuatara.command:lookup-key keymap (tuatara.frontend:parse-key-sequence keys))))
      (is eq 'tuatara.defaults::end-of-buffer (bound "g e"))
      (false (bound "G"))
      ;; C-f and C-b move between spans as l and h do
      (is eq 'tuatara.defaults::org-agenda-later (bound "C-f"))
      (is eq 'tuatara.defaults::org-agenda-earlier (bound "C-b"))
      ;; C-c C-q sets the tags, t and : do not; one key a command
      (is eq 'tuatara.defaults::org-agenda-set-tags (bound "C-c C-q"))
      (dolist (key '("t" ":" "T" "d" "n"))
        (false (bound key)))
      (is eq 'tuatara.defaults::beginning-of-buffer (bound "g g")))))

(define-test (org agenda-files-patterns)
  ;; agenda files written as a directory or a pattern: the .org files they stand for, in order, each once
  (with-test-directory (dir)
    (dolist (name '("b.org" "a.org" ".hidden.org" "notes.txt" "c.org"))
      (alexandria:write-string-into-file "* x" (merge-pathnames name dir)))
    (let ((directory (string-right-trim "/" (namestring dir))))
      (flet ((names (files) (mapcar #'file-namestring (tuatara.defaults::org-agenda-file-paths files))))
        (is equal '("a.org" "b.org" "c.org") (names (list (format nil "~a/" directory))))
        (is equal '("a.org" "b.org" "c.org") (names (list directory)))
        (is equal '("a.org" "b.org" "c.org") (names (list (format nil "~a/*.org" directory))))
        (is equal '("b.org") (names (list (format nil "~a/b*.org" directory))))
        (is equal '("notes.txt") (names (list (format nil "~a/*.txt" directory))))
        ;; a file named twice comes once; one not there stays, as Org keeps it
        (is equal '("a.org" "b.org" "c.org" "none.org")
            (names (list (format nil "~a/a.org" directory)
                         (format nil "~a/*.org" directory)
                         (format nil "~a/none.org" directory))))))))

(define-test (org agenda-files-added)
  ;; a package's own files join the agenda's (*org-agenda-file-functions*), the setting left as written;
  ;; a function that fails gives none, the others still count
  (with-test-directory (dir)
    (let* ((mine (merge-pathnames "agenda.org" dir))
           (added (merge-pathnames "added.org" dir))
           (tuatara-user:*org-agenda-files* (list (namestring mine)))
           (tuatara:*org-agenda-file-functions*
             (list (lambda () (error "no calendars here"))
                   (lambda () (list (namestring added) (namestring mine))))))
      (alexandria:write-string-into-file (format nil "* Mine~%<2026-11-02 Mon>~%") mine)
      (alexandria:write-string-into-file (format nil "* Added~%<2026-11-02 Mon 09:00-10:00>~%") added)
      (is equal (list (namestring mine)) tuatara-user:*org-agenda-files*)
      (is equal '("agenda.org" "added.org") (mapcar #'file-namestring (tuatara.defaults::org-agenda-file-paths)))
      (is equal '("Added" "Mine")
          (mapcar #'tuatara.defaults::agenda-entry-title
                  (mapcar #'tuatara.defaults::org-item-entry
                          (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 11 2) :log nil))))
      (let ((tuatara:*org-agenda-file-functions* '()))
        (is equal '("agenda.org") (mapcar #'file-namestring (tuatara.defaults::org-agenda-file-paths)))))))

(define-modal-test (org agenda-search-filters)
  ;; C-x / s narrows the agenda as every list: its dates over the entries left, stacked, taken away; the agenda's
  ;; keys act on the entry on the line; drawn again it stays narrowed, another view or span is shown whole
  (with-test-directory (dir)
    (let* ((source (asdf:system-relative-pathname :tuatara "test/org/agenda/"))
           (tasks (merge-pathnames "tasks.org" dir))
           (notes (merge-pathnames "notes.org" dir)))
      (uiop:copy-file (merge-pathnames "notes.org" source) notes)
      (let ((tuatara.defaults::*org-agenda-files* (list (namestring tasks) (namestring notes)))
            (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
            (tuatara.defaults::*org-agenda-log-mode* nil)
            (tuatara-user:*org-agenda-autosave-files* nil))
        (labels ((fresh ()
                   (dolist (name '("tasks.org" "notes.org" "*Org Agenda*"))
                     (let ((buffer (tuatara.buffer:find-buffer name)))
                       (when buffer (tuatara.buffer:buffer-mark-saved buffer) (tuatara.buffer:kill-buffer buffer))))
                   (setf tuatara.defaults::*org-clock* nil)
                   (uiop:copy-file (merge-pathnames "tasks.org" source) tasks))
                 (agenda (keys)
                   (fresh)
                   (multiple-value-bind (f editor) (run-keys keys :width 100 :height 60)
                     (declare (ignore editor))
                     (let ((b (tuatara.buffer:find-buffer "*Org Agenda*")))
                       (values (tuatara.buffer:buffer-string b) f b))))
                 (first-line (text) (subseq text 0 (position #\Newline text))))
          ;; a word: the entries whose lines hold it, under their dates; the dates with none and their grid go
          (let ((text (agenda "SPC a a a C-x / s m e e t i n g RET")))
            (true (uiop:string-prefix-p "Filtered by meeting: 1 of " (first-line text)) (first-line text))
            (true (search "Week-agenda (W40):" text))
            (true (search "Thursday    1 October 2026" text))
            (true (search "14:00-15:00 Event:      Meeting" text))
            (true (search "8:00 ┄┄┄┄┄" text) "the grid goes with its date")
            (false (search "Monday     28 September" text))
            (false (search "Plain scheduled" text))
            (false (search "Friday" text)))
          ;; by a column: NEXT in the keyword alone, not in a heading or a category
          (multiple-value-bind (text f b) (agenda "SPC a a a C-x / f k e y w o r d RET N E X T RET")
            (true (tuatara.frontend.fake:fake-frame-showing f "Filter by the column:"))
            (true (search "NEXT Deadline this week" text))
            (false (search "TODO Deadline soon" text))
            (is equal tuatara.defaults::*org-agenda-columns* (mapcar #'first (tuatara.defaults::list-table-columns b)))
            (let ((item (find-if #'tuatara.defaults::org-agenda-item-p
                                 (tuatara.buffer:buffer-local b 'tuatara.defaults::list-entries))))
              (true item)
              (when item
                (is equal '("NEXT" "Deadline this week" ":home::work:urgent:")
                    (let ((cells (tuatara.defaults::org-agenda-item-cells item)))
                      (list (aref cells 3) (aref cells 5) (aref cells 6)))))))
          ;; drawn again, a filter on a column leaves what it left
          (dolist (keys '("r" "L"))
            (let ((text (agenda (format nil "SPC a a a C-x / f k e y w o r d RET N E X T RET ~a" keys))))
              (true (search "NEXT Deadline this week" text) "~a: ~a" keys (first-line text))
              (false (search "TODO Deadline soon" text) "~a" keys)))
          ;; a line's cells are made once a filter asks for one, and once only: a drawing makes those of one line
          (let ((asked '()) (drawn nil))
            (sb-int:encapsulate 'tuatara.defaults::org-agenda-item-cells 'noted
                                (lambda (function item &rest arguments)
                                  (push item asked)
                                  (apply function item arguments)))
            (unwind-protect
                 (progn (agenda (list "SPC a a a" (lambda () (setf drawn (length asked) asked '()))
                                      "C-x / f k e y w o r d RET O RET C-x / f h e a d i n g RET e RET"))
                        (is = 1 drawn)
                        (true (> (length asked) 3))
                        (is = (length asked) (length (remove-duplicates asked))))
              (sb-int:unencapsulate 'tuatara.defaults::org-agenda-item-cells 'noted)))
          ;; another day's grid goes with its date when that date has nothing left
          (let ((text (agenda "SPC a a a C-c D l C-x / s n o t h i n g RET")))
            (true (uiop:string-prefix-p "Filtered by nothing: 0 of " (first-line text)))
            (false (search "┄┄┄" text))
            (false (search "October" text)))
          ;; stacked: the second narrows what the first left; C-x / r takes them away
          (let ((text (agenda "SPC a a a C-x / s t a s k RET C-x / s u n t a g g e d RET")))
            (true (uiop:string-prefix-p "Filtered by task, untagged: 1 of " (first-line text)) (first-line text))
            (true (search "TODO Untagged task" text))
            (false (search "Priority task" text)))
          (let ((text (agenda "SPC a a a C-x / s t a s k RET C-x / s u n t a g g e d RET C-x / r")))
            (false (search "Filtered by" text))
            (true (search "Monday     28 September 2026 W40" text))
            (true (search "Plain scheduled" text)))
          ;; a TODO change on an entry the filters leave: that entry's, and the agenda stays narrowed
          (multiple-value-bind (text f) (agenda "SPC a a t C-x / s d e a d l i n e SPC s o o n RET g e C-c C-t")
            (declare (ignore f))
            (true (uiop:string-prefix-p "Filtered by deadline soon: 1 of " (first-line text)) (first-line text))
            (true (search "NEXT Deadline soon" text))
            (let ((file (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "tasks.org"))))
              (true (search "* NEXT Deadline soon" file))
              (true (search "* TODO Plain scheduled" file))
              (true (search "* TODO Deadline far" file))))
          ;; RET opens the entry on the line among those left
          (agenda "SPC a a t C-x / s f a r RET g e RET")
          (let ((b (tuatara.buffer:find-buffer "tasks.org")))
            (true (uiop:string-prefix-p "* TODO Deadline far"
                                        (tuatara.buffer:buffer-string b :start (tuatara.buffer:buffer-point b)))))
          ;; drawn again (r, L) it stays narrowed
          (dolist (keys '("SPC a a a C-x / s m e e t i n g RET r" "SPC a a a C-x / s m e e t i n g RET g r"
                          "SPC a a a C-x / s m e e t i n g RET L"))
            (let ((text (agenda keys)))
              (true (uiop:string-prefix-p "Filtered by meeting: 1 of " (first-line text)) "~a: ~a" keys
                    (first-line text))
              (false (search "Plain scheduled" text))))
          ;; another span or view is shown whole, the filters gone
          (dolist (keys '("SPC a a a C-x / s m e e t i n g RET l" "SPC a a a C-x / s m e e t i n g RET C-c D"
                          "SPC a a a C-x / s m e e t i n g RET a t"))
            (let ((text (agenda keys)))
              (false (search "Filtered by" text) "~a: ~a" keys (first-line text))
              (true (null (tuatara:search-filters (tuatara.buffer:find-buffer "*Org Agenda*"))))))
          ;; the keys after C-x / s are its pattern: s a v e saves nothing
          (multiple-value-bind (text f) (agenda "SPC a a t C-c C-t C-x / s s a v e RET")
            (true (uiop:string-prefix-p "Filtered by save: 0 of " (first-line text)) (first-line text))
            (false (tuatara.frontend.fake:fake-frame-showing f "Saved"))
            (true (tuatara.buffer:buffer-modified-p (tuatara.buffer:find-buffer "tasks.org")))
            (false (search "NEXT Plain scheduled" (alexandria:read-file-into-string tasks))))
          (fresh)
          ;; drawn again in the background after an agenda file changes (large files: here any), still narrowed
          (let ((tuatara.defaults::*org-agenda-at-once* 0)
                (f (tuatara.frontend.fake:make-fake-frontend :width 100 :height 60))
                (start (get-internal-real-time))
                (seen nil))
            (labels ((agenda-text ()
                       (let ((b (tuatara.buffer:find-buffer "*Org Agenda*")))
                         (if b (tuatara.buffer:buffer-string b) "")))
                     (wait-for (text then)
                       (if (and (not (search text (agenda-text)))
                                (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second)))
                           (progn
                             (sleep 0.02)
                             (tuatara.frontend.fake:fake-queue-event f (lambda () (wait-for text then))))
                           (funcall then))))
              (tuatara.frontend.fake:fake-queue-keys f "SPC a a a")
              (tuatara.frontend.fake:fake-queue-event
               f (lambda ()
                   (wait-for "Week-agenda"
                             (lambda ()
                               (tuatara.frontend.fake:fake-queue-keys f "C-x / s m e e t i n g RET")
                               (tuatara.frontend.fake:fake-queue-event
                                f (lambda ()
                                    (let ((b (tuatara.io:visit-file (namestring tasks))))
                                      (tuatara.buffer:buffer-insert b (tuatara.buffer:buffer-size b)
                                                                    (format nil "* Meeting again~%<2026-10-02 Fri 11:00>~%")))
                                    (wait-for "Meeting again" (lambda () (setf seen (agenda-text))))))))))
              (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                            :buffer (or (tuatara.buffer:find-buffer "*scratch*")
                                                        (tuatara.buffer:make-buffer "*scratch*" :text ""))))
            (true seen)
            (when seen
              (true (uiop:string-prefix-p "Filtered by meeting: 2 of " (first-line seen)) (first-line seen))
              (true (search "Friday      2 October 2026" seen))
              (false (search "Plain scheduled" seen))))
          (fresh))))))

(define-modal-test (org agenda-filters-by-date-and-file)
  ;; the date an entry is listed under and the file it is in are columns a filter can try alone: a pattern
  ;; found in one is not found in another column holding the same text, as a regular expression or literal
  (with-test-directory (dir)
    (let* ((source (asdf:system-relative-pathname :tuatara "test/org/agenda/"))
           (tasks (merge-pathnames "tasks.org" dir))
           (notes (merge-pathnames "notes.org" dir)))
      (uiop:copy-file (merge-pathnames "notes.org" source) notes)
      (let ((tuatara.defaults::*org-agenda-files* (list (namestring tasks) (namestring notes)))
            (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
            (tuatara.defaults::*org-agenda-log-mode* nil)
            (tuatara-user:*org-agenda-autosave-files* nil))
        (labels ((found (keys words)
                 "True when KEYS leave an entry in the agenda, narrowed as WORDS says."
                 (let ((line (first-line keys)))
                   (and (uiop:string-prefix-p (format nil "Filtered by ~a: " words) line)
                        (not (search ": 0 of " line)))))
               (first-line (keys)
                 (dolist (name '("tasks.org" "notes.org" "*Org Agenda*"))
                   (let ((buffer (tuatara.buffer:find-buffer name)))
                     (when buffer (tuatara.buffer:buffer-mark-saved buffer) (tuatara.buffer:kill-buffer buffer))))
                 (setf tuatara.defaults::*org-clock* nil)
                 (uiop:copy-file (merge-pathnames "tasks.org" source) tasks)
                 (run-keys keys :width 100 :height 60)
                 (let ((text (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Org Agenda*"))))
                   (subseq text 0 (position #\Newline text)))))
          ;; the date column: the day an entry is listed under, not its heading
          (true (found "SPC a a a C-x / f d a t e RET 2 0 2 6 - 1 0 - 0 1 RET" "date: 2026-10-01"))
          (false (found "SPC a a a C-x / f h e a d i n g RET 2 0 2 6 - 1 0 - 0 1 RET" "heading: 2026-10-01"))
          (true (found "SPC a a a C-x / f d a t e RET 2 0 2 6 . 1 0 . 0 1 RET" "date: 2026.10.01"))
          (false (found "SPC a a a C-x / f d a t e RET M-r 2 0 2 6 . 1 0 . 0 1 RET" "date: \"2026.10.01\""))
          ;; the file column: the path, not the category, which is the file's name without .org
          (true (found "SPC a a a C-x / f f i l e RET n o t e s . o r g $ RET" "file: notes.org$"))
          (false (found "SPC a a a C-x / f c a t e g o r y RET n o t e s . o r g $ RET" "category: notes.org$"))
          (true (found "SPC a a a C-x / f f i l e RET M-r n o t e s . o r g RET" "file: \"notes.org\""))
          (false (found "SPC a a a C-x / f f i l e RET M-r n o t e s . o r g $ RET" "file: \"notes.org$\"")))))))

(define-test (org catch-up-repeat-in-one-step)
  ;; ++ moves a timestamp on to just past now: from long ago at once, where a step at a time would take millions
  (let ((now (encode-universal-time 0 30 14 20 10 2026)))
    (flet ((stepped (text)
             ;; one step at a time, as the repeater means it
             (let* ((ts (tuatara.defaults::org-read-ts text))
                    (value (tuatara.defaults::org-ts-repeat-value ts)) (unit (tuatara.defaults::org-ts-repeat-unit ts)))
               (loop do (tuatara.defaults::org-ts-shift ts value unit)
                     while (<= (tuatara.defaults::org-ts-time ts) now))
               (tuatara.defaults::org-ts-text ts)))
           (repeated (text) (tuatara.defaults::org-ts-text (tuatara.defaults::org-ts-repeat (tuatara.defaults::org-read-ts text) now))))
      (dolist (text '("<2026-10-20 Tue 14:30 ++1h>" "<2026-10-20 Tue 14:29 ++1h>" "<2026-03-01 Sun 09:00 ++3h>"
                      "<2026-10-20 Tue ++1d>" "<2025-01-31 Fri 16:00 ++2d>" "<2024-02-29 Thu ++1w>" "<2026-11-01 Sun ++1w>"
                      "<2020-01-31 Fri ++1m>" "<2001-06-15 Fri ++1y>"))
        (is string= (stepped text) (repeated text) "~a" text))
      (let ((start (thread-cpu-time))
            (ts (tuatara.defaults::org-ts-repeat (tuatara.defaults::org-read-ts "<1900-01-01 Mon 00:00 ++1h>") now)))
        (true (< (- (thread-cpu-time) start) (* 1/10 internal-time-units-per-second)))
        (true (< now (tuatara.defaults::org-ts-time ts) (+ now 3601)) "~a" (tuatara.defaults::org-ts-text ts))))))

(define-test (org hourly-repeat-of-a-day-alone)
  ;; a timestamp of a day alone counts its hours from midnight: done, it goes to the day of its first time to come
  (let* ((now (encode-universal-time 0 30 14 13 11 2026))
         (cancelled (list (cons (tuatara.dates:day-number 2026 11 13) nil)))
         (results nil)
         (thread (sb-thread:make-thread
                  (lambda ()
                    (setf results
                          (list (tuatara.defaults::org-repeat-timestamps "<2026-11-01 Sun +1h>" now)
                                (tuatara.defaults::org-repeat-timestamps "<2026-11-01 Sun ++1h>" now)
                                (tuatara.defaults::org-repeat-timestamps "<2026-11-01 Sun .+1h>" now)
                                (tuatara.defaults::org-repeat-timestamps "<2026-11-01 Sun +36h>" now)
                                (tuatara.defaults::org-repeat-timestamps "<2026-11-01 Sun +1h>" now cancelled)))))))
    (true (tuatara.runtime:join-within thread 5) "a day alone repeating by the hour never ends")
    (is equal '("<2026-11-13 Fri +1h>" "<2026-11-13 Fri ++1h>" "<2026-11-13 Fri .+1h>" "<2026-11-14 Sat +36h>"
                "<2026-11-14 Sat +1h>")
        results)))

(define-test (org match-terms-read-whole)
  ;; a | inside a {pattern} or a "text" is part of it; a match with something it cannot read is refused, not
  ;; read in part; a pattern from a file that could take for ever is refused
  (let ((entry (tuatara.defaults::make-org-agenda-entry :tags '("work") :level 1 :properties '(("WHO" . "a|b")))))
    (flet ((selects-p (match &rest keys)
             (funcall (apply #'tuatara.defaults::org-match-predicate match keys) entry)))
      (true (selects-p "{^zz|^wo}"))
      (false (selects-p "-{^zz|^wo}"))
      (true (selects-p "WHO=\"a|b\""))
      (true (selects-p "home|work"))
      (true (selects-p "{^wo}" :untrusted t))
      (fail (tuatara.defaults::org-match-predicate "{(w+)+$}" :untrusted t))
      (fail (tuatara.defaults::org-match-predicate "work and home"))
      (fail (tuatara.defaults::org-match-predicate "PROP~x")))))

(define-test (org agenda-files-named-or-passed-over)
  ;; an agenda file that cannot be named is passed over, the others listed
  (with-test-directory (dir)
    (let ((good (namestring (put-file (merge-pathnames "a.org" dir) (format nil "* A~%")))))
      (is equal (list good) (tuatara.defaults::org-agenda-file-paths (list 42 good)))
      ;; a directory not made yet is a directory to the agenda, as to capture, which files in it
      (let* ((missing (namestring (merge-pathnames "later/" dir)))
             (tuatara-user:*org-agenda-files* (list missing)))
        (is equal '() (tuatara.defaults::org-agenda-file-paths (list missing)))
        (is string= (concatenate 'string missing "agenda.org") (tuatara.defaults::org-agenda-main-file))))))

(define-test (org warning-of-any-length)
  ;; a warning too long to mean anything: read as days still, never an error that stops the agenda
  (flet ((warning (text) (tuatara.defaults::org-warning-days (tuatara.defaults::org-read-ts text))))
    (is = 3 (warning "<2026-10-20 Tue -3d>"))
    (is = 60 (warning "<2026-10-20 Tue -2m>"))
    (is = 1 (warning "<2026-10-20 Tue -36h>"))
    (false (warning "<2026-10-20 Tue +1w>"))
    (true (< 1000000 (warning (format nil "<2026-10-20 Tue -~am>" (make-string 400 :initial-element #\9)))))))

(define-test (org dates-by-rule)
  ;; <%%(diary-float t 1 1)>, the first Monday of every month, as Emacs's Org writes it:
  ;; read as data, never run, and listed, done and asked for in words as a repeat is
  (flet ((days (text from count)
           (let ((rule (tuatara.defaults::org-read-rule text)) (day from))
             (loop repeat count
                   for next = (tuatara.defaults::org-rule-next rule day)
                   while next collect (tuatara.dates:format-day "%F" next) do (setf day (1+ next)))))
         (at (y m d &optional (h 18)) (encode-universal-time 0 0 h d m y)))
    (let ((today (tuatara.dates:day-number 2026 10 23)))
      (is equal '("2026-11-02" "2026-12-07") (days "<%%(diary-float t 1 1) 10:00>" today 2))
      (is equal '("2026-10-30" "2027-01-29") (days "<%%(diary-float '(1 4 7 10) 5 -1) 14:00-15:00>" today 2))
      (is equal '("2026-10-29" "2026-11-12") (days "<%%(diary-cyclic 14 2026 10 1)>" today 2))
      ;; Emacs's own order, month, day, year, read too
      (is equal '("2026-10-29") (days "<%%(diary-cyclic 14 10 1 2026)>" today 1))
      (is equal '("2026-10-23" "2026-10-24" "2026-10-25") (days "<%%(diary-block 2026 10 20 2026 10 25)>" today 5))
      (is equal '("2027-06-30") (days "<%%(diary-anniversary 6 30 1990)>" today 1))
      (is equal '("2026-11-01" "2026-12-01") (days "<%%(diary-date t 1 t)>" today 2))
      ;; a fifth weekday only in the months that have one; counted from a day of the month
      (is equal '("2026-12-29" "2027-03-30") (days "<%%(diary-float t 2 5)>" today 2))
      (is equal '("2026-11-09") (days "<%%(diary-float t 1 1 8)>" today 1))
      ;; and: the days all its forms take, looked for within its range of days only
      (is equal
          '("2026-11-02" "2026-11-09")
          (days "<%%(and (diary-block 2026 11 1 2026 11 10) (memq (calendar-day-of-week date) '(1)))>" today 5))
      (is equal '() (days "<%%(and (diary-block 2020 1 1 2020 2 1) (diary-date t 1 t))>" today 3))
      ;; days of the week listed, in the one form of Lisp read as data
      (is equal '("2026-10-23" "2026-10-26" "2026-10-27" "2026-10-28" "2026-10-29" "2026-10-30" "2026-11-02")
          (days "<%%(memq (calendar-day-of-week date) '(1 2 3 4 5)) 09:00>" today 7)))
    ;; anything else is not read, and nothing of it is run
    (dolist (text '("<%%(shell-command \"touch /tmp/x\")>" "<%%((lambda () 1))>" "<%%(diary-float t 9 1)>"
                    "<%%(diary-float t 1 1) 25:00>" "<%%(diary-float #.(quit) 1 1)>" "<%%(diary-cyclic 0 2026 1 1)>"
                    "<%%(memq (calendar-day-of-week date) '(1 9))>" "<%%(memq (calendar-day-of-week now) '(1 2))>"
                    "<%%(memq (delete-file \"x\") '(1 2))>"))
      (false (tuatara.defaults::org-read-rule text) "~a" text))
    ;; a repeat in words: a repeater from today, or a rule, the months from the next time it comes
    (let ((now (at 2026 10 23 12)))
      (flet ((words (input) (let ((v (tuatara.defaults::org-words-repeat input now)))
                              (if (stringp v) v (and v (tuatara.defaults::org-ts-text v))))))
        (is equal "<%%(diary-float t 1 1) 10:00>" (words "first monday every month 10:00"))
        (is equal "<%%(diary-float '(1 4 7 10) 5 -1) 14:00-15:00>" (words "last friday of every 3 months, 14:00-15:00"))
        (is equal "<%%(diary-float '(1 3 5 7 9 11) 3 3)>" (words "third wed every 2 months"))
        (is equal "<2026-10-23 Fri 10:00 +1w>" (words "every week 10:00"))
        (is equal "<2026-10-23 Fri +2d>" (words "every second day"))
        (is equal "<2026-10-23 Fri 08:00 +1d>" (words "everyday 8:00"))
        (is equal "<2026-10-23 Fri 20:00 +1d>" (words "daily 20:00"))
        (is equal "<2026-10-23 Fri 09:30 +2w>" (words "every other friday 9:30"))
        (is equal "<2026-10-26 Mon +1w>" (words "every monday"))
        (is equal "<%%(memq (calendar-day-of-week date) '(1 2 3 4 5)) 09:00>" (words "every weekday 9:00"))
        (is equal
            "<%%(memq (calendar-day-of-week date) '(1 2 3 4 5)) 08:30-09:00>"
            (words "every monday to friday 8:30-9:00"))
        (is equal "<%%(memq (calendar-day-of-week date) '(1 3 5))>" (words "every mon, wed and fri"))
        (is equal "<%%(memq (calendar-day-of-week date) '(0 6))>" (words "every weekend"))
        (is equal "<%%(memq (calendar-day-of-week date) '(0 1 5 6))>" (words "every friday to monday"))
        ;; from and to: a repeat between two dates, the time wherever it is said
        (is equal "<%%(and (diary-block 11 2 2026 12 21 2026) (diary-cyclic 7 11 2 2026)) 10:00>"
            (words "every monday from nov 2 to dec 21 10:00"))
        (is equal "<%%(and (diary-block 11 2 2026 11 13 2026) (memq (calendar-day-of-week date) '(1 2 3 4 5))) 09:00>"
            (words "every weekday 9:00 from 2026-11-02 until 2026-11-13"))
        (is equal
            "<%%(and (diary-block 10 23 2026 12 21 2026) (diary-cyclic 7 10 26 2026))>"
            (words "every monday until dec 21"))
        (is equal "<2026-11-02 Mon +1w>" (words "every monday from nov 2"))
        (false (words "every monday from dec 21 to nov 2"))
        (false (words "first monday every month from jan 1"))
        (false (words "every other mon and fri"))
        (false (words "last friday every 5 months"))
        (false (words "monday"))))
    ;; done: the day it was for kept in LAST_REPEAT, the rule and the keyword as they were
    (let ((task (format nil "* TODO Team meeting~%SCHEDULED: <%%(diary-float t 1 1) 10:00>~%Notes~%"))
          (tuatara-user:*org-standard-todo-keywords* '(("TODO") . ("DONE"))))
      (let ((tuatara.defaults::*org-now* (at 2026 11 2)))
        (setf task (org-text-after "C-c C-t" task))
        (is string= (format nil "* TODO Team meeting~%SCHEDULED: <%%(diary-float t 1 1) 10:00>~%:PROPERTIES:~%:LAST_REPEAT: [2026-11-02 Mon 10:00]~%:END:~%- State \"DONE\"       from \"TODO\"       [2026-11-02 Mon 18:00]~%Notes~%")
            task))
      ;; done before the next comes: that one; long after, the missed ones passed over
      (let ((tuatara.defaults::*org-now* (at 2026 11 3)))
        (setf task (org-text-after "C-c C-t" task))
        (true (search ":LAST_REPEAT: [2026-12-07 Mon 10:00]" task)))
      (let ((tuatara.defaults::*org-now* (at 2027 2 10)))
        (setf task (org-text-after "C-c C-t" task))
        (true (search ":LAST_REPEAT: [2027-02-01 Mon 10:00]" task))))
    ;; asked for in words, or typed whole
    (let ((tuatara.defaults::*org-now* (at 2026 10 23 12)))
      (is string= (format nil "* TODO Meet~%SCHEDULED: <%%(diary-float t 1 1) 10:00>~%")
          (org-text-after (format nil "C-c C-s ~a RET" (typed-keys "first monday every month 10:00"))
                          (format nil "* TODO Meet~%")))
      (is string= (format nil "* TODO Run~%SCHEDULED: <2026-10-23 Fri 09:30 +2w>~%")
          (org-text-after (format nil "C-c C-s ~a RET" (typed-keys "every other friday 9:30"))
                          (format nil "* TODO Run~%")))
      (is string= (format nil "* TODO Water~%SCHEDULED: <%%(diary-cyclic 2 2026 10 1)>~%")
          (org-text-after (format nil "C-c C-s ~a RET" (typed-keys "<%%(diary-cyclic 2 2026 10 1)>"))
                          (format nil "* TODO Water~%")))
      ;; the calendar's day written after from, and after to, in place of what was typed there
      (is string=
          (format nil
                  "* TODO Swim~%SCHEDULED: <%%(and (diary-block 10 26 2026 12 14 2026) (diary-cyclic 7 10 26 2026))>~%")
          (org-text-after (format nil "C-c C-s ~a S-<right> S-<right> S-<right> ~a S-<down> S-<down> S-<down> S-<down> S-<down> S-<down> S-<down> RET"
                                  (typed-keys "every monday from ") (typed-keys " to "))
                          (format nil "* TODO Swim~%")))
      (is equal 18 (tuatara.defaults::org-repeat-date-place "every monday from "))
      (false (tuatara.defaults::org-repeat-date-place "every monday to friday"))
      ;; the journal's date question takes dates only
      (true (null (tuatara.defaults::org-words-repeat "monday" (at 2026 10 23)))))
    ;; the agenda: a timestamp by rule on each of its days; a task by rule never done not past
    ;; due, done before past due from the first day after; a deadline warned of as it nears
    (uiop:with-temporary-file (:pathname path :type "org")
      (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
        (format o "* TODO Team meeting~%SCHEDULED: <%%(diary-float t 1 1) 10:00>~%~
                   * TODO Done before~%SCHEDULED: <%%(diary-float t 1 1)>~%:PROPERTIES:~%:LAST_REPEAT: [2026-09-07 Mon]~%:END:~%~
                   * TODO Quarterly review~%DEADLINE: <%%(diary-float '(1 4 7 10) 5 -1) 14:00>~%~
                   * Standup~%<%%(diary-cyclic 2 2026 10 1) 09:00>~%~
                   * DONE Finished~%SCHEDULED: <%%(diary-float t 1 1)>~%"))
      (let ((tuatara.defaults::*org-now* (at 2026 10 22 12))
            (files (list (namestring path))))
        (flet ((rows (day count)
                 (mapcar (lambda (row) (subseq row 0 6))
                         (org-agenda-test-rows (tuatara.defaults::org-agenda-span (tuatara.dates:day-number 2026 10 day) count :files files :log nil)))))
          (is equal '(("2026-10-05" "timestamp" "" 900 nil "Standup")
                      ("2026-10-05" "scheduled" "Scheduled:" 1000 "TODO" "Team meeting")
                      ("2026-10-05" "scheduled" "Scheduled:" nil "TODO" "Done before"))
              (rows 5 1))
          (is equal '(("2026-10-22" "upcoming-deadline" "In   8 d.:" 1400 "TODO" "Quarterly review")
                      ("2026-10-22" "past-scheduled" "Sched.17x:" nil "TODO" "Done before"))
              (rows 22 1))
          (is equal '(("2026-10-30" "deadline" "Deadline:" 1400 "TODO" "Quarterly review"))
              (remove "Standup" (rows 30 1) :key #'sixth :test #'string=)))))))

(define-test (org agenda-entry-listed-once)
  ;; a task scheduled with a timestamp of the same day in its text is listed once, as
  ;; scheduled; a timestamp at a time of its own is listed beside it
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* TODO Pay bills [0/3] [0%] :home:~%SCHEDULED: <2026-10-27 Tue +1m>~%<2026-10-27 Tue>~%- [ ] Paper~%~
                 * TODO Report~%DEADLINE: <2026-10-27 Tue 09:00>~%<2026-10-27 Tue 09:00>~%<2026-10-27 Tue 15:00>~%~
                 * Lunch~%<2026-10-27 Tue 12:00>~%"))
    (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 27 10 2026))
          (files (list (namestring path))))
      (is equal '(("2026-10-27" "deadline" "Deadline:" 900 "TODO" "Report")
                  ("2026-10-27" "timestamp" "" 1200 nil "Lunch")
                  ("2026-10-27" "timestamp" "" 1500 "TODO" "Report")
                  ("2026-10-27" "scheduled" "Scheduled:" nil "TODO" "Pay bills [0/3] [0%]"))
          (mapcar (lambda (row) (subseq row 0 6))
                  (org-agenda-test-rows (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 27)
                                                                          :files files
                                                                          :log nil)))))))

(define-test (org cancel-one-time)
  ;; C-c X on a repeating entry asks: t cancels one time, noted in its log, the rest
  ;; going on; s the series; any other key nothing
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 9 27 10 2026))
        (tuatara-user:*org-standard-todo-keywords* '(("TODO") . ("DONE" "CANCELLED")))
        (task (format nil "* TODO Pay bills~%SCHEDULED: <2026-10-27 Tue +1d>~%- [X] Paper~%")))
    ;; its time open now: moved on as done moves it, its checkboxes cleared
    (is string= (format nil "* TODO Pay bills~%SCHEDULED: <2026-10-28 Wed +1d>~%:PROPERTIES:~%:LAST_REPEAT: [2026-10-27 Tue 09:00]~%:END:~%~
                             - State \"CANCELLED\"  for [2026-10-27 Tue] [2026-10-27 Tue 09:00]~%- [ ] Paper~%")
        (org-text-after "C-c X t" task))
    (is string=
        (format nil
                "* CANCELLED Pay bills~%CLOSED: [2026-10-27 Tue 09:00] SCHEDULED: <2026-10-27 Tue +1d>~%- [X] Paper~%")
        (org-text-after "C-c X s" task))
    (is string= task (org-text-after "C-c X x" task))
    ;; one not repeating is not asked
    (is string= (format nil "* CANCELLED Once~%CLOSED: [2026-10-27 Tue 09:00] SCHEDULED: <2026-10-27 Tue>~%")
        (org-text-after "C-c X" (format nil "* TODO Once~%SCHEDULED: <2026-10-27 Tue>~%")))
    ;; a time to come, as the agenda gives it: noted, the date as it was
    (let ((tuatara.defaults::*org-agenda-occurrence* (cons (tuatara.dates:day-number 2026 10 28) nil)))
      (is string= (format nil "* TODO Pay bills~%SCHEDULED: <2026-10-27 Tue +1d>~%- State \"CANCELLED\"  for [2026-10-28 Wed] [2026-10-27 Tue 09:00]~%- [X] Paper~%")
          (org-text-after "C-c X t" task)))
    ;; done the day before a cancelled one: on past it
    (true (search "SCHEDULED: <2026-10-29 Thu +1d>"
                  (org-text-after "C-c C-t" (format nil "* TODO Pay bills~%SCHEDULED: <2026-10-27 Tue +1d>~%- State \"CANCELLED\"  for [2026-10-28 Wed] [2026-10-26 Mon 10:00]~%"))))
    ;; a task by rule: the day it is open for, LAST_REPEAT that day
    (true (search ":LAST_REPEAT: [2026-10-27 Tue 10:00]"
                  (org-text-after "C-c X t" (format nil "* TODO Team~%SCHEDULED: <%%(memq (calendar-day-of-week date) '(1 2 3 4 5)) 10:00>~%"))))
    ;; an entry that is no task: its first time from today, noted, nothing moved
    (is string= (format nil "* Medication~%- State \"CANCELLED\"  for [2026-10-27 Tue 08:00] [2026-10-27 Tue 09:00]~%<2026-10-20 Tue 08:00 +1d>~%<2026-10-20 Tue 20:00 +1d>~%")
        (org-text-after "C-c X t"
                        (format nil "* Medication~%<2026-10-20 Tue 08:00 +1d>~%<2026-10-20 Tue 20:00 +1d>~%"))))
  ;; the agenda: a time cancelled listed as such, faint, never told; the others as they were
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* TODO Pay bills :notify:~%SCHEDULED: <2026-10-27 Tue +1d>~%- State \"CANCELLED\"  for [2026-10-28 Wed] [2026-10-26 Mon 10:00]~%~
                 * Medication :notify:~%<2026-10-20 Tue 08:00 +1d>~%<2026-10-20 Tue 20:00 +1d>~%- State \"CANCELLED\"  for [2026-10-28 Wed 08:00] [2026-10-26 Mon 10:00]~%~
                 * TODO Team~%SCHEDULED: <%%(memq (calendar-day-of-week date) '(1 2 3 4 5)) 10:00>~%:PROPERTIES:~%:LAST_REPEAT: [2026-10-26 Mon 10:00]~%:END:~%~
                 - State \"CANCELLED\"  for [2026-10-27 Tue 10:00] [2026-10-26 Mon 10:00]~%"))
    (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 7 27 10 2026))
          (tuatara.defaults::*org-notify-tag* "notify")
          (files (list (namestring path))))
      (flet ((rows (day)
               (mapcar (lambda (row) (subseq row 0 6))
                       (org-agenda-test-rows (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 day)
                                                                               :files files
                                                                               :log nil)))))
        (is equal '(("2026-10-27" "timestamp" "" 800 nil "Medication")
                    ("2026-10-27" "cancelled" "Cancelled:" 1000 "TODO" "CANCELLED Team")
                    ("2026-10-27" "timestamp" "" 2000 nil "Medication"))
            (remove "Pay bills" (rows 27) :key #'sixth :test #'string=))
        (is equal '(("2026-10-28" "cancelled" "Cancelled:" 800 nil "CANCELLED Medication")
                    ("2026-10-28" "scheduled" "Scheduled:" 1000 "TODO" "Team")
                    ("2026-10-28" "timestamp" "" 2000 nil "Medication")
                    ("2026-10-28" "cancelled" "Cancelled:" nil "TODO" "CANCELLED Pay bills"))
            (rows 28))
        ;; told on the 28th: Medication at 20:00, not at 08:00
        (flet ((told (hour)
                 (let ((now (encode-universal-time 0 0 hour 28 10 2026)))
                   (remove "Medication" (mapcar #'second (tuatara.defaults::org-notify-due
                                                          (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 28)
                                                                                            :files files :log nil :today (tuatara.defaults::org-today now))
                                                          now))
                           :test-not #'string=))))
          (is equal '("Medication") (told 20))
          (is equal '() (told 8)))))))

(define-test (org agenda-cancelled-listed-once)
  ;; in log mode a task cancelled is listed once, on the line of its date, with no line of its
  ;; closing; one done keeps both, and one cancelled with no date of its own its closing alone
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* CANCELLED Swim~%CLOSED: [2026-10-27 Tue 08:00]~%<2026-10-27 Tue 12:00>~%~
                 * DONE Report~%CLOSED: [2026-10-27 Tue 08:30]~%<2026-10-27 Tue 15:00>~%~
                 * CANCELLED Call the bank~%CLOSED: [2026-10-27 Tue 09:00]~%"))
    (let* ((tuatara.defaults::*org-now* (encode-universal-time 0 0 10 27 10 2026))
           (rows (mapcar (lambda (row) (list (second row) (sixth row)))
                         (org-agenda-test-rows (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 27)
                                                                                 :files (list (namestring path)) :log t)))))
      (true (member '("timestamp" "Swim") rows :test #'equal) "~s" rows)
      (false (member '("closed" "CANCELLED Swim") rows :test #'equal) "~s" rows)
      (true (member '("closed" "DONE Report") rows :test #'equal) "~s" rows)
      (true (member '("timestamp" "Report") rows :test #'equal) "~s" rows)
      (true (member '("closed" "CANCELLED Call the bank") rows :test #'equal) "~s" rows))))

(define-test (org agenda-events-over-faint)
  ;; an event over, by its end or else its start, is faint as one done, a range's days too; one
  ;; to come, one of the whole day, and a task stay as they are
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* Stand-up~%<2026-10-27 Tue 09:00-09:30>~%* Lunch~%<2026-10-27 Tue 11:00-12:00>~%~
                 * Coffee~%<2026-10-27 Tue 09:45>~%* Holiday~%<2026-10-27 Tue>~%~
                 * TODO Call the bank~%<2026-10-27 Tue 08:00>~%* Board~%<2026-10-26 Mon 14:00-15:00>~%~
                 * Course~%<2026-10-25 Sun 09:00>--<2026-10-27 Tue 09:30>~%~
                 * Conference~%<2026-10-26 Mon 09:00>--<2026-10-28 Wed 17:00>~%"))
    (let* ((tuatara.defaults::*org-now* (encode-universal-time 0 0 10 27 10 2026))
           (today (tuatara.dates:day-number 2026 10 27))
           (faces (loop for day in (list (1- today) today)
                        append (loop for item in (tuatara.defaults::org-agenda-day day
                                                                                   :files (list (namestring path))
                                                                                   :log nil)
                                     collect (cons (tuatara.defaults::agenda-entry-title (tuatara.defaults::org-item-entry item))
                                                   (tuatara.defaults::org-agenda-item-face item today))))))
      (is eq :org-agenda-done (cdr (assoc "Stand-up" faces :test #'string=)) "~s" faces)
      (is eq :org-agenda-done (cdr (assoc "Coffee" faces :test #'string=)) "started before now, no end")
      (is eq :org-agenda-done (cdr (assoc "Board" faces :test #'string=)) "yesterday's")
      (is eq :org-agenda-calendar-event (cdr (assoc "Lunch" faces :test #'string=)))
      (is eq :org-agenda-calendar-event (cdr (assoc "Holiday" faces :test #'string=)))
      (isnt eq :org-agenda-done (cdr (assoc "Call the bank" faces :test #'string=)))
      ;; a range of days: faint on its days gone, and today on its last day once its end is past
      (flet ((range-faces (title) (loop for (name . face) in faces when (string= name title) collect face)))
        (is equal
            '(:org-agenda-done :org-agenda-done)
            (range-faces "Course")
            "yesterday's line, and today's, its last, ended 09:30")
        (is equal
            '(:org-agenda-done :org-agenda-calendar-event)
            (range-faces "Conference")
            "yesterday's line, and today's, not its last")))))

(define-modal-test (org agenda-cancel-one-time)
  ;; C-c X t on a line of the agenda cancels the time of that line, a day to come too
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* TODO Pay bills~%SCHEDULED: <2026-10-27 Tue +1d>~%"))
    (let ((tuatara-user:*org-agenda-files* (list (namestring path)))
          (tuatara.defaults::*org-now* (encode-universal-time 0 0 9 27 10 2026))
          (tuatara.defaults::*org-agenda-at-once* 0))
      ;; today's date, its line, Wednesday's date, its line
      (let* ((editor (nth-value 1 (run-keys (list "M-x o r g - a g e n d a - l i s t RET"
                                                  (lambda ()
                                                    (loop while (find-if #'tuatara.runtime:job-running-p
                                                                         tuatara.runtime:*jobs*)
                                                          do (sleep 0.01)))
                                                  :tick "j j j C-c X t")
                                            :width 100 :height 30)))
             (buffer (tuatara.io:visit-file (namestring path))))
        (declare (ignore editor))
        (true buffer)
        (is string= (format nil "* TODO Pay bills~%SCHEDULED: <2026-10-27 Tue +1d>~%- State \"CANCELLED\"  for [2026-10-28 Wed] [2026-10-27 Tue 09:00]~%")
            (and buffer (tuatara.buffer:buffer-string buffer)))))))

(defun wait-for-jobs-ended ()
  "Wait, at most ten seconds, until no job runs."
  (tuatara.runtime:wait-until (lambda () (notany #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*)) 10))

(defun call-counting-entries-looked-for (function)
  "What FUNCTION, of no arguments, returns, and how many times an entry of an agenda's line was looked for
meanwhile by a job, on a thread that is not this one."
  (let ((here sb-thread:*current-thread*) (find #'tuatara.defaults::org-agenda-entry-line) (count 0))
    (values (with-functions-replaced ((tuatara.defaults::org-agenda-entry-line
                                       (lambda (&rest arguments)
                                         (unless (eq here sb-thread:*current-thread*) (incf count))
                                         (apply find arguments))))
              (funcall function))
            count)))

(define-modal-test (org agenda-commands-that-look-in-the-background-do-the-same)
  ;; a command on the line of a day to come, its entry's file large and changed since the agenda read it, so that the
  ;; entry is looked for in the background: the same is done as when it is looked for at once
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "bills.org" dir)))
           (tuatara-user:*org-agenda-files* (list path))
           (tuatara.defaults::*org-now* (encode-universal-time 0 0 9 27 10 2026))
           (task (format nil "* TODO Pay bills~%SCHEDULED: <2026-10-27 Tue +1d>~%")))
      (flet ((after (keys answer background)
               (alexandria:write-string-into-file
                (format nil "~a~{* Filler ~d, with words enough to make the file a large one~%~}" task
                        (loop for i below 6000 collect i))
                path :if-exists :supersede)
               (let ((buffer (tuatara.io:visit-file path)) (at-once tuatara.defaults::*org-agenda-at-once*))
                 (unwind-protect
                      (let ((tuatara.defaults::*org-agenda-at-once* at-once))
                        (true (< at-once (tuatara.buffer:buffer-size buffer)))
                        (run-keys (list "M-x o r g - a g e n d a - l i s t RET" #'wait-for-jobs-ended :tick "j j j"
                                        (lambda ()
                                          (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer)
                                                                        (format nil "* New~%"))
                                          (unless background
                                            (setf tuatara.defaults::*org-agenda-at-once* most-positive-fixnum)))
                                        keys
                                        #'wait-for-jobs-ended :tick (lambda ()) :tick answer
                                        #'wait-for-jobs-ended :tick)
                                  :width 100 :height 30)
                        (let ((text (tuatara.buffer:buffer-string buffer)))
                          (subseq text 0 (search "* Filler" text))))
                   (tuatara.buffer:buffer-mark-saved buffer)
                   (tuatara.buffer:kill-buffer buffer)
                   (let ((agenda (tuatara.buffer:find-buffer "*Org Agenda*")))
                     (when agenda (tuatara.buffer:kill-buffer agenda)))))))
        (loop for (keys answer holds) in `(("C-c X" "t" "\"CANCELLED\"  for [2026-10-28 Wed]") ("C-c X" "s" "* CANCELLED")
                                           ("C-c C-s" ,(format nil "t ~a RET RET" (typed-keys "2026-11-09"))
                                                      "for [2026-10-28 Wed] to [2026-11-09 Mon]")
                                           ("C-c C-s" ,(format nil "s ~a RET RET" (typed-keys "2026-11-09"))
                                                      "SCHEDULED: <2026-11-09 Mon")
                                           ("C-u C-c C-s" "" "* TODO Pay bills") ("C-c C-t" "" "SCHEDULED:")
                                           ("C-c C-d" ,(format nil "~a RET RET" (typed-keys "2026-11-09"))
                                                      "DEADLINE: <2026-11-09 Mon>")
                                           ("C-c C-q" ,(format nil "~a RET" (typed-keys "urgent")) ":urgent:")
                                           ("C-c C-z" ,(format nil "~a RET" (typed-keys "Called")) "Called"))
              for (behind looked) = (multiple-value-list
                                     (call-counting-entries-looked-for (lambda () (after keys answer t))))
              do (is = 1 looked "~a ~a" keys answer)
                 (true (search holds behind) "~a ~a: ~a" keys answer behind)
                 (unless (search "C-c C-t" keys) (is string/= task behind "~a ~a" keys answer))
                 (is string= (after keys answer nil) behind "~a ~a" keys answer))))))

(define-modal-test (org agenda-clock-in-saves-the-file-of-the-clock-it-ends)
  ;; C-c I on an entry looked for in the background: the file of the clock running, which has a change not saved, so
  ;; that ending the clock does not save it, is saved once the clock is ended
  (with-test-directory (dir)
    (let* ((paths (loop for name in '("aye.org" "bee.org") collect (namestring (merge-pathnames name dir))))
           (tuatara-user:*org-agenda-files* paths)
           (tuatara-user:*org-agenda-autosave-files* t)
           (tuatara.defaults::*org-clock* nil)
           (tuatara.defaults::*org-agenda-at-once* 0)
           (tuatara.defaults::*org-now* (encode-universal-time 0 0 9 27 10 2026)))
      (dolist (path paths)
        (alexandria:write-string-into-file
         (format nil "* TODO ~a~%SCHEDULED: <2026-10-27 Tue>~%" (pathname-name path)) path))
      (let ((buffers (mapcar #'tuatara.io:visit-file paths)))
        (unwind-protect
             (progn
               (run-keys (list "M-x o r g - a g e n d a - l i s t RET" #'wait-for-jobs-ended :tick "j C-c I"
                               #'wait-for-jobs-ended :tick (lambda ()) :tick #'wait-for-jobs-ended :tick "j"
                               (lambda ()
                                 (dolist (buffer buffers)
                                   (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer)
                                                                 (format nil "* New~%"))))
                               "C-c I"
                               #'wait-for-jobs-ended :tick (lambda ()) :tick #'wait-for-jobs-ended :tick)
                         :width 100 :height 30)
               (true (search "CLOCK: " (tuatara.buffer:buffer-string (second buffers))))
               (true (search "=>  0:00" (tuatara.buffer:buffer-string (first buffers))))
               (false (tuatara.buffer:buffer-modified-p (first buffers))))
          (dolist (buffer buffers)
            (tuatara.buffer:buffer-mark-saved buffer)
            (tuatara.buffer:kill-buffer buffer))
          (let ((agenda (tuatara.buffer:find-buffer "*Org Agenda*")))
            (when agenda (tuatara.buffer:kill-buffer agenda))))))))

(define-test (org move-one-time)
  ;; C-c C-s on a repeating entry asks: t moves one time to the day asked for, noted in its log, the
  ;; rest as it was; done there, it is done for the time it was; s schedules the series
  (let ((tuatara-user:*org-standard-todo-keywords* '(("TODO") . ("DONE" "CANCELLED")))
        (task (format nil "* TODO Quarterly report [2/4]~%SCHEDULED: <%%(and (diary-block 10 26 2026 10 26 2037) (diary-date '(1 4 7 10) 26 t))>~%~
                           - [X] one~%- [X] two~%- [ ] three~%- [ ] four~%"))
        (moved nil))
    (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 9 26 10 2026)))
      (setf moved (org-text-after "C-c C-s t + 1 RET RET" task))
      (is string= (format nil "* TODO Quarterly report [2/4]~%SCHEDULED: <%%(and (diary-block 10 26 2026 10 26 2037) (diary-date '(1 4 7 10) 26 t))>~%~
                               - State \"MOVED\"      for [2026-10-26 Mon] to [2026-10-27 Tue] [2026-10-26 Mon 09:00]~%~
                               - [X] one~%- [X] two~%- [ ] three~%- [ ] four~%")
          moved)
      (is string= (format nil "* TODO Gym~%SCHEDULED: <2026-10-28 Wed +1w>~%")
          (org-text-after "C-c C-s s w e d RET RET" (format nil "* TODO Gym~%SCHEDULED: <2026-10-26 Mon +1w>~%")))
      (is string= task (org-text-after "C-c C-s x" task))
      ;; a time of its own typed goes with it; none, its own kept
      (true (search "for [2026-10-26 Mon 07:00] to [2026-10-27 Tue 18:00]"
                    (org-text-after "C-c C-s t t u e SPC 1 8 : 0 0 RET"
                                    (format nil "* TODO Gym~%SCHEDULED: <2026-10-26 Mon 07:00 +1w>~%"))))
      (true (search "for [2026-10-26 Mon 07:00] to [2026-10-27 Tue 07:00]"
                    (org-text-after "C-c C-s t t u e RET RET"
                                    (format nil "* TODO Gym~%SCHEDULED: <2026-10-26 Mon 07:00 +1w>~%")))))
    ;; done the day it went to: for the day it was, its checkboxes cleared, the next as the rule says
    (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 15 27 10 2026)))
      (let ((done (org-text-after "C-c C-t" moved)))
        (true (search ":LAST_REPEAT: [2026-10-26 Mon]" done))
        (true (search "- [ ] one" done))))
    ;; a weekly one done the day it went to goes on to its own next day, a week from the day it was
    (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 19 27 10 2026)))
      (true (search "SCHEDULED: <2026-11-02 Mon 07:00 +1w>"
                    (org-text-after "C-c C-t" (format nil "* TODO Gym~%SCHEDULED: <2026-10-26 Mon 07:00 +1w>~%~
                                                           - State \"MOVED\"      for [2026-10-26 Mon 07:00] to [2026-10-27 Tue 18:00] [2026-10-26 Mon 06:00]~%"))))))
  ;; the agenda: Moved: on the day it was, faint; the time itself on the day it went to, told there;
  ;; not done by then, a day late after; no line of it late on the day it was
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* TODO Gym :notify:~%SCHEDULED: <2026-10-26 Mon 07:00 +1w>~%- State \"MOVED\"      for [2026-10-26 Mon 07:00] to [2026-10-27 Tue 18:00] [2026-10-26 Mon 06:00]~%~
                 * Meeting~%<2026-10-21 Wed 10:00 +1w>~%- State \"MOVED\"      for [2026-10-28 Wed 10:00] to [2026-10-29 Thu 10:00] [2026-10-26 Mon 06:00]~%"))
    (let ((tuatara.defaults::*org-notify-tag* "notify")
          (files (list (namestring path))))
      (flet ((rows (today day)
               (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 12 today 10 2026)))
                 (mapcar (lambda (row) (subseq row 0 6))
                         (org-agenda-test-rows (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 day)
                                                                                 :files files
                                                                                 :log nil))))))
        (is equal '(("2026-10-26" "moved" "Moved:" 700 "TODO" "TODO Gym → 2026-10-27 Tue 18:00")) (rows 26 26))
        (is equal '(("2026-10-27" "scheduled" "Scheduled:" 1800 "TODO" "Gym")) (rows 26 27))
        (is equal '(("2026-10-28" "moved" "Moved:" 1000 nil "Meeting → 2026-10-29 Thu 10:00")) (rows 26 28))
        (is equal '(("2026-10-29" "timestamp" "" 1000 nil "Meeting")) (rows 26 29))
        (is equal '(("2026-10-26" "moved" "Moved:" 700 "TODO" "TODO Gym → 2026-10-27 Tue 18:00")) (rows 28 26))
        (is equal '(("2026-10-28" "moved" "Moved:" 1000 nil "Meeting → 2026-10-29 Thu 10:00")
                    ("2026-10-28" "past-scheduled" "Sched. 1x:" 1800 "TODO" "Gym"))
            (rows 28 28))
        ;; told at its new time, not its old one
        (let ((now (encode-universal-time 0 0 18 27 10 2026)))
          (is equal '("Gym") (mapcar #'second (tuatara.defaults::org-notify-due
                                               (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 27)
                                                                                 :files files
                                                                                 :log nil
                                                                                                                       :today (tuatara.dates:day-number 2026 10 27))
                                               now))))
        (let ((now (encode-universal-time 0 0 7 26 10 2026)))
          (is equal '() (tuatara.defaults::org-notify-due
                         (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 26) :files files :log nil
                                                                                                 :today (tuatara.dates:day-number 2026 10 26))
                         now)))))))

(define-test (org rule-kept-from-one-date)
  ;; a date by rule is never replaced by one date that does not repeat: said, the rule kept; a
  ;; repeat typed in words replaces it, and C-u C-c C-s takes it away
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 9 26 10 2026))
        (task (format nil
                      "* TODO Check the mail~%SCHEDULED: <%%(memq (calendar-day-of-week date) '(1 2 3 4 5)) 09:00>~%")))
    (is string= task (org-text-after "C-c C-s s m o n RET RET" task))
    (true (search "repeats by rule" (messages-text)))
    (is string= (format nil "* TODO Check the mail~%SCHEDULED: <2026-10-26 Mon 09:00 +1w>~%")
        (org-text-after "C-c C-s s e v e r y SPC m o n d a y SPC 9 : 0 0 RET" task))
    (is string= (format nil "* TODO Check the mail~%") (org-text-after "C-u C-c C-s" task))))

(define-test (org dates-checked)
  ;; the entries whose dates look wrong, each with what is wrong; nothing changed
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* Call Mum~%SCHEDULED: <2026-12-24 Thu 10:00>~%<2026-10-26 Mon 17:00>~%~
                 * TODO Check the mail~%SCHEDULED: <2026-10-26 Mon>~%- State \"MOVED\"      for [2026-10-26 Mon] to [2026-10-27 Tue] [2026-10-26 Mon 09:00]~%~
                 * TODO Test Event~%<2026-10-25 Sun>~%~
                 * TODO Fine task~%SCHEDULED: <2026-10-26 Mon +1w>~%- State \"CANCELLED\"  for [2026-11-02 Mon] [2026-10-26 Mon 09:00]~%~
                 * Fine event~%<2026-10-27 Tue 14:00>~%~
                 * DONE Done with a date~%<2026-10-20 Tue>~%"))
    (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 9 26 10 2026))
          (files (list (namestring path))))
      (is equal '(("Both:      " "Call Mum — a date in its text and a SCHEDULED: or DEADLINE: too: an event has the one, a task the other")
                  ("No repeat: " "TODO Check the mail — times of it done, moved or cancelled one at a time, but none of its dates repeats any more")
                  ("Plain date:" "TODO Test Event — a task with a date in its text alone, listed as an event: SCHEDULED: would carry it on until done"))
          (mapcar (lambda (item) (list (tuatara.defaults::org-item-extra item) (tuatara.defaults::org-item-title item)))
                  (tuatara.defaults::org-agenda-date-check :files files)))
      (let ((tuatara-user:*org-agenda-files* files))
        (is equal "Dates to look at: 3"
            (tuatara.defaults::org-agenda-pieces-text
             (first (first (tuatara.defaults::org-agenda-view-lines (list :kind :check) 100)))))))))

(define-test (org moved-back-and-on)
  ;; a time moved back where it was is listed there as ever; moved on twice, it is listed where it
  ;; went last, Moved: on the day it was, nothing on the day between
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* TODO Gym~%SCHEDULED: <2026-10-26 Mon 07:00 +1w>~%~
                 - State \"MOVED\"      for [2026-10-27 Tue 07:00] to [2026-10-26 Mon 07:00] [2026-10-25 Sun 09:10]~%~
                 - State \"MOVED\"      for [2026-10-26 Mon 07:00] to [2026-10-27 Tue 07:00] [2026-10-25 Sun 09:00]~%~
                 * TODO Swim~%SCHEDULED: <2026-10-26 Mon 18:00 +1w>~%~
                 - State \"MOVED\"      for [2026-10-27 Tue 18:00] to [2026-10-28 Wed 18:00] [2026-10-25 Sun 09:10]~%~
                 - State \"MOVED\"      for [2026-10-26 Mon 18:00] to [2026-10-27 Tue 18:00] [2026-10-25 Sun 09:00]~%"))
    (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 6 26 10 2026))
          (files (list (namestring path))))
      (flet ((rows (day)
               (mapcar (lambda (row) (subseq row 0 6))
                       (org-agenda-test-rows (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 day)
                                                                               :files files
                                                                               :log nil)))))
        (is equal '(("2026-10-26" "scheduled" "Scheduled:" 700 "TODO" "Gym")
                    ("2026-10-26" "moved" "Moved:" 1800 "TODO" "TODO Swim → 2026-10-28 Wed 18:00"))
            (rows 26))
        (is equal '() (rows 27))
        (is equal '(("2026-10-28" "scheduled" "Scheduled:" 1800 "TODO" "Swim")) (rows 28)))))
  ;; nothing left to cancel, a time moved in its log: said, nothing changed
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 9 26 10 2026))
        (event (format nil "* Course~%<%%(diary-block 2026 1 1 2026 1 5)>~%- State \"MOVED\"      for [2026-01-02 Fri] to [2026-01-03 Sat] [2026-01-01 Thu 09:00]~%")))
    (is string= event (org-text-after "C-c X t" event))
    (true (search "No time of it is left to cancel" (messages-text)))))

(define-modal-test (org agenda-move-one-time)
  ;; C-c C-s t on a line of the agenda moves the time of that line, a day to come too
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* TODO Pay bills~%SCHEDULED: <2026-10-27 Tue +1d>~%"))
    (let ((tuatara-user:*org-agenda-files* (list (namestring path)))
          (tuatara.defaults::*org-now* (encode-universal-time 0 0 9 27 10 2026))
          (tuatara.defaults::*org-agenda-at-once* 0))
      ;; today's date, its line, Wednesday's date, its line
      (run-keys (list "M-x o r g - a g e n d a - l i s t RET"
                      (lambda ()
                        (loop while (find-if #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*) do (sleep 0.01)))
                      :tick "j j j C-c C-s t f r i RET RET")
                :width 100 :height 30)
      (is string= (format nil "* TODO Pay bills~%SCHEDULED: <2026-10-27 Tue +1d>~%- State \"MOVED\"      for [2026-10-28 Wed] to [2026-10-30 Fri] [2026-10-27 Tue 09:00]~%")
          (tuatara.buffer:buffer-string (tuatara.io:visit-file (namestring path)))))))

(define-test (org clock-lines-read-in-linear-time)
  ;; an agenda file of many clock lines is read in time growing with their number, not its square:
  ;; each line's duration is looked for on its own line, not from the start of the file
  (flet ((seconds-per-entry (n)
           (let ((text (with-output-to-string (out)
                         (dotimes (i n)
                           (format out "* Task ~d~%:LOGBOOK:~%CLOCK: [2026-09-01 Tue 08:00]--[2026-09-01 Tue 09:00] =>  1:00~%:END:~%" i)))))
             (uiop:with-temporary-file (:pathname path :type "org")
               (alexandria:write-string-into-file text path :if-exists :supersede)
               (let ((path (namestring path)))
                 (/ (least-seconds (lambda ()
                                     (clrhash tuatara.defaults::*org-agenda-file-cache*)
                                     (tuatara.defaults::org-agenda-entries path)))
                    n))))))
    (let ((small (seconds-per-entry 500))
          (large (seconds-per-entry 4000)))
      (true (< large (* 3 small)) "~,3e against ~,3e s per entry" large small))))

(define-test (org notify-alarms)
  ;; the alarms an agenda entry told brings, each only when asked for: every mode line alight in
  ;; :mode-line-alarm, flashing, then lit until a key; the bell of every screen; a sound played apart
  (with-test-directory (dir)
    (let ((played (merge-pathnames "played" dir))
          (player (merge-pathnames "player" dir))
          (sound (merge-pathnames "chime.oga" dir)))
      (alexandria:write-string-into-file (format nil "#!/bin/sh~%printf '%s' \"$1\" > '~a'~%" (namestring played))
                                         player)
      (sb-posix:chmod (namestring player) #o755)
      (alexandria:write-string-into-file "" sound)
      (flet ((alarm-row (f editor)
               (aref (tuatara.frontend.fake:fake-row-faces f) (- (tuatara.command:editor-height editor) 2)))
             (alarm () (tuatara.defaults::org-notify-alarm)))
        ;; none asked for: nothing
        (multiple-value-bind (f editor) (run-keys (list #'alarm :tick) :text "abc")
          (is eq :mode-line (alarm-row f editor))
          (is = 0 (tuatara.frontend.fake:fake-bells f)))
        ;; all three
        (let ((tuatara-user:*org-notify-alarms* (list :flash :bell (namestring sound)))
              (tuatara.defaults::*org-notify-sound-players* (list (namestring player)))
              (lit nil))
          (multiple-value-bind (f editor)
              (run-keys (list #'alarm :tick
                              (lambda ()
                                (let ((editor tuatara.command:*editor*))
                                  (setf lit (alarm-row (tuatara.command::frame-frontend
                                                        (tuatara.command:editor-frame editor))
                                                       editor))))
                              "C-f" :tick)
                        :text "abc")
            (is eq :mode-line-alarm lit)
            (is eq :mode-line (alarm-row f editor) "a key puts the mode lines out")
            (is = 1 (tuatara.frontend.fake:fake-bells f)))
          (true (loop repeat 500 thereis (probe-file played) do (sleep 0.01)))
          (is string= (namestring sound) (alexandria:read-file-into-string played)))
        ;; each kind alone
        (let ((tuatara-user:*org-notify-alarms* (list :bell)))
          (multiple-value-bind (f editor) (run-keys (list #'alarm :tick) :text "abc")
            (is eq :mode-line (alarm-row f editor))
            (is = 1 (tuatara.frontend.fake:fake-bells f))))
        (let ((tuatara-user:*org-notify-alarms* (list :flash)))
          (multiple-value-bind (f editor) (run-keys (list #'alarm :tick) :text "abc")
            (is eq :mode-line-alarm (alarm-row f editor))
            (is = 0 (tuatara.frontend.fake:fake-bells f))))
        ;; a quarter of a second lit and one dark, twice, then lit until a key; 0 lit at once
        (let* ((second internal-time-units-per-second)
               (now (get-internal-real-time))
               (tuatara.command:*last-input-time* (- now (* 1000 second))))
          (flet ((lit-after (seconds &optional (flashes 2))
                   (let ((tuatara.command::*mode-line-alarm-since* (- now (round (* seconds second))))
                         (tuatara.command::*mode-line-alarm-flashing* flashes))
                     (tuatara.command::mode-line-alarm-lit-p))))
            (true (lit-after 0.1))
            (false (lit-after 0.35))
            (true (lit-after 0.6))
            (false (lit-after 0.85))
            (true (lit-after 1.1))
            (true (lit-after 600))
            (true (lit-after 0.35 0))
            (let ((tuatara.command:*last-input-time* now))
              (false (lit-after 3)))))
        ;; a player not installed is said once, the mode lines and the bell as asked
        (setf tuatara.defaults::**org-notify-sound-said** nil)
        (let ((tuatara-user:*org-notify-alarms* (list (namestring sound)))
              (tuatara.defaults::*org-notify-sound-players* (list "no-such-player")))
          (true (tuatara.frontend.fake:fake-frame-showing (run-keys (list #'alarm :tick) :text "abc")
                                                          "None of no-such-player is installed"))
          (false (tuatara.frontend.fake:fake-frame-showing (run-keys (list #'alarm :tick) :text "abc")
                                                           "None of no-such-player is installed")))
        (setf tuatara.defaults::**org-notify-sound-said** nil)))))

(define-test (org notify-alarms-in-debug-log)
  ;; in debug mode an alarm says in the debug log which alarms went, the player and file started for the
  ;; sound and the player's status when it fails; a sound with no player says why none was started
  (with-test-directory (dir)
    (let ((player (merge-pathnames "player" dir))
          (sound (merge-pathnames "chime.oga" dir)))
      (alexandria:write-string-into-file (format nil "#!/bin/sh~%exit 3~%") player)
      (sb-posix:chmod (namestring player) #o755)
      (alexandria:write-string-into-file "" sound)
      (flet ((reports-after (players until)
               (let ((tuatara-user:*org-notify-alarms* (list :bell (namestring sound)))
                     (tuatara.defaults::*org-notify-sound-players* players)
                     (tuatara.command:*editor* nil)
                     (texts '()))
                 (drain-debug-reports)
                 (unwind-protect
                      (progn
                        ;; said already: no message wanted with no editor
                        (setf tuatara.defaults::**org-notify-sound-said** t)
                        (tuatara.runtime:set-debug t)
                        (tuatara.defaults::org-notify-alarm)
                        (loop repeat 500
                              do (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                                       while report
                                       when (eq :alarm (third report))
                                         do (push (fourth report) texts))
                              until (find-if (lambda (text) (search until text)) texts)
                              do (sleep 0.01))
                        (reverse texts))
                   (setf tuatara.defaults::**org-notify-sound-said** nil)
                   (drain-debug-reports)))))
        (let ((texts (reports-after (list (namestring player)) "status 3")))
          (is equal (list "the agenda's alarms went: bell, sound"
                          (format nil "the alarm's sound: ~a started on ~a" (namestring player) (namestring sound))
                          (format nil "the alarm's player ~a ended with status 3 playing ~a"
                                  (namestring player) (namestring sound)))
              texts))
        (is equal (list "the agenda's alarms went: bell, sound" "the alarm's sound not played: no player")
            (reports-after (list "no-such-player") "not played"))))))

(define-test (org notify-tagged-entries)
  ;; entries tagged :notify: told on the desktop: before their time and at it, a date alone
  ;; in the morning, each once, a task done never; by the program, given -- before the title
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* TODO Dentist :notify:~%SCHEDULED: <2026-10-23 Fri 14:00>~%~
                 * Team meeting :notify:~%:PROPERTIES:~%:NOTIFY_BEFORE: 30~%:END:~%<%%(diary-float t 5 4) 10:00>~%~
                 * TODO Pay rent :notify:~%DEADLINE: <2026-10-23 Fri>~%~
                 * DONE Done already :notify:~%SCHEDULED: <2026-10-23 Fri 14:00>~%~
                 * Not tagged~%<2026-10-23 Fri 14:00>~%~
                 * -rf / :notify:~%<2026-10-23 Fri 16:00>~%~
                 * Medication :notify:~%<2026-10-20 Tue 08:00 +1d>~%<2026-10-20 Tue 20:00 +1d>~%~
                 * TODO Tablet :notify:~%SCHEDULED: <2026-10-21 Wed 07:30 ++1d>~%~
                 * TODO Left undone :notify:~%SCHEDULED: <2026-10-21 Wed 07:30>~%"))
    (let ((files (list (namestring path))))
      (flet ((due (h m)
               (let* ((now (encode-universal-time 0 m h 23 10 2026))
                      (tuatara.defaults::*org-now* now))
                 (mapcar (lambda (d) (list (second d) (third d)))
                         (tuatara.defaults::org-notify-due
                          (tuatara.defaults::org-agenda-day (tuatara.defaults::org-today now) :files files :log nil) now)))))
        (clrhash tuatara.defaults::**org-notify-sent**)
        ;; as standard no tag is set: nothing is told
        (is equal '() (due 8 0))
        (let ((tuatara.defaults::*org-notify-before* 10) (tuatara.defaults::*org-notify-day-time* "08:00")
              (tuatara.defaults::*org-notify-tag* "notify"))
          ;; before the morning: nothing
          (is equal '() (due 7 0))
          ;; the morning: the deadline of a date alone; the fourth Friday's meeting 30 minutes before
          ;; the words: when, what kind, and the category, here the file's name
          (true (assoc "Pay rent" (due 8 0) :test #'string=))
          (false (assoc "Pay rent" (due 7 59) :test #'string=))
          (true (uiop:string-prefix-p "Today · Deadline · " (second (assoc "Pay rent" (due 8 0) :test #'string=))))
          (true (uiop:string-prefix-p "10:00, in 25 min" (second (assoc "Team meeting" (due 9 35) :test #'string=))))
          ;; ten minutes before, and at the time, not the one done nor the one not tagged
          (is equal '("Dentist") (mapcar #'first (remove-if-not (lambda (d) (search "14:00" (second d))) (due 13 52))))
          (true (search "in 8 min" (second (assoc "Dentist" (due 13 52) :test #'string=))))
          (true (search "now" (second (assoc "Dentist" (due 14 2) :test #'string=))))
          (false (assoc "Dentist" (due 14 6) :test #'string=))
          ;; a repeating task not ticked off for days is told at its time all the same; one that
          ;; does not repeat, past due, is not
          (true (search "07:30, now" (second (assoc "Tablet" (due 7 31) :test #'string=))))
          (false (assoc "Left undone" (due 7 31) :test #'string=))
          ;; one entry, two times a day, every day: each told
          (true (search "08:00, now" (second (assoc "Medication" (due 8 1) :test #'string=))))
          (let ((first (tuatara.defaults::org-notify-due
                        (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 23) :files files :log nil)
                        (encode-universal-time 0 1 8 23 10 2026))))
            (dolist (d first) (setf (gethash (first d) tuatara.defaults::**org-notify-sent**) t))
            (true (search "20:00, now" (second (assoc "Medication" (due 20 1) :test #'string=)))))
          (clrhash tuatara.defaults::**org-notify-sent**)
          ;; told once: the program run by its thread, a stand-in writing what it was given
          (uiop:with-temporary-file (:pathname out)
            (uiop:with-temporary-file (:pathname program :type "sh")
              (put-program program (format nil "#!/bin/sh~%printf '%s|' \"$@\" >> '~a'~%printf '\\n' >> '~a'~%"
                                           (namestring out) (namestring out)))
              (let ((tuatara.defaults::*notify-program* (namestring program))
                    (snapshot (tuatara.defaults::org-agenda-snapshot files))
                    (now (encode-universal-time 0 0 16 23 10 2026)))
                (clrhash tuatara.defaults::**org-notify-sent**)
                (let ((old (tuatara.buffer:find-buffer "*Notifications*"))) (when old (tuatara.buffer:kill-buffer old)))
                (tuatara.defaults::org-notify-work snapshot now)
                (tuatara.defaults::org-notify-work snapshot (+ now 30))
                (loop repeat 100 until (search "-rf /" (uiop:read-file-string out)) do (sleep 0.05))
                (let ((lines (remove ""
                                     (uiop:split-string (uiop:read-file-string out) :separator '(#\Newline))
                                     :test #'string=)))
                  (is = 1 (length lines) "told once: ~s" lines)
                  (true (uiop:string-prefix-p "--app-name=Tuatara|--|-rf /|16:00, now · " (first lines)) "~s" lines))
                ;; kept in *Notifications*, once, as the agenda's
                (let ((kept (tuatara.buffer:buffer-string (tuatara.defaults::notifications-buffer))))
                  (is = 1 (count-matches "-rf /" kept) "~s" kept)
                  (true (search "  Agenda  -rf / · 16:00, now · " kept) "~s" kept)))
              ;; a program not there: kept in *Notifications* all the same
              (let ((tuatara.defaults::*notify-program* "no-such-notifier-here"))
                (clrhash tuatara.defaults::**org-notify-sent**)
                (let ((old (tuatara.buffer:find-buffer "*Notifications*"))) (when old (tuatara.buffer:kill-buffer old)))
                (tuatara.defaults::org-notify-work (tuatara.defaults::org-agenda-snapshot files)
                                                   (encode-universal-time 0 0 16 23 10 2026))
                (true (search "-rf /" (tuatara.buffer:buffer-string (tuatara.defaults::notifications-buffer)))))))
          (clrhash tuatara.defaults::**org-notify-sent**))))))

(define-test (org schedule-starts-from-its-date)
  ;; the date question of C-c C-s and C-c C-d starts from the date the task has: nothing typed keeps it,
  ;; a day typed alone keeps its time, and C-r with nothing typed opens the repeat menu on its day and time
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026))
        (task (format nil "* TODO Ring Ngaio~%SCHEDULED: <2026-11-29 Sun 18:00> DEADLINE: <2026-12-04 Fri 12:00>~%")))
    (flet ((written (keys) (org-text-after keys task)))
      (is string= task (written "C-c C-s RET RET"))
      (is string= task (written "C-c C-d RET RET"))
      (is string= (format nil "* TODO Ring Ngaio~%SCHEDULED: <2026-11-27 Fri 18:00> DEADLINE: <2026-12-04 Fri 12:00>~%")
          (written "C-c C-s f r i RET RET"))
      (is string= (format nil "* TODO Ring Ngaio~%SCHEDULED: <2026-11-29 Sun 18:00 +1w> ~
                               DEADLINE: <2026-12-04 Fri 12:00>~%")
          (written (format nil "C-c C-s C-r r ~a RET RET" (typed-keys "Weekly")))))))

(define-test (org schedule-a-time-from-now)
  ;; a time from now at the date question, 50m or 1h3m, is written as the timestamp it comes to
  (let ((tuatara.defaults::*org-now* (encode-universal-time 30 37 22 25 11 2026)))
    (is string= (format nil "* Ring Ngaio :reminder:notify:~%SCHEDULED: <2026-11-25 Wed 23:28>~%")
        (org-text-after "C-c C-s 5 0 m RET" (format nil "* Ring Ngaio :reminder:notify:~%")))
    (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-11-25 Wed 23:41>~%")
        (org-text-after "C-c C-s 1 h 3 m RET" (format nil "* TODO Tea~%")))))

(define-test (org date-question-asks-the-time-next)
  ;; a day alone ends the date question; the time is asked next, empty, or with the time the entry has typed in
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026))
        (task (format nil "* TODO Tea~%")))
    (flet ((scheduled (keys) (org-text-after (format nil "C-c C-s ~a" keys) task)))
      (true (tuatara.frontend.fake:fake-frame-showing
             (run-keys "M-x o r g - m o d e RET C-c C-s f r i RET" :text task :width 100 :height 12)
             "Schedule: 2026-11-27 Fri at: "))
      (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-11-27 Fri 14:00>~%") (scheduled "f r i RET 1 4 : 0 0 RET"))
      (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-11-27 Fri 10:00-11:30>~%")
          (scheduled "f r i RET 1 0 : 0 0 - 1 1 : 3 0 RET"))
      (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-11-27 Fri 15:00>~%") (scheduled "f r i RET 3 p m RET"))
      (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-11-27 Fri>~%") (scheduled "f r i RET RET"))
      ;; a day typed with its time is taken whole
      (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-11-27 Fri 09:00>~%") (scheduled "f r i SPC 9 : 0 0 RET")))
    ;; the time it has is there as typed
    (true (tuatara.frontend.fake:fake-frame-showing
           (run-keys "M-x o r g - m o d e RET C-c C-s f r i RET"
                     :text (format nil "* TODO Tea~%SCHEDULED: <2026-11-29 Sun 18:00>~%") :width 100 :height 12)
           "<2026-11-27 Fri 18:00>"))))

(define-test (org time-from-now-on-today-only)
  ;; at the time question 90m is taken on today; on another day it is refused, the reason shown, and asked again
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026))
        (task (format nil "* TODO Tea~%")))
    (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-11-25 Wed 09:30>~%")
        (org-text-after "C-c C-s t o d a y RET 9 0 m RET" task))
    (true (tuatara.frontend.fake:fake-frame-showing
           (run-keys "M-x o r g - m o d e RET C-c C-s t o m o r r o w RET 9 0 m" :text task :width 120 :height 12)
           "for today only"))
    (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-11-26 Thu 14:00>~%")
        (org-text-after "C-c C-s t o m o r r o w RET 9 0 m RET 1 4 : 0 0 RET" task))))

(define-test (org time-question-begins-with-the-entrys-time)
  ;; the entry's time is in the time question as typed: RET keeps it, erased the day is left alone
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026))
        (task (format nil "* TODO Tea~%SCHEDULED: <2026-11-29 Sun 18:00>~%")))
    (true (tuatara.frontend.fake:fake-frame-showing
           (run-keys "M-x o r g - m o d e RET C-c C-s f r i RET" :text task :width 100 :height 12)
           "Schedule: 2026-11-27 Fri at: 18:00"))
    (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-11-27 Fri 18:00>~%")
        (org-text-after "C-c C-s f r i RET RET" task))
    (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-11-27 Fri>~%")
        (org-text-after "C-c C-s f r i RET DEL DEL DEL DEL DEL RET" task))))

(define-test (org refused-time-keeps-its-reason)
  ;; a time from now refused on another day: the time asked again, the reason still beside it
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026))
        (beside nil))
    (run-keys (list "M-x o r g - m o d e RET C-c C-s t o m o r r o w RET 9 0 m RET"
                    (lambda ()
                      (let ((question (tuatara.buffer:find-buffer "*Question*")))
                        (setf beside (and question (tuatara.buffer:buffer-string question)))))
                    "C-g")
              :text (format nil "* TODO Tea~%") :width 120 :height 24)
    (true (search "for today only" (or beside "")) "~s" beside)))

(define-test (org refused-time-reason-goes-once-typed)
  ;; the reason for a refused time is beside the question until something is typed, and stays gone after
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026))
        (seen '()))
    (flet ((look () (push (first (question-details-faces)) seen)))
      (run-keys (list "M-x o r g - m o d e RET C-c C-s t o m o r r o w RET 9 0 m RET" #'look "1" #'look "DEL" #'look
                      "C-g")
                :text (format nil "* TODO Tea~%") :width 120 :height 24))
    (destructuring-bind (refused typed erased) (reverse seen)
      (true (search "for today only" refused) "~s" refused)
      (false (search "for today only" typed) "~s" typed)
      (false (search "for today only" erased) "~s" erased)
      (true (search "14:00, 10:00-11:30" typed) "~s" typed))))

(define-test (org date-question-details-key-as-key)
  ;; the repeat menu's key named beside the date question shows as a key
  (let ((seen nil))
    (run-keys (list "M-x o r g - m o d e RET C-c C-s" (lambda () (setf seen (question-details-faces))) "C-g")
              :text (format nil "* TODO Tea~%") :width 120 :height 24)
    (let ((at (search "C-r opens" (first seen))))
      (true at "~s" seen)
      (true (find (list at (+ at 3) :help-key-binding) (second seen) :test #'equal) "~s" seen))))

(define-test (org typed-date-from-a-calendar-key)
  ;; a date typed at the day question is typed, whatever calendar key its first letter is; the keys alone still work
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026))
        (tuatara-user:*org-read-date-in-calendar* t)
        (task (format nil "* TODO Tea~%")))
    (flet ((asked (keys)
             (multiple-value-bind (f editor)
                 (run-keys (format nil "M-x o r g - m o d e RET C-c C-s ~a" keys) :text task :width 120 :height 24)
               (values (session-text editor) f))))
      (loop for (typed day) in '(("mon" "2026-11-30 Mon") ("wed" "2026-12-02 Wed") ("jul 4" "2027-07-04 Sun")
                                 ("may 1" "2027-05-01 Sat"))
            do (is string= (format nil "* TODO Tea~%SCHEDULED: <~a>~%" day)
                   (asked (format nil "~a RET RET" (typed-keys typed))) "~a" typed))
      (true (tuatara.frontend.fake:fake-frame-showing (nth-value 1 (asked (typed-keys "last"))) "Schedule: last"))
      ;; the calendar's keys: a week on, marked, taken; a day on
      (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-12-02 Wed>~%") (asked "j m RET RET"))
      (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-11-26 Thu>~%") (asked "l RET RET")))))

(define-test (org calendar-letters-apart-stay-keys)
  ;; calendar letters with another key between them stay calendar keys, never a word begun at the prompt
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026))
        (tuatara-user:*org-read-date-in-calendar* t))
    (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-12-02 Wed>~%")
        (session-text (nth-value 1 (run-keys "M-x o r g - m o d e RET C-c C-s j <f12> u RET RET"
                                             :text (format nil "* TODO Tea~%") :width 120 :height 24))))))

(define-test (org date-word-start-makes-nothing)
  ;; reading whether letters begin a word of the date question makes no garbage
  (true (tuatara.defaults::org-date-word-start-p "ju"))
  (false (tuatara.defaults::org-date-word-start-p "jj"))
  (is = 0 (tuatara.bench::least-garbage (lambda () (tuatara.defaults::org-date-word-start-p "ju")) :times 100)))

(define-test (org several-days-one-time)
  ;; several days typed at the date question: one time question, its time given to every day
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026)))
    (is string= "<2026-11-27 Fri 09:00> <2026-11-30 Mon 09:00>Meeting"
        (org-text-after (format nil "C-c . ~a RET 0 9 : 0 0 RET" (typed-keys "2026-11-27, 2026-11-30")) "Meeting"))))

(define-test (org repeat-menu-from-the-time-question)
  ;; C-r at the time question opens the repeat menu on the day chosen and the time typed
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026))
        (task (format nil "* TODO Tea~%")))
    (true (tuatara.frontend.fake:fake-frame-showing
           (run-keys "M-x o r g - m o d e RET C-c C-s f r i RET" :text task :width 120 :height 24)
           "C-r opens the menu of a repeat"))
    (is string= (format nil "* TODO Tea~%SCHEDULED: <2026-11-27 Fri 14:00 +1w>~%")
        (org-text-after (format nil "C-c C-s f r i RET 1 4 : 0 0 C-r r ~a RET RET" (typed-keys "Weekly")) task))))

(define-test (org reminder-schedule-takes-its-time)
  ;; a reminder has one time: scheduling it starts from the time in its text, which goes into SCHEDULED:
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026))
        (reminder (format nil "* Call the plumber :reminder:notify:~%<2026-11-25 Wed 18:00>~%Before the week starts.~%")))
    (flet ((written (keys) (org-text-after keys reminder)))
      (is string= (format nil "* Call the plumber :reminder:notify:~%SCHEDULED: <2026-11-29 Sun 18:00>~%~
                               Before the week starts.~%")
          (written "C-c C-s s u n RET RET"))
      (is string= (format nil "* Call the plumber :reminder:notify:~%SCHEDULED: <2026-11-29 Sun 18:00 +1w>~%~
                               Before the week starts.~%")
          (written (format nil "C-c C-s s u n C-r r ~a RET RET" (typed-keys "Weekly")))))
    ;; a task keeps the time in its text: an event's time is not when it is planned
    (is string= (format nil "* TODO Slides~%SCHEDULED: <2026-11-27 Fri>~%<2026-11-30 Mon 14:00>~%")
        (org-text-after "C-c C-s f r i RET RET" (format nil "* TODO Slides~%<2026-11-30 Mon 14:00>~%")))))

(define-test (org reminder-schedule-moves-one-stamp)
  ;; scheduling a reminder takes out of its text only the timestamp that goes into SCHEDULED:, a range as one,
  ;; and when it is scheduled already nothing in its text is taken out
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026)))
    (is string= (format nil "* Multi :reminder:~%SCHEDULED: <2026-11-29 Sun 18:00>~%~
                             and <2026-12-01 Tue 09:00> and <2026-11-25 Wed>--<2026-11-27 Fri>~%")
        (org-text-after "C-c C-s s u n RET RET"
                        (format nil "* Multi :reminder:~%<2026-11-25 Wed 18:00> and <2026-12-01 Tue 09:00> ~
                                     and <2026-11-25 Wed>--<2026-11-27 Fri>~%")))
    (is string= (format nil "* Stay :reminder:~%SCHEDULED: <2026-11-29 Sun 18:00>~%Away until then.~%")
        (org-text-after "C-c C-s s u n RET RET"
                        (format nil "* Stay :reminder:~%<2026-11-28 Sat 18:00>--<2026-11-30 Mon 18:00>~%~
                                     Away until then.~%")))
    (is string= (format nil "* Again :reminder:~%SCHEDULED: <2026-11-29 Sun 18:00>~%Ring after <2026-12-01 Tue>.~%")
        (org-text-after "C-c C-s s u n RET RET"
                        (format nil "* Again :reminder:~%SCHEDULED: <2026-11-26 Thu 18:00>~%~
                                     Ring after <2026-12-01 Tue>.~%")))))

(define-test (org event-not-scheduled)
  ;; C-c C-s on an event, an entry with no TODO keyword whose text holds its time, says to change that time
  (let* ((event (format nil "* Team meeting~%<2026-11-30 Mon 14:00>~%"))
         (f (run-keys "M-x o r g - m o d e RET C-c C-s" :text event :width 120 :height 12)))
    (true (tuatara.frontend.fake:fake-frame-showing f "An event, at <2026-11-30 Mon 14:00>: C-c . on that time")
          "~{~a~%~}" (loop for row below 12 collect (tuatara.frontend.fake:fake-screen-line f row)))
    (is string= event (org-text-after "C-c C-s" event))))

(define-test (org repeat-menu)
  ;; C-r at the date prompt: the menu of a repeat, started from what was typed, RET writing
  ;; it where the prompt would have; what it comes to under it
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 12 23 10 2026)))
    ;; each date prompt that takes repeats names the key of the menu, in the calendar or not
    (dolist (in-calendar '(t nil))
      (let ((tuatara-user:*org-read-date-in-calendar* in-calendar))
        (loop for (keys prompt) in '(("C-c C-s" "Schedule: ") ("C-c C-d" "Deadline: ")
                                     ("C-c ." "Date: ") ("C-c !" "Inactive date: "))
              do (let ((f (run-keys (format nil "M-x o r g - m o d e RET ~a" keys)
                                    :text (format nil "* TODO Thing~%") :width 120 :height 24)))
                   (true (tuatara.frontend.fake:fake-frame-showing f prompt) "~a ~a" keys in-calendar)
                   (true (tuatara.frontend.fake:fake-frame-showing f "C-r opens the menu of a repeat")
                         "~a ~a" keys in-calendar)))))
    (flet ((written (keys) (org-text-after keys (format nil "* TODO Thing~%"))))
      (is string= (format nil "* TODO Thing~%SCHEDULED: <2026-10-23 Fri +1w>~%")
          (written (format nil "C-c C-s C-r r ~a RET RET" (typed-keys "Weekly"))))
      ;; days of the week switched on, after six times: its sixth day the end
      (is string= (format nil "* TODO Thing~%SCHEDULED: <%%(and (diary-block 10 23 2026 11 4 2026) (memq (calendar-day-of-week date) '(1 3 5)))>~%")
          (written (format nil
                           "C-c C-s C-r r ~a RET 1 3 5 e ~a RET ~a RET RET"
                           (typed-keys "Weekly")
                           (typed-keys "After")
                           (typed-keys "6"))))
      ;; started from a day and time typed; every two weeks on two days
      (is string=
          (format nil
                  "* TODO Thing~%SCHEDULED: <%%(or (diary-cyclic 14 11 2 2026) (diary-cyclic 14 11 4 2026)) 18:00>~%")
          (written (format nil
                           "C-c C-s ~a C-r r ~a RET n ~a RET 1 3 RET"
                           (typed-keys "nov 2 18:00")
                           (typed-keys "Weekly")
                           (typed-keys "2"))))
      ;; the choices named from the start: the last Friday, until a day
      (is string=
          (format nil "* TODO Thing~%SCHEDULED: <%%(and (diary-block 10 30 2026 10 31 2027) (diary-float t 5 -1))>~%")
          (written (format nil
                           "C-c C-s ~a C-r r ~a RET e ~a RET ~a RET RET"
                           (typed-keys "oct 30")
                           (typed-keys "last")
                           (typed-keys "On a")
                           (typed-keys "2027-10-31"))))
      (is string= (format nil "* TODO Thing~%SCHEDULED: <2026-10-23 Fri 08:00 +1d>~%")
          (written (format nil "C-c C-s C-r t ~a RET r ~a RET RET" (typed-keys "08:00") (typed-keys "Daily"))))
      ;; one that cannot be written says why and keeps the menu open, what was set kept
      (is string= (format nil "* TODO Thing~%SCHEDULED: <2026-10-23 Fri 08:00 +1d>~%")
          (written (format nil "C-c C-s C-r t ~a RET r ~a RET RET t C-a C-k ~a RET RET"
                           (typed-keys "zz") (typed-keys "Daily") (typed-keys "08:00"))))
      ;; custom: every so many of a unit, a week's days switched on, ending after so many or on a day
      (is string= (format nil "* TODO Thing~%SCHEDULED: <2026-10-23 Fri +3d>~%")
          (written (format nil
                           "C-c C-s C-r r ~a RET n ~a RET ~a RET RET"
                           (typed-keys "Custom")
                           (typed-keys "3")
                           (typed-keys "day"))))
      (is string= (format nil "* TODO Thing~%SCHEDULED: <%%(and (diary-block 10 23 2026 11 12 2026) (or (diary-cyclic 14 10 26 2026) (diary-cyclic 14 10 29 2026)))>~%")
          (written (format nil "C-c C-s C-r r ~a RET n ~a RET ~a RET 1 4 e ~a RET ~a RET RET"
                           (typed-keys "Custom")
                           (typed-keys "2")
                           (typed-keys "week")
                           (typed-keys "After")
                           (typed-keys "4"))))
      (is string= (format nil "* TODO Thing~%SCHEDULED: <%%(and (diary-block 10 23 2026 4 30 2027) (diary-date '(2 4 6 8 10 12) 23 t))>~%")
          (written (format nil "C-c C-s C-r r ~a RET n ~a RET ~a RET e ~a RET ~a RET RET"
                           (typed-keys "Custom")
                           (typed-keys "2")
                           (typed-keys "month")
                           (typed-keys "On a")
                           (typed-keys "2027-04-30"))))
      ;; every 2 days on weekdays only, until a day: the weekend's days dropped
      (is string= (format nil "* TODO Thing~%SCHEDULED: <%%(and (diary-block 10 26 2026 1 4 2027) (diary-cyclic 2 10 26 2026) (memq (calendar-day-of-week date) '(1 2 3 4 5)))>~%")
          (written (format nil "C-c C-s ~a C-r r ~a RET n ~a RET ~a RET 1 2 3 4 5 e ~a RET ~a RET RET"
                           (typed-keys "2026-10-26") (typed-keys "Custom") (typed-keys "2") (typed-keys "day")
                           (typed-keys "On a") (typed-keys "2027-01-04"))))
      ;; a key not in the menu keeps it open; C-g asks once something is set, and stays on no
      (is string= (format nil "* TODO Thing~%SCHEDULED: <2026-10-23 Fri +1d>~%")
          (written (format nil "C-c C-s C-r r ~a RET x C-x RET" (typed-keys "Daily"))))
      (is string= (format nil "* TODO Thing~%SCHEDULED: <2026-10-23 Fri +1d>~%")
          (written (format nil "C-c C-s C-r r ~a RET C-g n RET" (typed-keys "Daily"))))
      (is string=
          (format nil "* TODO Thing~%")
          (written (format nil "C-c C-s C-r r ~a RET C-g y" (typed-keys "Daily"))))
      ;; C-g leaves it at once when nothing was set, nothing written
      (is string= (format nil "* TODO Thing~%") (written "C-c C-s C-r C-g")))
    (flet ((summary (&rest arguments) (tuatara.defaults::repeat-summary arguments)))
      (is equal '("Every 2 weeks on Monday and Wednesday, 18:00, from Mon 2 Nov 2026"
                  "Writes  <%%(or (diary-cyclic 14 11 2 2026) (diary-cyclic 14 11 4 2026)) 18:00>"
                  "Next    Mon 2 Nov · Wed 4 Nov · Mon 16 Nov · Wed 18 Nov · Mon 30 Nov")
          (summary "start=2026-11-02" "time=18:00" "repeats=weekly" "every=2" "mon" "wed"))
      (is equal "Every 2 weeks on Monday and Thursday, 4 times"
          (first (summary "start=2026-10-23" "repeats=custom" "every=2 weeks" "mon" "thu" "ends=4x")))
      (is equal '("Every 2 days, only on weekdays, until Mon 4 Jan 2027"
                  "Writes  <%%(and (diary-block 10 26 2026 1 4 2027) (diary-cyclic 2 10 26 2026) (memq (calendar-day-of-week date) '(1 2 3 4 5)))>"
                  "Next    Mon 26 Oct · Wed 28 Oct · Fri 30 Oct · Tue 3 Nov · Thu 5 Nov")
          (summary "start=2026-10-26" "repeats=custom" "every=2 days" "mon" "tue" "wed" "thu" "fri" "ends=2027-01-04"))
      (is equal "Every 3 days, only on Monday and Friday, from Fri 23 Oct 2026"
          (first (summary "start=2026-10-23" "repeats=daily" "every=3" "mon" "fri")))
      (is equal "Every year on 23 October, from Fri 23 Oct 2026"
          (first (summary "start=2026-10-23" "repeats=custom" "every=1 year")))
      (is equal "Every 3 months on the fourth Friday, from Fri 23 Oct 2026"
          (first (summary "start=2026-10-23" "repeats=monthly-nth" "every=3")))
      (is equal "Next    Fri 23 Oct · Mon 23 Oct 2028 · Wed 23 Oct 2030 · Sat 23 Oct 2032"
          (third (summary "start=2026-10-23" "repeats=yearly" "every=2" "ends=2032-12-31")))
      ;; what cannot be written says why
      (is equal '("Cannot be written: Every 5 months cannot be given an end: only every 1, 2, 3, 4, 6 or 12 months can")
          (summary "start=2026-10-23" "repeats=monthly-day" "every=5" "ends=2027-10-31"))
      ;; a repeat whose times may lie further apart than a date by rule is looked ahead is refused, not written
      (true (search "4,200 days apart" (first (summary "start=2026-11-30" "repeats=daily" "every=600" "mon"))))
      (is equal '("Cannot be written: It ends before it starts")
          (summary "start=2026-10-23" "repeats=daily" "ends=2026-10-01")))
    ;; the choices named from the day it starts on
    (is equal '("Does not repeat" "Daily" "Every weekday, Monday to Friday" "Weekly on Friday" "Monthly on day 30"
                "Monthly on the last Friday" "Yearly on 30 October" "Custom: every so many days, weeks, months or years")
        (mapcar #'second (tuatara.defaults::repeat-kinds (tuatara.dates:day-number 2026 10 30))))
    ;; one space before a day of one figure
    (true (find "Yearly on 5 October" (tuatara.defaults::repeat-kinds (tuatara.dates:day-number 2026 10 5))
                :key #'second :test #'string=))))

(define-test (org c-c-hints-line-up)
  ;; C-c on a heading: what acts on it under its title, the rest under it, the columns at the
  ;; same places in both (a key may stand in a different column of each group, as the groups
  ;; are of different lengths); the prefixes under it named
  (let* ((f (run-keys-in-turns (list "M-x o r g - m o d e RET C-c" "")
                               :text (format nil "* TODO Thing~%")
                               :width 110
                               :height 30))
         (rows (loop for i below 30 collect (tuatara.frontend.fake:fake-screen-line f i)))
         (deadline (find-if (lambda (row) (search "C-d org-deadline" row)) rows))
         (formula (find-if (lambda (row) (search "= org-table-eval-formula" row)) rows)))
    (true (and deadline formula))
    ;; the two keys may stand in different columns, the groups being of different lengths, but
    ;; every column starts at a multiple of one width: the first cell start after a gap
    (let* ((hints (member-if (lambda (row) (search "heading at point" row)) rows))
           (width (loop for row in hints
                        for gap = (cl-ppcre:scan "(?<=\\S)  +(?=\\S)" row)
                        for cell = (and gap (position #\Space row :start gap :test-not #'char=))
                        when cell minimize cell)))
      (true width)
      (dolist (start (list (search "C-d org-deadline" deadline) (search "= org-table-eval-formula" formula)))
        (is = 0 (mod start width))))
    (true (find-if (lambda (row) (search "C-x +clock, blocks and more" row)) rows))
    (true (find-if (lambda (row) (search "C-v +code files" row)) rows))))

(define-test (org rules-worked-out-once-per-agenda)
  ;; a task by rule: when it is open is worked out once for an agenda of many days, not each day
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* TODO Meeting~%SCHEDULED: <%%(diary-float t 1 1) 10:00>~%~
                 * TODO Review~%DEADLINE: <%%(diary-float '(1 4 7 10) 5 -1)>~%~
                 * TODO Water~%SCHEDULED: <%%(diary-cyclic 3 2026 10 1)>~%"))
    (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 12 22 10 2026))
          (files (list (namestring path)))
          (calls 0))
      (sb-int:encapsulate 'tuatara.defaults::org-rule-next 'counted
                          (lambda (f &rest arguments) (incf calls) (apply f arguments)))
      (unwind-protect
           (let ((rows (org-agenda-test-rows (tuatara.defaults::org-agenda-span (tuatara.dates:day-number 2026 10 1) 60
                                                                                :files files :log nil))))
             (is equal '("2026-10-05" "scheduled" "Scheduled:" 1000 "TODO" "Meeting")
                 (subseq (find "Meeting" rows :key #'sixth :test #'string=) 0 6))
             (true (find "Review" rows :key #'sixth :test #'string=))
             (true (<= calls 3) "~d calls for 3 rules over 60 days" calls))
        (sb-int:unencapsulate 'tuatara.defaults::org-rule-next 'counted)))))

(define-test (org rules-read-without-garbage)
  ;; a plain timestamp is no rule, seen at once; a rule's pattern is made once, not at each read
  (is = 0 (tuatara.bench::least-garbage (lambda () (tuatara.defaults::org-read-rule "<2026-10-05 Mon 09:00>"))))
  (let ((consed (tuatara.bench::least-garbage (lambda () (tuatara.defaults::org-read-rule "<%%(diary-float t 1 1) 10:00>")))))
    (true (< consed 4000) "~d bytes to read a rule" consed)))

(define-test (org agenda-times-of-day-read-one-way)
  ;; the agenda, timestamps and rules read a time of day as a date question does
  (is equal '(1530 "3:30pm" nil) (multiple-value-list (tuatara.defaults::org-time-of-day "Call 3:30pm")))
  (is equal
      '(930 "9:30-10:00" 1000)
      (multiple-value-list (tuatara.defaults::org-time-of-day "<2026-10-05 Mon 9:30-10:00>")))
  (false (tuatara.defaults::org-time-of-day "25:00"))
  (false (tuatara.defaults::org-time-of-day "13pm"))
  (false (tuatara.defaults::org-read-rule "<%%(diary-float t 1 1) 10:00-25:00>"))
  (false (tuatara.defaults::org-read-ts "<2026-10-05 Mon 25:00>"))
  (is string=
      "<2026-10-05 Mon 22:00-24:00>"
      (tuatara.defaults::org-ts-text (tuatara.defaults::org-read-ts "<2026-10-05 Mon 22:00-24:00>")))
  ;; a title's time in the afternoon sorts after a morning's
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* Call 3:30pm~%<2026-10-05 Mon>~%* Standup~%<2026-10-05 Mon 09:00>~%"))
    (is equal '(("Standup" 900) ("Call" 1530))
        (mapcar (lambda (row) (list (sixth row) (fourth row)))
                (org-agenda-test-rows (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 5)
                                                                        :files (list (namestring path)) :log nil))))))

(define-test (org words-and-menu-write-repeats-alike)
  ;; a repeat in words with an end is written as the repeat menu writes it
  (let* ((now (encode-universal-time 0 0 12 23 10 2026))
         (tuatara.defaults::*org-now* now))
    (flet ((words (input) (let ((v (tuatara.defaults::org-words-repeat input now)))
                            (if (stringp v) v (and v (tuatara.defaults::org-ts-text v)))))
           (menu (&rest arguments) (let ((v (tuatara.defaults::repeat-value arguments)))
                                     (if (stringp v) v (and v (tuatara.defaults::org-ts-text v))))))
      (is equal "<%%(and (diary-block 11 5 2026 3 1 2027) (diary-date '(1 3 5 7 9 11) 5 t))>"
          (words "every 2 months from 2026-11-05 until 2027-03-01"))
      (is equal (menu "start=2026-11-05" "repeats=monthly-day" "every=2" "ends=2027-03-01")
          (words "every 2 months from 2026-11-05 until 2027-03-01"))
      (is equal (menu "start=2026-11-02" "time=10:00" "repeats=monthly-nth" "ends=2026-12-31")
          (words "first monday every month from 2026-11-01 to 2026-12-31 10:00"))
      (is equal (menu "start=2026-10-23" "repeats=weekly" "mon" "ends=2026-12-21") (words "every monday until dec 21"))
      ;; a weekly repeat on one day from a day before it: a repeater from that day, in words or the menu
      (is equal "<2026-10-26 Mon +1w>" (menu "start=2026-10-23" "repeats=weekly" "mon"))
      (is equal "<2026-10-26 Mon +1w>" (words "every monday")))))

;; a repeat given a number of times comes that many times, when its day is one not every month or year has, and when
;; its days are years apart; every so many is any number
(define-test (org repeat-menu-comes-as-often-as-asked)
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 12 23 10 2026)))
    (flet ((days (count &rest arguments)
             (let ((value (tuatara.defaults::repeat-value (list* (format nil "ends=~dx" count) arguments)))
                   (start (tuatara.defaults::repeat-start arguments)))
               (and value
                    (mapcar (lambda (day) (tuatara.dates:format-day "%F" day))
                            (tuatara.defaults::repeat-days value start 99 (+ start 36525)))))))
      (is equal '("2027-01-31" "2027-03-31" "2027-05-31" "2027-07-31")
          (days 4 "start=2027-01-31" "repeats=monthly-day"))
      (is equal '("2028-02-29" "2032-02-29" "2036-02-29") (days 3 "start=2028-02-29" "repeats=yearly"))
      (is equal '("2026-11-02" "2036-11-02" "2046-11-02") (days 3 "start=2026-11-02" "repeats=yearly" "every=10"))
      (is equal '("2026-11-02" "2026-11-04" "2026-11-06") (days 3 "start=2026-11-02" "repeats=daily" "every=2"))
      (is equal "It does not come 200 times in a hundred years"
          (nth-value 1 (tuatara.defaults::repeat-value '("start=2026-11-02" "repeats=yearly" "ends=200x"))))))
  (is = 1000 (tuatara.defaults::repeat-every '("every=1000")))
  (is = 1000 (tuatara.defaults::repeat-every '("repeats=custom" "every=1000 weeks")))
  (is string= "week" (tuatara.defaults::repeat-unit '("repeats=custom" "every=1000 weeks"))))

(define-test (org repeat-days-long-after-the-start)
  ;; the days to come of a repeat that began long ago: found at once, not stepped to
  (let* ((today (tuatara.dates:day-number 2026 10 23))
         (daily (tuatara.defaults::org-read-ts "<2025-01-01 Wed +1d>"))
         (monthly (tuatara.defaults::org-read-ts "<2026-01-31 Sat +1m>")))
    (is equal (loop for k below 5 collect (+ today k)) (tuatara.defaults::repeat-days daily today 5))
    (is equal (mapcar (lambda (m) (tuatara.dates:day-number 2026 m 31)) '(10 11 12 13))
        (tuatara.defaults::repeat-days monthly today 4))
    (is equal (list (tuatara.dates:day-number 2025 1 1)) (tuatara.defaults::repeat-days daily 0 1))))

(define-test (org rule-days-found-by-year-and-month)
  ;; a rule's next and last days, looked for by year or month, are those a walk day by day finds
  (let ((rules (mapcar #'tuatara.defaults::org-read-rule
                       '("<%%(diary-anniversary 2 29 2000)>" "<%%(diary-anniversary 10 23)>" "<%%(diary-date 12 25 t)>"
                         "<%%(diary-date t 31 t)>" "<%%(diary-date '(1 4) 30 '(2027 2029))>" "<%%(diary-date 2 29 t)>"
                         "<%%(diary-float t 1 1)>" "<%%(diary-float '(1 4 7 10) 5 -1)>" "<%%(diary-float t 2 5)>"
                         "<%%(diary-float 2 0 5)>" "<%%(diary-float t 1 1 8)>" "<%%(diary-date 2026 t t)>"
                         "<%%(and (diary-block 11 1 2026 3 1 2027) (diary-date t 1 t))>")))
        (reach tuatara.defaults::*org-rule-reach*))
    (flet ((walk (rule day by)
             (multiple-value-bind (first last) (tuatara.defaults::org-rule-span rule)
               (if (= by 1)
                   (loop for k from (max day (or first day)) to (min (+ day reach) (or last (+ day reach)))
                         when (tuatara.defaults::org-rule-matches-p rule k) return k)
                   (loop for k downfrom (min day (or last day)) to (max (- day reach) (or first (- day reach)))
                         when (tuatara.defaults::org-rule-matches-p rule k) return k)))))
      (dolist (rule rules)
        (true rule)
        (loop for day from (tuatara.dates:day-number 2023 12 20) to (tuatara.dates:day-number 2032 3 10) by 37
              do (is eql (walk rule day 1) (tuatara.defaults::org-rule-next rule day) "next of ~a from ~d" rule day)
                 (is eql
                     (walk rule day -1)
                     (tuatara.defaults::org-rule-previous rule day) "last of ~a from ~d" rule day))))
    ;; a day that comes once in eight years found in few looks
    (let ((leap (tuatara.defaults::org-read-rule "<%%(diary-anniversary 2 29 2000)>")) (looks 0))
      (sb-int:encapsulate 'tuatara.defaults::org-rule-matches-p 'counted
                          (lambda (f &rest arguments) (incf looks) (apply f arguments)))
      (unwind-protect (tuatara.defaults::org-rule-next leap (tuatara.dates:day-number 2097 3 1))
        (sb-int:unencapsulate 'tuatara.defaults::org-rule-matches-p 'counted))
      (true (< looks 20) "~d looks" looks))))

(define-test (org agenda-line-kinds-agree)
  ;; every kind of line the agenda makes is one of those named, and a kind not named is refused
  (let* ((directory (asdf:system-relative-pathname :tuatara "test/org/agenda/"))
         (files (list (namestring (merge-pathnames "tasks.org" directory))
                      (namestring (merge-pathnames "notes.org" directory))))
         (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
         (items (append (tuatara.defaults::org-agenda-span (tuatara.dates:day-number 2026 9 20) 20 :files files :log t)
                        (tuatara.defaults::org-agenda-todo-list :files files)
                        (tuatara.defaults::org-agenda-match "work" :files files)))
         (kinds (remove-duplicates (mapcar #'tuatara.defaults::org-item-type items) :test #'string=)))
    (true (>= (length kinds) 9) "~s" kinds)
    (dolist (kind kinds)
      (true (member kind tuatara.defaults::*org-agenda-item-types* :test #'string=) "~s named" kind)))
  (fail (macroexpand-1 '(tuatara.defaults::org-item-type-in item "sheduled"))))

(define-test (org last-repeat-read-from-the-drawer)
  ;; when a task by rule was last done for is its property's, not a line like it in its text
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 2 11 2026))
        (tuatara-user:*org-standard-todo-keywords* '(("TODO") . ("DONE"))))
    (true (search ":LAST_REPEAT: [2026-11-02 Mon 10:00]"
                  (org-text-after "C-c C-t" (format nil "* TODO Team meeting~%SCHEDULED: <%%(diary-float t 1 1) 10:00>~%#+begin_example~%:LAST_REPEAT: [2027-01-04 Mon]~%#+end_example~%"))))
    (true (search ":LAST_REPEAT: [2026-12-07 Mon 10:00]"
                  (org-text-after "C-c C-t" (format nil "* TODO Team meeting~%SCHEDULED: <%%(diary-float t 1 1) 10:00>~%:PROPERTIES:~%:LAST_REPEAT: [2026-11-02 Mon 10:00]~%:END:~%"))))))

(define-test (org timestamps-written-one-way)
  ;; a timestamp of a time or a day, any year, with its time or without, written one way
  (let ((time (encode-universal-time 0 30 17 1 10 2026)) (day (tuatara.dates:day-number 2026 10 1)))
    (is string= "[2026-10-01 Thu 17:30]" (tuatara.defaults::org-timestamp-text time))
    (is string= "<2026-10-01 Thu 17:30>" (tuatara.defaults::org-timestamp-text time :active t))
    (is string= "[2026-10-01 Thu]" (tuatara.defaults::org-timestamp-text time :clock nil))
    (is string= "<2026-10-01 Thu>" (tuatara.defaults::org-timestamp-text time :active t :clock nil))
    (is string= "[2026-10-01 Thu]" (tuatara.defaults::org-day-timestamp-text day))
    (is string= "[2026-10-01 Thu 09:05]" (tuatara.defaults::org-day-timestamp-text day :hour 9 :minute 5))
    (is string= "[1899-12-31 Sun]" (tuatara.defaults::org-day-timestamp-text -1))))

(define-test (org agenda-times-from-timestamps-read)
  ;; the times, ranges and warnings of timestamps are those read with them, not looked for again in their text
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* TODO Call~%DEADLINE: <2026-10-07 Wed 15:30 -3d>~%* Meet~%<2026-10-05 Mon 9:30-10:00>~%* Standup~%<%%(diary-cyclic 1 2026 10 1) 08:15>~%"))
    (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 12 5 10 2026)) (looks 0))
      (sb-int:encapsulate 'tuatara.dates:find-time-range 'counted
                          (lambda (f &rest arguments) (incf looks) (apply f arguments)))
      (unwind-protect
           (let ((rows (org-agenda-test-rows (tuatara.defaults::org-agenda-span (tuatara.dates:day-number 2026 10 5) 3
                                                                                :files (list (namestring path))
                                                                                :log nil))))
             (is equal '(("2026-10-05" 815 "Standup") ("2026-10-05" 930 "Meet") ("2026-10-05" nil "Call")
                         ("2026-10-06" 815 "Standup") ("2026-10-07" 815 "Standup") ("2026-10-07" 1530 "Call"))
                 (mapcar (lambda (row) (list (first row) (fourth row) (sixth row))) rows)))
        (sb-int:unencapsulate 'tuatara.dates:find-time-range 'counted))
      (is = 0 looks))))

(define-test (org entry-text-read-in-one-look)
  ;; an entry's ranges, timestamps and rules taken in one look along each line, its lines not copied
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede)
      (format o "* Many~%")
      (dotimes (i 1000)
        (format o
                "Met <2026-10-05 Mon>--<2026-10-07 Wed> then <2026-10-~2,'0d Thu 10:00> and <%%(diary-float t 1 1)>~%"
                (1+ (mod i 28)))))
    (let* ((tuatara.defaults::*org-agenda-ts-memo* (make-hash-table :test 'equal))
           (entry (first (tuatara.defaults::org-agenda-entries (namestring path)))))
      (tuatara.defaults::agenda-entry-read-text entry)
      (is = 2000 (length (tuatara.defaults::agenda-entry-stamps entry)))
      (is equal '("<2026-10-05 Mon>" "<2026-10-07 Wed>") (first (tuatara.defaults::agenda-entry-ranges entry)))
      (is = 1000 (length (tuatara.defaults::agenda-entry-ranges entry)))
      (let ((per-line (floor (tuatara.bench::least-garbage (lambda () (tuatara.defaults::agenda-entry-read-text entry))) 1000)))
        (true (< per-line 1700) "~d bytes a line" per-line)))))

(define-test (org keywords-and-properties-found-without-patterns-made)
  ;; a file's keyword, a drawer's property and a clock table's span read without a pattern made for each
  (let ((text (format nil "Some text~%  #+title:   A title  ~%#+FILETAGS:~%#+CATEGORYX: no~%#+category: work~%")))
    (is string= "A title" (tuatara.defaults::org-file-keyword text "TITLE"))
    (false (tuatara.defaults::org-file-keyword text "FILETAGS"))
    (is string= "work" (tuatara.defaults::org-file-keyword text "CATEGORY"))
    (false (tuatara.defaults::org-file-keyword text "ARCHIVE"))
    (true (< (tuatara.bench::least-garbage (lambda () (tuatara.defaults::org-file-keyword text "CATEGORY"))) 400)))
  (let ((lines (list "SCHEDULED: <2026-10-05 Mon>" ":PROPERTIES:" ":ID: x"
                     "  :last_repeat: [2026-10-01 Thu]" ":END:" "Body")))
    (is equal
        (list "SCHEDULED: <2026-10-05 Mon>" ":PROPERTIES:" ":ID: x" ":LAST_REPEAT: [2026-10-05 Mon]" ":END:" "Body")
        (tuatara.defaults::org-entry-lines-with lines "LAST_REPEAT" "[2026-10-05 Mon]"))
    (true (< (tuatara.bench::least-garbage (lambda () (tuatara.defaults::org-entry-lines-with lines "LAST_REPEAT" "[2026-10-05 Mon]"))) 3000)))
  (let ((now (encode-universal-time 0 0 12 23 10 2026)))
    (is equal (list (tuatara.dates:day-universal-time (tuatara.dates:day-number 2026 10 21)))
        (subseq (multiple-value-list (tuatara.defaults::clocktable-block "today-2" now)) 0 1))
    (false (tuatara.defaults::clocktable-block "today-x" now))
    (true (< (tuatara.bench::least-garbage (lambda () (tuatara.defaults::clocktable-block "thisweek" now))) 3000))))

(define-test (org notifications-look-at-disk-away-from-the-editor)
  ;; each minute's notifications take the open files on the editor's thread, and look at the disk on their own
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* Nothing due :notify:~%<2030-01-01 Tue 10:00>~%"))
    (let* ((editor-thread sb-thread:*current-thread*)
           (here 0) (there 0)
           (directory (namestring (uiop:pathname-directory-pathname path)))
           (tuatara.defaults::*org-agenda-files* (list (format nil "~a*.org" directory)))
           (tuatara.defaults::*org-notify-tag* "notify")
           (kept (copy-list tuatara.defaults::**org-notify-state**)))
      (flet ((counted (f &rest arguments)
               (if (eq sb-thread:*current-thread* editor-thread) (incf here) (incf there))
               (apply f arguments)))
        (sb-int:encapsulate 'tuatara.io:path-stamp 'counted #'counted)
        (sb-int:encapsulate 'tuatara.io:directory-entries 'counted #'counted)
        (unwind-protect
             (progn
               (setf tuatara.defaults::**org-notify-state** (list nil 0))
               (tuatara.defaults::org-notify-tick nil)
               (let ((thread (first tuatara.defaults::**org-notify-state**)))
                 (when thread (sb-thread:join-thread thread :default nil :timeout 4)))
               (is = 0 here)
               (true (plusp there)))
          (sb-int:unencapsulate 'tuatara.io:path-stamp 'counted)
          (sb-int:unencapsulate 'tuatara.io:directory-entries 'counted)
          (setf tuatara.defaults::**org-notify-state** kept))))))

(define-test (org notify-sleeps-while-nothing-changes)
  ;; the tick works the notifications out again only when an Org file open changed, one came due, or a while
  ;; went by for files changed on disk: not each minute while nothing is due
  (let* ((tuatara.defaults::*org-notify-tag* "notify")
         (kept (copy-list tuatara.defaults::**org-notify-state**))
         (now (get-universal-time))
         (started 0))
    (flet ((counted (function &rest arguments) (declare (ignore function arguments)) (incf started)))
      (sb-int:encapsulate 'tuatara.defaults::org-agenda-in-background 'counted #'counted)
      (unwind-protect
           (let ((key (tuatara.defaults::org-notify-open-key)))
             ;; worked out a moment ago, nothing due for an hour, the files open as they were
             (setf tuatara.defaults::**org-notify-state** (list nil 0 key (+ now 3600) now))
             (tuatara.defaults::org-notify-tick nil)
             (is = 0 started)
             ;; a notification come due
             (setf tuatara.defaults::**org-notify-state** (list nil 0 key now now))
             (tuatara.defaults::org-notify-tick nil)
             (is = 1 started)
             ;; long enough since the last time for a file on disk to have changed
             (setf tuatara.defaults::**org-notify-state**
                   (list nil 0 key (+ now 3600) (- now tuatara.defaults::*org-notify-disk-check*)))
             (tuatara.defaults::org-notify-tick nil)
             (is = 2 started))
        (sb-int:unencapsulate 'tuatara.defaults::org-agenda-in-background 'counted)
        (setf tuatara.defaults::**org-notify-state** kept)))))

(define-test (org notify-self-check-said-as-others)
  ;; self-check says what is missing for desktop notices as for every outside program: what to install
  (let ((tuatara.defaults::*notify-program* "no-such-notify-program-here"))
    (is string= (format nil "notifications told on the desktop by none: ~a"
                        (tuatara.defaults::outside-program-install-words :notify))
        (tuatara.defaults::notify-self-check-words))))

(define-test (org agenda-files-looked-at-away)
  ;; the agenda files not open are looked at on the thread that works the agenda out, not on the
  ;; editor's: the calendar's marks and a refresh start without asking the disk anything
  (let* ((directory (asdf:system-relative-pathname :tuatara "test/org/agenda/"))
         (tuatara.defaults::*org-agenda-files* (list (namestring directory)))
         (tuatara.defaults::*org-agenda-paths-kept* nil)
         (here sb-thread:*current-thread*)
         (looked 0))
    (sb-int:encapsulate 'tuatara.io:path-stamp 'looked
                        (lambda (function &rest arguments)
                          (when (eq sb-thread:*current-thread* here) (incf looked))
                          (apply function arguments)))
    (let ((marks (unwind-protect (tuatara.defaults::org-calendar-mark-source
                                  (tuatara.dates:day-number 2026 10 1) (tuatara.dates:day-number 2026 10 31))
                   (sb-int:unencapsulate 'tuatara.io:path-stamp 'looked))))
      (is = 0 looked)
      (true (functionp marks))
      (true (plusp (length (funcall marks)))))))

(define-test (org repeating-tasks-done-stay-on-their-day)
  ;; a repeating task done goes on to its next time; the day it was done on lists it, done
  (with-test-directory (dir)
    (let ((file (merge-pathnames "repeats.org" dir)))
      (alexandria:write-string-into-file
       (format nil "* TODO Stand-up~%SCHEDULED: <2026-11-02 Mon 09:00 +1w>~%:PROPERTIES:~%:LAST_REPEAT: [2026-10-26 Mon 09:05]~%:END:~%- State \"DONE\"       from \"TODO\"       [2026-10-26 Mon 09:05]~%~
                    * TODO Report~%SCHEDULED: <%%(memq (calendar-day-of-week date) '(1 2 3 4 5))>~%:PROPERTIES:~%:LAST_REPEAT: [2026-10-26 Mon]~%:END:~%- State \"DONE\"       from \"TODO\"       [2026-10-26 Mon 16:40]~%~
                    * DONE Once~%- State \"DONE\"       from \"TODO\"       [2026-10-26 Mon 11:00]~%")
       file)
      (let ((tuatara.defaults::*org-agenda-files* (list (namestring file)))
            (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 26 10 2026))
            (tuatara.defaults::*org-agenda-time-grid* nil))
        (flet ((day (n log)
                 (loop for (pieces) in (tuatara.defaults::org-agenda-view-lines
                                        (list :kind :agenda
                                              :span :day
                                              :start (tuatara.dates:day-number 2026 10 n)
                                              :log log) 80)
                       collect (cons (string-right-trim " " (tuatara.defaults::org-agenda-pieces-text pieces))
                                     (remove nil (mapcar #'cdr pieces))))))
          (let ((monday (day 26 nil)))
            (is equal '("  repeats:     9:05...... Done:       DONE Stand-up" "  repeats:    16:40...... Done:       DONE Report")
                (remove-if-not (lambda (line) (search "Done:" line)) (mapcar #'car monday)))
            ;; faint as a task done is
            (true (every (lambda (line) (every (lambda (face) (eq face :org-agenda-done)) (cdr line)))
                         (remove-if-not (lambda (line) (search "Done:" (car line))) monday)))
            ;; a task that does not repeat keeps to its CLOSED: and log mode
            (false (find-if (lambda (line) (search "Once" (car line))) monday)))
          ;; in log mode too, once
          (is = 2 (count-if (lambda (line) (search "Done:" (car line))) (day 26 t)))
          ;; another day lists no such line
          (false (find-if (lambda (line) (search "Done:" (car line))) (day 27 nil))))))))

(define-modal-test (org repeating-task-done-keeps-its-counts)
  ;; done, its checkboxes cleared for next time: how many were ticked noted under DONE, and the
  ;; day it was done on lists it with the counts it had then
  (let* ((tuatara.defaults::*org-now* (encode-universal-time 0 5 9 26 10 2026))
         (tuatara-user:*org-standard-todo-keywords* '(("TODO") . ("DONE")))
         (done (org-text-after "C-c C-t" (format nil "* TODO Stand-up [2/2] [100%]~%SCHEDULED: <2026-10-26 Mon 09:00 +1w>~%- [X] notes~%- [X] board~%  - [ ] cards~%"))))
    (is string= (format nil "* TODO Stand-up [0/2] [0%]~%SCHEDULED: <2026-11-02 Mon 09:00 +1w>~%:PROPERTIES:~%:LAST_REPEAT: [2026-10-26 Mon 09:05]~%:END:~%~
                             - State \"DONE\"       from \"TODO\"       [2026-10-26 Mon 09:05] \\\\~%  2 of 2 checkboxes ticked~%~
                             - [ ] notes~%- [ ] board~%  - [ ] cards~%")
        done)
    ;; done after its day has passed: on to its first time to come, its sub-tasks done opened again,
    ;; their CLOSED: taken out, counted under DONE
    (is string= (format nil "* TODO Chores [0/2]~%SCHEDULED: <2026-11-02 Mon +1w>~%:PROPERTIES:~%:LAST_REPEAT: [2026-10-26 Mon 09:05]~%:END:~%~
                             - State \"DONE\"       from \"TODO\"       [2026-10-26 Mon 09:05] \\\\~%  2 of 2 sub-tasks done~%~
                             ** TODO a~%** TODO b [0/1]~%SCHEDULED: <2026-10-30 Fri>~%- [ ] part~%* Other~%")
        (org-text-after "C-c C-t" (format nil "* TODO Chores [2/2]~%SCHEDULED: <2026-10-12 Mon +1w>~%~
                                               ** DONE a~%CLOSED: [2026-10-26 Mon 09:00]~%~
                                               ** DONE b [1/1]~%CLOSED: [2026-10-26 Mon 09:01] SCHEDULED: <2026-10-30 Fri>~%- [X] part~%* Other~%")))
    ;; logged into :LOGBOOK: (the standard): the counts there too, and read by the agenda
    (let* ((tuatara-user:*org-log-into-drawer* t)
           (logged (org-text-after "C-c C-t" (format nil "* TODO Stand-up [2/2]~%SCHEDULED: <2026-10-26 Mon 09:00 +1w>~%- [X] notes~%- [X] board~%"))))
      (true (search (format nil ":LOGBOOK:~%- State \"DONE\"       from \"TODO\"       [2026-10-26 Mon 09:05] \\\\~%  2 of 2 checkboxes ticked~%:END:~%") logged) "~a" logged)
      (with-test-directory (dir)
        (let ((file (merge-pathnames "logged.org" dir)))
          (alexandria:write-string-into-file logged file)
          (let ((tuatara.defaults::*org-agenda-files* (list (namestring file)))
                (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 26 10 2026))
                (tuatara.defaults::*org-agenda-time-grid* nil))
            (true (find-if (lambda (line) (search "Done:       DONE Stand-up [2/2]" line))
                           (loop for (pieces) in (tuatara.defaults::org-agenda-view-lines
                                                  (list :kind :agenda
                                                        :span :day
                                                        :start (tuatara.dates:day-number 2026 10 26)) 80)
                                 collect (tuatara.defaults::org-agenda-pieces-text pieces))))))))
    ;; done by its last box ticked: that box counted too
    (true (search (format nil "\\\\~%  2 of 2 checkboxes ticked")
                  (org-text-after "j j j C-c C-c" (format nil "* TODO Stand-up [1/2]~%SCHEDULED: <2026-10-26 Mon 09:00 +1w>~%- [X] notes~%- [ ] board~%"))))
    (with-test-directory (dir)
      (let ((file (merge-pathnames "repeats.org" dir)))
        (alexandria:write-string-into-file done file)
        (let ((tuatara.defaults::*org-agenda-files* (list (namestring file)))
              (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 26 10 2026))
              (tuatara.defaults::*org-agenda-time-grid* nil))
          (is equal '("  repeats:     9:05...... Done:       DONE Stand-up [2/2] [100%]")
              (loop for (pieces) in (tuatara.defaults::org-agenda-view-lines
                                     (list :kind :agenda :span :day :start (tuatara.dates:day-number 2026 10 26)) 80)
                    for line = (string-right-trim " " (tuatara.defaults::org-agenda-pieces-text pieces))
                    when (search "Done:" line) collect line)))))))

(define-test (org match-regex-read-as-a-search-reads-it)
  ;; a match's {regex} is read as a search reads a pattern, case ignored
  (flet ((matches (regex text)
           (let ((scanner (tuatara.syntax:compile-pattern-or-why regex :case-fold t))) (and scanner (cl-ppcre:scan scanner text) t))))
    (true (matches "kea\\hhut" "Kea hut"))
    (false (matches "kea\\hhut" "keahhut"))
    (true (matches "\\Qa.b\\E" "A.B"))
    (false (matches "\\Qa.b\\E" "axb"))
    (false (matches "(" "("))))

(define-test (org date-prompt-keys-its-own)
  ;; the keys that move the date prompt's calendar belong to that prompt, not to every minibuffer
  (let ((editor (nth-value 1 (run-keys "M-x o r g - m o d e RET" :text (format nil "* Task~%") :width 80 :height 10))))
    (dolist (key '("S-<right>" "M-S-<up>" "C-."))
      (false (tuatara.command:lookup-key (tuatara.command:editor-minibuffer-keymap editor)
                                         (tuatara.frontend:parse-key-sequence key)) "~a" key)
      (true (tuatara.command:lookup-key tuatara.defaults::**org-date-prompt-keymap**
                                        (tuatara.frontend:parse-key-sequence key)) "~a" key)
      (true (tuatara.command:lookup-key tuatara.defaults::**org-repeat-date-prompt-keymap**
                                        (tuatara.frontend:parse-key-sequence key)) "~a" key))))

(define-test (org rule-ending-after-times-ends)
  ;; a task by a rule with an end, done on its last day, is DONE for good, never started over
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 12 25 10 2026))
        (tuatara-user:*org-standard-todo-keywords* '(("TODO") . ("DONE")))
        (text (format nil "* TODO Thrice~%SCHEDULED: <%%(and (diary-block 2026 10 25 2026 11 8) (diary-cyclic 7 2026 10 25))>~%")))
    (let ((twice (org-text-after "C-c C-t C-c C-t" text)))
      (true (search "* TODO Thrice" twice) "~a" twice)
      (true (search ":LAST_REPEAT: [2026-11-01 Sun]" twice) "~a" twice))
    (let ((thrice (org-text-after "C-c C-t C-c C-t C-c C-t" text)))
      (true (search "* DONE Thrice" thrice) "~a" thrice)
      (true (search "CLOSED: [" thrice) "~a" thrice))
    (let ((rule (tuatara.defaults::org-rule-timestamp-in text 0 (length text)))
          (day (lambda (d) (tuatara.defaults::org-ts-day-number (tuatara.defaults::org-read-ts d)))))
      (false (tuatara.defaults::org-rule-done-day rule
                                                  (funcall day "<2026-11-08 Sun>")
                                                  (funcall day "<2026-10-25 Sun>"))))))

(define-test (org agenda-keyword-with-spaces-after)
  ;; a headline with spaces at its end, as a capture without tags leaves it, keeps its keyword in the agenda
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "a.org" dir))))
      (alexandria:write-string-into-file (format nil "* Tasks~%** TODO Trailing  ~%** TODO Tagged  :x:~%") path)
      (is equal '("TODO Trailing" "TODO Tagged")
          (mapcar #'tuatara.defaults::org-agenda-item-text (tuatara.defaults::org-agenda-todo-list :files (list path)))))))

(define-test (org agenda-keywords-in-sequence-order)
  ;; the TODO list's keywords to choose from come in the order of their sequence
  (with-test-directory (dir)
    (let ((one (namestring (merge-pathnames "a.org" dir))) (two (namestring (merge-pathnames "b.org" dir))))
      (alexandria:write-string-into-file (format nil "* TODO A~%") one)
      (alexandria:write-string-into-file (format nil "#+TODO: NEXT WAIT | GONE~%* NEXT B~%") two)
      (is equal
          '("TODO" "WAIT" "DONE" "CANCELLED" "NEXT" "GONE")
          (tuatara.defaults::org-agenda-todo-keywords (list one two))))))

(define-modal-test (org agenda-cancel-and-rotation)
  ;; in the agenda T goes TODO to WAIT and C-c X cancels; the TODO list holds WAIT, leaves CANCELLED out as DONE
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "jobs.org" dir)))
           (tuatara.defaults::*org-agenda-files* (list file))
           (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
           (tuatara-user:*org-log-done* :time))
      (flet ((fresh (text)
               (dolist (name '("jobs.org" "*Org Agenda*"))
                 (let ((b (tuatara.buffer:find-buffer name)))
                   (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b))))
               (alexandria:write-string-into-file text file :if-exists :supersede))
             (text () (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "jobs.org"))))
        (fresh (format nil "* TODO Call Ngaio~%"))
        (run-keys "SPC a a t C-c C-t" :width 100 :height 20)
        (is string= (format nil "* WAIT Call Ngaio~%") (text))
        (fresh (format nil "* WAIT Call Ngaio~%"))
        (run-keys "SPC a a t C-c X" :width 100 :height 20)
        (is string= (format nil "* CANCELLED Call Ngaio~%CLOSED: [2026-10-01 Thu 18:00]~%") (text))
        (fresh (format nil "* TODO Call Ngaio~%* WAIT Parts~%* CANCELLED Fence~%* DONE Gate~%"))
        (let ((f (run-keys "SPC a a t" :width 100 :height 20)))
          (true (tuatara.frontend.fake:fake-frame-showing f "TODO Call Ngaio"))
          (true (tuatara.frontend.fake:fake-frame-showing f "WAIT Parts"))
          (true (loop for row below 18 thereis (org-faces-include f row "WAIT" :org-wait)))
          (false (tuatara.frontend.fake:fake-frame-showing f "Fence"))
          (false (tuatara.frontend.fake:fake-frame-showing f "Gate")))
        (fresh "")))))

(define-modal-test (org agenda-change-undone-from-the-agenda)
  ;; a change made from the agenda is undone from it, in its file, by u and by the keys of undo
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "calls.org" dir)))
           (tuatara.defaults::*org-agenda-files* (list file)))
      (flet ((fresh ()
               (dolist (name '("calls.org" "*Org Agenda*"))
                 (let ((b (tuatara.buffer:find-buffer name)))
                   (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b))))
               (alexandria:write-string-into-file (format nil "* TODO Call Ngaio~%") file :if-exists :supersede))
             (text () (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "calls.org"))))
        (fresh)
        (run-keys "SPC a a t C-c C-t" :width 100 :height 20)
        (true (search "* WAIT Call Ngaio" (text)))
        (dolist (undo '("u" "C-x u"))
          (fresh)
          (let ((f (run-keys (format nil "SPC a a t C-c C-t ~a" undo) :width 100 :height 20)))
            (is string= (format nil "* TODO Call Ngaio~%") (text) "~a" undo)
            (true (tuatara.frontend.fake:fake-frame-showing f "Undone in calls.org"))))
        (fresh)
        (true (tuatara.frontend.fake:fake-frame-showing (run-keys "SPC a a t u" :width 100 :height 20)
                                                        "No change made from this agenda"))
        (fresh)))))

(defun fresh-agenda-file (file text)
  "Write TEXT to the agenda FILE as another program would, the agenda and any
buffer of FILE killed first."
  (dolist (name (list (file-namestring file) "*Org Agenda*"))
    (let ((b (tuatara.buffer:find-buffer name)))
      (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b))))
  (alexandria:write-string-into-file text file :if-exists :supersede))

(defun agenda-text ()
  "The text of *Org Agenda*, or NIL when there is none."
  (let ((b (tuatara.buffer:find-buffer "*Org Agenda*")))
    (and b (tuatara.buffer:buffer-string b))))

(define-modal-test (org agenda-follows-files-changed-on-disk)
  ;; an agenda file written by another program while the agenda is shown: its directory is watched, the
  ;; watcher tells of the change, and the agenda is drawn again with nothing pressed
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "jobs.org" dir)))
           (directory (tuatara.io:native (namestring dir)))
           (tuatara.defaults::*org-agenda-files* (list file))
           (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
           (changed (fdefinition 'tuatara.defaults::org-agenda-directories-changed))
           (told '()) (watched :unset) (shown-after :unset))
      (fresh-agenda-file file (format nil "* TODO Call Ngaio~%SCHEDULED: <2026-10-01 Thu>~%"))
      (unwind-protect
           (progn
             (setf (fdefinition 'tuatara.defaults::org-agenda-directories-changed)
                   (lambda (directories) (setf told (union told directories :test #'string=))
                           (funcall changed directories)))
             (auto-save-session
              (list "SPC a a a" (list :until (lambda () (search "Call Ngaio" (agenda-text))))
                    (lambda () (setf watched (tuatara.defaults::org-agenda-watched-directories)))
                    ;; the watcher takes up the directory before the file is written
                    (list :wait 0.5)
                    (lambda () (alexandria:write-string-into-file
                                (format nil "* TODO Call Ngaio~%SCHEDULED: <2026-10-01 Thu>~%* TODO Fence the paddock~%SCHEDULED: <2026-10-01 Thu>~%")
                                file :if-exists :supersede))
                    (list :until (lambda () (and (member directory told :test #'string=) (search "Fence the paddock" (agenda-text)))))
                    (lambda () (setf shown-after (tuatara.defaults::org-agenda-watched-directories)))
                    "q"
                    (lambda () (setf watched (list watched (tuatara.defaults::org-agenda-watched-directories)))))
              :width 100 :height 40))
        (setf (fdefinition 'tuatara.defaults::org-agenda-directories-changed) changed))
      (is equal (list directory) (first watched))
      (is equal (list directory) shown-after)
      (true (member directory told :test #'string=) "the watcher told of ~a" directory)
      (true (search "Fence the paddock" (agenda-text)))
      ;; no agenda shown: no directory watched for it
      (false (second watched))
      (fresh-agenda-file file ""))))

(define-modal-test (org agenda-r-reads-files-changed-on-disk)
  ;; r draws the agenda again from an agenda file as another program wrote it, the agenda not kept
  ;; current otherwise
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "jobs.org" dir)))
           (tuatara.defaults::*org-agenda-files* (list file))
           (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
           (tuatara.defaults::*shown-lists* (remove 'tuatara.defaults::org-agenda-mode
                                                    tuatara.defaults::*shown-lists*
                                                    :key #'first))
           (before :unset))
      (fresh-agenda-file file (format nil "* TODO Call Ngaio~%SCHEDULED: <2026-10-01 Thu>~%"))
      (auto-save-session
       (list "SPC a a a" (list :until (lambda () (search "Call Ngaio" (agenda-text))))
             (lambda () (alexandria:write-string-into-file
                         (format nil "* TODO Fence the paddock~%SCHEDULED: <2026-10-01 Thu>~%") file
                         :if-exists :supersede))
             (list :wait 0.3)
             (lambda () (setf before (and (search "Fence the paddock" (agenda-text)) t)))
             "r")
       :width 100 :height 40)
      (false before)
      (true (search "Fence the paddock" (agenda-text)))
      (false (search "Call Ngaio" (agenda-text)))
      (fresh-agenda-file file ""))))

(define-modal-test (org agenda-drawn-again-on-its-minutes)
  ;; an agenda shown asks to be woken when *org-agenda-refresh-minutes* have passed, and is then drawn
  ;; again, its time now moved on; with none shown it asks for nothing
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "jobs.org" dir)))
           (start (encode-universal-time 0 0 18 1 10 2026))
           (tuatara.defaults::*org-agenda-files* (list file))
           (tuatara.defaults::*org-now* start)
           (tuatara-user:*org-agenda-refresh-minutes* 1)
           (seen '()))
      (fresh-agenda-file file (format nil "* Meeting~%<2026-10-01 Thu 14:00>~%"))
      (flet ((note (what) (push (list what (tuatara.defaults::org-agenda-refresh-tick tuatara.command:*editor*) (agenda-text)) seen)))
        (auto-save-session
         (list "SPC a a a" (list :until (lambda () (search "Meeting" (agenda-text))))
               (lambda () (true (member 'tuatara.defaults::org-agenda-refresh-tick tuatara.command:*tick-functions*)))
               (lambda () (note :drawn))
               (lambda () (setf tuatara.defaults::*org-now* (+ start 30)) (note :half-way))
               (lambda () (setf tuatara.defaults::*org-now* (+ start 61)) (note :due))
               "q"
               (lambda () (note :gone)))
         :width 100 :height 40))
      (destructuring-bind (drawn half-way due gone) (reverse seen)
        (is = 60 (second drawn))
        (true (search "18:00 ┄┄┄┄┄ ← now" (third drawn)))
        (is = 30 (second half-way))
        (true (search "18:00 ┄┄┄┄┄ ← now" (third half-way)))
        (is = 60 (second due))
        (true (search "18:01 ┄┄┄┄┄ ← now" (third due)))
        (false (second gone)))
      ;; nil: drawn again only at midnight
      (let ((tuatara-user:*org-agenda-refresh-minutes* nil))
        (is = (encode-universal-time 0 0 0 2 10 2026) (tuatara.defaults::org-agenda-next-redraw start)))
      (fresh-agenda-file file ""))))

(define-modal-test (org agenda-drawn-again-after-midnight)
  ;; an agenda shown late in the day is drawn again just after midnight: the days left to a deadline
  ;; are counted from the new day
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "jobs.org" dir)))
           (late (encode-universal-time 30 59 23 1 10 2026))
           (tuatara.defaults::*org-agenda-files* (list file))
           (tuatara.defaults::*org-now* late)
           (tuatara-user:*org-agenda-refresh-minutes* 10)
           (seen '()))
      (fresh-agenda-file file (format nil "* TODO Pay the rates~%DEADLINE: <2026-10-06 Tue>~%"))
      (flet ((note ()
               (push (list (tuatara.defaults::org-agenda-refresh-tick tuatara.command:*editor*) (agenda-text)) seen)))
        (auto-save-session
         (list "SPC a a a" (list :until (lambda () (search "Pay the rates" (agenda-text))))
               #'note
               (lambda () (setf tuatara.defaults::*org-now* (+ late 35)) (note)))
         :width 100 :height 40))
      (destructuring-bind ((before-wait before-text) (after-wait after-text)) (reverse seen)
        (is = 30 before-wait)
        (true (search "In   5 d.:" before-text))
        (true (search "In   4 d.:" after-text))
        (false (search "In   5 d.:" after-text))
        (is = 600 after-wait))
      (fresh-agenda-file file ""))))

(define-modal-test (org agenda-drawn-again-as-a-line-turns-faint)
  ;; an agenda shown is drawn again at the next moment a line of it changes face or the now line moves past
  ;; it: a reminder over from its own minute, an event once its end is past, not a second before; with no
  ;; minutes set, not left until midnight
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "jobs.org" dir)))
           (start (encode-universal-time 30 50 22 29 11 2026))
           (tuatara.defaults::*org-agenda-files* (list file))
           (tuatara.defaults::*org-now* start)
           (tuatara-user:*org-agenda-refresh-minutes* nil)
           (seen '()))
      (fresh-agenda-file file (format nil "* Ring Ngaio :reminder:~%<2026-11-29 Sun 22:55>~%~
                                           * Call Anna~%<2026-11-29 Sun 23:10-23:20>~%~
                                           * DONE Feed the cat~%<2026-11-29 Sun 23:00>~%"))
      (labels ((at (hour minute second) (encode-universal-time second minute hour 29 11 2026))
               (note () (push (tuatara.defaults::org-agenda-refresh-tick tuatara.command:*editor*) seen))
               (now-line (time) (search (format nil "~a ┄┄┄┄┄ ← now" time) (agenda-text)))
               (step-to (hour minute second)
                 (lambda () (setf tuatara.defaults::*org-now* (at hour minute second)) (note))))
        (auto-save-session
         (list "SPC a a a" (list :until (lambda () (now-line "22:50")))
               #'note
               (step-to 22 54 59)
               (lambda () (true (now-line "22:50") "not drawn again before the reminder is over"))
               (step-to 22 55 0)
               (list :until (lambda () (now-line "22:55")))
               #'note
               (step-to 22 56 0)
               (list :until (lambda () (now-line "22:56")))
               #'note
               (step-to 23 1 0)
               (list :until (lambda () (now-line "23:01")))
               #'note
               (step-to 23 11 0)
               (list :until (lambda () (now-line "23:11")))
               #'note
               (step-to 23 21 0)
               (list :until (lambda () (now-line "23:21")))
               #'note)
         :width 100 :height 40))
      ;; the reminder over at 22:55, the now line past it at 22:56, past the cat at 23:01 and past the call at
      ;; 23:11, the call over at 23:21, then midnight
      (is equal (list 270 1 60 60 300 300 600 600 600 600 2340 2340) (reverse seen))
      ;; the reminder faint from 22:55:00, not a second before
      (flet ((reminder-face (hour minute second)
               (let ((tuatara.defaults::*org-now* (encode-universal-time second minute hour 29 11 2026)))
                 (loop for (pieces) in (tuatara.defaults::org-agenda-view-lines
                                        (list :kind :agenda :span :day :start (tuatara.dates:day-number 2026 11 29))
                                        100)
                       thereis (loop for (text . face) in pieces
                                     when (search "Ring Ngaio" text) return face)))))
        (isnt eq :org-agenda-done (reminder-face 22 54 59))
        (is eq :org-agenda-done (reminder-face 22 55 0)))
      ;; with no now line, only faces: the cat's line, done, never changes
      (let ((tuatara.defaults::*org-agenda-time-grid* nil)
            (tuatara.defaults::*org-now* (encode-universal-time 0 56 22 29 11 2026)))
        (is = (encode-universal-time 0 21 23 29 11 2026)
            (nth-value 3 (tuatara.defaults::org-agenda-compose
                          (list :kind :agenda :span :day :start (tuatara.dates:day-number 2026 11 29)) 100))))
      (fresh-agenda-file file ""))))

(define-modal-test (org agenda-checkbox-tags-inherited-plain)
  ;; a checkbox item's line shows its headline's tags plain, as it has none of its own; a headline shows
  ;; those it inherits, then ::, then its own
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "farm.org" dir)))
           (tuatara.defaults::*org-agenda-files* (list file)))
      (fresh-agenda-file file (format nil "* Errands :prolific:~%- [ ] call Anna~%* Farm :prolific:~%** TODO Gather eggs~%** TODO Sell eggs :market:~%"))
      (run-keys "SPC a a t" :width 100 :height 20)
      (flet ((line-of (text)
               (find-if (lambda (line) (search text line)) (uiop:split-string (agenda-text) :separator '(#\Newline)))))
        (true (uiop:string-suffix-p (line-of "call Anna") " :prolific:") "~s" (line-of "call Anna"))
        (true (uiop:string-suffix-p (line-of "Gather eggs") " :prolific::") "~s" (line-of "Gather eggs"))
        (true (uiop:string-suffix-p (line-of "Sell eggs") " :prolific::market:") "~s" (line-of "Sell eggs")))
      (fresh-agenda-file file ""))))

(define-test (org agenda-category-column-fixed)
  ;; the first column is as wide whatever a file is called: a long name is cut short with …, in columns,
  ;; wide characters counted as the two they take
  (with-test-directory (dir)
    (let ((long (merge-pathnames "20261027T075300--a-note-with-a-long-name__scribble.org" dir))
          (short (merge-pathnames "jobs.org" dir))
          (wide (merge-pathnames "farm.org" dir)))
      (alexandria:write-string-into-file (format nil "* TODO Call Ngaio~%SCHEDULED: <2026-10-26 Mon>~%") long)
      (alexandria:write-string-into-file (format nil "* TODO Fence the paddock~%SCHEDULED: <2026-10-26 Mon>~%") short)
      (alexandria:write-string-into-file (format nil "#+CATEGORY: 農場の仕事表~%* TODO Feed the hens~%SCHEDULED: <2026-10-26 Mon>~%") wide)
      (let ((tuatara.defaults::*org-agenda-files* (list (namestring long) (namestring short) (namestring wide)))
            (tuatara.defaults::*org-now* (encode-universal-time 0 30 10 26 10 2026))
            (tuatara.defaults::*org-agenda-time-grid* nil))
        (flet ((lines ()
                 (loop for (pieces) in (tuatara.defaults::org-agenda-view-lines
                                        (list :kind :agenda :span :day :start (tuatara.dates:day-number 2026 10 26)) 100)
                       collect (apply #'concatenate 'string (mapcar #'car pieces)))))
          (let* ((lines (lines))
                 (call (find-if (lambda (l) (search "Call Ngaio" l)) lines))
                 (fence (find-if (lambda (l) (search "Fence the paddock" l)) lines)))
            (is = (search "TODO" call) (search "TODO" fence))
            (true (search "20261027T0…:" call) "~s" call)
            (true (search "jobs:" fence) "~s" fence)
            (let ((hens (find-if (lambda (l) (search "Feed the hens" l)) lines)))
              (true (search "農場の仕事…:" hens) "~s" hens)
              (is = (tuatara.display:string-columns call :end (search "TODO" call))
                  (tuatara.display:string-columns hens :end (search "TODO" hens)))))
          (let ((tuatara.defaults::*org-agenda-category-width* 20))
            (true (search "20261027T075300--a…:" (find-if (lambda (l) (search "Call Ngaio" l)) (lines))))))))))

(define-modal-test (org agenda-says-why-it-failed)
  ;; an agenda that cannot be worked out says why, naming the file, in place of
  ;; being worked out for good; and is not worked out again until its files change
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "jobs.org" dir)))
           (tuatara.defaults::*org-agenda-files* (list file))
           ;; worked out in the background, as large agenda files are
           (tuatara.defaults::*org-agenda-at-once* 0)
           (reader (fdefinition 'tuatara.defaults::org-agenda-span))
           (tries 0) (tries-when-said nil))
      (fresh-agenda-file file (format nil "* TODO Call Ngaio~%SCHEDULED: <2026-10-01 Thu>~%"))
      (unwind-protect
           (progn
             (setf (fdefinition 'tuatara.defaults::org-agenda-span)
                   (lambda (&rest arguments) (declare (ignore arguments)) (incf tries) (error "a made-up failure")))
             (auto-save-session (list "SPC a a a" (list :until (lambda () (search "Could not" (or (agenda-text) ""))))
                                      (list :until (lambda () (setf tries-when-said tries)))
                                      (list :wait 1.5))
                                :width 100 :height 20))
        (setf (fdefinition 'tuatara.defaults::org-agenda-span) reader))
      ;; once said, not tried again: the files are as they were
      (is = tries-when-said tries)
      (let ((text (agenda-text)))
        (true (search "Could not work out the agenda" text) "~s" text)
        (true (search "a made-up failure" text) "~s" text)
        (false (search "Working out" text)))
      (fresh-agenda-file file ""))))

(define-modal-test (org agenda-names-a-file-it-cannot-read)
  ;; an agenda file whose text cannot be read, for an error or a stack used up, is named in the agenda, the others
  ;; shown; it is read again only once it changes
  (with-test-directory (dir)
    (let* ((good (namestring (merge-pathnames "good.org" dir)))
           (failing (namestring (merge-pathnames "failing.org" dir)))
           (deep (namestring (merge-pathnames "deep.org" dir)))
           (tuatara.defaults::*org-agenda-files* (list failing good deep))
           (reader (fdefinition 'tuatara.defaults::org-agenda-file-entries))
           (tries 0))
      (dolist (file (list good failing deep))
        (fresh-agenda-file file (format nil "* TODO Task of ~a~%SCHEDULED: <2026-10-01 Thu>~%" (pathname-name file))))
      (unwind-protect
           (progn
             (setf (fdefinition 'tuatara.defaults::org-agenda-file-entries)
                   (lambda (path text)
                     (cond ((equal path failing) (incf tries) (error "a made-up failure"))
                           ((equal path deep) (error 'sb-kernel::control-stack-exhausted))
                           (t (funcall reader path text)))))
             (dolist (at-once (list tuatara.defaults::*org-agenda-at-once* 0))
               (setf tries 0)
               (clrhash tuatara.defaults::*org-agenda-file-cache*)
               (let ((tuatara.defaults::*org-agenda-at-once* at-once))
                 (auto-save-session (list "SPC a a t"
                                          (list :until (lambda () (search "Task of" (or (agenda-text) "")))))
                                    :width 100 :height 20))
               (let ((text (agenda-text)))
                 (true (search "failing.org could not be read: a made-up failure" text) "~s" text)
                 (true (search "deep.org could not be read: " text) "~s" text)
                 (true (search "Task of good" text) "~s" text)
                 (false (search "Task of failing" text) "~s" text)
                 (is = 1 tries))))
        (setf (fdefinition 'tuatara.defaults::org-agenda-file-entries) reader))
      (dolist (file (list good failing deep)) (fresh-agenda-file file "")))))

(define-test (org agenda-files-added-kept)
  ;; the agenda asks a package's functions for its files once in a while, not each time it is drawn
  (let* ((asked 0)
         (tuatara.defaults::*org-agenda-files-added* nil)
         (tuatara-user:*org-agenda-files* '("/x/agenda.org"))
         (tuatara:*org-agenda-file-functions* (list (lambda () (incf asked) (list "/x/calendars.org")))))
    (dotimes (i 100) (tuatara.defaults::org-agenda-files-in-force))
    (is = 1 asked)
    (is equal '("/x/agenda.org" "/x/calendars.org") (tuatara.defaults::org-agenda-files-in-force))
    ;; other functions are asked at once
    (let ((tuatara:*org-agenda-file-functions* (list (lambda () (incf asked) (list "/x/other.org")))))
      (is equal '("/x/agenda.org" "/x/other.org") (tuatara.defaults::org-agenda-files-in-force))
      (is = 2 asked))
    ;; and the same again once the time has gone
    (let ((tuatara.defaults::*org-agenda-files-added-seconds* 0))
      (tuatara.defaults::org-agenda-files-in-force)
      (is = 3 asked))))

(define-test (org agenda-unreadable-file-reported)
  ;; a file the agenda cannot read is no text, the failure in the debug log while debug mode
  ;; is on; a match's {regex} that is none is no scanner, which is nothing to report
  (with-test-directory (dir)
    (let ((path (tuatara.io:native dir)))
      (drain-debug-reports)
      (unwind-protect
           (progn
             (false (tuatara.defaults::org-read-file-text path))
             (true (sb-concurrency:queue-empty-p tuatara.runtime:*debug-reports*))
             (tuatara.runtime:set-debug t)
             (false (tuatara.defaults::org-read-file-text path))
             (false (tuatara.syntax:compile-pattern-or-why "(" :case-fold t))
             (let ((texts (loop for report = (sb-concurrency:dequeue tuatara.runtime:*debug-reports*)
                                while report collect (princ-to-string (fourth report)))))
               (true (find-if (lambda (text) (search (format nil "reading ~a for the agenda failed" path) text)) texts)
                     "~s" texts)
               (false (find-if (lambda (text) (search "reading the pattern" text)) texts) "~s" texts)))
        (drain-debug-reports)))))

(define-test (org agenda-done-task-closing-only)
  ;; in log mode a done all-day task shows its closing line alone; with an open sub-task, a repeat or a time of
  ;; day its scheduled line stays
  (uiop:with-temporary-file (:pathname path :type "org")
    (with-open-file (o path :direction :output :if-exists :supersede :external-format :utf-8)
      (format o "* DONE Plain~%CLOSED: [2026-10-27 Tue 08:00] SCHEDULED: <2026-10-27 Tue>~%~
                 * DONE Boxes~%CLOSED: [2026-10-27 Tue 08:00] SCHEDULED: <2026-10-27 Tue>~%- [ ] Left~%~
                 * DONE Parent~%CLOSED: [2026-10-27 Tue 08:00] SCHEDULED: <2026-10-27 Tue>~%** TODO Child~%~
                 * DONE Timed~%CLOSED: [2026-10-27 Tue 08:00] SCHEDULED: <2026-10-27 Tue 14:00>~%~
                 * DONE Ticked~%CLOSED: [2026-10-27 Tue 08:00] SCHEDULED: <2026-10-27 Tue>~%- [X] Done~%"))
    (let* ((tuatara.defaults::*org-now* (encode-universal-time 0 0 10 27 10 2026))
           (rows (mapcar (lambda (row) (list (second row) (sixth row)))
                         (org-agenda-test-rows (tuatara.defaults::org-agenda-day (tuatara.dates:day-number 2026 10 27)
                                                                                 :files (list (namestring path)) :log t)))))
      (true (member '("closed" "DONE Plain") rows :test #'equal) "~s" rows)
      (false (member '("scheduled" "Plain") rows :test #'equal) "~s" rows)
      (true (member '("scheduled" "Boxes") rows :test #'equal) "~s" rows)
      (true (member '("scheduled" "Parent") rows :test #'equal) "~s" rows)
      (true (member '("scheduled" "Timed") rows :test #'equal) "~s" rows)
      (false (member '("scheduled" "Ticked") rows :test #'equal) "~s" rows))))

(define-test (org clock-taken-up-only-when-its-line-is-there)
  ;; a clock left open whose line is gone by the time it is taken up: not said to run again, and
  ;; clocking out afterwards finds no clock, never an error
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "gone.org" dir))))
      (alexandria:write-string-into-file (format nil "* Gone~%") file)
      (setf tuatara.defaults::*org-clock* nil)
      (unwind-protect
           (let ((running :unset) (out :unset))
             (run-keys (list (lambda ()
                               (setf running (tuatara.defaults::org-clock-take-up
                                              (list (tuatara.defaults::make-org-clock
                                                     :buffer nil :path file :task "Gone"
                                                     :started (encode-universal-time 0 0 9 26 10 2026))))
                                     out (tuatara.defaults::org-clock-out-now))))
                       :width 80 :height 8)
             (false running)
             (false out)
             (false tuatara.defaults::*org-clock*)
             (false (search "runs again: Gone" (messages-text))))
        (setf tuatara.defaults::*org-clock* nil)))))

(define-test (org agenda-reminders)
  ;; a reminder (tag :reminder:) says Reminder: in the column of kinds, whether its time is a timestamp or SCHEDULED:;
  ;; one time, no duration; faint once past; a scheduled one stays on its day; a date alone is over after its day
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "reminders.org" dir))
           (tuatara.defaults::*org-agenda-files* (list (namestring file)))
           (tuatara.defaults::*org-agenda-time-grid* nil)
           (tuatara.defaults::*org-notify-tag* "notify")
           (today (tuatara.dates:day-number 2026 10 26)))
      (alexandria:write-string-into-file
       (format nil "* Ring Ngaio :reminder:notify:~%<2026-10-26 Mon 14:00-15:00>~%~
                    * Post the form :reminder:notify:~%SCHEDULED: <2026-10-26 Mon 09:00>~%~
                    * Water plants :reminder:~%<2026-10-26 Mon>~%~
                    * Away :reminder:~%<2026-10-25 Sun>--<2026-10-27 Tue>~%~
                    * Old scheduled :reminder:~%SCHEDULED: <2026-10-24 Sat 08:00>~%~
                    * Quiet :notify:~%<2026-10-26 Mon 14:00>~%")
       file)
      (flet ((faces (title now &optional (day today))
               (let ((tuatara.defaults::*org-now* now))
                 (loop for (pieces) in (tuatara.defaults::org-agenda-view-lines
                                        (list :kind :agenda :span :day :start day) 80)
                       when (search title (tuatara.defaults::org-agenda-pieces-text pieces))
                         return (loop for (text . face) in pieces
                                      unless (zerop (length (string-trim " " text)))
                                        collect (list (string-trim " " text) face))))))
        (let ((early (encode-universal-time 0 0 8 26 10 2026))
              (late (encode-universal-time 0 0 16 26 10 2026)))
          ;; from a timestamp: its start alone, no range; before its time in the colour of events
          (is equal '(("reminders:" :org-agenda-category) ("14:00......" :org-agenda-time) ("Reminder:" :org-agenda-event-kind)
                      ("Ring Ngaio" nil) (":reminder:notify:" :org-agenda-tags))
              (faces "Ring Ngaio" early))
          ;; from SCHEDULED:
          (is equal '("Reminder:" "Post the form") (mapcar #'first (subseq (faces "Post the form" early) 2 4)))
          ;; over: faint throughout
          (true (every (lambda (part) (eq (second part) :org-agenda-done)) (faces "Ring Ngaio" late)))
          (true (every (lambda (part) (eq (second part) :org-agenda-done)) (faces "Post the form" late)))
          ;; a date with no time: over after its day only
          (true (notany (lambda (part) (eq (second part) :org-agenda-done)) (faces "Water plants" late)))
          (true (every (lambda (part) (eq (second part) :org-agenda-done))
                       (faces "Water plants" late (1+ today))))
          ;; a range of days: its first day only
          (true (faces "Away" early (1- today)))
          (false (faces "Away" early today))
          ;; not carried forward as an undone scheduled task is
          (true (faces "Old scheduled" late (- today 2)))
          (false (faces "Old scheduled" late today))
          ;; kind text
          (let ((tuatara.defaults::*org-agenda-reminder-kind-text* ""))
            (false (find "Reminder:" (faces "Ring Ngaio" early) :key #'first :test #'string=)))
          (let ((tuatara.defaults::*org-agenda-reminder-kind-text* nil))
            (true (find "Event:" (faces "Ring Ngaio" early) :key #'first :test #'string=)))
          ;; told on the desktop with :notify:, not without
          (let ((now (encode-universal-time 0 0 14 26 10 2026)))
            (flet ((told (title)
                     (find title (mapcar #'second
                                         (tuatara.defaults::org-notify-due
                                          (let ((tuatara.defaults::*org-now* now))
                                            (tuatara.defaults::org-agenda-day today :files (list (namestring file))
                                                                                    :log nil :today today))
                                          now))
                           :test #'string=)))
              (true (told "Ring Ngaio"))
              (false (told "Water plants"))))
          (let ((tuatara.defaults::*org-reminder-tag* nil))
            (is equal "Event:" (first (third (faces "Ring Ngaio" early))))))))))

(define-test (org agenda-timed-reminder-once)
  ;; a reminder with a time of day is listed at its time alone, never again as one of the day's
  ;; entries with no time; one with a date alone is listed once with no time
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "reminders.org" dir))
           (tuatara.defaults::*org-agenda-files* (list (namestring file)))
           (day (tuatara.dates:day-number 2026 11 29))
           (tuatara.defaults::*org-now* (encode-universal-time 0 0 8 29 11 2026)))
      (alexandria:write-string-into-file
       (format nil "* Feed the cat :reminder:notify:~%SCHEDULED: <2026-11-29 Sun 18:00 +1w>~%~
                    * Water plants :reminder:~%SCHEDULED: <2026-11-29 Sun +1w>~%")
       file)
      (loop for (span start) in (list (list :day day) (list :week day) (list :week (+ day 7)) (list :day (+ day 7)))
            do (let ((lines (mapcar (lambda (line) (tuatara.defaults::org-agenda-pieces-text (first line)))
                             (tuatara.defaults::org-agenda-view-lines
                              (list :kind :agenda :span span :start start) 80))))
          (flet ((listed (title) (remove-if-not (lambda (line) (search title line)) lines)))
            (let ((title "Feed the cat"))
              (is = 1 (length (listed title)) "~a ~a: ~s" span title lines)
              (true (search "18:00" (first (listed title))) "~a ~a: ~s" span title (listed title)))
            (is = 1 (length (listed "Water plants")) "~a: ~s" span (listed "Water plants"))))))))

(define-test (org make-reminder)
  ;; org-make-reminder adds :reminder: and the tag *org-notify-tag* names, and asks for a date when there is none
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 26 10 2026))
        (tuatara.defaults::*org-notify-tag* "notify"))
    (let ((tuatara.defaults::*org-notify-tag* nil))
      (is string= (format nil "* Ring Ngaio :work:reminder:~%<2026-10-27 Tue 10:00>~%")
          (org-text-after "M-x o r g - m a k e - r e m i n d e r RET"
                          (format nil "* Ring Ngaio :work:~%<2026-10-27 Tue 10:00>~%"))))
    (is string= (format nil "* Ring Ngaio :work:reminder:notify:~%<2026-10-27 Tue 10:00>~%")
        (org-text-after "M-x o r g - m a k e - r e m i n d e r RET"
                        (format nil "* Ring Ngaio :work:~%<2026-10-27 Tue 10:00>~%")))
    (is string= (format nil "* Ring Ngaio :reminder:notify:~%SCHEDULED: <2026-10-27 Tue 10:00>~%")
        (org-text-after "M-x o r g - m a k e - r e m i n d e r RET 2 0 2 6 - 1 0 - 2 7 SPC 1 0 : 0 0 RET"
                        (format nil "* Ring Ngaio~%")))))

(define-test (org agenda-clock-keys-under-c-c)
  ;; the clock's keys in the agenda under C-c, capital letters as SPC a has them: C cancels the
  ;; clock, J goes to its task (J alone selects the next line), and C-c X cancels the task
  (flet ((key (sequence)
           (tuatara.command:lookup-key tuatara.defaults::*org-agenda-keymap*
                                       (tuatara.frontend:parse-key-sequence sequence))))
    (is eq 'tuatara.defaults::org-agenda-clock-cancel (key "C-c C"))
    (is eq 'tuatara.defaults::org-clock-goto (key "C-c J"))
    (is eq 'tuatara.defaults::org-agenda-cancel-task (key "C-c X"))
    (is eq 'tuatara.defaults::org-agenda-clock-in (key "C-c I"))
    (is eq 'tuatara.defaults::org-agenda-clock-out (key "C-c O"))
    (false (key "C-c C-x C"))
    (is eq 'tuatara.defaults::org-agenda-day-view (key "C-c D"))
    (is eq 'tuatara.defaults::org-agenda-year-view (key "C-c Y"))
    (is eq 'tuatara.defaults::org-agenda-week-view (key "C-c W"))
    (is eq 'tuatara.defaults::org-agenda-month-view (key "C-c M"))
    (dolist (letter '("I" "O" "C" "D" "Y" "w" "m"))
      (false (key letter) "~a" letter)))
  ;; in Org files the clock is under C-c C-x in capitals, C-c X cancels the task, and neither the
  ;; Emacs keys (C-c C-x C-i and the rest) nor C-c I, O, J and C are bound
  (flet ((key (sequence)
           (tuatara.command:lookup-key (tuatara.modes:mode-keymap 'tuatara.defaults::org-mode)
                                       (tuatara.frontend:parse-key-sequence sequence))))
    (is eq 'tuatara.defaults::org-clock-in (key "C-c C-x I"))
    (is eq 'tuatara.defaults::org-clock-out (key "C-c C-x O"))
    (is eq 'tuatara.defaults::org-clock-goto (key "C-c C-x J"))
    (is eq 'tuatara.defaults::org-clock-cancel (key "C-c C-x C"))
    (is eq 'tuatara.defaults::org-cancel-task (key "C-c X"))
    (is eq 'tuatara.export::org-macro-unwrap (key "C-c M"))
    (dolist (old '("C-c C-x C-i" "C-c C-x TAB" "C-c C-x C-o" "C-c C-x C-q" "C-c C-x C-j" "C-c I" "C-c O"
                   "C-c J" "C-c C"))
      (false (key old) "~a" old))))

(define-modal-test (org clock-goto-passes-bold-lines)
  ;; the task of a running clock is its headline, not a line of its text beginning with *bold*
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "bold.org" dir)))
          (tuatara.defaults::*org-clock* nil))
      (alexandria:write-string-into-file
       (format nil "* Other~%* Write the minutes~%*Bold* words~%:LOGBOOK:~%CLOCK: [2026-10-26 Mon 14:40]~%:END:~%") file)
      (unwind-protect
           (let ((tuatara-user:*org-agenda-files* (list file))
                 (tuatara.defaults::*org-now* (encode-universal-time 0 55 14 26 10 2026)))
             (multiple-value-bind (f editor) (run-keys "C-x a j" :width 80 :height 12)
               (declare (ignore f))
               (is string= "* Write the minutes" (org-line-of-point editor))))
        (setf tuatara.defaults::*org-clock* nil)
        (let ((buffer (tuatara.buffer:find-buffer "bold.org")))
          (when buffer (tuatara.buffer:buffer-mark-saved buffer) (tuatara.buffer:kill-buffer buffer)))))))

(define-test (org agenda-file-functions-on-the-editor-thread)
  ;; a package's agenda-file function is called on the editor's thread alone, never on one working the agenda out
  (with-test-directory (dir)
    (let ((added (namestring (merge-pathnames "added.org" dir)))
          (threads '()) (editor nil) (seen nil)
          ;; set where the agenda's own thread sees them too, put back after
          (was (list tuatara.defaults::*org-agenda-files-added* tuatara.defaults::*org-agenda-files-added-seconds*
                     tuatara:*org-agenda-file-functions*)))
      (alexandria:write-string-into-file (format nil "* Added~%") added)
      (unwind-protect
           (progn
             (setf tuatara.defaults::*org-agenda-files-added* nil
                   tuatara.defaults::*org-agenda-files-added-seconds* 0
                   tuatara:*org-agenda-file-functions*
                   (list (lambda () (push sb-thread:*current-thread* threads) (list added))))
             (run-keys (list (lambda ()
                               (setf editor sb-thread:*current-thread*)
                               (sb-thread:join-thread
                                (tuatara.defaults::org-agenda-in-background
                                 "tuatara test agenda"
                                 (lambda (snapshot)
                                   (declare (ignore snapshot))
                                   (setf seen (tuatara.defaults::org-agenda-files-added)))))))
                       :width 80 :height 12))
        (setf tuatara.defaults::*org-agenda-files-added* (first was)
              tuatara.defaults::*org-agenda-files-added-seconds* (second was)
              tuatara:*org-agenda-file-functions* (third was)))
      (true threads)
      (true (every (lambda (thread) (eq thread editor)) threads))
      (is equal (list added) seen))))

(define-test (org notify-goes-on-after-its-thread-fails-early)
  ;; a notifications thread that ends before its work begins (its snapshot failed) leaves the tick free to start
  ;; another, rather than busy for the rest of the session
  (let* ((tuatara.defaults::*org-notify-tag* "notify")
         (kept (copy-list tuatara.defaults::**org-notify-state**))
         (started 0))
    (sb-int:encapsulate 'tuatara.defaults::org-agenda-snapshot-with 'failing
                        (lambda (function &rest arguments)
                          (declare (ignore function arguments))
                          (error "no snapshot here")))
    (sb-int:encapsulate 'tuatara.defaults::org-agenda-in-background 'counted
                        (lambda (function &rest arguments) (incf started) (apply function arguments)))
    (unwind-protect
         (progn
           (setf tuatara.defaults::**org-notify-state** (list nil 0))
           (tuatara.defaults::org-notify-tick nil)
           (let ((thread (first tuatara.defaults::**org-notify-state**)))
             (when (typep thread 'sb-thread:thread) (sb-thread:join-thread thread :default nil :timeout 4)))
           ;; time to look again, nothing told yet
           (setf (second tuatara.defaults::**org-notify-state**) 0
                 (fourth tuatara.defaults::**org-notify-state**) 0)
           (tuatara.defaults::org-notify-tick nil)
           (let ((thread (first tuatara.defaults::**org-notify-state**)))
             (when (typep thread 'sb-thread:thread) (sb-thread:join-thread thread :default nil :timeout 4)))
           (is = 2 started))
      (sb-int:unencapsulate 'tuatara.defaults::org-agenda-in-background 'counted)
      (sb-int:unencapsulate 'tuatara.defaults::org-agenda-snapshot-with 'failing)
      (setf tuatara.defaults::**org-notify-state** kept))))

(define-test (org repeat-of-a-day-past-the-months-end)
  ;; 31 January a month on is 3 March: on 1 and 2 March that is the next repeat, and 31 January the one before
  (let* ((ts (tuatara.defaults::org-read-ts "<2026-01-31 Sat +1m>"))
         (repeater (list ts 1 #\m (tuatara.defaults::org-ts-day-number ts))))
    (dolist (day '(1 2))
      (let ((current (tuatara.dates:day-number 2026 3 day)))
        (is = (tuatara.dates:day-number 2026 3 3) (tuatara.defaults::org-repeat-day repeater current :future))
        (is = (tuatara.dates:day-number 2026 1 31) (tuatara.defaults::org-repeat-day repeater current :past))))
    (is = (tuatara.dates:day-number 2026 3 3)
        (tuatara.defaults::org-repeat-day repeater (tuatara.dates:day-number 2026 3 3) :past))
    (is = (tuatara.dates:day-number 2026 3 31)
        (tuatara.defaults::org-repeat-day repeater (tuatara.dates:day-number 2026 3 4) :future))))

(define-test (org deadline-lines-know-their-days)
  ;; a deadline by rule is drawn as a plain one is, imminent on its day and after; a line stands for one time of
  ;; a series on the deadline's own day by its days, not the words it shows
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "due.org" dir))
           (tuatara.defaults::*org-agenda-files* (list (namestring file)))
           (tuatara.defaults::*org-now* (encode-universal-time 0 0 9 27 10 2026))
           (today (tuatara.dates:day-number 2026 10 27)))
      (alexandria:write-string-into-file
       (format nil "* TODO Plain~%DEADLINE: <2026-10-27 Tue>~%* TODO Ruled~%DEADLINE: <%%(diary-cyclic 7 10 27 2026)>~%~
                    * TODO Soon~%DEADLINE: <2026-10-29 Thu>~%")
       file)
      (flet ((item (title day)
               (find-if (lambda (item) (and (search title (tuatara.defaults::org-item-title item))
                                            (tuatara.defaults::org-item-type-in item "deadline" "upcoming-deadline")))
                        (tuatara.defaults::org-agenda-day day :files (list (namestring file)) :log nil))))
        (let ((plain (item "Plain" today)) (ruled (item "Ruled" today)) (soon (item "Soon" today))
              (next-time (item "Ruled" (+ today 7))))
          (is eq :org-imminent-deadline (tuatara.defaults::org-agenda-deadline-face plain))
          (is eq :org-imminent-deadline (tuatara.defaults::org-agenda-deadline-face ruled))
          (is eql 2 (tuatara.defaults::org-item-deadline-days soon))
          (true (tuatara.defaults::org-agenda-item-occurrence ruled))
          (true (tuatara.defaults::org-agenda-item-occurrence next-time))
          (false (tuatara.defaults::org-agenda-item-occurrence soon))
          ;; the words shown are not read
          (setf (tuatara.defaults::org-item-extra plain) "Due:")
          (true (tuatara.defaults::org-agenda-item-occurrence plain)))))))

(define-test (org snapshot-of-other-files-not-the-agenda)
  ;; work given a snapshot of files other than the agenda's (refile targets) still finds the agenda files in
  ;; force; work given the agenda's finds the snapshot's
  (with-test-directory (dir)
    (let* ((agenda (namestring (merge-pathnames "agenda.org" dir)))
           (other (namestring (merge-pathnames "other.org" dir)))
           (tuatara.defaults::*org-agenda-files* (list agenda)))
      (alexandria:write-string-into-file (format nil "* A~%") agenda)
      (alexandria:write-string-into-file (format nil "* B~%") other)
      (is equal (list agenda)
          (funcall (tuatara.defaults::org-agenda-work (lambda () (tuatara.defaults::org-agenda-file-paths))
                                                      :paths (list other))))
      (is equal (list other)
          (funcall (tuatara.defaults::org-agenda-work (lambda () (mapcar #'first tuatara.defaults::*org-agenda-snapshot*))
                                                      :paths (list other))))
      (is equal (list agenda)
          (funcall (tuatara.defaults::org-agenda-work (lambda () (tuatara.defaults::org-agenda-file-paths))))))))

(define-test (org hourly-repeat-on-a-whole-day-gap)
  ;; every 48 hours from 1 November: on 2 November the repeat before is 1 November itself, the next 3 November
  (let* ((ts (tuatara.defaults::org-read-ts "<2026-11-01 Sun +48h>"))
         (repeater (list ts 48 #\h (tuatara.defaults::org-ts-day-number ts)))
         (current (tuatara.dates:day-number 2026 11 2)))
    (is = (tuatara.dates:day-number 2026 11 1) (tuatara.defaults::org-repeat-day repeater current :past))
    (is = (tuatara.dates:day-number 2026 11 3) (tuatara.defaults::org-repeat-day repeater current :future))
    (is = (tuatara.dates:day-number 2026 11 3)
        (tuatara.defaults::org-repeat-day repeater (tuatara.dates:day-number 2026 11 3) :past))))

(define-test (org timestamp-by-rule-replaces-the-one-at-point)
  ;; C-c . on a timestamp answered with a date by rule puts it in that timestamp's place, never inside it
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 12 23 10 2026)))
    (is string= (format nil "* A <%%(diary-float t 1 1)>~%")
        (org-text-after (format nil "C-e C-b C-b C-c . ~a RET" (typed-keys "first monday every month"))
                        (format nil "* A <2026-10-05 Mon>~%")))))

(define-test (org notify-before-property-in-words)
  ;; an entry's NOTIFY_BEFORE is read as the setting reads a time: minutes alone or with a unit; anything else is
  ;; passed over for the setting's minutes
  (let ((tuatara.defaults::*org-notify-before* 10))
    (flet ((before (value)
             (with-functions-replaced ((tuatara.defaults::agenda-entry-property-value
                                        (lambda (entry name) (declare (ignore entry name)) value)))
               (tuatara.defaults::org-notify-minutes-before nil))))
      (is = 30 (before "30"))
      (is = 15 (before "15m"))
      (is = 60 (before "1h"))
      (is = 90 (before "1h30m"))
      (is = 10 (before "90s"))
      (is = 10 (before "-5"))
      (is = 10 (before "soon"))
      (is = 10 (before nil)))))

(define-test (org repeat-menu-target-cleared-when-left)
  ;; C-g leaves the repeat menu: what it would have written, and the buffer that holds, are not kept
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 12 23 10 2026)))
    (run-keys "M-x o r g - m o d e RET C-c C-s C-r C-g" :text (format nil "* TODO Thing~%"))
    (false tuatara.defaults::*repeat-menu-target*)))

(defun agenda-lines-of (text day today)
  "The lines the agenda has on DAY, today being TODAY (day numbers), of a file holding TEXT, each (TYPE TIME TITLE)."
  (uiop:with-temporary-file (:pathname path :type "org")
    (alexandria:write-string-into-file text path :if-exists :supersede)
    (let ((tuatara.defaults::*org-now* (tuatara.dates:day-universal-time today 12 0)))
      (mapcar (lambda (item) (list (tuatara.defaults::org-item-type item) (tuatara.defaults::org-item-time item)
                                   (tuatara.defaults::org-item-title item)))
              (tuatara.defaults::org-agenda-day day :files (list (namestring path)) :today today :log t)))))

(define-test (org agenda-repeating-reminder-on-its-days)
  ;; a scheduled reminder that repeats is listed at its time on each day it comes, today too, and is never
  ;; carried forward to the days between
  (let ((today (tuatara.dates:day-number 2026 12 20)))
    (dolist (date '("<2026-12-13 Sun 09:00 +1w>" "<%%(diary-float t 0 3) 09:00>"))
      (is equal '(("Water plants" 900))
          (mapcar (lambda (line) (list (third line) (second line)))
                  (agenda-lines-of (format nil "* Water plants :reminder:~%SCHEDULED: ~a~%" date) today today))
          "~a" date))
    (loop for ahead in '(1 7 8 14)
          for listed in '(0 1 0 1)
          do (is = listed (length (agenda-lines-of (format nil "* Water plants :reminder:~%~
                                                               SCHEDULED: <2026-12-13 Sun 09:00 +1w>~%")
                                                   (+ today ahead) today))
                 "~d days on" ahead))
    (is = 0 (length (agenda-lines-of (format nil "* Water plants :reminder:~%SCHEDULED: <2026-12-13 Sun 09:00 +1w>~%")
                                     (1+ today) (1+ today))))))

(define-test (org agenda-done-by-the-files-own-keyword)
  ;; a repeating task noted done by the file's own keyword is in the log as one noted DONE is; one cancelled is not
  (flet ((task (title state)
           (format nil "* TODO ~a~%SCHEDULED: <2026-12-27 Sun +1w>~%- State \"~a\"   from \"TODO\"       ~
                        [2026-12-20 Sun 10:00]~%"
                   title state)))
    (let ((today (tuatara.dates:day-number 2026 12 20)))
      (is equal '("FINISHED A" "DONE B")
          (mapcar #'third (agenda-lines-of (format nil "#+TODO: TODO WAIT | FINISHED DONE CANCELLED~%~a~a~a~a"
                                                   (task "A" "FINISHED") (task "B" "DONE") (task "C" "WAIT")
                                                   (task "D" "CANCELLED"))
                                           today today))))))

(define-test (org notice-before-midnight)
  ;; an entry soon after midnight is told its minutes before, on the day before; told once for its day
  (uiop:with-temporary-file (:pathname path :type "org")
    (alexandria:write-string-into-file
     (format nil "* Train :notify:~%<2026-12-21 Mon 00:05>~%* Trip :notify:~%:PROPERTIES:~%:NOTIFY_BEFORE: 50h~%:END:~%~
                  <2026-12-24 Thu 10:00>~%* TODO Untagged~%SCHEDULED: <2026-12-21 Mon 00:05>~%")
     path :if-exists :supersede)
    (let ((tuatara.defaults::*org-notify-tag* "notify") (tuatara.defaults::*org-notify-before* 10)
          (files (list (namestring path))))
      (flet ((due (minute hour day)
               (let* ((now (encode-universal-time 0 minute hour day 12 2026)) (tuatara.defaults::*org-now* now))
                 (multiple-value-list
                  (tuatara.defaults::org-notify-due (tuatara.defaults::org-notify-items files now) now)))))
        (clrhash tuatara.defaults::**org-notify-sent**)
        (destructuring-bind (told next) (due 50 23 20)
          (is equal '() told)
          (is = (encode-universal-time 0 55 23 20 12 2026) next "the next look is as the notice begins"))
        (let ((told (first (due 56 23 20))))
          (is equal '("Train") (mapcar #'second told))
          (true (uiop:string-prefix-p "00:05, in 9 min" (third (first told))))
          (setf (gethash (first (first told)) tuatara.defaults::**org-notify-sent**) t)
          (is equal '() (first (due 1 0 21)) "not told again after midnight"))
        (clrhash tuatara.defaults::**org-notify-sent**)
        (let ((told (first (due 0 9 22))))
          (is equal '("Trip") (mapcar #'second told))
          (true (uiop:string-prefix-p "10:00, in 2 days 1 hour" (third (first told))) "~s" told))
        ;; a notice without end, as a file from anywhere may ask for, has a year of days worked out and no more
        (with-functions-replaced ((tuatara.defaults::org-notify-minutes-before (constantly (expt 10 12)))
                                  (tuatara.defaults::org-agenda-day (lambda (day &rest more)
                                                                      (declare (ignore more))
                                                                      (list day))))
          (is = 367 (length (tuatara.defaults::org-notify-items files (encode-universal-time 0 0 9 22 12 2026)))))))))

(define-test (org agenda-file-too-large-said-once)
  ;; a file past the limit is refused once, not each time the agenda is drawn, and waits on nothing
  (uiop:with-temporary-file (:pathname path :type "org")
    (alexandria:write-string-into-file (format nil "* TODO A~%") path :if-exists :supersede)
    (let ((tuatara.defaults::*org-file-read-limit* 4) (path (namestring path)) (reads 0))
      (unwind-protect
           (with-functions-replaced ((tuatara.defaults::org-read-file-text
                                      (lambda (path) (declare (ignore path)) (incf reads) nil)))
             (dotimes (i 3) (is equal '() (tuatara.defaults::org-agenda-entries path)))
             (is = 1 reads)
             (let ((tuatara.defaults::*org-agenda-at-once* 0))
               (true (tuatara.defaults::org-agenda-files-read-soon-p (list path)))))
        (remhash path tuatara.defaults::*org-agenda-file-cache*)))))

(define-test (org agenda-files-forgotten-on-the-editors-thread-alone)
  ;; asking for the agenda files away from the editor's thread lets go of nothing the agenda keeps
  (with-test-directory (dir)
    (let ((tuatara.defaults::*org-agenda-files* (list (namestring dir)))
          (tuatara.defaults::*org-agenda-paths-kept* nil))
      (setf (gethash "/nowhere/else.org" tuatara.defaults::*org-agenda-file-cache*) (list :key nil nil nil))
      (unwind-protect
           (let ((files tuatara.defaults::*org-agenda-files*) (editor-thread sb-thread:*current-thread*))
             (sb-thread:join-thread
              (sb-thread:make-thread (lambda ()
                                       (let ((tuatara.defaults::*org-agenda-files* files)
                                             (tuatara.command::*running-editor* (cons nil editor-thread)))
                                         (tuatara.defaults::org-agenda-file-paths)))))
             (true (gethash "/nowhere/else.org" tuatara.defaults::*org-agenda-file-cache*)))
        (remhash "/nowhere/else.org" tuatara.defaults::*org-agenda-file-cache*)))))

(define-test (org mapped-text-copied-once)
  ;; a file mapped from disk and edited is copied for another thread once while its text stays the same
  (let ((buffer (tuatara.buffer:make-buffer "mapped" :text (format nil "* TODO A~%"))))
    (tuatara.buffer:buffer-insert buffer 0 (format nil "x~%"))
    (setf (tuatara.buffer:buffer-mapping buffer) :mapped)
    (unwind-protect
         (let ((text (tuatara.defaults::org-open-text buffer)))
           (true (eq text (tuatara.defaults::org-open-text buffer)))
           (tuatara.buffer:buffer-insert buffer 0 "y")
           (is string= (format nil "yx~%* TODO A~%") (tuatara.defaults::org-open-text buffer)))
      (setf (tuatara.buffer:buffer-mapping buffer) nil))))

(define-test (org dates-checked-by-command)
  ;; org-agenda-check-dates shows the entries whose dates look wrong, and none where none do; the files are
  ;; left as they are
  (with-test-directory (dir)
    (let ((file (tuatara.io:native (merge-pathnames "d.org" dir)))
          (wrong (format nil "* TODO Test Event~%<2026-10-25 Sun>~%"))
          (fine (format nil "* Fine event~%<2026-10-27 Tue 14:00>~%")))
      (loop for (text shown) in (list (list (concatenate 'string wrong fine) '("Dates to look at: 1" "Test Event"))
                                      (list fine '("Dates to look at: 0"))
                                      (list "" '("Dates to look at: 0")))
            do (alexandria:write-string-into-file text file :if-exists :supersede)
               (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 9 26 10 2026))
                     (tuatara-user:*org-agenda-files* (list file))
                     (tuatara.defaults::*modal-editing* nil))
                 (multiple-value-bind (f editor)
                     (run-keys (command-keys "org-agenda-check-dates") :width 140 :height 16)
                   (declare (ignore editor))
                   (dolist (words shown)
                     (true (tuatara.frontend.fake:fake-frame-showing f words) "~a" words))
                   (false (tuatara.frontend.fake:fake-frame-showing f "Fine event"))))
               (is string= text (alexandria:read-file-into-string file))
               (forget-file-buffers)))))
