;;;; lisp/org/agenda-view.lisp --- Org's agenda shown: the week, the TODO list, matches, and views of your own.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; org-agenda (C-x a a) asks which view to show and shows it in *Org Agenda*, laid
;;;; out as Org lays its agenda out, line for line: the days of the span under
;;;; their dates, each entry after its category, time and kind (Scheduled:, In
;;;; 3 d.:), its tags at the window's edge; today's time grid and the time now;
;;;; the TODO list and the entries a match selects under their headers. The
;;;; lines are what agenda.lisp lists; the buffer is drawn again when an agenda
;;;; file changes, in a buffer or on disk. It is a list as every list is
;;;; (SHOW-LIST-TEXT), so that search filters narrow it.

(in-package #:tuatara.defaults)

(define-setting *org-agenda-span* :week
  "How many days \\[org-agenda]'s agenda shows.
- :day, :week, :month, :year: one day, a week, a month or a year.
- a whole number: that many days."
  :values (or (member :day :week :month :year) (integer 1 *)))

(define-setting *org-agenda-start-on-weekday* 1
  "The day a week's agenda starts on.
- 1 to 6: Monday to Saturday.
- 7 or 0: Sunday.
- nil: today."
  :values (or (member nil) (integer 0 7)))

(defun org-agenda-time-grid-p (grid)
  "True when GRID can be *ORG-AGENDA-TIME-GRID*, (WHEN TIMES AFTER-TIME LINE), its
last parts left out or not."
  (and (alexandria:proper-list-p grid) (<= (length grid) 4)
       (destructuring-bind (&optional when times after line) grid
         (declare (ignore after))
         (and (alexandria:proper-list-p when) (alexandria:proper-list-p times) (every #'realp times)
              (typep line '(or null string))))))

(define-setting *org-agenda-time-grid*
  '((:daily :today :require-timed) (800 1000 1200 1400 1600 1800 2000) " ┄┄┄┄┄ " "┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄")
  "Today's time grid in the agenda, lines at set times of the day.
- nil: no grid.
- (WHEN TIMES AFTER-TIME LINE): a grid. WHEN holds :daily for a grid on every
  day of a day's agenda, :today for one on today, :weekly for one on every
  day of an agenda of any span, :require-timed for none on a day with no
  entry at a time of day. TIMES are the times of the grid's lines (800 for
  8:00). AFTER-TIME is what follows a time, on the grid's lines and the
  entries' alike. LINE is the grid's line."
  :values (or (member nil) (such "a grid, (WHEN TIMES AFTER-TIME LINE)" org-agenda-time-grid-p)))

(define-setting *org-agenda-category-width* 12
  "How wide the agenda's first column is, in columns.
The column holds the category (the file's name, or its #+CATEGORY:) and a
colon; a longer one is cut short with …, so that every line's time and text
stand in one column."
  :values (integer 3 *))

(defun org-agenda-category-column (category)
  "CATEGORY and a colon, *ORG-AGENDA-CATEGORY-WIDTH* columns wide: filled out
with spaces, or cut short with … when longer (TUATARA.DISPLAY:FIT-COLUMNS),
wide characters counted as the columns they take."
  (let* ((width *org-agenda-category-width*)
         (shown (concatenate 'string (values (tuatara.display:fit-columns (princ-to-string category) '() (1- width)))
                             ":")))
    (concatenate 'string shown (spaces (- width (tuatara.display:string-columns shown))))))

(define-setting *org-agenda-untimed-text* "all day"
  "What the agenda's time column says, faint, on a line with no time of day.
- text: that text, \"all day\" as standard, so that every line's kind and
  text stand in one column.
- \"\": the column left empty, lined up all the same.
- nil: the column left out, the line's text where the time would have
  been."
  :values (or (member nil) string))

(define-setting *org-agenda-event-kind-text* "Event:"
  "What the agenda's column of kinds says on the line of an event.
The column of kinds says Scheduled:, Deadline: and the like; an event is a
date in the text of an entry with no TODO keyword (:org-agenda-event-kind).
This way every line says what it is and its heading stands in one column.
Kinds shorter than the column are filled out to it.
- text: that text. The standard text is Event:.
- \"\": the column left empty, lined up all the same.
- nil: the column left out, for events and tasks alike
  (*ORG-AGENDA-TASK-KIND-TEXT*), the heading where the kind would have
  been."
  :values (or (member nil) string))

(define-setting *org-agenda-task-kind-text* "Task:"
  "What the agenda's column of kinds says on the line of a date in a task's text.
A task is an entry with a TODO keyword; this is for a date in its text, not
on its SCHEDULED: or DEADLINE: line. Whether the column is there at all is
said by *ORG-AGENDA-EVENT-KIND-TEXT*.
- text: that text, told apart from an event's. The standard text is Task:.
- nil: the event's text."
  :values (or (member nil) string))

(define-setting *org-agenda-reminder-kind-text* "Reminder:"
  "What the agenda's column of kinds says on the line of a reminder.
A reminder is a heading tagged :reminder: (*ORG-REMINDER-TAG*), its time a
date in its text or its SCHEDULED:. It has one time and no duration: a range
of times or of days is shown at its start only. Once its time has passed its
line is faint, as an event's that is over; a reminder with a date and no time
is over at the end of its day.
- text: that text. The standard text is Reminder:.
- \"\": the column left empty, lined up all the same.
- nil: the event's text (*ORG-AGENDA-EVENT-KIND-TEXT*)."
  :values (or (member nil) string))

(define-setting *org-agenda-current-time-string* "← now ───────────────────────────────────────────────"
  "The line that shows the time now in today's time grid.
- text: the line.
- nil: no such line."
  :values (or (member nil) string))

(define-setting *org-agenda-refresh-minutes* 10
  "How often an agenda shown is drawn again by itself, in minutes.
Drawn again, the time now in its grid and the days left to deadlines stay
true. It is drawn again just after midnight too, whenever an agenda file
changes, in a buffer or on disk, and in the minute a line changes: a reminder
turning faint at its time, an event once its end has passed, or the line of
the time now moving past another line.
- a time: minutes, or words such as \"30m\" or \"1h\"; 10 as standard.
- nil: only at midnight, when a file changes and when a line does."
  :values (or (member nil) (minutes 1 *)))

(defun org-agenda-custom-command-p (entry)
  "True when ENTRY can be an entry of *ORG-AGENDA-CUSTOM-COMMANDS*, (KEY
DESCRIPTION TYPE MATCH :header HEADER)."
  (and (alexandria:proper-list-p entry)
       (handler-case (destructuring-bind (key description type match &key header) entry
                       (declare (ignore description header))
                       (and key (typep key '(or string character symbol))
                            (member type '(:tags-todo :tags :todo))
                            (typep match '(or string symbol))
                            t))
         (error () nil))))

(define-setting *org-agenda-custom-commands*
  '(("u" "Untagged tasks" :tags-todo "-{.*}" :header "Untagged tasks"))
  "Views of your own that \\[org-agenda] offers beside its own.
Each is (KEY DESCRIPTION TYPE MATCH :header HEADER). TYPE is one of these:
- :tags-todo: the tasks not done that MATCH, an Org match, selects.
- :tags: every headline it selects.
- :todo: the tasks with the keyword MATCH.

HEADER, when given, is the line above them. The standard one is u, the tasks
with no tag: -{.*}."
  :values (list-of (such "(KEY DESCRIPTION TYPE MATCH :header HEADER)" org-agenda-custom-command-p)))

(define-major-mode org-agenda-mode special-mode
  "The agenda: the days of a span with their entries, the TODO list, or the
entries a match selects (\\[org-agenda]). \\<org-agenda-mode>\\[org-agenda-switch-to] opens the entry on the line and
\\[org-agenda-goto] shows it in the other window; \\[org-agenda-later] and \\[org-agenda-earlier]
go to the next and the previous span, \\[org-agenda-goto-today] to today, \\[org-agenda-day-view] shows a
day; \\[org-agenda-log-mode] lists what was closed and clocked too; \\[revert-buffer] draws it again
from the agenda files as they are, \\[quit-window] leaves. It is drawn again by itself
too when an agenda file changes, in a buffer or on disk, every
*org-agenda-refresh-minutes* minutes, just after midnight and in the minute a
line changes: a reminder turning faint at its time, an event once its end has
passed, the line of the time now moving past another.
\\`C-x a w', \\`C-x a m' and \\`C-x a y' show a week, a month and a year.
\\[search-filter-regex] narrows the agenda to the entries whose lines match what is typed, as
in every list, each date shown over the entries left under it and hidden with
none; the commands work on the entry on the line as before. The filters stay
while the agenda is drawn again (\\[revert-buffer], \\[org-agenda-log-mode], by itself) and go
when it shows another view or span.
\\<*tuatara-list-keymap*>\\[next-line] and \\[previous-line] move a line, \\[select-lines] selects lines and
\\[copy-selection-or-char] copies them; the keys that move by words or select parts of lines are not bound here."
  :lighter "Org-Agenda" :interactive nil)

(defmethod mode-wraps-p ((mode org-agenda-mode))
  "The agenda is laid out by the row, a line each: its lines never wrap."
  nil)

(defvar *org-agenda-keymap* (mode-keymap 'org-agenda-mode)
  "Keys of the agenda (org-agenda-mode's keymap).")

;;; Days and weeks

(defun org-agenda-date-line (day)
  "The line of the date DAY heads its entries with: the weekday, the day, the
month and the year, as in \"Monday     28 September 2026 W40\", with the ISO
week number on Mondays."
  (multiple-value-bind (year month dom) (day-date day)
    (format nil "~10a ~2d ~a ~4d~@[ W~2,'0d~]" (aref *weekday-names* (weekday day)) dom
            (aref *month-names* (1- month)) year
            (and (= (weekday day) 1) (nth-value 1 (iso-week day))))))

(defun org-agenda-span-days (span start)
  "How many days SPAN shows from the day START: 1 for :day, 7 for :week, the
days of START's month or year for :month and :year, or SPAN itself."
  (multiple-value-bind (year month) (day-date start)
    (case span
      (:day 1)
      (:week 7)
      (:month (month-length year month))
      (:year (if (leap-year-p year) 366 365))
      (t span))))

(defun org-agenda-span-start (span day)
  "The first day of the span SPAN holding the day DAY: DAY for a day, the week's
first day (*ORG-AGENDA-START-ON-WEEKDAY*), the first of the month or the year."
  (multiple-value-bind (year month) (day-date day)
    (case span
      (:week (if *org-agenda-start-on-weekday*
                 (week-start day *org-agenda-start-on-weekday*)
                 day))
      (:month (day-number year month 1))
      (:year (day-number year 1 1))
      (t day))))

(defun org-agenda-span-name (span)
  "SPAN's name in the agenda's first line: Day, Week, Month, Year, or 8 days."
  (case span (:day "Day") (:week "Week") (:month "Month") (:year "Year") (t (format nil "~d days" span))))

;;; Lines

(defun org-time-text (time)
  "The time of day TIME (930) written as the agenda writes it: 9:30."
  (multiple-value-bind (hour minute) (org-time-hour-minute time)
    (format nil "~d:~2,'0d" hour minute)))

(defun org-agenda-time-column (time end)
  "The agenda's time column for an entry at TIME ending at END (or NIL):
14:00-15:00, or 8:00 at the right of five columns followed by the time grid's
AFTER-TIME, twelve columns wide."
  (let ((text (if end
                  (format nil "~5@a-~a" (org-time-text time) (org-time-text end))
                  (format nil "~5@a~a" (org-time-text time) (or (third *org-agenda-time-grid*) "......")))))
    (format nil "~12a" text)))

(defun org-agenda-tags-text (entry)
  "ENTRY's tags as the agenda shows them: home inherited and work its own as
:home::work:, home inherited and none its own as :home::, its own alone as
:work:; NIL for none. A list item's checkbox kept as a task has no tags of its
own, only those of its headline: :home:, nothing after them."
  (let* ((local (agenda-entry-local-tags entry))
         (inherited (remove-if (lambda (tag) (member tag local :test #'string=)) (agenda-entry-tags entry))))
    (cond ((and (null inherited) (null local)) nil)
          ((eq (agenda-entry-kind entry) :checkbox) (format nil ":~{~a~^:~}:" (agenda-entry-tags entry)))
          ((null inherited) (format nil ":~{~a~^:~}:" local))
          (t (format nil ":~{~a~^:~}::~{~a:~}" inherited local)))))

(defun org-agenda-item-text (item)
  "The text of the agenda line ITEM: its entry's headline as written, its
keyword and priority, without its tags, its time taken out where the time
column shows it."
  (let* ((entry (org-item-entry item))
         (heading (org-headline-without-tags (agenda-entry-heading entry)))
         (raw (agenda-entry-title entry)))
    (cond ((org-item-type-in item "closed" "clock") heading)
          ;; a repeating task done that day, its keyword the done one it was given
          ((org-item-type-in item "repeat-done" "cancelled" "moved" "check") (org-item-title item))
          ((and (<= (length raw) (length heading)) (string= raw heading :start2 (- (length heading) (length raw))))
           (concatenate 'string (subseq heading 0 (- (length heading) (length raw))) (org-item-title item)))
          (t (org-item-title item)))))

(defun org-agenda-deadline-face (item)
  "The face of a deadline line: imminent on its day and after, upcoming in the
second half of its warning (the deadline's own, else
*ORG-DEADLINE-WARNING-DAYS*), distant before; a deadline by rule as a plain
one."
  (let* ((own-warning (second (getf (agenda-entry-facts (org-item-entry item)) :deadline)))
         (fraction (- 1 (/ (or (org-item-deadline-days item) 0)
                           (max 1 (or own-warning *org-deadline-warning-days*))))))
    (cond ((>= fraction 1) :org-imminent-deadline)
          ((>= fraction 1/2) :org-upcoming-deadline)
          ((>= fraction 0) :org-upcoming-distant-deadline))))

(defun org-agenda-reminder-item-p (item)
  "True when ITEM is the line of a reminder (ORG-REMINDER-ENTRY-P) on its day."
  (and (org-item-type-in item "scheduled" "past-scheduled" "timestamp" "block")
       (org-reminder-entry-p (org-item-entry item))))

(defun org-agenda-item-over-at (item today)
  "When the agenda line ITEM, today being TODAY, is over: T when it already
is by its day, the time of day today (1427) once past whose minute it is, or
NIL when it is not over by the end of today or is neither a reminder nor an
event. A reminder (ORG-AGENDA-REMINDER-ITEM-P) is over from its own minute,
as it is told then: one at 22:55 gives 22:54, one at 00:00 T. An
event (a timestamp or a range of days of an entry that is no task) is over
after its end, else its start; a range's line today only on its last day,
whose time is its end. A time range that ends before it starts
\(22:00-06:00) ends on the next day."
  (let ((entry (org-item-entry item))
        (time (org-item-time item)))
    (cond ((org-agenda-reminder-item-p item)
           (let ((day (org-item-day item)))
             (cond ((< day today) t)
                   ((and (= day today) time)
                    (multiple-value-bind (hour minute) (org-time-hour-minute time)
                      (let ((before (+ (* 60 hour) minute -1)))
                        (if (minusp before) t (org-time-number (floor before 60) (mod before 60)))))))))
          ((and (org-item-type-in item "timestamp" "block") (null (agenda-entry-todo entry)))
           (let* ((blockp (org-item-type-in item "block"))
                  (day (+ (org-item-day item)
                          (if (and (not blockp) (org-time-overnight-p time (org-item-end item))) 1 0))))
             (cond ((< day today) t)
                   ((and (= day today) time)
                    (if blockp
                        (and (loop for (nil nil first last) in (getf (agenda-entry-facts entry) :ranges)
                                   thereis (and (= last today) (< first today)))
                             time)
                        (or (org-item-end item) time)))))))))

(defun org-agenda-over-p (item today)
  "True when the reminder or event line ITEM is over, today being TODAY
\(ORG-AGENDA-ITEM-OVER-AT): by its day, or today with its time past the
minute now."
  (let ((at (org-agenda-item-over-at item today)))
    (or (eq at t) (and at (< at (org-agenda-now-time (org-now)))))))

(defun org-agenda-item-face (item today)
  "The face of the agenda line ITEM, today being TODAY, by what it is: done,
scheduled, a deadline, an event; a reminder or an event that is over faint,
as one done (ORG-AGENDA-OVER-P)."
  (cond ((org-item-type-in item "closed" "repeat-done" "cancelled" "moved") :org-agenda-done)
        ((org-item-type-in item "clock") :org-agenda-calendar-event)
        ((org-item-type-in item "todo" "tagsmatch") nil)
        ((org-item-type-in item "check") :warning)
        ((org-done-p (org-item-entry item)) :org-agenda-done)
        ((org-agenda-reminder-item-p item)
         (if (org-agenda-over-p item today) :org-agenda-done :org-agenda-calendar-event))
        ((org-item-type-in item "past-scheduled") :org-scheduled-previously)
        ((org-item-type-in item "scheduled") (if (eql (org-item-day item) today) :org-scheduled-today :org-scheduled))
        ((org-item-type-in item "deadline" "upcoming-deadline") (org-agenda-deadline-face item))
        ((org-agenda-over-p item today) :org-agenda-done)
        (t :org-agenda-calendar-event)))

(defun org-agenda-pieces-text (pieces)
  "The text of PIECES, each (TEXT . FACE), one after the other."
  (apply #'concatenate 'string (mapcar #'car pieces)))

(defun org-agenda-text-parts (text todo)
  "TEXT, an agenda item's, in its parts: its keyword (TODO when TEXT starts
with it), the blanks before a priority cookie ([#A]), the cookie and the text
after it; NIL for a part it lacks, the text after it all when it has no
cookie."
  (let ((keyword (and todo (uiop:string-prefix-p (concatenate 'string todo " ") text) todo)))
    (let ((rest (if keyword (subseq text (length todo)) text)))
      (multiple-value-bind (match end starts) (cl-ppcre:scan *org-priority-cookie-scanner* rest)
        (if match
            (values keyword (subseq rest 0 (aref starts 0)) (subseq rest (aref starts 0) end) (subseq rest end))
            (values keyword nil nil rest))))))

(defparameter *org-agenda-columns* '("category" "time" "kind" "keyword" "priority" "heading" "tags" "date" "file")
  "The columns of an agenda's entries a filter can try a pattern on alone
\(ORG-AGENDA-ITEM-CELLS).")

(defun org-agenda-item-cells (item &key (times t))
  "The texts of ITEM's line in the agenda's columns (*ORG-AGENDA-COLUMNS*): its
category, its time (unless TIMES is NIL), its kind (Scheduled:, In 3 d.:), its
keyword, priority cookie, heading, tags, the date it is listed under
\(2026-10-01 Thu) and the file it is in; empty where it has none."
  (let ((entry (org-item-entry item)))
    (multiple-value-bind (keyword before priority after)
        (org-agenda-text-parts (org-agenda-item-text item) (agenda-entry-todo entry))
      (vector (princ-to-string (agenda-entry-category entry))
              (cond ((not times) "")
                    ((org-item-time item)
                     (string-trim " " (org-agenda-time-column (org-item-time item) (org-item-end item))))
                    (t (or *org-agenda-untimed-text* "")))
              (string-trim " " (or (org-item-extra item) ""))
              (or keyword "")
              (or priority "")
              (string-trim " " (concatenate 'string before after))
              (or (org-agenda-tags-text entry) "")
              (if (org-item-day item) (date-time-text (org-item-day item)) "")
              (princ-to-string (agenda-entry-file entry))))))

(defun org-agenda-item-pieces (item width today &key (times t))
  "The line of ITEM, WIDTH columns wide, as pieces (TEXT . FACE): its category,
its time (unless TIMES is NIL, as in the TODO list), its kind (Scheduled:, In 3
d.:) in the face of what it is (ORG-AGENDA-ITEM-FACE), its text with its keyword
and priority coloured, its tags at the window's edge. Each part in a face of its
own, so that they are told apart, a line done faint throughout."
  (let* ((entry (org-item-entry item))
         (face (org-agenda-item-face item today))
         (done (eq face :org-agenda-done))
         (todo (agenda-entry-todo entry))
         (text (org-agenda-item-text item))
         (extra (org-item-extra item))
         (tags (org-agenda-tags-text entry))
         (pieces '()))
    (flet ((piece (text own) (push (cons text (if done face own)) pieces)))
      (piece "  " nil)
      (piece (org-agenda-category-column (agenda-entry-category entry)) :org-agenda-category)
      (cond ((not times))
            ((org-item-time item)
             (piece (org-agenda-time-column (org-item-time item) (org-item-end item)) :org-agenda-time))
            (*org-agenda-untimed-text*
             (piece (format nil "~12a" *org-agenda-untimed-text*) :org-agenda-untimed)))
      (cond ((plusp (length extra))
             (piece (if (and times *org-agenda-event-kind-text*) (format nil "~11a" extra) extra) face)
             (piece " " nil))
            ((and times *org-agenda-event-kind-text*)
             (piece (format nil "~11a" (cond ((and (org-agenda-reminder-item-p item) *org-agenda-reminder-kind-text*)
                                             *org-agenda-reminder-kind-text*)
                                            ((and todo *org-agenda-task-kind-text*) *org-agenda-task-kind-text*)
                                            (t *org-agenda-event-kind-text*)))
                    :org-agenda-event-kind)
             (piece " " nil))))
    ;; the entry's own text in the text's colour, unless it is done
    (setf face (and done face))
    ;; the keyword in its face, a priority cookie in its own
    (multiple-value-bind (keyword before priority after) (org-agenda-text-parts text todo)
      (when keyword
        (let ((closed (eq (agenda-entry-todo-type entry) 'done)))
          (push (cons keyword (if (and (eq (agenda-entry-kind entry) :checkbox) (not closed))
                                  ;; a list item's checkbox kept as a task: a colour of its own
                                  :org-checkbox-todo
                                  (org-todo-keyword-face keyword closed)))
                pieces)))
      (when priority
        (push (cons before face) pieces)
        (push (cons priority :org-priority) pieces))
      (push (cons after face) pieces))
    (when tags
      (let ((used (text-columns (org-agenda-pieces-text pieces)))
            (column (- width 1 (text-columns tags))))
        (push (cons (spaces (max 1 (- column used))) face) pieces)
        (push (cons tags (or face :org-agenda-tags)) pieces)))
    (nreverse pieces)))

(defun org-agenda-grid-items (day items today now &optional (days 7))
  "The time grid's lines for the day DAY whose lines are ITEMS, today being
TODAY and the time of day now NOW (1427), in an agenda of DAYS days, as
*ORG-AGENDA-TIME-GRID* says: agenda items of the types grid and now."
  (destructuring-bind (&optional when times after line) *org-agenda-time-grid*
    (declare (ignore after))
    (when (and when
               (or (and (= day today) (member :today when))
                   (and (= days 1) (member :daily when))
                   (member :weekly when))
               (or (not (member :require-timed when)) (some #'org-item-time items)))
      (append (loop for time in times
                    collect (make-org-agenda-item :day day :type "grid" :extra "" :time time :title line))
              (and (= day today) *org-agenda-current-time-string*
                   (list (make-org-agenda-item :day day :type "now" :extra "" :time now
                                               :title *org-agenda-current-time-string*)))))))

(defun org-agenda-grid-pieces (item)
  "The line of the time grid's ITEM as pieces: its time and the grid's line, or the time now."
  (let ((face (if (org-item-type-in item "now") :org-agenda-current-time :org-time-grid)))
    (list (cons "  " nil)
          (cons (concatenate 'string (spaces *org-agenda-category-width*)
                             (org-agenda-time-column (org-item-time item) nil) (org-item-title item))
                face))))

(defun org-agenda-now-time (now)
  "The time of day of the universal time NOW as 1427."
  (multiple-value-bind (day hour minute) (time-day now)
    (declare (ignore day))
    (org-time-number hour minute)))

(defun org-agenda-todo-keywords (files)
  "The TODO keywords of FILES, each once, in the order of their sequences, the
first file's first, as the agenda keeps them (ORG-AGENDA-FILE-READ)."
  (let ((seen '()))
    (dolist (path files)
      (destructuring-bind (&optional not-done . done) (third (org-agenda-file-read path))
        (dolist (word (append not-done done))
          (pushnew word seen :test #'string=))))
    (nreverse seen)))

(defun org-agenda-todo-choices (keyword keywords width)
  "The lines of the TODO list's header saying how to list the items of
another of KEYWORDS, the TODO keywords, each numbered, KEYWORD (NIL for all)
in brackets: wrapped at WIDTH columns, a line after the first indented to
line up. O(length of KEYWORDS)."
  (let ((text (with-output-to-string (out)
                (let ((column 0))
                  (flet ((put (s) (write-string s out) (incf column (tuatara.display:string-columns s))))
                    (put (substitute-command-keys
                          (concatenate 'string "Press \\<org-agenda-mode>\\[universal-argument] N "
                                       "\\[revert-buffer] (N 0 for all) to search again:")))
                    (loop for word in (cons (if keyword "ALL" "[ALL]")
                                            (mapcar (lambda (k) (if (equal k keyword) (format nil "[~a]" k) k))
                                                    keywords))
                          for n from 0
                          for s = (format nil "(~d)~a" n word)
                          do (when (> (+ column (tuatara.display:string-columns s) 1) width)
                               (format out "~%~a" (spaces 21))
                               (setf column 21))
                             (put " ") (put s)))))))
    (uiop:split-string text :separator '(#\Newline))))

(defun org-agenda-view-lines (view width)
  "The lines of the agenda VIEW (a plist, ORG-AGENDA-VIEW) WIDTH columns
wide, as a list of (PIECES . WHAT): PIECES each (TEXT . FACE), WHAT the agenda
item the line shows, (:DAY N) for a date's line, (:GRID TIME) for a line of
the time grid, or NIL. The files left out for a fault of theirs are named
under the first line, each with the reason (ORG-AGENDA-FILES-LEFT-OUT)."
  (let* ((lines '())
         (today (org-today))
         (now (org-agenda-now-time (org-now))))
    (flet ((line (pieces &optional what) (push (cons pieces what) lines))
           (structure (text) (list (cons text :org-agenda-structure))))
      (ecase (getf view :kind)
        (:agenda
         (let* ((span (getf view :span))
                (start (getf view :start))
                (count (org-agenda-span-days span start))
                (items (org-agenda-span start count :log (getf view :log)))
                (w1 (nth-value 1 (iso-week start))) (w2 (nth-value 1 (iso-week (+ start count -1)))))
           (line (structure (format nil "~a-agenda (W~2,'0d~:[-W~2,'0d~;~*~]):"
                                    (org-agenda-span-name span) w1 (= w1 w2) w2)))
           (loop for day from start below (+ start count)
                 do (let* ((day-items (loop while (and items (eql (org-item-day (first items)) day))
                                            collect (pop items)))
                           (grid (org-agenda-grid-items day day-items today now count))
                           (all (org-agenda-sort (append grid day-items) '(:time :urgency)))
                           (weekend (member (weekday day) *calendar-weekend-days*)))
                      (line (list (cons (org-agenda-date-line day)
                                        (cond ((and weekend (= day today)) :org-agenda-date-weekend-today)
                                              (weekend :org-agenda-date-weekend)
                                              ((= day today) :org-agenda-date-today)
                                              (t :org-agenda-date))))
                            (list :day day))
                      (dolist (item all)
                        (if (org-item-type-in item "grid" "now")
                            (line (org-agenda-grid-pieces item)
                                  (if (org-item-type-in item "now")
                                      (list :grid (org-item-time item) :now)
                                      (list :grid (org-item-time item))))
                            (line (org-agenda-item-pieces item width today) item)))))))
        (:todo
         (let* ((files (org-agenda-file-paths))
                (keywords (org-agenda-todo-keywords files))
                (keyword (let ((wanted (getf view :keyword)))
                           (if (integerp wanted) (and (plusp wanted) (nth (1- wanted) keywords)) wanted)))
                (items (org-agenda-todo-list :files files :keyword keyword)))
           (line (structure (format nil "Global list of TODO items of type: ~a" (or keyword "ALL"))))
           (dolist (part (org-agenda-todo-choices keyword keywords width))
             (line (list (cons part nil))))
           (dolist (item items) (line (org-agenda-item-pieces item width today :times nil) item))))
        (:match
         (let ((items (org-agenda-match (getf view :match) :todo-only (getf view :todo-only)))
               (header (getf view :header)))
           (if header
               (line (structure header))
               (progn (line (structure (format nil "Headlines with TAGS match: ~a" (getf view :match))))
                      (line (list (cons (substitute-command-keys
                                         (concatenate 'string "Press \\<org-agenda-mode>\\[universal-argument] "
                                                      "\\[revert-buffer] to search again"))
                                        nil)))))
           (dolist (item items) (line (org-agenda-item-pieces item width today :times nil) item))))
        (:check
         (let ((items (org-agenda-date-check)))
           (line (structure (format nil "Dates to look at: ~d" (length items))))
           (if items
               (dolist (item items) (line (org-agenda-item-pieces item width today :times nil) item))
               (line (list (cons "None: every entry's dates agree with what it is" nil))))))))
    (destructuring-bind (title . rest) (nreverse lines)
      (cons title (append (loop for why in (org-agenda-files-left-out) collect (list (list (cons why :warning))))
                          rest)))))

;;; The buffer

(defun org-agenda-date-line-p (what)
  "True when WHAT, what an agenda line shows, is a date's line, (:DAY N)."
  (and (consp what) (eq (first what) :day)))

(defun org-agenda-grid-line-p (what)
  "True when WHAT, what an agenda line shows, is a line of the time grid, (:GRID TIME), or the
line of the time now in it, (:GRID TIME :NOW)."
  (and (consp what) (eq (first what) :grid)))

(defun org-agenda-buffer ()
  "The buffer *Org Agenda*, made when there is none: a list search filters
narrow (\\[search-filter-regex]), its dates heading the entries under them
and hidden with none left, the time grid's lines going with their date."
  (find-or-make-buffer "*Org Agenda*" :mode 'org-agenda-mode
                                      :made (lambda (buffer)
                                              (choose-display buffer 'line-numbers nil)
                                              (setf (buffer-read-only-p buffer) t
                                                    (tuatara.buffer:buffer-local buffer :tuatara-support-keymap)
                                                    *tuatara-list-keymap*)
                                              (set-search-filtering buffer
                                                                    :heading #'org-agenda-date-line-p
                                                                    :empty-headings nil
                                                                    :decoration #'org-agenda-grid-line-p))))

(defun org-agenda-view (buffer)
  "What BUFFER's agenda shows, a plist: :KIND :agenda with :SPAN, :START
(a day number) and :LOG; :todo with :KEYWORD (a keyword, or N for the Nth
of those the agenda files have); or :match with :MATCH, :TODO-ONLY and
:HEADER."
  (tuatara.buffer:buffer-local buffer 'org-agenda-view))

(defun org-agenda-window-width (buffer)
  "The columns a window showing BUFFER (the selected one, else) has for text."
  (let ((window (or (buffer-window buffer)
                    (editor-window *editor*))))
    (- (tuatara.display:area-width window) (window-margin-for *editor* window))))

(defun org-agenda-sources-key ()
  "What tells whether an agenda file changed: each file's buffer version or time and size."
  (mapcar (lambda (path) (nth-value 1 (org-agenda-file-source path))) (org-agenda-file-paths)))

(defparameter *org-agenda-files-looked-seconds* 1
  "How long an agenda shown goes on taking its files on disk as they were last
looked at (ORG-AGENDA-SHOWN-SOURCES-KEY), unless their directories change.")

(defvar *org-agenda-shown-sources* nil
  "The agenda files as ORG-AGENDA-SHOWN-SOURCES-KEY last looked at them: (TIME
FILES KEY), TIME in internal time units, FILES the agenda files in force then,
KEY as ORG-AGENDA-SOURCES-KEY gave it.")

(defun org-agenda-shown-sources-key (&optional buffer)
  "ORG-AGENDA-SOURCES-KEY for the agenda BUFFER shown, asked after every key:
the files on disk looked at again only after *ORG-AGENDA-FILES-LOOKED-SECONDS*,
or once their directories changed, or the agenda files did; the versions of
the buffers visiting them read each time. A key other than the one BUFFER was
drawn from is looked for again at once."
  (let ((kept *org-agenda-shown-sources*)
        (files (org-agenda-files-in-force))
        (drawn (and buffer (tuatara.buffer:buffer-local buffer 'list-key)))
        (now (get-internal-real-time)))
    (flet ((fresh ()
             (let ((key (org-agenda-sources-key)))
               (setf *org-agenda-shown-sources* (list now (copy-list files) key))
               key))
           (current-p (key old)
             ;; KEY, a part of the key kept, as OLD has it, a buffer's version read now
             (if (eq (first key) :buffer)
                 (and (eq (first old) :buffer) (eq (second old) (second key))
                      (eql (third old) (tuatara.buffer:buffer-version (second key))))
                 (equal key old))))
      (if (and kept (equal (second kept) files)
               (< (- now (first kept)) (* *org-agenda-files-looked-seconds* internal-time-units-per-second))
               (every (lambda (key) (or (not (eq (first key) :buffer)) (live-buffer-p (second key)))) (third kept)))
          (cond ((and buffer (= (length (third kept)) (length drawn)) (every #'current-p (third kept) drawn))
                 ;; nothing changed since BUFFER was drawn: its own key, nothing made
                 drawn)
                (buffer (fresh))
                (t (loop for key in (third kept)
                         collect (if (eq (first key) :buffer)
                                     (list :buffer (second key) (tuatara.buffer:buffer-version (second key)))
                                     key))))
          (fresh)))))

(defun org-agenda-next-change (whats now)
  "The universal time after NOW, before the next midnight, at which an agenda
drawn at NOW with the lines WHATS (ORG-AGENDA-VIEW-LINES) first draws a line
otherwise: a reminder or an event goes over and turns faint
\(ORG-AGENDA-ITEM-OVER-AT), at the start of the minute after the one it gives
\(a reminder's own minute, an event's end or time), or the
line of the time now in today's grid moves past a line, at the start of the
grid line's minute or of the minute after an entry's time. NIL when nothing
changes before midnight. Takes time linear in the number of lines."
  (let* ((today (org-today now))
         (minute (org-agenda-now-time now))
         (nowp (find-if (lambda (what) (and (org-agenda-grid-line-p what) (eq (third what) :now))) whats))
         (soonest nil)
         (day nil))
    (labels ((minutes (time) (multiple-value-bind (hour minute) (org-time-hour-minute time) (+ (* 60 hour) minute)))
             (consider (time after)
               ;; TIME as ORG-TIME-NUMBER has it, the change at its minute or, AFTER, at the next one
               (let ((at (+ (minutes time) (if after 1 0))))
                 (when (and (> at (minutes minute)) (or (null soonest) (< at soonest)))
                   (setf soonest at)))))
      (loop for what across whats
            do (cond ((org-agenda-date-line-p what) (setf day (second what)))
                     ((org-agenda-grid-line-p what)
                      (when (and nowp (eql day today) (null (third what)))
                        (consider (second what) nil)))
                     ((org-agenda-item-p what)
                      (let ((at (org-agenda-item-over-at what today)))
                        (when (and (integerp at) (not (org-done-p (org-item-entry what))))
                          (consider at t)))
                      (when (and nowp (eql day today) (org-item-time what))
                        (consider (org-item-time what) t)))))
      (and soonest (< soonest (* 24 60))
           (day-universal-time today 0 soonest)))))

(defun org-agenda-compose (view width)
  "The agenda VIEW, WIDTH columns wide, as four values: its text, the spans
of its faces ((START END FACE) in octets), what each line shows (a vector,
as ORG-AGENDA-VIEW-LINES has it) and the universal time it next draws a line
otherwise (ORG-AGENDA-NEXT-CHANGE), or NIL."
  (let* ((now (org-now))
         (lines (let ((*org-now* now)) (org-agenda-view-lines view width)))
         (whats (coerce (mapcar #'cdr lines) 'vector)))
    (multiple-value-bind (text spans)
        (pieces-text (loop for ((pieces . nil) . more) on lines
                           append pieces
                           when more collect (string #\Newline)))
      (values text spans whats (and (eq (getf view :kind) :agenda) (org-agenda-next-change whats now))))))

(defun org-agenda-apply (buffer view text spans whats sources point &optional change)
  "Put the agenda TEXT of VIEW, with its SPANS and WHATS (ORG-AGENDA-COMPOSE), in
BUFFER, drawn from the agenda files as SOURCES (ORG-AGENDA-SOURCES-KEY) found
them, narrowed again by the search filters on it (SHOW-LIST-TEXT). POINT
:keep keeps it on its line, :today puts it on today's date (or the first
date), (:day DAY) on DAY's date, :first on the first entry; a number puts it
on that line. CHANGE is the universal time a line of it is next drawn
otherwise, NIL for none (ORG-AGENDA-NEXT-CHANGE). An agenda with entries of
text decrypted in a buffer is kept from the disk and other programs as that
buffer is (KEEP-FROM-DISK), until it is drawn without them."
  (if (some (lambda (key)
              (and (eq (first key) :buffer) (tuatara.io:buffer-plaintext-p (second key))))
            sources)
      (keep-from-disk buffer)
      (allow-on-disk buffer))
  (let ((old-line (ignoring-errors-reported ("finding the line of point in ~a" (tuatara.buffer:buffer-name buffer))
                    (tuatara.buffer:buffer-line-number buffer (tuatara.buffer:buffer-point buffer)))))
    ;; the columns first: a filter on one judges the entries by them; the cells of a line are made once one asks, by the
    ;; settings it is drawn with
    (let ((times (eq (getf view :kind) :agenda)) (untimed *org-agenda-untimed-text*) (grid *org-agenda-time-grid*)
          (item (find-if #'org-agenda-item-p whats)))
      (flet ((cells (what)
               (let ((*org-agenda-untimed-text* untimed) (*org-agenda-time-grid* grid))
                 (and (org-agenda-item-p what) (org-agenda-item-cells what :times times)))))
        (keep-list-table buffer (coerce *org-agenda-columns* 'simple-vector) #'cells (and item (cells item)))))
    (show-list-text buffer text spans '() :entries whats :key sources :refill 'org-agenda-refill)
    (setf (tuatara.buffer:buffer-local buffer 'org-agenda-drawn-view) view
          (tuatara.buffer:buffer-local buffer 'org-agenda-drawn-at) (org-now)
          (tuatara.buffer:buffer-local buffer 'org-agenda-change-at) change)
    (multiple-value-bind (shown lines) (list-shown-entries buffer)
      (let* ((last (max 0 (1- (tuatara.buffer:buffer-line-count buffer))))
             (line (flet ((date-line (day)
                            (or (org-agenda-day-line buffer day)
                                (min (1+ (tuatara.buffer:buffer-local buffer 'list-first-line 0)) last))))
                     (etypecase point
                       (integer (min point last))
                       (cons (date-line (second point)))
                       ((eql :keep) (min (or old-line 0) last))
                       ((eql :today) (date-line (org-today)))
                       ((eql :first) (let ((item (position-if #'org-agenda-item-p shown)))
                                       (if item (aref lines item) 0)))))))
        (setf (tuatara.buffer:buffer-point buffer) (tuatara.buffer:buffer-goto-line buffer line))))))

(defun org-agenda-render (buffer &key (point :keep))
  "Draw BUFFER's agenda again from its view and the agenda files, at once.
POINT as ORG-AGENDA-APPLY has it; where point goes once an agenda worked out
in the background is put in (ORG-AGENDA-START-REFRESH) is forgotten."
  (let ((sources (org-agenda-sources-key))
        (view (copy-list (org-agenda-view buffer))))
    (multiple-value-bind (text spans whats change) (org-agenda-compose view (org-agenda-window-width buffer))
      (setf (tuatara.buffer:buffer-local buffer 'org-agenda-refresh-point) nil)
      (org-agenda-apply buffer view text spans whats sources point change))))

(define-record (agenda-refresh (:include tuatara.runtime:job) (:constructor make-agenda-refresh (buffer view sources))
                              (:copier nil))
  "An agenda of BUFFER worked out again in the background, a job
\(TUATARA.RUNTIME:JOB): VIEW the view it is worked out for, SOURCES the
agenda files as it found them (ORG-AGENDA-SOURCES-KEY), known once it has
looked; RESULT, once done, the text, spans and lines ORG-AGENDA-COMPOSE
gives, NIL when it gave up."
  (view nil :documentation "The view AGENDA-REFRESH works the agenda out for.")
  (sources nil :documentation "The agenda files as AGENDA-REFRESH found them, known once it has looked, or NIL.")
  (result nil
          :documentation "The text, spans and lines ORG-AGENDA-COMPOSE gave for AGENDA-REFRESH, or NIL while it is not
done or when it gave up."))

(tuatara.runtime:define-job-words agenda-refresh
  :doing "Working out the agenda"
  :verb "work out the agenda"
  :left-words "the agenda is as it was"
  :at-exit :quiet)
(defmethod tuatara.runtime:job-holds-queue-p ((job agenda-refresh))
  "False: the agenda, worked out again in the background, keeps no other job of its buffer waiting."
  nil)

(defun org-agenda-start-refresh (buffer &key (point :keep))
  "Work BUFFER's agenda out again in the background, a job of BUFFER
\(AGENDA-REFRESH), from the agenda files as they are now, those open as their
buffers have them taken here and the rest looked at on the job's thread
\(ORG-AGENDA-OPEN-SNAPSHOT, ORG-AGENDA-SNAPSHOT-WITH), unless that is under way.
The result is put in as the job is taken in, point put as POINT says (as
ORG-AGENDA-APPLY has it), or as the last POINT other than :keep asked for
meanwhile. An agenda never drawn yet says it is being worked out."
  (unless (eq point :keep)
    (setf (tuatara.buffer:buffer-local buffer 'org-agenda-refresh-point) point))
  (when (zerop (tuatara.buffer:buffer-size buffer))
    (org-agenda-apply buffer nil "Working out the agenda..." '() #() nil 0))
  (unless (tuatara.buffer:buffer-local buffer 'org-agenda-refresh)
    (let* ((view (copy-list (org-agenda-view buffer)))
           (width (org-agenda-window-width buffer))
           (job (make-agenda-refresh buffer view nil)))
      (setf (tuatara.buffer:buffer-local buffer 'org-agenda-refresh) job)
      (tuatara.runtime:start-job-thread
       job (org-agenda-work
            (lambda (job)
              ;; an agenda that cannot be worked out fails as a job does, saying why:
              ;; asked for again when its files change
              (setf (agenda-refresh-sources job) (mapcar #'third *org-agenda-snapshot*)
                    (agenda-refresh-result job) (multiple-value-list (org-agenda-compose view width)))))
       :name "tuatara agenda"))))

(defmethod tuatara.runtime:job-take-in ((job agenda-refresh))
  "Put in the agenda worked out in the background, when the view is still the
one it was worked out for, point where the view asked for it; start again
where another view was asked for meanwhile, or an agenda file shown changed.
One that failed or was stopped says so, in the agenda too when it was never
drawn, and is worked out again when its files change or another view is
asked for, not at every tick."
  (let ((buffer (agenda-refresh-buffer job))
        (view (agenda-refresh-view job))
        (sources (agenda-refresh-sources job))
        (result (agenda-refresh-result job)))
    (when (and (live-buffer-p buffer)
               (eq (tuatara.buffer:buffer-local buffer 'org-agenda-refresh) job))
      (setf (tuatara.buffer:buffer-local buffer 'org-agenda-refresh) nil)
      (if (not (eq (agenda-refresh-status job) :done))
          (let ((words (tuatara.runtime:job-ending-words job)))
            ;; an agenda never drawn says so in place of being worked out
            (unless (tuatara.buffer:buffer-local buffer 'org-agenda-drawn-view)
              (org-agenda-apply buffer nil words '() #() nil 0))
            ;; drawn again once its files change, not at every tick, the files as they are now when it
            ;; failed before it looked at them; at once when another view was asked for meanwhile
            (setf (tuatara.buffer:buffer-local buffer 'list-key) (or sources (org-agenda-sources-key)))
            (message "~a" words)
            (unless (equal view (org-agenda-view buffer))
              (org-agenda-start-refresh buffer)))
          (let ((now (org-agenda-sources-key))
                (current (org-agenda-view buffer)))
            ;; a result of the files as they were: never put over an agenda drawn from them as they are
            (when (and result (equal view current) (equal sources now))
              (destructuring-bind (text spans whats change) result
                (org-agenda-apply buffer view text spans whats sources
                                  (or (tuatara.buffer:buffer-local buffer 'org-agenda-refresh-point) :keep)
                                  change))
              (setf (tuatara.buffer:buffer-local buffer 'org-agenda-refresh-point) nil))
            (when (or (and (not (equal view current))
                           (not (and (equal current (tuatara.buffer:buffer-local buffer 'org-agenda-drawn-view))
                                     (equal now (tuatara.buffer:buffer-local buffer 'list-key)))))
                      (and *editor*
                           (buffer-window buffer)
                           (not (equal now (tuatara.buffer:buffer-local buffer 'list-key)))
                           ;; a result that never came is asked for again only when the files changed since
                           (or result (not (equal now sources)))))
              (org-agenda-start-refresh buffer)))))))

(defun org-agenda-set-view (buffer view)
  "Make VIEW what BUFFER's agenda shows, the view it showed before and the
line point was on remembered for \\[org-agenda-previous-view] when it is another. Another
view or span, holding other entries, is shown whole: the search filters
narrowing the agenda (\\[search-filter-regex]) go."
  (let ((old (org-agenda-view buffer)))
    (when (and old (not (equal old view)))
      (setf (tuatara.buffer:buffer-local buffer 'org-agenda-previous)
            (cons old (tuatara.buffer:buffer-line-number buffer (tuatara.buffer:buffer-point buffer))))
      (drop-search-filters buffer))
    (setf (tuatara.buffer:buffer-local buffer 'org-agenda-view) view)))

(defun org-agenda-show (view &key (point :today))
  "Show VIEW (as ORG-AGENDA-VIEW has it) in *Org Agenda*, drawn afresh."
  (let ((buffer (org-agenda-buffer)))
    (org-agenda-set-view buffer view)
    (unless (eq (selected-window-buffer) buffer)
      (show-buffer buffer))
    (org-agenda-redraw buffer :point point)
    buffer))

(defun org-agenda-week (&key (span *org-agenda-span*) (day (org-today)) (point :today))
  "Show the agenda of the span SPAN holding the day DAY, point put as POINT says
\(ORG-AGENDA-APPLY), also when it is worked out in the background."
  (org-agenda-show (list :kind :agenda :span span :start (org-agenda-span-start span day)
                         :log (let ((buffer (tuatara.buffer:find-buffer "*Org Agenda*")))
                                (if (and buffer (eq (getf (org-agenda-view buffer) :kind) :agenda))
                                    (getf (org-agenda-view buffer) :log)
                                    *org-agenda-log-mode*)))
                   :point point))

(defun org-agenda-follow (buffer window)
  "Draw again the agenda BUFFER, shown in WINDOW, one of its agenda files
having changed, in a buffer or on disk (KEEP-SHOWN-CURRENT): at once in the
window selected, the agenda being where you are, while the files are small
\(*ORG-AGENDA-AT-ONCE*); else worked out in the background, so that typing
in an agenda file beside it never waits for it."
  (when (org-agenda-view buffer)
    (if (and (eq window (editor-window *editor*)) (not (tuatara.buffer:buffer-local buffer 'org-agenda-refresh))
             (org-agenda-files-small-p buffer))
        (org-agenda-render buffer)
        (org-agenda-start-refresh buffer))))

(keep-shown-current 'org-agenda-mode
                    #'org-agenda-shown-sources-key
                    'org-agenda-follow)

(defun org-agenda-shown-window (editor)
  "The agenda shown in a window of EDITOR and that window, the selected one when
it shows it, as two values; NIL when no window shows the agenda."
  (let* ((buffer (tuatara.buffer:find-buffer "*Org Agenda*"))
         (selected (editor-window editor))
         (window (and buffer (if (eq (tuatara.display:window-buffer selected) buffer)
                                 selected
                                 (buffer-window buffer editor)))))
    (and window (values buffer window))))

(defvar *org-agenda-directories-kept* nil
  "The directories of the agenda files last worked out (ORG-AGENDA-DIRECTORIES):
\(FILES . DIRECTORIES), FILES the setting they came from.")

(defun org-agenda-directories ()
  "The directories the agenda files (ORG-AGENDA-FILES-IN-FORCE) are in, native names
ending in /: a directory listed, the directory of a pattern, and that of each file
listed, whether it is there yet or not. Worked out again only when the
setting changes."
  (let ((kept *org-agenda-directories-kept*) (files (org-agenda-files-in-force)))
    (if (and kept (equal (car kept) files))
        (cdr kept)
        (let ((directories (loop for file in files
                                 for directory = (nth-value 1 (agenda-file-directory file))
                                 when directory collect directory)))
          (setf directories (remove-duplicates directories :test #'string= :from-end t)
                *org-agenda-directories-kept* (cons (copy-tree files) directories))
          directories))))

(defvar *org-agenda-watched* '()
  "The directories of the agenda files while an agenda is shown, NIL while none
is, as ORG-AGENDA-REFRESH-TICK last found them.")

(defun org-agenda-watched-directories ()
  "The directories of the agenda files, watched on disk while an agenda is shown."
  *org-agenda-watched*)

(defun org-agenda-directories-changed (changed)
  "Draw the agenda shown again when one of the directories CHANGED holds an agenda
file that changed, made or deleted there, as by another program
\(KEEP-SHOWN-LISTS-CURRENT)."
  (when (intersection changed (org-agenda-watched-directories) :test #'string=)
    (setf *org-agenda-shown-sources* nil)
    (keep-shown-lists-current *editor*)))

(defun org-agenda-next-redraw (drawn &optional change)
  "The universal time an agenda drawn at DRAWN is drawn again by itself:
*ORG-AGENDA-REFRESH-MINUTES* later, at CHANGE when a line of it is then
drawn otherwise (ORG-AGENDA-NEXT-CHANGE) and CHANGE is after DRAWN, or at the
midnight after DRAWN, whichever comes first."
  (let ((midnight (day-universal-time (1+ (org-today drawn)))))
    (min midnight
         (if (and change (> change drawn)) change midnight)
         (if *org-agenda-refresh-minutes*
             (+ drawn (max 1 (round (* 60 *org-agenda-refresh-minutes*))))
             midnight))))

(defun org-agenda-redraw-due (buffer drawn)
  "The universal time the agenda BUFFER, drawn at DRAWN, is drawn again by
itself (ORG-AGENDA-NEXT-REDRAW), worked out again only when DRAWN, the time
a line of it changes or *ORG-AGENDA-REFRESH-MINUTES* changed."
  (let ((kept (tuatara.buffer:buffer-local buffer 'org-agenda-redraw-due))
        (change (tuatara.buffer:buffer-local buffer 'org-agenda-change-at)))
    (if (and kept (eql (first kept) drawn) (eql (second kept) *org-agenda-refresh-minutes*)
             (eql (third kept) change))
        (fourth kept)
        (let ((due (org-agenda-next-redraw drawn change)))
          (setf (tuatara.buffer:buffer-local buffer 'org-agenda-redraw-due)
                (list drawn *org-agenda-refresh-minutes* change due))
          due))))

(defun org-agenda-refresh-tick (editor)
  "Tick function: draw the agenda a window of EDITOR shows again once its
time comes (ORG-AGENDA-REDRAW-DUE), as when an agenda file changes
\(ORG-AGENDA-FOLLOW), but not while a waiting question is about it
\(BUFFER-HELD-BY-QUESTION-P), and keep the directories watched for it
\(*ORG-AGENDA-WATCHED*). Wants a tick at that time; none with no agenda
shown."
  (multiple-value-bind (buffer window) (org-agenda-shown-window editor)
    ;; the directories watched for it change as it is shown or not, and with the agenda files
    (let ((watched (and buffer (org-agenda-directories))))
      (unless (eq watched *org-agenda-watched*)
        (setf *org-agenda-watched* watched)
        (directories-followed-changed)))
    (when (and buffer (org-agenda-view buffer) (not (buffer-held-by-question-p buffer)))
      (let* ((now (org-now))
             (drawn (or (tuatara.buffer:buffer-local buffer 'org-agenda-drawn-at) now)))
        (when (>= now (org-agenda-redraw-due buffer drawn))
          (setf drawn now
                (tuatara.buffer:buffer-local buffer 'org-agenda-drawn-at) now)
          (org-agenda-follow buffer window))
        (max 1 (- (org-agenda-redraw-due buffer drawn) now))))))

;;; Commands

(defparameter *org-agenda-views*
  '((#\a "week" org-agenda-list) (#\t "TODO list" org-todo-list) (#\m "match" org-tags-view)
    (#\c "check dates" org-agenda-check-dates))
  "The views \\[org-agenda] offers, each (KEY WORDS COMMAND): the key that
asks for it, the words the question shows for it and the command showing it.")

(define-command org-agenda (:cursors :once)
  "Show the agenda, asking which view: \\`a' the agenda of the week (or
*ORG-AGENDA-SPAN*), \\`t' the TODO list, \\`m' the headlines a match selects
(work+urgent-home, TODO=\"NEXT\"), or a view of your own
(*ORG-AGENDA-CUSTOM-COMMANDS*, \\`u' the tasks with no tag), or \\`c' the
entries whose dates look wrong (\\[org-agenda-check-dates]), read from
*ORG-AGENDA-FILES*."
  (let* ((key (read-key-choice "Agenda:" (loop for (key words) in (append *org-agenda-views*
                                                                          *org-agenda-custom-commands*)
                                                collect (cons key words))))
         (view (find key *org-agenda-views* :key #'first))
         (custom (find key *org-agenda-custom-commands* :key #'first)))
    (setf (editor-message *editor*) nil)
    (cond (view (funcall (third view)))
          (custom (unless (org-agenda-custom-command-p custom)
                    (refuse "The view ~a of *org-agenda-custom-commands* is written (KEY DESCRIPTION TYPE MATCH), ~
                             TYPE one of :tags-todo, :tags and :todo" key))
                  (destructuring-bind (key description type match &key header) custom
                    (declare (ignore key))
                    (ecase type
                      (:tags-todo (org-agenda-show (list :kind :match :match match :todo-only t
                                                         :header (or header description))
                                                   :point :first))
                      (:tags (org-agenda-show (list :kind :match :match match :header (or header description))
                                              :point :first))
                      (:todo (org-agenda-show (list :kind :todo :keyword match) :point :first))))))))

(define-command org-agenda-list (:cursors :once)
  "Show the agenda of this week (or *ORG-AGENDA-SPAN*): each day with its
scheduled tasks, deadlines and timestamps."
  (org-agenda-week))

(define-command org-todo-list (:cursors :once)
  "Show the TODO list: every task not done in *ORG-AGENDA-FILES*.
\\<org-agenda-mode>\\[universal-argument] N \\[revert-buffer] there shows the tasks with the Nth keyword."
  (org-agenda-show (list :kind :todo) :point :first))

(define-command org-agenda-check-dates (:cursors :once)
  "Show the entries of *ORG-AGENDA-FILES* whose dates look wrong, each with
what is wrong (ORG-ENTRY-DATE-PROBLEM). \"Both\" is a date in its text and a
SCHEDULED: or DEADLINE: too; \"No repeat\" is a task with times done, moved or
cancelled one at a time whose dates no longer repeat; \"Plain date\" is a task
with a date in its text alone. Nothing is changed: \\<org-agenda-mode>\\[org-agenda-switch-to] opens the entry,
and the agenda's keys act on it as on any line."
  (org-agenda-show (list :kind :check) :point :first))

(define-command org-tags-view (:cursors :once)
  "Show the headlines of *ORG-AGENDA-FILES* an Org match selects, read in the
minibuffer: work, +work-home, work|proj, TODO=\"NEXT\", LEVEL>1, -{.*} for those
with no tag."
  (let ((match (read-string "Match: " :trim t)))
    (if (zerop (length match))
        (message "No match given")
        (org-agenda-show (list :kind :match :match match) :point :first))))

(defun org-agenda-here ()
  "The agenda buffer when it is the current buffer, or NIL."
  (let ((buffer (current-buffer)))
    (and (typep (buffer-major-mode buffer) 'org-agenda-mode) (org-agenda-view buffer) buffer)))

(defun org-agenda-days-view ()
  "The agenda of days in the current buffer and a copy of its view, to change,
as two values; NIL when the current buffer shows no agenda of days."
  (let* ((buffer (org-agenda-here))
         (view (and buffer (org-agenda-view buffer))))
    (and view (eq (getf view :kind) :agenda) (values buffer (copy-list view)))))

(defun org-agenda-day-line (buffer day)
  "The line of BUFFER's agenda that shows the date of DAY (a day number), among
the lines its search filters leave; NIL when it shows none."
  (multiple-value-bind (shown lines) (list-shown-entries buffer)
    (let ((index (position-if (lambda (what) (and (org-agenda-date-line-p what) (= (second what) day))) shown)))
      (and index (aref lines index)))))

(defun org-agenda-line-what (&optional (buffer (current-buffer)))
  "What the agenda line at point shows: an agenda item, (:DAY N), (:GRID
TIME), or NIL; among the lines search filters leave, while they narrow it."
  (list-entry-at buffer))

(defun org-agenda-day-at-point (buffer)
  "The day of the agenda line at point in BUFFER: of its item or date, or of
the date above it; NIL outside a day's lines."
  (loop for line downfrom (tuatara.buffer:buffer-line-number buffer (tuatara.buffer:buffer-point buffer))
          to (tuatara.buffer:buffer-local buffer 'list-first-line 0)
        for what = (list-line-entry buffer line)
        when (org-agenda-date-line-p what) return (second what)
        when (and (org-agenda-item-p what) (org-item-day what)) return (org-item-day what)))

(defun org-agenda-change-span (span)
  "Show the agenda in SPAN (:day, :week...): from the day at point in the
agenda, or today's span elsewhere."
  (let* ((buffer (org-agenda-days-view))
         (day (or (and buffer (org-agenda-day-at-point buffer)) (org-today))))
    (org-agenda-week :span span :day day)))

(define-command org-agenda-day-view (:cursors :once)
  "Show the agenda of one day: the day at point in the agenda, else today."
  (org-agenda-change-span :day))

(define-command org-agenda-week-view (:cursors :once)
  "Show the agenda of a week: the week of the day at point in the agenda, else this week."
  (org-agenda-change-span :week))

(define-command org-agenda-month-view (:cursors :once)
  "Show the agenda of a month: the month of the day at point in the agenda, else this month."
  (org-agenda-change-span :month))

(define-command org-agenda-year-view (:cursors :once)
  "Show the agenda of a year: the year of the day at point in the agenda, else this year."
  (org-agenda-change-span :year))

(defun org-agenda-days-view-or-say ()
  "The agenda of days at point and its view, as ORG-AGENDA-DAYS-VIEW gives them;
NIL, and said, where there is none."
  (multiple-value-bind (buffer view) (org-agenda-days-view)
    (if buffer
        (values buffer view)
        (progn (message "Not in an agenda of days") nil))))

(defun org-agenda-shift (direction)
  "Show the span after the agenda's (DIRECTION 1) or before it (-1), as many spans as the prefix argument says."
  (multiple-value-bind (buffer view) (org-agenda-days-view-or-say)
    (when buffer
      (let* ((span (getf view :span)) (start (getf view :start)) (n (* direction (prefix))))
        (multiple-value-bind (year month) (day-date start)
          (setf (getf view :start)
                (case span
                  (:day (+ start n))
                  (:week (+ start (* 7 n)))
                  (:month (day-number year (+ month n) 1))
                  (:year (day-number (+ year n) 1 1))
                  (t (+ start (* span n))))))
        (org-agenda-set-view buffer view)
        (org-agenda-redraw buffer :point :today)))))

(define-command org-agenda-later (:cursors :once)
  "Show the agenda's next span: the next week in a week's agenda, the next day in a day's."
  (org-agenda-shift 1))

(define-command org-agenda-earlier (:cursors :once)
  "Show the agenda's previous span: the previous week in a week's agenda, the previous day in a day's."
  (org-agenda-shift -1))

(define-command org-agenda-goto-today (:cursors :once)
  "Show the agenda's span holding today, point on today's date."
  (multiple-value-bind (buffer view) (org-agenda-days-view)
    (if buffer
        (progn (setf (getf view :start) (org-agenda-span-start (getf view :span) (org-today)))
               (org-agenda-set-view buffer view)
               (org-agenda-redraw buffer :point :today))
        (org-agenda-week))))

(define-command org-agenda-log-mode (:cursors :once)
  "List what was closed and clocked on each day too, or no longer;
*ORG-AGENDA-LOG-MODE* says how the agenda starts."
  (multiple-value-bind (buffer view) (org-agenda-days-view-or-say)
    (when buffer
      (setf (getf view :log) (not (getf view :log))
            (tuatara.buffer:buffer-local buffer 'org-agenda-view) view)
      (org-agenda-redraw buffer)
      (message "Log mode is ~:[off~;on~]" (getf view :log)))))

(defun org-agenda-refill (buffer)
  "Draw the agenda BUFFER again from the agenda files
\(\\[revert-buffer] there), narrowed by the search filters on it as before. In the
TODO list, with a prefix argument N, the tasks with its Nth keyword (0 for
all); in a match's list, with \\[universal-argument], asks for a new match: another view,
shown whole."
  (let ((view (copy-list (org-agenda-view buffer)))
        (argument (prefix-argument)))
    (cond ((null view) (org-agenda-week))
          ((and argument (eq (getf view :kind) :todo))
           (let ((n (if (integerp argument) argument 0)))
             (setf (getf view :keyword) (and (plusp n) n))
             (org-agenda-set-view buffer view)
             (org-agenda-redraw buffer :point :first)))
          ((and argument (eq (getf view :kind) :match) (not (getf view :header)))
           (org-tags-view))
          (t (org-agenda-redraw buffer)))))

(define-command org-agenda-previous-view (:cursors :once)
  "Go back to the view or span the agenda showed before this one, point on
the line it was on, as cd - goes back to the directory before: pressed
again, return. Moving to another span (\\<org-agenda-mode>\\[org-agenda-later], \\[org-agenda-earlier],
\\[org-agenda-goto-today], \\[org-agenda-day-view]) or view counts; drawing again does not."
  (let* ((buffer (org-agenda-here))
         (previous (and buffer (tuatara.buffer:buffer-local buffer 'org-agenda-previous))))
    (if (null previous)
        (message "No view before this one")
        (progn (org-agenda-set-view buffer (car previous))
               (org-agenda-redraw buffer :point (cdr previous))))))

(defun org-agenda-entry-line-test (entry)
  "Two values: a text every line of ENTRY's headline has in it, and a function
of a line, true of one that is that headline whole, or for a checkbox's entry a
list item with a checkbox and its title."
  (if (eq (agenda-entry-kind entry) :checkbox)
      (let ((scanner (cl-ppcre:create-scanner
                      (format nil "^~a[ \\t]+~a\\[[ X-]\\][ \\t]*~a[ \\t]*$" *org-bullet-re*
                              *org-item-counter-re*
                              (cl-ppcre:quote-meta-chars (agenda-entry-title entry))))))
        (values (agenda-entry-title entry) (lambda (line) (cl-ppcre:scan scanner line))))
      (let ((heading (format nil "~a ~a" (make-string (or (agenda-entry-level entry) 1) :initial-element #\*)
                             (agenda-entry-heading entry))))
        (values heading (lambda (line) (string= line heading))))))

(defun org-agenda-entry-places (entry text)
  "Where the lines of TEXT that are ENTRY's headline, or its list item
\(ORG-AGENDA-ENTRY-LINE-TEST), begin, in order. Complexity: O(the length of
TEXT)."
  (multiple-value-bind (words holds-p) (org-agenda-entry-line-test entry)
    (loop with from = 0
          for found = (search words text :start2 from)
          while found
          for start = (string-line-start text found)
          for end = (string-line-end text found)
          when (funcall holds-p (subseq text start end)) collect start
          do (setf from (1+ end))
          while (< from (length text)))))

(defun org-agenda-entry-unchanged-p (buffer entry)
  "True when BUFFER, visiting the file of the agenda's ENTRY, has the text the agenda
read ENTRY from, by what the agenda keeps of the file (ORG-AGENDA-FILE-READ): BUFFER's
version, or the time and size of the file BUFFER was read from and has no changes to.
Complexity: O(1)."
  (let* ((path (agenda-entry-file entry)) (kept (gethash path *org-agenda-file-cache*)))
    (and kept (second kept)
         (eq (agenda-entry-text entry) (agenda-entry-text (first (second kept))))
         (or (equal (first kept) (list :buffer buffer (tuatara.buffer:buffer-version buffer)))
             (let ((stamp (tuatara.io:buffer-file-stamp buffer)))
               (and stamp (not (tuatara.buffer:buffer-modified-p buffer))
                    (equal (first kept) (org-agenda-stamp-key stamp))))))))

(defun org-agenda-entry-line (entry now)
  "The line, counted from 0, where ENTRY's headline, or its list item for a
checkbox's, is in NOW, its file's text now, the lines ending in a newline alone: where
it was when the agenda read it, or, the file changed since, the one there of as
many entries with that headline and the very same text under it as there were;
else, its text changed, of as many with that headline. NIL when that cannot be told
\(it was changed or taken away, or one of the same name was put in or taken
out). Complexity: O(the length of the file)."
  (let* ((was (agenda-entry-text entry))
         (begin (agenda-entry-position entry))
         (own (subseq was begin (agenda-entry-end entry)))
         (checkbox (eq (agenda-entry-kind entry) :checkbox)))
    (labels ((whole-p (text at)
               ;; the entry's own text stands at AT, and nothing more under the headline
               (let ((end (+ at (length own))))
                 (and (<= end (length text))
                      (string= own text :start2 at :end2 end)
                      (or checkbox (= end (length text)) (char= (char text end) #\*)))))
             (counterpart (before after)
               (let ((n (position begin before)))
                 (and n (= (length before) (length after)) (nth n after)))))
      (let ((place (if (string= was now)
                       begin
                       (let ((before (org-agenda-entry-places entry was)) (after (org-agenda-entry-places entry now)))
                         (or (counterpart (remove-if-not (lambda (at) (whole-p was at)) before)
                                          (remove-if-not (lambda (at) (whole-p now at)) after))
                             (counterpart before after))))))
        (and place (count #\Newline now :end place))))))

(defun org-agenda-entry-start (buffer entry)
  "Where ENTRY's headline, or its list item for a checkbox's, starts in BUFFER,
visiting its file, now (ORG-AGENDA-ENTRY-LINE); NIL when that cannot be told. BUFFER's
text is copied only when it changed since the agenda read it
\(ORG-AGENDA-ENTRY-UNCHANGED-P)."
  (let ((line (if (org-agenda-entry-unchanged-p buffer entry)
                  (count #\Newline (the simple-string (agenda-entry-text entry)) :end (agenda-entry-position entry))
                  (org-agenda-entry-line entry (lf-newlines (tuatara.buffer:buffer-string buffer))))))
    ;; by its line: the buffer's lines may end in a return as well
    (and line (tuatara.buffer:buffer-goto-line buffer line))))

(defun org-agenda-call-at-entry (buffer entry function)
  "Call FUNCTION with where ENTRY starts in BUFFER, visiting its file
\(ORG-AGENDA-ENTRY-START), or NIL when that cannot be told: at once when the file is as
the agenda read it, or small (*ORG-AGENDA-AT-ONCE*); else once it has been looked for in
the background, as a command given the prefix argument this one was. Nothing is called,
and that is said, when the text or the buffer you are in changed meanwhile. A variable
bound around this is no longer bound by then: FUNCTION binds what it needs itself."
  (if (or (org-agenda-entry-unchanged-p buffer entry)
          (<= (tuatara.buffer:buffer-size buffer) *org-agenda-at-once*))
      (funcall function (org-agenda-entry-start buffer entry))
      (let ((source (or (org-open-text buffer) :disk)) (version (tuatara.buffer:buffer-version buffer))
            (here (current-buffer)) (prefix (prefix-given)))
        (message "Looking for the entry in ~a, changed since the agenda read it"
                 (tuatara.buffer:buffer-name buffer))
        (work-later buffer "looking for the entry"
                    (lambda ()
                      (let ((text (org-agenda-source-text (agenda-entry-file entry) source)))
                        (list (and text (org-agenda-entry-line entry text)))))
                    (lambda (found)
                      (defer-action
                       (lambda ()
                         (if (and (live-buffer-p buffer) (eq version (tuatara.buffer:buffer-version buffer))
                                  (eq here (current-buffer)))
                             (progn (set-prefix *editor* (car prefix) (cdr prefix))
                                    (unwind-protect
                                         (funcall function
                                                  (and (first found)
                                                       (tuatara.buffer:buffer-goto-line buffer (first found))))
                                      (set-prefix *editor* nil)))
                             (message "The entry was not looked up: you or its text moved on meanwhile")))))
                    :between-commands t))))

(defun org-agenda-visit-entry (item &key other)
  "Visit the file of ITEM's entry and put point on its headline
\(ORG-AGENDA-CALL-AT-ENTRY), shown in the selected window, or in another with OTHER."
  (let* ((entry (org-item-entry item))
         (buffer (visit-path (agenda-entry-file entry)
                             :show (lambda (b) (if other (pop-to-buffer b :other t) (show-buffer b))))))
    (org-agenda-call-at-entry
     buffer entry
     (lambda (start)
       (if start
           (goto-shown buffer start)
           (message "That entry is no longer in its file as it was: ~
                    \\<org-agenda-mode>\\[revert-buffer] draws the agenda again"))))
    buffer))

(defun org-agenda-item-at-point ()
  "The agenda item on the line at point, or NIL, having said so."
  (let ((what (and (org-agenda-here) (org-agenda-line-what))))
    (if (org-agenda-item-p what)
        what
        (progn (message "No entry on this line") nil))))

(define-command org-agenda-switch-to (:cursors :once)
  "Open the entry on the agenda's line in this window, point on its headline."
  (let ((item (org-agenda-item-at-point)))
    (when item (org-agenda-visit-entry item))))

(define-command org-agenda-goto (:cursors :once)
  "Show the entry on the agenda's line in the other window and go there."
  (let ((item (org-agenda-item-at-point)))
    (when item (org-agenda-visit-entry item :other t))))

;;; Changing entries from the agenda

(define-setting *org-agenda-autosave-files* nil
  "The agenda files saved as soon as a change made from the agenda changes them.
A change made from the agenda is a keyword, a date, tags, a note or the clock.
- nil: none; \\<org-agenda-mode>\\[org-agenda-save-all-buffers] saves them.
- t: every agenda file.
- a list: those files, directories and patterns, as *ORG-AGENDA-FILES* takes
  them: '(\"~/notes/agenda.org\")."
  :values (or boolean (list-of file)))

(defun org-agenda-autosave-file-p (buffer)
  "True when BUFFER's file is one of *ORG-AGENDA-AUTOSAVE-FILES*, saved at once
after changes made from the agenda."
  (and *org-agenda-autosave-files* buffer (tuatara.buffer:buffer-file buffer)
       (member (tuatara.io:native (tuatara.buffer:buffer-file buffer))
               (org-agenda-file-paths (if (eq *org-agenda-autosave-files* t)
                                          (org-agenda-files-in-force)
                                          *org-agenda-autosave-files*))
               :test #'string=)))

(defun org-agenda-autosave (buffer)
  "Save BUFFER when it has changes not saved and its file is one of
*ORG-AGENDA-AUTOSAVE-FILES*, once a save of it under way is done (AGAIN, as
SAVE-BUFFER-WITH-CARE has it)."
  (when (and (org-agenda-autosave-file-p buffer) (tuatara.buffer:buffer-modified-p buffer))
    (save-buffer-with-care buffer :again t)))

(defun org-agenda-files-small-p (buffer)
  "True when the agenda files are small enough for BUFFER's agenda to be drawn
at once: their octets together, times the weeks of its span, at most
*ORG-AGENDA-AT-ONCE*."
  (let* ((view (org-agenda-view buffer))
         (weeks (if (eq (getf view :kind) :agenda)
                    (max 1 (ceiling (org-agenda-span-days (getf view :span) (getf view :start)) 7))
                    1)))
    (<= (* weeks (loop for key in (org-agenda-sources-key) sum (org-agenda-source-size key)))
        *org-agenda-at-once*)))

(defun org-agenda-redraw (buffer &key (point :keep))
  "Draw BUFFER's agenda again, of the view it is to show now: at once while
the agenda files are small (*ORG-AGENDA-AT-ONCE*), else worked out in the
background, the editor free meanwhile and the agenda shown once it is done.
POINT as ORG-AGENDA-APPLY has it."
  (if (org-agenda-files-small-p buffer)
      (org-agenda-render buffer :point point)
      (org-agenda-start-refresh buffer :point point)))

(defparameter *org-agenda-headline-only*
  '((org-schedule . "A list item's checkbox has no schedule: a headline's task has (~a)")
    (org-deadline . "A list item's checkbox has no deadline: a headline's task has (~a)")
    (org-set-tags-command . "A list item's checkbox has no tags: a headline's task has (~a)")
    (org-refile . "A list item's checkbox is not refiled: it moves with its heading, refiled from its file (~a)"))
  "The commands the agenda runs on a headline's task only, each with the words
said when its line is a list item's checkbox, ~a its title.")

(defparameter *org-agenda-line-time-commands* '(org-cancel-task org-schedule)
  "The commands that act on the time of the agenda's line they are run on, not on its entry's time open now
\(*ORG-AGENDA-OCCURRENCE*).")

(defun org-agenda-run-at (agenda item buffer start command)
  "Run COMMAND in BUFFER, point at START, as the agenda AGENDA runs it on the entry of its
line ITEM: in the whole buffer, the entry being perhaps outside the part shown, the change
remembered for undo from the agenda (\\<org-agenda-mode>\\[org-agenda-undo]) and the
agenda drawn again, once a date the repeat menu writes later is written too; the file saved
when it is one of *ORG-AGENDA-AUTOSAVE-FILES*. All COMMAND is to know of the line is bound
here, from ITEM, as it may run after the command that asked for it has ended
\(ORG-AGENDA-CALL-AT-ENTRY)."
  (let* ((before (first (tuatara.buffer:buffer-undo-stack buffer)))
         (clock *org-clock*)
         (*org-agenda-occurrence* (and (member command *org-agenda-line-time-commands*)
                                       (org-agenda-item-occurrence item)))
         (*org-after-date-written* (lambda ()
                                     (when (live-buffer-p buffer)
                                       (org-agenda-note-change agenda buffer before)
                                       (org-agenda-autosave buffer))
                                     (when (live-buffer-p agenda) (org-agenda-redraw agenda)))))
    (org-call-where buffer start command)
    (org-agenda-note-change agenda buffer before
                            ;; a clock of another file, ended as this one began
                            :ended (and clock (not (eq clock *org-clock*)) (not (eq (org-clock-buffer clock) buffer))
                                        (org-clock-buffer clock)))
    (org-agenda-autosave buffer)
    (org-agenda-redraw agenda)))

(defun org-agenda-note-change (agenda buffer before &key ended)
  "Remember for undo from the agenda AGENDA (\\<org-agenda-mode>\\[org-agenda-undo]) the change
made in BUFFER since its undo stack began with BEFORE, when one was; and ENDED, the buffer
whose clock the same command ended, which that undo leaves ended, or NIL."
  (let ((group (first (tuatara.buffer:buffer-undo-stack buffer))))
    (when (and group (not (eq group before)))
      (push (list buffer group (and ended (tuatara.buffer:buffer-name ended)))
            (tuatara.buffer:buffer-local agenda 'org-agenda-changes)))))

(defun org-agenda-act-on (agenda item command)
  "Run COMMAND on the entry of the agenda line ITEM of AGENDA, in its file's
buffer (visited unseen when it is not open), point on its headline
\(ORG-AGENDA-CALL-AT-ENTRY), and draw the agenda again; said instead when the entry is
not there as it was, or is a checkbox the command is not for
\(*ORG-AGENDA-HEADLINE-ONLY*)."
  (let* ((entry (org-item-entry item))
         (refused (and (eq (agenda-entry-kind entry) :checkbox)
                       (cdr (assoc command *org-agenda-headline-only*))))
         (buffer (and (not refused) (tuatara.io:visit-file (agenda-entry-file entry)))))
    (flet ((gone ()
             (message "That entry is no longer in its file as it was: ~
                      \\<org-agenda-mode>\\[revert-buffer] draws the agenda again, nothing changed")))
      (cond (refused (message refused (agenda-entry-title entry)))
            (buffer (org-agenda-call-at-entry
                     buffer entry
                     (lambda (start) (if start (org-agenda-run-at agenda item buffer start command) (gone)))))
            (t (gone))))))

(defun org-agenda-act (command &key elsewhere)
  "Run the Org command COMMAND on the entry of the agenda's line at point
\(ORG-AGENDA-ACT-ON); the buffer is left with the change, to be saved
\(\\<org-agenda-mode>\\[org-agenda-save-all-buffers]), or saved at once when it is one of
*ORG-AGENDA-AUTOSAVE-FILES*. With ELSEWHERE, in an Org buffer COMMAND runs
there as usual; in any other buffer it is said where it works."
  (cond ((org-agenda-here)
         (let ((agenda (current-buffer)) (item (org-agenda-item-at-point)))
           (when item (org-agenda-act-on agenda item command))))
        ((and elsewhere (typep (buffer-major-mode (current-buffer)) 'org-mode))
         (funcall command))
        (t (message "~(~a~) works on an entry of the agenda~:[~; or an Org file~]" command elsewhere))))

(define-command org-agenda-undo (:cursors :once)
  "Undo the last change made from this agenda, in the file it was made in,
and draw the agenda again; when the file was changed there since, nothing is
undone and you are told to undo in the file first. A clock the change ended in
another file stays ended, which is said."
  (let ((agenda (org-agenda-here)))
    (if (null agenda)
        (message "Only in an agenda")
        (let ((change (pop (tuatara.buffer:buffer-local agenda 'org-agenda-changes))))
          (destructuring-bind (&optional buffer group ended) change
            (cond ((null change) (message "No change made from this agenda to undo"))
                  ((not (live-buffer-p buffer))
                   (message "The file of that change is no longer open: nothing undone"))
                  ((not (eq group (first (tuatara.buffer:buffer-undo-stack buffer))))
                   (push change (tuatara.buffer:buffer-local agenda 'org-agenda-changes))
                   (message "~a was changed since, by you or as a clock ended: undo there first"
                            (tuatara.buffer:buffer-name buffer)))
                  (t (tuatara.buffer:buffer-undo buffer)
                     (org-agenda-autosave buffer)
                     (org-agenda-redraw agenda)
                     (message "Undone in ~a~@[; the clock ended in ~a stays ended~]"
                              (tuatara.buffer:buffer-name buffer) ended))))))))

(define-command org-agenda-todo (:cursors :once)
  "Change the TODO keyword of the entry on the agenda's line to its next, as
\\<org-mode>\\[org-todo] does in its file: a task done is noted with CLOSED:, one that
repeats moves on to its next date."
  (org-agenda-act 'org-todo))

(defun org-agenda-item-occurrence (item)
  "The time of the entry the agenda line ITEM stands for, as
*ORG-AGENDA-OCCURRENCE* takes it, an occurrence for a line on the day of
its time, NIL for one of a time before or to come listed today (Sched. 2x:,
In 3 d.:), which stands for the time open now."
  (and (or (org-item-type-in item "scheduled" "timestamp")
           (and (org-item-type-in item "deadline") (eql 0 (org-item-deadline-days item))))
       (cons (org-item-day item) (org-item-time item))))

(define-command org-agenda-cancel-task (:cursors :once)
  "Cancel the task on the agenda's line, as \\<org-mode>\\[org-cancel-task] does in its
file: its keyword made CANCELLED and noted with CLOSED:. One whose date
repeats asks: \\`t' cancels the time of the line alone, on whatever day it
is, the rest going on; \\`s' ends the series."
  (let ((item (org-agenda-item-at-point)))
    (if (and item (org-item-type-in item "cancelled" "repeat-done"))
        (message "That line is of a time ~:[done~;cancelled~] already" (org-item-type-in item "cancelled"))
        (org-agenda-act 'org-cancel-task))))

(define-command org-agenda-schedule (:cursors :once)
  "Schedule the entry on the agenda's line, the date asked for as
\\<org-mode>\\[org-schedule] asks it; with \\[universal-argument], take its scheduling away.
One whose date repeats asks: \\`t' moves the time of the line alone to the
day asked for, \\`s' schedules the series."
  (let ((item (org-agenda-item-at-point)))
    (if (and item (org-item-type-in item "cancelled" "repeat-done" "moved") (not (prefix-argument)))
        (message "That line is of a time ~a: its own line, if any, is the one to move"
                 (cond ((org-item-type-in item "cancelled") "cancelled")
                       ((org-item-type-in item "moved") "moved away")
                       (t "done")))
        (org-agenda-act 'org-schedule))))

(define-command org-agenda-deadline (:cursors :once)
  "Give the entry on the agenda's line a deadline, the date asked for as
\\<org-mode>\\[org-deadline] asks it; with \\[universal-argument], take it away. In an Org file, the
headline point is under."
  (org-agenda-act 'org-deadline :elsewhere t))

(define-command org-agenda-set-tags (:cursors :once)
  "Set the tags of the entry on the agenda's line, asked for as
\\<org-mode>\\[org-set-tags-command] asks them. In an Org file, the headline point is under."
  (org-agenda-act 'org-set-tags-command :elsewhere t))

(define-command org-agenda-add-note (:cursors :once)
  "Add a note to the entry on the agenda's line, as \\<org-mode>\\[org-add-note] adds one.
In an Org file, to the entry point is under."
  (org-agenda-act 'org-add-note :elsewhere t))

(define-command org-agenda-clock-out (:cursors :once)
  "Clock out, as \\<org-mode>\\[org-clock-out] does, from the agenda: the clock's file saved
at once when it is one of *ORG-AGENDA-AUTOSAVE-FILES*."
  (org-clock-out))

(define-command org-agenda-clock-cancel (:cursors :once)
  "Cancel the clock, as \\<org-mode>\\[org-clock-cancel] does, from the agenda: the clock's
file saved at once when it is one of *ORG-AGENDA-AUTOSAVE-FILES*."
  (org-clock-cancel))

(define-command org-agenda-clock-in (:cursors :once)
  "Clock in on the entry on the agenda's line, as \\<org-mode>\\[org-clock-in]
does: a clock running is clocked out first."
  (org-agenda-act 'org-clock-in))

(define-command org-agenda-save-all-buffers (:cursors :once)
  "Save the buffers of the agenda files (*ORG-AGENDA-FILES*, and those added to
them) with changes not saved, those the agenda changed among them; other Org
buffers are left as they are (\\[org-save-all-org-buffers] saves them all)."
  (let ((paths (org-agenda-file-paths)))
    (save-org-buffers-where (lambda (buffer)
                              (member (tuatara.io:native (tuatara.buffer:buffer-file buffer)) paths :test #'equal))
                            "~[No agenda file to save~;Saved 1 agenda file~:;Saved ~:*~d agenda files~]")))

;;; The calendar and the agenda

(defun org-calendar-mark-source (first last)
  "For the calendar (*CALENDAR-MARK-FUNCTIONS*): on the editor's thread, the
agenda files open as their buffers have them (ORG-AGENDA-OPEN-SNAPSHOT) and
the agenda's settings; the function that, on a thread of its own, looks at
the others on disk (ORG-AGENDA-SNAPSHOT-WITH) and gives the days from FIRST to
LAST the agenda lists entries on. NIL with no agenda files."
  (and (org-agenda-files-in-force)
       (org-agenda-work
        (lambda ()
          (let ((last-day nil))
            ;; the lines come day by day: each day with any once
            (loop for item in (org-agenda-span first (1+ (- last first))
                                               :files (mapcar #'first *org-agenda-snapshot*) :log nil)
                  for day = (org-item-day item)
                  unless (eql day last-day)
                    collect (setf last-day day)))))))

(define-command org-calendar-goto-agenda (:cursors :once)
  "Show the agenda of the week holding the calendar's day at point, point on
that day."
  (let ((day (calendar-cursor-date)))
    (org-agenda-week :day day :point (list :day day))))

(define-command org-agenda-goto-calendar (:cursors :once)
  "Show the calendar on the day of the agenda line at point."
  (let ((buffer (org-agenda-here)))
    (calendar-open (or (and buffer (org-agenda-day-at-point buffer)) (org-today)))))

(defun install-org-agenda-view (editor)
  "Bind the agenda's keys, undo's among them (those EDITOR runs undo by, and u),
and the calendar's key that shows the agenda of its day. And keep an agenda
shown current by itself: drawn again when an agenda file changes on disk, its
directory watched (ORG-AGENDA-DIRECTORIES-CHANGED), and every
*ORG-AGENDA-REFRESH-MINUTES* and at midnight (ORG-AGENDA-REFRESH-TICK). And, as
Tuatara starts, take up the clocks left running in the agenda files
\(ORG-CLOCK-START-TICK)."
  (dolist (key (cons "u" (where-is 'undo (list (editor-global-keymap editor)))))
    (define-key *org-agenda-keymap* key 'org-agenda-undo))
  (define-keys *org-agenda-keymap* '(("RET" org-agenda-switch-to) ("TAB" org-agenda-goto)
                                     ("l" org-agenda-later) ("h" org-agenda-earlier)
                                     ("C-f" org-agenda-later) ("C-b" org-agenda-earlier) ("g h" org-agenda-goto-today)
                                     ("g g" beginning-of-buffer) ("g e" end-of-buffer) ("g l" org-agenda-previous-view)
                                     ;; the views, spans and changes to entries, a key each
                                     ("a" org-agenda) ("C-c W" org-agenda-week-view) ("C-c M" org-agenda-month-view)
                                     ("C-c Y" org-agenda-year-view) ("C-c D" org-agenda-day-view)
                                     ("L" org-agenda-log-mode)
                                     ("C-c C-t" org-agenda-todo) ("C-c X" org-agenda-cancel-task)
                                     ("C-c J" org-clock-goto)
                                     ("C-c I" org-agenda-clock-in) ("C-c O" org-agenda-clock-out)
                                     ("C-c C" org-agenda-clock-cancel)
                                     ("C-c C-s" org-agenda-schedule) ("C-c C-d" org-agenda-deadline)
                                     ("C-c C-q" org-agenda-set-tags) ("C-c C-z" org-agenda-add-note)
                                     ("C-c C-w" org-agenda-refile)
                                     ("s" org-agenda-save-all-buffers) ("c" org-agenda-goto-calendar)
                                     ("i" org-capture-on-day)))
  (pushnew 'org-agenda-refresh-tick *tick-functions*)
  (pushnew 'org-clock-start-tick *tick-functions*)
  (follow-directories-for 'org-agenda-watched-directories 'org-agenda-directories-changed :tells t)
  (pushnew 'org-calendar-mark-source *calendar-mark-functions*)
  (pushnew '(:calendar-marked org-calendar-goto-agenda "agenda") *calendar-day-openers* :test #'equal)
  (define-keys (mode-keymap 'calendar-mode) '(("a" org-calendar-goto-agenda) ("i" org-capture-on-day)))
  (commands-for-mode 'calendar-mode "the calendar (\\[calendar])" 'org-capture-on-day))

(commands-for-mode 'org-agenda-mode "The agenda (\\[org-agenda])"
                   'org-agenda-switch-to 'org-agenda-goto 'org-agenda-later 'org-agenda-earlier
                   'org-agenda-goto-today 'org-agenda-day-view 'org-agenda-log-mode 'org-agenda-previous-view
                   'org-agenda-todo 'org-agenda-schedule 'org-agenda-clock-in 'org-capture-on-day)
