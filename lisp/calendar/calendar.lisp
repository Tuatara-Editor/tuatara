;;;; lisp/calendar/calendar.lisp --- The calendar: months side by side, moved by day, week, month and year.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; *Calendar* shows the month point is in with those around it
;;;; (*CALENDAR-MONTHS*), and point on a day moves by days, weeks, months and years, the
;;;; months scrolling as it goes. Today is marked, and the days other parts of
;;;; the editor name (*CALENDAR-MARK-FUNCTIONS*: the days with agenda entries)
;;;; are marked as they are worked out in the background. Days are numbered as
;;;; the agenda numbers them, from 1900-01-01, any year at all.

(in-package #:tuatara.defaults)

(define-setting *calendar-week-start-day* 1
  "The day a week begins on in the calendar.
- 0: Sunday.
- 1: Monday, as standard.
- 2 to 5: Tuesday to Friday.
- 6: Saturday."
  :values (integer 0 6))

(define-setting *calendar-months* 3
  "How many months the calendar shows. When there are several, the month point
is in is among them, as many before it as after (one more after for an even
number).
- a whole number from 1 to 120 (ten years): that many months, three as
  standard; twelve for a year. A larger number is refused.
- nil: as many as fit side by side in its window (*CALENDAR-MONTHS-PER-ROW*,
  or the window's width)."
  :values (or (member nil) (integer 1 120)))

(define-setting *calendar-months-per-row* nil
  "How many months the calendar shows side by side, the rest of
*CALENDAR-MONTHS* in rows of them below, a blank line between.
- nil: as many as its window's width holds (three in 80 columns, four in
  105), as standard.
- a whole number: that many."
  :values (or (member nil) (integer 1 *)))

(defvar *calendar-mark-functions* '()
  "What marks days in the calendar, functions called on the editor's thread
with the first and last day numbers shown, each returning a function of no
arguments that a thread of its own calls, returning the days to mark: day
numbers (the agenda's, the days with entries), shown in :calendar-marked, or
\(DAY . FACE) for a face of its own (the journal's days, :calendar-journal).")

(defvar *calendar-day-openers* '()
  "What \\<calendar-mode>\\[calendar-open-day] opens on a day the calendar marks: each (FACE COMMAND
WHAT), COMMAND a calendar command opening what the days marked in FACE have,
asked for by its own key and named WHAT when a day is marked for more than
one (the journal's days, :calendar-journal, opened by
CALENDAR-JOURNAL-ENTRY, named \"journal entry\").")

(define-setting *calendar-mark-days* t
  "Whether the calendar marks the days *CALENDAR-MARK-FUNCTIONS* name (the days
with agenda entries) as soon as it shows them.
- t: it marks them at once.
- nil: it waits for \\<calendar-mode>\\[calendar-mark-days]."
  :values boolean)

(defparameter *calendar-weekend-days* '(0 6)
  "The days of the weekend, by WEEKDAY's numbers: Sunday and Saturday, shown
as such in the calendar's headers and the agenda's dates.")

(defparameter *calendar-left-margin* 5 "Columns left blank before the first month.")
(defparameter *calendar-month-width* 25
  "Columns from one month's start to the next's: seven days of three columns and four between.")

(defun calendar-date-words (number)
  "The day NUMBER as the calendar names it: Sat 2026-10-03, week 40."
  (format-day "%a %F, week %-V" number))

;;; The layout

(defun calendar-month-count ()
  "How many months the calendar shows: *CALENDAR-MONTHS*, at least one; when
it is NIL, as many as fit side by side (CALENDAR-ROW-COUNT)."
  (cond ((and (integerp *calendar-months*) (plusp *calendar-months*)) *calendar-months*)
        ((null *calendar-months*) (calendar-row-count))
        (t 3)))

(defvar *calendar-width* nil
  "While the calendar is laid out: the columns of the window it is for, or NIL.")

(defun calendar-row-count ()
  "How many months the calendar puts side by side: *CALENDAR-MONTHS-PER-ROW*,
else as many as *CALENDAR-WIDTH* holds (three when it is not known), at least one."
  (cond ((and (integerp *calendar-months-per-row*) (plusp *calendar-months-per-row*)) *calendar-months-per-row*)
        (*calendar-width* (max 1 (floor (- *calendar-width* *calendar-left-margin* -4) *calendar-month-width*)))
        (t 3)))

(defun calendar-months-before ()
  "How many of the months shown come before the one point is in: half of the
others, the rest after it (one before and one after with three)."
  (floor (1- (calendar-month-count)) 2))

(defun calendar-layout (year month)
  "The calendar of the months around MONTH of YEAR (*CALENDAR-MONTHS* of them,
*CALENDAR-MONTHS-PER-ROW* side by side, a blank line between rows of them), as
three values: its text, lines joined by line ends and none after the last. The
place of each day shown, a list of (DAY START END) of characters (END after its
last digit). And the spans of its titles and day names, (START END FACE) of
characters."
  (let ((lines (make-array 0 :adjustable t :fill-pointer t))
        (places '()) (spans '()) (band 0) (per-row (calendar-row-count)))
    (labels ((line (index)
               (loop while (<= (length lines) index)
                    do (vector-push-extend (make-array 0 :element-type 'character :adjustable t :fill-pointer t)
                                           lines))
               (aref lines index))
             (put (index column text &optional face)
               (let ((line (line index)))
                 (loop while (< (length line) column) do (vector-push-extend #\Space line))
                 (loop for c across text for i from column
                       do (if (< i (length line)) (setf (aref line i) c) (vector-push-extend c line)))
                 (when face (push (list index column (+ column (length text)) face) spans))
                 column)))
      (multiple-value-bind (first-year first-month) (add-months year month (- (calendar-months-before)))
        (dotimes (i (calendar-month-count))
          (multiple-value-bind (y m) (add-months first-year first-month i)
            (let* ((indent (+ *calendar-left-margin* (* *calendar-month-width* (mod i per-row))))
                   ;; a row of months below the last: a blank line after the lowest line it took
                   (base (if (and (plusp i) (zerop (mod i per-row))) (setf band (1+ (length lines))) band))
                   (title (format-day "%B %-Y" (day-number y m 1)))
                   (left (floor (- 20 (length title)) 2))
                   (first (day-number y m 1))
                   (blank (- first (week-start first *calendar-week-start-day*))))
              (put base indent (spaces 20))
              (put base (+ indent left) title :calendar-month-header)
              (dotimes (k 7)
                (let ((j (mod (+ *calendar-week-start-day* k) 7)))
                  (put (+ base 1) (+ indent (* 3 k)) (subseq (aref *short-weekday-names* j) 0 2)
                       (if (member j *calendar-weekend-days*) :calendar-weekend-header :calendar-weekday-header))
                  (put (+ base 1) (+ indent (* 3 k) 2) " ")))
              (dotimes (d (month-length y m))
                (let* ((cell (+ d blank))
                       (row (+ base 2 (floor cell 7)))
                       (column (+ indent (* 3 (mod cell 7)))))
                  (when (zerop (mod cell 7)) (put row indent ""))
                  (put row column (format nil "~2d " (1+ d)))
                  (push (list row (+ first d) column (+ column 2)) places))))))))
    ;; characters from the lines' starts
    (let ((starts (make-array (length lines))) (at 0))
      (dotimes (i (length lines))
        (setf (aref starts i) at)
        (incf at (1+ (length (aref lines i)))))
      (values (format nil "~{~a~^~%~}" (coerce lines 'list))
              (sort (loop for (row day start end) in places
                          collect (list day (+ (aref starts row) start) (+ (aref starts row) end)))
                    #'< :key #'first)
              (loop for (row start end face) in spans
                    collect (list (+ (aref starts row) start) (+ (aref starts row) end) face))))))

;;; The buffer

(define-major-mode calendar-mode special-mode
  "The calendar (\\[calendar]): the months around point's (*CALENDAR-MONTHS*), point on a day.
\\<calendar-mode>\\[calendar-forward-day] and \\[calendar-backward-day] move a
day, \\[calendar-forward-week] and \\[calendar-backward-week] a week,
\\[calendar-forward-month] and \\[calendar-backward-month] a month,
\\[calendar-forward-year] and \\[calendar-backward-year] a year.
\\[calendar-beginning-of-week], \\[calendar-end-of-week],
\\[calendar-beginning-of-month], \\[calendar-end-of-month],
\\[calendar-beginning-of-year] and \\[calendar-end-of-year] to the week's,
month's or year's ends; \\[calendar-scroll-left] and \\[calendar-scroll-right]
scroll a month, \\[calendar-next-months] and
\\[calendar-previous-months] a screenful. \\[calendar-goto-today] goes to
today, \\[calendar-goto-date] a date asked for, \\[calendar-other-month] a month
asked for; \\[calendar-print-day-of-year] and \\[calendar-iso-print-date] say
which day of the year and which ISO week it is. \\[calendar-mark-days] and
\\[calendar-unmark] mark and unmark the days with agenda entries;
\\[quit-window] leaves; \\[revert-buffer] draws it again."
  :lighter "Calendar" :interactive nil)

(defmethod mode-wraps-p ((mode calendar-mode))
  "The calendar is laid out in columns of days: its lines never wrap."
  nil)

(defun calendar-buffer ()
  "The *Calendar* buffer, made in calendar mode when there is none."
  (find-or-make-buffer "*Calendar*" :mode 'calendar-mode
                                    :made (lambda (buffer)
                                            ;; a grid of days, no lines to number; in the modal editing, its own few
                                            ;; keys
                                            (choose-display buffer 'line-numbers nil)
                                            (setf (tuatara.buffer:buffer-local buffer :tuatara-support-keymap)
                                                  *tuatara-calendar-keymap*))))

(defun calendar-days-of (buffer)
  "The places of the days BUFFER shows: a vector of (DAY START END), octets."
  (tuatara.buffer:buffer-local buffer 'calendar-days #()))

(defun calendar-octet-places (text)
  "A function of a character place in TEXT giving its octet place: the
octets of each character are counted once, and only when there is a character
of more than one octet (in a month's name)."
  (if (every (lambda (c) (< (char-code c) 128)) text)
      #'identity
      (let ((places (make-array (1+ (length text)) :element-type 'fixnum)) (at 0))
        (dotimes (i (length text))
          (setf (aref places i) at)
          (incf at (tuatara.text:char-octet-length (char text i))))
        (setf (aref places (length text)) at)
        (lambda (chars) (aref places chars)))))

(defun calendar-render (buffer year month)
  "Show the months around MONTH of YEAR in BUFFER, a calendar, laid out for
the width of the window it is shown in (the selected one when none shows it)."
  (multiple-value-bind (text places spans count)
      (let ((*calendar-width* (let ((window (or (buffer-window buffer)
                                                (editor-window *editor*))))
                                (and window (tuatara.display:window-width window)))))
        (multiple-value-call #'values (calendar-layout year month) (calendar-month-count)))
    (let* ((octets (calendar-octet-places text))
           (days (map 'vector (lambda (place) (destructuring-bind (day start end) place
                                                (list day (funcall octets start) (funcall octets end))))
                      places)))
      (set-made-text buffer text :spans (loop for (start end face) in spans
                                              collect (list (funcall octets start) (funcall octets end) face))
                                 :refill 'calendar-refill)
      (setf (tuatara.buffer:buffer-local buffer 'calendar-shown) (list year month)
            (tuatara.buffer:buffer-local buffer 'calendar-count) count
            (tuatara.buffer:buffer-local buffer 'calendar-days) days)
      (calendar-start-marks buffer))))

(defun calendar-refill (buffer)
  "Draw the calendar BUFFER again, the same months for the window's width as
it is now, its days marked again, point on the same day (\\[revert-buffer])."
  (let ((day (calendar-date-at buffer)))
    (destructuring-bind (year month) (tuatara.buffer:buffer-local buffer 'calendar-shown)
      (calendar-render buffer year month))
    (when day (calendar-show-day buffer day :from day))))

(defun calendar-shown-range (buffer)
  "The first and last day numbers BUFFER shows, as two values."
  (let ((days (calendar-days-of buffer)))
    (values (first (aref days 0)) (first (aref days (1- (length days)))))))

(defun calendar-visible-p (buffer day)
  "True when the calendar BUFFER shows the day DAY."
  (let ((days (calendar-days-of buffer)))
    (and (plusp (length days)) (<= (first (aref days 0)) day (first (aref days (1- (length days))))))))

(defun calendar-place (buffer day)
  "Where the calendar BUFFER shows the day DAY, as (DAY START END), or NIL."
  (find day (calendar-days-of buffer) :key #'first))

(defun calendar-date-at (buffer)
  "The day point is on in the calendar BUFFER, or the nearest before it in the
text; NIL before the first."
  (let ((point (tuatara.buffer:buffer-point buffer))
        (best nil)
        (best-end -1))
    (loop for (day start end) across (calendar-days-of buffer)
          when (<= start point end) do (return-from calendar-date-at day)
          when (< best-end end point) do (setf best day best-end end))
    best))

(defun calendar-cursor-date ()
  "The day point is on in the current calendar, today when none."
  (or (calendar-date-at (current-buffer)) (org-today)))

(defun calendar-show-day (buffer day &key centre
                                          (from (and (plusp (length (calendar-days-of buffer)))
                                                     (calendar-date-at buffer))))
  "Put point on the day DAY in the calendar BUFFER, on its last digit, the
months shown moved so that DAY's is in the middle when it is not shown, or
with CENTRE. FROM, the day point leaves (the day it is on, as standard), is
kept for \\<*tuatara-calendar-keymap*>\\[calendar-jump-back]."
  (when (and from (/= from day))
    (setf (tuatara.buffer:buffer-local buffer 'calendar-last-day) from))
  (when (or centre (not (calendar-visible-p buffer day)))
    (multiple-value-bind (year month) (day-date day)
      (calendar-render buffer year month)))
  (let ((place (calendar-place buffer day)))
    (when place
      (setf (tuatara.buffer:buffer-point buffer) (1- (third place)))
      (dolist (window (buffer-windows buffer))
        (setf (tuatara.display:window-point window) (1- (third place)))))))

(define-command calendar (:cursors :once)
  "Show the calendar: the month of today and the months either side, below the
window you are in, point on today. Its keys are calendar mode's
\(\\[describe-bindings] there lists them): \\<calendar-mode>\\[calendar-forward-day] and
\\[calendar-backward-day] a day, \\[calendar-forward-week] and \\[calendar-backward-week] a week,
\\[calendar-goto-today] today, \\[quit-window] leaves."
  (calendar-open (org-today)))

(define-command calendar-here (:cursors :once)
  "Show the calendar in the window you are in, in place of its buffer, point
on today; \\<calendar-mode>\\[quit-window] brings that buffer back. \\[calendar] shows it below instead."
  (let* ((buffer (calendar-buffer))
         (window (editor-window *editor*))
         (old (tuatara.display:window-buffer window))
         (today (org-today)))
    (calendar-show-day buffer today :centre t)
    (show-buffer buffer)
    (let ((shown (editor-window *editor*)))
      (when (and (eq shown window) (not (eq old buffer)) (null (tuatara.display:window-quit-restore window)))
        (setf (tuatara.display:window-quit-restore window) old)))
    (calendar-show-day buffer today)))

(defun calendar-open (day)
  "Show the calendar with point on the day DAY, its window selected."
  (let ((buffer (calendar-buffer)))
    (calendar-show-day buffer day :centre t)
    (pop-to-buffer buffer)
    (calendar-show-day buffer day)
    buffer))

(defun calendar-move (days)
  "Move point in the current calendar DAYS days on (back, when negative)."
  (calendar-show-day (current-buffer) (+ (calendar-cursor-date) days)))

(defun day-months-on (day months)
  "The day number MONTHS months on from the day number DAY (back, when
negative): the same day of the month, or the month's last when it has fewer."
  (multiple-value-bind (year month date) (day-date day)
    (multiple-value-bind (y m) (add-months year month months)
      (day-number y m (min date (month-length y m))))))

(defun calendar-move-months (months)
  "Move point in the current calendar MONTHS months on: to the same day of
the month, or the month's last when it has fewer."
  (calendar-show-day (current-buffer) (day-months-on (calendar-cursor-date) months)))

(define-command calendar-forward-day (:cursors :once)
  "Move point a day on in the calendar; with a count, that many."
  (calendar-move (prefix)))

(define-command calendar-backward-day (:cursors :once)
  "Move point a day back in the calendar; with a count, that many."
  (calendar-move (- (prefix))))

(define-command calendar-forward-week (:cursors :once)
  "Move point a week on in the calendar; with a count, that many."
  (calendar-move (* 7 (prefix))))

(define-command calendar-backward-week (:cursors :once)
  "Move point a week back in the calendar; with a count, that many."
  (calendar-move (* -7 (prefix))))

(define-command calendar-forward-month (:cursors :once)
  "Move point a month on in the calendar, to the same day of the month (or its last); with a count, that many."
  (calendar-move-months (prefix)))

(define-command calendar-backward-month (:cursors :once)
  "Move point a month back in the calendar, to the same day of the month (or its last); with a count, that many."
  (calendar-move-months (- (prefix))))

(define-command calendar-forward-year (:cursors :once)
  "Move point a year on in the calendar; with a count, that many."
  (calendar-move-months (* 12 (prefix))))

(define-command calendar-backward-year (:cursors :once)
  "Move point a year back in the calendar; with a count, that many."
  (calendar-move-months (* -12 (prefix))))

(define-command calendar-beginning-of-week (:cursors :once)
  "Move point to the start of the week it is in (*CALENDAR-WEEK-START-DAY*); on it, a week back.
With a count N, to the Nth start of a week before point; with a negative
count, to that many starts after it."
  (let ((day (calendar-cursor-date)) (n (prefix)))
    (calendar-show-day (current-buffer)
                       (cond ((plusp n) (- (week-start (1- day) *calendar-week-start-day*) (* 7 (1- n))))
                             ((minusp n) (- (week-start day *calendar-week-start-day*) (* 7 n)))
                             (t day)))))

(define-command calendar-end-of-week (:cursors :once)
  "Move point to the end of the week it is in; on it, a week on.
With a count N, to the Nth end of a week after point; with a negative count,
to that many ends before it."
  (let ((day (calendar-cursor-date)) (n (prefix)))
    (calendar-show-day (current-buffer)
                       (cond ((plusp n) (+ (week-start (1+ day) *calendar-week-start-day*) 6 (* 7 (1- n))))
                             ((minusp n) (+ (week-start day *calendar-week-start-day*) 6 (* 7 n)))
                             (t day)))))

(define-command calendar-beginning-of-month (:cursors :once)
  "Move point to the first day of its month."
  (multiple-value-bind (year month) (day-date (calendar-cursor-date))
    (calendar-show-day (current-buffer) (day-number year month 1))))

(define-command calendar-end-of-month (:cursors :once)
  "Move point to the last day of its month."
  (multiple-value-bind (year month) (day-date (calendar-cursor-date))
    (calendar-show-day (current-buffer) (day-number year month (month-length year month)))))

(define-command calendar-beginning-of-year (:cursors :once)
  "Move point to the first day of its year."
  (calendar-show-day (current-buffer) (day-number (day-date (calendar-cursor-date)) 1 1)))

(define-command calendar-end-of-year (:cursors :once)
  "Move point to the last day of its year."
  (calendar-show-day (current-buffer) (day-number (day-date (calendar-cursor-date)) 12 31)))

(defun calendar-scroll (months)
  "Show the months MONTHS on from those shown (back, when negative). Point
stays on its day when it is still shown, else goes to today when today is,
else to the first day of the middle month."
  (let* ((buffer (current-buffer))
         (old (calendar-cursor-date))
         (today (org-today)))
    (destructuring-bind (year month) (tuatara.buffer:buffer-local buffer 'calendar-shown)
      (multiple-value-bind (y m) (add-months year month months)
        (calendar-render buffer y m)
        (calendar-show-day buffer (cond ((calendar-visible-p buffer old) old)
                                        ((calendar-visible-p buffer today) today)
                                        (t (day-number y m 1)))
                           :from old)))))

(define-command calendar-scroll-left (:cursors :once)
  "Show the next month, the months moving left; with a count, that many."
  (calendar-scroll (prefix)))

(define-command calendar-scroll-right (:cursors :once)
  "Show the month before, the months moving right; with a count, that many."
  (calendar-scroll (- (prefix))))

(define-command calendar-next-months (:cursors :once)
  "Show the months after those shown, as many as are shown (*CALENDAR-MONTHS*,
three as standard); with a count, that many times as many."
  (calendar-scroll (* (tuatara.buffer:buffer-local (current-buffer) 'calendar-count 3) (prefix))))

(define-command calendar-previous-months (:cursors :once)
  "Show the months before those shown, as many as are shown (*CALENDAR-MONTHS*,
three as standard); with a count, that many times as many."
  (calendar-scroll (* (- (tuatara.buffer:buffer-local (current-buffer) 'calendar-count 3)) (prefix))))

(define-command calendar-jump-back (:cursors :once)
  "Go back to the day point was on before it last moved; again, and back to
the day after once more."
  (let ((day (tuatara.buffer:buffer-local (current-buffer) 'calendar-last-day)))
    (if day
        (calendar-show-day (current-buffer) day)
        (message "Point has not moved in the calendar yet"))))

(define-command calendar-goto-today (:cursors :once)
  "Move point to today, the months around it shown."
  (calendar-show-day (current-buffer) (org-today) :centre t))

(defun calendar-read-day (text)
  "The day number TEXT names: 2026-10-03, 2026-10 (its first day), or what
a date asked for reads (READ-DATE-TEXT: fri, +3d, oct 3); NIL for none."
  (let* ((text (string-trim " " text))
         (end (length text))
         (month (and (= end 7) (char-at-p text 4 end "-") (fixed-digits text 0 4 end) (fixed-digits text 5 2 end))))
    (multiple-value-bind (y m d at) (written-date-at text 0 end :iso)
      (cond ((eql at end) (day-number y m d))
            (month (and (<= 1 month 12) (day-number (fixed-digits text 0 4 end) month 1)))
            (t (values (ignoring-errors-reported ("reading the date ~a" text) (read-date-text text (org-today)))))))))

(define-command calendar-goto-date (:cursors :once)
  "Move point to a date asked for (READ-DATE), the day shown as it is typed:
2026-12-24, 2026-12, or as any date asked for is read (tomorrow, fri, +3d,
dec 24)."
  (let ((day (nth-value 1 (read-date "Go to date: " :reader #'calendar-read-day
                                                    :shown (lambda (day &rest time)
                                                             (declare (ignore time))
                                                             (format-day "%F %a" day))))))
    (if day (calendar-show-day (current-buffer) day :centre t) (message "That is no date"))))

(defun calendar-two-digit-year (digits)
  "The year the two DIGITS of a year stand for, as '27: of the hundred years
around this one, the one ending in them (2027 in 2026, 1999 for '99)."
  (let* ((this (nth-value 0 (day-date (org-today))))
         (year (+ (* 100 (floor this 100)) (parse-integer digits))))
    (cond ((> (- year this) 50) (- year 100))
          ((> (- this year) 50) (+ year 100))
          (t year))))

(defun calendar-read-month (text)
  "The first day of the month TEXT names, as a day number, such as jan '27, jan
27, january 2027 (a month's name, three letters at least, then its year, two
digits, with or without ', for the year of this century nearest to this one,
four as it is). Jan alone for this year's; 2027-03. Or a date as
CALENDAR-READ-DAY reads it, its month. NIL for none."
  (let ((text (string-downcase (string-trim " " text))))
    (or (cl-ppcre:register-groups-bind (name short long) ("^([a-z]+)\\.?(?:\\s+(?:'?(\\d{2})|(\\d{4})))?$" text)
          (let ((m (month-of-word name)))
            (and m (day-number (cond (long (parse-integer long))
                                     (short (calendar-two-digit-year short))
                                     (t (nth-value 0 (day-date (org-today)))))
                               m 1))))
        (let ((day (calendar-read-day text)))
          (and day (multiple-value-bind (year month) (day-date day)
                     (day-number year month 1)))))))

(define-command calendar-other-month (:cursors :once)
  "Show the months around a month asked for, point on its first day: jan '27
\(or jan 27, january 2027) for January 2027, jan for this year's, 2027-03,
or a date (2027-03-14, fri, +3m) for its month, the month shown as it is
typed (READ-DATE)."
  (let ((day (nth-value 1 (read-date "Month (jan '27, 2027-03): " :reader #'calendar-read-month
                                                                 :shown (lambda (day &rest time)
                                                                          (declare (ignore time))
                                                                          (format-day "%B %Y" day))))))
    (if day
        (calendar-show-day (current-buffer) day :centre t)
        (message "That is no month: jan '27, january 2027 or 2027-03"))))

(define-command calendar-print-day-of-year (:cursors :once)
  "Say which day of its year the day at point is."
  (let* ((day (calendar-cursor-date))
         (year (day-date day))
         (of (year-day day))
         (left (- (day-number year 12 31) day)))
    (message "Day ~d of ~d; ~d day~:p remaining in the year" of year left)))

(define-command calendar-iso-print-date (:cursors :once)
  "Say the ISO date of the day at point: its day of the week, its week and its
year."
  (multiple-value-bind (year week weekday) (iso-week (calendar-cursor-date))
    (message "ISO date: Day ~d of week ~d of ~d" weekday week year)))

;;; A date asked for

(defun date-parts-typed (input today empty now &key on reader)
  "The day number, hour, minute, end hour and end minute INPUT names as
READ-DATE-TEXT reads it from TODAY, a time from now from the universal time
NOW, a list; EMPTY, such a list, when INPUT is blank and EMPTY is given.
With ON, a day number, INPUT is a time on that day (14:00, 10:00-11:30,
3pm), the day alone when blank and EMPTY is not given, or a time from now
when ON is today; a time from now on another day is (:REFUSED). With
READER, a function of INPUT giving a day number or NIL, the day is read by
it in place of READ-DATE-TEXT, no time with it."
  (let ((blank (zerop (length (string-trim '(#\Space #\Tab) input)))))
    (cond ((and blank empty) empty)
          (reader (list (funcall reader input) nil nil nil nil))
          ((null on) (multiple-value-list (read-date-text input today now)))
          (blank (list on nil nil nil nil))
          ((from-now-time input now)
           (if (= on today) (multiple-value-list (read-date-text input today now)) (list :refused)))
          (t (let ((parts (multiple-value-list (read-date-text (format nil "~a ~a" (format-day "%F" on) input) today))))
               ;; only a time: a day typed here, or one counted on from ON, names none
               (if (and (eql (first parts) on) (second parts)) parts (list nil)))))))

(defparameter *time-from-now-refusal* "A time from now (90m) is for today only: give the time of day"
  "What the time question of READ-DATE says of a time from now typed for a day other than today.")

(defun read-date (prompt &key (now (get-universal-time)) (shown #'date-time-text) follow other typed keymap details
                            empty on reader (initial ""))
  "Ask PROMPT for a date, read as READ-DATE-TEXT reads it (tomorrow, fri, +3d,
sep 30, 2026-12-24 14:00, 3pm, 50m from now), the date it reads shown below
as it is typed, as SHOWN, a function of its day number, hour, minute, end
hour and end minute, writes it (2026-12-24 Thu 14:00 unless given), \\`RET'
taking it. FOLLOW, when given, a function of the same, is called as each is
read. NOW is the universal time taken as now. OTHER, when given, reads what
is typed when it is no date: a function of it giving what it reads and the
words shown for it, or NIL. TYPED, when given, a function of what is typed,
is called each time it changes: while it returns true, nothing is offered to
take. KEYMAP, when given, holds keys of the question's own. Returns the
universal time of the date in local time, at midnight when no time is given,
and as the values after it its day number, hour, minute, end hour and end
minute; when what was typed is no date, what OTHER read of it, or NIL.
DETAILS are shown beside the question while it is asked
\(CALL-WITH-QUESTION-DETAILS). EMPTY, when given, a list of a day number,
hour, minute, end hour and end minute, is what nothing typed names, in place
of today.
With ON, a day number, the question asks the time on that day: 14:00, a
span 10:00-11:30, 3pm, or nothing for the day alone (or EMPTY). A time from
now (90m, 1h30m) is taken when ON is today; for another day it is refused,
the reason shown below, and :REFUSED returned when it is taken all the same.
READER, when given, a function of what is typed giving a day number or NIL,
reads the day in place of READ-DATE-TEXT. INITIAL is the text the question
starts with, as if typed."
  (let* ((today (nth-value 0 (time-day now)))
         (chosen (completing-read prompt
                                  (lambda (input)
                                    (if (and typed (funcall typed input))
                                        '()
                                        (let ((parts (date-parts-typed input today empty now :on on :reader reader)))
                                          (cond ((eq (first parts) :refused)
                                                 (list (make-candidate *time-from-now-refusal* :value parts)))
                                                ((first parts)
                                                 (when follow (apply follow parts))
                                                 (list (make-candidate (apply shown parts)
                                                                       :value parts :annotation "RET takes it")))
                                                (other
                                                 (multiple-value-bind (value words) (funcall other input)
                                                   (and value (list (make-candidate words
                                                                                    :value (list :other value)
                                                                                    :annotation "RET takes it")))))))))
                                  :filter nil :keymap keymap :details details :initial initial)))
    (cond ((and (consp chosen) (eq (first chosen) :other)) (second chosen))
          (t (let ((parts (if (consp chosen) chosen (date-parts-typed chosen today empty now :on on :reader reader))))
               (cond ((eq (first parts) :refused) :refused)
                     ((first parts)
                      (destructuring-bind (day hour minute end-hour end-minute) parts
                        (values (day-universal-time day (or hour 0) (or minute 0))
                                day hour minute end-hour end-minute)))
                     ((and other (stringp chosen)) (values (funcall other chosen)))))))))

;;; Marks

(defun calendar-marking-p (buffer)
  "True when the calendar BUFFER marks its days: as \\<calendar-mode>\\[calendar-mark-days] or \\[calendar-unmark]
last said there, else as *CALENDAR-MARK-DAYS* says."
  (let ((said (tuatara.buffer:buffer-local buffer 'calendar-marking :unsaid)))
    (if (eq said :unsaid) *calendar-mark-days* said)))

(define-record (calendar-marks (:include tuatara.runtime:job) (:constructor make-calendar-marks (buffer works))
                              (:copier nil))
  "The days a calendar BUFFER is to mark, worked out in the background, a job
\(TUATARA.RUNTIME:JOB): WORKS the functions that give them
\(*CALENDAR-MARK-FUNCTIONS*); MARKS, once done, the days they gave."
  (works nil :documentation "The functions that give the days CALENDAR-MARKS marks.")
  (marks nil :documentation "The days CALENDAR-MARKS gave, NIL until it is done."))

(tuatara.runtime:define-job-words calendar-marks
  :doing "Marking the days"
  :verb "mark the days"
  :left-words "the days are not marked"
  :at-exit :quiet)

(defmethod tuatara.runtime:job-holds-queue-p ((job calendar-marks))
  "False: the calendar's marks, worked out in the background, keep no other job of its buffer waiting."
  nil)

(defun calendar-start-marks (buffer)
  "Work out in the background, as a job of BUFFER, a calendar (CALENDAR-MARKS),
the days it is to mark (*CALENDAR-MARK-FUNCTIONS*), unless marks are off
there; they are put in as the job is taken in. Those being worked out for it
before are given up."
  (when (and *calendar-mark-functions* (calendar-marking-p buffer)
             (plusp (length (calendar-days-of buffer))))
    (multiple-value-bind (first last) (calendar-shown-range buffer)
      (let* ((works (loop for f in *calendar-mark-functions*
                          for work = (call-hook-function f first last)
                          when work collect work))
             (job (make-calendar-marks buffer works))
             (before (tuatara.buffer:buffer-local buffer 'calendar-marks-job)))
        (when before (tuatara.runtime:job-stop before))
        (setf (tuatara.buffer:buffer-local buffer 'calendar-marks-job) job)
        (tuatara.runtime:start-job-thread
         job (lambda (job)
               (setf (calendar-marks-marks job)
                     (loop for work in (calendar-marks-works job)
                           do (tuatara.runtime:job-check-stop)
                           append (tuatara.runtime:ignoring-errors-reported ("marking the calendar's days")
                                    (funcall work)))))
         :name "tuatara calendar marks")))))

(defmethod tuatara.runtime:job-take-in ((job calendar-marks))
  "Put in the marked days of a calendar worked out in the background, unless
others are worked out for it since, or marks were taken off meanwhile."
  (let ((buffer (calendar-marks-buffer job)))
    (when (and (live-buffer-p buffer)
               (eq (tuatara.buffer:buffer-local buffer 'calendar-marks-job) job))
      (setf (tuatara.buffer:buffer-local buffer 'calendar-marks-job) nil)
      (cond ((not (eq (calendar-marks-status job) :done))
             (message "~a" (tuatara.runtime:job-ending-words job)))
            ;; marks taken off meanwhile (calendar-unmark) stay off
            ((calendar-marking-p buffer)
             (setf (tuatara.buffer:buffer-local buffer 'calendar-marked)
                   (let ((table (make-hash-table)))
                     (dolist (mark (calendar-marks-marks job) table)
                       (multiple-value-bind (day face)
                           (if (consp mark) (values (car mark) (cdr mark)) (values mark :calendar-marked))
                         (pushnew face (gethash day table)))))))))))

(define-command calendar-mark-days (:cursors :once)
  "Mark the days with agenda entries in the calendar (as standard, with *CALENDAR-MARK-DAYS*)."
  (setf (tuatara.buffer:buffer-local (current-buffer) 'calendar-marking) t)
  (calendar-start-marks (current-buffer))
  (message "Marking the days with entries"))

(define-command calendar-open-day (:cursors :once)
  "Open what the day at point is marked for: its agenda, its journal entry,
whichever it has (*CALENDAR-DAY-OPENERS*); with more than one, asked which, each
by the shortest key that opens it alone, or by its number when it has none."
  (let* ((day (calendar-cursor-date))
         (marked (tuatara.buffer:buffer-local (current-buffer) 'calendar-marked))
         (openers (loop for opener in (reverse *calendar-day-openers*)
                        when (member (first opener) (and marked (gethash day marked))) collect opener)))
    (cond ((null marked)
           (message "No days are marked yet: \\<calendar-mode>\\[calendar-mark-days] marks them"))
          ((null openers) (message "Nothing is marked on ~a" (calendar-date-words day)))
          ((null (rest openers)) (funcall (second (first openers))))
          (t (let* ((keymaps (list (mode-keymap 'calendar-mode)))
                    ;; an opener with no key of its own answered by its number
                    (keys (loop for (nil command) in openers for n from 1
                                collect (or (first (sort (copy-list (where-is command keymaps)) #'< :key #'length))
                                            (princ-to-string n))))
                    (key (read-key-choice (format nil "Open on ~a:" (calendar-date-words day))
                                          (loop for k in keys for (nil nil what) in openers
                                                collect (cons k what)))))
               (funcall (second (nth (position key keys :test #'equal) openers))))))))

(define-command calendar-unmark (:cursors :once)
  "Take the marks off the calendar's days, until \\<calendar-mode>\\[calendar-mark-days] puts them back."
  (setf (tuatara.buffer:buffer-local (current-buffer) 'calendar-marking) nil
        (tuatara.buffer:buffer-local (current-buffer) 'calendar-marked) nil)
  (message "Marks taken off"))

(defun calendar-day-faces (faces)
  "The FACES a day is marked with (newest first, as the marks keep them), in the
order they are laid on it, each over the one before. They are as the marks came,
but the agenda's (:calendar-marked) last, so that a day with agenda entries
shows their colour whatever else marks it (a journal's day then shows its bold
and underline in that colour)."
  (stable-sort (reverse faces) #'< :key (lambda (face) (if (eq face :calendar-marked) 1 0))))

(defmethod mode-syntax-highlights ((mode calendar-mode) buffer rows)
  "The colours of the calendar in BUFFER's ROWS shown: those it was written
with, the days marked, the days chosen for a date asked for (its buffer-local
CALENDAR-CHOSEN, a list of day numbers) and today."
  (when (plusp (length rows))
    (let* ((from (tuatara.display:row-start (aref rows 0)))
           (to (tuatara.display:row-shown-end (aref rows (1- (length rows)))))
           (today (org-today))
           (marked (tuatara.buffer:buffer-local buffer 'calendar-marked))
           (chosen (tuatara.buffer:buffer-local buffer 'calendar-chosen))
           (days (calendar-days-of buffer))
           (spans '()))
      ;; one pass over the days, in the order of their numbers, those shown kept
      (loop for (day start end) across days
            when (and (< start to) (> end from))
              do (when marked
                   (dolist (face (calendar-day-faces (gethash day marked)))
                     (push (list start end face) spans)))
                   (when (and chosen (member day chosen))
                     (push (list start end :calendar-chosen) spans))
                   (when (= day today)
                     (push (list start end :calendar-today) spans)))
      (list (made-spans-between buffer from to) (nreverse spans)))))

(defmethod mode-marks-point-p ((mode calendar-mode))
  "The calendar marks the day at point itself (CALENDAR-POINT-HIGHLIGHTS)."
  t)

(defvar *calendar-face-generation* nil
  "The value of TUATARA.DISPLAY:*FACE-GENERATION* when CALENDAR-CURSOR-FACE last
set :calendar-selected (with *CALENDAR-FACE-CURSOR*), so that a paint that
changes neither does no work.")

(defvar *calendar-face-cursor* nil
  "The cursor colour CALENDAR-CURSOR-FACE saw last (see *CALENDAR-FACE-GENERATION*).")

(defun calendar-cursor-face (editor buffer)
  "Make :calendar-selected look as the cursor does in BUFFER, a calendar: its
ground the cursor's colour (the text's, when the cursor has none of its own),
its digits the text's ground, as a block cursor shows its character, both
given outright so that a marked day's colour does not show through. Changed
only when those colours have. In a theme without colours (plain), or one that
leaves them to the terminal, it is reverse video, bold and underlined instead."
  (let ((cursor (let ((*current-buffer* buffer)) (nth-value 1 (cursor-look editor)))))
    (unless (and (eql *calendar-face-generation* tuatara.display:*face-generation*)
                 (equal *calendar-face-cursor* cursor))
      (let ((colour (or cursor (tuatara.display:face-attribute :default :fg)))
            (ground (tuatara.display:face-attribute :default :bg)))
        (if (or (let ((theme (tuatara.display:find-theme tuatara.display:*current-theme*)))
                  (and theme (tuatara.display:theme-colourless theme)))
                (null ground)
                (null colour))
            (unless (and (tuatara.display:face-attribute :calendar-selected :reverse)
                         (null (tuatara.display:face-attribute :calendar-selected :bg)))
              (tuatara.display:set-face-attributes :calendar-selected :fg nil :bg nil :reverse t :bold t
                                                   :underline t))
            (unless (and (equal (tuatara.display:face-attribute :calendar-selected :bg) colour)
                         (equal (tuatara.display:face-attribute :calendar-selected :fg) ground)
                         (not (tuatara.display:face-attribute :calendar-selected :reverse)))
              (tuatara.display:set-face-attributes :calendar-selected :bg colour :fg ground :reverse nil :bold t
                                                   :underline nil))))
      (setf *calendar-face-generation* tuatara.display:*face-generation*
            *calendar-face-cursor* cursor))))

(defun calendar-point-highlights (editor window rows)
  "Highlight function: in a window showing the calendar, both digits of the day
at the window's point on the cursor's colour (:calendar-selected, as
CALENDAR-CURSOR-FACE sets it)."
  (declare (ignore rows))
  (let ((buffer (tuatara.display:window-buffer window)))
    (when (typep (buffer-major-mode buffer) 'calendar-mode)
      (let ((point (tuatara.display:window-point window)))
        (loop for (nil start end) across (calendar-days-of buffer)
              when (<= start point end)
                return (progn (calendar-cursor-face editor buffer)
                              (list (list start end :calendar-selected))))))))

(defun calendar-mode-line (editor buffer)
  "Mode line function: in a calendar, the day point is on, its weekday and ISO week."
  (declare (ignore editor))
  (when (typep (buffer-major-mode buffer) 'calendar-mode)
    (let ((day (calendar-date-at buffer)))
      (and day (calendar-date-words day)))))

(defun install-calendar ()
  "Bind the calendar mode keys (the modal editing's are in
*TUATARA-CALENDAR-KEYMAP*); show it below the window it is asked from, as tall
as it is, the window kept for it and selected; mark its days as they are
worked out, today on a bright ground and the day at point on the cursor's
colour."
  (let ((keymap (mode-keymap 'calendar-mode)))
    (define-keys keymap '(("<right>" calendar-forward-day) ("<left>" calendar-backward-day)
                          ("<down>" calendar-forward-week) ("<up>" calendar-backward-week)
                          ("M-}" calendar-forward-month) ("M-{" calendar-backward-month)
                          ("]" calendar-forward-year) ("[" calendar-backward-year)
                          ("C-e" calendar-end-of-week)
                          ("C-c a" calendar-beginning-of-week) ("C-c l" calendar-jump-back)
                          ("M-a" calendar-beginning-of-month) ("M-e" calendar-end-of-month)
                          ("M-<" calendar-beginning-of-year) ("M->" calendar-end-of-year)
                          (">" calendar-scroll-left) ("<" calendar-scroll-right)
                          ("<next>" calendar-next-months) ("<prior>" calendar-previous-months)
                          ("." calendar-goto-today) ("g d" calendar-goto-date) ("o" calendar-other-month)
                          ("p d" calendar-print-day-of-year) ("p c" calendar-iso-print-date)
                          ("m" calendar-mark-days) ("u" calendar-unmark) ("RET" calendar-open-day))))
  (commands-for-mode 'calendar-mode "the calendar (\\[calendar])"
                     'calendar-forward-day 'calendar-backward-day 'calendar-forward-week 'calendar-backward-week
                     'calendar-forward-month 'calendar-backward-month 'calendar-forward-year 'calendar-backward-year
                     'calendar-beginning-of-week 'calendar-end-of-week 'calendar-beginning-of-month
                     'calendar-end-of-month 'calendar-beginning-of-year 'calendar-end-of-year 'calendar-scroll-left
                     'calendar-scroll-right 'calendar-next-months 'calendar-previous-months
                     'calendar-goto-today 'calendar-jump-back 'calendar-goto-date 'calendar-open-day
                     'calendar-other-month 'calendar-print-day-of-year 'calendar-iso-print-date
                     'calendar-mark-days 'calendar-unmark)
  (place-buffers 'calendar-mode :below :size :fit :keep t :select t)
  (pushnew 'calendar-mode-line *mode-line-functions*)
  (add-highlight-function 'calendar-point-highlights :marks))
