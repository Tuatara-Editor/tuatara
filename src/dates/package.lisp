;;;; src/dates/package.lisp --- Package definition for tuatara.dates.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(defpackage #:tuatara.dates
  (:use #:cl)
  (:import-from #:tuatara.runtime #:define-record)
  (:documentation "Dates and times, in one place for the whole editor.
It holds days as numbers for any date of the Gregorian calendar, back to their
year, month and day, weekdays, ISO weeks, month lengths and leap years. It
holds local time of a day and back for any year, time zones by name, the names
of the days and months, and a time written in a pattern of % specifiers. It
also reads dates and times where a text writes them.")
  (:export #:time-words #:duration-words #:utc-time-words #:utc-universal-time #:day-number #:day-date #:weekday
           #:week-start #:iso-week
           #:iso-week-monday
           #:year-day #:leap-year-p #:month-length #:valid-date-p #:add-months
           #:day-universal-time #:time-day #:local-offset #:+unix-epoch+ #:mtime-universal-time
           #:stamp-modified-time
           #:*weekday-names* #:*short-weekday-names* #:*month-names* #:*short-month-names* #:weekday-of-word
           #:month-of-word #:*ordinal-words* #:ordinal-of-word
           #:format-day #:format-time #:short-time-words #:read-date-text #:pdf-date-words #:iso-date-time
           #:from-now-time
           #:+day-nanoseconds+ #:ascii-digit #:fixed-digits #:short-digits #:char-at-p #:hour-minute-at #:meridiem-at
           #:meridiem-hour #:time-at #:time-range-at #:find-time-range
           #:read-time-range #:time-range-text #:date-time-text #:clock-at #:zone-at
           #:written-date-at #:date-time-at #:utc-moment #:moment< #:moment-after
           #:time-zone #:time-zone-p #:time-zone-name #:time-zone-rule #:fixed-time-zone #:ruled-time-zone
           #:time-zone-named #:time-zone-name-p #:system-time-zone-name #:system-time-zone
           #:zone-offset #:zone-local-time #:zone-universal-time #:read-zone-rule #:rule-day
           #:zone-rule #:make-zone-rule #:zone-rule-standard-name #:zone-rule-standard-offset #:zone-rule-daylight-name
           #:zone-rule-daylight-offset #:zone-rule-to-daylight #:zone-rule-to-standard))
