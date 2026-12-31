;;;; lisp/org/notify.lisp --- Notifications on the desktop of the agenda's entries with a tag set for it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; While Tuatara runs, today's agenda is worked out on a thread of its own
;;;; about once a minute, from the agenda files as they are then, and each of
;;;; its entries with the tag *ORG-NOTIFY-TAG* names is told on the desktop by notify-send, some
;;;; minutes before its time and when the time comes, or, with a date alone,
;;;; once in the morning. Each is told once (NOTIFY, kept in *Notifications*
;;;; too); a task done is told no more. Alarms may come with it, each asked
;;;; for in the init file: the mode lines alight, the bell, a sound.

(in-package #:tuatara.defaults)

(define-setting *org-notify-tag* nil
  "The tag of the agenda's entries told on the desktop as their time comes.
The tag is a heading's own or one it takes from those above it.
- text: the tag, \"notify\" say.
- nil: no entry is told, and the agenda is not worked out for it. As
  standard."
  :values (or (member nil) string))

(define-setting *org-notify-before* 10
  "How many minutes before its time an entry with the tag *ORG-NOTIFY-TAG*
names is told.
It is told when the time comes as well. An entry's NOTIFY_BEFORE property
says otherwise for it.
- a time: minutes, or words such as \"15m\" or \"1h\", before; 0 for only when the
  time comes. 10 as standard.
- nil: only when the time comes."
  :values (or (member nil) (minutes 0 * :whole)))

(define-setting *org-notify-day-time* "08:00"
  "When an entry with the tag *ORG-NOTIFY-TAG* names, a date and no time of
day is told.
- a time of day as text, \"08:00\": at that time of the day, or as Tuatara
  starts when that is later.
- nil: such entries are never told."
  :values (or (member nil) string))

(define-setting *org-notify-alarms* nil
  "The alarms that go with an agenda entry told as its time comes.
- a list: each of
  - :flash: every mode line flashes twice in :mode-line-alarm, then stays lit
    until a key is pressed, so that it is seen without being heard.
  - :bell: the bell rings on every screen Tuatara shows on: a terminal's,
    over ssh too, which the terminal may show as a flash or a mark on its
    tab; or the desktop's for Tuatara's own window, which its accessibility
    settings may show as a flash of the screen.
  - a sound file's name, ~ standing for your home, such as
    \"/usr/share/sounds/freedesktop/stereo/bell.oga\": played on the computer
    Tuatara runs on by the first of pw-play, paplay and aplay found on the
    PATH; it runs apart from the editor, which never waits for it.
- nil: none (the standard)."
  :values (list-of (or (member :flash :bell) string)))

(defparameter *org-notify-sound-players* '("pw-play" "paplay" "aplay")
  "The programs that may play the agenda's alarm sound, the first found on the PATH used.")

(sb-ext:defglobal **org-notify-sound-said** nil
  "True once it has been said that the sound of *ORG-NOTIFY-ALARMS* cannot be played.")

(sb-ext:defglobal **org-notify-sent** (make-hash-table :test 'equal :synchronized t)
  "The notifications told so far, by what tells them apart: (FILE TITLE DAY
KIND TIME), KIND :BEFORE, :AT or :DAY, TIME the time of day (930), or NIL.")

(sb-ext:defglobal **org-notify-state** (list nil 0)
  "How the notifications stand, as a list: the thread working them out, or
NIL, the tick free once it has ended however it ended; when the tick looks
again; what the agenda files open were the last time they were worked out
\(ORG-NOTIFY-OPEN-KEY); when the next notification not yet told is due; and
when they were worked out last. The times are universal times.")

(defparameter *org-notify-disk-check* 600
  "The most seconds between two workings out of the notifications while the
agenda files open stay as they were and none is due, so that a file another
program changed on disk is seen.")

(defparameter *org-notify-carried-settings*
  (append *org-agenda-carried-settings*
          '(*org-notify-tag* *org-notify-before* *org-notify-day-time* *notify-program*
            *org-notify-alarms*))
  "The settings the notifications are worked out with, carried to their thread.")

(defun org-notify-property-minutes (text)
  "The whole minutes TEXT, an entry's NOTIFY_BEFORE property, gives, read as
*ORG-NOTIFY-BEFORE* takes words: minutes alone (15), or a time with its unit
\(15m, 1h, 1h30m); NIL for anything else, a time of no whole number of
minutes or one of more than a year."
  (multiple-value-bind (amount unit) (tuatara.runtime:seconds-in-words text)
    (let ((minutes (and amount (if unit (/ amount 60) amount))))
      (and (integerp minutes) (<= 0 minutes (* 366 24 60)) minutes))))

(defun org-notify-minutes-before (entry)
  "How many minutes before its time ENTRY is told: its NOTIFY_BEFORE
property (ORG-NOTIFY-PROPERTY-MINUTES), else *ORG-NOTIFY-BEFORE*; 0 for
none. A property that is no such time is passed over, and said in the debug
log."
  (let* ((own (agenda-entry-property-value entry "NOTIFY_BEFORE"))
         (minutes (and own (org-notify-property-minutes own))))
    (when (and own (not minutes))
      (tuatara.runtime:debug-report :alarm "NOTIFY_BEFORE ~s is no time in minutes: ~a used" own
                                    *org-notify-before*))
    (or minutes
        (and (integerp *org-notify-before*) (max 0 *org-notify-before*))
        0)))

(defun org-notify-entry-p (entry)
  "True when ENTRY, an agenda entry, is one to tell of: tagged *ORG-NOTIFY-TAG* and not done."
  (and *org-notify-tag* (member *org-notify-tag* (agenda-entry-tags entry) :test #'string=)
       (not (org-done-p entry))))

(defparameter *org-notify-furthest* (* 366 24 60)
  "The most minutes ahead an entry is looked for to be told before its time
\(ORG-NOTIFY-ITEMS). A NOTIFY_BEFORE property asking for more, in a file from
anywhere, has no more days worked out for it than these.")

(defun org-notify-items (paths now)
  "The agenda lines notifications are told from at the universal time NOW: those
of the entries to tell of (ORG-NOTIFY-ENTRY-P) in the agenda files PATHS, today's
and those of the days to come the longest notice of an entry reaches
\(ORG-NOTIFY-MINUTES-BEFORE, *ORG-NOTIFY-FURTHEST* at most), so that one for
soon after midnight is told before it."
  (let* ((today (org-today now))
         (entries (loop for path in paths collect (remove-if-not #'org-notify-entry-p (org-agenda-entries path))))
         (notice 0))
    (dolist (of-file entries)
      (dolist (entry of-file)
        (setf notice (max notice (min *org-notify-furthest* (org-notify-minutes-before entry))))))
    (loop for day from today to (max today (org-today (+ now (* 60 notice))))
          append (org-agenda-day day :files paths :today today :log nil :entries-by-file entries))))

(defun org-notify-due (items now)
  "The notifications due at the universal time NOW of ITEMS, the agenda lines
of today and of days to come (ORG-NOTIFY-ITEMS), each (KEY TITLE WORDS) (KEY as
**ORG-NOTIFY-SENT** keeps them). They are those for a line of an entry to tell
of (ORG-NOTIFY-ENTRY-P), scheduled, a deadline on its day, a timestamp or a
range of days, or a repeating task past due, with a time of day, from
ORG-NOTIFY-MINUTES-BEFORE minutes before it until it comes, and for five
minutes from when it comes. With none, from *ORG-NOTIFY-DAY-TIME* on that day.
Those told already are left out. As a second value, the universal time the next
of the others is due, the start of tomorrow at the latest."
  (let* ((today (org-today now))
         (next (day-universal-time (1+ today)))
         (due '()))
    (flet ((later (time) (when (< now time next) (setf next time))))
      (dolist (item items)
        (let ((entry (org-item-entry item)) (day (org-item-day item)))
          (when (and day (<= today day) (org-notify-entry-p entry)
                     (or (org-item-type-in item "scheduled" "deadline" "timestamp" "block")
                         ;; a repeating task left undone is due again at its time each day
                         (and (org-item-type-in item "past-scheduled")
                              (let ((facts (agenda-entry-facts entry)))
                                (or (third (getf facts :scheduled))
                                    (find :scheduled (getf facts :rules) :key #'first))))))
            (let ((title (org-item-title item))
                  (kind (cond ((org-item-type-in item "deadline") "Deadline")
                              ((org-item-type-in item "scheduled" "past-scheduled") "Scheduled")
                              (t nil))))
              (flet ((add (which words)
                       (let ((key (list (agenda-entry-file entry) title day which (org-item-time item))))
                         (unless (gethash key **org-notify-sent**)
                           (push (list key title (format nil "~a~@[ · ~a~]~@[ · ~a~]" words kind
                                                         (agenda-entry-category entry)))
                                 due)))))
                (let ((time (or (org-item-time item)
                                ;; past due, the line has no time: its date's is the one
                                (and (org-item-type-in item "past-scheduled")
                                     (org-time-of-day (or (agenda-entry-scheduled entry) ""))))))
                  (if time
                      (multiple-value-bind (hour minute) (org-time-hour-minute time)
                        (let ((event (day-universal-time day hour minute))
                              (before (* 60 (org-notify-minutes-before entry)))
                              (clock (time-range-text hour minute)))
                          (cond ((and (plusp before) (<= (- event before) now) (< now event))
                                 (add :before (format nil "~a, in ~:[~d min~;~*~a~]" clock
                                                      (>= (- event now) 86400) (ceiling (- event now) 60)
                                                      (duration-words (- event now)))))
                                ((and (<= event now) (< now (+ event 300)))
                                 (add :at (format nil "~a, now" clock))))
                          (when (plusp before) (later (- event before)))
                          (later event)))
                      (multiple-value-bind (hour minute end-hour) (read-time-range (or *org-notify-day-time* ""))
                        (when (and hour (null end-hour) (= day today))
                          (let ((at (day-universal-time today hour minute)))
                            (if (<= at now) (add :day "Today") (later at)))))))))))))
    (values (nreverse due) next)))

(defun org-notify-work (snapshot now)
  "On a thread of its own: the agenda from SNAPSHOT (ORG-AGENDA-SNAPSHOT) at
the universal time NOW (ORG-NOTIFY-ITEMS), and each notification due
\(ORG-NOTIFY-DUE) told (NOTIFY) and kept as told. Returns when the next is due,
a universal time."
  (multiple-value-bind (due next)
      (let ((*org-agenda-snapshot* snapshot)
            (*org-now* now))
        (with-org-agenda-memos
          (org-notify-due (org-notify-items (mapcar #'first snapshot) now) now)))
    ;; those of days gone are no longer needed
    (let ((today (org-today now)))
      (maphash (lambda (key value)
                 (declare (ignore value))
                 (when (< (third key) today) (remhash key **org-notify-sent**)))
               **org-notify-sent**))
    (dolist (notification due)
      (destructuring-bind (key title words) notification
        (setf (gethash key **org-notify-sent**) now)
        (notify title words :source "Agenda")))
    (when (and due *org-notify-alarms*)
      (defer-action #'org-notify-alarm :without-screen t))
    next))

(defun org-notify-sound-program ()
  "The path of the first of *ORG-NOTIFY-SOUND-PLAYERS* on the PATH, or NIL."
  (some #'tuatara.io:find-program *org-notify-sound-players*))

(defun org-notify-sound-file ()
  "The sound file of *ORG-NOTIFY-ALARMS*, or NIL when it holds none."
  (find-if #'stringp *org-notify-alarms*))

(defun org-notify-play-sound (sound)
  "Play the sound file SOUND by the first player found, apart from the editor;
when no player or the file is missing, say so once in the session. In debug
mode the debug log says which player was started on which file, or why none
was, and the player's status when it ends with another than 0."
  (let ((program (org-notify-sound-program))
        (file (tuatara.io:native (tuatara.io:expand-path sound))))
    (cond ((and program (eq :regular (tuatara.io:path-kind file)))
           (ignoring-errors-reported ("playing ~a" file)
             (start-detached program (list file)
                             :label "agenda sound"
                             :on-exit (lambda (status)
                                        (unless (eql status 0)
                                          (tuatara.runtime:debug-report :alarm "the alarm's player ~a ended with ~
                                                                                status ~a playing ~a"
                                                                        program status file))))
             (tuatara.runtime:debug-report :alarm "the alarm's sound: ~a started on ~a" program file)))
          (t
           (tuatara.runtime:debug-report :alarm "the alarm's sound not played: ~:[no player~*~;~a is not there~]"
                                         program file)
           (unless (shiftf **org-notify-sound-said** t)
             (message "~:[None of ~{~a~^, ~} is installed~*~;~*The sound ~a is not there~]: ~
                      the agenda's alarms play no sound"
                      program *org-notify-sound-players* file))))))

(defun org-notify-sound-self-check-words ()
  "How the agenda's alarm sound is played here, as \\[self-check] says it; NIL
when none is asked for (*ORG-NOTIFY-ALARMS*)."
  (when (org-notify-sound-file)
    (program-self-check-words "the agenda's alarm sound" (org-notify-sound-program)
                              (format nil "install one of ~{~a~^, ~}" *org-notify-sound-players*)
                              :how "apart from the editor")))

(set-self-check-words :alarm 'org-notify-sound-self-check-words)

(defun org-notify-alarm ()
  "Set off the alarms an agenda entry told brings, as *ORG-NOTIFY-ALARMS* asks:
the mode lines alight, the bell of every screen, a sound. In debug mode the
debug log says which alarms went (ORG-NOTIFY-PLAY-SOUND tells of the sound)."
  (tuatara.runtime:debug-report :alarm "the agenda's alarms went: ~:[none~;~:*~{~a~^, ~}~]"
                                (loop for alarm in *org-notify-alarms*
                                      collect (if (stringp alarm) "sound" (string-downcase alarm))))
  (when (member :flash *org-notify-alarms*) (mode-line-alarm-start))
  (when (and (member :bell *org-notify-alarms*) *editor*) (ring-bell *editor*))
  (let ((sound (org-notify-sound-file)))
    (when sound (org-notify-play-sound sound))))

(defun org-notify-open-key ()
  "What tells whether the Org files open changed: each Org buffer's file and
version."
  (loop for buffer in tuatara.buffer:*buffers*
        for file = (tuatara.buffer:buffer-file buffer)
        when (and file (typep (buffer-major-mode buffer) 'org-mode))
          collect (cons file (tuatara.buffer:buffer-version buffer))))

(defun org-notify-tick (editor)
  "Tick function: about once a minute, while *ORG-NOTIFY-TAG* is set, work out
on a thread of its own which entries tagged with it are due to be told
\(ORG-NOTIFY-WORK), the agenda files open taken here and those on disk
looked at there, a file with text decrypted in its buffer as it is on disk;
only when an Org file open changed, a notification has come
due, or *ORG-NOTIFY-DISK-CHECK* seconds have gone by. The seconds until it
looks again; NIL with no tag set."
  (declare (ignore editor))
  (let ((now (get-universal-time)))
    (destructuring-bind (busy look &optional open-key (due 0) (last 0)) **org-notify-state**
      ;; a thread that ended however it ended, before its work began too, leaves the tick free
      (when (and *org-notify-tag* (not (and busy (sb-thread:thread-alive-p busy))) (>= now look))
        (let ((key (org-notify-open-key)))
          (if (or (not (equal key open-key)) (>= now due) (>= now (+ last *org-notify-disk-check*)))
              (progn
                (setf **org-notify-state** (list nil (+ now 60) key due now))
                (setf (first **org-notify-state**)
                      (org-agenda-in-background
                       "tuatara notifications"
                       (lambda (snapshot)
                         (let ((next nil))
                           (unwind-protect
                                (setf next (org-notify-work snapshot (or *org-now* (get-universal-time))))
                             ;; the next time set before the thread ends, when the tick may start again
                             (setf (fourth **org-notify-state**) (or next 0)))))
                       ;; what is told is seen by other programs, and kept by the desktop
                       :settings *org-notify-carried-settings* :decrypted nil)))
              (setf (second **org-notify-state**) (+ now 60))))))
    (and *org-notify-tag* (max 1 (- (second **org-notify-state**) now)))))

(define-command org-make-reminder (:cursors :once)
  "Make the heading point is under a reminder: it takes the tags
*ORG-REMINDER-TAG* and *ORG-NOTIFY-TAG*, so that the agenda lists it on its
day and it is told on the desktop when its time comes. A heading with no
date, in its text or as SCHEDULED:, is asked for one as \\[org-schedule]
asks it. The agenda shows a reminder with *ORG-AGENDA-REMINDER-KIND-TEXT*,
and faint from its time."
  (unless *org-reminder-tag*
    (return-from org-make-reminder (message "No reminder tag is set (*org-reminder-tag*)")))
  (with-org-structure (parse buffer tree text position)
    (let ((headline (org-current-headline tree position)))
      (if (null headline)
          (message "Not under a headline")
          (let ((tags (org-property headline :tags)))
            (dolist (tag (list *org-reminder-tag* *org-notify-tag*))
              (when (and tag (not (member tag tags :test #'string=)))
                (setf tags (append tags (list tag)))))
            (org-put-headline-tags parse headline position tags)))))
  (with-org-structure (parse buffer tree text position)
    (let ((headline (org-current-headline tree position)))
      (when headline
        (let ((entry (subseq text (org-node-begin headline) (org-entry-end headline text))))
          (unless (or (cl-ppcre:scan *org-agenda-stamp-scanner* entry) (search "SCHEDULED:" entry))
            (org-ask-date "Remind: " (lambda (ts) (if ts (org-plan "SCHEDULED" ts) (org-no-date))))))))))

(defun install-org-notify ()
  "Tell the agenda's entries with the tag *ORG-NOTIFY-TAG* names on the
desktop while Tuatara runs, with the alarms asked for."
  (pushnew 'org-notify-tick *tick-functions*))
