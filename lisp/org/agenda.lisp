;;;; lisp/org/agenda.lisp --- What Org's agenda lists: the entries of a day, the TODO list, a match.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The entries of the agenda files are read as Org's agenda reads them,
;;;; and listed as Org lists them: for a day, the deadlines (on their day, as
;;;; a warning before it, as overdue after it), the scheduled tasks (on their
;;;; day, carried to today until done, on the repeats to come), the
;;;; timestamps (on their day and their repeats), the ranges of days, and in
;;;; log mode what was closed and clocked; the tasks not done (the TODO list);
;;;; the entries a match of tags, properties and keywords selects. Each kind
;;;; is ordered as Org orders it. How they are shown is another matter.

(in-package #:tuatara.defaults)

(defparameter *org-done-note-scanner*
  (cl-ppcre:create-scanner (format nil "- State \"([^\"\\n]*)\"[^[\\n]*(\\[~a\\])" (org-timestamp-body)))
  "A note of an entry's state changed: the keyword it became and the time it was noted, each a group.")

(defparameter *org-agenda-stamp-scanner*
  (let ((stamp (org-timestamp-body)))
    (cl-ppcre:create-scanner (format nil "(<~a>--<~a>)|<~a>|<~a>" stamp stamp stamp (org-rule-timestamp-body))))
  "What the agenda takes from an entry's text, in one look: a range of two
active timestamps (a group), one active timestamp, or a timestamp by rule.")

(defparameter *org-closed-or-clock-scanner*
  (cl-ppcre:create-scanner (format nil "\\b(?:(CLOSED)|CLOCK): *(\\[~a\\])" (org-timestamp-body)))
  "A CLOSED: or CLOCK: and the inactive timestamp after it: CLOSED a group when
it is that, the timestamp the second.")

(define-setting *org-agenda-files* '("~/org/agenda.org")
  "The files the agenda reads.
Each is one of these:
- a file.
- a directory: every .org file in it, those whose names begin with a dot left
  out.
- a pattern of names in a directory, * for any characters and ? for one
  (\"~/notes/*.org\"); names beginning with a dot only for a pattern that
  does."
  :values (list-of file))

(defvar *org-agenda-file-functions* '()
  "Functions of no arguments, each giving a list of more files the agenda
reads, written as *ORG-AGENDA-FILES* writes them: a package's own files join
the agenda this way, the setting left as you wrote it. What they give is
kept *ORG-AGENDA-FILES-ADDED-SECONDS*, the agenda asking for its files as
often as it is drawn. They are called on the editor's thread alone: an agenda
worked out on another thread takes what they gave last. One that fails gives
none, and debug mode reports it.")

(defparameter *org-agenda-files-added-seconds* 2
  "How long the files *ORG-AGENDA-FILE-FUNCTIONS* gave are kept before they
are asked again.")

(defvar *org-agenda-files-added* nil
  "The files *ORG-AGENDA-FILE-FUNCTIONS* gave last: (FUNCTIONS TIME . FILES),
TIME in internal time units. Written on the editor's thread alone.")

(defun org-agenda-files-added ()
  "The files *ORG-AGENDA-FILE-FUNCTIONS* give, each function's in turn: those
given less than *ORG-AGENDA-FILES-ADDED-SECONDS* ago, by the same functions,
else asked again. Away from the editor's thread the functions are not called:
what they gave last, however old, else none."
  (let ((kept *org-agenda-files-added*)
        (now (get-internal-real-time)))
    (if (and kept (equal (first kept) *org-agenda-file-functions*)
             (or (away-from-editor-p)
                 (< (- now (second kept)) (* *org-agenda-files-added-seconds* internal-time-units-per-second))))
        (cddr kept)
        (let ((files (loop for function in (if (away-from-editor-p) '() *org-agenda-file-functions*)
                           append (copy-list (call-hook-function function)))))
          (unless (away-from-editor-p)
            (setf *org-agenda-files-added* (list* (copy-list *org-agenda-file-functions*) now files)))
          files))))

(defun org-agenda-files-in-force ()
  "The files the agenda reads, written as *ORG-AGENDA-FILES* writes them: the
setting's, then those *ORG-AGENDA-FILE-FUNCTIONS* give (ORG-AGENDA-FILES-ADDED),
each once."
  (if (null *org-agenda-file-functions*)
      *org-agenda-files*
      (remove-duplicates (append *org-agenda-files* (org-agenda-files-added)) :test #'equal :from-end t)))

(define-setting *org-agenda-date-in-title* nil
  "Whether the agenda's days show the dates written in a heading's title.
This holds for a heading or a checkbox's line; the TODO list and matches keep
them either way.
- t: the dates kept in the title.
- nil: the dates taken out there, the day and the time column saying them
  already."
  :values boolean)

(define-setting *org-deadline-warning-days* 14
  "How many days before its deadline a task is listed on today.
A deadline's own -3d says otherwise for it."
  :values (integer 0 *))

(define-setting *org-reminder-tag* "reminder"
  "The tag that makes a heading a reminder in the agenda.
A reminder has one time and no duration: a date in its text or SCHEDULED:.
It is listed on its day alone and not carried to later days, and it
turns faint at its time (*ORG-AGENDA-REMINDER-KIND-TEXT*).
The tag is a heading's own or one it takes from those above it.
- text: the tag.
- nil: no heading is a reminder."
  :values (or (member nil) string))

(define-setting *org-agenda-log-mode* nil
  "Whether the agenda lists what was closed and clocked on each day too.
- t: listed.
- nil: not listed."
  :values boolean)

;;; Days

(defvar *org-agenda-ts-memo* nil
  "While an agenda is made, a table of the timestamps read so far, by their
text, and of the days each rule opens on (ORG-AGENDA-RULE-OPEN), by the rule.")

(defun memo-values (table key function)
  "The values FUNCTION, of no arguments, gives: kept in TABLE, a hash table,
under KEY the first time and given from there after; worked out each time
when TABLE is NIL."
  (if table
      (multiple-value-bind (kept found) (gethash key table)
        (values-list (if found kept (setf (gethash key table) (multiple-value-list (funcall function))))))
      (funcall function)))

(defun org-agenda-ts (text)
  "TEXT read as ORG-READ-TS reads it, once while an agenda is made. The
timestamp is shared: it is not to be changed."
  (and (not (org-rule-text-p text))
       (memo-values *org-agenda-ts-memo* text (lambda () (org-read-ts text)))))

(defun org-agenda-rule (text)
  "TEXT read as ORG-READ-RULE reads it, once while an agenda is made."
  (and (org-rule-text-p text)
       (memo-values *org-agenda-ts-memo* text (lambda () (org-read-rule text)))))

(defun org-repeater-of (text)
  "The repeater the agenda finds in the timestamp TEXT, read once
\(ORG-TS-REPEATER); NIL when it has none."
  (let ((ts (org-agenda-ts text)))
    (and ts (org-ts-repeat-spec ts))))

(defun org-repeat-day (repeater current prefer)
  "The day of the timestamp whose REPEATER (as ORG-REPEATER-OF gives it) is
nearest the day CURRENT: the repeat at or before CURRENT (PREFER :past), at or
after it (:future), or the nearer."
  (destructuring-bind (ts value unit start) repeater
    (if (<= current start)
        start
        (multiple-value-bind (n1 n2)
            (ecase unit
              (#\h (let ((missing (mod (- (* 24 (- current start)) (or (org-ts-hour ts) 0)) value)))
                     ;; the repeat MISSING hours before the day's start is on the day CEILING of their days before
                     (values (- current (ceiling missing 24))
                             (+ current (floor (- value missing) 24)))))
              ((#\d #\w) (let* ((step (if (char= unit #\w) (* 7 value) value))
                                (n1 (+ start (* step (floor (- current start) step)))))
                           (values n1 (+ n1 step))))
              (#\m (multiple-value-bind (ty tm td) (day-date current)
                     (let* ((by (org-ts-year ts)) (bm (org-ts-month ts)) (bd (org-ts-day ts))
                            (months (* value (truncate (+ (* 12 (- ty by)) (- tm bm) (if (> td bd) 0 -1)) value))))
                       ;; a day the month lacks counts on into the next (31 February is 3 March): one
                       ;; that lands after CURRENT is the repeat after it
                       (when (and (plusp months) (> (day-number by (+ bm months) bd) current))
                         (decf months value))
                       (values (day-number by (+ bm months) bd) (day-number by (+ bm months value) bd)))))
              (#\y (multiple-value-bind (ty tm td) (day-date current)
                     (let* ((by (org-ts-year ts)) (bm (org-ts-month ts)) (bd (org-ts-day ts))
                            (years (* value
                                      (truncate (- ty by (if (or (> tm bm) (and (= tm bm) (> td bd))) 0 1)) value))))
                       (values (day-number (+ by years) bm bd) (day-number (+ by years value) bm bd))))))
          (case prefer
            (:past (if (= current n2) n2 n1))
            (:future (if (= current n1) n1 n2))
            (t (if (> (abs (- current n1)) (abs (- current n2))) n2 n1)))))))

(defun org-warning-days (ts)
  "The days of warning before the deadline TS (an ORG-TS) its -3d says, or
the days a scheduled TS waits; NIL when it says none."
  (and (org-ts-warning ts)
       (floor (* (org-ts-warning-value ts)
                 (ecase (org-ts-warning-unit ts) (#\d 1) (#\w 7) (#\m 152/5) (#\y 1461/4) (#\h 1/24))))))

;;; Entries of the files

(define-record (org-agenda-entry (:conc-name agenda-entry-))
  "A headline of an agenda file, as the agenda reads it. It holds its FILE
\(path) and TEXT, the character it begins at (POSITION) and where its own text
ends (END), its LEVEL, TODO keyword and TODO-TYPE (TODO, DONE or NIL), PRIORITY
\(Org's number is 2000 for [#A], 1000 for B and none, 0 for C), TITLE, TAGS
\(inherited first) and LOCAL-TAGS (its own, on its headline), CATEGORY. Then its
planning's SCHEDULED, DEADLINE and CLOSED timestamps (texts), HEADING, its line
after the stars, its PROPERTIES (an alist), its plain active STAMPS (texts).
Then its RANGES of days ((FROM TO) texts) and its LOGS \((:CLOSED TIMESTAMP NIL
NIL), \(:CLOCK FROM DURATION STOPPED OPEN), STOPPED the time of day a clock
stopped and OPEN true while it has no end, and \(:DONE-NOTE TIMESTAMP NIL NIL
TICKED KEYWORD), TICKED (DONE . TOTAL) of its checkboxes or NIL, KEYWORD the
done one noted). It holds also the
FACTS of its dates the agenda works with, read once (ORG-ENTRY-FACTS). Its KIND
is :HEADLINE, or :CHECKBOX for a list item with a checkbox kept as a task (an
open box TODO, a ticked one DONE); SKIP, the stretches of its text that are its
checkbox items' own, (START . END), read for them rather than for it."
  (file nil :documentation "The path of the file an agenda entry is in.")
  (text nil :documentation "The whole text of the file an agenda entry is in, as it was read.")
  (position nil :documentation "The character of its file's text an agenda entry's headline begins at.")
  (end nil
       :documentation "The character of its file's text an agenda entry's own
text ends at, its headlines below it left out.")
  (level nil :documentation "How many stars an agenda entry's headline has.")
  (todo nil :documentation "An agenda entry's TODO keyword, or NIL.")
  (todo-type nil :documentation "TODO or DONE for an agenda entry's keyword, NIL for none.")
  (priority nil
            :documentation "An agenda entry's priority as a number: 2000 for [#A], 1000 for [#B] and none, 0 for [#C].")
  (title nil :documentation "An agenda entry's title: its headline without its stars, keyword, priority and tags.")
  (tags nil :documentation "An agenda entry's tags, those it inherits first.")
  (local-tags nil :documentation "An agenda entry's own tags, on its headline.")
  (category nil :documentation "An agenda entry's category.")
  (scheduled nil :documentation "An agenda entry's SCHEDULED timestamp, its text, or NIL.")
  (deadline nil :documentation "An agenda entry's DEADLINE timestamp, its text, or NIL.")
  (closed nil :documentation "An agenda entry's CLOSED timestamp, its text, or NIL.")
  (heading nil :documentation "An agenda entry's headline after its stars, as written.")
  (properties nil :documentation "An agenda entry's properties, an alist of names and values.")
  (stamps nil :documentation "An agenda entry's active timestamps in its text, not its planning line's, as texts.")
  (ranges nil :documentation "An agenda entry's ranges of days in its text, each (FROM TO), the two timestamps' texts.")
  (logs nil
        :documentation "An agenda entry's log lines, each (:CLOSED TIMESTAMP NIL NIL), (:CLOCK FROM DURATION STOPPED
OPEN) or (:DONE-NOTE TIMESTAMP NIL NIL TICKED).")
  (facts nil :documentation "The facts of an agenda entry's dates the agenda works with, read once.")
  (kind :headline
        :documentation "The kind of an agenda entry: :HEADLINE, or :CHECKBOX for a list item with a checkbox kept as a
task.")
  (skip nil
        :documentation "The stretches of an agenda entry's text that belong to its checkbox items, each (START . END),
in the order of the text, read for them rather than for it."))

(defun org-known-tags (&rest buffers)
  "The tags used in BUFFERS and in the agenda files: the headings' and the
#+FILETAGS:, each once, in the order first met; the agenda files' as the
agenda keeps them (ORG-AGENDA-FILES-KEPT), never opened for it."
  (let ((tags '()))
    (dolist (buffer buffers)
      (when buffer
        (let ((parse (org-parse-now buffer)))
          (dolist (tag (org-file-tags (org-parse-text parse))) (pushnew tag tags :test #'string=))
          (dolist (headline (org-headlines (org-parse-tree parse)))
            (dolist (tag (org-property headline :tags)) (pushnew tag tags :test #'string=))))))
    (dolist (kept (org-agenda-files-kept (ignoring-errors-reported ("listing the agenda files")
                                            (org-agenda-file-paths))))
      (dolist (entry (second kept))
        (dolist (tag (agenda-entry-tags entry)) (pushnew tag tags :test #'string=))))
    (nreverse tags)))

(defparameter *org-priority-cookie-scanner* (cl-ppcre:create-scanner "^[ \\t]*(\\[#([A-Z])\\])")
  "A priority cookie, [#A], where a heading's stands: at the start of its text,
its keyword off; the cookie a group and its letter another. One further on is
words of the title.")

(defun org-priority-value (code)
  "The priority Org gives a headline whose cookie holds the character of CODE,
as ORG-PROPERTY's :PRIORITY has it: 1000 for each step above C. B for NIL, no
cookie, and for one that holds no letter from A to Z."
  (* 1000 (- (char-code #\C) (if (and code (char<= #\A (code-char code) #\Z)) code (char-code #\B)))))

(defun org-checkbox-priority (title)
  "The priority of the checkbox item whose TITLE may begin with a cookie ([#A]), as ORG-PRIORITY-VALUE gives it."
  (let ((starts (nth-value 2 (cl-ppcre:scan *org-priority-cookie-scanner* title))))
    (org-priority-value (and starts (char-code (char title (aref starts 1)))))))

(defun agenda-entry-priority-letter (entry)
  "The letter of the priority of ENTRY, an agenda entry, as a string: B for one with no cookie."
  (string (code-char (- (char-code #\C) (/ (agenda-entry-priority entry) 1000)))))

(defun org-file-keyword (text name)
  "The value of TEXT's first #+NAME: line, NAME in any case, blanks about it
left out, the lines of its blocks (#+begin_ to #+end_) passed over; NIL when
it has none or that line's is empty (MAP-ORG-KEYWORD-LINES)."
  (map-org-keyword-lines (lambda (value) (return-from org-file-keyword (and (plusp (length value)) value)))
                         text (list name))
  nil)

(defun org-file-tags (text)
  "The tags TEXT's #+FILETAGS: line gives every headline of it, in order."
  (let ((tags (org-file-keyword text "FILETAGS")))
    (and tags (tuatara.text:split-words tags ": "))))

(defun org-file-category (path text)
  "The category of the Org file at PATH, its TEXT: its #+CATEGORY:, else its
name without its last extension; NIL for no file and no #+CATEGORY:."
  (or (org-file-keyword text "CATEGORY")
      (and path (tuatara.io:native-file-stem path))))

(defun org-merge-tags (inherited own)
  "The tags of a headline whose own are OWN, under headlines and a file whose
tags are INHERITED: each once, where it comes last, so that its own stand at
the end."
  (remove-duplicates (append inherited own) :test #'string=))

(defun org-walk-entries (function path text tree &key agenda root)
  "Call FUNCTION on each headline of the Org file at PATH (TEXT its text, TREE
its parse), in order, with its ORG-AGENDA-ENTRY (its tags with those it
inherits, its category, planning and properties) and its node. With AGENDA,
the headlines the agenda leaves out are left out: those under a COMMENT
headline or a headline tagged ARCHIVE, the headline too, and all of a file
whose #+FILETAGS: has ARCHIVE. With ROOT, that headline and those under it.
True when the file was walked, NIL for one left out, and the file's tags and
category as two more values."
  (let ((*org-text* text)
        (file-tags (org-file-tags text))
        (file-category (org-file-category path text)))
    (labels ((walk (headline inherited category)
               (unless (and agenda (or (org-property headline :commentedp) (org-property headline :archivedp)))
                 (let* ((own (org-property headline :tags))
                        (tags (org-merge-tags inherited own))
                        (properties (org-headline-properties headline))
                        (category (or (cdr (assoc "CATEGORY" properties :test #'string-equal)) category))
                        (begin (org-node-begin headline))
                        (line-end (string-line-end text begin))
                        ;; its stars and the blanks after them off, a bold title's own star kept
                        (heading (string-left-trim *org-blanks*
                                                   (subseq text (min line-end (+ begin (org-property headline :level)))
                                                           line-end)))
                        (end (org-entry-end headline text))
                        (planning (let ((line (and (< line-end end) (org-line-at text (1+ line-end)))))
                                    (and line (org-planning-line-p line)
                                         (org-planning-tokens line)))))
                   (funcall function
                            (make-org-agenda-entry
                             :file path :text text :position begin :end end :level (org-property headline :level)
                             :todo (org-property headline :todo-keyword) :todo-type (org-property headline :todo-type)
                             :priority (org-priority-value (org-property headline :priority))
                             :title (or (org-property headline :raw-value) "")
                             :tags tags :local-tags own :category category :heading heading
                             :scheduled (cdr (assoc "SCHEDULED" planning :test #'string=))
                             :deadline (cdr (assoc "DEADLINE" planning :test #'string=))
                             :closed (cdr (assoc "CLOSED" planning :test #'string=))
                             :properties properties)
                            headline)
                   (dolist (child (org-node-children headline))
                     (when (eq (org-node-type child) 'headline) (walk child tags category)))))))
      (cond ((and agenda (member "ARCHIVE" file-tags :test #'string=))
             (return-from org-walk-entries nil))
            (root
             ;; the subtree's tags and category as the headlines above it give them
             (let ((above (loop for h = (org-node-parent root) then (org-node-parent h)
                                while (and h (eq (org-node-type h) 'headline)) collect h)))
               (walk root
                     (if above (org-headline-tags-in-force (first above) text file-tags) file-tags)
                     (or (loop for h in above
                               for own = (org-headline-property h "CATEGORY")
                               when own return own)
                         file-category))))
            (t (dolist (child (org-node-children tree))
                 (when (eq (org-node-type child) 'headline) (walk child file-tags file-category))))))
    (values t file-tags file-category)))

(defun org-agenda-file-entries (path text)
  "The headlines of the agenda file at PATH, its TEXT, as ORG-AGENDA-ENTRY
objects in order, with the list items with a checkbox kept as tasks, those
the agenda leaves out left out (ORG-WALK-ENTRIES); the parse of TEXT as a
second value, and its TODO keywords (ORG-TODO-KEYWORDS-OF) as a third."
  (let* ((tree (org-parse text))
         (keywords (org-todo-keywords-of text))
         ;; a time cancelled is none done
         (done (set-difference (cdr keywords) *org-cancel-keywords* :test #'string=))
         (*org-text* text)
         (entries '()))
    (multiple-value-bind (walked file-tags file-category)
        (org-walk-entries (lambda (entry headline)
                            (let ((items (org-agenda-checkbox-items headline)))
                              (setf (agenda-entry-skip entry) (mapcar #'cdr items))
                              (push (agenda-entry-read-text entry headline done) entries)
                              (dolist (item items)
                                (push (org-agenda-checkbox-entry path text (car item) (cdr item)
                                                                 (1+ (agenda-entry-level entry))
                                                                 (agenda-entry-tags entry)
                                                                 (agenda-entry-category entry))
                                      entries))))
                          path text tree :agenda t)
      (setf entries (nreverse entries))
      ;; the items with checkboxes above the first headline, before them
      (when walked
        (setf entries (append (loop for item in (org-agenda-checkbox-items tree)
                                    collect (org-agenda-checkbox-entry path text (car item) (cdr item) 1
                                                                       file-tags file-category))
                              entries)))
      (values entries tree keywords))))

(defun org-agenda-checkbox-items (node)
  "The list items with a checkbox in NODE's own text (a headline's section, or
the text above the first headline), at any depth of their lists, each (ITEM
. (START . END)), START and END the stretch of the text that is the item's own
\(before its sub-items)."
  (let ((found '()))
    (labels ((walk (n)
               (dolist (child (org-node-children n))
                 (case (org-node-type child)
                   (headline nil)
                   (item (when (org-property child :checkbox)
                           (push (cons child (cons (org-node-begin child) (org-item-own-end child))) found))
                         (walk child))
                   (t (walk child))))))
      (let ((section (find 'section (org-node-children node) :key #'org-node-type)))
        (when section (walk section))))
    (nreverse found)))

(defun org-agenda-checkbox-entry (path text item own level tags category)
  "The agenda entry of the checkbox ITEM of the file at PATH (TEXT), its own
text OWN, (START . END), at LEVEL under the headline whose TAGS and CATEGORY
it takes: TODO while its box is open or half ticked, DONE once ticked, done
when its last note of a state says DONE."
  (let* ((title (org-checkbox-title item text))
         (done (eq (org-property item :checkbox) 'on))
         (keyword (if done "DONE" "TODO"))
         (entry (agenda-entry-read-text
                 (make-org-agenda-entry :file path :text text :position (car own) :end (cdr own) :level level
                                        :todo keyword :todo-type (if done 'done 'todo)
                                        :priority (org-checkbox-priority title) :title title
                                        :tags tags :local-tags '() :category category
                                        :heading (format nil "~a ~a" keyword title)
                                        :properties '() :kind :checkbox)
                 item)))
    ;; when it was ticked: its latest note of DONE
    (when done
      (let ((groups (nth-value 1 (cl-ppcre:scan-to-strings *org-done-note-scanner*
                                                            text :start (car own) :end (cdr own)))))
        (when (and groups (string= (aref groups 0) "DONE"))
          (push (list :closed (aref groups 1) nil nil) (agenda-entry-logs entry)))))
    entry))

(defvar *org-agenda-file-cache* (make-hash-table :test 'equal :synchronized t)
  "What was read of each agenda file, by its path: (STAMP-OR-VERSION ENTRIES
KEYWORDS HEADINGS), as ORG-AGENDA-FILE-READ gives it.")

(defvar *org-agenda-snapshot* nil
  "While an agenda is worked out away from the editor's thread, where each
agenda file is read from, as ORG-AGENDA-SNAPSHOT took it: a list of (PATH
SOURCE KEY).")

(defun org-agenda-snapshot (&optional (paths (org-agenda-file-paths)))
  "Where each of the agenda files PATHS is read from now, for working the agenda
out on another thread: a list of (PATH SOURCE KEY). SOURCE is :DISK, the text of
a buffer as it is now (ORG-OPEN-TEXT) or NIL. KEY is what tells whether it
changed."
  (loop for path in paths
        collect (multiple-value-bind (source key) (org-agenda-file-source path)
                  (list path (if (or (null source) (eq source :disk)) source (org-open-text source)) key))))

(defun org-agenda-open-snapshot (&key (decrypted t))
  "On the editor's thread: the agenda files open now, as their buffers have
them (ORG-AGENDA-SNAPSHOT), for ORG-AGENDA-SNAPSHOT-WITH to finish on another
thread. They are the buffers visiting an Org file, or a file the agenda reads
\(ORG-AGENDA-FILES-IN-FORCE). With DECRYPTED NIL, those holding text
decrypted in them (TUATARA.IO:BUFFER-PLAINTEXT-P) are left out, their files
then read as they are on disk. Nothing on disk is looked at."
  (let ((named (loop for file in (org-agenda-files-in-force)
                     for path = (agenda-file-native file)
                     when path collect path)))
    (org-agenda-snapshot
     (loop for buffer in tuatara.buffer:*buffers*
           for file = (tuatara.buffer:buffer-file buffer)
           for path = (and file (tuatara.io:native file))
           when (and path (or (uiop:string-suffix-p path ".org") (member path named :test #'equal))
                     (or decrypted (not (tuatara.io:buffer-plaintext-p buffer))))
             collect path))))

(defparameter *org-agenda-carried-settings*
  '(*org-now*
    *org-agenda-files*
    *org-agenda-file-functions*
    *org-agenda-time-grid*
    *org-agenda-category-width*
    *org-agenda-untimed-text*
    *org-agenda-event-kind-text*
    *org-agenda-task-kind-text*
    *org-agenda-reminder-kind-text*
    *org-reminder-tag*
    *org-agenda-date-in-title*
    *org-agenda-current-time-string*
    *org-deadline-warning-days* *org-agenda-start-on-weekday*)
  "The settings the agenda is worked out with, carried to the thread that works
it out in the background, and to the one marking its days in the calendar, as
they are on the editor's (TUATARA.RUNTIME:CARRY-SETTINGS).")

(defvar *org-agenda-snapshot-of-others* nil
  "True while *ORG-AGENDA-SNAPSHOT* is of files other than the agenda's (the
targets of a refile read in the background): the agenda files in force are
then not the snapshot's (ORG-AGENDA-FILE-PATHS).")

(defun org-agenda-work (function &key (settings *org-agenda-carried-settings*) paths (decrypted t))
  "On the editor's thread: FUNCTION made ready to run on another thread. The
function returned calls it with the same arguments, there with a snapshot of
the agenda files (*ORG-AGENDA-SNAPSHOT*): those open taken here
\(ORG-AGENDA-OPEN-SNAPSHOT), with the files the packages add, and the others
read there (ORG-AGENDA-SNAPSHOT-WITH); and with the settings named by
SETTINGS, a list, as they are here (TUATARA.RUNTIME:CARRY-SETTINGS). With
PATHS, a list of native paths, the snapshot is of those files rather than the
agenda's. With DECRYPTED NIL, no text decrypted in a buffer is in it."
  (let ((open (org-agenda-open-snapshot :decrypted decrypted)))
    (tuatara.runtime:carry-settings
     settings
     (lambda (&rest arguments)
       (let ((*org-agenda-snapshot* (if paths (org-agenda-snapshot-with open paths) (org-agenda-snapshot-with open)))
             (*org-agenda-snapshot-of-others* (and paths t)))
         (apply function arguments))))))

(defun org-agenda-in-background (name work &key (settings *org-agenda-carried-settings*) paths (decrypted t))
  "Call WORK, a function, on a thread of its own named NAME with a snapshot of
the agenda files, or of PATHS, and SETTINGS and DECRYPTED, as ORG-AGENDA-WORK
gives them. The thread is returned."
  (tuatara.runtime:make-guarded-thread
   (org-agenda-work (lambda () (funcall work *org-agenda-snapshot*)) :settings settings :paths paths
                    :decrypted decrypted)
   :name name))

(defun org-agenda-snapshot-with (open &optional (paths (org-agenda-file-paths)))
  "Away from the editor's thread: a snapshot of the agenda files PATHS as
ORG-AGENDA-SNAPSHOT takes one, those OPEN has (ORG-AGENDA-OPEN-SNAPSHOT) as
it has them, the others as they are on disk now. The directories of the agenda
files are listed, and the files looked at, here."
  (loop for path in paths
        collect (or (assoc path open :test #'equal)
                    (multiple-value-bind (source key) (org-agenda-disk-source path)
                      (list path source key)))))

(defparameter *org-file-read-limit* (* 64 1024 1024)
  "The most octets of a file read from disk for the agenda or a clock table:
a larger one is left out, and said to be.")

(defun org-open-text (buffer)
  "BUFFER's text for a thread of its own to read while BUFFER goes on being
edited: its rope, which never changes; for a file mapped from disk, whose
mapping may go with its buffer (one larger than *MEMORY-READ-LIMIT*), a copy
when BUFFER has changes not saved, made once while its text stays the same and
something uses it. NIL when its file is
to be read from disk instead: a file mapped from disk with no changes, or
BUFFER holding more than *ORG-FILE-READ-LIMIT* octets (refused as too large
there)."
  (cond ((org-read-from-disk-p buffer) nil)
        ((tuatara.buffer:buffer-mapping buffer)
         ;; held weakly: what the agenda keeps of the file holds the copy, so it lives as long as that does
         (let ((kept (tuatara.buffer:buffer-local buffer 'org-mapped-text))
               (version (tuatara.text:version-number (tuatara.buffer:buffer-version buffer))))
           (or (and kept (eql (car kept) version) (sb-ext:weak-pointer-value (cdr kept)))
               (let ((text (tuatara.buffer:buffer-string buffer)))
                 (setf (tuatara.buffer:buffer-local buffer 'org-mapped-text)
                       (cons version (sb-ext:make-weak-pointer text)))
                 text))))
        (t (tuatara.buffer:buffer-text buffer))))

(defun org-read-from-disk-p (buffer)
  "True when a thread of its own reads the file of BUFFER from disk rather than
take BUFFER's text (ORG-OPEN-TEXT): a file mapped from disk with no changes, or
BUFFER holding more than *ORG-FILE-READ-LIMIT* octets."
  (or (> (tuatara.buffer:buffer-size buffer) *org-file-read-limit*)
      (and (tuatara.buffer:buffer-mapping buffer) (not (tuatara.buffer:buffer-modified-p buffer)))))

(defun org-read-file-text (path)
  "The text of the file at PATH read from disk as the agenda reads it: through
a descriptor that waits on no pipe or device, a regular file of at most
*ORG-FILE-READ-LIMIT* octets, an octet that is not UTF-8 read as a
replacement character; NIL when it cannot be read so."
  (ignoring-errors-reported ("reading ~a for the agenda" path)
    (tuatara.io:file-text path :limit *org-file-read-limit* :replacement (code-char #xFFFD)
                               :too-large (constantly nil))))

(defun org-agenda-source-text (path source)
  "The text of the agenda file at PATH read from SOURCE (ORG-AGENDA-FILE-SOURCE
or a snapshot's), its lines ending in a newline alone; an octet that is not
UTF-8 read as a replacement character; NIL when it cannot be read."
  (let ((text (cond ((null source) nil)
                    ((eq source :disk) (org-read-file-text path))
                    ((stringp source) source)
                    ((typep source 'tuatara.buffer:buffer) (tuatara.buffer:buffer-string source))
                    (t (ignoring-errors-reported ("reading ~a for the agenda" path)
                         (tuatara.text:rope-string source))))))
    (and text (lf-newlines text))))

(defun org-agenda-file-source (path)
  "Where the agenda file at PATH is read from, as two values: a buffer visiting
it or :DISK, and what tells whether it changed (the buffer's version, the
file's time and size); NIL when it is neither open nor on disk. A buffer whose
file is read from disk instead (ORG-READ-FROM-DISK-P) gives :DISK. While the
agenda is worked out elsewhere, as *ORG-AGENDA-SNAPSHOT* has it."
  (let ((taken (and *org-agenda-snapshot* (assoc path *org-agenda-snapshot* :test #'equal))))
    (when taken
      (return-from org-agenda-file-source (values (second taken) (third taken)))))
  (let ((buffer (buffer-visiting path)))
    ;; a buffer whose file is read from disk is known by the file's own key
    (if (and buffer (not (org-read-from-disk-p buffer)))
        (values buffer (list :buffer buffer (tuatara.buffer:buffer-version buffer)))
        (org-agenda-disk-source path))))

(defun org-agenda-disk-source (path)
  "Where the agenda file at PATH is read from on disk, as two values: :DISK
and what tells whether it changed (the file's time and size); NIL when it is
no regular file there (a pipe or a device is never waited on)."
  (let ((stamp (tuatara.io:path-stamp path :failure nil)))
    (and stamp (eq (tuatara.io:stamp-kind stamp) :regular) (values :disk (org-agenda-stamp-key stamp)))))

(defun org-agenda-stamp-key (stamp)
  "What tells whether an agenda file read from disk changed, by its STAMP: its time and size."
  (list :file (tuatara.io:stamp-mtime stamp) (tuatara.io:stamp-size stamp)))

(defun org-agenda-file-read (path)
  "What the agenda keeps of the agenda file at PATH (native), read again only
when it changed: (KEY ENTRIES KEYWORDS HEADINGS WHY), KEY what tells whether it
changed, ENTRIES as ORG-AGENDA-FILE-ENTRIES gives them, KEYWORDS its TODO
keywords as ORG-TODO-KEYWORDS-OF gives them, HEADINGS all its headings, those
the agenda leaves out too, each (LEVEL TITLES POSITION), TITLES from the top
heading down; NIL when it cannot be opened. A file too large to read
\(*ORG-FILE-READ-LIMIT*) or whose text cannot be read is kept as one with no
entries and WHY in words, its name first, which is said once; it is not tried
again until it changes, and the other files are shown. In a job in the
background asked to stop, it ends the job instead
\(TUATARA.RUNTIME:JOB-CHECK-STOP)."
  (tuatara.runtime:job-check-stop)
  (multiple-value-bind (source key) (org-agenda-file-source path)
    (when source
      (let ((kept (gethash path *org-agenda-file-cache*)))
        (if (and kept (equal (first kept) key))
            kept
            (let ((text (org-agenda-source-text path source)))
              (flet ((left-out (control &rest arguments)
                       (let ((why (format nil "~a ~?" (file-namestring path) control arguments)))
                         (message "~a; it is left out of the agenda" why)
                         (list key '() *org-standard-todo-keywords* '() why))))
                (cond (text
                       (setf (gethash path *org-agenda-file-cache*)
                             (handler-case
                                 (multiple-value-bind (entries tree keywords) (org-agenda-file-entries path text)
                                   (list key entries keywords
                                         (loop for headline in (org-headlines tree)
                                               collect (list (org-property headline :level) (org-headline-path headline)
                                                             (org-node-begin headline)))))
                               ;; a stack or a heap used up is no error to Lisp, but it is this file's all the same
                               ((or error storage-condition) (condition)
                                 (left-out "could not be read: ~a" (tuatara.runtime:failure-words condition))))))
                      ((and (eq source :disk) (> (org-agenda-source-size key) *org-file-read-limit*))
                       (setf (gethash path *org-agenda-file-cache*)
                             (left-out "is not read: larger than ~a" (octets-words *org-file-read-limit*))))))))))))

(defun org-agenda-files-left-out (&optional (paths (org-agenda-file-paths)))
  "Why each of the agenda files PATHS that could not be read is left out of
the agenda, in words that begin with its name."
  (loop for path in paths
        for why = (fifth (org-agenda-file-read path))
        when why collect why))

(defun org-agenda-entries (path)
  "The entries of the agenda file at PATH (native), as ORG-AGENDA-FILE-READ
keeps them; NIL when it cannot be read."
  (second (org-agenda-file-read path)))

(defun org-agenda-forget-files (paths)
  "Let go of what the agenda keeps of files that are not among PATHS, the
agenda files now."
  (loop for (path) in (locked-table-entries *org-agenda-file-cache*)
        unless (member path paths :test #'string=)
          do (remhash path *org-agenda-file-cache*)))

(defparameter *org-agenda-at-once* (* 256 1024)
  "The most octets the agenda files may hold together for a week's agenda, or
a list of tasks, to be drawn again at once after a change made from it; a
longer span may hold as much less as it has more weeks. Past that it is
worked out in the background, the change shown once that is done. Also the
most octets of agenda files not read yet that a question offering their tags
or headings, or a clock command, reads before it goes on.")

(defun org-agenda-source-size (key)
  "The octets of an agenda file whose KEY (ORG-AGENDA-FILE-SOURCE's second value)
is as given: its buffer's size, or the file's; 0 for one neither open nor on disk."
  (case (first key)
    (:buffer (tuatara.buffer:buffer-size (second key)))
    (:file (or (third key) 0))
    (t 0)))

(defun org-agenda-files-read-soon-p (paths)
  "True when the agenda files PATHS that are not kept as they are now
\(*ORG-AGENDA-FILE-CACHE*) hold at most *ORG-AGENDA-AT-ONCE* octets together,
so that reading them here keeps nobody waiting."
  (<= (loop for path in paths
            sum (multiple-value-bind (source key) (org-agenda-file-source path)
                  (let ((kept (and source (gethash path *org-agenda-file-cache*))))
                    (if (and kept (equal (first kept) key)) 0 (org-agenda-source-size key)))))
      *org-agenda-at-once*))

(defvar *org-agenda-reading* nil
  "The thread reading the agenda files for ORG-AGENDA-FILES-KEPT, while it runs.")

(defun org-agenda-files-kept (paths)
  "What the agenda keeps of each of the Org files PATHS (ORG-AGENDA-FILE-READ),
agenda files or others, a list in their order. When the files that changed
are small together (ORG-AGENDA-FILES-READ-SOON-P) they are read now. Else each
file that has not changed gives what is kept, each other one NIL, and those
are read in the background for the next time, which is said. On the editor's
thread."
  (if (org-agenda-files-read-soon-p paths)
      (mapcar (lambda (path) (ignoring-errors-reported ("reading ~a for the agenda" path)
                               (org-agenda-file-read path)))
              paths)
      (progn
        (unless (and *org-agenda-reading* (sb-thread:thread-alive-p *org-agenda-reading*))
          (message "Reading the agenda files in the background: what they hold is offered once read")
          (setf *org-agenda-reading*
                (org-agenda-in-background "tuatara agenda files read"
                                          (lambda (snapshot)
                                            (dolist (taken snapshot)
                                              (ignoring-errors-reported ("reading ~a for the agenda" (first taken))
                                                (org-agenda-file-read (first taken)))))
                                          :paths paths)))
        (mapcar (lambda (path)
                  (let ((kept (gethash path *org-agenda-file-cache*)))
                    (and kept (equal (first kept) (nth-value 1 (org-agenda-file-source path))) kept)))
                paths))))

(defun org-clocks-left-open (&optional (now (org-now)))
  "The clocks left running in the agenda files, their CLOCK: lines open, as
the agenda reads them, as ORG-CLOCKs not yet held to their buffers
\(ORG-CLOCK-LIVE-BUFFER does), the one started last first; each one's task
the headline or checkbox item it is under. A line started after NOW, the
universal time, is passed over."
  (let ((found '()))
    (dolist (path (org-agenda-file-paths))
      (dolist (entry (org-agenda-entries path))
        (loop for (kind from nil nil open) in (agenda-entry-logs entry)
              for started = (and (eq kind :clock) open (org-ts-universal-time from))
              when (and started (<= started now))
                do (push (make-org-clock :path path :started started :task (agenda-entry-title entry)) found))))
    (stable-sort found #'> :key #'org-clock-started)))

(defun agenda-file-native (file)
  "FILE, one of the agenda files as a setting names it, as a native path; NIL,
said in the debug log, when it names none."
  (ignoring-errors-reported ("naming the agenda file ~a" file)
    (tuatara.io:native (tuatara.io:expand-path file))))

(defun agenda-file-kind (file path)
  "What FILE, one of the agenda files as a setting names it, PATH its native
path (AGENDA-FILE-NATIVE), stands for, as two values: :PATTERN, the files
its last part (holding * or ?) matches, and the directory they are in;
:DIRECTORY, the .org files in it, a name ending in / or a directory there,
and that directory; else :FILE, and NIL."
  (multiple-value-bind (parent name) (tuatara.io:path-directory-and-name path)
    (cond ((glob-pattern-p name) (values :pattern parent))
          ((or (uiop:string-suffix-p file "/") (string= name "") (eq :directory (tuatara.io:path-kind path)))
           (values :directory path))
          (t (values :file nil)))))

(defun agenda-file-directory (file)
  "The directories FILE, one of the agenda files as a setting names it, is
found by, native names ending in /, as two values: the directory it lists files
of (a directory, or the directory of a pattern), NIL for a plain file; and the
directory to watch for its files made, changed or taken away (that one, or a
plain file's own). Both NIL when FILE names no path."
  (let ((path (agenda-file-native file)))
    (when path
      (multiple-value-bind (kind directory) (agenda-file-kind file path)
        (declare (ignore kind))
        (if directory
            (let ((name (directory-name directory))) (values name name))
            (values nil (tuatara.io:path-directory-and-name path)))))))

(defvar *org-agenda-paths-kept* nil
  "The agenda files last worked out (ORG-AGENDA-FILE-PATHS): (FILES STAMPS
PATHS), FILES the setting they came from and STAMPS the times of the directories
listed for it, so that a directory is listed again only when it changed.
Written on the editor's thread alone.")

(defun org-agenda-file-paths (&optional (files nil files-given))
  "FILES, the agenda files in force when not given, as native paths, the home
directory written ~ taken as it is: a directory as the .org files in it, a
pattern (* ?) as the files it matches, each in order of name, every file once;
one that names no path passed over. The directories of the files in force are
listed again only when one of them changed (*ORG-AGENDA-PATHS-KEPT*), and what
the agenda keeps of files no longer among them is then let go of
\(ORG-AGENDA-FORGET-FILES); away from the editor's thread neither is done.
While an agenda is worked out from a snapshot of them (*ORG-AGENDA-SNAPSHOT*),
the files in force are the snapshot's, looked at once when it was taken."
  (if (and (not files-given) *org-agenda-snapshot* (not *org-agenda-snapshot-of-others*))
      (mapcar #'first *org-agenda-snapshot*)
      (let* ((files (if files-given files (org-agenda-files-in-force)))
             (stamps (loop for file in files
                           for directory = (agenda-file-directory file)
                           collect (and directory (let ((stamp (tuatara.io:path-stamp directory :failure nil)))
                                                    (and stamp (tuatara.io:stamp-mtime stamp))))))
             (kept *org-agenda-paths-kept*))
        (if (and kept (equal (first kept) files) (equal (second kept) stamps))
            (third kept)
            (let ((paths (org-agenda-file-paths-listed files)))
              ;; only the agenda files in force are kept: another list, asked for in passing, leaves them be
              (when (and (not (away-from-editor-p)) (equal files (org-agenda-files-in-force)))
                (setf *org-agenda-paths-kept* (list (copy-list files) stamps paths))
                (org-agenda-forget-files paths))
              paths)))))

(defun org-agenda-file-paths-listed (files)
  "FILES as ORG-AGENDA-FILE-PATHS gives them, the directories listed now."
  (let ((paths '()) (seen (make-hash-table :test 'equal)))
    (labels ((add (path)
               (unless (gethash path seen)
                 (setf (gethash path seen) t)
                 (push path paths)))
             (add-in (directory test)
               (when (eq :directory (tuatara.io:path-kind directory))
                 (loop for (entry kind) in (tuatara.io:directory-entries directory)
                       when (and (eq kind :regular) (funcall test entry))
                         do (add (tuatara.io:path-join directory entry))))))
      (dolist (file files)
        (let ((path (agenda-file-native file)))
          (when path
            (multiple-value-bind (kind directory) (agenda-file-kind file path)
              (case kind
                (:pattern
                 ;; as the shell has it: a name beginning with a dot only for a pattern that does
                 (let ((name (nth-value 1 (tuatara.io:path-directory-and-name path))))
                   (add-in directory (lambda (entry)
                                       (and (or (char= (char name 0) #\.)
                                                (zerop (length entry)) (char/= (char entry 0) #\.))
                                            (glob-match name entry))))))
                (:directory
                 (add-in directory (lambda (entry)
                                     (and (plusp (length entry)) (char/= (char entry 0) #\.)
                                          (uiop:string-suffix-p entry ".org")))))
                (t (add path))))))))
    (nreverse paths)))

;;; Items

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *org-agenda-item-types*
    '("scheduled" "past-scheduled" "deadline" "upcoming-deadline" "timestamp" "block"
      "closed" "clock" "repeat-done" "cancelled" "moved" "check" "todo" "tagsmatch" "grid" "now")
    "The kinds of line the agenda lists: a task scheduled for its day, one
scheduled before and not done, a deadline on its day or past, one to come, a
timestamp, a day of a range of days. Also what was closed and clocked (in log
mode), a repeating task done that day, a time of one cancelled or moved, an
entry whose dates look wrong, a task of the TODO list, an entry a match selects,
and the time grid's lines and the line of now."))

(defmacro org-item-type-in (item &rest types)
  "True when the agenda line ITEM is of one of TYPES, each one of
*ORG-AGENDA-ITEM-TYPES*; a type not among them is refused as this is
compiled."
  (dolist (type types)
    (unless (member type *org-agenda-item-types* :test #'equal)
      (refuse "~s is no kind of agenda line: ~{~a~^, ~}" type *org-agenda-item-types*)))
  `(member (org-item-type ,item) ',types :test #'string=))

(define-record (org-agenda-item (:conc-name org-item-))
  "A line of the agenda: the DAY it is listed on (a day number, NIL in a list
of tasks), its TYPE (one of *ORG-AGENDA-ITEM-TYPES*), its EXTRA (Scheduled:,
Sched. 2x:, In   3 d.:, (1/3):), its TIME of day (930 for 09:30, or NIL) and
the END of its time range (1500 for 14:00-15:00, or NIL), its ENTRY and TITLE,
its URGENCY, by which it is ordered (ORG-AGENDA-SORT), and of a deadline's line
the DEADLINE-DAYS from its day to the deadline it stands for."
  (day nil :documentation "The day an agenda item is listed on, a day number, or NIL in a list of tasks.")
  (type nil :documentation "The type of an agenda item, one of *ORG-AGENDA-ITEM-TYPES*.")
  (extra nil :documentation "The extra text of an agenda item, such as Scheduled: or (1/3).")
  (time nil :documentation "The time of day of an agenda item, 930 for 09:30, or NIL.")
  (end nil :documentation "The end of the time range of an agenda item, 1500 for 14:00-15:00, or NIL.")
  (entry nil :documentation "The agenda entry of an agenda item.")
  (title nil :documentation "The title of an agenda item.")
  (urgency nil :documentation "The urgency of an agenda item, by which the agenda orders it.")
  (deadline-days nil :documentation "Of the line of a deadline, the days from its day to the deadline it stands
for: 0 on the deadline's own day, above 0 before it, below 0 past it; NIL for any other line."))

(defun org-time-of-day (text)
  "The time of day TEXT holds first (09:30, 9:30-10:00, 3pm, as
FIND-TIME-RANGE finds it) as a number of hours and minutes: 930, or NIL; the
part it was found in, and the end of its range (1000) or NIL, as the second
and third values."
  (multiple-value-bind (start end hour minute end-hour end-minute) (find-time-range text)
    (when start
      (values (org-time-number hour minute) (subseq text start end) (org-time-number end-hour end-minute)))))

(defvar *org-agenda-time-memo* nil
  "While an agenda is made, a table of the times of day read so far, by the text they were read from.")

(defun org-agenda-time-of-day (text)
  "ORG-TIME-OF-DAY of TEXT, read once while an agenda is made."
  (memo-values *org-agenda-time-memo* text (lambda () (org-time-of-day text))))

(defun org-agenda-stamp-time (text)
  "The time of day of the timestamp TEXT, plain or by rule, as it was read
once while an agenda is made (ORG-AGENDA-TS, ORG-AGENDA-RULE): 930 for 09:30,
or NIL; and the end of its range, 1000, or NIL. For TEXT that is no
timestamp, the first time of day in it (ORG-TIME-OF-DAY)."
  (let ((ts (org-agenda-ts text)))
    (if ts
        (values (org-ts-time-of-day ts) (org-time-number (org-ts-end-hour ts) (org-ts-end-minute ts)))
        (let ((rule (org-agenda-rule text)))
          (if rule
              (values (org-rule-time-of-day rule) (org-time-number (org-rule-end-hour rule) (org-rule-end-minute rule)))
              (multiple-value-bind (of-day part end) (org-agenda-time-of-day text)
                (declare (ignore part))
                (values of-day end)))))))

(defun org-title-without-dates (title)
  "TITLE without the active dates written in it (*ORG-AGENDA-STAMP-SCANNER*:
<2026-10-27 Tue 10:00>, a range, one by rule), the spaces they leave made
one; TITLE as it is when it holds none, or nothing else."
  (if (not (search "<" title))
      title
      (let* ((plain (cl-ppcre:regex-replace-all *org-agenda-stamp-scanner* title ""))
             (left (string-trim " " (cl-ppcre:regex-replace-all "[ \\t]{2,}" plain " "))))
        (if (plusp (length left)) left title))))

(defun org-agenda-item (entry day type extra time urgency
                        &key (search-heading t) (title (agenda-entry-title entry)) keep-title end deadline-days)
  "An agenda line for ENTRY: TIME the timestamp text its time of day is read
from (or :HEADING, its title's), NIL for none; with SEARCH-HEADING a title
holding a time gives it when the timestamp has none, the time taken out of
the title (unless KEEP-TITLE). On a day's line (DAY given) the dates written
in the title are taken out of it unless *ORG-AGENDA-DATE-IN-TITLE*
\(ORG-TITLE-WITHOUT-DATES). END, when given, is the end of its time range;
else the range's end where the time is one. DEADLINE-DAYS, of a deadline's
line, the days to its deadline (ORG-AGENDA-DEADLINE-ITEM)."
  (multiple-value-bind (of-day range-end found)
      (let ((stamp (and (stringp time) (multiple-value-list (org-agenda-stamp-time time)))))
        (cond ((null time) nil)
              ((first stamp) (values-list stamp))
              (search-heading (multiple-value-bind (value part) (org-agenda-time-of-day title)
                                (values value nil part)))))
    (let* ((title (if (and found (not keep-title))
                      (let ((at (search found title)))
                        (if at
                            (string-trim " " (concatenate 'string (string-right-trim " " (subseq title 0 at))
                                                          (subseq title (+ at (length found)))))
                            title))
                      title))
           (title (if (and day (not *org-agenda-date-in-title*)) (org-title-without-dates title) title)))
      (make-org-agenda-item :day day :type type :extra extra :time of-day :entry entry :title title :urgency urgency
                            :end (or end range-end) :deadline-days deadline-days))))

(defun agenda-entry-read-text (entry &optional node (done-keywords '("DONE")))
  "Fill ENTRY's STAMPS, RANGES and LOGS from its own text, not its planning
line, a comment line's left out, nor a date in the code or the examples of
NODE, its headline or list item (ORG-AS-WRITTEN-P); ENTRY. A note of a state changed is logged as
done when the state is one of DONE-KEYWORDS, its file's. A clock is read from
its CLOCK: on (ORG-READ-CLOCK-LINE), how long it ran and when it stopped kept
when its line says both. Complexity: O(the length of its text and its checkbox items)."
  (let* ((text (agenda-entry-text entry))
         (end (agenda-entry-end entry))
         ;; the checkbox items' own stretches, in the order of the text, passed as the lines go
         (skip (agenda-entry-skip entry))
         (stamps '()) (ranges '()) (logs '()))
    (loop for line-start = (agenda-entry-position entry) then (1+ line-end)
          ;; past the last line, which may have no newline after it: no line left
          for line-end = (or (and (< line-start end) (position #\Newline text :start line-start :end end)) end)
          while (< line-start end)
          ;; the lines of its checkbox items are theirs
          unless (or (progn (loop while (and skip (<= (cdar skip) line-start)) do (pop skip))
                            (and skip (<= (caar skip) line-start)))
                     (cl-ppcre:scan "^[ \\t]*#(?: |$)" text :start line-start :end line-end))
          do (multiple-value-bind (match match-end starts ends)
                 (cl-ppcre:scan *org-closed-or-clock-scanner* text :start line-start :end line-end)
               (declare (ignore match-end))
               (cond ((null match)
                      ;; a note of its being done, as a repeating task leaves each time (a
                      ;; checkbox's is its closing, read with the item)
                      (unless (eq (agenda-entry-kind entry) :checkbox)
                        (let ((groups (nth-value 1 (cl-ppcre:scan-to-strings *org-done-note-scanner* text
                                                                              :start line-start :end line-end))))
                          (when (and groups (member (aref groups 0) done-keywords :test #'string=))
                            ;; the checkboxes ticked then, said on the line after
                            (let* ((next (min end (1+ line-end)))
                                   (next-end (or (position #\Newline text :start next :end end) end))
                                   (ticked (nth-value 1 (cl-ppcre:scan-to-strings *org-boxes-ticked-scanner* text
                                                                                   :start next :end next-end))))
                              (push (list :done-note (aref groups 1) nil nil
                                          (and ticked
                                               (cons (parse-integer (aref ticked 0)) (parse-integer (aref ticked 1))))
                                          (aref groups 0))
                                    logs))))))
                     ((aref starts 0) (push (list :closed (subseq text (aref starts 1) (aref ends 1)) nil nil) logs))
                     (t (multiple-value-bind (from to duration) (org-read-clock-line text match line-end)
                          (when from
                            (let ((stopped (and to duration (cl-ppcre:scan-to-strings "\\d{1,2}:\\d{2}(?=\\]$)" to))))
                              (push (list :clock from (and stopped duration) stopped (null to)) logs)))))))
             (unless (org-planning-line-p text :start line-start :end line-end)
               (cl-ppcre:do-scans (s e range-starts range-ends *org-agenda-stamp-scanner* text nil
                                   :start line-start :end line-end)
                 (cond ((and node (org-as-written-p node s)))
                       ((aref range-starts 0)
                        (let ((dash (search ">--<" text :start2 s :end2 e)))
                          (push (list (subseq text s (1+ dash)) (subseq text (+ dash 3) e)) ranges)))
                       (t (let ((stamp (subseq text s e)))
                            (when (or (org-agenda-ts stamp) (org-agenda-rule stamp)) (push stamp stamps))))))))
    (setf (agenda-entry-stamps entry) (nreverse stamps)
          (agenda-entry-ranges entry)
          (remove-if-not (lambda (r) (and (org-agenda-ts (first r)) (org-agenda-ts (second r)))) (nreverse ranges))
          (agenda-entry-logs entry) (nreverse logs))
    (setf (agenda-entry-facts entry) (org-entry-facts entry))
    entry))

(defun org-entry-facts (entry)
  "What the agenda needs of ENTRY's dates, worked out once, as a plist:
:DEADLINE (DAY WARNING REPEATS) and :SCHEDULED (DAY DELAY REPEATS) for its
active planning timestamps, WARNING its own -3d or NIL; :STAMPS, each (TEXT DAY
REPEATS), REPEATS its repeater (ORG-REPEATER-OF), or NIL; :RANGES, each \(FROM
TO FIRST-DAY LAST-DAY). And for its dates by rule (ORG-READ-RULE) :RULES, each
\(KIND TEXT RULE), KIND :SCHEDULED, :DEADLINE or :STAMP, with :LAST-DONE, the day
of its LAST_REPEAT, the last day it was done for, or NIL; :CANCELLED and :MOVED,
the times cancelled and moved one at a time \(ORG-OCCURRENCE-NOTES)."
  (flet ((planned (text)
           (let ((ts (and text (char= (char text 0) #\<) (org-agenda-ts text))))
             (and ts (list (org-ts-day-number ts) (org-warning-days ts) (org-repeater-of text))))))
    (list* :deadline (planned (agenda-entry-deadline entry))
          :scheduled (planned (agenda-entry-scheduled entry))
          :stamps (loop for text in (agenda-entry-stamps entry)
                        unless (org-agenda-rule text)
                        collect (list text (org-ts-day-number (org-agenda-ts text))
                                      (org-repeater-of text)))
          :ranges (loop for (from to) in (agenda-entry-ranges entry)
                        collect (list from to
                                      (org-ts-day-number (org-agenda-ts from)) (org-ts-day-number (org-agenda-ts to))))
          :rules (loop for (kind text) in (list* (list :scheduled (agenda-entry-scheduled entry))
                                                 (list :deadline (agenda-entry-deadline entry))
                                                 (loop for text in (agenda-entry-stamps entry)
                                                       collect (list :stamp text)))
                       for rule = (and text (org-agenda-rule text))
                       when rule collect (list kind text rule))
          :last-done (let ((ts (org-agenda-ts (or (cdr (assoc "LAST_REPEAT"
                                                              (agenda-entry-properties entry)
                                                              :test #'string-equal)) ""))))
                       (and ts (org-ts-day-number ts)))
          (multiple-value-bind (cancelled moved)
              (if (eq (agenda-entry-kind entry) :checkbox)
                  (values nil nil)
                  (org-occurrence-notes (agenda-entry-text entry)
                                        (agenda-entry-position entry)
                                        (agenda-entry-end entry)))
            (list :cancelled cancelled :moved moved)))))

(defun org-done-p (entry)
  "True when ENTRY's TODO keyword is a done one."
  (eq (agenda-entry-todo-type entry) 'done))

(defun org-deadline-extra (late)
  "The words a deadline's line shows before its title, LATE days past it
\(below 0 for one to come), such as \"3 d. ago:\", \"In   3 d.:\", or
\"Deadline:\" on its day."
  (cond ((plusp late) (format nil "~2d d. ago: " late))
        ((minusp late) (format nil "In ~3d d.: " (- late)))
        (t "Deadline:  ")))

(defun org-scheduled-extra (late)
  "The words a scheduled task's line shows before its title, LATE days past its
day, such as \"Sched. 2x:\", or \"Scheduled:\" on its day."
  (if (plusp late) (format nil "Sched.~2dx: " late) "Scheduled: "))

(defun org-agenda-deadline-item (entry day days time urgency)
  "The agenda line on DAY of ENTRY's deadline, DAYS before it (0 on its day,
below 0 past it; ORG-ITEM-DEADLINE-DAYS): an upcoming deadline before it, the
words before its title saying how far it is (ORG-DEADLINE-EXTRA); TIME and
URGENCY as ORG-AGENDA-ITEM takes them."
  (org-agenda-item entry day (if (plusp days) "upcoming-deadline" "deadline") (org-deadline-extra (- days))
                   time urgency :deadline-days days))

(defun org-agenda-repeat-day (date repeats current today)
  "The day of a stamp of DATE (a day number) with the repeater REPEATS
\(ORG-REPEATER-OF, or NIL) that is nearest the day CURRENT onward, when CURRENT
is after TODAY; else DATE."
  (if (or (<= current today) (not repeats))
      date
      (org-repeat-day repeats current :future)))

(defun org-agenda-moved-from-p (entry day time)
  "The move of ENTRY (an AGENDA-ENTRY) that took the time on the day number DAY
at TIME elsewhere, or NIL (ORG-MOVED-FROM-P)."
  (org-moved-from-p (getf (agenda-entry-facts entry) :moved) day time))

(defun org-agenda-date-lines (entries kind line)
  "The lines LINE makes of ENTRIES with a date of KIND, :DEADLINE or :SCHEDULED: a function of the
entry, the entries after it, the day of the date, the days of its warning or its delay and its repeats
\(AGENDA-ENTRY-FACTS), giving the line or NIL."
  (loop for (entry . following) on entries
        for facts = (getf (agenda-entry-facts entry) kind)
        for made = (and facts (apply line entry following facts))
        when made collect made))

(defun org-agenda-deadlines (entries current today)
  "The deadline lines of ENTRIES on the day CURRENT, today being TODAY."
  (org-agenda-date-lines
   entries :deadline
   (lambda (entry following deadline own-warning repeats)
     (declare (ignore following))
     (let* ((text (agenda-entry-deadline entry))
            (repeat (org-agenda-repeat-day deadline repeats current today))
            (diff (- deadline current))
            (warning (or own-warning *org-deadline-warning-days*))
            (today-p (= current today)))
       (unless (or (and (/= current deadline) (/= current repeat)
                        (or (not today-p) (and (> deadline current) (> diff warning))))
                   (and (org-done-p entry) (/= deadline current))
                   ;; its time moved: listed where it went (ORG-AGENDA-NOTED-LINES)
                   (and today-p (/= deadline current)
                        (org-agenda-moved-from-p entry deadline (org-agenda-stamp-time text))))
         (org-agenda-deadline-item entry current (if today-p diff 0)
                                   (if (and (/= current deadline) (/= current repeat)) nil text)
                                   (+ (if today-p (- diff) 0) (agenda-entry-priority entry))))))))

(defun org-log-on-day-p (stamp day)
  "True when STAMP, the timestamp of a note or clock line ([2026-10-01 Thu
17:30]), is of the day whose date DAY writes as 2026-10-01."
  (and (> (length stamp) (length day)) (string= day stamp :start2 1 :end2 (1+ (length day)))))

(defun org-closing-replaces-scheduled-p (entry following current)
  "True when, in log mode, the line of ENTRY's closing on the day CURRENT
stands for its scheduled line: ENTRY is done, does not repeat, is scheduled
with no time of day, and has no sub-task still open among FOLLOWING, the
entries after it."
  (and (org-done-p entry)
       (not (org-entry-repeats-p entry))
       (not (org-agenda-stamp-time (agenda-entry-scheduled entry)))
       (let ((day (format-day "%F" current)))
         (find-if (lambda (log) (and (eq (first log) :closed) (org-log-on-day-p (second log) day)))
                  (agenda-entry-logs entry)))
       (loop for next in following
             while (and (equal (agenda-entry-file next) (agenda-entry-file entry))
                        (> (agenda-entry-level next) (agenda-entry-level entry)))
             never (eq (agenda-entry-todo-type next) 'todo))))

(defun org-agenda-scheduled (entries current today &optional log)
  "The scheduled lines of ENTRIES on the day CURRENT, today being TODAY. With
LOG true, a done task's closing line stands for its scheduled line
\(ORG-CLOSING-REPLACES-SCHEDULED-P)."
  (org-agenda-date-lines
   entries :scheduled
   (lambda (entry following schedule delay repeats)
     (let* ((text (agenda-entry-scheduled entry))
            (repeat (if (and (= current today) (org-reminder-entry-p entry)
                             (org-scheduled-on-p entry today))
                        today    ; a reminder on a day it repeats on: at its time
                        (org-agenda-repeat-day schedule repeats current today)))
            (diff (- current schedule))
            (delay (or delay 0))
            (past (< schedule today)))
       (unless (or (and (> delay 0) (< diff delay))
                   (> schedule current)
                   (and (/= current schedule) (/= current today) (/= current repeat))
                   (and (org-done-p entry) (/= schedule current))
                   (and log (org-closing-replaces-scheduled-p entry following current))
                   ;; its time moved: listed where it went (ORG-AGENDA-NOTED-LINES)
                   (and (= current today) past
                        (org-agenda-moved-from-p entry schedule (org-agenda-stamp-time text))))
         (org-agenda-item entry current (if past "past-scheduled" "scheduled")
                          (org-scheduled-extra (if (= current today) diff 0))
                          (if (and (/= current schedule) (/= current repeat)) nil text)
                          (+ 99 diff (agenda-entry-priority entry))))))))

(defun org-agenda-blocks (entries current)
  "The lines of the ranges of days of ENTRIES on the day CURRENT."
  (loop for entry in entries
        append (loop for (from to d1 d2) in (getf (agenda-entry-facts entry) :ranges)
                     when (<= d1 current d2)
                       collect (org-agenda-item entry current "block"
                                                (if (= d1 d2)
                                                    ""
                                                    (format nil "(~d/~d): " (1+ (- current d1)) (1+ (- d2 d1))))
                                                (cond ((= d1 current) from) ((= d2 current) to) (t nil))
                                                (agenda-entry-priority entry)))))

(defun org-agenda-timestamps (entries current today)
  "The lines of the plain timestamps of ENTRIES on the day CURRENT, today being
TODAY."
  (loop for entry in entries
        append (loop for (text day repeats) in (getf (agenda-entry-facts entry) :stamps)
                     when (if repeats
                              (let* ((past (org-repeat-day repeats (if (> current today) today current) :past))
                                     (future (if (<= current today) past (org-repeat-day repeats current :future))))
                                (or (= current past) (= current future)))
                              (= current day))
                       collect (org-agenda-item entry current "timestamp" "" text (agenda-entry-priority entry)))))

(defun org-agenda-rule-open (rule from)
  "The first day at or after the day FROM that RULE takes (ORG-RULE-NEXT),
worked out once for each rule and day while an agenda is made."
  (let ((table *org-agenda-ts-memo*))
    (if (null table)
        (org-rule-next rule from)
        (let ((known (assoc from (gethash rule table))))
          (if known
              (cdr known)
              (let ((open (org-rule-next rule from)))
                (push (cons from open) (gethash rule table))
                open))))))

(defun org-agenda-rule-open-past (rule from cancelled)
  "The first day at or after the day FROM that RULE takes (ORG-AGENDA-RULE-OPEN)
and CANCELLED (ORG-OCCURRENCE-NOTES) does not cancel, or NIL."
  (if cancelled
      (org-rule-next-open rule from cancelled (lambda (day) (org-agenda-rule-open rule day)))
      (org-agenda-rule-open rule from)))

(defun org-agenda-rules (entries current today)
  "The lines of the dates by rule of ENTRIES on the day CURRENT, today being
TODAY. A timestamp in the text is listed on each day its rule takes. A scheduled
or deadline task by rule is open from the first of its days after the last it
was done for (its LAST_REPEAT, ORG-RULE-DONE-DAY): today that one is listed when
it has come or is past, as a repeating task's is, a deadline's too while it is
near. On the days after today, each day the rule takes from then. On the days
before, those the rule takes after the last done for. Never done, a task's days
before today are not past due."
  (loop for entry in entries
        for facts = (agenda-entry-facts entry)
        for rules = (getf facts :rules)
        for last-done = (and rules (getf facts :last-done))
        for cancelled = (and rules (getf facts :cancelled))
        append (loop for (kind text rule) in rules
                     for priority = (agenda-entry-priority entry)
                     append
                     (if (eq kind :stamp)
                         (and (org-rule-matches-p rule current)
                              (list (org-agenda-item entry current "timestamp" "" text priority)))
                         (let* ((open (org-agenda-rule-open-past rule (if last-done (1+ last-done) today) cancelled))
                                (deadline (eq kind :deadline))
                                (warning *org-deadline-warning-days*))
                           (cond ((or (org-done-p entry) (null open)) '())
                                 ((and (= current today)
                                       (org-agenda-moved-from-p entry open (org-rule-time-of-day rule))) '())
                                 ((= current today)
                                  (let ((diff (- today open)))
                                    (cond ((and (not deadline) (>= diff 0))
                                           (list (org-agenda-item entry current
                                                                  (if (plusp diff) "past-scheduled" "scheduled")
                                                                  (org-scheduled-extra diff)
                                                                  text (+ 99 diff priority))))
                                          ((and deadline (or (>= diff 0) (<= (- diff) warning)))
                                           (list (org-agenda-deadline-item entry current (- diff)
                                                                           text (+ diff priority)))))))
                                 ((and (org-rule-matches-p rule current)
                                       (if (> current today)
                                           (>= current open)
                                           (or (null last-done) (> current last-done))))
                                  (list (if deadline
                                            (org-agenda-deadline-item entry current 0 text (+ 99 priority))
                                            (org-agenda-item entry current "scheduled" (org-scheduled-extra 0)
                                                             text (+ 99 priority)))))))))))

(defun org-agenda-progress (entries current)
  "In log mode, the lines of what ENTRIES closed and clocked on the day CURRENT;
a task cancelled (*ORG-CANCEL-KEYWORDS*) that has a date of its own has no
line of its closing, the line of its date saying it is cancelled already."
  (let ((day (format-day "%F" current)))
    (loop for entry in entries
          for logs = (loop for log in (agenda-entry-logs entry)
                           when (and (member (first log) '(:closed :clock)) (org-log-on-day-p (second log) day))
                             collect log)
          when logs
            append (let ((title (format nil "~@[~a ~]~a" (agenda-entry-todo entry) (agenda-entry-title entry)))
                         (cancelled (and (member (agenda-entry-todo entry) *org-cancel-keywords* :test #'equal)
                                         (or (agenda-entry-stamps entry) (agenda-entry-ranges entry)
                                             (agenda-entry-scheduled entry) (agenda-entry-deadline entry)))))
                     (loop for (kind timestamp clocked stopped) in logs
                           unless (and cancelled (eq kind :closed))
                             collect (org-agenda-item entry current (if (eq kind :closed) "closed" "clock")
                                                      (if (eq kind :closed)
                                                          "Closed:    "
                                                          (format nil "Clocked:   (~a)" (or clocked "-")))
                                                      timestamp 100000 :search-heading nil :title title
                                                      :end (and (eq kind :clock) stopped
                                                                (org-time-of-day stopped))))))))

(defun org-entry-repeats-p (entry)
  "True when ENTRY is a task that repeats: scheduled or with a deadline that
repeats (+1w), or by rule."
  (let ((facts (agenda-entry-facts entry)))
    (or (third (getf facts :scheduled)) (third (getf facts :deadline))
        (find-if (lambda (rule) (member (first rule) '(:scheduled :deadline))) (getf facts :rules)))))

(defun org-agenda-repeats-done (entries current)
  "The lines of the times the repeating tasks of ENTRIES were done on the day
CURRENT, as their notes of it say, shown done. A repeating task done goes on
to its next time, and its day keeps what was done on it, its counts saying the
checkboxes ticked then when its note says (its own cleared for the next time)."
  (let ((day (format-day "%F" current)))
    (loop for entry in entries
          when (org-entry-repeats-p entry)
            append (loop for (kind timestamp nil nil ticked keyword) in (agenda-entry-logs entry)
                         when (and (eq kind :done-note) (org-log-on-day-p timestamp day))
                           collect (org-agenda-item entry current "repeat-done" "Done:      " timestamp 100000
                                                    :search-heading nil
                                                    :title (format nil "~a ~a" keyword
                                                                   (if ticked
                                                                       (org-cookies-saying (agenda-entry-title entry)
                                                                                           (car ticked) (cdr ticked))
                                                                       (agenda-entry-title entry))))))))

(defun org-agenda-sort (items key)
  "ITEMS ordered stably by KEY, a list of :TIME (by time of day, those without
one last) and :URGENCY (the most urgent first)."
  (stable-sort (copy-list items)
               (lambda (a b)
                 (loop for k in key
                       for order = (ecase k
                                     (:time (let ((ta (or (org-item-time a) 9901)) (tb (or (org-item-time b) 9901)))
                                              (cond ((< ta tb) -1) ((< tb ta) 1))))
                                     (:urgency (let ((ua (or (org-item-urgency a) 0)) (ub (or (org-item-urgency b) 0)))
                                                 (cond ((> ua ub) -1) ((> ub ua) 1)))))
                       when order return (minusp order)))))

(defvar *org-agenda-entries-memo* nil
  "While an agenda is made, the entries of each file the agenda's passes look
at (ORG-AGENDA-ENTRIES-OF), by its list of entries.")

(defun org-entry-dated-p (entry)
  "True when ENTRY can give a line on a day of the agenda: it has a date of
its own, a closing, a clock or a note in its log, or times cancelled or moved."
  (let ((facts (agenda-entry-facts entry)))
    (or (getf facts :deadline) (getf facts :scheduled) (getf facts :stamps) (getf facts :ranges)
        (getf facts :rules) (getf facts :cancelled) (getf facts :moved) (agenda-entry-logs entry))))

(defun org-entry-noted-p (entry)
  "True when ENTRY has times cancelled or moved one at a time."
  (let ((facts (agenda-entry-facts entry)))
    (or (getf facts :cancelled) (getf facts :moved))))

(defun org-agenda-entries-of (entries kind)
  "Those of ENTRIES of KIND: :DATED those that can give a line on a day
\(ORG-ENTRY-DATED-P), :NOTED those with times cancelled or moved one at a time
\(ORG-ENTRY-NOTED-P); found once for each file while an agenda is made
\(*ORG-AGENDA-ENTRIES-MEMO*)."
  (flet ((find-them ()
           (remove-if-not (ecase kind (:dated #'org-entry-dated-p) (:noted #'org-entry-noted-p)) entries)))
    (let ((memo *org-agenda-entries-memo*))
      (if (null memo)
          (find-them)
          (let* ((kept (gethash entries memo))
                 (found (assoc kind kept)))
            (if found
                (cdr found)
                (let ((them (find-them)))
                  (setf (gethash entries memo) (acons kind them kept))
                  them)))))))

(defun org-agenda-without-noted-times (items)
  "ITEMS without the lines of the times their entries cancelled or moved one
at a time (ORG-OCCURRENCE-NOTES): a time scheduled, due or of a timestamp on
the day of its line, at the time of day cancelled or moved, or any when all
that day is."
  (flet ((noted-p (item)
           (let ((facts (agenda-entry-facts (org-item-entry item))))
             (and (or (getf facts :cancelled) (getf facts :moved))
                  (org-item-type-in item "scheduled" "past-scheduled" "deadline" "timestamp")
                  (or (org-cancelled-p (getf facts :cancelled) (org-item-day item) (org-item-time item))
                      (org-moved-from-p (getf facts :moved) (org-item-day item) (org-item-time item)))))))
    (if (find-if #'noted-p items) (remove-if #'noted-p items) items)))

(defun org-moved-done-p (entry origin)
  "True when ENTRY, a task, is done for its time ORIGIN, an occurrence moved
elsewhere: by rule, its LAST_REPEAT that day or after; else its date that
repeats gone on past it."
  (let* ((facts (agenda-entry-facts entry))
         (last-done (getf facts :last-done)))
    (cond ((org-done-p entry) t)
          ((getf facts :rules) (and last-done (>= last-done (car origin))))
          (t (let ((planned (or (first (getf facts :scheduled)) (first (getf facts :deadline)))))
               (and planned (> planned (car origin))))))))

(defun org-agenda-noted-lines (entries current today)
  "The lines of the times of ENTRIES cancelled or moved one at a time on the
day CURRENT, today being TODAY. A time cancelled shows Cancelled: on its day,
faint. A time moved shows Moved: and where it went on the day it was, faint; on
the day it went to, the time itself, as scheduled for a task and as a
timestamp for an event, till a task is done for it; a task's moved to a day
gone and not done, today, as one scheduled before."
  (loop for entry in entries
        for facts = (agenda-entry-facts entry)
        for cancelled = (getf facts :cancelled)
        for task = (eq (agenda-entry-todo-type entry) 'todo)
        for priority = (agenda-entry-priority entry)
        nconc (loop for occurrence in cancelled
                    when (= (car occurrence) current)
                      collect (org-agenda-item entry current "cancelled" "Cancelled: " (org-occurrence-stamp occurrence)
                                               100000 :search-heading nil
                                               :title (format nil "CANCELLED ~a" (agenda-entry-title entry))))
        nconc (loop for (origin . target) in (getf facts :moved)
                    for listed = (and (not (eq (agenda-entry-todo-type entry) 'done))
                                      (not (and task (org-moved-done-p entry origin)))
                                      (not (org-cancelled-p cancelled (car target) (cdr target))))
                    when (= (car origin) current)
                      collect (org-agenda-item entry current "moved" "Moved:     " (org-occurrence-stamp origin)
                                               priority :search-heading nil
                                               :title (format nil
                                                              "~@[~a ~]~a → ~a"
                                                              (agenda-entry-todo entry)
                                                              (agenda-entry-title entry)
                                                              (org-occurrence-words target)))
                    when (and listed (= (car target) current))
                      collect (if task
                                  (org-agenda-item entry current "scheduled" (org-scheduled-extra 0)
                                                   (org-occurrence-stamp target) (+ 99 priority))
                                  (org-agenda-item entry current "timestamp" "" (org-occurrence-stamp target) priority))
                    when (and listed task (= current today) (< (car target) today))
                    collect (org-agenda-item entry current "past-scheduled" (org-scheduled-extra (- today (car target)))
                                               (org-occurrence-stamp target) (+ 99 (- today (car target)) priority)))))

(defun org-agenda-without-twice-listed (items)
  "ITEMS without the lines of plain timestamps of an entry listed already as
scheduled or with its deadline: its timestamp of that day says nothing more
when it has no time of day or the same as that line's."
  (flet ((twice-p (item)
           ;; only an entry with a planning line as well can be listed twice
           (and (let ((entry (org-item-entry item)))
                  (or (agenda-entry-scheduled entry) (agenda-entry-deadline entry)))
                (org-item-type-in item "timestamp")
                (find-if (lambda (other)
                           (and (eq (org-item-entry other) (org-item-entry item))
                                (org-item-type-in other "scheduled" "past-scheduled" "deadline" "upcoming-deadline")
                                (or (null (org-item-time item)) (eql (org-item-time item) (org-item-time other)))))
                         items))))
    (if (find-if #'twice-p items) (remove-if #'twice-p items) items)))

(defun org-reminder-tags-p (tags)
  "True when TAGS, those of an entry, its own and inherited, make it a reminder:
*ORG-REMINDER-TAG* is among them."
  (and *org-reminder-tag* (member *org-reminder-tag* tags :test #'string=) t))

(defun org-reminder-entry-p (entry)
  "True when ENTRY, an agenda entry, is a reminder (ORG-REMINDER-TAGS-P)."
  (org-reminder-tags-p (agenda-entry-tags entry)))

(defun org-headline-tags-in-force (headline text &optional (file-tags (org-file-tags text)))
  "HEADLINE's tags with those it takes from the headlines above it and from
TEXT's #+FILETAGS:, FILE-TAGS, each once."
  (let ((tags file-tags))
    (dolist (node (reverse (loop for node = headline then (org-node-parent node)
                                 while (and node (eq (org-node-type node) 'headline))
                                 collect node))
                  tags)
      (setf tags (org-merge-tags tags (org-property node :tags))))))

(defun org-reminder-headline-p (headline text)
  "True when HEADLINE of TEXT is a reminder: it carries *ORG-REMINDER-TAG*, its
own or taken from above."
  (org-reminder-tags-p (org-headline-tags-in-force headline text)))

(defun org-scheduled-on-p (entry day)
  "True when what ENTRY is scheduled for comes on DAY, a day number: its date,
a day its repeater gives after it, or one its rule takes."
  (let ((facts (agenda-entry-facts entry)))
    (or (destructuring-bind (&optional date delay repeats) (getf facts :scheduled)
          (declare (ignore delay))
          (and date (or (= day date) (and repeats (> day date) (= day (org-repeat-day repeats day :past))))))
        (loop for (kind nil rule) in (getf facts :rules)
                thereis (and (eq kind :scheduled) (org-rule-matches-p rule day))))))

(defun org-agenda-reminder-lines (items)
  "ITEMS with the lines of reminders (ORG-REMINDER-ENTRY-P) put right: a
reminder has one time and no duration, so a range of times shows its start,
a range of days is listed on its first day alone, and a scheduled reminder is
listed on the days it comes on (ORG-SCHEDULED-ON-P), one left over from an
earlier day not carried forward. The kind of a
reminder's line is told by *ORG-AGENDA-REMINDER-KIND-TEXT*, not by
Scheduled: or (2/3)."
  (loop for item in items
        for entry = (org-item-entry item)
        for reminder = (and (org-item-type-in item "scheduled" "past-scheduled" "timestamp" "block")
                            (org-reminder-entry-p entry))
        unless (and reminder
                    (or (and (org-item-type-in item "past-scheduled")
                             (not (org-scheduled-on-p entry (org-item-day item))))
                        (and (org-item-type-in item "block")
                             (notany (lambda (range) (eql (third range) (org-item-day item)))
                                     (getf (agenda-entry-facts entry) :ranges)))))
          collect (progn (when reminder
                           (setf (org-item-end item) nil
                                 (org-item-extra item) ""))
                         item)))

(defun org-agenda-day
    (day &key (files (org-agenda-file-paths)) (today (org-today)) (log *org-agenda-log-mode*) entries-by-file)
  "The agenda lines of the day DAY (a day number) from FILES: its deadlines,
what was done that day when LOG is true, the repeating tasks done that day, what
is scheduled, the ranges and the timestamps. An entry's timestamp is left out
where it is listed already (ORG-AGENDA-WITHOUT-TWICE-LISTED). The times
cancelled or moved one at a time shown so instead \(ORG-AGENDA-NOTED-LINES). The
lines are ordered by time of day and then urgency \(ORG-AGENDA-SORT).
ENTRIES-BY-FILE, when given, the entries of each file, read before."
  (org-agenda-sort
   (org-agenda-reminder-lines
    (loop for path in files
          for entries in (or entries-by-file (mapcar #'org-agenda-entries files))
          for noted = (org-agenda-entries-of entries :noted)
          for dated = (org-agenda-entries-of entries :dated)
          append (org-agenda-without-twice-listed
                  ;; the scheduled pass looks at the sub-tasks after an entry, dated or not
                  (let ((items (append (org-agenda-deadlines dated day today)
                                       (and log (org-agenda-progress dated day))
                                       (org-agenda-repeats-done dated day)
                                       (org-agenda-scheduled (if log entries dated) day today log)
                                       (org-agenda-blocks dated day)
                                       (org-agenda-timestamps dated day today)
                                       (org-agenda-rules dated day today))))
                    (if noted
                        (nconc (org-agenda-without-noted-times items) (org-agenda-noted-lines noted day today))
                        items)))))
   '(:time :urgency)))

(defmacro with-org-agenda-memos (&body body)
  "Run BODY with the tables an agenda is made with, so that what it reads of a
timestamp, a time of day or an entry is read once for all its days
\(*ORG-AGENDA-TS-MEMO*, *ORG-AGENDA-TIME-MEMO*, *ORG-AGENDA-ENTRIES-MEMO*);
tables already made around it are used as they are."
  `(let ((*org-agenda-ts-memo* (or *org-agenda-ts-memo* (make-hash-table :test 'equal)))
         (*org-agenda-entries-memo* (or *org-agenda-entries-memo* (make-hash-table :test 'eq)))
         (*org-agenda-time-memo* (or *org-agenda-time-memo* (make-hash-table :test 'equal))))
     ,@body))

(defun org-agenda-span (first count &rest arguments)
  "The agenda lines of COUNT days from the day FIRST, day by day, as ORG-AGENDA-DAY gives each (with its ARGUMENTS)."
  (with-org-agenda-memos
    (let* ((files (getf arguments :files (org-agenda-file-paths)))
           (entries-by-file (mapcar #'org-agenda-entries files)))
      (loop for day from first below (+ first count)
            append (apply #'org-agenda-day day :files files :entries-by-file entries-by-file arguments)))))

(defun org-agenda-todo-list (&key (files (org-agenda-file-paths)) keyword)
  "The tasks not done in FILES, the most urgent first (ORG-AGENDA-SORT); with
KEYWORD, the entries with that TODO keyword instead, done or not."
  (org-agenda-sort
   (loop for path in files
         append (loop for entry in (org-agenda-entries path)
                      when (if keyword
                               (equal (agenda-entry-todo entry) keyword)
                               (eq (agenda-entry-todo-type entry) 'todo))
                        collect (org-agenda-item entry nil "todo" "" :heading (1+ (agenda-entry-priority entry))
                                                 :keep-title t)))
   '(:urgency)))

;;; Matches

(defun agenda-entry-property-value (entry name)
  "The value of ENTRY's property NAME, Org's special ones too (TODO, LEVEL, CATEGORY, PRIORITY, ITEM), or NIL."
  (cond ((string-equal name "TODO") (agenda-entry-todo entry))
        ((string-equal name "LEVEL") (princ-to-string (agenda-entry-level entry)))
        ((string-equal name "CATEGORY") (agenda-entry-category entry))
        ((string-equal name "PRIORITY") (agenda-entry-priority-letter entry))
        ((string-equal name "ITEM") (agenda-entry-title entry))
        ((string-equal name "SCHEDULED") (agenda-entry-scheduled entry))
        ((string-equal name "DEADLINE") (agenda-entry-deadline entry))
        (t (cdr (assoc name (agenda-entry-properties entry) :test #'string-equal)))))

(defun org-match-compare (op left right)
  "LEFT OP RIGHT, as a match compares them: RIGHT a function of a text, true when
a {regex} matches it (= or <>), a \"text\" as texts, else as numbers."
  (flet ((compare (a b less equal)
           (cond ((string= op "=") (funcall equal a b)) ((string= op "<>") (not (funcall equal a b)))
                 ((string= op "<") (funcall less a b)) ((string= op ">") (funcall less b a))
                 ((string= op "<=") (not (funcall less b a))) ((string= op ">=") (not (funcall less a b)))))
         (number-of (text)
           (let ((n (handler-case (org-calc-read-number text) (org-formula-error () nil))))
             (and n (org-calc-value n)))))
    (cond ((null left) (string= op "<>"))
          ((functionp right)
           (let ((found (funcall right left)))
             (if (string= op "<>") (not found) found)))
          ((and (> (length right) 1) (char= (char right 0) #\"))
           (compare left (subseq right 1 (1- (length right))) #'string< #'string=))
          (t (let ((l (number-of left)) (r (number-of right)))
               (and (realp l) (realp r) (compare l r #'< #'=)))))))

(defun org-match-split (text char)
  "TEXT cut at each CHAR outside braces and double quotes, as a match's parts
are: a | inside {a|b} or \"a|b\" stays."
  (let ((parts '()) (from 0) (depth 0) (quoted nil))
    (loop for c across text for i from 0
          do (cond ((char= c #\") (setf quoted (not quoted)))
                   (quoted)
                   ((char= c #\{) (incf depth))
                   ((char= c #\}) (setf depth (max 0 (1- depth))))
                   ((and (char= c char) (zerop depth)) (push (subseq text from i) parts) (setf from (1+ i)))))
    (nreverse (cons (subseq text from) parts))))

(defparameter *org-match-term-scanner*
  (cl-ppcre:create-scanner
   (concatenate 'string
                "([-+&]?)(?:\\{([^}]*)\\}|LEVEL(<>|<=|>=|=|<|>)(\\d+)"
                "|([\\w-]+)(<>|<=|>=|=|<|>)(\\{[^}]*\\}|\"[^\"]*\"|-?[.\\d]+)|([\\w@#%]+))"))
  "One term of a match: its sign, then a {regex}, LEVEL compared, a property
compared, or a tag, each a group.")

(defun org-match-terms (group untrusted)
  "The terms of GROUP, a part of a match between its |, each (NEGATE MATCHES-P
LEVEL-OP LEVEL PROPERTY OP VALUE TAG), MATCHES-P and a VALUE that is a {regex}
functions of a text, true when it matches (TUATARA.SYNTAX:COMPILE-PATTERN-OR-WHY,
case ignored, with UNTRUSTED, and then TUATARA.SYNTAX:FILE-PATTERN-TEST). Refused
when any of GROUP is not a term, or a {regex} cannot be used."
  (let ((terms '()) (at 0))
    (flet ((matching (regex)
             (multiple-value-bind (scanner why)
                 (tuatara.syntax:compile-pattern-or-why regex :case-fold t :untrusted untrusted)
               (cond ((null scanner)
                      (refuse "The match's {~a} is not run: ~a" (tuatara.display:shorten-told regex 40) why))
                     (untrusted (tuatara.syntax:file-pattern-test scanner regex))
                     (t (lambda (text) (cl-ppcre:scan scanner text)))))))
      (cl-ppcre:do-scans (s e starts ends *org-match-term-scanner* group)
        (unless (= s at) (return))
        (flet ((part (i) (and (aref starts i) (subseq group (aref starts i) (aref ends i)))))
          (let ((value (part 6)))
            (push (list (string= (part 0) "-")
                        (and (part 1) (matching (part 1)))
                        (part 2) (part 3) (part 4) (part 5)
                        (if (and value (char= (char value 0) #\{))
                            (matching (subseq value 1 (1- (length value))))
                            value)
                        (part 7))
                  terms)))
        (setf at e))
      (unless (= at (length group))
        (refuse "The match cannot be read from “~a”"
                (tuatara.display:shorten-told (subseq group at) 40)))
      (nreverse terms))))

(defun org-match-term-p (term entry)
  "True when TERM (as ORG-MATCH-TERMS makes them) takes ENTRY."
  (destructuring-bind (negate matches-p lop lvalue prop op value tag) term
    (let ((hit (cond (matches-p (some matches-p (agenda-entry-tags entry)))
                     (lop (org-match-compare lop (princ-to-string (agenda-entry-level entry)) lvalue))
                     (prop (org-match-compare op (agenda-entry-property-value entry prop) value))
                     (t (member tag (agenda-entry-tags entry) :test #'string=)))))
      (if negate (not hit) hit))))

(defun org-match-predicate (match &key untrusted)
  "A function of an entry true when MATCH, an Org match (work+urgent-home,
work|proj, TODO=\"NEXT\", LEVEL>1, -{.*}, CATEGORY=\"x\", tags/NEXT|WAIT), selects it.
A match with something it cannot read is refused (REFUSE), as is a {regex}
that is none, or with UNTRUSTED, for a match from a file, one that could take
for ever. Its patterns are made ready once, here."
  (let* ((slash (position #\/ match :start (length (first (org-match-split match #\/)))))
         (tags-part (string-trim " " (if slash (subseq match 0 slash) match)))
         (todo-part (and slash (subseq match (1+ slash))))
         (groups (and (plusp (length tags-part))
                      (mapcar (lambda (group) (org-match-terms group untrusted)) (org-match-split tags-part #\|))))
         (todo-only-not-done (and todo-part (uiop:string-prefix-p "!" todo-part)))
         (todo-words (and todo-part (remove "" (cl-ppcre:split "\\|" (string-left-trim "!" todo-part))
                                            :test #'string=)))
         (positive (remove-if (lambda (w) (uiop:string-prefix-p "-" w)) todo-words))
         (negative (mapcar (lambda (w) (subseq w 1))
                           (remove-if-not (lambda (w) (uiop:string-prefix-p "-" w)) todo-words))))
    (lambda (entry)
      (and (or (null groups)
               (some (lambda (terms) (and terms (every (lambda (term) (org-match-term-p term entry)) terms)))
                     groups))
           (or (null todo-part)
               (let ((todo (agenda-entry-todo entry)))
                 (and todo
                      (or (not todo-only-not-done) (eq (agenda-entry-todo-type entry) 'todo))
                      (or (null positive) (member todo positive :test #'string=))
                      (not (member todo negative :test #'string=)))))))))

(defun org-entry-date-problem (entry)
  "What looks wrong with the dates of ENTRY, as two values, a short kind and the
words saying it; NIL when nothing does: a date in its text and a SCHEDULED: or
DEADLINE: too, when an event has the one and a task the other. A task with times
done, moved or cancelled one at a time whose dates no longer repeat. A task with
a date in its text alone, listed as an event, not carried on as a scheduled one
is until it is done."
  (let* ((facts (agenda-entry-facts entry))
         (rules (getf facts :rules))
         (planned (or (agenda-entry-scheduled entry) (agenda-entry-deadline entry)))
         (plain (or (getf facts :stamps) (find :stamp rules :key #'first) (agenda-entry-ranges entry)))
         (repeats (or (third (getf facts :scheduled)) (third (getf facts :deadline)) rules
                      (find-if #'third (getf facts :stamps))))
         (task (eq (agenda-entry-todo-type entry) 'todo)))
    (cond ((or (eq (agenda-entry-kind entry) :checkbox) (eq (agenda-entry-todo-type entry) 'done)) nil)
          ((and planned plain)
           (values "Both:"
                   "a date in its text and a SCHEDULED: or DEADLINE: too: an event has the one, a task the other"))
          ((and task (not repeats) (or (getf facts :cancelled) (getf facts :moved) (getf facts :last-done)))
           (values "No repeat:"
                   "times of it done, moved or cancelled one at a time, but none of its dates repeats any more"))
          ((and task plain (not planned))
           (values "Plain date:"
                   (concatenate 'string "a task with a date in its text alone, listed as an event: "
                                "SCHEDULED: would carry it on until done"))))))

(defun org-agenda-date-check (&key (files (org-agenda-file-paths)))
  "The entries of FILES whose dates look wrong (ORG-ENTRY-DATE-PROBLEM), as
agenda lines, in the order of the files and of the entries in each: the kind
of what is wrong, and the title with the words saying it."
  (loop for path in files
        append (loop for entry in (org-agenda-entries path)
                     append (multiple-value-bind (kind words) (org-entry-date-problem entry)
                              (and kind
                                   (list (make-org-agenda-item
                                          :type "check" :extra (format nil "~11a" kind) :entry entry :urgency nil
                                          :title (format nil "~@[~a ~]~a — ~a" (agenda-entry-todo entry)
                                                         (agenda-entry-title entry) words))))))))

(defun org-agenda-match (match &key todo-only (files (org-agenda-file-paths)))
  "The entries of FILES MATCH (an Org match: work+urgent-home) selects, in the
order of the files and of the entries in each; with TODO-ONLY, only tasks
not done."
  (let ((predicate (org-match-predicate match)))
    (loop for path in files
          append (loop for entry in (org-agenda-entries path)
                       when (and (or (not todo-only) (eq (agenda-entry-todo-type entry) 'todo))
                                 (funcall predicate entry))
                         collect (make-org-agenda-item :type "tagsmatch" :extra "" :entry entry
                                                       :title (agenda-entry-title entry) :urgency nil)))))
