;;;; test/org-internals.lisp --- Org's shared readers: #+STARTUP, the entries, CLOCK lines, the logbook, clocking in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test org-internals
  :description "What Org's features share: the #+STARTUP: lines of a buffer's first megabyte, the
entries of a file as the agenda and the clock table walk them (COMMENT and archived subtrees left
out), a CLOCK: line, where a logged line goes, and clocking in from any key.")

(defun org-internals-buffer (text)
  "A new buffer holding TEXT, not in Org mode, named for these tests."
  (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*org-internals*") :text text))

(defun org-internals-filler (octets)
  "Lines of text, no #+STARTUP: among them, OCTETS long or a line longer."
  (with-output-to-string (out)
    (loop for written from 0 below octets by 64
          do (format out "~63a~%" "# text, # and ### here, nothing to read"))))

(define-test (org-internals startup-lines-read)
  (flet ((options (text)
           (let ((buffer (org-internals-buffer text)))
             (unwind-protect (tuatara.defaults::org-startup-options buffer)
               (tuatara.buffer:kill-buffer buffer)))))
    ;; every #+STARTUP: line, in order, any case, as Org reads them all
    (is equal '("overview" "indent" "literallinks" "content")
        (options (format nil "#+TITLE: x~%#+STARTUP: overview~%* A~%  #+startup:  Indent   literallinks~%text~%#+STARTUP: content~%")))
    (is equal '() (options (format nil "* A~%text #+STARTUP: overview~%#+STARTUPS: content~%")))
    ;; past a large start of text, still in the first megabyte
    (is equal
        '("content")
        (options (concatenate 'string (org-internals-filler 600000) (format nil "#+STARTUP: content~%"))))
    ;; not past the first megabyte
    (is equal '("overview")
        (options (concatenate 'string (format nil "#+STARTUP: overview~%") (org-internals-filler (* 1100 1024))
                              (format nil "#+STARTUP: content~%")))))
  ;; read where the text is kept: a buffer of 3 MB, its lines copied out, not its text
  (let ((buffer (org-internals-buffer (concatenate 'string
                                                   (format nil "#+STARTUP: content~%")
                                                   (org-internals-filler (* 3 1024 1024))))))
    (unwind-protect
         (progn
           (is equal '("content") (tuatara.defaults::org-startup-options buffer))
           ;; the least of a few readings, other threads' work left out: a copy of the text is 3 MB or more each time
           (let ((consed (loop repeat 3
                               minimize (let ((before (bytes-consed)))
                                          (tuatara.defaults::org-startup-options buffer)
                                          (- (bytes-consed) before)))))
             (true (< consed (* 256 1024)) "consed ~:d octets" consed)))
      (tuatara.buffer:kill-buffer buffer)))
  ;; the last word of a kind says, as in Org: folding and the indented view
  (let ((tuatara-user:*org-startup-indented* nil))
    (dolist (case `((,(format nil "#+STARTUP: overview~%#+STARTUP: content~%* A~%** B~%") :contents nil)
                    (,(format nil "#+STARTUP: content overview indent~%* A~%** B~%") :overview t)
                    (,(format nil "#+STARTUP: noindent~%#+STARTUP: indent showall~%* A~%** B~%") nil t)))
      (destructuring-bind (text view indented) case
        (let ((buffer (org-internals-buffer text)))
          (unwind-protect
               (progn
                 (tuatara.modes:set-major-mode buffer 'tuatara.defaults::org-mode)
                 (is eq view (tuatara.buffer:buffer-local buffer 'tuatara.defaults::org-global-view) "~s" text)
                 (is eq indented (tuatara.defaults::org-indented-p buffer) "~s" text))
            (tuatara.buffer:kill-buffer buffer)))))))

(define-test (org-internals startup-folds-without-a-parse)
  ;; a file that opens folded is folded by its headlines' lines, not by a parse of all of it; each fold is where the
  ;; parse has the headline's text
  (flet ((folds (buffer)
           (let ((version (tuatara.buffer:buffer-version buffer)))
             (sort (loop for (from . to) in (tuatara.buffer:buffer-local buffer :folds)
                         collect (list (tuatara.text:anchor-position from version) (tuatara.text:anchor-position to version)))
                   #'< :key #'first)))
         (parsed (buffer contents-p)
           (let* ((parse (tuatara.defaults::org-parse-now buffer)) (tree (tuatara.defaults::org-parse-tree parse))
                  (text (tuatara.defaults::org-parse-text parse)))
             (loop for headline in (if contents-p
                                       (tuatara.defaults::org-headlines tree)
                                       (tuatara.defaults::org-child-headlines tree))
                   for range = (if contents-p
                                   (tuatara.defaults::org-section-range headline text)
                                   (tuatara.defaults::org-fold-range headline text))
                   when range collect (list (tuatara.defaults::org-parse-octet parse (car range))
                                            (tuatara.defaults::org-parse-octet parse (cdr range)))))))
    (dolist (text (list "* A~%one~%~%  ~%** B~%* C~%" "** A~%a~%*** B~%b~%** C~%* D~%d~%** E~%e" "~%above~%* A" ""
                        (substitute #\Page #\^ "* A~%one~%^~%  ^ ~%* B~%^~%** C~%x^~%^")
                        "* A~%#+begin_src c~%*b~%#+end_src~%*** Å~%åäö~%~%** C~%:LOGBOOK:~%:END:~%~%~%"))
      (loop for (contents-p crlf-p) in '((nil nil) (t nil) (nil t) (t t))
            for lines = (format nil "#+STARTUP: ~:[overview~;content~]~%~?" contents-p text '())
            for buffer = (org-internals-buffer (if crlf-p (cl-ppcre:regex-replace-all "\\n" lines (format nil "~c~%" #\Return)) lines))
            do (when crlf-p (setf (tuatara.buffer:buffer-line-ending buffer) :crlf))
               (unwind-protect
                    (let ((tuatara.defaults::*org-fold-metadata* nil))
                      (is = 0 (nth-value 1 (counting-calls (tuatara.defaults::org-parse-now)
                                             (tuatara.modes:set-major-mode buffer 'tuatara.defaults::org-mode))))
                      (is equal (parsed buffer contents-p) (folds buffer) "~s ~a ~a" text contents-p crlf-p))
                 (tuatara.buffer:kill-buffer buffer))))))

(define-test (org-internals items-set-in-and-out-in-step-with-the-list)
  ;; an item leaving a list under a headline that counts, all but its first set in, and every sub-item of one set out:
  ;; work that grows with the list, not with its square
  (labels ((shifting (text by moves-p)
             ;; a function working out the edits of moving the items MOVES-P is true of, given with the item above each
             (let* ((headline (first (tuatara.defaults::org-headlines (tuatara.defaults::org-parse text))))
                    (targets (make-hash-table :test 'eq))
                    (entries (tuatara.defaults::org-list-entries (tuatara.defaults::org-child-items headline))))
               (loop for (item . parent) in entries
                     for n from 0
                     when (funcall moves-p n parent) do (setf (gethash item targets) t))
               (lambda () (true (consp (tuatara.defaults::org-list-shift-edits text entries targets by))))))
           (flat (n)
             (shifting (format nil "* H [/]~%~{- [ ] item ~d~%~}" (loop for i below n collect i)) 1
                       (lambda (n parent) (declare (ignore parent)) (= n 1))))
           (all-but-first (n)
             (shifting (format nil "* H [/]~%~{- [ ] item ~d~%~}" (loop for i below n collect i)) 1
                       (lambda (n parent) (declare (ignore parent)) (plusp n))))
           (pairs (n)
             (shifting (format nil "* H [/]~%~{- [ ] item ~d~%  - [X] under~%~}" (loop for i below n collect i)) -1
                       (lambda (n parent) (declare (ignore n)) parent))))
    (dolist (work (list #'flat #'all-but-first #'pairs))
      (multiple-value-bind (in-step-p seconds) (time-in-step-p work 4000)
        (true in-step-p "~a: ~a" work seconds)))))

(defparameter *org-internals-clock-lines*
  ;; each line, then what Org 9.7.11 makes of it (batch Emacs, org-element and org-clock-sum):
  ;; a clock or not, its status, duration and timestamp, and the minutes the clock table counts
  `(("CLOCK: [2026-10-01 Thu 09:00]--[2026-10-01 Thu 10:00] =>  1:00"
     t "closed" "1:00" "[2026-10-01 Thu 09:00]--[2026-10-01 Thu 10:00]" 60)
    ("CLOCK: [2026-10-01 Thu 17:00]" t "running" nil "[2026-10-01 Thu 17:00]" 0)
    ("  CLOCK: [2026-10-01 Thu 17:10]--[2026-10-01 Thu 17:20]"
     t "running" nil "[2026-10-01 Thu 17:10]--[2026-10-01 Thu 17:20]" 10)
    ("CLOCK: => 0:07" t "closed" "0:07" nil 7)
    ("CLOCK:   [2026-10-01 Thu 16:00]---[2026-10-01 Thu 16:10] =>  0:10" nil nil nil nil 0)
    (,(format nil "CLOCK:~c[2026-10-01 Thu 11:00]--[2026-10-01 Thu 11:45]~c=>~c0:45  " #\Tab #\Tab #\Tab)
     t "running" nil "[2026-10-01 Thu 11:00]--[2026-10-01 Thu 11:45]" 45)
    ("clock: [2026-10-01 Thu 12:00]--[2026-10-01 Thu 12:30] =>  0:30"
     t "closed" "0:30" "[2026-10-01 Thu 12:00]--[2026-10-01 Thu 12:30]" 30)
    ("CLOCK: [2026-10-01 Thu 13:00]--[2026-10-01 Thu 13:20] => 0:20 late" nil nil nil nil 0)
    ("CLOCK:    [2026-10-01 Thu 14:00]--[2026-10-01 Thu 14:05]   =>    0:05"
     t "closed" "0:05" "[2026-10-01 Thu 14:00]--[2026-10-01 Thu 14:05]" 5)
    ("CLOCK:[2026-10-01 Thu 15:00]--[2026-10-01 Thu 15:30] =>  0:30" nil nil nil nil 0))
  "CLOCK: lines written well and oddly, and what Org reads of each.")

(define-modal-test (org-internals clock-lines-read-alike)
  (dolist (case *org-internals-clock-lines*)
    (destructuring-bind (line clock-p status duration value minutes) case
      (let* ((text (format nil "* Task~%~a~%" line))
             (tree (tuatara.defaults::org-parse text))
             (headline (first (tuatara.defaults::org-node-children tree)))
             (section (find 'tuatara.defaults::section
                            (tuatara.defaults::org-node-children headline)
                            :key #'tuatara.defaults::org-node-type))
             (node (first (tuatara.defaults::org-node-children section))))
        ;; the parse
        (is eq clock-p (eq (tuatara.defaults::org-node-type node) 'tuatara.defaults::clock) "a clock: ~s" line)
        (when clock-p
          (is string-equal status (symbol-name (tuatara.defaults::org-property node :status)) "status: ~s" line)
          (is equal duration (tuatara.defaults::org-property node :duration) "duration: ~s" line)
          (is equal value (tuatara.defaults::org-property node :value) "value: ~s" line))
        ;; the reader the rest use
        (multiple-value-bind (from to how-long) (tuatara.defaults::org-read-clock-line line)
          (is eq clock-p (and (or from how-long) t) "read: ~s" line)
          (is equal value (and from (if to (format nil "~a--~a" from to) from)) "read: ~s" line)
          (is equal duration how-long "read: ~s" line))
        ;; the clock table's minutes, as org-clock-sum counts them
        (let ((tuatara.defaults::*org-text* text))
          (is = minutes (tuatara.defaults::clocktable-minutes headline text nil nil) "minutes: ~s" line)))))
  ;; the agenda's log: a clock line written with CLOCK: and a space, how long and when it stopped when it says both,
  ;; and whether it is still open, no end written
  (let* ((text (format nil "* Task~%~{~a~%~}" (mapcar #'first *org-internals-clock-lines*)))
         (entry (first (tuatara.defaults::org-agenda-file-entries "/x/lines.org" text))))
    (is equal '((:clock "[2026-10-01 Thu 09:00]" "1:00" "10:00" nil)
                (:clock "[2026-10-01 Thu 17:00]" nil nil t)
                (:clock "[2026-10-01 Thu 17:10]" nil nil nil)
                (:clock "[2026-10-01 Thu 14:00]" "0:05" "14:05" nil))
        (tuatara.defaults::agenda-entry-logs entry)))
  ;; C-c C-c on a clock line with two times writes how long, the rest of the line as it was
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026)))
    (is string= (format nil "* T~%  CLOCK: [2026-10-01 Thu 17:10]--[2026-10-01 Thu 17:20] =>  0:10~%")
        (org-text-after "j C-c C-c" (format nil "* T~%  CLOCK: [2026-10-01 Thu 17:10]--[2026-10-01 Thu 17:20]~%")))
    (is string= (format nil "* T~%CLOCK:    [2026-10-01 Thu 14:00]--[2026-10-01 Thu 14:05] =>  0:05~%")
        (org-text-after "j C-c C-c"
                        (format nil "* T~%CLOCK:    [2026-10-01 Thu 14:00]--[2026-10-01 Thu 14:05]   =>    1:05~%")))))

(defparameter *org-internals-skipping*
  (format nil "#+FILETAGS: :f:~%* TODO Plain task :b:~%SCHEDULED: <2026-10-01 Thu>~%:LOGBOOK:~%CLOCK: [2026-10-01 Thu 09:00]--[2026-10-01 Thu 10:00] =>  1:00~%:END:~%** TODO Child with a tag twice :f:c:b:~%SCHEDULED: <2026-10-01 Thu>~%* COMMENT TODO Commented task~%SCHEDULED: <2026-10-01 Thu>~%CLOCK: [2026-10-01 Thu 11:00]--[2026-10-01 Thu 11:30] =>  0:30~%** TODO Under a commented one :b:~%DEADLINE: <2026-10-01 Thu>~%* TODO Archived task :ARCHIVE:~%SCHEDULED: <2026-10-01 Thu>~%CLOCK: [2026-10-01 Thu 13:00]--[2026-10-01 Thu 13:45] =>  0:45~%** TODO Under an archived one :b:~%<2026-10-01 Thu 15:00>~%* TODO After them~%<2026-10-01 Thu 16:00>~%CLOCK: [2026-10-01 Thu 17:00]--[2026-10-01 Thu 17:30] =>  0:30~%# CLOCK: [2026-10-01 Thu 19:00]--[2026-10-01 Thu 19:05] =>  0:05~%# a comment <2026-10-01 Thu 20:00>~%")
  "An agenda file with tasks under a COMMENT headline and an archived one, a tag given twice, and comment lines.")

(define-test (org-internals comment-and-archive-skipped-as-org-does)
  ;; Org 9.7.11's agenda (batch Emacs) on this file for Thursday 2026-10-01, 18:00: what is under
  ;; COMMENT or ARCHIVE left out, and a comment line's timestamp and clock; tags inherited first,
  ;; a tag given twice where it is given last; a file whose #+FILETAGS: has ARCHIVE left out whole
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "skip.org" dir)))
          (archived (namestring (merge-pathnames "archived.org" dir)))
          (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
          (today (tuatara.dates:day-number 2026 10 1)))
      (alexandria:write-string-into-file *org-internals-skipping* file :if-exists :supersede)
      (alexandria:write-string-into-file (format nil "#+FILETAGS: :ARCHIVE:~%* TODO In an archived file~%SCHEDULED: <2026-10-01 Thu>~%CLOCK: [2026-10-01 Thu 08:00]--[2026-10-01 Thu 08:30] =>  0:30~%")
                                         archived :if-exists :supersede)
      (flet ((rows (items)
               (mapcar (lambda (item) (let ((entry (tuatara.defaults::org-item-entry item)))
                                        (list (tuatara.defaults::org-item-type item)
                                              (tuatara.defaults::agenda-entry-title entry)
                                              (tuatara.defaults::agenda-entry-tags entry))))
                       items)))
        (let ((files (list file archived)))
          ;; the day's lines (Org calls a task scheduled for today at 18:00 past-scheduled, a matter of its own)
          (is equal '(("After them" ("f")) ("Plain task" ("f" "b")) ("Child with a tag twice" ("f" "c" "b")))
              (mapcar #'rest (rows (tuatara.defaults::org-agenda-day today :files files :log nil))))
          (is equal '(("clock" "Plain task" ("f" "b")) ("timestamp" "After them" ("f")) ("clock" "After them" ("f"))
                      ("scheduled" "Plain task" ("f" "b")) ("scheduled" "Child with a tag twice" ("f" "c" "b")))
              (rows (tuatara.defaults::org-agenda-day today :files files :log t)))
          (is equal
              '(("todo" "Plain task" ("f" "b"))
                ("todo" "Child with a tag twice" ("f" "c" "b"))
                ("todo" "After them" ("f")))
              (rows (tuatara.defaults::org-agenda-todo-list :files files)))
          (is equal '(("tagsmatch" "Plain task" ("f" "b")) ("tagsmatch" "Child with a tag twice" ("f" "c" "b")))
              (rows (tuatara.defaults::org-agenda-match "b" :files files)))
          (is equal '() (tuatara.defaults::org-agenda-entries archived))))))
  ;; the clock table reads them all, as Org's does (its oracle: test/org/dblock/skipping.org)
  (let* ((text *org-internals-skipping*)
         (rows (tuatara.defaults::clocktable-rows (tuatara.defaults::org-parse text) text "/x/skip.org" 3 nil nil)))
    (is equal '((1 "Plain task" 60 ("f" "b")) (1 "TODO Commented task" 30 ("f"))
                (1 "Archived task" 45 ("f" "ARCHIVE")) (1 "After them" 30 ("f")))
        (mapcar (lambda (row)
                  (list (tuatara.defaults::clocktable-entry-level row) (tuatara.defaults::clocktable-entry-title row)
                        (tuatara.defaults::clocktable-entry-minutes row)
                        (tuatara.defaults::clocktable-entry-tags row)))
                rows))))

(define-modal-test (org-internals logbook-lines-placed-alike)
  ;; clocking in, a note, a change of state and a reschedule logged in one place, as Org 9.7.11 logs them
  ;; (batch Emacs): at the top of the entry's :LOGBOOK: drawer wherever it stands in the entry's text
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
        ;; Org's own TODO and DONE, as Org logged these
        (tuatara-user:*org-standard-todo-keywords* '(("TODO") . ("DONE")))
        (tuatara.defaults::*org-log-into-drawer* t)
        (tuatara.defaults::*org-log-repeat* :time)
        (tuatara.defaults::*org-log-reschedule* :time)
        (tuatara-user:*org-read-date-popup-calendar* nil)
        (body (format nil "Body~%:LOGBOOK:~%- old~%:END:~%")))
    (flet ((after (keys text)
             (prog1 (org-text-after keys text) (setf tuatara.defaults::*org-clock* nil))))
      (is string= (format nil "* TODO Task~%Body~%:LOGBOOK:~%CLOCK: [2026-10-01 Thu 18:00]--[2026-10-01 Thu 18:00] =>  0:00~%- old~%:END:~%More~%")
          (after "C-c C-x I C-c C-x O" (format nil "* TODO Task~%~aMore~%" body)))
      (is string= (format nil "* TODO Task~%Body~%:LOGBOOK:~%- Note taken on [2026-10-01 Thu 18:00] \\\\~%  hi~%- old~%:END:~%More~%")
          (after "C-c C-z h i RET" (format nil "* TODO Task~%~aMore~%" body)))
      (is string= (format nil "* TODO Task~%SCHEDULED: <2026-10-05 Mon +1w>~%:PROPERTIES:~%:LAST_REPEAT: [2026-10-01 Thu 18:00]~%:END:~%Body~%:LOGBOOK:~%- State \"DONE\"       from \"TODO\"       [2026-10-01 Thu 18:00]~%- old~%:END:~%")
          (after "C-c C-t" (format nil "* TODO Task~%SCHEDULED: <2026-09-28 Mon +1w>~%~a" body)))
      (is string= (format nil "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%Body~%:LOGBOOK:~%- Rescheduled from \"[2026-09-28 Mon]\" on [2026-10-01 Thu 18:00]~%- old~%:END:~%")
          (after "C-c C-s 2 0 2 6 - 1 0 - 0 5 RET RET"
                 (format nil "* TODO Task~%SCHEDULED: <2026-09-28 Mon>~%~a" body)))
      ;; none yet: one made after the planning line and properties, before another drawer
      (is string= (format nil "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%:PROPERTIES:~%:ID: x~%:END:~%:LOGBOOK:~%CLOCK: [2026-10-01 Thu 18:00]--[2026-10-01 Thu 18:00] =>  0:00~%:END:~%:NOTES:~%x~%:END:~%")
          (after "C-c C-x I C-c C-x O"
                 (format nil
                         "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%:PROPERTIES:~%:ID: x~%:END:~%:NOTES:~%x~%:END:~%")))
      (is string= (format nil "* TODO Task~%:LOGBOOK:~%- Note taken on [2026-10-01 Thu 18:00] \\\\~%  hi~%:END:~%:NOTES:~%x~%:END:~%")
          (after "C-c C-z h i RET" (format nil "* TODO Task~%:NOTES:~%x~%:END:~%")))
      ;; a note with no drawer goes right after the planning line, a drawer there left alone
      (let ((tuatara.defaults::*org-log-into-drawer* nil))
        (is string= (format nil "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%- Note taken on [2026-10-01 Thu 18:00] \\\\~%  hi~%:LOGBOOK:~%- old~%:END:~%Body~%")
            (after "C-c C-z h i RET"
                   (format nil "* TODO Task~%SCHEDULED: <2026-10-05 Mon>~%:LOGBOOK:~%- old~%:END:~%Body~%"))))
      ;; a list item with a checkbox: its own drawer under it, each line on top
      (is string= (format nil "* Errands~%- [X] call Anna~%  :LOGBOOK:~%  - State \"DONE\"       from \"TODO\"       [2026-10-01 Thu 18:00]~%  - Note taken on [2026-10-01 Thu 18:00] \\\\~%    hi~%  CLOCK: [2026-10-01 Thu 18:00]--[2026-10-01 Thu 18:00] =>  0:00~%  :END:~%- [ ] buy milk~%")
          (after "j C-c C-x I C-c C-x O C-c C-z h i RET C-c C-t"
                 (format nil "* Errands~%- [ ] call Anna~%- [ ] buy milk~%"))))))

(define-modal-test (org-internals clock-in-alike-from-every-key)
  ;; C-c C-x I in the file and on the agenda's line: the same line in the same place, a task's or a checkbox item's
  (with-test-directory (dir)
    (let* ((file (merge-pathnames "work.org" dir))
           (tuatara.defaults::*org-agenda-files* (list (namestring file)))
           (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026)))
      (flet ((fresh (text)
               (dolist (name '("work.org" "*Org Agenda*"))
                 (let ((b (tuatara.buffer:find-buffer name)))
                   (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b))))
               (setf tuatara.defaults::*org-clock* nil)
               (alexandria:write-string-into-file text file :if-exists :supersede))
             (from-agenda ()
               (run-keys "SPC a a t C-c I" :width 100 :height 20)
               (prog1 (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "work.org"))
                 (setf tuatara.defaults::*org-clock* nil)))
             (in-file (keys text)
               (prog1 (org-text-after keys text) (setf tuatara.defaults::*org-clock* nil))))
        (let ((task (format nil "* TODO Write~%SCHEDULED: <2026-10-01 Thu>~%:PROPERTIES:~%:ID: w~%:END:~%Body~%")))
          (fresh task)
          (let ((agenda (from-agenda)))
            (is string= (format nil "* TODO Write~%SCHEDULED: <2026-10-01 Thu>~%:PROPERTIES:~%:ID: w~%:END:~%:LOGBOOK:~%CLOCK: [2026-10-01 Thu 18:00]~%:END:~%Body~%")
                agenda)
            (is string= agenda (in-file "C-c C-x I" task))))
        (let ((items (format nil "* Errands~%- [ ] call Anna~%")))
          (fresh items)
          (let ((agenda (from-agenda)))
            (is string= (format nil "* Errands~%- [ ] call Anna~%  :LOGBOOK:~%  CLOCK: [2026-10-01 Thu 18:00]~%  :END:~%") agenda)
            (is string= agenda (in-file "j C-c C-x I" items))))
        (fresh "")))))

(define-test (org-internals links-shown-as-labels)
  ;; a link with a label shows its label, one without its target, escapes taken off, wherever a note's text is shown
  ;; plain
  (let ((labelled "Read [[a\\]b][x]] first") (bare "Read [[target]] first") (escaped "Read [[a\\]b]] first"))
    (is string= "Read x first" (tuatara.defaults::org-links-as-labels labelled))
    (is string= "Read target first" (tuatara.defaults::org-links-as-labels bare))
    (is string= "Read a]b first" (tuatara.defaults::org-links-as-labels escaped))
    ;; a table's field takes the columns of what it shows
    (let ((tuatara.defaults::*org-link-descriptive* t))
      (is = 12 (tuatara.defaults::org-string-columns labelled))
      (is = 17 (tuatara.defaults::org-string-columns bare))
      (is = 14 (tuatara.defaults::org-string-columns escaped)))
    ;; a clock table's row and its sorting
    (true (search "][Read x first]]" (tuatara.defaults::clocktable-headline labelled t nil)))
    (true (search "][Read target first]]" (tuatara.defaults::clocktable-headline bare t nil)))
    (is string= "read a]b first" (tuatara.defaults::clocktable-sort-key escaped #\a))
    ;; the enhanced export's measure of a table's cell
    (is string= "Read x first" (tuatara.defaults::org-export-visible-text labelled))
    (is string= "Read target first" (tuatara.defaults::org-export-visible-text bare))
    ;; a table of contents
    (let ((lines (mapcar #'first (tuatara.defaults::toc-entries
                                  (format nil "* Contents :TOC:~%* ~a~%* ~a~%" labelled bare)))))
      (true (find-if (lambda (line) (search "Read x first]]" line)) lines))
      (true (find-if (lambda (line) (search "Read target first]]" line)) lines)))))

(define-test (org-internals statistics-cookies-left-out)
  ;; a heading's [2/3] or [50%] is left out of a link to it, its label and a table of contents alike
  (is string= "Task done" (tuatara.defaults::org-link-search-words "Task [2/3] done"))
  (is string= "[[*Task done][Task done]]" (tuatara.defaults::clocktable-headline "Task [2/3]  done" t nil))
  (true (find-if (lambda (line) (search "][Task]]" line))
                 (mapcar #'first (tuatara.defaults::toc-entries (format nil "* Contents :TOC:~%* Task [50%]~%"))))))

(define-test (org-internals plain-text-of-a-cell)
  ;; links as labels, the marks of emphasis off, a lone + or * kept
  (is string= "bold and it y z" (tuatara.defaults::org-plain-text "*bold* and /it/ [[x][y]] [[z]]"))
  (is string= "a + b * c" (tuatara.defaults::org-export-visible-text "a + b * c"))
  (is string= "zeta" (tuatara.defaults::clocktable-sort-key "=Zeta=" #\a)))

(define-test (org-internals keyword-lines-in-blocks-passed-over)
  ;; a #+TODO: or #+STARTUP: line shown in a block, as an example, sets nothing; one after the block does
  (let ((example (format nil "#+begin_example~%#+TODO: A | B~%#+STARTUP: content~%#+end_example~%")))
    (is equal tuatara.defaults::*org-standard-todo-keywords* (tuatara.defaults::org-todo-keywords-of example))
    (is equal '(("NEXT") . ("DONE"))
        (tuatara.defaults::org-todo-keywords-of (format nil "~a#+todo: NEXT | DONE~%" example)))
    (is string= "x" (tuatara.defaults::org-file-keyword (format nil "~a#+FILETAGS:  x ~%" example) "filetags"))
    (let ((buffer (org-internals-buffer (format nil "~a#+STARTUP: overview~%" example))))
      (unwind-protect (is equal '("overview") (tuatara.defaults::org-startup-options buffer))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (org-internals plain-text-of-a-long-cell)
  ;; marks and links that never close cost no more than the cell's length; they still come off as before
  (dolist (unit '("*a " "[[x][a "))
    (let ((cell (with-output-to-string (out) (dotimes (i (floor 200000 (length unit))) (write-string unit out)))))
      (multiple-value-bind (plain ended) (within-seconds 2 (lambda () (tuatara.defaults::org-plain-text cell)))
        (true ended)
        (is string= cell plain))))
  (is string= "y and z b" (tuatara.defaults::org-plain-text "[[x][y]] and [[z]] [[a][b]]"))
  (is string= "a b *c d" (tuatara.defaults::org-plain-text "*a* /b/ *c d"))
  (is string= "*a*" (tuatara.defaults::org-plain-text "**a**"))
  (is string= "x*y* *a" (tuatara.defaults::org-plain-text "x*y* *a"))
  (is string= (format nil "*a~%b*") (tuatara.defaults::org-plain-text (format nil "*a~%b*"))))

(define-test (org-internals dynamic-blocks-as-parsed)
  ;; what the parse calls a dynamic block is what updating the blocks finds: no blank needed after
  ;; #+BEGIN:, #+END with or without its colon, a line with more after #+END: no end
  (flet ((found (text)
           (mapcar (lambda (block) (list (fourth block) (fifth block)))
                   (tuatara.defaults::dblock-blocks (tuatara.defaults::org-parse text) text)))
         (parsed (text)
           (and (tuatara.defaults::org-find-in-tree (tuatara.defaults::org-parse text)
                                                    (lambda (n)
                                                      (eq (tuatara.defaults::org-node-type n)
                                                          'tuatara.defaults::dynamic-block)))
                t)))
    (let ((text (format nil "#+BEGIN:clocktable :scope file  ~%old~%#+END~%after~%")))
      (is equal '(("clocktable" ":scope file")) (found text))
      (true (parsed text)))
    (let ((text (format nil "#+BEGIN: clocktable~%old~%#+END: later~%")))
      (is equal '() (found text))
      (false (parsed text)))
    (let ((text (format nil "#+begin: columnview :id local~%#+end:~%")))
      (is equal '(("columnview" ":id local")) (found text))
      (true (parsed text)))))

(define-test (org-internals planning-ranges-read-alike)
  ;; a SCHEDULED range is read whole by the parse, the agenda and scheduling alike
  (let* ((range "<2026-10-01 Thu>--<2026-10-03 Sat>")
         (line (format nil "SCHEDULED: ~a DEADLINE: <2026-10-05 Mon>" range))
         (text (format nil "* TODO Task~%~a~%" line)))
    (is equal `(("SCHEDULED" . ,range) ("DEADLINE" . "<2026-10-05 Mon>")) (tuatara.defaults::org-planning-tokens line))
    (let ((planning (tuatara.defaults::org-find-in-tree (tuatara.defaults::org-parse text)
                                                        (lambda (n)
                                                          (eq (tuatara.defaults::org-node-type n)
                                                              'tuatara.defaults::planning)))))
      (is string= range (tuatara.defaults::org-property planning :scheduled)))
    (with-test-directory (dir)
      (let ((file (namestring (merge-pathnames "plan.org" dir))))
        (alexandria:write-string-into-file text file :if-exists :supersede)
        (is string= range
            (tuatara.defaults::agenda-entry-scheduled (first (tuatara.defaults::org-agenda-entries file))))))))

(define-test (org-internals tree-walk-takes-titles)
  ;; every node is visited, a headline's title too: a <<target>> in a heading is found
  (let* ((text (format nil "* A heading <<here>>~%#+NAME: one~%#+begin_src sh~%echo~%#+end_src~%** B~%#+begin_src python~%x~%#+end_src~%"))
         (tree (tuatara.defaults::org-parse text)))
    (true (tuatara.defaults::org-find-in-tree tree
                                              (lambda (n)
                                                (and (eq (tuatara.defaults::org-node-type n) 'tuatara.defaults::target)
                                                      (equal (tuatara.defaults::org-property n :value) "here")))))
    (is equal '("python" "sh") (sort (copy-list (tuatara.defaults::org-src-language-names tree)) #'string<))
    (true (gethash "one" (tuatara.defaults::org-named-blocks tree)))
    (is equal "B"
        (let ((seen '()))
          (tuatara.defaults::org-walk-tree tree
                                           (lambda (n)
                                             (when (eq (tuatara.defaults::org-node-type n) 'tuatara.defaults::headline)
                                               (push (tuatara.defaults::org-property n :raw-value) seen))))
          (first seen)))))

(define-test (org-internals imported-tables-alike)
  ;; a table read from LaTeX is written as one read from a Word document: |- under the first row,
  ;; a | in a cell \vert{}
  (let* ((latex (format nil "\\begin{tabular}{ll}~%a & b|c \\\\~%\\hline~%d & e \\\\~%\\end{tabular}~%"))
         (tuatara.defaults::*latex-org-text* latex)
         (expected (format nil "| a | b\\vert{}c |~%|-~%| d | e |")))
    (is string= expected (tuatara.defaults::latex-org-note-text 0 (length latex)))
    (is string= (format nil "~a~2%" expected)
        (with-output-to-string (out) (tuatara.defaults::org-write-table-rows '(("a" "b|c") ("d" "e")) out)))
    (is string= (format nil "  | a |~%  | b |~2%")
        (with-output-to-string (out) (tuatara.defaults::org-write-table-rows '(("a") ("b")) out :indent "  " :rule nil)))))

(define-test (org-internals macro-definitions-one-way)
  ;; a macro's last #+MACRO: line is the one, its setup files' read too, for the export, the list
  ;; of macros to wrap text in, and the check for names only the enhanced export knows
  (is string= "two" (cdr (assoc "m" (let ((tuatara.defaults::*org-export* (tuatara.defaults::make-org-export "" nil nil)))
                                       (setf (tuatara.defaults::org-export-keywords tuatara.defaults::*org-export*)
                                             '(("MACRO" . "m one") ("MACRO" . "M  two")))
                                       (tuatara.defaults::org-macro-definitions))
                                :test #'string-equal)))
  (true (search "Say two."
                (org-latex-of (format nil "#+MACRO: m one~%#+MACRO: m two~%Say {{{m}}}.~%"))))
  (let ((b (tuatara.buffer:make-buffer "*macros*" :text (format nil "#+macro: who first~%#+macro: who second~%"))))
    (unwind-protect
         (let ((who (find "who"
                          (tuatara.export::org-macro-choices b)
                          :key #'tuatara.command:candidate-string
                          :test #'string=)))
           (is string= "declared: second" (tuatara.command:candidate-annotation who))
           ;; a call is taken away by org-macro-unwrap, not by a choice
           (false (find "none" (tuatara.export::org-macro-choices b)
                        :key #'tuatara.command:candidate-string :test #'string=)))
      (tuatara.buffer:kill-buffer b)))
  (with-test-directory (dir)
    (alexandria:write-string-into-file (format nil "#+MACRO: R [$1]~%")
                                       (merge-pathnames "setup.org" dir)
                                       :if-exists :supersede)
    (let ((directory (tuatara.io:parent-path (namestring (merge-pathnames "note.org" dir)))))
      (is eq nil (tuatara.export::only-enhanced-macro (format nil "#+SETUPFILE: setup.org~%See {{{R(x)}}}.~%")
                                                      directory))
      (is string= "R" (tuatara.export::only-enhanced-macro (format nil "See {{{R(x)}}}.~%") directory)))))

(define-test (org-internals property-additions)
  ;; NAME replaces, NAME+ adds, from the file's #+PROPERTY: lines down through the headlines
  (let* ((text (format nil "#+PROPERTY: header-args :a 1~%#+PROPERTY: header-args+ :b 2~%* H~%:PROPERTIES:~%:header-args+: :c 3~%:END:~%** I~%:PROPERTIES:~%:header-args: :d 4~%:END:~%text~%"))
         (tree (tuatara.defaults::org-parse text)))
    (is string= ":a 1 :b 2" (tuatara.defaults::org-file-properties tree "header-args"))
    (flet ((at (title)
             (tuatara.defaults::org-find-in-tree tree
                                                 (lambda (n)
                                                   (and (eq (tuatara.defaults::org-node-type n)
                                                            'tuatara.defaults::headline)
                                                         (equal (tuatara.defaults::org-property n
                                                                                                :raw-value) title))))))
      (is string= ":a 1 :b 2 :c 3" (tuatara.defaults::org-inherited-property tree (first (tuatara.defaults::org-node-children (at "H"))) "header-args"))
      (is string= ":d 4" (tuatara.defaults::org-inherited-property tree (first (tuatara.defaults::org-node-children (at "I"))) "header-args")))))

(define-test (org-internals siblings-of-a-headline)
  ;; the headlines beside one, under the same parent
  (let* ((tree (tuatara.defaults::org-parse (format nil "* A~%** A1~%text~%** A2~%* B~%")))
         (a1 (tuatara.defaults::org-find-in-tree tree (lambda (n) (equal (tuatara.defaults::org-property n :raw-value) "A1"))))
         (a (tuatara.defaults::org-node-parent a1)))
    (flet ((titles (headlines) (mapcar (lambda (h) (tuatara.defaults::org-property h :raw-value)) headlines)))
      (is equal '("A1" "A2") (titles (tuatara.defaults::org-siblings a1 tree)))
      (is equal '("A" "B") (titles (tuatara.defaults::org-siblings a tree))))))

(define-test (org-internals warning-delay-is-no-range)
  ;; a deadline's warning written --2d leaves the timestamp one; two dates joined by -- make a range
  (flet ((types (text)
           (let ((found '()))
             (tuatara.defaults::org-walk-tree (tuatara.defaults::org-parse text)
                                              (lambda (n)
                                                (when (eq (tuatara.defaults::org-node-type n)
                                                          'tuatara.defaults::timestamp)
                                                  (push (tuatara.defaults::org-property n :type) found))))
             (nreverse found))))
    (is equal '(tuatara.defaults::active) (types (format nil "Due <2026-10-01 Thu --2d> then.~%")))
    (is equal '(tuatara.defaults::inactive) (types (format nil "Was [2026-10-01 Thu --2d] then.~%")))
    (is equal '(tuatara.defaults::active-range) (types (format nil "From <2026-10-01 Thu>--<2026-10-03 Sat>.~%")))
    (is equal '(tuatara.defaults::inactive-range) (types (format nil "From [2026-10-01 Thu]--[2026-10-03 Sat].~%")))
    (is equal '(tuatara.defaults::active-range) (types (format nil "At <2026-10-01 Thu 09:00-10:00>.~%")))))

(define-test (org-internals returns-counted-across-chunk-edge)
  ;; a carriage return ending one megabyte of the text, its newline beginning the next: the returns after it where the
  ;; stripped text has them
  (let ((text (concatenate 'string
                           (make-string 1048575 :initial-element #\a)
                           (format nil "~C~%b~C~%c~C~%" #\Return #\Return #\Return))))
    (is equalp (nth-value 1 (tuatara.defaults::org-strip-returns text))
        (tuatara.defaults::org-returns-in-rope (tuatara.text:string->rope text)))))

(defun org-internals-headline-count (buffer)
  "How many headlines BUFFER's parts begin with."
  (let ((parts (tuatara.defaults::org-buffer-parts buffer)))
    (loop for i below (tuatara.defaults::org-parts-count parts)
          count (plusp (tuatara.defaults::org-part-level (tuatara.defaults::org-part-at parts i))))))

(define-test (org-internals headline-index-costs-no-copy)
  ;; where the headlines begin, found by reading the text a window at a time: no copy of it, however long it is
  (flet ((consed (octets)
           (let ((buffer (org-internals-buffer (concatenate 'string
                                                            (format nil "* A~%")
                                                            (org-internals-filler octets)
                                                            (format nil "* B~%")))))
             (unwind-protect
                  (progn
                    (is = 2 (org-internals-headline-count buffer))
                    (tuatara.bench::least-garbage
                     (lambda ()
                       (setf (tuatara.buffer:buffer-local buffer 'tuatara.defaults::org-parts) nil)
                       (tuatara.defaults::org-buffer-parts buffer))))
               (tuatara.buffer:kill-buffer buffer)))))
    ;; for each megabyte more of text: a copy was a megabyte, none now
    (let ((per-megabyte (/ (- (consed (* 4 1024 1024)) (consed (* 1024 1024))) 3)))
      (true (< per-megabyte (* 16 1024)) "~:d octets for each megabyte" per-megabyte))))

(define-test (org-internals bullets-look-only-at-shown-headlines)
  ;; the signs of the headlines in sight: found by halves, not by walking every headline of the file for each window
  ;; drawn
  (flet ((seconds (headlines)
           (let ((buffer (org-internals-buffer (with-output-to-string (s)
                                                 (dotimes (i headlines) (format s "* h~d~%" i))))))
             (unwind-protect
                  (progn (is = headlines (org-internals-headline-count buffer))
                         (is = 4 (length (tuatara.defaults::org-headline-signs buffer 0 20)))
                         (loop repeat 3
                               minimize (let ((start (thread-cpu-time)))
                                          (loop repeat 1000 do (tuatara.defaults::org-headline-signs buffer 0 20))
                                          (/ (- (thread-cpu-time) start) internal-time-units-per-second))))
               (tuatara.buffer:kill-buffer buffer)))))
    ;; for each thousand headlines more, the time of one call: microseconds when every headline was looked at
    (let ((per-thousand (/ (- (seconds 200000) (seconds 20000)) 1000 180)))
      (true (< per-thousand 5/10000000) "~,3f µs for each thousand headlines" (* per-thousand 1000000)))))

(define-test (org-internals line-head-cut-between-characters)
  ;; the start of a long line read to its limit, cut before a character the limit falls in; a short line whole
  (let ((buffer (org-internals-buffer (concatenate 'string "a"
                                                   (make-string 600 :initial-element #\é)
                                                   (string #\Newline) "- [ ] x"))))
    (unwind-protect
         (let ((head (tuatara.defaults::buffer-line-head buffer 0)))
           (is = 256 (length head))
           (true (tuatara.defaults::org-checkbox-line-p (tuatara.defaults::buffer-line-head buffer 1205)))
           (false (tuatara.defaults::org-checkbox-line-p head)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals heads-of-long-lines-cut-between-characters)
  ;; TAB under a long line of two-octet letters, the formulas' preamble and a LaTeX preamble cut inside a character,
  ;; and a #! line read for its language: each read up to the character the limit falls in
  (let* ((line (concatenate 'string "E" (make-string 400 :initial-element #\å)))
         (buffer (org-internals-buffer (format nil "* H~%~a~%- item~%" line)))
         (item (- (tuatara.buffer:buffer-size buffer) 7)))
    (unwind-protect
         (progn
           (false (tuatara.defaults::org-line-in-drawer-p buffer item))
           (false (tuatara.defaults::org-line-folds-p buffer 4))
           (let ((tuatara.defaults::*org-formula-header-reach* 100))
             (true (stringp (tuatara.defaults::org-formula-preamble buffer))))
           (let ((tuatara.defaults::*latex-environment-reach* 100))
             (true (tuatara.defaults::latex-preamble buffer))))
      (tuatara.buffer:kill-buffer buffer)))
  (let ((rope (tuatara.text:make-rope (concatenate 'string "a" (make-string 200 :initial-element #\é)))))
    (is = 128 (length (tuatara.syntax::injection-name-text rope 0 401)))))

(define-test (org-internals object-candidates-found-without-patterns-at-words)
  ;; prose of words that begin no object: no pattern tried at each word, the characters looked at alone (the part
  ;; typed in is looked through so at every key)
  (let ((text (coerce (with-output-to-string (s)
                        (loop repeat 2000 do (write-string "some hands find simple clear sentences in the files " s)))
                      'simple-string)))
    (let ((tuatara.defaults::*org-text* text))
      (false (tuatara.defaults::org-object-candidate 0 (length text)))
      (let ((seconds (least-seconds (lambda () (tuatara.defaults::org-object-candidate 0 (length text))))))
        (true (< seconds 3/1000) "~,4f s for 104 kB" seconds)))))

(define-test (org-internals cookie-shares-rounded-down)
  ;; a share is rounded down, as Org writes it: 2 of 3 is 66%, and 100% only once every box is ticked
  (is string= "[66%]" (tuatara.defaults::org-cookie-text "[%]" 2 3))
  (is string= "[87%]" (tuatara.defaults::org-cookie-text "[%]" 7 8))
  (is string= "[99%]" (tuatara.defaults::org-cookie-text "[%]" 199 200))
  (is string= "[100%]" (tuatara.defaults::org-cookie-text "[%]" 3 3))
  (is string= "[0%]" (tuatara.defaults::org-cookie-text "[%]" 0 0)))

(define-test (org-internals clock-mode-line-made-once-a-minute)
  ;; the clock's text on the mode line made again when its minute changes, not at each frame
  (let ((tuatara.defaults::*org-clock* (tuatara.defaults::make-org-clock :started 0 :task "Task"))
        (tuatara.defaults::*org-now* 600))
    (let ((shown (tuatara.defaults::org-clock-mode-line nil nil)))
      (is string= "[0:10] (Task)" (first shown))
      (is eq shown (tuatara.defaults::org-clock-mode-line nil nil))
      (is string= "[0:10] (Task)" (tuatara.defaults::org-clock-title nil))
      (let ((tuatara.defaults::*org-now* 660))
        (is string= "[0:11] (Task)" (first (tuatara.defaults::org-clock-mode-line nil nil)))))))

(define-test (org-internals folding-reads-lines-as-the-parser-does)
  ;; a row of stars and stars before a tab are no headlines to TAB either; a drawer's end looked for within a bound
  (let ((rope (tuatara.text:make-rope (format nil "*****~%*~cnot a headline~%* A headline~%" #\Tab))))
    (false (tuatara.defaults::org-stars rope 0))
    (false (tuatara.defaults::org-stars rope 6))
    (is = 1 (tuatara.defaults::org-stars rope (+ 6 17))))
  (let ((buffer (org-internals-buffer (format nil ":note:~%~{~a~%~}" (make-list 30 :initial-element "x")))))
    (unwind-protect
         (let ((tuatara.defaults::*org-drawer-most-lines* 10))
           (multiple-value-bind (range stop) (tuatara.defaults::org-drawer-range buffer 0)
             (false range)
             (is = 27 stop)))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals export-keyword-answers-made-once)
  ;; the tags an export leaves out and its quotation marks worked out once for its keywords, again when they change
  (let ((tuatara.defaults::*org-export* (tuatara.defaults::make-org-export "" nil nil)))
    (setf (tuatara.defaults::org-export-keywords tuatara.defaults::*org-export*)
          (list (cons "EXCLUDE_TAGS" "secret") (cons "LANGUAGE" "sv")))
    (multiple-value-bind (tags calls) (counting-calls (tuatara.defaults::org-export-tag-list)
                                        (tuatara.defaults::org-export-excluded-tags)
                                        (tuatara.defaults::org-export-excluded-tags))
      (is equal '("secret") tags)
      (is = 1 calls))
    (multiple-value-bind (marks calls) (counting-calls (tuatara.defaults::export-language-code)
                                         (tuatara.defaults::export-quote-marks)
                                         (tuatara.defaults::export-quote-marks))
      (true marks)
      (is = 1 calls))
    (setf (tuatara.defaults::org-export-keywords tuatara.defaults::*org-export*) (list (cons "EXCLUDE_TAGS" "private")))
    (is equal '("private") (tuatara.defaults::org-export-excluded-tags))))

(define-test (org-internals bracket-typed-in-a-long-line-copies-none-of-it)
  ;; a [ typed far into a long line of an Org buffer is told from the line's sizes, nothing of it copied
  (let ((buffer (org-internals-buffer (format nil "~a~%" (make-string 100000 :initial-element #\x)))))
    (unwind-protect
         (let ((tuatara.defaults::*current-buffer* buffer))
           (tuatara.modes:set-major-mode buffer 'tuatara.defaults::org-mode)
           (setf (tuatara.buffer:buffer-point buffer) 50000)
           (is = 0 (nth-value 1 (counting-calls (tuatara.buffer:buffer-string)
                                  (tuatara.defaults::org-checkbox-typed buffer #\[)))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals font-asked-matched-whole)
  ;; fontconfig answering with a font whose name begins with the one asked for: taken as not installed
  (counting-calls (tuatara.defaults::fontconfig-match :stub "Noto Sans Mono|en|20-7e")
    (false (tuatara.defaults::font-characters "Noto Sans")))
  (counting-calls (tuatara.defaults::fontconfig-match :stub "Noto Sans|en|20-7e")
    (is equalp #((#x20 . #x7e)) (tuatara.defaults::font-characters "Noto Sans"))))

(define-test (org-internals picture-resized-only-in-org-buffers)
  ;; asked in a buffer not in Org mode, the picture command says so before reading the buffer as Org
  (is = 0 (nth-value 1 (counting-calls (tuatara.defaults::org-buffer-parts)
                         (run-keys "M-x o r g - r e s i z e - p i c t u r e RET"
                                   :text (format nil "[[file:a.png]]~%") :width 80 :height 10)))))

(define-test (org-internals unclosed-openings-parsed-in-a-line-each)
  ;; drawers, blocks and environments never closed, and \( or @@ never closed in a paragraph: each line looked at a few
  ;; times, not to the end again for each
  (flet ((per-line (line)
           (flet ((seconds (lines)
                    (let ((text (with-output-to-string (s) (dotimes (i lines) (write-line line s)))))
                      (loop repeat 2
                            minimize (let ((start (thread-cpu-time)))
                                       (tuatara.defaults::org-parse text)
                                       (/ (- (thread-cpu-time) start) internal-time-units-per-second))))))
             (/ (- (seconds 8000) (seconds 2000)) 6000))))
    (dolist (line '(":a:" "#+BEGIN_X" "\\begin{x}" "- item" "word \\( and @@b:x and [[a][b" "word {{{r(a and {{{n(b"))
      (let ((seconds (per-line line)))
        ;; a line: microseconds; looking to the end again for each was milliseconds
        (true (< seconds 1/10000) "~a: ~,1f µs a line" line (* seconds 1000000))))))

(define-test (org-internals macro-calls-closed-at-the-first-closer)
  ;; a call's arguments end at the first )}}} after its (, over lines too; the
  ;; calls after it are found from there
  (flet ((calls (text)
           (let ((calls '()))
             (tuatara.defaults::org-walk-tree
              (tuatara.defaults::org-parse text)
              (lambda (node)
                (when (eq (tuatara.defaults::org-node-type node) 'tuatara.defaults::macro)
                  (push (list (tuatara.defaults::org-property node :key) (tuatara.defaults::org-property node :args))
                        calls))))
             (nreverse calls))))
    (is equal '(("a" ("x {{{b(y")) ("c" ("z" "w"))) (calls "{{{a(x {{{b(y)}}} {{{c(z, w)}}}"))
    (is equal `(("n" nil) ("r" ("")) ("p" ("one" ,(format nil "~%two"))))
        (calls (format nil "{{{n}}} {{{r()}}} {{{p(one,~%two)}}}")))
    (is equal '() (calls "{{{r( and {{{n( never closed"))))

(define-test (org-internals drawers-folded-in-a-pass)
  ;; a section of lines like drawers, none ended: each line looked at once, not to the section's end again for each
  (flet ((seconds (lines)
           (let ((buffer (org-internals-buffer (with-output-to-string (s)
                                                 (format s "* A~%:LOGBOOK:~%CLOCK: x~%:END:~%")
                                                 (dotimes (i lines) (format s ":a~d:~%" i))
                                                 (format s "* B~%")))))
             (unwind-protect
                  (let ((start (thread-cpu-time)))
                    (tuatara.defaults::org-fold-drawers-in buffer 0 (tuatara.buffer:buffer-size buffer))
                    (prog1 (/ (- (thread-cpu-time) start) internal-time-units-per-second)
                      ;; the drawer that is ended is folded
                      (is = 1 (length (tuatara.display:buffer-folds buffer)))))
               (tuatara.buffer:kill-buffer buffer)))))
    (let ((per-line (/ (- (seconds 8000) (seconds 2000)) 6000)))
      (true (< per-line 1/20000) "~,1f µs a line" (* per-line 1000000)))))

(define-test (org-internals dynamic-block-found-in-the-parse)
  ;; the block point is in found in the parse: in place, a #+BEGIN: line inside a source block none, no line copied for
  ;; it
  (let* ((text (format nil "* A~%#+BEGIN: clocktable :maxlevel 2~%| x |~%#+END:~%#+begin_src org~%#+BEGIN: clocktable~%#+END:~%#+end_src~%"))
         (tree (tuatara.defaults::org-parse text)))
    (is equal (list 4 36 42 "clocktable" ":maxlevel 2") (tuatara.defaults::dblock-at tree text 10))
    (is equal (tuatara.defaults::dblock-at tree text 10) (tuatara.defaults::dblock-at tree text 47))
    (false (tuatara.defaults::dblock-at tree text 2))
    (false (tuatara.defaults::dblock-at tree text (search (format nil "#+BEGIN: clocktable~%") text)))
    (is = 1 (length (tuatara.defaults::dblock-blocks tree text))))
  (flet ((consed (lines)
           (let* ((text (concatenate 'string
                                     (format nil "#+BEGIN: clocktable~%#+END:~%")
                                     (org-internals-filler (* lines 64))))
                  (tree (tuatara.defaults::org-parse text)))
             (loop repeat 3
                   minimize (let ((before (bytes-consed)))
                              (tuatara.defaults::dblock-at tree text 3)
                              (- (bytes-consed) before))))))
    ;; for each line more of the note: a copy of it, with the lines split again, before
    (let ((per-line (/ (- (consed 40000) (consed 10000)) 30000)))
      (true (< per-line 1) "~,1f octets a line" per-line))))

(define-test (org-internals top-level-found-by-halves)
  ;; in a flat note of many headlines, what is in sight is found by halves: the node at a place, the hidden parts of
  ;; links, alike to before
  (flet ((note (headlines)
           (with-output-to-string (s)
             (dotimes (i headlines) (format s "* h~d~%" i))
             (format s "* See [[x][y]] here~%"))))
    (let* ((text (note 3))
           (tree (tuatara.defaults::org-parse text))
           (at (search "[[" text)))
      (is equal
          (list (list at (+ at 5) "") (list (+ at 6) (+ at 8) ""))
          (tuatara.defaults::org-hidden-chars tree 0 (length text)))
      (is eq 'tuatara.defaults::headline
          (tuatara.defaults::org-node-type (tuatara.defaults::org-node-at tree at
                                                                          (lambda (n)
                                                                            (eq (tuatara.defaults::org-node-type n)
                                                                                'tuatara.defaults::headline)))))
      (false (tuatara.defaults::org-hidden-chars tree 0 at)))
    (flet ((seconds (headlines)
             (let* ((text (note headlines))
                    (tree (tuatara.defaults::org-parse text))
                    (at (search "[[" text)))
               (tuatara.defaults::org-hidden-chars tree at (length text))
               (let ((start (thread-cpu-time)))
                 (loop repeat 1000 do (tuatara.defaults::org-hidden-chars tree at (length text))
                                      (tuatara.defaults::org-node-at tree at (constantly t)))
                 (/ (- (thread-cpu-time) start) internal-time-units-per-second)))))
      ;; for each thousand headlines more, the time of a call: tens of microseconds when each was looked at
      (let ((per-thousand (/ (- (seconds 100000) (seconds 10000)) 1000 90)))
        (true (< per-thousand 1/1000000) "~,3f µs for each thousand headlines" (* per-thousand 1000000))))))

(define-test (org-internals headline-on-a-line-without-a-list)
  ;; the headline of the line TAB is on: found in the tree, no list of every headline made for it
  (flet ((consed (headlines)
           (let* ((text (with-output-to-string (s) (dotimes (i headlines) (format s "* h~d~%** sub~%" i))))
                  (tree (tuatara.defaults::org-parse text))
                  (at (- (length text) 3)))
             (is equal "sub"
                 (tuatara.defaults::org-property (tuatara.defaults::org-headline-on-line tree text at) :raw-value))
             (loop repeat 3
                   minimize (let ((before (bytes-consed)))
                              (tuatara.defaults::org-headline-on-line tree text at)
                              (- (bytes-consed) before))))))
    (let ((per-headline (/ (- (consed 20000) (consed 2000)) 36000)))
      (true (< per-headline 1) "~,1f octets a headline" per-headline))))

(define-test (org-internals line-ends-put-in-as-the-buffer-has)
  ;; text an Org edit puts in ends its lines as the buffer's lines end, whichever
  ;; way it came: a replacement and edits of items alike, as a yank does
  (dolist (ending '(:lf :crlf))
    (flet ((after (edit)
             (let ((b (tuatara.buffer:make-buffer (format nil "org line ends ~a" ending))))
               (unwind-protect
                    (progn (setf (tuatara.buffer:buffer-line-ending b) ending)
                           (funcall edit b)
                           (tuatara.buffer:buffer-string b))
                 (tuatara.buffer:kill-buffer b))))
           (wanted ()
             (if (eq ending :crlf)
                 (format nil "a~c~%b~c~%c" #\Return #\Return)
                 (format nil "a~%b~%c")))
           (given () (format nil "a~c~%b~%c" #\Return)))
      (is string= (wanted) (after (lambda (b) (tuatara.defaults::org-replace-chars (tuatara.defaults::org-parse-now b) 0 0 (given)))) "~a" ending)
      (is string= (wanted) (after (lambda (b) (tuatara.defaults::org-apply-edits (tuatara.defaults::org-parse-now b) (list (list 0 0 (given)))))) "~a" ending))))

(define-test (org-internals long-lists-and-sections-found-by-halves)
  :time-limit 900
  ;; a note with no headline (one section of many paragraphs) or one long list: what is in sight
  ;; is found among their children by halves, alike to before
  (flet ((note (kind count)
           (with-output-to-string (s)
             (dotimes (i count) (format s (if (eq kind :list) "- i~d~%" "p~d~%~%") i))
             (format s (if (eq kind :list) "- See [[x][y]] here~%" "See [[x][y]] here~%")))))
    (dolist (kind '(:list :paragraphs))
      (let* ((text (note kind 100))
             (tree (tuatara.defaults::org-parse text))
             (at (search "[[" text)))
        (is equal
            (list (list at (+ at 5) "") (list (+ at 6) (+ at 8) ""))
            (tuatara.defaults::org-hidden-chars tree 0 (length text)))
        (is equal
            (list (list at (+ at 5) "") (list (+ at 6) (+ at 8) ""))
            (tuatara.defaults::org-hidden-chars tree at (length text)))
        (false (tuatara.defaults::org-hidden-chars tree 0 at)))
      (flet ((seconds (count)
               (let* ((text (note kind count))
                      (tree (tuatara.defaults::org-parse text))
                      (at (search "[[" text)))
                 (tuatara.defaults::org-hidden-chars tree at (length text))
                 (let ((start (thread-cpu-time)))
                   (loop repeat 1000 do (tuatara.defaults::org-hidden-chars tree at (length text)))
                   (/ (- (thread-cpu-time) start) internal-time-units-per-second)))))
        ;; for each thousand children more, the time of a call: tens of microseconds when each was looked at
        (let ((per-thousand (/ (- (seconds 100000) (seconds 10000)) 1000 90)))
          (true (< per-thousand 1/1000000) "~a: ~,3f µs for each thousand children" kind (* per-thousand 1000000)))))))

(define-test (org-internals unclosed-blocks-of-many-names)
  ;; blocks, environments and headlines of many names and depths make no pattern each, kept for
  ;; the session; never closed, they are parsed in time growing with their number, not its square
  (flet ((note (count &key headlines)
           (with-output-to-string (s)
             (dotimes (i count)
               (when headlines (format s "~a ~d~%" (make-string (1+ (mod i 40)) :initial-element #\*) i))
               (format s "#+begin_b~d~%x~%\\begin{e~d}~%y~%" i i))))
         (seconds (text)
           (let ((start (thread-cpu-time)))
             (tuatara.defaults::org-parse text)
             (/ (- (thread-cpu-time) start) internal-time-units-per-second))))
    (let ((before (hash-table-count tuatara.defaults::*org-scanners*)))
      (tuatara.defaults::org-parse (note 500 :headlines t))
      (true (< (- (hash-table-count tuatara.defaults::*org-scanners*) before) 5)
            "~d patterns more" (- (hash-table-count tuatara.defaults::*org-scanners*) before)))
    ;; a block closed further on is still found, its name in any case
    (let ((tree (tuatara.defaults::org-parse (format nil "#+begin_quote~%a~%#+begin_x~%#+END_QUOTE~%"))))
      (is eq 'tuatara.defaults::quote-block (tuatara.defaults::org-node-type (first (tuatara.defaults::org-node-children (first (tuatara.defaults::org-node-children tree)))))))
    (let* ((small (note 2000)) (large (note 8000)))
      (seconds small)
      (let ((per-small (/ (seconds small) 2000)) (per-large (/ (seconds large) 8000)))
        (true (< per-large (+ (* 3 per-small) 1/100000)) "~,1f µs a block at 2,000, ~,1f µs at 8,000"
              (* per-small 1000000) (* per-large 1000000))))))

(define-test (org-internals markdown-return-reads-its-line)
  ;; RET on a Markdown line reads that line for a link, never a copy of the whole file
  (let ((buffer (org-internals-buffer (format nil "See [the end](#the-end) or [x](y.md)~%text~%# The end~%"))))
    (unwind-protect
         (progn
           (setf (tuatara.buffer:buffer-point buffer) 8)
           (true (tuatara.defaults::markdown-follow-link buffer))
           (setf (tuatara.buffer:buffer-point buffer) 2)
           (false (tuatara.defaults::markdown-follow-link buffer)))
      (tuatara.buffer:kill-buffer buffer)))
  (flet ((consed (octets)
           (let ((buffer (org-internals-buffer (concatenate 'string
                                                            (format nil "plain words~%")
                                                            (org-internals-filler octets)))))
             (unwind-protect
                  (loop repeat 3
                        minimize (let ((before (bytes-consed)))
                                   (tuatara.defaults::markdown-follow-link buffer)
                                   (- (bytes-consed) before)))
               (tuatara.buffer:kill-buffer buffer)))))
    ;; for each megabyte more of text: a copy was megabytes, nothing now
    (let ((per-megabyte (/ (- (consed (* 4 1024 1024)) (consed (* 1024 1024))) 3)))
      (true (< per-megabyte (* 16 1024)) "~:d octets for each megabyte" per-megabyte))))

(define-test (org-internals markdown-link-with-a-nul-leads-nowhere)
  ;; %00 in a link's file name would end the name where the system reads it, opening notes.md for
  ;; notes.md%00.png: such a link leads nowhere, no file visited
  (let ((buffer (org-internals-buffer (format nil "See [x](notes.md%00.png)~%")))
        (visits 0))
    (sb-int:encapsulate 'tuatara.defaults::visit-path 'count
                        (lambda (function &rest arguments) (incf visits) (apply function arguments)))
    (unwind-protect
         (with-messages-said (said)
           (setf (tuatara.buffer:buffer-point buffer) 5)
           (true (tuatara.defaults::markdown-follow-link buffer))
           (true (search "The link leads nowhere" (said)) "~a" (said)))
      (sb-int:unencapsulate 'tuatara.defaults::visit-path 'count)
      (tuatara.buffer:kill-buffer buffer))
    (is = 0 visits)))

(define-test (org-internals tab-reads-a-bounded-subtree)
  ;; TAB on a headline of a large file not yet parsed reads at most a few megabytes for its
  ;; subtree, whatever its length; a longer one is left to the parse
  (flet ((seconds (octets)
           (let ((buffer (org-internals-buffer (concatenate 'string
                                                            (format nil "* A~%")
                                                            (org-internals-filler octets)
                                                            (format nil "* B~%")))))
             (unwind-protect
                  (let ((start (thread-cpu-time)))
                    (false (tuatara.defaults::org-cycle-headline-at buffer 0))
                    (/ (- (thread-cpu-time) start) internal-time-units-per-second))
               (tuatara.buffer:kill-buffer buffer)))))
    (seconds (* 8 1024 1024))
    ;; for each megabyte more of subtree: a millisecond or more when every line was read
    (let ((per-megabyte (/ (- (seconds (* 32 1024 1024)) (seconds (* 8 1024 1024))) 24)))
      (true (< per-megabyte 1/2000) "~,2f ms for each megabyte" (* per-megabyte 1000)))))

(define-test (org-internals agenda-reads-to-the-last-line)
  ;; a file whose last line has no newline after it is read to its end, whatever
  ;; that line is: a comment, a checkbox item, text with a date, the heading itself
  (dolist (last '("# a comment" "- [ ] an item" "Due <2026-10-27 Tue>" ""))
    (let* ((text (format nil "#+title: Ends without a newline~%~%* TODO My task~%~a" last))
           (text (string-right-trim '(#\Newline) text))
           (entries (tuatara.defaults::org-agenda-file-entries "/x/no-newline.org" text)))
      (true entries "read: ~s" last)
      (is string= "My task" (tuatara.defaults::agenda-entry-title (first entries)) "read: ~s" last)
      (when (search "Due" last)
        (is equal '("<2026-10-27 Tue>") (tuatara.defaults::agenda-entry-stamps (first entries)))))))

(define-test (org-internals block-contents-escaped-both-ways)
  ;; lines that would end a block or begin a heading or keyword get a comma, as Org writes them, and lose it read back
  (let ((value (format nil "*not a heading~%  #+end_example~%,*already one~%,,#+two~%plain, line~%#comment")))
    (is string= (format nil ",*not a heading~%  ,#+end_example~%,,*already one~%,,,#+two~%plain, line~%#comment")
        (tuatara.defaults::org-escape-block value))
    (is string= value (tuatara.defaults::org-unescape-block (tuatara.defaults::org-escape-block value)))
    ;; a comma before a comma that protects a star is taken away too, as Org takes it
    (is string= ",*x" (tuatara.defaults::org-unescape-block ",,*x"))))

(define-test (org-internals safe-line-read-back)
  ;; words kept from markup on one line say what they said, line breaks apart
  (dolist (words '("Cost $5 [[file:x]] \\input{y} @@latex:z@@ {{{m}}}" "\\dollar{} as written" "plain"))
    (is string= words (tuatara.defaults::org-safe-line-words (tuatara.defaults::org-safe-line words))))
  (is string= "two lines"
      (tuatara.defaults::org-safe-line-words (tuatara.defaults::org-safe-line (format nil "two~%lines")))))

(define-test (org-internals safe-line-keeps-zero-width-spaces-held)
  ;; a zero-width space the words hold after \ @ [ or { is read back, alone or before what is guarded
  (let ((zero (string (code-char #x200B))))
    (dolist (words (list (format nil "[~a[" zero) (format nil "@~a@" zero) (format nil "{~a{{" zero)
                         (format nil "\\~ainput" zero) (format nil "[~afn:1]" zero) (format nil "[~a~a[" zero zero)
                         (format nil "a[~a" zero) (format nil "{~a{~a{{{" zero zero) "[[@@{{{{\\\\"))
      (is string= words (tuatara.defaults::org-safe-line-words (tuatara.defaults::org-safe-line words))))))

(define-test (org-internals parse-positions-and-octets)
  ;; a parse turns its characters into the buffer's octets and back, the carriage returns before
  ;; newlines it left out and characters of several octets counted in; after an edit, the text then
  (let ((buffer (org-internals-buffer (format nil "* Tēnā koe~c~%- [ ] kai~c~%* Two~c~%" #\Return #\Return #\Return))))
    (setf (tuatara.buffer:buffer-line-ending buffer) :crlf)
    (unwind-protect
         (let* ((parse (tuatara.defaults::org-parse-now buffer))
                (text (tuatara.defaults::org-parse-text parse))
                (rope (tuatara.buffer:buffer-text buffer)))
           (is string= (format nil "* Tēnā koe~%- [ ] kai~%* Two~%") text)
           (is eq buffer (tuatara.defaults::org-parse-buffer parse))
           (dotimes (char (length text))
             (let ((octet (tuatara.defaults::org-parse-octet parse char)))
               (is = char (tuatara.defaults::org-parse-char parse octet) "~d" char)
               (unless (char= (char text char) #\Newline)
                 (is char= (char text char) (tuatara.text:rope-char-at rope octet) "~d" char))))
           ;; the end of a line stands before its carriage return
           (let ((line-end (position #\Newline text)))
             (is = 13 (tuatara.text:rope-octet rope (tuatara.defaults::org-parse-octet parse line-end))))
           (setf (tuatara.buffer:buffer-point buffer) (tuatara.defaults::org-parse-octet parse (search "Two" text)))
           (is = (search "Two" text) (tuatara.defaults::org-parse-point parse))
           ;; the root's end is its text's: a headline at the very end is found by its subtree
           (is string= "Two" (tuatara.defaults::org-property
                              (tuatara.defaults::org-current-headline (tuatara.defaults::org-parse-tree parse)
                                                                      (length text))
                              :raw-value))
           ;; one edit, then a position of the text after it
           (tuatara.defaults::org-replace-chars parse 0 0 (format nil "* New~%") :point 2)
           (is string= (format nil "* New~c~%* Tēnā koe~c~%" #\Return #\Return)
               (subseq (tuatara.buffer:buffer-string buffer) 0 19))
           (is = 2 (tuatara.buffer:buffer-point buffer))
           (is = (tuatara.defaults::org-parse-octet (tuatara.defaults::org-parse-now buffer) 30)
               (tuatara.defaults::org-parse-octet parse 30)))
      (tuatara.buffer:buffer-mark-saved buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals parse-object-made-once)
  ;; the parse of a buffer is one object for each version, made again only after a change
  (let ((buffer (org-internals-buffer (format nil "* One~%* Two~%"))))
    (unwind-protect
         (let ((parse (tuatara.defaults::org-parse-now buffer)))
           (is eq parse (tuatara.defaults::org-parse-now buffer))
           (is eq parse (tuatara.defaults::org-buffer-parse buffer))
           (tuatara.buffer:buffer-insert buffer 0 "x")
           (let ((again (tuatara.defaults::org-parse-now buffer)))
             (isnt eq parse again)
             (is string= (format nil "x* One~%* Two~%") (tuatara.defaults::org-parse-text again))))
      (tuatara.buffer:buffer-mark-saved buffer)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals entries-read-through-the-api)
  ;; a package reads an agenda entry, a timestamp and a date by rule by its fields' names
  (let* ((text (format nil "* TODO Stand-up :team:~%SCHEDULED: <2026-10-05 Mon 09:00-09:15 +1w>~%<%%(diary-float t 2 1) 10:00>~%"))
         (entry (first (tuatara:org-agenda-file-entries "/x/stand-up.org" text)))
         (ts (tuatara:org-read-ts (tuatara:agenda-entry-get entry :scheduled)))
         (rule (tuatara:org-read-rule "<%%(diary-float t 2 1) 10:00>")))
    (is string= "/x/stand-up.org" (tuatara:agenda-entry-get entry :file))
    (is string= "Stand-up" (tuatara:agenda-entry-get entry :title))
    (is string= "TODO" (tuatara:agenda-entry-get entry :todo))
    (is equal '("team") (tuatara:agenda-entry-get entry :local-tags))
    (is = 1 (tuatara:agenda-entry-get entry :level))
    (is = 0 (tuatara:agenda-entry-get entry :position))
    (is equal '(2026 10 5 9 0 9 15 1 #\w)
        (mapcar (lambda (field) (tuatara:org-ts-get ts field))
                '(:year :month :day :hour :minute :end-hour :end-minute :repeat-value :repeat-unit)))
    (is = (tuatara:day-number 2026 10 5) (tuatara:org-ts-get ts :day-number))
    (is eq :headline (tuatara:agenda-entry-get entry :kind))
    (is = 1000 (tuatara:agenda-entry-get entry :priority))
    (is eq nil (tuatara:agenda-entry-get entry :logs))
    (is eq nil (tuatara:org-ts-get ts :warning))
    (is eq :float (tuatara:org-rule-get rule :kind))
    (is equal '(10 0) (list (tuatara:org-rule-get rule :hour) (tuatara:org-rule-get rule :minute)))
    (fail (tuatara:org-ts-get ts :colour))
    ;; a failure said in words, its kind alone while a secret is at hand
    (let ((condition (make-condition 'simple-error :format-control "the file kiwi.txt" :format-arguments '())))
      (true (search "kiwi" (tuatara:failure-words condition)))
      (let ((tuatara:*secret-at-hand* t))
        (is string= "a simple-error" (tuatara:failure-words condition))))))

(define-test (org-internals secret-parse-fault-said-by-kind)
  ;; a note kept secret that the parser cannot read, parsed at once or in the background: what went
  ;; wrong is kept and logged by its kind alone, never in words that could hold its text
  (let ((kept tuatara.runtime:*debug-reports*)
        (on tuatara.runtime:*debug-on*)
        (buffer nil))
    (unwind-protect
         (let ((tuatara.runtime:*host* (make-answering-host 'tuatara.runtime:host-secret-buffer-p
                                                            (lambda (b) (eq b buffer)))))
           (setf tuatara.runtime:*debug-reports* (sb-concurrency:make-queue)
                 tuatara.runtime:*debug-on* t)
           (with-functions-replaced ((tuatara.defaults::org-parse (lambda (text &rest arguments)
                                                                     (declare (ignore arguments))
                                                                     (error "the words ~a" text))))
             (dolist (at-once (list most-positive-fixnum 0))
               (setf buffer (org-internals-buffer (format nil "* Kauri secret~%")))
               (let ((tuatara.defaults::*org-parse-at-once* at-once)
                     (tuatara.defaults::*org-parse-wait* 5))
                 (unwind-protect
                      (progn
                        (tuatara.defaults::org-buffer-parse buffer)
                        (is string= "a simple-error"
                            (tuatara.defaults::org-state-failed (tuatara.defaults::org-buffer-state buffer))
                            "~a characters at once" at-once))
                   (tuatara.buffer:kill-buffer buffer)))))
           (false (find-if (lambda (report) (search "Kauri" (format nil "~a" report)))
                           (sb-concurrency:list-queue-contents tuatara.runtime:*debug-reports*))))
      (setf tuatara.runtime:*debug-reports* kept
            tuatara.runtime:*debug-on* on))))

(define-test (org-internals checkbox-refused-leaves-the-parse-as-read)
  ;; a checkbox ticked in a buffer that refuses the edit: the parse kept still says what the text says
  (let ((b (tuatara.buffer:make-buffer "org checkbox refused"))
        (tuatara-user:*org-log-checkboxes* nil))
    (unwind-protect
         (let ((text (format nil "* T [0/1]~%- [ ] a~%")))
           (tuatara.buffer:buffer-insert b 0 text)
           (setf (tuatara.buffer:buffer-read-only-p b) t)
           (flet ((item ()
                    (let ((parse (tuatara.defaults::org-parse-now b)))
                      (tuatara.defaults::org-item-on-line (tuatara.defaults::org-parse-tree parse)
                                                          (search "- [" (tuatara.defaults::org-parse-text parse))))))
             (true (handler-case (progn (tuatara.defaults::org-toggle-checkbox
                                         (tuatara.defaults::org-parse-now b) 0 (item))
                                        nil)
                     (error () t)))
             (is string= text (tuatara.buffer:buffer-string b))
             (is eq 'tuatara.defaults::off (tuatara.defaults::org-property (item) :checkbox))))
      (tuatara.buffer:kill-buffer b))))

(define-test (org-internals checkboxes-cleared-as-the-parser-reads-them)
  ;; a repeating task's checkboxes: [X] and [-] cleared, a [x] or a line of stars, plain text to the parser, kept
  (multiple-value-bind (lines changed)
      (tuatara.defaults::org-boxes-cleared (list "- [X] a" "  1. [-] b" "- [x] note" "* [X] no item"))
    (is equal '("- [ ] a" "  1. [ ] b" "- [x] note" "* [X] no item") lines)
    (true changed))
  (is equal '(1 2) (multiple-value-list (tuatara.defaults::org-boxes-ticked (list "- [X] a" "- [x] b" "- [ ] c"))))
  (true (tuatara.defaults::org-checkbox-line-p "  + [-] c"))
  (false (tuatara.defaults::org-checkbox-line-p "- [x] c")))

(define-test (org-internals table-aligned-in-time-with-its-columns)
  ;; aligning a table measures each field once and finds it by its index: four times the columns, about four
  ;; times the time, not sixteen
  (flet ((seconds (columns)
           (let* ((row (loop for i below columns collect (format nil "f~d" i)))
                  (model (tuatara.defaults::make-org-table-model :indent "" :rows (loop repeat 20 collect (copy-list row))
                                                                 :row 0 :field 0 :offset 0)))
             (tuatara.defaults::org-table-render model)
             ;; this thread's time alone, the least of three runs, as other threads and collections come and go
             (loop repeat 3
                   minimize (let ((start (thread-cpu-time)))
                              (loop repeat 5 do (tuatara.defaults::org-table-render model))
                              (/ (- (thread-cpu-time) start) internal-time-units-per-second))))))
    (let ((small (seconds 500))
          (large (seconds 2000)))
      (true (< large (* 8 (max small 1/100))) "~,3f s for 2000 columns, ~,3f s for 500" large small))))

(define-test (org-internals code-files-gathered-in-time-with-their-blocks)
  ;; many blocks written to one file: each block's code put in once and the file's #+PROPERTY: lines read once,
  ;; so four times the blocks take about four times as long, not sixteen
  (flet ((seconds (blocks)
           (let ((tree (tuatara.defaults::org-parse
                        (with-output-to-string (s)
                          (format s "#+PROPERTY: header-args :padline no~%")
                          (dotimes (i blocks) (format s "#+begin_src sh :tangle out.sh~%echo ~d~%#+end_src~%" i))))))
             (let ((files (tuatara.defaults::org-code-files tree nil)))
               (is = 1 (length files))
               (is = blocks (tuatara.defaults::code-file-blocks (first files))))
             (loop repeat 3
                   minimize (let ((start (progn (measures :time) (get-internal-run-time))))
                              (tuatara.defaults::org-code-files tree nil)
                              (/ (- (get-internal-run-time) start) internal-time-units-per-second))))))
    (let ((small (seconds 2000))
          (large (seconds 8000)))
      (true (< large (* 8 (max small 1/100))) "~,3f s for 8000 blocks, ~,3f s for 2000" large small))))

(define-test (org-internals picture-widths-of-bounded-length)
  ;; a :width of a great many digits is no width, read at once; one of a few digits is read as before
  (is = 400 (tuatara.defaults::org-picture-width-value "400px"))
  (is = 1/2 (tuatara.defaults::org-picture-width-value "50%"))
  (false (tuatara.defaults::org-picture-width-value (make-string 100000 :initial-element #\9)))
  (false (tuatara.defaults::org-picture-width-value (concatenate 'string "0." (make-string 100000 :initial-element #\5))))
  (false (tuatara.defaults::org-picture-width-value (concatenate 'string (make-string 100000 :initial-element #\5) "%"))))

(define-test (org-internals tab-after-stars-makes-no-headline)
  ;; as Org: stars make a headline only when a space follows them, in the parse and in the parts alike
  (let* ((text (format nil "* One~%*~ano headline~%** Two~%" #\Tab))
         (tree (tuatara.defaults::org-parse text))
         (one (first (tuatara.defaults::org-node-children tree)))
         (octets (sb-ext:string-to-octets text :external-format :utf-8))
         (line (1+ (position 10 octets))))
    (is = 1 (count 'tuatara.defaults::headline (tuatara.defaults::org-node-children tree)
                   :key #'tuatara.defaults::org-node-type))
    (true (search "no headline" (subseq text (tuatara.defaults::org-node-begin one)
                                        (tuatara.defaults::org-node-end one))))
    (false (tuatara.defaults::org-line-kind (lambda (p) (aref octets p)) line (length octets)))
    (is = 2 (tuatara.defaults::org-line-kind (lambda (p) (aref octets p)) (+ line 14) (length octets)))))

(define-test (org-internals products-too-large-refused-at-once)
  ;; vprod over many fields of many digits, from a file not trusted: #ERROR at once, never a hang
  (let ((big (parse-integer (make-string 900 :initial-element #\9)))
        (start (thread-cpu-time)))
    (fail (tuatara.defaults::org-calc-function "vprod" (list (make-list 2000 :initial-element big)))
          'tuatara.defaults::org-formula-field-error)
    (fail (tuatara.defaults::org-calc-arith '* (expt 10 60000) (expt 10 60000))
          'tuatara.defaults::org-formula-field-error)
    (true (< (- (thread-cpu-time) start) internal-time-units-per-second))
    (is = 12 (tuatara.defaults::org-calc-function "vprod" (list (list 2 6))))))

(define-test (org-internals formula-preamble-kept-across-edits-below)
  ;; edits below the first heading read none of the text above it again; an edit above it does
  (let* ((buffer (org-internals-buffer (format nil "#+latex_header: \\usepackage{kea}~%* Notes~%$x^2$~%")))
         (reads 0)
         (first-preamble (tuatara.defaults::org-formula-preamble buffer)))
    (sb-int:encapsulate 'tuatara.buffer:buffer-string 'org-preamble-reads
                        (lambda (f &rest arguments) (incf reads) (apply f arguments)))
    (unwind-protect
         (progn
           (dotimes (i 10)
             (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer) "more ")
             (is string= first-preamble (tuatara.defaults::org-formula-preamble buffer)))
           (is = 0 reads)
           (tuatara.buffer:buffer-insert buffer 0 "#+title: Kea")
           (tuatara.defaults::org-formula-preamble buffer)
           (is = 1 reads)
           ;; a heading taken away: the text below it is above the first heading now
           (tuatara.buffer:buffer-delete buffer 45 53)
           (tuatara.defaults::org-formula-preamble buffer)
           (is = 2 reads))
      (sb-int:unencapsulate 'tuatara.buffer:buffer-string 'org-preamble-reads))))

(define-test (org-internals export-parses-a-note-once)
  ;; a note without macros is parsed once for its export: the round looking for macros gives its parse
  (let ((note (format nil "#+title: Note~%* One~%Some text.~%"))
        (parses 0))
    (sb-int:encapsulate 'tuatara.defaults::org-parse 'parses-counted
                        (lambda (parse text &rest more)
                          (when (equal text note) (incf parses))
                          (apply parse text more)))
    (unwind-protect (tuatara.defaults::org-latex-parts note)
      (sb-int:unencapsulate 'tuatara.defaults::org-parse 'parses-counted))
    (is = 1 parses)))

(define-test (org-internals file-keyword-not-in-a-block)
  ;; a keyword written inside a block is the block's text, not the file's
  (is string= "right"
      (tuatara.defaults::org-file-keyword
       (format nil "#+begin_example~%#+CATEGORY: wrong~%#+end_example~%#+category: right~%") "CATEGORY"))
  (is equal '("work")
      (tuatara.defaults::org-file-tags (format nil "#+BEGIN_SRC org~%#+filetags: :home:~%#+END_SRC~%#+filetags: :work:~%"))))

(define-test (org-internals docstrings-name-the-right-things)
  ;; the clock's keys as they are bound, the table the %-escapes are listed in
  (false (search "SPC a" (documentation 'tuatara.defaults::install-org-clock 'function)))
  (true (search "C-c C-x J" (documentation 'tuatara.defaults::install-org-clock 'function)))
  (true (search "*ORG-CAPTURE-ESCAPES*" (documentation 'tuatara.defaults::org-capture-fill 'function))))

(define-test (org-internals agenda-refresh-of-no-minutes-refused)
  ;; an agenda drawn again every 0 minutes would be drawn without end
  (true (tuatara.runtime:setting-value-fault 'tuatara-user:*org-agenda-refresh-minutes* 0))
  (false (tuatara.runtime:setting-value-fault 'tuatara-user:*org-agenda-refresh-minutes* 1))
  (false (tuatara.runtime:setting-value-fault 'tuatara-user:*org-agenda-refresh-minutes* nil)))

(define-test (org-internals list-styles-said-and-written-alike)
  ;; each list style is taken by the setting, said when another word is given, and written by both exports
  (let ((fault (tuatara.defaults::export-setting-fault "style" "greek")))
    (dolist (word '("bullets" "none" "numbers" "letters" "Letters" "roman" "Roman"))
      (true (search word fault) "~a in ~a" word fault)
      (false (tuatara.defaults::export-setting-fault "style" word) "~a" word)))
  (let* ((note (format nil "#+title: Lists~%* One~%:EXPORT:~%style: Roman~%:END:~%- one~%- two~%"))
         (latex (getf (tuatara.defaults::org-latex-parts note :enhanced t) :latex))
         (docx (docx-text (tuatara.defaults::org-docx-document note))))
    (true (search "\\renewcommand{\\labelenumi}{\\Roman{enumi}.}" latex))
    (true (search "upperRoman" docx))))

(define-test (org-internals whole-parse-asked-while-a-worker-runs)
  ;; a mapped note edited while its whole parse runs: the parse of the text as it is now still comes
  (let ((buffer (org-internals-buffer (format nil "* One~%Text~%")))
        (gate (sb-thread:make-semaphore))
        (tuatara.defaults::*org-parse-at-once* 0)
        (tuatara.defaults::*org-parse-wait* 0))
    (setf (tuatara.buffer:buffer-mapping buffer) :mapped)
    (sb-int:encapsulate 'tuatara.defaults::org-assemble 'held
                        (lambda (function &rest arguments)
                          (sb-thread:wait-on-semaphore gate :timeout 10)
                          (apply function arguments)))
    (unwind-protect
         (let ((state (tuatara.defaults::org-buffer-state buffer)))
           (tuatara.defaults::org-buffer-parse buffer)
           (tuatara.buffer:buffer-insert buffer 0 "x")
           (let ((version (tuatara.buffer:buffer-version buffer)))
             (tuatara.defaults::org-buffer-parse buffer)
             (sb-thread:signal-semaphore gate 2)
             (true (loop repeat 250
                         when (let ((result (tuatara.defaults::org-state-result state)))
                                (and result (>= (tuatara.defaults::org-version-number (third result))
                                                (tuatara.defaults::org-version-number version))))
                           return t
                         do (sleep 1/50)))))
      (sb-int:unencapsulate 'tuatara.defaults::org-assemble 'held)
      (setf (tuatara.buffer:buffer-mapping buffer) nil)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org-internals parse-asked-again-after-its-worker-ended)
  ;; a parse worker that ends abnormally leaves its job unasked: asked again for the same version, it is parsed
  (let ((buffer (org-internals-buffer (format nil "* One~%Text~%")))
        (aborted nil)
        (tuatara.defaults::*org-parse-at-once* 0)
        (tuatara.defaults::*org-parse-wait* 0))
    (sb-int:encapsulate 'tuatara.defaults::org-worker-parse 'ended
                        (lambda (function &rest arguments)
                          (if (and (equal (sb-thread:thread-name sb-thread:*current-thread*) "tuatara org parse")
                                   (not (shiftf aborted t)))
                              (sb-thread:abort-thread)
                              (apply function arguments))))
    (unwind-protect
         (let ((state (tuatara.defaults::org-buffer-state buffer))
               (version (tuatara.buffer:buffer-version buffer)))
           (tuatara.defaults::org-buffer-parse buffer)
           (loop repeat 250
                 until (and aborted (not (tuatara.defaults::org-worker-alive-p state)))
                 do (sleep 1/50))
           (true aborted)
           (tuatara.defaults::org-buffer-parse buffer)
           (true (loop repeat 250
                       when (let ((result (tuatara.defaults::org-state-result state)))
                              (and result (>= (tuatara.defaults::org-version-number (third result))
                                              (tuatara.defaults::org-version-number version))))
                         return t
                       do (sleep 1/50))))
      (sb-int:unencapsulate 'tuatara.defaults::org-worker-parse 'ended)
      (tuatara.buffer:kill-buffer buffer))))

(define-modal-test (org-internals clock-line-blank-before-bracket-rewritten)
  ;; C-c C-c on a clock line whose stop time has a blank before its ] writes how long, the time as written
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026)))
    (is string= (format nil "* T~%CLOCK: [2026-10-01 Thu 09:00]--[2026-10-01 Thu 10:00 ] =>  1:00~%")
        (org-text-after "j C-c C-c" (format nil "* T~%CLOCK: [2026-10-01 Thu 09:00]--[2026-10-01 Thu 10:00 ]~%")))))

(define-test (org-internals table-measures-links-as-the-buffer-shows-them)
  ;; a table's column is as wide as its link is shown: whole in a buffer with literal links, a label otherwise
  (let* ((cell "[[https://example.org/long/path][x]]")
         (model (tuatara.defaults::make-org-table-model :indent "" :rows (list (list cell) (list "y"))
                                                        :row -1 :field 0 :offset 0 :newline t)))
    (is string= (format nil "| ~a |~%| y |~%" cell) (tuatara.defaults::org-table-render model t) "labels")
    (is string= (format nil "| ~a |~%| ~a |~%" cell (format nil "~va" (length cell) "y"))
        (tuatara.defaults::org-table-render model nil) "literal")
    ;; the buffer's own choice decides, not the setting: C-c C-c in a note with literal links
    (let ((tuatara.defaults::*org-link-descriptive* t))
      (is string= (format nil "#+STARTUP: literallinks~%| ~a |~%| y~va |~%" cell (1- (length cell)) "")
          (remove #\@ (org-table-after "C-c C-c" (format nil "#+STARTUP: literallinks~%| ~a |~%| y@ |~%" cell)))
          "buffer"))))

(define-test (org-internals boxes-ticked-note-read-as-written)
  ;; the agenda reads back the note a repeating task writes, both wordings
  (dolist (subtasks '(nil t))
    (let ((note (tuatara.defaults::org-boxes-ticked-note 2 5 subtasks)))
      (is equal '("2" "5")
          (coerce (nth-value 1 (cl-ppcre:scan-to-strings tuatara.defaults::*org-boxes-ticked-scanner* note)) 'list)
          "~a" note))))

;; a priority is the cookie after the keyword, a letter, as the parser reads it: one among the words of a title is
;; words; a checkbox's is at the start of its words
(define-test (org-internals priority-cookie-where-it-stands)
  (let ((entries (tuatara:org-agenda-file-entries
                  "/x/priorities.org"
                  (format nil "* TODO [#A] Call~%* TODO Reply about the [#A] ticket~%* [#1] Odd~%* [#C] Last~%~
                               - [ ] [#A] Box~%- [ ] Box of [#C] items~%"))))
    (is equal '(("A" 2000) ("B" 1000) ("B" 1000) ("C" 0) ("A" 2000) ("B" 1000))
        (mapcar (lambda (entry)
                  (list (tuatara.defaults::agenda-entry-property-value entry "PRIORITY")
                        (tuatara.defaults::agenda-entry-priority entry)))
                entries)))
  (is equal '("TODO" nil nil " Reply about the [#A] ticket")
      (multiple-value-list (tuatara.defaults::org-agenda-text-parts "TODO Reply about the [#A] ticket" "TODO")))
  (is equal '("TODO" " " "[#A]" " Call")
      (multiple-value-list (tuatara.defaults::org-agenda-text-parts "TODO [#A] Call" "TODO"))))

(define-test (org-internals block-closed-by-its-own-end)
  ;; inside a source block a #+begin_quote line is code, and only #+end_src ends it; the lines of a buffer and
  ;; of a note read alike
  (let ((lines '("#+begin_src sh" "#+begin_quote" "code" "#+end_example" "more" "#+end_src" "prose" "* Head")))
    (is equal '(nil t t t t t nil nil) (tuatara.defaults::org-verbatim-lines lines))
    (let* ((text (format nil "~{~a~%~}" lines))
           (b (tuatara.buffer:make-buffer "*blocks*" :text text)))
      (unwind-protect
           (progn
             (tuatara.defaults::set-major-mode b 'tuatara.defaults::org-mode)
             (is equal '(nil t t t t t nil nil)
                 (loop for line in lines
                       for start = 0 then (+ start (length previous) 1)
                       for previous = line
                       collect (and (tuatara.defaults::mode-verbatim-line-p
                                     (tuatara.defaults::buffer-major-mode b) b start) t))))
        (tuatara.buffer:kill-buffer b)))))
