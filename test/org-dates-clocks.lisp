;;;; test/org-dates-clocks.lisp --- Org's planning lines, clock tables, tags and list items, formulas and template keys.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

;;; Planning lines

(define-modal-test (org planning-line-keeps-its-other-words)
  ;; a date given or taken away leaves what else stands on the planning line, and the blanks before it
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026))
        (tuatara.defaults::*org-log-reschedule* nil)
        (tuatara.defaults::*org-log-redeadline* nil))
    (flet ((after (keys planning)
             (second (uiop:split-string (org-text-after keys (format nil "* TODO Tea~%~a~%Words~%" planning))
                                        :separator '(#\Newline)))))
      (let ((scheduled "C-c C-s 2 0 2 6 - 1 2 - 0 1 RET RET") (deadline "C-c C-d 2 0 2 6 - 1 2 - 0 1 RET RET"))
        (is string= "SCHEDULED: <2026-12-01 Tue> bring the cups"
            (after scheduled "SCHEDULED: <2026-11-26 Thu> bring the cups"))
        (is string= "  SCHEDULED: <2026-12-01 Tue> ask Kim DEADLINE: <2026-12-24 Thu>"
            (after scheduled "  SCHEDULED: <2026-11-26 Thu> ask Kim DEADLINE: <2026-12-24 Thu>"))
        (is string= "  DEADLINE: <2026-12-01 Tue> SCHEDULED: <2026-11-26 Thu> bring the cups"
            (after deadline "  SCHEDULED: <2026-11-26 Thu> bring the cups"))
        (is string= "bring the cups" (after "C-u C-c C-s" "SCHEDULED: <2026-11-26 Thu> bring the cups"))
        ;; nothing but the date on it: the line goes
        (is string= "Words" (after "C-u C-c C-s" "SCHEDULED: <2026-11-26 Thu>"))))))

(define-test (org planning-line-closed-goes-with-a-date)
  (flet ((with (line keyword text) (tuatara.defaults::org-planning-line-with line keyword text)))
    (is string= "SCHEDULED: <2026-12-01 Tue> note"
        (with "CLOSED: [2026-11-20 Fri 10:00] note" "SCHEDULED" "<2026-12-01 Tue>"))
    (is string= "CLOSED: [2026-11-20 Fri 10:00]"
        (with "CLOSED: [2026-11-20 Fri 10:00] DEADLINE: <2026-11-26 Thu>" "DEADLINE" nil))
    (is string= "DEADLINE: <2026-12-01 Tue>" (with "" "DEADLINE" "<2026-12-01 Tue>"))
    (false (with "DEADLINE: <2026-11-26 Thu>" "DEADLINE" nil))))

(define-test (org range-of-days-typed-backwards)
  (is string= "<2026-11-09 Mon>--<2026-11-11 Wed>"
      (tuatara.defaults::org-read-several-dates "2026-11-11--2026-11-09" (tuatara.defaults::day-number 2026 11 1))))

;;; Clock tables

(defun clocktable-made (parameters &key (before "") (under "* Trees~%** Rimu~%~a*** Cone~%~a"))
  "The text an Org note leaves after its clock table of PARAMETERS is made: UNDER
with a clock of one hour under each ~a of it, BEFORE before it."
  (let* ((clock (format nil ":LOGBOOK:~%CLOCK: [2026-10-02 Fri 08:00]--[2026-10-02 Fri 09:00] =>  1:00~%:END:~%"))
         (text (format nil "~a* Other~%~a~?#+BEGIN: clocktable ~a~%old~%#+END:~%" before clock under (list clock clock)
                       parameters))
         (line (count #\Newline (subseq text 0 (search "#+BEGIN: clock" text)))))
    (multiple-value-bind (f editor)
        (run-keys (format nil "M-x o r g - m o d e RET C-u ~a j C-c C-c" (typed-keys (princ-to-string line))) :text text :width 160 :height 40)
      (values (session-text editor) f))))

(define-modal-test (org clocktable-scopes)
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 40 15 2 10 2026)))
    (flet ((titles (parameters)
             (let ((text (clocktable-made parameters)))
               (loop for title in '("Other" "Trees" "Rimu" "Cone")
                     when (cl-ppcre:scan (format nil "(?m)^\\|[^\\n]*~a" title) text) collect title))))
      (is equal '("Other" "Trees" "Rimu" "Cone") (titles ":maxlevel 4"))
      (is equal '("Other" "Trees" "Rimu" "Cone") (titles ":maxlevel 4 :scope file"))
      (is equal '("Other" "Trees" "Rimu" "Cone") (titles ":maxlevel 4 :scope nil"))
      (is equal '("Cone") (titles ":maxlevel 4 :scope subtree"))
      (is equal '("Trees" "Rimu" "Cone") (titles ":maxlevel 4 :scope tree"))
      (is equal '("Trees" "Rimu" "Cone") (titles ":maxlevel 4 :scope tree1"))
      (is equal '("Rimu" "Cone") (titles ":maxlevel 4 :scope tree2"))
      ;; no headline of that level above the block: the one it is under
      (is equal '("Cone") (titles ":maxlevel 4 :scope tree7")))
    ;; a scope no clock table knows leaves the block as it was, and says so
    (multiple-value-bind (text f) (clocktable-made ":scope subtre")
      (true (search (format nil ":scope subtre~%old~%#+END:") text))
      (true (tuatara.frontend.fake:fake-frame-showing f "not one it knows")))
    (multiple-value-bind (text f) (clocktable-made ":scope subtre :step day :block today")
      (true (search (format nil ":block today~%old~%#+END:") text))
      (true (tuatara.frontend.fake:fake-frame-showing f "not one it knows")))))

(define-modal-test (org clocktable-of-no-files-is-empty)
  ;; a scope whose files are none gives a table of no time, never the block's own file's
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 40 15 2 10 2026))
        (tuatara.defaults::*org-agenda-files* '()))
    (dolist (scope '("agenda" "(\"/etc/hostname\")"))
      (let ((text (clocktable-made (format nil ":scope ~a" scope))))
        (true (search "*Total time*" text) "~a" scope)
        (false (search "1:00*" text) "~a" scope)
        (false (cl-ppcre:scan "(?m)^\\|[^\\n]*Trees" text) "~a" scope)))))

(define-modal-test (org clocktable-steps-passed-over-do-not-count)
  ;; with no :tstart, the days before the first clock are passed over and none counts as a table written
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 40 15 2 10 2026)))
    (multiple-value-bind (text f) (clocktable-made ":step day :stepskip0 t :tend \"<2026-10-05 Mon>\"")
      (is = 1 (cl-ppcre:count-matches "Daily report" text))
      (true (search "Daily report: [2026-10-02 Fri]" text))
      (false (tuatara.frontend.fake:fake-frame-showing f "stops at")))
    ;; a time given alone is in every step, as it was
    (let ((text (clocktable-made ":step day :stepskip0 t :tstart \"<2026-10-01 Thu>\" :tend \"<2026-10-04 Sun>\""
                                 :before (format nil "* Alone~%CLOCK: => 0:30~%"))))
      (is = 3 (cl-ppcre:count-matches "Daily report" text)))))

(define-test (org numbers-of-any-length-read-in-time)
  (let ((digits (make-string 300000 :initial-element #\7))
        (start (thread-cpu-time)))
    (is equal (concatenate 'string digits ".") (tuatara.defaults::org-bullet-after (concatenate 'string digits ".")))
    (true (tuatara.defaults::clocktable-rows-for '() (list :narrow (concatenate 'string digits "!"))))
    (is < (* 2 internal-time-units-per-second) (- (thread-cpu-time) start))
    (is equal "10." (tuatara.defaults::org-bullet-after "9."))))

(define-modal-test (org clock-goto-shows-the-item-clocked)
  ;; a clock started on a list item with a checkbox: there, not to the headline above it
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "items.org" dir)))
          (tuatara.defaults::*org-clock* nil))
      (alexandria:write-string-into-file
       (format nil "* Errands~%- [ ] milk~%- [ ] bread~%  :LOGBOOK:~%  CLOCK: [2026-10-26 Mon 14:40]~%  :END:~%") file)
      (unwind-protect
           (let ((tuatara-user:*org-agenda-files* (list file))
                 (tuatara.defaults::*org-now* (encode-universal-time 0 55 14 26 10 2026)))
             (is string= "- [ ] bread"
                 (org-line-of-point (nth-value 1 (run-keys "C-x a j" :width 80 :height 12)))))
        (setf tuatara.defaults::*org-clock* nil)
        (let ((buffer (tuatara.buffer:find-buffer "items.org")))
          (when buffer (tuatara.buffer:buffer-mark-saved buffer) (tuatara.buffer:kill-buffer buffer)))))))

;;; The agenda

(define-modal-test (org calendar-day-kept-for-an-agenda-in-the-background)
  ;; with large agenda files (here: any) the agenda asked for from the calendar comes later, point on the day asked
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "day.org" dir)))
           (tuatara.defaults::*org-agenda-files* (list file))
           (tuatara.defaults::*org-now* (encode-universal-time 0 0 8 25 11 2026))
           (tuatara.defaults::*org-agenda-at-once* 0)
           (points '()))
      (alexandria:write-string-into-file (format nil "* TODO Tea~%SCHEDULED: <2026-11-27 Fri>~%") file)
      (sb-int:encapsulate 'tuatara.defaults::org-agenda-start-refresh 'points-asked
                          (lambda (f buffer &rest arguments)
                            (push (getf arguments :point) points)
                            (apply f buffer arguments)))
      (unwind-protect (run-keys "M-x c a l e n d a r RET l l a" :width 100 :height 30)
        (sb-int:unencapsulate 'tuatara.defaults::org-agenda-start-refresh 'points-asked))
      (true (member (list :day (tuatara.defaults::day-number 2026 11 27)) points :test #'equal) "~s" points))))

;;; Tags and list items

(define-test (org tags-and-item-tags-as-their-patterns-have-them)
  ;; read by hand, from the line's end and from its "::": the same as the patterns they are defined by
  (let ((tags (cl-ppcre:create-scanner "[ \\t]+(:[\\w@#%:]+:)[ \\t]*$"))
        (last-mark (cl-ppcre:create-scanner "^(.*)[ \\t]+::(?:[ \\t]+|$)"))
        (first-mark (cl-ppcre:create-scanner "^.*?[ \\t]+::(?:[ \\t]+|$)"))
        (state (sb-ext:seed-random-state 23)))
    (dotimes (i 40000)
      (let* ((text (map-into (make-string (random 12 state)) (lambda () (char ":: 	aé_-" (random 8 state)))))
             (size (length text)))
        (multiple-value-bind (start end rs re) (cl-ppcre:scan tags text)
          (declare (ignore end))
          (let ((wanted (and start (list start (aref rs 0) (aref re 0))))
                (given (remove nil (multiple-value-list (tuatara.defaults::org-tags-at-end text 0 size)))))
            (unless (equal wanted given) (is equal wanted given "~s" text))))
        (flet ((mark (end) (and end (- (length (string-right-trim '(#\Space #\Tab) (subseq text 0 end))) 2))))
          (let ((wanted (list (mark (nth-value 1 (cl-ppcre:scan last-mark text)))
                              (mark (nth-value 1 (cl-ppcre:scan first-mark text)))))
                (given (list (tuatara.defaults::org-item-tag-mark text 0 size :from-end t)
                             (tuatara.defaults::org-item-tag-mark text 0 size))))
            (unless (equal wanted given) (is equal wanted given "~s" text))))))
    (true t)))

(define-test (org long-runs-of-blanks-parsed-in-time)
  ;; a heading or a list item with a long run of blanks takes time in step with it
  (let ((blanks (make-string 60000 :initial-element #\Space)))
    (dolist (form '("* a~ab~%" "- a~ab~%" "- a :: b~ac~%"))
      (let ((text (format nil form blanks)) (start (thread-cpu-time)))
        (true (tuatara.defaults::org-parse text))
        (is < (* 2 internal-time-units-per-second) (- (thread-cpu-time) start) "~a" form)))))

(define-test (org numbered-items-keep-their-words-before-colons)
  ;; a numbered item has no tag: " :: " is text in it
  (flet ((words (text)
           (let* ((tree (tuatara.defaults::org-parse text))
                  (paragraph (tuatara.defaults::org-node-at
                              tree (search "bar" text)
                              (lambda (node) (eq (tuatara.defaults::org-node-type node) 'tuatara.defaults::paragraph)))))
             (subseq text (tuatara.defaults::org-node-begin paragraph) (tuatara.defaults::org-node-end paragraph)))))
    (is string= "foo :: bar" (words "1. foo :: bar"))
    (is string= "bar" (words "- foo :: bar"))
    (is string= "b :: bar" (words "- a :: b :: bar"))))

;;; Formulas and pictures

(define-test (org-internals formula-preamble-follows-trust)
  ;; a note's own LaTeX lines are drawn with while it is trusted, and no longer, whatever was kept before
  (let* ((buffer (org-internals-buffer (format nil "#+latex_header: \\usepackage{kea}~%* Notes~%$x^2$~%")))
         (trusted nil))
    (flet ((own-p () (and (search "usepackage{kea}" (tuatara.defaults::org-formula-preamble buffer)) t)))
      (sb-int:encapsulate 'tuatara.defaults::org-file-trusted-p 'trust-for-test
                          (lambda (f buffer) (declare (ignore f buffer)) trusted))
      (unwind-protect
           (progn
             (false (own-p))
             (setf trusted t)
             (true (own-p))
             (setf trusted nil)
             (false (own-p))
             (setf trusted t)
             (own-p)
             (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer) "more")
             (setf trusted nil)
             (false (own-p))
             (let ((tuatara.defaults::*formula-preamble* "\\usepackage{tui}"))
               (true (search "tui" (tuatara.defaults::org-formula-preamble buffer)))))
        (sb-int:unencapsulate 'tuatara.defaults::org-file-trusted-p 'trust-for-test)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (org-internals formula-preamble-kept-when-cut-in-a-character)
  ;; the stretch looked through ends inside a character: what was read is still kept across an edit below
  (let* ((reach tuatara.defaults::*org-formula-header-reach*)
         (buffer (org-internals-buffer (concatenate 'string (make-string (1- reach) :initial-element #\a) "éé")))
         (reads 0))
    (tuatara.defaults::org-formula-preamble buffer)
    (sb-int:encapsulate 'tuatara.buffer:buffer-string 'cut-preamble-reads
                        (lambda (f &rest arguments) (incf reads) (apply f arguments)))
    (unwind-protect
         (progn (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer) "more")
                (tuatara.defaults::org-formula-preamble buffer)
                (is = 0 reads))
      (sb-int:unencapsulate 'tuatara.buffer:buffer-string 'cut-preamble-reads)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org narrow-pictures-resized)
  ;; each step is at least a pixel or a whole percent, down to one
  (flet ((resized (written shown steps) (tuatara.defaults::org-resized-width written shown steps)))
    (is = 2/100 (resized 1/100 10 1))
    (is = 3/100 (resized 2/100 10 1))
    (is = 5/100 (resized 2/100 10 3))
    (is = 1/100 (resized 2/100 10 -1))
    (is = 1/100 (resized 1/100 10 -1))
    (is = 2 (resized nil 1 1))
    (is = 1 (resized nil 2 -1))
    (is = 60/100 (resized 1/2 10 1))
    (is = 480 (resized nil 400 1))))

;;; Keys of an imported template's fields

(define-test (template-import labels-of-other-words-keep-apart)
  ;; two fields whose labels begin alike are two places, and letters with accents keep their letter
  (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
    (flet ((key (label) (tuatara.defaults::template-field-key label)))
      (is string= "name_of_the_first" (key "Name of the first applicant"))
      (is string= "name_of_the_first_2" (key "Name of the first witness"))
      (is string= "name_of_the_first_3" (key "Name of the first owner"))
      (is string= "name_of_the_first_2" (key "[Enter name of the first witness]"))
      (is string= "arende_pa_kon" (key "Ärende på kön"))
      (is string= "gade_aeble" (key "Gade æble"))
      (is string= "case_2" (key "Case 2"))
      (is string= "case" (key "Case"))
      (is string= "field" (key "Имя"))
      (is string= "field_2" (key "Город"))
      (is string= "field" (key "имя:")))))
