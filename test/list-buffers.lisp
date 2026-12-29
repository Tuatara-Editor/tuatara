;;;; test/list-buffers.lisp --- The buffers commands fill: one fill, one refresh, kept current, one quit.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test list-buffers
  :description "The lists, help and reports commands make are filled one way (set-made-text,
render-pieces), their faces found by halves; r, g r and revert-buffer make each again, q leaves each
alike; *Buffers* keeps its marks across a refresh and follows the buffers' changes while shown, *Jobs*
is filled again only when the jobs have changed.")

(defparameter *list-modes*
  '(buffers-mode jobs-mode help-mode org-agenda-mode calendar-mode rimu-mode rimu-trash-mode font-list-mode
    xref-mode about-mode backtrace-mode code-files-mode pdf-attachments-mode)
  "The major modes of the buffers commands make, which every list's keys reach.")

(defun list-key-binding (mode keys)
  "What KEYS run in the buffers of major mode MODE, by its keymap and those of the modes it is made from."
  (tuatara.command:lookup-key (tuatara.modes:mode-keymap (find (symbol-name mode) (tuatara.modes:mode-names)
                                                                :key #'symbol-name :test #'string=))
                              (tuatara.frontend:parse-key-sequence keys)))

(defun list-line (editor name)
  "The line of the current buffer of EDITOR that holds NAME."
  (find-if (lambda (l) (search name l)) (uiop:split-string (session-text editor) :separator '(#\Newline))))

(define-test (list-buffers same-keys-everywhere)
  ;; one refresh and one quit, the same keys in every list; the copies are gone
  (run-keys "" :text "")
  (dolist (mode *list-modes*)
    (is eq 'tuatara.defaults::revert-buffer (list-key-binding mode "r") "r in ~(~a~)" mode)
    (is eq 'tuatara.defaults::revert-buffer (list-key-binding mode "g r") "g r in ~(~a~)" mode)
    (is eq 'tuatara.defaults::quit-window (list-key-binding mode "q") "q in ~(~a~)" mode))
  (dolist (gone '("BUFFERS-QUIT" "JOBS-QUIT" "HELP-QUIT" "ORG-AGENDA-QUIT" "CALENDAR-EXIT" "RIMU-QUIT"
                  "BUFFERS-REFRESH" "JOBS-REFRESH" "FONT-LIST-REFRESH" "RIMU-REFRESH" "RIMU-TRASH-REFRESH"
                  "ORG-AGENDA-REFRESH"))
    (false (tuatara.command:command-symbol gone) "~(~a~) is no command" gone))
  ;; the list of fonts copies as git rewind does, so that w is left to move by words
  (is eq 'tuatara.defaults::font-list-copy (list-key-binding 'font-list-mode "C-c w"))
  (is eq nil (list-key-binding 'font-list-mode "w")))

(defun binding-or-nil (mode keys)
  "What KEYS run in MODE's buffers, NIL when nothing."
  (let ((binding (list-key-binding mode keys)))
    (and (not (member binding '(nil :undefined))) binding)))

(define-test (list-buffers every-list-has-a-kind)
  ;; a list names its kind (declare-list-kind) and its keys follow; none binds h to quit by itself
  (run-keys "" :text "")
  (let ((modes (tuatara.modes:mode-names)))
    (flet ((mode-named (name) (find name modes :key #'symbol-name :test #'string=)))
      ;; the lists the owner named, and the kind each is
      (dolist (entry '(("BUFFERS-MODE" :manager) ("CACHE-LIST-MODE" :manager) ("BOOKMARKS-MODE" :manager)
                       ("RIMU-TRASH-MODE" :manager) ("GIT-REFS-MODE" :entries) ("PACKAGES-MODE" :manager)
                       ("FACE-LIST-MODE" :entries) ("XREF-MODE" :entries) ("REGISTERS-MODE" :manager)
                       ("JOBS-MODE" :manager) ("GPG-KEYS-MODE" :manager) ("AUTO-SAVES-MODE" :manager)
                       ("REDACTIONS-MODE" :entries) ("LATEX-ERRORS-MODE" :entries) ("DIAGNOSTICS-MODE" :entries)
                       ("GIT-BLAME-MODE" :entries) ("GIT-LOG-MODE" :drill-down)
                       ("GIT-STATUS-MODE" :plain) ("HELP-MODE" :text) ("MAN-MODE" :text) ("ABOUT-MODE" :text)))
        (destructuring-bind (name kind) entry
          (let ((mode (mode-named name)))
            (is eq kind (tuatara.defaults::list-kind mode) "kind of ~a" name)
            (is eq 'tuatara.defaults::quit-window (binding-or-nil mode "q") "q in ~a" name)
            (let ((h (binding-or-nil mode "h")) (c (binding-or-nil mode "C-b")) (l (binding-or-nil mode "l")))
              (ecase kind
                (:manager (is eq 'tuatara.defaults::list-fold-heading h)
                 (is eq 'tuatara.defaults::list-fold-heading c)
                 (is eq 'tuatara.defaults::list-visit l))
                (:entries (is eq nil h) (is eq nil c) (is eq 'tuatara.defaults::list-visit l))
                (:drill-down (is eq 'tuatara.defaults::quit-window h) (is eq 'tuatara.defaults::quit-window c)
                 (is eq 'tuatara.defaults::list-visit l))
                (:plain (is eq nil h) (is eq nil c))
                (:text (is eq nil h) (is eq nil c) (is eq nil l)))))))
      ;; every list of marked entries declares a kind, and only a drill-down goes back by h
      (dolist (mode modes)
        (when (and (subtypep mode 'tuatara.defaults::marked-list-mode)
                   (not (member (symbol-name mode) '("MARKED-LIST-MODE" "SECTIONED-LIST-MODE") :test #'string=)))
          (true (tuatara.defaults::list-kind mode) "~(~a~) declares no kind" mode))
        (when (eq (binding-or-nil mode "h") 'tuatara.defaults::quit-window)
          (is eq :drill-down (tuatara.defaults::list-kind mode) "h quits in ~(~a~) without a kind saying so" mode)))
      ;; the tutor is text too
      (is eq nil (binding-or-nil (mode-named "TUATARA-TUTOR-MODE") "h")))))

(define-test (list-buffers old-manager-names-are-gone)
  ;; the managers have one name each; buffers and list-cache were removed
  (run-keys "" :text "")
  (dolist (name '("BUFFERS" "LIST-CACHE"))
    (false (tuatara.command:command-symbol name) "~a is no longer a command" name))
  (dolist (name '("BUFFER-MANAGER" "CACHE-MANAGER"))
    (true (tuatara.command:command-symbol name) "~a is a command" name)))

(define-test (list-buffers spans-found-by-halves)
  ;; the faces shown between two places are those a look at every span finds, overlapping ones too
  (let ((b (tuatara.buffer:make-buffer "spans-test")))
    (unwind-protect
         (let* ((text (make-string 2000 :initial-element #\x))
                (spans (sort (loop repeat 300
                                   for start = (random 1990)
                                   collect (list start (+ start 1 (random (if (zerop (random 5)) 400 10)))
                                                 (nth (random 3) '(:type :keyword :comment))))
                             #'< :key #'first)))
           (tuatara.defaults::set-made-text b text :spans spans)
           (true (tuatara.buffer:buffer-local b :read-only))
           (false (tuatara.buffer:buffer-modified-p b))
           (dotimes (i 200)
             (let* ((from (random 2000)) (to (+ from (random 300))))
               (is equal (remove-if-not (lambda (span) (and (< (first span) to) (> (second span) from))) spans)
                   (tuatara.defaults::made-spans-between b from to))))
           ;; the spans kept as given, not copied: a list of 20,000 rows of 10 octets, each with a span, made in
           ;; under 80 octets a row, its text, the vector of its spans and of their ends (as before they were moved)
           (let* ((count 20000)
                  (text (with-output-to-string (out) (dotimes (i count) (format out "row ~5,'0d~%" i))))
                  (spans (loop for i below count collect (list (* 10 i) (+ 3 (* 10 i)) :keyword)))
                  (octets (loop repeat 3
                                minimize (let ((before (bytes-consed)))
                                           (tuatara.defaults::set-made-text b text :spans spans)
                                           (- (bytes-consed) before)))))
             (true (< octets (* 80 count)) "~:d octets for ~:d rows with spans" octets count))
           ;; spans given out of order are put in order of their starts
           (tuatara.defaults::set-made-text b "abcdef" :spans '((4 6 :type) (0 2 :keyword)))
           (is equal '((0 2 :keyword) (4 6 :type)) (tuatara.defaults::made-spans-between b 0 6))
           ;; pieces: octets, faces, buttons and keys over a face
           (multiple-value-bind (text spans buttons)
               (tuatara.defaults::pieces-text (list "é" (cons "ab" :type) (list "cd" :keyword 'push-button)
                                                    (list (tuatara.command:substitute-command-keys "go \\`C-x' on"
                                                                                                   :marks t) :comment))
                                              :keys t)
             (is string= "éabcdgo C-x on" text)
             (is equal '((2 4 :type) (4 6 :keyword) (6 15 :comment) (9 12 :help-key-binding)) spans)
             (is equal '((4 6 push-button)) buttons)))
      (tuatara.buffer:kill-buffer b))))

(define-test (list-buffers table-columns)
  ;; the table helper lays out *Buffers*' and *Jobs*' titles and rows as they were written by hand
  (flet ((text (pieces) (tuatara.defaults::pieces-text pieces)))
    (is string= (format nil " MR   W ~18a ~9@a ~16a Filename/Process~% --   - ~18a ~9@a ~16a ----------------~%"
                        "Name" "Size" "Mode" "----" "----" "----")
        (text (tuatara.defaults::table-heading-pieces tuatara.defaults::*buffers-columns*)))
    (is string= (format nil " M ~26a Job~% - ~26a ---~%" "State" "-----")
        (text (tuatara.defaults::table-heading-pieces tuatara.defaults::*jobs-columns*)))
    (is string= (format nil "D*%     a-name-longer-t... ~9@a Fundamental      ~%" "12,345")
        (text (tuatara.defaults::table-row-pieces tuatara.defaults::*buffers-columns*
                                                  (list "D*%"
                                                        ""
                                                        "a-name-longer-than-the-column"
                                                        "12,345"
                                                        "Fundamental"
                                                        ""))))
    ;; a shaded column's face covers the spaces either side of it
    (multiple-value-bind (text spans)
        (tuatara.defaults::pieces-text (tuatara.defaults::table-row-pieces tuatara.defaults::*jobs-columns*
                                                                          (list " D" (cons "Sorting 42%" :job-queued)
                                                                                (cons "Sorting" :list-deletion))))
      (is string= (format nil " D ~26a Sorting~%" "Sorting 42%") text)
      (is equal '((2 30 :job-queued) (30 37 :list-deletion)) spans))))

(define-test (list-buffers marks-sections-questions)
  ;; marks kept by their keys, the first marked first; those of entries gone dropped
  (let ((list (tuatara.buffer:make-buffer (tuatara.buffer:unique-buffer-name "*marks test*"))))
    (unwind-protect
         (progn
           (tuatara.defaults::set-entry-mark list "b" :marked)
           (tuatara.defaults::set-entry-mark list "a" :marked)
           (tuatara.defaults::set-entry-mark list "c" :deletion)
           (is equal '("b" "a") (tuatara.defaults::list-marked list :marked))
           (is eq :deletion (tuatara.defaults::entry-mark list "c"))
           (tuatara.defaults::keep-list-marks list '("a" "c"))
           (is equal '("a") (tuatara.defaults::list-marked list :marked))
           (is eq nil (tuatara.defaults::entry-mark list "b"))
           (tuatara.defaults::set-entry-mark list "c" nil)
           (is equal '(("a" . :marked)) (tuatara.defaults::list-marks list)))
      (tuatara.buffer:kill-buffer list)))
  ;; sections in the order of their first items, or sorted, one put first and one last
  (flet ((numbers (sections) (mapcar (lambda (section) (cons (car section) (mapcar #'car (cdr section)))) sections)))
    (let ((items '((1 . "/b/") (2 . :home) (3 . "/a/") (4 . "/b/") (5 . :none))))
      (is equal '((:home 2) ("/b/" 1 4) ("/a/" 3) (:none 5))
          (numbers (tuatara.defaults::group-sections items #'cdr :first :home :last :none)))
      (is equal '((:home 2) ("/a/" 3) ("/b/" 1 4) (:none 5))
          (numbers (tuatara.defaults::group-sections items #'cdr :first :home :last :none :order #'string<)))))
  ;; the questions asked before acting on entries
  (is string= "Delete the bookmark x" (tuatara.defaults::list-question "Delete" "bookmark" '("x")))
  (is string= "Kill the 2 buffers of y" (tuatara.defaults::list-question "Kill" "buffer" '("x" "z") :after "of y"))
  (multiple-value-bind (question details)
      (tuatara.defaults::list-question "Copy" "file" '("a" "b") :the nil :where "in 2 directories" :after "to:")
    (is string= "Copy 2 files to:" question)
    (is string= "They are in 2 directories." details))
  ;; where they are named by a directory whose name has a line end in it: one line
  (is string= "They are in /a^Jy: b/."
      (nth-value 1 (tuatara.defaults::list-question "Copy" "file" '("a" "b") :where (format nil "in /a~%y: b/"))))
  (is string= "Delete 2 entries" (tuatara.defaults::list-question "Delete" "entry" '("x" "z") :the nil))
  (is string= "a" (tuatara.defaults::list-question nil "file" '("a") :the nil))
  ;; a name that is no text is shown as it prints, its control characters written out like a text's
  (is string= "Empty the register b" (tuatara.defaults::list-question "Empty" "register" '(#\b)))
  (is string= "Empty the register ^A" (tuatara.defaults::list-question "Empty" "register" (list (code-char 1))))
  (is string= "b, 4 and x" (tuatara.defaults::names-shown '(#\b 4 "x") :separator :words)))

(define-test (list-buffers ask-list-question-passes-the-details)
  ;; the asker gets the question with its end, then the caller's arguments, and the details as :details
  (let ((tuatara.defaults::*list-hidden-count* 1) (tuatara.defaults::*list-folded-count* 0))
    (flet ((asker (prompt &key initial details) (list prompt initial details)))
      (is equal '("Delete the 3 keys for good?" nil "1 of them is hidden by the filter.")
          (tuatara.defaults::ask-list-question (asker :end " for good?")
            (tuatara.defaults::list-question "Delete" "key" '("a" "b" "c"))))
      (is equal '("Delete the 3 keys " "x" "1 of them is hidden by the filter.")
          (tuatara.defaults::ask-list-question (asker :end " ")
            (tuatara.defaults::list-question "Delete" "key" '("a" "b" "c"))
            :initial "x")))))

(define-test (list-buffers question-short-counts-in-details)
  ;; what a filter or a fold hides is said in the question's details, never on its line
  (let ((tuatara.defaults::*list-hidden-count* 1) (tuatara.defaults::*list-folded-count* 0))
    (multiple-value-bind (question details) (tuatara.defaults::list-question "Delete" "key" '("a" "b" "c"))
      (is string= "Delete the 3 keys" question)
      (false (search "hidden" question))
      (is string= "1 of them is hidden by the filter." details)))
  (let ((tuatara.defaults::*list-hidden-count* 0) (tuatara.defaults::*list-folded-count* 2))
    (is string= (format nil "2 of them are in folded sections.~%~%Mine.")
        (nth-value 1 (tuatara.defaults::list-question "Delete" "key" '("a" "b" "c") :details "Mine."))))
  (is eq nil (nth-value 1 (tuatara.defaults::list-question "Delete" "key" '("a")))))

(define-test (list-buffers names-shown-and-how-many-more)
  ;; the first names of a list and how many more, said one way everywhere
  (let* ((names (loop for i below 25 collect (format nil "n~d" i)))
         (lines (uiop:split-string (tuatara.defaults::names-shown names) :separator '(#\Newline))))
    (is = 21 (length lines))
    (is string= "n19" (nth 19 lines))
    (is string= "and 5 more" (car (last lines))))
  (is string= "a, b and c" (tuatara.defaults::names-shown '("a" "b" "c") :separator :words))
  (is string= "a, b, c and 2 more" (tuatara.defaults::names-shown '("a" "b" "c" "d" "e") :most 3 :separator :words))
  (is string= "a, b, c and d" (tuatara.defaults::names-shown '("a" "b" "c" "d") :most 3 :separator :words))
  (is eq nil (tuatara.defaults::names-shown '()))
  ;; a wipe of 5000 files names 20 of them
  (with-test-directory (dir)
    (let ((paths (loop for i below 5000 collect (namestring (merge-pathnames (format nil "f~d" i) dir))))
          (asked nil))
      (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'recorded
                          (lambda (function prompt &key details)
                            (declare (ignore function))
                            (setf asked (list prompt details))
                            nil))
      (unwind-protect (false (tuatara.defaults::confirm-wipe paths))
        (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'recorded))
      (is string= "Wipe 5000 files for good?" (first asked))
      (is = 20 (count-if (lambda (line) (search "/f" line))
                         (uiop:split-string (second asked) :separator '(#\Newline))))
      (true (search "and 4980 more" (second asked))))))

;; A newline or a direction control in a name would make the files beside a question read as other files.
(define-test (list-buffers names-in-a-question-hide-nothing)
  (with-test-directory (dir)
    (let ((paths (list (namestring (merge-pathnames "one" dir))
                       (format nil "~atwo~%three~cfdp.exe" (namestring dir) (code-char #x202E))))
          (asked nil))
      (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'recorded
                          (lambda (function prompt &key details)
                            (declare (ignore function prompt))
                            (setf asked details)
                            nil))
      (unwind-protect (tuatara.defaults::confirm-wipe paths)
        (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'recorded))
      (true (search "two^Jthree<202E>fdp.exe" asked))
      (false (find (code-char #x202E) asked))))
  (is string= "a^Jb and c<202E>" (tuatara.defaults::names-shown (list (format nil "a~%b") (format nil "c~c" (code-char #x202E)))
                                                            :separator :words)))

(define-modal-test (list-buffers buffers-refreshed-with-marks)
  (dolist (b (copy-list tuatara.buffer:*buffers*))
    (unless (string= (tuatara.buffer:buffer-name b) "*scratch*") (tuatara.buffer:kill-buffer b)))
  (let ((one (tuatara.buffer:make-buffer "one" :text "1"))
        (two (tuatara.buffer:make-buffer "two" :text "2")))
    (unwind-protect
         (progn
           ;; r, g r and M-x revert-buffer make the list again, its marks kept
           (dolist (refresh '("r" "g r" "M-x r e v e r t - b u f f e r RET"))
             (let ((version nil))
               (multiple-value-bind (f editor)
                   (fresh-list-session (list "C-x C-b C-s o n e RET m g g C-s t w o RET d"
                                             (lambda () (setf version (tuatara.buffer:buffer-version (tuatara.buffer:find-buffer "*Buffers*"))))
                                             refresh)
                                       :width 100 :height 16)
                 (declare (ignore f))
                 (is string= "*Buffers*" (current-name editor))
                 (false (eq version (tuatara.buffer:buffer-version (tuatara.buffer:find-buffer "*Buffers*"))) "~a fills again" refresh)
                 (true (uiop:string-prefix-p "  >" (list-line editor "one")) "~a keeps >" refresh)
                 (true (uiop:string-prefix-p "  D"
                                             (list-line editor "two")) "~a keeps D: ~a" refresh (session-text editor))
                 (false (search "visits no file" (or (tuatara.command:editor-message editor) ""))))))
           ;; q leaves it
           (is string= "*scratch*" (current-name (nth-value 1 (fresh-list-session "C-x C-b q")))))
      (dolist (b (list one two)) (when (tuatara.command:live-buffer-p b) (tuatara.buffer:kill-buffer b)))
      (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l))))))

(define-modal-test (list-buffers buffers-follow-changes)
  ;; *Buffers* shown in a window follows what another window does: a buffer changed shows *, its size
  (dolist (b (copy-list tuatara.buffer:*buffers*))
    (unless (string= (tuatara.buffer:buffer-name b) "*scratch*") (tuatara.buffer:kill-buffer b)))
  (let ((notes (tuatara.buffer:make-buffer "notes" :text "12345")))
    (unwind-protect
         (multiple-value-bind (f editor)
             (fresh-list-session "C-x C-b C-s n o t e s RET m C-x 2 C-x o C-x b n o t e s RET i x y C-g"
                                 :width 100 :height 24)
           (declare (ignore f editor))
           (let ((line (find-if (lambda (l) (search "notes" l))
                                (uiop:split-string (tuatara.buffer:buffer-string (tuatara.buffer:find-buffer "*Buffers*"))
                                                   :separator '(#\Newline)))))
             (true (uiop:string-prefix-p "  >*" line) "~s" line)
             (true (search "      7 Fundamental" line) "~s" line)))
      (when (tuatara.command:live-buffer-p notes) (tuatara.buffer:kill-buffer notes))
      (let ((l (tuatara.buffer:find-buffer "*Buffers*"))) (when l (tuatara.buffer:kill-buffer l))))))

(define-modal-test (list-buffers jobs-filled-when-changed)
  ;; *Jobs* shown is not filled again while nothing changes
  (let ((versions '()))
    (flet ((note () (push (tuatara.buffer:buffer-version (tuatara.buffer:find-buffer "*Jobs*")) versions)))
      (multiple-value-bind (f editor)
          (run-keys (list "M-x j o b s - m a n a g e r RET" #'note "j" :tick "k" :tick "j" #'note "r" #'note)
                    :text "x" :width 150 :height 12)
        (declare (ignore f))
        (is string= "*Jobs*" (current-name editor))
        (destructuring-bind (after-r after-moves first) versions
          (is eq first after-moves)
          (false (eq after-moves after-r))))))
  ;; and is when the jobs change: the replacements listed, then gone once done
  (let ((tuatara.defaults::*rewrite-piece-hook* (lambda () (sleep 0.2)))
        (seen nil))
    (with-background ()
      (multiple-value-bind (f editor)
          (run-keys (list "% r r a / b RET % r r b / c RET M-x j o b s - m a n a g e r RET"
                          (lambda () (setf seen (search "Replacing" (session-text tuatara.command:*editor*))))
                          (lambda () (loop repeat 400
                                           until (search "No jobs in the background"
                                                         (session-text tuatara.command:*editor*))
                                           do (tuatara.command::run-tick-functions tuatara.command:*editor*)
                                              (sleep 0.05)))
                          :tick "j")
                    :text "a a a" :width 150 :height 12)
        (declare (ignore f))
        (true seen)
        (true (search "No jobs in the background" (session-text editor)))))))

(define-test (list-buffers job-ending-while-listed)
  ;; a job that ends just as *Jobs* is filled does not stay listed: the list is made again
  (let* ((taken nil)
         (job (tuatara.defaults::%make-hash-job :what "a sum" :then (lambda (job) (setf taken job))))
         (tuatara.runtime:*jobs* (list job))
         (ended nil))
    (sb-int:encapsulate 'tuatara.defaults::jobs-entries 'ends-the-job
                        (lambda (function)
                          (prog1 (funcall function)
                            (unless ended
                              (setf ended t
                                    (tuatara.runtime:job-status job) :done)))))
    (unwind-protect
         (with-messages-said (said)
           (multiple-value-bind (f editor)
               (run-keys (list "M-x j o b s - m a n a g e r RET" :tick :tick) :text "x" :width 100 :height 12)
             (declare (ignore f))
             (is string= "*Jobs*" (current-name editor))
             (true (search "No jobs in the background" (session-text editor))))
           ;; the job made here is taken in as one of the program's is, with nothing wrong said
           (is eq job taken)
           (false (search "Error in" (said)) "~a" (said)))
      (sb-int:unencapsulate 'tuatara.defaults::jobs-entries 'ends-the-job)
      (tuatara.runtime:forget-job job))))

(defvar *list-test-value* 1
  "A value the help shown in a test describes, changed while it is shown.")

(define-modal-test (list-buffers help-made-again)
  ;; help made from what it describes is made again by r, from what that is now; q leaves it
  (setf *list-test-value* 1)
  (multiple-value-bind (f editor)
      (run-keys (list (lambda () (tuatara.defaults::show-help (lambda () (format nil "Value: ~d~%" *list-test-value*))))
                      "C-x o"
                      (lambda () (setf *list-test-value* 2))
                      "r")
                :width 80 :height 20)
    (declare (ignore f))
    (is string= "*Help*" (current-name editor))
    (is string= (format nil "Value: 2~%") (session-text editor)))
  (multiple-value-bind (f editor) (run-keys "C-h k C-f C-x o q" :width 80 :height 20)
    (declare (ignore f))
    (is string= "*scratch*" (current-name editor))
    (is = 1 (length (tuatara.command:editor-windows editor))))
  ;; its faces: the keys named, in :help-key-binding, found as before (two columns in, where help wraps)
  (multiple-value-bind (f editor) (run-keys "C-h k C-f" :width 90 :height 30)
    (declare (ignore editor))
    (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "Keys: ")
      (let ((row (position-if (lambda (line) (search "Keys: " line)) screen)))
        (is equal '((8 9 :help-key-binding) (11 14 :help-key-binding) (16 23 :help-key-binding))
            (aref spans row))))))

(define-modal-test (list-buffers agenda-made-again)
  (with-test-directory (dir)
    (let* ((source (asdf:system-relative-pathname :tuatara "test/org/agenda/"))
           (tasks (merge-pathnames "tasks.org" dir)))
      (uiop:copy-file (merge-pathnames "tasks.org" source) tasks)
      (let ((tuatara.defaults::*org-agenda-files* (list (namestring tasks)))
            (tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
            (tuatara.defaults::*org-agenda-log-mode* nil)
            (version nil))
        ;; r makes it again, as revert-buffer does, never "visits no file"; q leaves
        (dolist (refresh '("r" "g r" "M-x r e v e r t - b u f f e r RET"))
          (multiple-value-bind (f editor)
              (run-keys (list "SPC a a a"
                              (lambda ()
                                (setf version
                                      (tuatara.buffer:buffer-version (session-buffer tuatara.command:*editor*))))
                              refresh)
                        :width 100 :height 40)
            (declare (ignore f))
            (is string= "*Org Agenda*" (current-name editor))
            (false (eq version (tuatara.buffer:buffer-version (session-buffer editor))) "~a fills again" refresh)
            (false (search "visits no file" (or (tuatara.command:editor-message editor) "")))))
        (is string= "*scratch*" (current-name (nth-value 1 (run-keys "SPC a a a q" :width 100 :height 40))))
        ;; its faces, found by halves as before
        (multiple-value-bind (f editor) (run-keys "SPC a a a" :width 100 :height 60)
          (declare (ignore editor))
          (multiple-value-bind (screen spans) (tuatara.frontend.fake:fake-frame-with f "Week-agenda")
            (let ((row (position-if (lambda (line) (search "Week-agenda" line)) screen)))
              (true (find :org-agenda-structure (aref spans row) :key #'third)))))))))

(define-test (list-buffers others-made-again)
  ;; *Apropos* and the calendar: r makes them again where they are, q leaves
  (multiple-value-bind (f editor) (run-keys "C-h a t r a n s p o s e RET r" :width 100 :height 40)
    (declare (ignore f))
    (is string= "*Apropos*" (current-name editor))
    (true (search "transpose" (session-text editor)))
    (false (search "visits no file" (or (tuatara.command:editor-message editor) ""))))
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
        (tuatara.defaults::*org-agenda-files* '()))
    (multiple-value-bind (f editor) (run-keys "M-x c a l e n d a r RET <right> r" :width 100 :height 30)
      (declare (ignore f))
      (is string= "*Calendar*" (current-name editor))
      (is = (tuatara.defaults::day-number 2026 10 2)
          (tuatara.defaults::calendar-date-at (session-buffer editor))))
    (multiple-value-bind (f editor) (run-keys "M-x c a l e n d a r RET q" :width 100 :height 30)
      (declare (ignore f))
      (is string= "*scratch*" (current-name editor)))))

(tuatara.modes:define-major-mode test-previewed-list-mode tuatara.defaults::special-mode
  "A list made by the tests, the entry on its current line shown beside it."
  :lighter "Previewed" :interactive nil)

(defmethod tuatara.defaults::preview-entry ((mode test-previewed-list-mode) list entry)
  "A note made for the preview, saying ENTRY's name."
  (declare (ignore list))
  (values (tuatara.defaults::side-preview-note entry (format nil "All about ~a." entry)) t))

(tuatara.defaults::entry-preview-keys 'test-previewed-list-mode "a list made by the tests")

(define-test (list-buffers entries-by-line)
  ;; a list's entries found by line, and those it shows with the line each is on
  (let ((list (tuatara.buffer:make-buffer "*Entries by line*")))
    (unwind-protect
         (progn
           (tuatara.defaults::render-pieces list (list (format nil "Title~%alpha~%~%beta~%"))
                                            :entries '("alpha" nil "beta") :first-line 1)
           (is equal "alpha" (tuatara.defaults::list-line-entry list 1))
           (false (tuatara.defaults::list-line-entry list 0))
           (false (tuatara.defaults::list-line-entry list 2))
           (is equal "beta" (tuatara.defaults::list-entry-at list (tuatara.buffer:buffer-goto-line list 3)))
           (multiple-value-bind (entries lines) (tuatara.defaults::list-shown-entries list)
             (is equal '("alpha" "beta") entries)
             (is equalp #(1 3) lines)))
      (tuatara.buffer:kill-buffer list))))

(define-test (list-buffers previewed-beside)
  ;; a list whose major mode has a preview-entry method shows the entry on its line
  ;; beside it as the cursor moves; P turns that off and on, the notes made for it going
  (flet ((session (&rest keys)
           (run-keys (list* (lambda ()
                              (let ((list (tuatara.defaults::buffer-in-mode "*Previewed*" 'test-previewed-list-mode)))
                                (tuatara.defaults::render-pieces list
                                                                 (list (format nil "alpha~%beta~%"))
                                                                 :entries '("alpha" "beta")
                                                                 :point :start)
                                (setf (tuatara.buffer:buffer-local list :list-preview) t)
                                (tuatara.command:show-buffer list)))
                            keys)
                     :width 100 :height 12))
         (shown (f text) (loop for row below 12 thereis (search text (tuatara.frontend.fake:fake-screen-line f row))))
         (notes ()
           (remove-if-not (lambda (b) (search "(preview)" (tuatara.buffer:buffer-name b))) tuatara.buffer:*buffers*)))
    (unwind-protect
         (progn
           (let ((f (session "C-p" "C-n")))
             (true (tuatara.frontend.fake:fake-frame-showing f "All about alpha."))
             (true (shown f "All about beta."))
             (false (shown f "All about alpha."))
             (is = 1 (length (notes))))
           (let ((f (session "C-n" "P")))
             (false (shown f "All about"))
             (true (search "Preview off" (echo-text f)))
             (is = 0 (length (notes))))
           (let ((f (session "P" "P")))
             (true (shown f "All about alpha."))))
      (let ((list (tuatara.buffer:find-buffer "*Previewed*")))
        (when list (tuatara.buffer:kill-buffer list)))
      (mapc #'tuatara.buffer:kill-buffer (notes)))))

(define-test (list-buffers preview-without-room-made-once)
  ;; with no room for a window beside the list, the preview is not made again, to be thrown away, after every
  ;; command that leaves the cursor on the same entry
  (let ((made 0) (windows nil))
    (sb-int:encapsulate 'tuatara.defaults::side-preview-note 'counted
                        (lambda (f &rest arguments) (incf made) (apply f arguments)))
    (unwind-protect
         (let ((f (run-keys (list (lambda ()
                                    (let ((list (tuatara.defaults::buffer-in-mode "*Previewed*"
                                                                                  'test-previewed-list-mode)))
                                      (tuatara.defaults::render-pieces list (list (format nil "alpha~%beta~%"))
                                                                       :entries '("alpha" "beta") :point :start)
                                      (setf (tuatara.buffer:buffer-local list :list-preview) t)
                                      (tuatara.command:show-buffer list)))
                                  "C-f" "C-b" "C-f" "C-b"
                                  (lambda () (setf windows (length (tuatara.command:editor-windows)))))
                            :width 12 :height 3)))
           (declare (ignore f))
           (is = 1 windows)
           (is = 1 made))
      (sb-int:unencapsulate 'tuatara.defaults::side-preview-note 'counted)
      (let ((list (tuatara.buffer:find-buffer "*Previewed*")))
        (when list (tuatara.buffer:kill-buffer list))))))

(define-test (list-buffers marks-of-every-list)
  ;; one sign and one face for a mark in any list: the keywords of the lists, rimu's characters
  (is eq :list-marked (tuatara.defaults::list-mark-face :marked))
  (is eq :list-marked (tuatara.defaults::list-mark-face #\>))
  (is eq :list-deletion (tuatara.defaults::list-mark-face :deletion))
  (is eq :list-deletion (tuatara.defaults::list-mark-face #\D))
  (is eq :list-marked-other (tuatara.defaults::list-mark-face #\M))
  (false (tuatara.defaults::list-mark-face nil))
  (is equal '(">" "D" "M" " ") (mapcar #'tuatara.defaults::list-mark-sign '(:marked :deletion #\M nil))))

(define-test (list-buffers pieces-collected)
  ;; pieces collected in order, each in the form the lists draw: a string, (text . face),
  ;; (text face action), or one made already
  (let* ((action (lambda () nil))
         (pieces (tuatara.defaults::collecting-pieces (put)
                   (put "plain")
                   (put "faced" :heading)
                   (put "button" :button action)
                   (put (cons "made" :list-dim)))))
    (is equal (list "plain" (cons "faced" :heading) (list "button" :button action) (cons "made" :list-dim)) pieces)
    (multiple-value-bind (text spans buttons) (tuatara.defaults::pieces-text pieces)
      (is string= "plainfacedbuttonmade" text)
      (is equal '((5 10 :heading) (10 16 :button) (16 20 :list-dim)) spans)
      (is equal (list (list 10 16 action)) buttons))))

(define-test (list-buffers preview-method-added-later-is-seen)
  ;; a list's mode that gains a method of preview-entry after it was asked about is a previewed list from then on
  (let ((list (tuatara.buffer:make-buffer "*later*" :text "x")))
    (unwind-protect
         (progn
           (tuatara.modes:set-major-mode list 'tuatara.defaults::xref-mode)
           (setf (tuatara.defaults::list-preview-p list) t)
           (false (tuatara.defaults::entry-preview-list-p list))
           (let ((method (make-instance 'standard-method
                                        :specializers (list (find-class 'tuatara.defaults::xref-mode)
                                                            (find-class t) (find-class t))
                                        :qualifiers '()
                                        :lambda-list '(mode list entry)
                                        :function (lambda (arguments next)
                                                    (declare (ignore arguments next))
                                                    nil))))
             (add-method #'tuatara.defaults::preview-entry method)
             (unwind-protect (true (tuatara.defaults::entry-preview-list-p list))
               (remove-method #'tuatara.defaults::preview-entry method))))
      (tuatara.buffer:kill-buffer list))))

(defparameter *list-keymaps*
  '("*BUFFERS-KEYMAP*" "*BOOKMARKS-KEYMAP*" "*AUTO-SAVES-KEYMAP*" "*GPG-KEYS-KEYMAP*" "*PACKAGES-KEYMAP*"
    "*SERVERS-KEYMAP*" "*RIMU-KEYMAP*" "*RIMU-TRASH-KEYMAP*" "*ORG-AGENDA-KEYMAP*" "*PDF-VIEW-KEYMAP*"
    "*PDF-ATTACHMENTS-KEYMAP*" "*IMAGE-VIEW-KEYMAP*")
  "The names of the keymaps of lists and views whose commands work on what is shown there.")

(defun list-keymap-commands ()
  "The names of the commands the keys of *LIST-KEYMAPS* run, git's menus aside, sorted."
  (let ((found '()))
    (dolist (name *list-keymaps*)
      (let ((maps (loop for package in (list-all-packages)
                        for symbol = (find-symbol name package)
                        when (and symbol (boundp symbol)) collect (symbol-value symbol))))
        (true maps "no keymap ~a" name)
        (tuatara.command::map-keymap-bindings
         (lambda (keys command)
           (declare (ignore keys))
           (unless (search "-MENU" (symbol-name command))
             (pushnew (string-downcase (symbol-name command)) found :test #'string=)))
         (list (first maps)))))
    (sort found #'string<)))

(define-test (list-buffers commands-of-other-lists-say-where-they-work)
  ;; a command made for one list, asked for by name in another where entries are marked, says where it works, says
  ;; so of its own, or does its work there: never an error of the program's own
  (with-test-directory (dir)
    (let ((file (merge-pathnames "one.txt" dir))
          (tuatara-user:*open-externally-program* "tuatara-no-such-opener")
          (tuatara.defaults::*modal-editing* nil)
          (ran "")
          (errors '()))
      (put-file file "text")
      ;; the commands are listed once an editor has bound its keys
      (auto-save-session '())
      (let ((names (list-keymap-commands)))
        (true (member "gpg-keys-export" names :test #'string=) "~a" names)
        (sb-int:encapsulate 'tuatara.runtime:failure-words 'other-lists
                            (lambda (next condition &rest arguments)
                              (unless (typep condition '(or tuatara.runtime:refusal tuatara.io:file-system-error))
                                (push (list ran (princ-to-string (type-of condition))) errors))
                              (apply next condition arguments)))
        ;; a file asked for is answered with a new one in the test's directory, so that the command goes on to
        ;; what it does with the entries
        (sb-int:encapsulate 'tuatara.defaults::read-native-path 'other-lists
                            (lambda (next &rest arguments)
                              (declare (ignore next arguments))
                              (tuatara.io:native (merge-pathnames "out" dir))))
        (unwind-protect
             (loop for (list . shown)
                     in (list (list "M-x b u f f e r - m a n a g e r RET C-n C-n m m"
                                    "M-x b u f f e r - m a n a g e r RET")
                              (let ((directory (format nil "C-x d C-a C-k ~a RET" (rimu-typed (namestring dir)))))
                                (list (format nil "~a M-> C-p m" directory) (format nil "~a M-> C-p" directory))))
                   do (setf errors '())
                      (auto-save-session
                       (list* (format nil "C-x C-f C-a C-k ~a RET" (rimu-typed (namestring file)))
                              list
                              (loop for name in names
                                    collect (let ((name name))
                                              (list :until (lambda () (setf ran name))))
                                    collect (format nil "M-x ~a RET" (rimu-typed name))
                                    ;; whatever else is asked is given up, and the list shown again
                                    collect (list :wait 0.05)
                                    collect "C-g C-g"
                                    append shown)))
                      (is equal '() (remove-duplicates errors :test #'equal) "from ~a" list))
          (sb-int:unencapsulate 'tuatara.defaults::read-native-path 'other-lists)
          (sb-int:unencapsulate 'tuatara.runtime:failure-words 'other-lists))))))
