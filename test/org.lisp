;;;; test/org.lisp --- Org's syntax: Tuatara's parse of a corpus against Emacs's own, and Org colouring.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test org
  :description "Org documents are parsed into the tree Emacs's org-element makes of them: for each
file of test/org/, the same nodes, positions and properties as tools/org-oracle.el wrote from Emacs.")

(defparameter *org-oracle-properties*
  '((headline :level :todo-keyword :todo-type :priority :commentedp :raw-value :tags :archivedp)
    (plain-list :type) (item :bullet :checkbox :counter) (src-block :language :switches :parameters :value)
    (example-block :switches :value) (export-block :type :value) (comment-block :value) (special-block :type)
    (drawer :drawer-name) (node-property :key :value) (keyword :key :value)
    (babel-call :call :inside-header :arguments :end-header) (dynamic-block :block-name :arguments)
    (latex-environment :value) (fixed-width :value) (comment :value) (footnote-definition :label)
    (table :type :tblfm) (table-row :type) (planning :closed :deadline :scheduled)
    (clock :status :duration :value) (diary-sexp :value) (verbatim :value) (code :value)
    (link :type :path :format :raw-link) (timestamp :type :raw-value) (entity :name :use-brackets-p)
    (latex-fragment :value) (footnote-reference :label :type) (inline-src-block :language :parameters :value)
    (inline-babel-call :call :inside-header :arguments :end-header) (macro :key :args) (target :value)
    (statistics-cookie :value) (subscript :use-brackets-p) (superscript :use-brackets-p)
    (export-snippet :back-end :value) (citation :style :prefix :suffix) (citation-reference :key))
  "The properties tools/org-oracle.el writes for each type of node.")

(defun org-oracle-form (node)
  "NODE, a parsed Org node, written as tools/org-oracle.el writes Emacs's: (TYPE PLIST CHILDREN...)."
  (let* ((type (tuatara.defaults::org-node-type node))
         (name (string-downcase (symbol-name type)))
         (plist (append
                 (loop for (key value) on (list :begin (tuatara.defaults::org-node-begin node)
                                                :end (tuatara.defaults::org-node-end node)
                                                :contents-begin (tuatara.defaults::org-node-contents-begin node)
                                                :contents-end (tuatara.defaults::org-node-contents-end node)
                                                :post-blank (tuatara.defaults::org-node-post-blank node)
                                                :post-affiliated (tuatara.defaults::org-node-post-affiliated node))
                             by #'cddr
                       when value append (list key value))
                 (loop for key in (cdr (assoc name *org-oracle-properties* :key #'string-downcase :test #'string=))
                       for value = (tuatara.defaults::org-property node key)
                       when value append (list key (if (and (symbolp value) (not (member value '(t nil))))
                                                       (string-downcase (symbol-name value))
                                                       value)))
                 (let ((value (tuatara.defaults::org-property node :name))) (and value (list :name value))))))
    (list* name plist (mapcar #'org-oracle-form (tuatara.defaults::org-node-children node)))))

(defun org-expected-form (form)
  "FORM, read from an .expected file, with its symbols as lower-case strings, to compare with ORG-ORACLE-FORM's."
  (cond ((and (consp form) (symbolp (first form)))
         (list* (string-downcase (symbol-name (first form)))
                (loop for (key value) on (second form) by #'cddr
                      append (list key (cond ((member value '(t nil)) value)
                                             ((symbolp value) (string-downcase (symbol-name value)))
                                             (t value))))
                (mapcar #'org-expected-form (cddr form))))
        (t form)))

(defun org-plist-difference (ours theirs)
  "The keys whose values differ between the plists OURS and THEIRS, with both values."
  (let ((keys (remove-duplicates (append (loop for k in ours by #'cddr collect k)
                                         (loop for k in theirs by #'cddr collect k)))))
    (loop for key in keys
          unless (equal (getf ours key) (getf theirs key))
            collect (list key :ours (getf ours key) :emacs (getf theirs key)))))

(defun org-tree-difference (ours theirs &optional (path '()))
  "The first place where the trees OURS and THEIRS differ, as a description, or NIL."
  (let ((path (append path (list (first theirs)))))
    (cond ((not (equal (first ours) (first theirs)))
           (list :at path
                 :type :ours
                 (first ours)
                 :emacs (first theirs)
                 :ours-plist (second ours)
                 :emacs-plist (second theirs)))
          ((org-plist-difference (second ours) (second theirs))
           (list :at path :plist (org-plist-difference (second ours) (second theirs)) :emacs-plist (second theirs)))
          (t (loop for a in (cddr ours)
                   for b in (cddr theirs)
                   for difference = (org-tree-difference a b path)
                   when difference return difference
                   finally (return (unless (= (length (cddr ours)) (length (cddr theirs)))
                                     (list :at path :children :ours (mapcar #'first (cddr ours))
                                                               :emacs (mapcar #'first (cddr theirs))))))))))

(defun org-corpus-difference (name &optional (directory (asdf:system-relative-pathname :tuatara "test/org/")))
  "Where Tuatara's parse of NAME.org in DIRECTORY (test/org/) differs from Emacs's, or NIL."
  (let* (
         (text (alexandria:read-file-into-string (merge-pathnames (format nil "~a.org" name) directory)
                                                 :external-format :utf-8))
         (expected (with-open-file (in (merge-pathnames (format nil "~a.expected" name) directory)
                                       :external-format :utf-8)
                     (let ((*package* (find-package :tuatara.tests)) (*read-default-float-format* 'double-float))
                       (read in)))))
    (org-tree-difference (org-oracle-form (tuatara.defaults::org-parse text)) (org-expected-form expected))))

(define-test (org corpus-as-emacs-parses-it)
  (dolist (name '("headlines" "blocks" "lists" "tables" "objects" "edge" "found"))
    (is equal nil (org-corpus-difference name) "~a.org" name)))

(define-test (org quick-on-large-documents)
  ;; the corpus made into a document of some 600 KB: parsed well within a second (about 0.1 s),
  ;; so that a parser looking through the rest of the text at each line, as one did, fails here
  (let* ((directory (asdf:system-relative-pathname :tuatara "test/org/"))
         (one (apply #'concatenate 'string
                     (mapcar (lambda (name)
                               (alexandria:read-file-into-string (merge-pathnames (format nil "~a.org" name) directory)
                                                                 :external-format :utf-8))
                             '("headlines" "blocks" "lists" "tables" "objects" "edge" "found"))))
         (text (with-output-to-string (out) (loop repeat (ceiling 600000 (length one)) do (write-string one out)))))
    (tuatara.defaults::org-parse text)
    (let ((start (monotonic-seconds)))
      (tuatara.defaults::org-parse text)
      (true (< (- (monotonic-seconds) start) 1)
            "~:d characters took ~,2f s" (length text)
            (- (monotonic-seconds) start)))))

(define-test (org words-begin-comments-and-calls-only-where-org-reads-them)
  ;; # after a bullet or a footnote's label is a word of the paragraph; src_ and call_ begin a word of their own
  (flet ((kinds (text)
           (let ((found '()))
             (tuatara.defaults::org-find-in-tree
              (tuatara.defaults::org-parse text)
              (lambda (node)
                (let ((type (find (symbol-name (tuatara.defaults::org-node-type node))
                                  '("COMMENT" "INLINE-SRC-BLOCK" "INLINE-BABEL-CALL") :test #'string=)))
                  (when type (push type found))
                  nil)))
             (nreverse found))))
    (dolist (text (list (format nil "- # kea~%") (format nil "1. # kea~%") (format nil "[fn:1] # kea~%")
                        "7src_sh{ls}" "asrc_sh{ls}" "_src_sh{ls}" "recall_kea()"))
      (is equal '() (kinds text) "~s" text))
    (is equal '("COMMENT") (kinds (format nil "- a~%  # kea~%")))
    (is equal '("INLINE-SRC-BLOCK" "INLINE-BABEL-CALL") (kinds "(src_sh{ls}) call_kea()"))))

(define-test (org deep-nesting-read-as-text)
  ;; text made of nesting alone: parsed at once, what lies too deep read as plain text, the stack never exhausted
  (dolist (text (list (format nil "~{~a~}a~{~a~}"
                              (make-list 5000 :initial-element "*/")
                              (make-list 5000 :initial-element "/*"))
                      (format nil "~{~a~}x~{~a~}"
                              (make-list 3000 :initial-element "[fn::")
                              (make-list 3000 :initial-element "]"))
                      (format nil
                              "~{#+begin_a~d~%~}x~%~{#+end_a~d~%~}"
                              (loop for i below 3000 collect i)
                              (loop for i from 2999 downto 0 collect i))))
    (true (tuatara.defaults::org-parse text)))
  ;; a long paragraph of opening marks that no mark closes: read in time growing with its length alone
  (let ((text (with-output-to-string (s) (loop repeat 40000 do (write-string "*a /b " s))))
        (start (monotonic-seconds)))
    (tuatara.defaults::org-parse text)
    (true (< (- (monotonic-seconds) start) 1))))

(define-test (org long-line-of-object-marks-parsed-in-time-with-its-length)
  ;; a paragraph of one long line full of marks that may begin an object (_ ^ $ [) is parsed in time
  ;; growing with its length alone: each mark looked for its line's end again, through the rest of the line
  (flet ((seconds (pieces)
           (let ((text (with-output-to-string (out) (loop repeat pieces do (write-string "a_ b^ c$ d[ e " out)))))
             (loop repeat 2
                   minimize (let ((start (thread-cpu-time)))
                              (tuatara.defaults::org-parse text)
                              (/ (- (thread-cpu-time) start) internal-time-units-per-second))))))
    (let ((per-thousand (/ (- (seconds 16000) (seconds 4000)) 12)))
      (true (< per-thousand 6/100) "~,1f ms for each thousand pieces more" (* 1000 per-thousand)))))

(define-test (org list-items-parsed-in-time-with-their-number)
  ;; a long plain list is parsed in time growing with its items alone: each item was looked for through
  ;; all of them, 45 s for a list of 10 MB
  (flet ((seconds (items)
           (let ((text (with-output-to-string (out)
                         (dotimes (i items) (format out "- item ~d with *bold* text~%" i)))))
             (loop repeat 2
                   minimize (let ((start (monotonic-seconds)))
                              (tuatara.defaults::org-parse text)
                              (- (monotonic-seconds) start))))))
    (let ((per-thousand (/ (- (seconds 16000) (seconds 4000)) 12)))
      (true (< per-thousand 6/100) "~,1f ms for each thousand items more" (* 1000 per-thousand)))))

(defun org-row-faces (f row)
  "The faces of ROW of the frontend F's last frame, as (TEXT FACE) for each span."
  (let ((line (tuatara.frontend.fake:fake-screen-line f row)))
    (loop for (start end face) in (aref (tuatara.frontend.fake:fake-spans f) row)
          collect (list (subseq line start (min end (length line))) face))))

(defun org-faces-include (f row text face)
  "True when the frontend F's ROW shows TEXT in FACE (alone, or first among those combined)."
  (find-if (lambda (span) (and (string= (first span) text)
                               (let ((f (second span))) (if (listp f) (eq (first f) face) (eq f face)))))
           (org-row-faces f row)))

(defparameter *org-coloured*
  (format nil "#+title: Notes~%* TODO [#A] Task :work:~%  SCHEDULED: <2026-10-02 Fri>~%** DONE Done~%Some *bold* and =verbatim= and [[https://orgmode.org][Org]].~%#+begin_src lisp~%(+ 1 2)~%#+end_src~%- [X] checked~%| a | b |~%")
  "An Org text with something of each kind coloured.")

(define-test (org planning-keywords-in-agenda-colours)
  ;; DEADLINE: in the agenda's deadline colour, CLOSED: faint as Org's special keywords
  (let ((f (let ((tuatara-user:*org-bullets* nil) (tuatara-user:*org-startup-indented* nil))
             (run-keys "M-x o r g - m o d e RET"
                       :text (format nil "* TODO Task~%DEADLINE: <2026-10-30 Fri> SCHEDULED: <2026-10-27 Tue>~%* DONE Old~%CLOSED: [2026-10-26 Mon 09:12]~%Body~%")
                       :width 80 :height 8))))
    (true (org-faces-include f 1 "DEADLINE:" :org-deadline-keyword))
    (true (org-faces-include f 1 "SCHEDULED:" :org-scheduled-keyword))
    (true (org-faces-include f 3 "CLOSED:" :org-special-keyword))))

(define-test (org coloured-as-org-colours)
  ;; drawn again once the rules of the block's language are compiled, which the first time is done in
  ;; the background (source-blocks-coloured-when-ready)
  (let* ((lisp (tuatara.defaults::org-src-language "lisp"))
         (f (let ((tuatara-user:*org-bullets* nil)
                  (tuatara-user:*org-checkbox-signs* nil)
                  (tuatara-user:*org-list-bullets* nil)
                  (tuatara-user:*org-startup-indented* nil))
              (run-keys (list "M-x o r g - m o d e RET"
                              (lambda ()
                                (loop repeat 1000 until (tuatara.defaults::rules-ready-p lisp) do (sleep 0.02)))
                              :tick)
                        :text *org-coloured* :width 80 :height 16))))
    (true (tuatara.defaults::rules-ready-p lisp))
    (true (org-faces-include f 0 "#+title:" :org-document-info-keyword))
    (true (org-faces-include f 0 " Notes" :org-document-title))
    (true (org-faces-include f 1 "TODO" :org-todo))
    (true (org-faces-include f 1 "[#A]" :org-priority))
    (true (org-faces-include f 1 ":work:" :org-tag))
    (true (org-faces-include f 1 "* " :org-level-1))
    ;; SCHEDULED: and DEADLINE: in the agenda's colours of them, apart from the text under them
    (true (org-faces-include f 2 "SCHEDULED:" :org-scheduled-keyword))
    (true (org-faces-include f 2 "<2026-10-02 Fri>" :org-date))
    (true (org-faces-include f 3 "DONE" :org-done))
    (true (org-faces-include f 4 "*bold*" :org-bold))
    (true (org-faces-include f 4 "=verbatim=" :org-verbatim))
    ;; a link shown as its label, as Org shows it
    (true (org-faces-include f 4 "Org" :org-link))
    (true (org-faces-include f 5 "#+begin_src lisp" :org-block-begin-line))
    ;; code in its language's colours, over the block's own
    (true (find-if (lambda (span) (and (string= (first span) "1") (listp (second span))
                                       (member :org-block (second span)) (not (eq (first (second span)) :org-block))))
                   (org-row-faces f 6)))
    (true (org-faces-include f 7 "#+end_src" :org-block-end-line))
    (true (org-faces-include f 8 "[X]" :org-checkbox))
    (true (org-faces-include f 9 "| a | b |" :org-table)))
  ;; a large text is parsed in the background: coloured once that is done, the editor not waiting
  (let ((tuatara.defaults::*org-parse-at-once* 10))
    (let* ((f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 16))
           (start (get-internal-real-time)))
      (labels ((check ()
                 (if (and (not (org-faces-include f 1 "TODO" :org-todo))
                          (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second)))
                     (progn (sleep 0.02) (tuatara.frontend.fake:fake-queue-event f #'check))
                     (tuatara.frontend.fake:fake-queue-keys f "j"))))
        (tuatara.frontend.fake:fake-queue-event f #'check))
      (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults
                                    :buffer (let ((b (tuatara.buffer:make-buffer "background.org" :text *org-coloured*)))
                                              (tuatara.defaults::set-major-mode b 'tuatara.defaults::org-mode)
                                              b))
      (true (org-faces-include f 1 "TODO" :org-todo)))))

(defun org-plain-session (text)
  "The frontend of an Org session on TEXT shown as written: no bullets or
signs, not indented, drawers open."
  (let ((tuatara-user:*org-bullets* nil) (tuatara-user:*org-checkbox-signs* nil) (tuatara-user:*org-list-bullets* nil)
        (tuatara-user:*org-startup-indented* nil) (tuatara-user:*org-cycle-hide-drawers* nil))
    (run-keys "M-x o r g - m o d e RET" :text text :width 100 :height 12)))

(define-test (org state-notes-in-log-colour)
  ;; a task's note of a change of state is drawn wholly in :org-log-note, its time and note too, in a :LOGBOOK: or not
  (let ((f (org-plain-session
            (format nil "* DONE Fix the gate~%- State \"DONE\"       from \"WAIT\"       [2026-10-01 Thu 18:00] \\\\~%  parts came~%:LOGBOOK:~%- State \"WAIT\"       from \"TODO\"       [2026-09-30 Wed 09:00]~%CLOCK: [2026-10-01 Thu 09:00]--[2026-10-01 Thu 10:00] =>  1:00~%:END:~%- Bought on [2026-10-01 Thu]~%"))))
    (flet ((log-note-row-p (row)
             (let ((spans (remove-if (lambda (span) (string= "" (string-trim " " (first span)))) (org-row-faces f row))))
               (and spans
                    (every (lambda (span)
                             (let ((face (second span))) (eq :org-log-note (if (listp face) (first face) face))))
                           spans)))))
      (true (search "State \"DONE\"" (tuatara.frontend.fake:fake-screen-line f 1)))
      (true (search "State \"WAIT\"" (tuatara.frontend.fake:fake-screen-line f 4)))
      (true (log-note-row-p 1) "~s" (org-row-faces f 1))
      (true (log-note-row-p 2) "~s" (org-row-faces f 2))
      (true (log-note-row-p 4) "~s" (org-row-faces f 4))
      ;; the drawer and its clock line as before; another item's timestamp in its own colour
      (true (org-faces-include f 3 ":LOGBOOK:" :org-drawer))
      (true (org-faces-include f 5 "CLOCK:" :org-special-keyword))
      (true (org-faces-include f 7 "[2026-10-01 Thu]" :org-date)))))

(define-test (org todo-keywords-in-their-faces)
  ;; TODO and DONE in theirs, WAIT and CANCELLED in their own; a cancelled task's title as a done one's
  (let ((f (org-plain-session (format nil "* TODO A~%* WAIT B~%* DONE C~%* CANCELLED D~%"))))
    (true (org-faces-include f 0 "TODO" :org-todo))
    (true (org-faces-include f 1 "WAIT" :org-wait))
    (true (org-faces-include f 2 "DONE" :org-done))
    (true (org-faces-include f 3 "CANCELLED" :org-cancelled))
    (true (org-faces-include f 3 "D" :org-headline-done) "~s" (org-row-faces f 3))))

(defun org-row-coloured-p (f row text)
  "True when the frontend F's ROW shows TEXT in a language's colour over :org-block."
  (find-if (lambda (span) (and (string= (first span) text) (listp (second span))
                               (member :org-block (second span)) (not (eq (first (second span)) :org-block))))
           (org-row-faces f row)))

(defun org-code-parser-awaited ()
  "An action for a test session (QUEUE-TEST-KEYS) that waits until the program
parsing the code of *scratch* runs and no work on its code is under way in
the background, its colours then drawn (SESSION-AWAITED)."
  (session-awaited (lambda (f)
                     (declare (ignore f))
                     (let* ((buffer (tuatara.buffer:find-buffer "*scratch*"))
                            (own (tuatara.buffer:buffer-local buffer :syntax-helper))
                            (kept (tuatara.buffer:buffer-local buffer :injections-kept)))
                       (and own (tuatara.syntax:helper-alive own)
                            kept (null (tuatara.syntax::injections-kept-job kept))
                            (null (tuatara.syntax::injections-kept-next kept)))))))

(defun org-row-org-faces (f row)
  "The faces of Org's own (and :comment) on ROW of the frontend F's last frame."
  (loop for (nil face) in (org-row-faces f row)
        append (loop for one in (if (listp face) face (list face))
                     when (or (eq one :comment) (uiop:string-prefix-p "ORG-" (symbol-name one)))
                       collect one)))

(define-test (org coloured-in-the-style-set)
  ;; set-colouring and rotate-colouring choose Org's style as they choose a language's: none, or the
  ;; sparse style's levels (1 headlines and comments, 2 keywords, tags and emphasis, 3 dates)
  (let ((rules tuatara.defaults::*colouring-rules*))
    (flet ((coloured (&optional (keys ""))
             (let ((tuatara-user:*org-bullets* nil)
                   (tuatara-user:*org-checkbox-signs* nil)
                   (tuatara-user:*org-list-bullets* nil)
                   (tuatara-user:*org-startup-indented* nil))
               (run-keys (format nil "M-x o r g - m o d e RET ~a" keys) :text *org-coloured* :width 80 :height 16))))
      (unwind-protect
           (progn
             (setf tuatara.defaults::*colouring-rules* '())
             (tuatara-user:set-colouring 'org-mode :none)
             (let ((f (coloured)))
               (loop for row from 0 below 10 do (is equal '() (org-row-org-faces f row) "row ~d plain" row))
               ;; the code of a source block too
               (false (org-row-coloured-p f 6 "1")))
             (tuatara-user:set-colouring 'org-mode :sparse :level 1)
             (let ((f (coloured)))
               (true (member :org-level-1 (org-row-org-faces f 1)))
               (false (member :org-todo (org-row-org-faces f 1)))
               (false (member :org-tag (org-row-org-faces f 1)))
               (false (member :org-date (org-row-org-faces f 2)))
               (false (member :org-bold (org-row-org-faces f 4)))
               (true (org-faces-include f 5 "#+begin_src lisp" :org-block-begin-line)))
             (tuatara-user:set-colouring 'org-mode :sparse :level 2)
             (let ((f (coloured)))
               (true (org-faces-include f 1 "TODO" :org-todo))
               (true (org-faces-include f 1 ":work:" :org-tag))
               (true (org-faces-include f 4 "*bold*" :org-bold))
               (false (member :org-date (org-row-org-faces f 2))))
             (tuatara-user:set-colouring 'org-mode :sparse)
             (true (org-faces-include (coloured) 2 "<2026-10-02 Fri>" :org-date))
             ;; what is set for text-mode or every buffer, Org's own first
             (setf tuatara.defaults::*colouring-rules* '())
             (tuatara-user:set-colouring 'text-mode :none)
             (is equal '() (org-row-org-faces (coloured) 1))
             (setf tuatara.defaults::*colouring-rules* '())
             (tuatara-user:set-colouring t :none)
             (is equal '() (org-row-org-faces (coloured) 1))
             (tuatara-user:set-colouring 'org-mode :rich)
             (true (org-faces-include (coloured) 1 "TODO" :org-todo))
             ;; M-x rotate-colouring in Org goes from rich to sparse to none and round again, every Org buffer with it
             (setf tuatara.defaults::*colouring-rules* '())
             (let ((f (coloured "M-x r o t a t e - c o l o u r i n g RET")))
               (true (tuatara.frontend.fake:fake-frame-showing f "Org colouring: sparse"))
               (true (org-faces-include f 1 "TODO" :org-todo)))
             (let ((f (coloured "M-x r o t a t e - c o l o u r i n g RET")))
               (true (tuatara.frontend.fake:fake-frame-showing f "Org colouring: none"))
               (is equal '() (org-row-org-faces f 1)))
             (let ((f (coloured "M-x r o t a t e - c o l o u r i n g RET")))
               (true (tuatara.frontend.fake:fake-frame-showing f "Org colouring: rich"))
               (true (org-faces-include f 1 "TODO" :org-todo))))
        (setf tuatara.defaults::*colouring-rules* rules)))))

(define-test (org source-blocks-coloured)
  ;; each block in its language, Org's names for them too (emacs-lisp, sh); text and unknown ones plain,
  ;; once the program parsing the code runs
  (let ((f (run-keys (list "M-x o r g - m o d e RET" (org-code-parser-awaited))
                     :text (format nil "#+begin_src emacs-lisp~%(defun x () 1)~%#+end_src~%#+begin_src sh~%echo $HOME~%#+end_src~%#+begin_src text~%(defun y () 1)~%#+end_src~%#+begin_src nosuchlanguage~%(defun z () 1)~%#+end_src~%#+begin_src python~%def f(): return 1~%#+end_src~%")
                     :width 80 :height 20)))
    (true (org-row-coloured-p f 1 "defun"))
    (true (or (org-row-coloured-p f 4 "echo") (org-row-coloured-p f 4 "$HOME")))
    (false (org-row-coloured-p f 7 "defun"))
    (true (org-faces-include f 7 "(defun y () 1)" :org-block))
    (true (org-faces-include f 10 "(defun z () 1)" :org-block))
    (true (org-row-coloured-p f 13 "def")))
  ;; the names Org gives languages, and the grammar's own language before another that borrows it
  (is eq 'tuatara.defaults::elisp (tuatara.defaults::language-name (tuatara.defaults::org-src-language "emacs-lisp")))
  (is string= "BASH" (symbol-name (tuatara.defaults::language-name (tuatara.defaults::org-src-language "bash"))))
  (is string= "PYTHON" (symbol-name (tuatara.defaults::language-name (tuatara.defaults::org-src-language "python"))))
  (false (tuatara.defaults::org-src-language "text")))

(define-test (org source-blocks-colours-joined-leave-the-cache-whole)
  ;; the colours of views given as lists, the kept colours of code among them uncopied and never joined to
  ;; another list: given three times, the cached list stays as it was and is the very list each time
  (let* ((buffer (org-internals-buffer (format nil "* A~%#+begin_src sh~%echo~%#+end_src~%")))
         (cached (list (list 0 1 :org-block) (list 2 3 :org-block)))
         (kept (copy-tree cached)))
    (unwind-protect
         (let ((view (first (tuatara.defaults::org-views buffer 0 (tuatara.buffer:buffer-size buffer)))))
           (true (tuatara.defaults::org-view-current view))
           (with-functions-replaced ((tuatara.defaults::org-src-cached-highlights
                                      (lambda (&rest arguments) (declare (ignore arguments)) cached)))
             (let ((joined (handler-case
                               (sb-ext:with-timeout 20
                                 (loop repeat 3
                                       append (tuatara.defaults::org-view-colours
                                              buffer view 0 (tuatara.buffer:buffer-size buffer) nil)))
                             (sb-ext:timeout () nil))))
               (true (list-length joined))
               (is equal kept cached)
               (is = 3 (count cached joined :test #'eq)))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org source-blocks-coloured-when-ready)
  ;; a language's rules not compiled yet when the note is first drawn: its block coloured once they
  ;; are, without moving into it; the rules compiled ahead for the note's languages, unasked
  (let* ((language (tuatara.defaults::org-src-language "ruby"))
         (f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 12))
         (start (get-internal-real-time)))
    (setf (tuatara.defaults::language-query language) nil
          (tuatara.defaults::language-injection-query language) nil
          (tuatara.defaults::language-locals-query language) nil)
    (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
      (when scratch (tuatara.buffer:kill-buffer scratch)))
    (tuatara.buffer:make-buffer "*scratch*" :text (format nil "* Notes~%Text.~%#+begin_src ruby~%def greet(name) = puts(name)~%#+end_src~%"))
    (let ((tuatara.defaults::*rules-wait* 0))
      (tuatara.frontend.fake:fake-queue-keys f "M-x o r g - m o d e RET")
      (labels ((wait ()
                 (if (and (not (tuatara.defaults::rules-ready-p language))
                          (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second)))
                     (progn (sleep 0.02) (tuatara.frontend.fake:fake-queue-event f #'wait))
                     ;; the editor redrawn as it is when woken, nothing typed into the block
                     (tuatara.frontend.fake:fake-queue-keys f "C-l"))))
        (tuatara.frontend.fake:fake-queue-event f #'wait))
      (tuatara.command:run-editor f
                                  :setup #'tuatara.defaults:install-defaults
                                  :buffer (tuatara.buffer:find-buffer "*scratch*")))
    (true (tuatara.defaults::rules-ready-p language))
    (true (org-row-coloured-p f 3 "def"))))

(define-test (org source-blocks-coloured-when-helper-starts)
  ;; the program parsing a note's code not started yet when the note is first drawn, another start
  ;; holding it up: its blocks plain then, coloured once it is, without moving into them
  (let ((scratch (tuatara.buffer:find-buffer "*scratch*")))
    (when scratch (tuatara.buffer:kill-buffer scratch)))
  (let* ((f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 12))
         (text (format nil "* Notes~%#+begin_src python~%def f(): return 1~%#+end_src~%"))
         (buffer (tuatara.buffer:make-buffer "*scratch*" :text text))
         (holding (sb-thread:make-semaphore))
         (letting-go (sb-thread:make-semaphore))
         (plain-at-first nil)
         (start (get-internal-real-time)))
    (true (tuatara.defaults::rules-at-hand (tuatara.defaults::org-src-language "python") :wait 60))
    (let ((holder (sb-thread:make-thread (lambda ()
                                           (sb-thread:with-mutex (tuatara.syntax::**room-lock**)
                                             (sb-thread:signal-semaphore holding)
                                             (sb-thread:wait-on-semaphore letting-go :timeout 30))))))
      (sb-thread:wait-on-semaphore holding)
      (unwind-protect
           (labels ((drawn-p ()
                      (org-faces-include f 2 "def f(): return 1" :org-block))
                    (wait-drawn ()
                      (if (and (not (drawn-p))
                               (< (- (get-internal-real-time) start) (* 20 internal-time-units-per-second)))
                          (progn (sleep 0.02) (tuatara.frontend.fake:fake-queue-event f #'wait-drawn))
                          (progn (setf plain-at-first (and (drawn-p) (not (org-row-coloured-p f 2 "def"))))
                                 (sb-thread:signal-semaphore letting-go)
                                 ;; nothing typed after
                                 (tuatara.frontend.fake:fake-queue-event f (org-code-parser-awaited))))))
             (tuatara.frontend.fake:fake-queue-keys f "M-x o r g - m o d e RET")
             (tuatara.frontend.fake:fake-queue-event f #'wait-drawn)
             (without-grammar-questions
               (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults :buffer buffer)))
        (sb-thread:signal-semaphore letting-go)
        (sb-thread:join-thread holder :default nil)))
    (true plain-at-first)
    (true (org-row-coloured-p f 2 "def"))))

(defparameter *org-folding*
  (format nil "* One~%Text of one.~%** One A~%Text of one A.~%** One B~%Text of one B.~%* Two~%Text of two.~%")
  "An Org text of two headlines, the first with two children.")

(defun org-screen (keys &key (text *org-folding*) (height 12))
  "The lines an Org session typing KEYS on TEXT shows, trailing blanks off, and the editor."
  (multiple-value-bind (f editor) (run-keys (format nil "M-x o r g - m o d e RET ~a" keys)
                                            :text text
                                            :width 60
                                            :height height)
    (values (loop for i below (- height 2) collect (string-right-trim " " (tuatara.frontend.fake:fake-screen-line f i)))
            editor)))

(defun org-text-after (keys &optional (text *org-folding*))
  "The text an Org session typing KEYS on TEXT leaves."
  (session-text (nth-value 1 (run-keys (format nil "M-x o r g - m o d e RET ~a" keys) :text text :width 60 :height 12))))

(defun org-line-of-point (editor)
  "The line point is on in the editor's current buffer, and that buffer's name."
  (let* ((buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
         (rope (tuatara.buffer:buffer-text buffer))
         (point (tuatara.buffer:buffer-point buffer)))
    (values (tuatara.text:octets-string (tuatara.text:rope-octets rope :start (tuatara.text:rope-line-start rope point)
                                                                        :end (tuatara.text:rope-line-end rope point)))
            (tuatara.buffer:buffer-name buffer))))

(defun org-table-after (keys text)
  "The text an Org session leaves after KEYS typed with point where TEXT has @
(taken out), with @ where point is after."
  (let* ((at (position #\@ text))
         (text (remove #\@ text))
         (line (count #\Newline text :end at))
         (column (- at (1+ (or (position #\Newline text :end at :from-end t) -1))))
         (digits (lambda (n) (format nil "~{~c~^ ~}" (coerce (princ-to-string n) 'list))))
         (moves (format nil "~@[C-u ~a j ~]~@[C-u ~a l ~]"
                        (and (plusp line) (funcall digits line)) (and (plusp column) (funcall digits column))))
         (editor (nth-value 1
                            (run-keys (format nil "M-x o r g - m o d e RET ~a~a" moves keys)
                                      :text text
                                      :width 60
                                      :height 12)))
         (buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor)))
         (point (tuatara.text:byte->char (tuatara.buffer:buffer-text buffer) (tuatara.buffer:buffer-point buffer)))
         (after (session-text editor)))
    (concatenate 'string (subseq after 0 point) "@" (subseq after point))))

(defun forget-file-buffers ()
  "Kill the buffers visiting files, their changes thrown away."
  (dolist (b (copy-list tuatara.buffer:*buffers*))
    (when (tuatara.buffer:buffer-file b)
      (tuatara.buffer:buffer-mark-saved b)
      (tuatara.buffer:kill-buffer b))))

(define-test (org one-parse-at-a-time)
  ;; a large part of an Org buffer (a headline with a long text under it) is parsed in the background by
  ;; one thread at a time, whatever is typed, the latest text parsed last; the buffer's text is not
  ;; copied on every key
  (let ((tuatara.defaults::*org-parse-at-once* 1000)
        (f (tuatara.frontend.fake:make-fake-frontend :width 80 :height 12))
        (most 0)
        (text (with-output-to-string (out)
                (format out "* Heading~%")
                (dotimes (i 20000) (format out "Some body text ~d with [[https://x.org][a link]].~%" i)))))
    (flet ((parsers ()
             (count "tuatara org parse" (sb-thread:list-all-threads) :key #'sb-thread:thread-name :test #'equal)))
      (dotimes (i 12)
        (tuatara.frontend.fake:fake-queue-keys f (if (zerop i) "i x" "x"))
        (tuatara.frontend.fake:fake-queue-event f (lambda () (setf most (max most (parsers))))))
      (tuatara.frontend.fake:fake-queue-keys f "C-g")
      (let ((buffer (tuatara.buffer:make-buffer "big.org" :text text)))
        (tuatara.defaults::set-major-mode buffer 'tuatara.defaults::org-mode)
        (tuatara.command:run-editor f :setup #'tuatara.defaults:install-defaults :buffer buffer)
        (is >= 1 most)
        ;; the last text typed is parsed in the end, once typing has paused; under load the first parse may
        ;; still be going when typing ends, and the part has no view until it is done
        (true (loop repeat 300
                    thereis (let ((view (tuatara.defaults::org-view-at buffer 0)))
                              (and view (tuatara.defaults::org-view-current view)))
                    do (sleep 0.05)))
        (tuatara.buffer:buffer-mark-saved buffer)
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (org crlf-line-ends)
  ;; an Org file with CR LF line ends: Org's commands do what they do with LF alone, every line end staying CR LF
  (flet ((crlf (text) (cl-ppcre:regex-replace-all (string #\Newline) text (format nil "~c~%" #\Return))))
    (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 9 2 10 2026)))
      (dolist (case (list (list '("C-c C-c x") (format nil "|a|bb|~%|ccc|d|~%"))
                          (list '("C-c C-q x RET y") (format nil "* Head :old:~%"))
                          (list '("M-j") (format nil "* A~%a~%* B~%b~%"))
                          (list '("C-n M-j") (format nil "* A~%a~%** A1~%c~%* B~%b~%"))
                          (list '("C-c C-t x") (format nil "* Task~%"))
                          (list '("C-c C-x I" "C-c C-x O") (format nil "* Task~%body~%"))
                          (list '("C-c C-x I" "C-c C-x I") (format nil "* Task~%body~%* Other~%"))
                          ;; cancelled, the clock's line goes, and the drawer made for it
                          (list '("C-c C-x I" "C-c C-x C") (format nil "* Task~%:LOGBOOK:~%CLOCK: [2026-10-01 Thu 08:00]--[2026-10-01 Thu 08:30] =>  0:30~%:END:~%") t)
                          (list '("C-c C-x I" "C-c C-x C") (format nil "* Task~%body~%") t)
                          (list '("M-RET x") (format nil "* Task~%"))
                          (list '("C-c C-z n o t e RET") (format nil "* Task~%"))
                          (list '("C-e C-c C-l" "h t t p : / / e x RET RET") (format nil "* Link [[http://a][A]] z~%"))
                          (list '("TAB C-n d") (format nil "* A~%a~%a~%* B~%b~%"))))
        (destructuring-bind (keys text &optional same) case
          (let ((plain (session-text (nth-value 1 (run-keys-in-turns keys :text text :width 160 :height 12
                                                                          :mode 'tuatara.defaults::org-mode))))
                (crlf (session-text (nth-value 1 (run-keys-in-turns keys :text (crlf text) :width 160 :height 12
                                                                         :crlf t :mode 'tuatara.defaults::org-mode)))))
            (setf tuatara.defaults::*org-clock* nil)
            (is eq same (string= text plain) "~a changes the text" keys)
            (is string= (crlf plain) crlf "~a" keys)))))
    ;; coloured as with LF alone, links shown as their labels
    (let ((plain (run-keys-in-turns '("C-g")
                                    :text *org-coloured*
                                    :width 80
                                    :height 16
                                    :mode 'tuatara.defaults::org-mode))
          (crlf (run-keys-in-turns '("C-g") :text (crlf *org-coloured*) :width 80 :height 16 :crlf t
                                                  :mode 'tuatara.defaults::org-mode)))
      (dotimes (row 10)
        (is equal (org-row-faces plain row) (org-row-faces crlf row) "row ~d" row)))))

(define-modal-test (org big-file-parse-awaited)
  ;; a structure command on a file past *org-parse-at-once* waits for the parse made in the
  ;; background, the editor reading keys meanwhile, rather than parsing at once in the command
  (let ((text (with-output-to-string (o)
                (dotimes (i 4000) (format o "* Headline ~d~%some text under it, line ~d~%" i i)))))
    (true (> (length text) tuatara.defaults::*org-parse-at-once*))
    (true (search (format nil "* TODO Headline 0~%") (org-text-after "C-c C-t" text)))
    ;; the headline index, made of the parse (awaited by C-c C-t): the indented view's prefix stands after an edit too
    (let ((tuatara-user:*org-startup-indented* t))
      (multiple-value-bind (f editor) (run-keys "M-x o r g - m o d e RET C-c C-t j i x C-g"
                                                :text text
                                                :width 60
                                                :height 8)
        (declare (ignore editor))
        (true (search "  xsome text under it" (tuatara.frontend.fake:fake-screen-line f 1)))))))

(define-test (org file-names-make-no-keywords)
  ;; names a file makes up (#+ATTR_..., a block's :parameters, #+ATTR_LATEX's settings)
  ;; are looked up, never made into keywords that would stay for the session
  (let* ((name (format nil "TUATARA-UNSEEN-~d" (random 1000000000)))
         (text (format nil "#+NAME: t~%#+ATTR_LATEX: :~a 1 :width 5cm~%#+ATTR_~a: :x 1~%| a |~%" name name))
         (table (tuatara.defaults::org-find-in-tree (tuatara.defaults::org-parse text)
                                                    (lambda (n) (eq (tuatara.defaults::org-node-type n) 'tuatara.defaults::table)))))
    (true table)
    ;; the known ones still kept
    (is string= "t" (getf (tuatara.defaults::org-property table :affiliated) :name))
    (is equal '(:width "5cm") (tuatara.defaults::org-export-attributes table "latex"))
    (is equal (list :scope "file" (format nil ":~(~a~)" name) 1)
        (tuatara.defaults::dblock-read-params (format nil ":scope file :~(~a~) 1" name)))
    (false (find-symbol name :keyword))
    (false (find-symbol (format nil "ATTR_~a" name) :keyword))))

(define-test (org macro-text-shown-green)
  (let ((f (run-keys "M-x o r g - m o d e RET"
                     :text (format nil "Subject {{{redact(John Otago)}}} met {{{protect(Ann)}}}.~%")
                     :width 80
                     :height 6)))
    (true (org-faces-include f 0 "John Otago" :org-macro-text))
    (true (org-faces-include f 0 "Ann" :org-macro-text))
    ;; the braces around them hidden, as a link's brackets are
    (true (uiop:string-prefix-p "Subject John Otago met Ann." (tuatara.frontend.fake:fake-screen-line f 0)))))

(define-test (org export-drawer-coloured)
  ;; an :EXPORT: drawer's settings as properties are: the name, the value; a name that is no setting as an error
  (let ((f (run-keys "M-x o r g - m o d e RET"
                     :text (format nil ":EXPORT:~%widths: 30% *~%colour: red~%:END:~%") :width 80 :height 8)))
    (true (org-faces-include f 1 "widths:" :org-special-keyword))
    (true (org-faces-include f 1 " 30% *" :org-property-value))
    (true (org-faces-include f 2 "colour:" :error))))

(define-modal-test (org macro-calls-shown-as-their-text)
  ;; any macro call with arguments shows as them, as redact and protect do; one without stays as written
  (let ((f (run-keys "M-x o r g - m o d e RET"
                     :text (format nil "Press {{{kbd(C-x C-s)}}} in {{{title}}}.~%| {{{kbd(a)}}} | b |~%| ccc | d |~%")
                     :width 80
                     :height 6)))
    (true (uiop:string-prefix-p "Press C-x C-s in {{{title}}}." (tuatara.frontend.fake:fake-screen-line f 0))))
  (flet ((lines (&rest lines) (format nil "~{~a~^~%~}" lines)))
    (is string= (lines "| {{{kbd(a)}}}   | b |" "| ccc | d |")
        (remove #\@ (org-table-after "C-c C-c" (lines "| {{{kbd(a)}}}@ | b |" "| ccc | d |"))))))

(define-modal-test (org hiding-braces-shown-at-point)
  ;; point in a call: its braces shown, to be edited; the other call's still hidden
  (let ((f (run-keys (format nil "M-x o r g - m o d e RET g g ~{~a~^ ~}" (make-list 9 :initial-element "l"))
                     :text (format nil "Subject {{{R(John Otago)}}} met {{{P(Ann)}}}.~%") :width 80 :height 6)))
    (true (uiop:string-prefix-p "Subject {{{R(John Otago)}}} met Ann." (tuatara.frontend.fake:fake-screen-line f 0)))))

(define-modal-test (org wrapping-in-a-macro)
  ;; C-c m: the selection or the word at point wrapped in a macro chosen from a list: R, P, those the note declares
  (flet ((after (keys text)
           (let ((tuatara.export::*org-last-macro* "R"))
             (multiple-value-bind (f editor) (run-keys (format nil "M-x o r g - m o d e RET ~a" keys)
                                                       :text text
                                                       :width 100
                                                       :height 8)
               (declare (ignore f))
               (session-text editor)))))
    (is string=
        (format nil "Met {{{R(John)}}} today.~%")
        (after "g g l l l l C-c m RET" (format nil "Met John today.~%")))
    (is string=
        (format nil "From {{{R(90.233.1.40)}}}.~%")
        (after "g g l l l l l l C-c m R RET" (format nil "From 90.233.1.40.~%")))
    (is string=
        (format nil "Met {{{P(John Otago)}}} today.~%")
        (after "g g l l l l v l l l l l l l l l l C-c m P RET" (format nil "Met John Otago today.~%")))
    ;; a macro the note declares, by its name
    (is string= (format nil "#+macro: kbd @@latex:\\texttt{$1}@@~%Press {{{kbd(C-x)}}} now.~%")
        (after "j l l l l l l C-c m k b d RET" (format nil "#+macro: kbd @@latex:\\texttt{$1}@@~%Press C-x now.~%")))
    ;; in a call: another macro
    (is string=
        (format nil "Met {{{P(John)}}} today.~%")
        (after "g g l l l l l l l l C-c m P RET" (format nil "Met {{{R(John)}}} today.~%")))
    ;; C-c M: the call point is in taken away, any macro's
    (is string=
        (format nil "Met John Otago and C-x.~%")
        (after "g g l l l l l l l l C-c M" (format nil "Met {{{R(John Otago)}}} and C-x.~%")))
    (is string=
        (format nil "Press C-x now.~%")
        (after "g g l l l l l l l l l C-c M" (format nil "Press {{{kbd(C-x)}}} now.~%")))))

(define-test (org todo-by-step-and-to-a-keyword)
  ;; org-set-todo (S-right, S-left) and org-set-todo-to (the checkboxes finishing a task: test org todo-return,
  ;; "all ticked: done") change the keyword through one definition
  (is string= (format nil "* WAIT Task~%") (org-text-after "S-<right>" (format nil "* TODO Task~%")))
  (is string= (format nil "* Task~%") (org-text-after "S-<left>" (format nil "* TODO Task~%")))
  (is string= (format nil "Plain~%") (org-text-after "S-<right>" (format nil "Plain~%"))))

(define-test (org todo-keyword-after-any-spaces)
  ;; more than one space after the stars: the keyword is changed where it is, the title kept
  (true (uiop:string-prefix-p (format nil "*   WAIT Task~%") (org-text-after "C-c C-t" (format nil "*   TODO Task~%"))))
  ;; a tab after the stars makes no headline, as in Org: no keyword is put there
  (true (uiop:string-prefix-p (format nil "**~cTask~%" #\Tab)
                              (org-text-after "C-c C-t" (format nil "**~cTask~%" #\Tab))))
  (true (uiop:string-prefix-p (format nil "*  Task~%")
                              (org-text-after "C-c C-t C-c C-t C-c C-t C-c C-t" (format nil "*  Task~%"))))
  ;; a task that repeats, marked done: its keyword the first again, where it was; its new date
  ;; follows today's
  (true (uiop:string-prefix-p (format nil "*   TODO Task~%SCHEDULED: <2")
                              (org-text-after "C-c C-t C-c C-t"
                                              (format nil "*   TODO Task~%SCHEDULED: <2026-09-28 Mon +1w>~%")))))

(define-test (org keys-wait-for-no-parse-on-plain-lines)
  ;; RET and TAB on a line that can hold no link, table or checkbox: the file is not parsed for them
  (let ((calls 0))
    (sb-int:encapsulate 'tuatara.defaults::org-parse-now 'count
                        (lambda (function &rest arguments) (incf calls) (apply function arguments)))
    (unwind-protect
         (flet ((parses (keys text)
                  (setf calls 0)
                  (run-keys (format nil "M-x o r g - m o d e RET ~a" keys) :text text :width 60 :height 8)
                  calls))
           (let ((plain (format nil "Plain words here~%and more~%")))
             (is = (parses "" plain) (parses "RET RET TAB" plain)))
           ;; a line with a link, a table's line: parsed, as before
           (let ((link (format nil "See [[*Notes]] here~%* Notes~%")))
             (true (< (parses "" link) (parses "RET" link))))
           (let ((table (format nil "| a | b |~%| c | d |~%")))
             (true (< (parses "" table) (parses "TAB" table)))))
      (sb-int:unencapsulate 'tuatara.defaults::org-parse-now 'count))))

(define-test (org largest-file-opens-as-text)
  ;; an Org file larger than Org's readers take opens in text mode: no whole-buffer parse of gigabytes
  (is eq
      'tuatara.defaults::org-mode
      (tuatara.modes:mode-for-size 'tuatara.defaults::org-mode tuatara.defaults::*org-file-read-limit*))
  (is eq
      'tuatara.defaults::text-mode
      (tuatara.modes:mode-for-size 'tuatara.defaults::org-mode (1+ tuatara.defaults::*org-file-read-limit*)))
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "big.org" dir))))
      (alexandria:write-string-into-file (format nil "* A~%~a~%" (make-string 500 :initial-element #\x)) path)
      (let ((tuatara.defaults::*org-file-read-limit* 100))
        (with-visited (buffer path)
          (tuatara.modes:set-auto-mode buffer)
          (is eq 'tuatara.defaults::text-mode (type-of (tuatara.modes:buffer-major-mode buffer))))))))

(define-modal-test (org places-kept-while-asking)
  ;; text taken in while a command asks (a job's result, here put in at the top): what the command
  ;; was asked for is found again where it went, the change kept
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 9 2 10 2026))
        (text (format nil "* One~%one~%* Two~%two~%")))
    (flet ((after (keys answer)
             (session-text
              (nth-value 1 (run-keys (list (format nil "M-x o r g - m o d e RET j j ~a" keys)
                                           (lambda ()
                                             (tuatara.buffer:buffer-insert (tuatara.buffer:find-buffer "*scratch*") 0
                                                                           (format nil "* Zero~%taken in~%")))
                                           answer)
                                     :text text :width 60 :height 12)))))
      ;; a note: under Two, as asked
      (let ((note (after "C-c C-z" "h i RET")))
        (true (search (format nil "* Zero~%taken in~%* One~%one~%* Two~%") note) "~a" note)
        (true (search "hi" note :start2 (search "* Two" note)) "~a" note))
      ;; tags: on Two's line
      (let ((tagged (after "C-c C-q" "w o r k RET")))
        (true (search (format nil "* Zero~%taken in~%* One~%one~%* Two :work:~%two~%") tagged) "~a" tagged)))))

(define-test (org last-heading-at-the-very-end)
  ;; point at the very end of a note is under its last heading: a link stored there leads to it
  (with-test-directory (dir)
    (let ((org (merge-pathnames "end.org" dir))
          (tuatara.defaults::*org-stored-links* '()))
      (alexandria:write-string-into-file (format nil "* First~%Text~%* Last~%body") org)
      (run-keys (format nil "C-x C-f C-a C-k ~a RET M-> M-x o r g - s t o r e - l i n k RET"
                        (rimu-typed (namestring org)))
                :width 120 :height 20)
      (true (search "::*Last" (first (first tuatara.defaults::*org-stored-links*)))
            "~a" tuatara.defaults::*org-stored-links*)
      (let ((b (tuatara.buffer:find-buffer "end.org")))
        (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b))))))

(define-test (org asked-for-gone-while-asking)
  ;; what a command asked about taken away while it asks: refused, nothing else touched in its place
  (flet ((after (text keys gone answer)
           (multiple-value-bind (f editor)
               (run-keys (list (format nil "M-x o r g - m o d e RET ~a" keys)
                               (lambda ()
                                 (let ((at (search gone text)))
                                   (tuatara.buffer:buffer-delete (tuatara.buffer:find-buffer "*scratch*") at
                                                                 (+ at (length gone)))))
                               answer)
                         :text text :width 80 :height 12)
             (values (session-text editor) f))))
    ;; the headline whose tags are asked for
    (multiple-value-bind (text f) (after (format nil "* A~%a~%* B~%b~%") "C-c C-q"
                                         (format nil "* A~%a~%") "w o r k RET")
      (is string= (format nil "* B~%b~%") text)
      (true (tuatara.frontend.fake:fake-frame-showing f "The headline is no longer there")))
    ;; the link being edited, another right after it
    (multiple-value-bind (text f) (after (format nil "[[x][y]][[z][w]]~%") "C-c C-l" "[[x][y]]" "RET RET")
      (is string= (format nil "[[z][w]]~%") text)
      (true (tuatara.frontend.fake:fake-frame-showing f "The link is no longer there")))))

(define-modal-test (org todo-change-keeps-point-in-the-body)
  ;; point in an entry's body stays on its word as CLOSED: is put in under the headline and taken out again
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
        (tuatara-user:*org-log-done* :time))
    (dolist (keys '("C-c C-t C-c C-t" "C-c C-t C-c C-t C-c C-t"))
      (multiple-value-bind (f editor) (run-keys (format nil "M-x o r g - m o d e RET j C-u 1 0 l ~a" keys)
                                                :text (format nil "* TODO Task~%body text HERE more~%")
                                                :width 60 :height 12)
        (declare (ignore f))
        (let ((text (session-text editor)))
          (true (uiop:string-prefix-p "HERE" (subseq text (min (length text) (session-point editor))))
                "~s, point ~d" text (session-point editor)))))))

(define-modal-test (org done-writes-one-closed)
  ;; a planning line that has a CLOSED: already is given the new one in its place, never a second
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 10 2026))
        (tuatara-user:*org-log-done* :time))
    (is string= (format nil "* DONE a~%CLOSED: [2026-10-01 Thu 18:00] SCHEDULED: <2026-10-05 Mon>~%")
        (org-text-after "C-c C-t C-c C-t"
                        (format nil "* TODO a~%CLOSED: [2026-01-01 Thu 10:00] SCHEDULED: <2026-10-05 Mon>~%")))))

(define-modal-test (org repeat-leaves-blocks-as-they-are)
  ;; a repeating task made done clears its own checkboxes, never the lines of a source or example block under it
  (let* ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 11 2026))
         (after (org-text-after "C-c C-t C-c C-t"
                                (format nil "* TODO Task~%SCHEDULED: <2026-11-01 Sun +1w>~%- [X] mine~%~
                                             #+begin_example~%- [X] sample output [2/3]~%#+end_example~%~
                                             #+begin_src sh~%- [-] half~%#+end_src~%"))))
    (true (search "- [ ] mine" after) "~a" after)
    (true (search "- [X] sample output [2/3]" after) "~a" after)
    (true (search "- [-] half" after) "~a" after)))

(define-test (org property-drawer-without-end-is-no-drawer)
  ;; a :PROPERTIES: line with no :END: is no drawer: a property set goes in a drawer of its own, the text left whole
  (is equal '(":PROPERTIES:" ":LAST_REPEAT: x" ":END:" ":PROPERTIES:" "words" "more")
      (tuatara.defaults::org-entry-lines-with '(":PROPERTIES:" "words" "more") "LAST_REPEAT" "x"))
  (is equal '("SCHEDULED: <2026-10-05 Mon>" ":PROPERTIES:" ":A:        1" ":LAST_REPEAT: x" ":END:" "body")
      (tuatara.defaults::org-entry-lines-with '("SCHEDULED: <2026-10-05 Mon>" ":PROPERTIES:" ":A:        1" ":END:" "body")
                                              "LAST_REPEAT" "x")))

(define-test (org move-one-time-refused-when-the-headline-went)
  ;; moving one time of a repeating entry: the headline gone while the date was asked is refused, not an error
  (let ((said nil))
    (with-functions-replaced ((tuatara.defaults::read-org-date
                               (lambda (&rest arguments)
                                 (declare (ignore arguments))
                                 (let ((buffer (tuatara.command:current-buffer)))
                                   (tuatara.buffer:buffer-delete buffer 0 (tuatara.buffer:buffer-size buffer)))
                                 (tuatara.defaults::org-read-ts "<2026-10-07 Wed>"))))
      (let ((f (run-keys "M-x o r g - m o d e RET C-c C-s t" :text (format nil "* TODO Mow~%SCHEDULED: <2026-10-05 Mon +1w>~%")
                                                                :width 100 :height 12)))
        (setf said (tuatara.frontend.fake:fake-frame-showing f "nothing moved"))))
    (true said)))

(define-modal-test (org headlines-above-follow-in-a-large-note)
  ;; the last box under a heading ticked makes it done, and the heading above it in turn, whatever the size of
  ;; the note; a heading counting tasks under it does not count its own boxes instead
  (dolist (rest (list "" (with-output-to-string (out)
                           (dotimes (i 1000) (format out "* Headline ~d~%some text under it, line ~d~%" i i)))))
    (flet ((after (keys text &aux (tuatara.defaults::*org-log-checkboxes* nil))
             (let ((now (org-text-after keys (concatenate 'string text rest))))
               (cl-ppcre:regex-replace-all "CLOSED: \\[[^]]*\\]"
                                           (subseq now 0 (- (length now) (length rest))) "CLOSED"))))
      (is string= (format nil "* DONE G [1/1]~%CLOSED~%** DONE P [1/1]~%CLOSED~%x~%- [X] a~%")
          (after "j j j C-c C-c" (format nil "* TODO G [0/1]~%** TODO P [0/1]~%x~%- [ ] a~%")))
      (is string= (format nil "* TODO G [0/1]~%- [X] a~%** TODO P~%")
          (after "j C-c C-c" (format nil "* TODO G [0/1]~%- [ ] a~%** TODO P~%"))))))

(define-test (org summary-of-a-buffer-not-shown)
  ;; what follows from a box is written in the buffer asked about, not in the one shown
  (let ((other (tuatara.buffer:make-buffer "other.org" :text (format nil "* TODO P [0/1]~%- [X] a~%"))))
    (unwind-protect
         (progn
           (tuatara.defaults::set-major-mode other 'tuatara.defaults::org-mode)
           (is string= (format nil "* TODO Shown [0/1]~%")
               (session-text
                (nth-value 1 (with-functions-replaced ((tuatara.defaults::org-set-todo
                                                        (lambda (step)
                                                          (declare (ignore step))
                                                          (tuatara.defaults::org-summary-todo other 0))))
                               (run-keys "M-x o r g - m o d e RET C-c C-t"
                                         :text (format nil "* TODO Shown [0/1]~%"))))))
           (true (uiop:string-prefix-p "* DONE P" (tuatara.buffer:buffer-string other))))
      (tuatara.buffer:kill-buffer other))))

(define-test (org new-task-with-the-notes-own-keyword)
  ;; a new task's heading has the first keyword of the note's #+TODO: line
  (is string= (format nil "#+TODO: OPEN | SHUT~%* A~%* OPEN ~%")
      (org-text-after "C-n M-S-RET" (format nil "#+TODO: OPEN | SHUT~%* A~%")))
  (is string= (format nil "* A~%* TODO ~%") (org-text-after "M-S-RET" (format nil "* A~%"))))

(define-test (org tag-written-as-org-reads-it)
  ;; a character Org reads in no tag becomes _, so that what is written is a tag
  (is string= (format nil "* A :my_tag:@home:~%")
      (org-text-after "C-c C-q m y - t a g : @ h o m e RET" (format nil "* A~%"))))

(define-test (org repeat-in-a-heading-goes-on)
  ;; a task whose repeating date, or rule, is in its title moves on when done, as one with it below does
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 9 5 10 2026))
        (tuatara.defaults::*org-log-repeat* nil))
    (is string= (format nil "* TODO X <2026-10-12 Mon +1w>~%")
        (org-text-after "C-c C-t C-c C-t" (format nil "* TODO X <2026-10-05 Mon +1w>~%")))
    (let ((after (org-text-after "C-c C-t C-c C-t" (format nil "* TODO X <%%(diary-float t 1 1)>~%"))))
      (true (uiop:string-prefix-p (format nil "* TODO X <%%(diary-float t 1 1)>~%") after) "~a" after)
      (true (search ":LAST_REPEAT: [2026-10-05" after) "~a" after))))

(define-test (org parse-now-is-of-the-text-now)
  ;; the text changed while its parse is waited for: waited for again, so that the parse given is of the text now
  (let ((buffer (tuatara.buffer:make-buffer "large.org"
                                            :text (with-output-to-string (out)
                                                    (dotimes (i 20000) (format out "* Headline ~d~%text~%" i)))))
        (changed nil))
    (unwind-protect
         (progn
           (tuatara.defaults::set-major-mode buffer 'tuatara.defaults::org-mode)
           (tuatara.buffer:buffer-insert buffer 0 (format nil "* Before~%"))
           (with-functions-replaced ((tuatara.defaults::wait-until-interruptibly
                                      (lambda (ready &rest more)
                                        (declare (ignore more))
                                        (unless changed
                                          (setf changed t)
                                          (tuatara.buffer:buffer-insert buffer 0 (format nil "* First~%")))
                                        (loop repeat 2000 until (funcall ready) do (sleep 0.01))
                                        t)))
             (let ((parse (let ((tuatara.command:*editor* (or tuatara.command:*editor* :none))
                                (tuatara.defaults::*org-parse-at-once* 0))
                            (tuatara.defaults::org-parse-now buffer))))
               (true changed)
               (is string= (tuatara.buffer:buffer-string buffer) (tuatara.defaults::org-parse-text parse)))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org repeat-said)
  ;; a repeating task marked done says what it was done for, the next day of its rule, what it is again, and
  ;; what was cleared and opened again with it; the state goes TODO, WAIT, DONE
  (flet ((said (text)
           (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 9 26 10 2026)))
             (echo-text (run-keys "M-x o r g - m o d e RET C-c C-t C-c C-t" :text text :width 160)))))
    (is string= "Done for 2026-11-02 Mon 10:00; next 2026-12-07 Mon: TODO"
        (said (format nil "* TODO Team meeting~%SCHEDULED: <%%(diary-float t 1 1) 10:00>~%")))
    (is string= "Entry repeats: TODO" (said (format nil "* TODO Water~%SCHEDULED: <2026-10-26 Mon +1w>~%")))
    (is string= "Entry repeats: TODO, its checkboxes cleared"
        (said (format nil "* TODO Water~%SCHEDULED: <2026-10-26 Mon +1w>~%- [X] ferns~%")))
    (is string= "Entry repeats: TODO, 1 sub-task opened again"
        (said (format nil "* TODO Water~%SCHEDULED: <2026-10-26 Mon +1w>~%** DONE ferns~%")))
    (is string= "Entry repeats: TODO, 2 sub-tasks opened again"
        (said (format nil "* TODO Water~%SCHEDULED: <2026-10-26 Mon +1w>~%** DONE ferns~%** DONE moss~%")))))
