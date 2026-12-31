;;;; test/org-review-fixes.lisp --- Org reading, exporting and editing: faults found in review, kept fixed.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defun review-docx-note (dir body &key (styles ""))
  "The note made of a Word document in DIR whose body is the XML BODY, with STYLES among its styles."
  (let ((parts (replaced-parts *docx-test-parts*
                               :|word/document.xml|
                               (format nil "<w:document xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"><w:body>~a</w:body></w:document>"
                                       body)
                               :|word/styles.xml|
                               (format nil "<w:styles xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">~a</w:styles>"
                                       styles))))
    (tuatara.defaults::docx-read-note (write-docx-parts (merge-pathnames "review.docx" dir) parts))))

(defun review-odt-note (dir body &optional (automatic ""))
  "The note made of an OpenDocument text in DIR whose body is the XML BODY, with AUTOMATIC among its styles."
  (tuatara.defaults::odf-read-note
   (write-office-test-file (merge-pathnames "review.odt" dir) (odf-test-parts "text" body :automatic automatic))))

(define-test (org agenda-stamp-repeater-before-warning)
  ;; a plain timestamp with a repeater and then a warning period repeats, as one with the repeater last does
  (flet ((repeats (stamp)
           (let* ((entries (tuatara.defaults::org-agenda-file-entries "/nowhere/a.org"
                                                                      (format nil "* Task~%~a~%" stamp)))
                  (facts (tuatara.defaults::org-entry-facts (first entries))))
             (third (first (getf facts :stamps))))))
    (true (repeats "<2026-10-05 Mon 10:00 +1w>"))
    (true (repeats "<2026-10-05 Mon 10:00 +1w -1d>"))
    (false (repeats "<2026-10-05 Mon 10:00 -1d>"))))

(define-test (org headline-link-meets-title-with-cookie)
  ;; a link to a headline finds it by the title a link writes, the statistics cookie left out
  (let ((tree (tuatara.defaults::org-parse (format nil "* Tasks [1/3]~%** Other  title~%"))))
    (true (tuatara.defaults::org-headline-titled tree "Tasks"))
    (true (tuatara.defaults::org-headline-titled tree "Tasks [1/3]"))
    (true (tuatara.defaults::org-headline-titled tree "Other title"))
    (false (tuatara.defaults::org-headline-titled tree "Task"))))

(define-test (org drawer-end-needs-its-own-line)
  ;; a line that only ends in :END: neither ends a drawer nor stands for its end
  (let ((buffer (org-internals-buffer (format nil "* H~%:LOGBOOK:~%see the field :END:~%more~%:END:~%"))))
    (unwind-protect
         (let ((more (search "more" (tuatara.buffer:buffer-string buffer))))
           (true (tuatara.defaults::org-line-in-drawer-p buffer more))
           (false (tuatara.defaults::org-line-kept-from-tab-p buffer 0 "- see the field :END:")))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org markdown-contents-view)
  ;; an unclosed fence runs to the end, a ~~~ fence is one, and a tag in a comment is no part of the title
  (let ((view (tuatara.defaults::toc-markdown-view (format nil "# One~%```~%# not a heading~%"))))
    (false (search "not a heading" view)))
  (let ((view (tuatara.defaults::toc-markdown-view (format nil "~a~%# not a heading~%~a~%# Two~%" "~~~" "~~~"))))
    (false (search "not a heading" view))
    (true (search "* Two" view)))
  (let ((view (tuatara.defaults::toc-markdown-view (format nil "## Old notes <!-- :draft: -->~%"))))
    (false (search "<!--" view))
    (false (search "-->" view))))

(define-test (org safe-link-keeps-backslash-from-the-bracket)
  (is string= "[[file:///C:%5Cdir%5C][x]]" (tuatara.defaults::org-safe-link "file:///C:\\dir\\" "x")))

(define-test (org sheet-date-in-the-1904-system-past-9999)
  (is string= "2957500" (tuatara.defaults::sheet-date-text "2957500" :date t))
  (is string= "1904-01-02" (tuatara.defaults::sheet-date-text "1" :date t)))

(define-test (org quotation-marks-by-whole-language-code)
  (let ((tuatara.defaults::*org-export* (tuatara.defaults::make-org-export "" nil nil)))
    (flet ((opening (language)
             (setf (tuatara.defaults::org-export-keywords tuatara.defaults::*org-export*)
                   (list (cons "LANGUAGE" language)))
             (first (tuatara.defaults::export-quote-marks))))
      (is string= "„" (opening "de"))
      (is string= "«" (opening "de-ch"))
      (is string= "«" (opening "nb"))
      (is string= "„" (opening "pl"))
      (is string= "“" (opening "en-gb")))))

(define-test (org block-contents-copied-for-the-blocks-that-keep-them)
  (let* ((tree (tuatara.defaults::org-parse (format nil "#+begin_src lisp~%(a)~%#+end_src~%#+begin_quote~%words~%#+end_quote~%")))
         (src (first (tuatara.defaults::org-node-children (first (tuatara.defaults::org-node-children tree))))))
    (is string= (format nil "(a)~%") (tuatara.defaults::org-property src :value))))

(define-modal-test (org refile-prompt-is-short)
  (let ((f (run-keys "M-x o r g - m o d e RET C-c C-w" :text (format nil "* A very long headline title~%* Target~%")
                                                         :width 80 :height 12)))
    (true (tuatara.frontend.fake:fake-frame-showing f "Refile to:"))
    (false (tuatara.frontend.fake:fake-frame-showing f "Refile “"))))

(define-modal-test (org table-formula-help-names-no-row-formula)
  (let ((f (run-keys "M-x d e s c r i b e - t a b l e - f o r m u l a - s e t t i n g s RET" :width 100 :height 40)))
    (true (tuatara.frontend.fake:fake-frame-showing f "What a formula fills"))
    (false (tuatara.frontend.fake:fake-frame-showing f "the first and the last row"))))

(define-test (org html-table-with-a-rule-last-has-no-head)
  ;; as in the PDF and Word exports, rows must follow the rule for the rows above it to be a head
  (false (search "<thead>" (html-body-of (format nil "#+options: toc:nil~%| a | b |~%|---+---|~%"))))
  (true (search "<thead>" (html-body-of (format nil "#+options: toc:nil~%| a | b |~%|---+---|~%| c | d |~%")))))

(define-test (org text-end-without-newline-gets-one)
  (is string= "" (tuatara.defaults::org-text-lead-newline (format nil "a~%") 2))
  (is string= "" (tuatara.defaults::org-text-lead-newline "ab" 1))
  (is string= (string #\Newline) (tuatara.defaults::org-text-lead-newline "ab" 2))
  (is string= "" (tuatara.defaults::org-text-lead-newline "" 0)))

(define-test (org export-picture-path-worked-out-once)
  (let ((tuatara.defaults::*org-export* (tuatara.defaults::make-org-export "" nil nil)))
    (is string= "/nowhere/a.png" (tuatara.defaults::org-export-found-path "/nowhere/a.png"))))

(define-test (org repeat-spec-of-a-timestamp)
  (let ((ts (tuatara.defaults::org-read-ts "<2026-10-05 Mon +2w>")))
    (is equal (list ts 2 #\w (tuatara.defaults::org-ts-day-number ts)) (tuatara.defaults::org-ts-repeat-spec ts)))
  (false (tuatara.defaults::org-ts-repeat-spec (tuatara.defaults::org-read-ts "<2026-10-05 Mon>"))))

(define-test (org line-with-stars-and-a-space)
  (let ((rope (tuatara.text:make-rope (format nil "** Two~%**~%*x~%"))))
    (is = 2 (tuatara.defaults::org-stars rope 0))
    (false (tuatara.defaults::org-stars rope 7))
    (false (tuatara.defaults::org-stars rope 10))))

(define-test (org latex-verb-star-text-kept)
  (let* ((source "see \\verb*|50% off| now")
         (text (let ((tuatara.defaults::*latex-org-source* source)
                     (tuatara.defaults::*latex-org-text* source))
                 (tuatara.defaults::latex-org-string 0 (length source)))))
    (true (search "=50% off=" text) "~a" text)))

(define-test (template-import docx-page-size-when-the-document-gives-none)
  ;; a document with no page size in its section is set on A4, not on a page an inch square
  (let ((tuatara.defaults::*office-reading* (tuatara.defaults::docx-reading-of
                                             "s.docx" (tuatara.defaults::zip-octets '(("word/document.xml" . "<w:document/>"))))))
    (dolist (section (list nil "<w:sectPr></w:sectPr>"))
      (let ((latex (tuatara.defaults::docx-import-latex "t" "" '() section '() nil)))
        (true (search "paperwidth=21.00cm, paperheight=29.70cm" latex) "~a" latex)))))

(define-test (template-import latex-front-rows-ending-in-a-height)
  ;; a front table's row ending \\[2pt] leaves the next row's label as it was
  (with-test-directory (dir)
    (let* ((source (namestring (merge-pathnames "survey.tex" dir)))
           (tex (namestring (merge-pathnames "heights-template.tex" dir)))
           (tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "note-templates/" dir))))
      (alexandria:write-string-into-file (cl-ppcre:regex-replace-all "0.1 \\\\\\\\" *survey-latex* "0.1 \\\\\\\\[2pt]")
                                         source)
      (tuatara.defaults::latex-import source "heights" :tex tex)
      (let ((template (alexandria:read-file-into-string tex)))
        (true (search "{{{reviewer}}}" template) "~a" template)))))

(define-test (docx-view runs-of-one-look-marked-as-one)
  (with-test-directory (dir)
    (flet ((note (body &optional (styles "")) (review-docx-note dir body :styles styles))
           (run (words &optional look) (format nil "<w:r>~@[<w:rPr>~a</w:rPr>~]<w:t xml:space=\"preserve\">~a</w:t></w:r>" look words)))
      ;; split by a spell-check mark, one word
      (let ((note (note (format nil "<w:p>~a<w:proofErr w:type=\"spellStart\"/>~a~a</w:p>"
                                (run "Hel" "<w:b/>") (run "lo" "<w:b/>") (run " there")))))
        (true (search (format nil "*Hello* there") note) "~a" note))
      ;; a look that ends inside a word is not marked
      (let ((note (note (format nil "<w:p>~a~a</w:p>" (run "T" "<w:b/>") (run "he end")))))
        (true (search "The end" note) "~a" note)
        (false (search "*T*" note) "~a" note))
      ;; a switch Word writes as off is off
      (let ((note (note (format nil "<w:p>~a</w:p>" (run "plain" "<w:b w:val=\"off\"/>")))))
        (false (search "*plain*" note) "~a" note))
      ;; bold from the run's character style
      (let ((note (note (format nil "<w:p>~a</w:p>" (run "strong" "<w:rStyle w:val=\"Strong\"/>"))
                        "<w:style w:styleId=\"Strong\" w:type=\"character\"><w:name w:val=\"Strong\"/><w:rPr><w:b/></w:rPr></w:style>")))
        (true (search "*strong*" note) "~a" note)))))

(define-test (docx-view indentation-words-with-no-left-indent)
  (is string= "first line 1.27 cm" (tuatara.defaults::docx-read-indent-words '(:first 720)))
  (is string= "hanging 0.63 cm" (tuatara.defaults::docx-read-indent-words '(:hanging 360)))
  (is string= "1.27 cm, first line 0.63 cm" (tuatara.defaults::docx-read-indent-words '(:left 720 :first 360)))
  (is string= "" (tuatara.defaults::docx-read-indent-words '())))

(define-test (docx-view footnote-mark-before-a-table-note)
  ;; a footnote whose text starts with a table has its mark in a paragraph of its own, not in a cell
  (let ((text (docx-text (tuatara.defaults::org-docx-document (format nil "Words[fn:1]~%~%[fn:1]~%| a | b |~%")))))
    (let ((mark (search "<w:footnoteRef/>" text)) (table (search "<w:tbl>" text)))
      (true (and mark table (< mark table)))
      (false (and mark table (< table mark))))))

(define-test (office-view odf-runs-of-one-look-marked-as-one)
  (with-test-directory (dir)
    (let ((bold "<style:style style:name='B' style:family='text'><style:text-properties fo:font-weight='bold'/></style:style>")
          (off "<style:style style:name='N' style:family='text' style:parent-style-name='B'><style:text-properties fo:font-weight='normal'/></style:style>"))
      (let ((note (review-odt-note dir "<text:p><text:span text:style-name='B'>Hel</text:span><text:span text:style-name='B'>lo</text:span> there</text:p>"
                                   bold)))
        (true (search "*Hello* there" note) "~a" note))
      (let ((note (review-odt-note dir "<text:p>T<text:span text:style-name='B'>he</text:span> end</text:p>" bold)))
        (true (search "The end" note) "~a" note))
      ;; a style that turns bold off under one that has it on
      (let ((note (review-odt-note dir "<text:p><text:span text:style-name='N'>plain</text:span> words</text:p>"
                                   (concatenate 'string bold off))))
        (false (search "*plain*" note) "~a" note))
      ;; a value the file holds is cut as every other is
      (let ((note (review-odt-note dir (format nil "<text:p><text:hidden-text text:string-value='~a'/></text:p>"
                                               (make-string 5000 :initial-element #\k)))))
        (false (search (make-string 3000 :initial-element #\k) note))))))

(define-test (office-view odf-insertions-keep-only-what-is-shown)
  (let ((tuatara.defaults::*odf-inserted* (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
        (tuatara.defaults::*odf-open-changes* (list (tuatara.defaults::make-odf-change :kind :inserted))))
    (setf (tuatara.defaults::odf-change-from (first tuatara.defaults::*odf-open-changes*)) 0)
    (dotimes (i 200) (tuatara.defaults::odf-note-inserted (make-string 50 :initial-element #\x)))
    (true (< (length tuatara.defaults::*odf-inserted*)
             (+ tuatara.defaults::*office-value-length-limit* 100)))))

(define-test (org repeat-leaves-dates-in-code-as-they-are)
  ;; a repeating task made done moves its own dates on, never one written in code or an example
  (let* ((tuatara.defaults::*org-now* (encode-universal-time 0 0 18 1 11 2026))
         (example "#+begin_src sh
echo '<2026-01-01 Thu +1d>'
#+end_src
: <2026-01-02 Fri +1d>
Write ~<2026-01-03 Sat +1d>~ or =<2026-01-04 Sun +1d>= there.
")
         (after (org-text-after "C-c C-t C-c C-t"
                                (format nil
                                        "* TODO Task~%SCHEDULED: <2026-11-01 Sun +1w>~%Due <2026-10-30 Fri +1w>.~%~a"
                                        example))))
    (true (search "SCHEDULED: <2026-11-08 Sun +1w>" after) "~a" after)
    (true (search "Due <2026-11-06 Fri +1w>." after) "~a" after)
    (true (search example after) "~a" after)
    ;; one whose only repeating date is an example's is done for good
    (let ((after (org-text-after "C-c C-t C-c C-t" (format nil "* TODO Task~%~a" example))))
      (true (uiop:string-prefix-p "* DONE Task" after) "~a" after)
      (true (search example after) "~a" after))
    ;; nor is one the agenda's
    (let ((entry (first (tuatara.defaults::org-agenda-file-entries
                         "/nowhere/a.org" (format nil "* Task ~~<2026-01-05 Mon>~~~%~a<2026-01-06 Tue>~%" example)))))
      (is equal '("<2026-01-06 Tue>") (tuatara.defaults::agenda-entry-stamps entry)))))

(define-modal-test (org table-row-of-a-number-below-nought-kept)
  ;; a row typed |-12.50 | rent | holds fields; a rule is drawn with nothing but its signs
  (is string= (format nil "|      a | b    |~%| -12.50 | @rent |~%|--------+------|~%|      1 | 2    |~%")
      (org-table-after "TAB" (format nil "| a | b |~%|@-12.50 | rent |~%|-~%| 1 | 2 |~%"))))

(define-modal-test (org refiled-entry-always-in-a-file)
  ;; the file an entry goes to is saved before the one it left, which waits while that save fails
  (dolist (writable '(t nil))
    (with-test-directory (dir)
      (let* ((source (namestring (merge-pathnames "source.org" dir)))
             (target (namestring (merge-pathnames "target.org" dir)))
             (saved '())
             (watch (lambda (buffer) (push (tuatara.buffer:buffer-name buffer) saved))))
        (alexandria:write-string-into-file (format nil "* Keep~%* Moved~%its text~%") source)
        (alexandria:write-string-into-file (format nil "* Target~%") target)
        (unwind-protect
             (let ((tuatara.defaults::*after-save-functions* (cons watch tuatara.defaults::*after-save-functions*))
                   (tuatara.defaults::*save-refusals*
                     (list (lambda (buffer)
                             (and (not writable) (string= "target.org" (tuatara.buffer:buffer-name buffer))
                                  "no room")))))
               (run-keys (list (lambda ()
                                 (tuatara.io:visit-file target)
                                 (let* ((buffer (tuatara.buffer:find-buffer "source.org"))
                                        (tree (tuatara.defaults::org-parse-tree
                                               (tuatara.defaults::org-parse-now buffer))))
                                   (tuatara.defaults::org-refile-subtree
                                    buffer (tuatara.defaults::org-headline-titled tree "Moved")
                                    (list :olp target "Target"))))
                               (session-awaited
                                (if writable
                                    (lambda (f) (declare (ignore f)) (= 2 (length saved)))
                                    (lambda (f)
                                      (declare (ignore f))
                                      (null (tuatara.io:save-of (tuatara.buffer:find-buffer "target.org")))))))
                         :file source :width 80 :height 12)
               (let ((source (alexandria:read-file-into-string source))
                     (target (alexandria:read-file-into-string target)))
                 (if writable
                     (progn (is equal '("target.org" "source.org") (reverse saved))
                            (false (search "Moved" source))
                            (true (search (format nil "** Moved~%its text") target)))
                     (progn (is equal '() saved)
                            (true (search (format nil "* Moved~%its text") source))
                            (false (search "Moved" target))))))
          (forget-file-buffers))))))

(defun actions-in-turn (steps quiet)
  "The actions of a test session (QUEUE-TEST-KEYS) that call STEPS, functions of no
arguments, each once QUIET, a function of the session's frontend, is true again after
the one before it."
  (and steps
       (list (first steps)
             (session-awaited quiet :then (actions-in-turn (rest steps) quiet)))))

(defun refiled-files (steps &key (target-text (format nil "* Target~%"))
                               (source-text (format nil "* Keep~%* One~%its text~%* Two~%more~%")))
  "What source.org and target.org hold on disk after STEPS, functions called in turn
in a session visiting the first, each with three functions: one refiling the heading
of a title into the target's, one giving a file's buffer, one saving it; and which of
the two are modified still, a buffer killed being left out. Two strings and a list of
names. The two files hold SOURCE-TEXT and TARGET-TEXT at first."
  (with-test-directory (dir)
    (let ((source (namestring (merge-pathnames "source.org" dir)))
          (target (namestring (merge-pathnames "target.org" dir)))
          (modified '()))
      (alexandria:write-string-into-file source-text source)
      (alexandria:write-string-into-file target-text target)
      (flet ((refile (title)
               (let* ((buffer (tuatara.buffer:find-buffer "source.org"))
                      (tree (tuatara.defaults::org-parse-tree (tuatara.defaults::org-parse-now buffer))))
                 (tuatara.defaults::org-refile-subtree buffer (tuatara.defaults::org-headline-titled tree title)
                                                       (list :olp target "Target"))))
             (quiet (f)
               (declare (ignore f))
               (and (null tuatara.runtime:*jobs*)
                    (notany (lambda (name)
                              (let ((buffer (tuatara.buffer:find-buffer name)))
                                (and buffer (tuatara.io:saving-p buffer))))
                            '("source.org" "target.org")))))
        (unwind-protect
             (progn
               (run-keys (actions-in-turn
                          (append (list (lambda () (tuatara.io:visit-file target)))
                                  (loop for step in steps
                                        collect (let ((step step))
                                                  (lambda ()
                                                    (funcall step #'refile #'tuatara.buffer:find-buffer
                                                             (lambda (name)
                                                               (tuatara.defaults::save-buffer-with-care
                                                                (tuatara.buffer:find-buffer name)))))))
                                  (list (lambda ()
                                          (setf modified (remove-if-not
                                                          (lambda (name)
                                                            (let ((buffer (tuatara.buffer:find-buffer name)))
                                                              (and buffer (tuatara.buffer:buffer-modified-p buffer))))
                                                          '("source.org" "target.org"))))))
                          #'quiet)
                         :file source :width 80 :height 12)
               (values (alexandria:read-file-into-string source) (alexandria:read-file-into-string target) modified))
          (forget-file-buffers))))))

(define-modal-test (org refiled-entry-undone-in-the-target)
  ;; the target had changes of its own, so it is not saved for you; the refiling undone there, then saved: the
  ;; source is not saved without the entry
  (multiple-value-bind (source target modified)
      (refiled-files (list (lambda (refile buffer save)
                             (declare (ignore save))
                             (tuatara.buffer:buffer-insert (funcall buffer "target.org") 0 (format nil "# mine~%"))
                             (funcall refile "One"))
                           (lambda (refile buffer save)
                             (declare (ignore refile))
                             (tuatara.buffer:buffer-undo (funcall buffer "target.org"))
                             (funcall save "target.org"))))
    (true (search "* One" source) "~a" source)
    (false (search "One" target) "~a" target)
    (is equal '("source.org") modified))
  ;; not undone, but saved: both are on disk as they are shown
  (multiple-value-bind (source target modified)
      (refiled-files (list (lambda (refile buffer save)
                             (declare (ignore save))
                             (tuatara.buffer:buffer-insert (funcall buffer "target.org") 0 (format nil "# mine~%"))
                             (funcall refile "One"))
                           (lambda (refile buffer save) (declare (ignore refile buffer)) (funcall save "target.org"))))
    (false (search "One" source))
    (true (search (format nil "** One~%its text") target))
    (is equal '() modified)))

(define-test (org refiled-entry-counted-by-whole-lines)
  ;; an entry is in a file when its lines stand there whole, once more than before it was put there
  (flet ((n (entry text) (tuatara.defaults::org-entry-count (format nil entry) (format nil text))))
    (is = 0 (n "** Call Bo~%" "* T~%** Call Bo Lind~%"))
    (is = 0 (n "** Call Bo~%" "* T~%*** Call Bo~%"))
    (is = 1 (n "** Call Bo~%" "* T~%** Call Bo"))
    (is = 2 (n "** Call Bo~%~%" "** Call Bo~%** Call Bo~%"))
    (is = 0 (n "** Call Bo~%now~%" "** Call Bo~%nowhere~%"))
    (is = 0 (n "~%" "~%~%"))
    (let ((text (format nil "~{~a~}" (make-list 200000 :initial-element (format nil "** a b~%")))))
      (true (< (nth-value 1 (measuring (n "** a" text))) 2)))))

(defmacro with-answers ((asked answer) &body body)
  "Run BODY with every question answered yes when ANSWER, a form, is true, else no, the words of each, its details
after it, pushed on ASKED, a variable."
  (alexandria:with-gensyms (put)
    `(flet ((,put (f prompt &key details &allow-other-keys)
              (declare (ignore f))
              (push (format nil "~a ~@[~a~]" prompt details) ,asked)
              ,answer))
       (sb-int:encapsulate 'tuatara.defaults::y-or-n-p* 'answered #',put)
       (sb-int:encapsulate 'tuatara.defaults::yes-or-no-p* 'answered #',put)
       (unwind-protect (progn ,@body)
         (sb-int:unencapsulate 'tuatara.defaults::y-or-n-p* 'answered)
         (sb-int:unencapsulate 'tuatara.defaults::yes-or-no-p* 'answered)))))

(defun target-changed (refile buffer save)
  "A step of REFILED-FILES: a change of its own made in target.org by BUFFER, then One refiled into it by REFILE."
  (declare (ignore save))
  (tuatara.buffer:buffer-insert (funcall buffer "target.org") 0 (format nil "# mine~%"))
  (funcall refile "One"))

(define-modal-test (org refiled-one-line-entry-not-taken-for-another)
  ;; the refiling undone in the target, whose other headings begin or end as the entry does: the source is not saved
  (dolist (target '("* Target~%** Call Bo Lind~%" "* Target~%*** Call Bo~%" "* Target~%** Call Bo~%"))
    (multiple-value-bind (source target modified)
        (refiled-files (list (lambda (refile buffer save)
                               (declare (ignore save))
                               (tuatara.buffer:buffer-insert (funcall buffer "target.org") 0 (format nil "# mine~%"))
                               (funcall refile "Call Bo"))
                             (lambda (refile buffer save)
                               (declare (ignore refile))
                               (tuatara.buffer:buffer-undo (funcall buffer "target.org"))
                               (funcall save "target.org")))
                       :source-text (format nil "* Keep~%* Call Bo~%") :target-text (format nil target))
      (true (search "* Call Bo" source) "~a" target)
      (is equal '("source.org") modified "~a" target))))

(define-modal-test (org source-saved-by-hand-asks-for-the-target)
  ;; the source saved while the target with the entry is not: the target is saved first, or neither is
  (dolist (yes '(t nil))
    (let ((asked '()))
      (with-answers (asked yes)
        (multiple-value-bind (source target modified)
            (refiled-files (list #'target-changed
                                 (lambda (refile buffer save)
                                   (declare (ignore refile buffer))
                                   (funcall save "source.org"))))
          (is = 1 (length asked))
          (true (search "Save target.org first?" (first asked)))
          (is eq yes (null (search "One" source)))
          (is eq yes (and (search "** One" target) t))
          (is equal (if yes '() '("source.org" "target.org")) modified)))))
  ;; a change of your own in the source is saved with it, as you asked for the save
  (let ((asked '()))
    (with-answers (asked t)
      (multiple-value-bind (source target modified)
          (refiled-files (list #'target-changed
                               (lambda (refile buffer save)
                                 (declare (ignore refile))
                                 (tuatara.buffer:buffer-insert (funcall buffer "source.org") 0 (format nil "# more~%"))
                                 (funcall save "source.org"))))
        (is string= (format nil "# more~%* Keep~%* Two~%more~%") source)
        (true (search "** One" target))
        (is equal '() modified))))
  ;; undone in the source, there is nothing to ask
  (let ((asked '()))
    (with-answers (asked nil)
      (multiple-value-bind (source target modified)
          (refiled-files (list #'target-changed
                               (lambda (refile buffer save)
                                 (declare (ignore refile save))
                                 (tuatara.buffer:buffer-undo (funcall buffer "source.org")))
                               (lambda (refile buffer save)
                                 (declare (ignore refile))
                                 (tuatara.buffer:buffer-insert (funcall buffer "source.org") 0 (format nil "# more~%"))
                                 (funcall save "source.org"))))
        (is equal '() asked)
        (true (search "* One" source))
        (false (search "One" target))
        (is equal '("target.org") modified))))
  ;; undone and done again, there is
  (let ((asked '()))
    (with-answers (asked nil)
      (multiple-value-bind (source target modified)
          (refiled-files (list #'target-changed
                               (lambda (refile buffer save)
                                 (declare (ignore refile save))
                                 (tuatara.buffer:buffer-undo (funcall buffer "source.org")))
                               (lambda (refile buffer save)
                                 (declare (ignore refile))
                                 (tuatara.buffer:buffer-redo (funcall buffer "source.org"))
                                 (funcall save "source.org"))))
        (is = 1 (length asked))
        (true (search "* One" source))
        (false (search "One" target))
        (is equal '("source.org" "target.org") modified)))))

(defun refiled-round (refile buffer save)
  "A step of REFILED-FILES: a change of its own made in source.org and target.org, found by BUFFER, then One refiled
from the first to the second by REFILE and Deux from the second to the first."
  (declare (ignore save))
  (dolist (name '("source.org" "target.org"))
    (tuatara.buffer:buffer-insert (funcall buffer name) 0 (format nil "# mine~%")))
  (funcall refile "One")
  (let ((target (funcall buffer "target.org")))
    (tuatara.defaults::org-refile-subtree
     target
     (tuatara.defaults::org-headline-titled
      (tuatara.defaults::org-parse-tree (tuatara.defaults::org-parse-now target)) "Deux")
     (list :olp (tuatara.buffer:buffer-file (funcall buffer "source.org")) "Keep"))))

(defun refiled-round-saved (how &key (answer t) before round more (refile #'refiled-round))
  "What came of an entry refiled each way between source.org and target.org, which have changes of their own
\(REFILED-ROUND), and saved by HOW, a function of the two functions REFILED-FILES gives a step to find and save a
buffer, every question answered ANSWER: the two texts, the names still modified, the questions, what was said, and for
each moment looked at whether both entries were in a file on disk. BEFORE, a function of the first of those functions,
is called first; ROUND, as WITH-RENAMES has it, round each renaming; MORE are the steps after, as REFILED-FILES has
them. ANSWER may be a list, an answer to each question in turn, :QUIT for C-g; REFILE is another step to refile with."
  (let ((asked '()) (said '()) (held '()))
    (flet ((look (target)
             (let ((texts (loop for file in (directory (merge-pathnames "*.*" (directory-namestring target))
                                                       :resolve-symlinks nil)
                                collect (alexandria:read-file-into-string file))))
               (push (loop for title in '("One" "Deux")
                           always (some (lambda (text) (and (search (format nil "* ~a~%" title) text) t)) texts))
                     held))))
      (multiple-value-bind (source target modified)
          (gathering-messages (said)
            (with-answers (asked (let ((now (if (consp answer) (pop answer) answer)))
                                   (if (eq now :quit) (tuatara.command:keyboard-quit-signal) now)))
              (with-renames ((lambda (rename target)
                               (look target)
                               (prog1 (if round (funcall round rename target) (funcall rename))
                                 (look target))))
                (refiled-files (list* refile
                                      (lambda (refile buffer save)
                                        (declare (ignore refile))
                                        (when before (funcall before buffer))
                                        (funcall how buffer save))
                                      more)
                               :target-text (format nil "* Target~%* Deux~%")))))
        (list source target modified (reverse asked) (reverse said) held)))))

(defun source-saved (buffer save)
  "A way for REFILED-ROUND-SAVED to save: source.org by SAVE."
  (declare (ignore buffer))
  (funcall save "source.org"))

(defun said-count (words said)
  "How many of SAID, a list of strings, have WORDS in them."
  (count-if (lambda (line) (search words line)) said))

(define-modal-test (org refiled-round-and-saved-together)
  ;; an entry each way between two files with changes of their own: one question, and both are written or neither,
  ;; each entry in a file on disk all the while
  (flet ((every-one (buffer save)
           (declare (ignore save))
           (tuatara.defaults::save-buffers-saying (list (funcall buffer "source.org") (funcall buffer "target.org"))
                                                  nil)))
    (dolist (how (list #'source-saved #'every-one))
      (destructuring-bind (source target modified asked said held) (refiled-round-saved how)
        (is = 1 (length asked) "~a" asked)
        (true (search "Save source.org and target.org together?" (first asked)) "~a" asked)
        (false (search "One" source))
        (true (search "** Deux" source))
        (true (search "** One" target))
        (false (search "Deux" target))
        (is equal '() modified "~a" said)
        (is = 1 (said-count "Wrote" said) "~a" said)
        (is equal '(t t t t) held))
      (destructuring-bind (source target modified asked said held) (refiled-round-saved how :answer nil)
        (is = 1 (length asked) "~a" asked)
        (true (and (search "* One" source) (not (search "mine" source))))
        (is string= (format nil "* Target~%* Deux~%") target)
        (is equal '("source.org" "target.org") modified)
        (is = 1 (said-count "source.org and target.org are not saved" said) "~a" said)
        (is equal '() held)))
    ;; one that cannot be written beside its own: neither is, and that is said once, with what to do
    (destructuring-bind (source target modified asked said held)
        (refiled-round-saved #'source-saved
                             :before (lambda (buffer)
                                       (let ((file (namestring (tuatara.buffer:buffer-file
                                                                (funcall buffer "target.org")))))
                                         (sb-posix:link file (concatenate 'string file ".second")))))
      (is = 1 (length asked))
      (is equal '() held)
      (true (and (search "* One" source) (not (search "mine" source))))
      (is string= (format nil "* Target~%* Deux~%") target)
      (is equal '("source.org" "target.org") modified)
      (is = 1 (said-count "not saved" said) "~a" said)
      (true (plusp (said-count "second name (a hard link). Save target.org as another file" said)) "~a" said))
    ;; done as it says: written as another file, and the first is saved with it
    (let ((other nil))
      (destructuring-bind (source target modified asked said held)
          (refiled-round-saved #'source-saved
                               :before (lambda (buffer)
                                         (let ((file (namestring (tuatara.buffer:buffer-file
                                                                  (funcall buffer "target.org")))))
                                           (sb-posix:link file (concatenate 'string file ".second"))))
                               :more (list (lambda (refile buffer save)
                                             (declare (ignore refile save))
                                             (let ((target (funcall buffer "target.org")))
                                               (setf other (merge-pathnames "other.org"
                                                                            (tuatara.buffer:buffer-file target)))
                                               (tuatara.defaults::save-buffer-with-care target
                                                                                        :path (namestring other))))
                                           (lambda (refile buffer save)
                                             (declare (ignore refile buffer))
                                             (funcall save "source.org"))
                                           (lambda (refile buffer save)
                                             (declare (ignore refile buffer save))
                                             (setf other (alexandria:read-file-into-string other)))))
        (declare (ignore asked held))
        (is string= (format nil "* Target~%* Deux~%") target)
        (true (and (search "** One" other) (not (search "Deux" other))) "~a" other)
        (true (and (search "** Deux" source) (not (search "One" source))) "~a: ~a" source said)
        (is equal '() modified "~a" said)))))

(define-modal-test (org refiled-round-one-not-in-place)
  ;; the second cannot take its place once the first has: what is said last names where its new text is; saved later,
  ;; that text is taken away
  (flet ((round-saved (&rest more)
           (let ((refused nil))
             (refiled-round-saved #'source-saved
                                  :round (lambda (rename target)
                                           (if (and (search "target.org" target) (not (shiftf refused t)))
                                               nil
                                               (funcall rename)))
                                  :more more))))
    (let ((left '()))
      (flet ((look (refile buffer save)
               (declare (ignore refile save))
               (push (tuatara.io:new-text-left (tuatara.buffer:buffer-file (funcall buffer "target.org"))) left)))
        (destructuring-bind (source target modified asked said held) (round-saved #'look)
          (declare (ignore asked held))
          (true (search "** Deux" source))
          (is string= (format nil "* Target~%* Deux~%") target)
          (is equal '("target.org") modified)
          (true (search ".target.org.tuatara-new" (first (last said))) "~a" said)
          (true (first left)))
        (setf left '())
        (destructuring-bind (source target modified asked said held)
            (round-saved (lambda (refile buffer save) (declare (ignore refile buffer)) (funcall save "target.org"))
                         #'look)
          (declare (ignore source asked held))
          (true (search "** One" target))
          (is equal '() modified "~a" said)
          (is equal '(nil) left))))))

(defun source-saved-or-quit (buffer save)
  "A way for REFILED-ROUND-SAVED to save: source.org by SAVE, C-g in a question of it said as the editor says it."
  (declare (ignore buffer))
  (handler-case (funcall save "source.org")
    (tuatara.runtime:quit (e) (tuatara.defaults::message "~a" e))))

(defmacro with-failing-save ((name) &body body)
  "Run BODY with every save of a buffer called NAME failing as it begins, as when gpg cannot be run."
  `(progn
     (sb-int:encapsulate 'tuatara.io::begin-save 'failing
                         (lambda (f buffer &rest more)
                           (if (string= ,name (tuatara.buffer:buffer-name buffer))
                               (error "gpg cannot be run")
                               (apply f buffer more))))
     (unwind-protect (progn ,@body)
       (sb-int:unencapsulate 'tuatara.io::begin-save 'failing))))

(define-modal-test (org refiled-source-unsaved-when-the-target-is-not)
  ;; whatever stops the save of the target, the source is not saved either, and that is said: the entry is in a file
  ;; whatever is answered, for an entry one way as for one each way
  (labels ((target-file (buffer) (namestring (tuatara.buffer:buffer-file (funcall buffer "target.org"))))
           (plaintext (buffer) (setf (tuatara.buffer:buffer-local (funcall buffer "target.org") :plaintext) t))
           (changed (buffer)
             (alexandria:write-string-into-file (format nil "* Target~%* Deux~%* Others~%") (target-file buffer)
                                                :if-exists :supersede))
           (protected (buffer) (sb-posix:chmod (target-file buffer) #o444))
           (failing-rename (rename target)
             (if (search "target.org" target) (error "the disk failed") (funcall rename)))
           (check (what refile answer questions &rest more)
             (destructuring-bind (source target modified asked said held)
                 (apply #'refiled-round-saved #'source-saved-or-quit :answer answer :refile refile more)
               (declare (ignore held))
               (is = questions (length asked) "~a: ~a" what asked)
               (true (search "* One" source) "~a: ~a ~a" what source said)
               (true (search "* Deux" target) "~a: ~a" what target)
               (true (member "source.org" modified :test #'string=) "~a: ~a" what said)
               (true (plusp (count-if (lambda (line) (and (search "source.org" line) (search "not saved" line))) said))
                     "~a: ~a" what said))))
    (dolist (refile (list #'target-changed #'refiled-round))
      (check "no to the first question" refile '(nil) 1)
      (check "C-g in the first question" refile '(:quit) 1)
      (dolist (last '(nil :quit))
        (check "Save unencrypted?" refile (list t last) 2 :before #'plaintext)
        (check "write-protected" refile (list t last) 2 :before #'protected)
        (check "changed on disk" refile (list t last) 2 :before #'changed))
      (with-failing-save ("target.org") (check "an error as it begins" refile t 1)))
    ;; both are written at once in a round: only one way does the source wait for the end of the other's save
    (check "the disk fails" #'target-changed t 1 :round #'failing-rename)))

(define-modal-test (org refiled-target-put-off-and-given-up)
  ;; the save of the target put off, and given up then: the source is not saved, which is said, and neither the yes
  ;; nor what was to follow is kept for a later save
  (dolist (refile (list #'target-changed #'refiled-round))
    (let ((followed 0) (put-off nil))
      (flet ((off (buffer)
               (when (string= "target.org" (tuatara.buffer:buffer-name buffer)) (setf put-off t) :later)))
        (let ((tuatara.defaults::*before-save-functions* (append tuatara.defaults::*before-save-functions*
                                                                 (list #'off))))
          (destructuring-bind (source target modified asked said held)
              (refiled-round-saved (lambda (buffer save)
                                     (declare (ignore save))
                                     (tuatara.defaults::save-buffer-with-care
                                      (funcall buffer "source.org")
                                      :then (lambda (b) (declare (ignore b)) (incf followed)))
                                     (tuatara.defaults::save-given-up (funcall buffer "target.org")))
                                   :refile refile)
            (declare (ignore target held))
            (true put-off)
            (is = 1 (length asked))
            (true (search "* One" source))
            (is equal '("source.org" "target.org") modified)
            (true (plusp (said-count (if (eq refile #'refiled-round)
                                         "source.org and target.org are not saved, as target.org was not"
                                         "source.org is not saved")
                                     said))
                  "~a" said)
            (is = 0 followed)
            (false tuatara.defaults::*joint-saves*)))))))

;; Regression: the save put off was dropped, and no one waiting for it was told.
(define-modal-test (org refiled-source-put-off-is-made-or-given-up)
  ;; asked for twice while the target is saved: made once the entry is seen on disk, what follows each done; made too
  ;; when the refiling is undone meanwhile; given up when the entry is not found
  (dolist (what '(:seen :undone :not-found))
    (let ((followed '()) (given-up '()) (put-off :not-looked) (asked '()))
      (flet ((saves (refile buffer save)
               (declare (ignore refile save))
               (let ((source (funcall buffer "source.org")))
                 (dolist (word '(:first :second))
                   (let ((word word))
                     (tuatara.defaults::save-buffer-with-care source :then (lambda (b)
                                                                             (declare (ignore b))
                                                                             (push word followed)))))
                 (true (tuatara.defaults::save-put-off-p source) "~a" what)
                 (when (eq what :undone) (tuatara.buffer:buffer-undo source))))
             (look (refile buffer save)
               (declare (ignore refile save))
               (setf put-off (tuatara.defaults::save-put-off-p (funcall buffer "source.org"))))
             (entry-seen (&rest arguments) (declare (ignore arguments)) (values (not (eq what :not-found)) 0)))
        (let ((tuatara.defaults::*save-given-up-functions*
                (cons (lambda (buffer) (push (tuatara.buffer:buffer-name buffer) given-up))
                      tuatara.defaults::*save-given-up-functions*)))
          (with-answers (asked t)
            (with-functions-replaced ((tuatara.defaults::org-entry-on-disk-p #'entry-seen))
              (with-renames ((lambda (rename target) (declare (ignore target)) (sleep 1/2) (funcall rename)))
                (refiled-files (list #'target-changed #'saves #'look)))))))
      (is eq nil put-off "~a" what)
      (is equal (if (eq what :not-found) '() '(:first :second)) (reverse followed) "~a" what)
      (is equal (if (eq what :not-found) '("source.org") '()) given-up "~a" what))))

;; Regression: a save waiting for a refiled entry was made of whatever file the buffer visited by then, and counted as
;; one of the file asked for; of a buffer killed it was dropped without a word.
(define-modal-test (org refiled-source-put-off-is-of-the-file-asked-for)
  (loop for (what words) in '((:saved-as "source.org is not saved: its buffer was saved as other.org before it")
                              (:killed "source.org is not saved: its buffer was killed first"))
        do (let ((followed '()))
             (destructuring-bind (source target modified asked said held)
                 (refiled-round-saved
                  (lambda (buffer save)
                    (declare (ignore save))
                    (let ((source (funcall buffer "source.org")))
                      (tuatara.defaults::save-buffer-with-care source :then (lambda (b)
                                                                              (declare (ignore b))
                                                                              (push :own followed)))
                      (true (tuatara.defaults::save-put-off-p source) "~a" what)
                      (if (eq what :killed)
                          (tuatara.buffer:kill-buffer source)
                          (true (tuatara.defaults::save-buffer-with-care
                                 source :path (concatenate 'string (directory-namestring
                                                                    (tuatara.buffer:buffer-file source))
                                                           "other.org"))))))
                  :refile #'target-changed
                  :round (lambda (rename target)
                           (when (search "target.org" target) (sleep 1))
                           (funcall rename)))
               (declare (ignore modified asked held))
               (true (search "* One" source) "~a: ~a" what source)
               (true (search "** One" target) "~a: ~a" what target)
               (is equal '() followed "~a" what)
               (is = 1 (said-count words said) "~a: ~a" what said)
               (let ((other (tuatara.buffer:find-buffer "other.org")))
                 (when other (tuatara.buffer:kill-buffer other)))))))

;; Regression: a save of the source tried again while the target's own waited asked the same question again.
(define-modal-test (org refiled-target-asked-about-once-for-one-save)
  (let* ((held t)
         (tuatara.defaults::*before-save-functions*
           (append tuatara.defaults::*before-save-functions*
                   (list (lambda (buffer)
                           (when (and held (string= "target.org" (tuatara.buffer:buffer-name buffer)))
                             (tuatara.defaults::put-off-save buffer)
                             :later))))))
    (destructuring-bind (source target modified asked said held-both)
        (refiled-round-saved (lambda (buffer save)
                               (funcall save "source.org")
                               ;; as when what lays the source out is done
                               (tuatara.defaults::make-waiting-saves (funcall buffer "source.org"))
                               (true (tuatara.defaults::save-put-off-p (funcall buffer "source.org")))
                               (setf held nil)
                               (tuatara.defaults::make-waiting-saves (funcall buffer "target.org")))
                             :refile #'target-changed)
      (declare (ignore held-both))
      (is = 1 (length asked) "~a" asked)
      (false (search "* One" source) "~a ~a" source said)
      (true (search "** One" target) "~a" target)
      (is equal '() modified "~a" said))))

(define-modal-test (org refiled-source-put-off-is-made-as-the-editor-ends)
  ;; asked for before that, it is saved once the entry is seen on disk, nothing asked: the target being written, or its
  ;; own save waiting to be laid out
  (dolist (target-put-off '(nil t))
    (let ((tuatara.defaults::*before-save-functions*
            (append tuatara.defaults::*before-save-functions*
                    (list (lambda (buffer)
                            (when (and target-put-off (null tuatara.defaults::*ending-under-way*)
                                       (string= "target.org" (tuatara.buffer:buffer-name buffer)))
                              (tuatara.defaults::put-off-save buffer)
                              :later))))))
      (destructuring-bind (source target modified asked said held)
          (refiled-round-saved
           (lambda (buffer save)
             (funcall save "source.org")
             (true (tuatara.defaults::save-put-off-p (funcall buffer "source.org")))
             (with-functions-replaced ((tuatara.defaults::wait-for-copies-deleted (constantly nil)))
               (said-at-the-end (lambda () (tuatara.defaults::end-saves-unasked 20)))))
           :refile #'target-changed
           :round (lambda (rename target)
                    (when (search "target.org" target) (sleep 1))
                    (funcall rename)))
        (declare (ignore held))
        (is = 1 (length asked) "~a: ~a" target-put-off asked)
        (false (search "* One" source) "~a: ~a ~a" target-put-off source said)
        (true (search "** One" target) "~a: ~a" target-put-off target)
        (is equal '() modified "~a: ~a" target-put-off said)))))

(define-modal-test (org refiled-target-killed-while-it-is-saved)
  ;; the target closed while its save is still being written: its file is looked at once that has ended
  (dolist (refile (list #'target-changed #'refiled-round))
    (destructuring-bind (source target modified asked said held)
        (refiled-round-saved (lambda (buffer save)
                               (funcall save "source.org")
                               (tuatara.buffer:kill-buffer (funcall buffer "target.org")))
                             :refile refile
                             :round (lambda (rename target)
                                      (when (search "target.org" target) (sleep 1))
                                      (funcall rename)))
      (declare (ignore asked held))
      (false (search "* One" source) "~a ~a" source said)
      (true (search "** One" target))
      (is equal '() modified "~a" said)
      (is = 0 (said-count "not saved" said) "~a" said)
      (is = 0 (said-count "does not hold" said) "~a" said))))

(defun putting-off (buffer)
  "A function of *BEFORE-SAVE-FUNCTIONS* as one that lays a text out first: it puts the save of BUFFER off once, a
line added meanwhile."
  (unless (shiftf (tuatara.buffer:buffer-local buffer 'put-off-once) t)
    (let ((path tuatara.defaults::*save-path*) (then tuatara.defaults::*save-then*))
      (tuatara.defaults::work-later buffer "laying it out" (lambda () (sleep 1/50))
                                    (lambda (result)
                                      (declare (ignore result))
                                      (tuatara.buffer:buffer-insert buffer 0 (format nil "# laid out~%"))
                                      (tuatara.defaults::save-buffer-with-care buffer :path path :then then))))
    :later))

(define-modal-test (org refiled-round-made-ready-first)
  ;; files laid out before they are saved: one question, one save of both once both are ready, what follows each save
  ;; done once and with its own buffer
  (let ((followed '()))
    (let ((tuatara.defaults::*before-save-functions* (append tuatara.defaults::*before-save-functions*
                                                             (list 'putting-off))))
      (dolist (order '(:last :first))
        (when (eq order :first)
          (setf tuatara.defaults::*before-save-functions*
                (cons 'putting-off (butlast tuatara.defaults::*before-save-functions*))))
        (setf followed '())
        (destructuring-bind (source target modified asked said held)
            (refiled-round-saved (lambda (buffer save)
                                   (declare (ignore save))
                                   (tuatara.defaults::save-buffer-with-care
                                    (funcall buffer "source.org")
                                    :then (lambda (buffer) (push (tuatara.buffer:buffer-name buffer) followed)))))
          (is = 1 (length asked) "~a" asked)
          (true (and (search "# laid out" source) (search "** Deux" source)))
          (true (and (search "# laid out" target) (search "** One" target)))
          (is equal '() modified)
          (is equal '("source.org") followed)
          (is = 1 (said-count "Wrote" said) "~a" said)
          (false (some (lambda (line) (search "save again" line)) said))
          (true (plusp (said-count "are saved together once target.org is ready" said)) "~a" said)
          (is equal '(t t t t) held))))))

(defun ready-at-once (buffer)
  "A function of *BEFORE-SAVE-FUNCTIONS* that puts the save of BUFFER off once and makes it itself before it returns,
as when what it waited for is over at once."
  (unless (shiftf (tuatara.buffer:buffer-local buffer 'put-off-once) t)
    (tuatara.defaults::save-buffer-with-care buffer :path tuatara.defaults::*save-path*
                                                    :then tuatara.defaults::*save-then*)
    :later))

(define-modal-test (org refiled-round-one-ready-at-once)
  ;; a save put off and made on the spot, while the files are made ready to be written together: that save is of them
  ;; all too, none is written by itself, and none is left waiting
  (dolist (order '(:last :first))
    (let ((tuatara.defaults::*before-save-functions*
            (if (eq order :first)
                (cons 'ready-at-once tuatara.defaults::*before-save-functions*)
                (append tuatara.defaults::*before-save-functions* (list 'ready-at-once))))
          (tuatara.defaults::*joint-saves* '()))
      (destructuring-bind (source target modified asked said held) (refiled-round-saved #'source-saved)
        (is = 1 (length asked) "~a" asked)
        (true (search "** Deux" source))
        (true (search "** One" target))
        (is equal '() modified "~a" said)
        (is equal '(t t t t) held)
        (is equal '() tuatara.defaults::*joint-saves*)
        (is = 0 (said-count "saved together once" said) "~a" said)
        (is = 1 (said-count "Wrote" said) "~a" said)))))

(define-modal-test (org refiled-round-one-large-with-a-table-of-contents)
  ;; one of the two is large and has its table of contents made as it is saved: both entries are on disk at every step,
  ;; and the table is in what is written
  (destructuring-bind (source target modified asked said held)
      (refiled-round-saved #'source-saved
                           :before (lambda (buffer)
                                     (let ((target (funcall buffer "target.org")))
                                       (tuatara.buffer:buffer-insert
                                        target (tuatara.buffer:buffer-size target)
                                        (format nil "* Contents :TOC:~%~{* Filler ~d~%some words under it~%~}"
                                                (loop for i below 12000 collect i))))))
    (is = 1 (length asked) "~a" asked)
    (true (< (* 300 1024) (length target)))
    (true (search "- [[#filler-11999][Filler 11999]]" target))
    (true (search "** Deux" source))
    (true (search "** One" target))
    (is equal '() modified "~a" said)
    (is equal '(t t t t) held)
    (is = 1 (said-count "Wrote" said) "~a" said)))

(define-modal-test (org refiled-round-edited-meanwhile)
  ;; typed in while both are written: what is written is what was there, and the typing is not saved
  (let ((buffer-of nil))
    (destructuring-bind (source target modified asked said held)
        (refiled-round-saved (lambda (buffer save)
                               (setf buffer-of buffer)
                               (funcall save "source.org")
                               (tuatara.buffer:buffer-insert (funcall buffer-of "target.org") 0 (format nil "typed~%")))
                             :round (lambda (rename target)
                                      (declare (ignore target))
                                      (sleep 1/2)
                                      (funcall rename)))
      (is = 1 (length asked))
      (true (search "** Deux" source))
      (true (and (search "** One" target) (not (search "typed" target))))
      (is equal '("target.org") modified "~a" said)
      (is equal '(t t t t) held))))

(defparameter *delay-longest* 1/20
  "The longest wait, in seconds, REFILED-ROUND-WITH-DELAYS puts before a step of a save.")

(defun refiled-round-with-delays (kind)
  "What REFILED-ROUND-SAVED returns when every step of writing the two files is held up for a random time,
*DELAY-LONGEST* at most, and KIND happens meanwhile, at a random moment: :NOTHING, :REFUSED, an answer no; :ERROR, a disk that fails
in one step; :QUIT, the keys that quit; :AGAIN, a second save of the other file; :EDIT, typing in it; :STOP, the save
stopped; or :WAIT, a file that has to be made ready first."
  (let ((failing (and (eq kind :error) (random 4))) (steps 0)
        (tuatara.defaults::*before-save-functions*
          (append tuatara.defaults::*before-save-functions* (and (eq kind :wait) (list 'putting-off)))))
    (flet ((held-up (f &rest arguments)
             (sleep (random (float *delay-longest*)))
             (when (eql failing (1- (incf steps))) (error "the disk failed"))
             (multiple-value-prog1 (apply f arguments) (sleep (random (float *delay-longest*)))))
           (meanwhile (buffer save)
             (let ((target (funcall buffer "target.org")))
               (case kind
                 (:again (funcall save "target.org"))
                 (:edit (tuatara.buffer:buffer-insert target 0 (format nil "typed~%")))
                 (:stop (let ((job (tuatara.io:save-of target)))
                          (when job (setf (car (tuatara.io::save-job-cancel job)) t))))))))
      (sb-int:encapsulate 'tuatara.io::write-beside 'held-up #'held-up)
      (unwind-protect
           (refiled-round-saved
            (lambda (buffer save)
              (funcall save "source.org")
              (let ((at (+ (get-internal-real-time)
                           (random (ceiling (* 6 *delay-longest* internal-time-units-per-second))))))
                (tuatara.frontend.fake:fake-queue-event
                 (tuatara.command::frame-frontend (tuatara.command::editor-frame tuatara.command:*editor*))
                 (session-awaited (lambda (f) (declare (ignore f)) (>= (get-internal-real-time) at))
                                  :then (list (if (eq kind :quit) "C-g" (lambda () (meanwhile buffer save))))))))
            :answer (not (eq kind :refused))
            :round (lambda (rename target) (declare (ignore target)) (held-up rename))
            ;; what was set going meanwhile ends before the session does
            :more (list (lambda (refile buffer save) (declare (ignore refile buffer save)) (sleep *delay-longest*))
                        (lambda (refile buffer save) (declare (ignore refile buffer save)))))
        (sb-int:unencapsulate 'tuatara.io::write-beside 'held-up)))))

(define-modal-test (org refiled-round-whatever-happens-meanwhile)
  ;; in whatever order the steps come and whatever is done meanwhile, each entry is in a file on disk all the while,
  ;; both files are written or neither, and what is said is what was done
  (let ((*random-state* (sb-ext:seed-random-state 24)))
    (dotimes (round 3)
      (dolist (kind '(:nothing :refused :error :quit :again :edit :stop :wait))
        (destructuring-bind (source target modified asked said held) (refiled-round-with-delays kind)
          (declare (ignore modified))
          (let ((source-new (and (search "** Deux" source) (not (search "One" source))))
                (target-new (and (search "** One" target) (not (search "Deux" target))))
                (wrote (plusp (said-count "Wrote" said))))
            (is = 1 (length asked) "~a: ~a" kind asked)
            (true (every #'identity held) "~a: ~a" kind held)
            (is eq (and (or source-new target-new) t) wrote "~a: ~a" kind said)
            ;; one alone only when the disk fails between the two renames, and where the other's text is, is said
            (true (or (eq (and source-new t) (and target-new t))
                      (and (eq kind :error) (plusp (said-count ".tuatara-new" said))))
                  "~a: ~a ~a ~a" kind said source target)
            (case kind
              (:refused (false source-new))
              ((:nothing :edit :again :wait) (true source-new "~a: ~a" kind said)))
            (when (eq kind :error)
              (true (or source-new (search "the disk failed" (format nil "~a" said))) "~a" said))))))))

(define-modal-test (org refiled-entry-looked-for-again)
  ;; undone in the target and saved, then made again there and saved: the source is saved after all
  (multiple-value-bind (source target modified)
      (refiled-files (list #'target-changed
                           (lambda (refile buffer save)
                             (declare (ignore refile))
                             (tuatara.buffer:buffer-undo (funcall buffer "target.org"))
                             (funcall save "target.org"))
                           (lambda (refile buffer save)
                             (declare (ignore refile))
                             (tuatara.buffer:buffer-redo (funcall buffer "target.org"))
                             (funcall save "target.org"))))
    (false (search "One" source))
    (true (search "** One" target))
    (is equal '() modified))
  ;; changed in the target before it was saved: only what is known is said
  (let ((said '()) (asked '()))
    (multiple-value-bind (source target modified)
        (gathering-messages (said)
          (with-answers (asked nil)
            (refiled-files (list #'target-changed
                                 (lambda (refile buffer save)
                                   (declare (ignore refile))
                                   (let* ((target (funcall buffer "target.org"))
                                          (at (search "its text" (tuatara.buffer:buffer-string target))))
                                     (tuatara.buffer:buffer-insert target at "now "))
                                   (funcall save "target.org"))
                                 (lambda (refile buffer save)
                                   (declare (ignore refile buffer))
                                   (funcall save "source.org"))))))
      (true (search "* One" source))
      (true (search "now its text" target))
      (is equal '("source.org") modified)
      (true (some (lambda (line) (search (format nil "target.org on disk does not hold the entry as it was refiled to ~
                                                      it (not saved, or changed")
                                         line))
                  said)
            "~a" said)
      (is = 1 (length asked))
      (false (some (lambda (line) (search "in no file" line)) (append said asked)) "~a ~a" said asked))))

(define-modal-test (org refiled-files-saved-at-the-exit)
  ;; y at the exit saves the target, and waits for the source, which is saved once the entry is seen on disk
  (let ((asked '()) (gone :not-asked))
    (multiple-value-bind (source target modified)
        (with-answers (asked t)
          (refiled-files (list #'target-changed
                               (lambda (refile buffer save)
                                 (declare (ignore refile buffer save))
                                 (setf gone (tuatara.defaults::save-before-going
                                             (list (tuatara.buffer:find-buffer "source.org")
                                                   (tuatara.buffer:find-buffer "target.org"))
                                             "exiting"))))))
      (is eq t gone)
      (false (search "One" source))
      (true (search "** One" target))
      (is equal '() modified))))

(define-modal-test (org refiling-target-closed-unsaved)
  ;; the target closed without the entry: that is said, a save of the source asks, and the next refiling is saved
  ;; as any other
  (flet ((closed (answer &rest more)
           (let ((asked '()) (said '()))
             (with-answers (asked answer)
               (multiple-value-call #'list
                 (gathering-messages (said)
                   (refiled-files (list* #'target-changed
                                         (lambda (refile buffer save)
                                           (declare (ignore refile save))
                                           (tuatara.buffer:kill-buffer (funcall buffer "target.org")))
                                         more)))
                 asked (format nil "~{~a~%~}" said)))))
         (save (refile buffer save) (declare (ignore refile buffer)) (funcall save "source.org")))
    (destructuring-bind (source target modified asked said) (closed nil)
      (true (search "* One" source))
      (is string= (format nil "* Target~%") target)
      (is equal '("source.org") modified)
      (is equal '() asked)
      (true (search "source.org is not saved: target.org on disk does not hold the entry as it was refiled to it" said)
            "~a" said))
    (destructuring-bind (source target modified asked said) (closed nil #'save)
      (declare (ignore target said))
      (true (search "* One" source))
      (is equal '("source.org") modified)
      (true (search "Save source.org without what was refiled?" (first asked))))
    (destructuring-bind (source target modified asked said)
        (closed t #'save (lambda (refile buffer save) (declare (ignore buffer save)) (funcall refile "Two")))
      (declare (ignore said))
      (is string= (format nil "* Keep~%") source)
      (true (search "** Two" target))
      (false (search "One" target))
      (is = 1 (length asked))
      (is equal '() modified))))

(define-modal-test (org refiled-twice-while-saving)
  ;; two refilings before the first is saved: both files are saved, whether the saves are waited for or not
  (dolist (wait '(0 1))
    (let ((tuatara.defaults::*save-wait* wait))
      (multiple-value-bind (source target modified)
          (refiled-files (list (lambda (refile buffer save)
                                 (declare (ignore buffer save))
                                 (funcall refile "One")
                                 (funcall refile "Two"))))
        (is string= (format nil "* Keep~%") source)
        (true (and (search "** One" target) (search "** Two" target)) "~a" target)
        (is equal '() modified)))))

(define-modal-test (org source-saved-after-the-target-is-on-disk)
  ;; a save of the target under way at the refiling: the source is written only once the second save, the
  ;; one with the entry, is on disk
  (let ((order '()))
    (sb-int:encapsulate 'tuatara.defaults::save-buffer-with-care 'noted
                        (lambda (f buffer &rest options)
                          (when (string= "source.org" (tuatara.buffer:buffer-name buffer))
                            (push (search "** One" (alexandria:read-file-into-string
                                                    (tuatara.buffer:buffer-file
                                                     (tuatara.buffer:find-buffer "target.org"))))
                                  order))
                          (apply f buffer options)))
    (unwind-protect
         (let ((tuatara.defaults::*save-wait* 0))
           (refiled-files (list (lambda (refile buffer save)
                                  (tuatara.buffer:buffer-insert (funcall buffer "target.org") 0 (format nil "# mine~%"))
                                  (funcall save "target.org")
                                  (funcall refile "One")))))
      (sb-int:unencapsulate 'tuatara.defaults::save-buffer-with-care 'noted))
    (is = 1 (length order))
    (true (every #'identity order))))

(define-test (org link-changed-at-the-prompt-still-decrypted)
  ;; a stored link to a heading of decrypted text, changed before it is taken: it holds that text all the same
  (let ((tuatara.defaults::*org-stored-links*
          '(("file:~/s.org.gpg::*Zaphod's account" "Zaphod's account" "s.org.gpg")
            ("file:~/open.org::*Tea" "Tea" nil))))
    (loop for (target name) in '(("file:~/s.org.gpg::*Zaphod's account" "s.org.gpg")
                                 ("file:~/s.org.gpg::*Zaphod's accoun" "s.org.gpg")
                                 ("*Zaphod's account" "s.org.gpg")
                                 ("file:~/open.org::*Tea" nil)
                                 ("https://example.org" nil))
          do (is equal name (tuatara.defaults::org-stored-link-decrypted target) "~a" target))))

(define-modal-test (org capture-from-an-agenda-of-decrypted-text)
  ;; an agenda with entries of a file decrypted in its buffer counts as decrypted, and so does what is captured
  ;; from it; not once that file's buffer is gone
  (with-test-directory (dir)
    (let* ((file (namestring (merge-pathnames "s.org" dir)))
           (tuatara-user:*org-agenda-files* (list file)))
      (alexandria:write-string-into-file (format nil "* TODO Zaphod~%SCHEDULED: <2026-10-05 Mon>~%") file)
      (unwind-protect
           (let* ((buffer (tuatara.io:visit-file file)) (agenda (tuatara.buffer:make-buffer "*Test agenda*"))
                  (source (list :buffer buffer (tuatara.buffer:buffer-version buffer))))
             (unwind-protect
                  (flet ((draw (key)
                           (tuatara.defaults::org-agenda-apply agenda (list :kind :agenda) (format nil "x~%")
                                                               '() (vector) (list key) 0)))
                    (tuatara.defaults::keep-from-disk buffer)
                    (draw source)
                    (is equal "*Test agenda*" (tuatara.defaults::decrypted-source-name agenda))
                    (draw (list :file 1 2))
                    (is equal nil (tuatara.defaults::decrypted-source-name agenda)))
               (tuatara.buffer:kill-buffer agenda)))
        (forget-file-buffers)))))

(define-test (org long-numbers-read-in-time)
  ;; a counter, or a repeater's count, of a hundred thousand digits is none, and is not worked out
  (let ((digits (make-string 200000 :initial-element #\5)))
    (true (< (nth-value 1 (measuring (tuatara.defaults::org-parse (format nil "- [@~a] x~%" digits)))) 1))
    (true (< (nth-value 1 (measuring (tuatara.defaults::org-read-ts (format nil "<2026-10-05 Mon +~aw>" digits)))) 1))
    (true (tuatara.defaults::org-read-ts "<2026-10-05 Mon +2w -3d>"))))

(define-test (org keywords-in-a-block-set-nothing)
  ;; a #+TODO: line shown in an example block sets nothing, in a buffer as in a file; one after a block never
  ;; closed, or closed only under a later headline, does
  (loop for (text words) in '(("#+begin_example~%#+TODO: OPEN | OVER~%#+end_example~%* TODO x~%" ("TODO" "WAIT"))
                              ("#+begin_example~%#+end_src~%#+TODO: OPEN | OVER~%#+end_example~%* TODO x~%"
                               ("TODO" "WAIT"))
                              ("#+begin_example~%#+TODO: OPEN | OVER~%* OPEN x~%" ("OPEN"))
                              ("#+begin_example~%#+TODO: OPEN | OVER~%* x~%#+end_example~%" ("OPEN"))
                              ("#+TODO: OPEN | OVER~%* OPEN x~%" ("OPEN")))
        do (let* ((text (format nil text)) (buffer (org-internals-buffer text)))
             (unwind-protect
                  (progn (is equal words (car (tuatara.defaults::org-todo-keywords-of text)) "~a" text)
                         (is equal words
                             (car (tuatara.defaults::org-parts-todo-keywords
                                   (tuatara.defaults::org-buffer-parts buffer)))
                             "~a" text))
               (tuatara.buffer:kill-buffer buffer))))
  (is string= (format nil "#+begin_example~%#+TODO: OPEN | OVER~%#+end_example~%* WAIT x~%")
      (org-text-after "j j j C-c C-t" (format nil "#+begin_example~%#+TODO: OPEN | OVER~%#+end_example~%* TODO x~%")))
  ;; many blocks never closed are read in time with their number
  (let ((text (with-output-to-string (s) (dotimes (i 20000) (format s "#+begin_b~d~%text~%" i)))))
    (true (< (nth-value 1 (measuring (tuatara.defaults::org-todo-keywords-of text))) 2))))

(define-modal-test (org list-item-moved-keeps-its-code)
  ;; a block's lines move together, as far as all of them can, and the tabs in them stay tabs
  (let ((block "- one~%  - two~%    #+begin_src python~%~aif x:~%~a  y~%    #+end_src~%    after~%"))
    ;; out: lines at the margin stay as they are, those set in go out with the item
    (is string= (format nil "- one~%- two~%  #+begin_src python~%if x:~%  y~%  #+end_src~%  after~%")
        (org-text-after "j M-<left>" (format nil block "" "")))
    (is string= (format nil "- one~%- two~%  #+begin_src python~%  if x:~%    y~%  #+end_src~%  after~%")
        (org-text-after "j M-<left>" (format nil block "    " "    ")))
    ;; and in again, as it was
    (is string= (format nil block "    " "    ")
        (org-text-after "j M-<left> M-<right>" (format nil block "    " "    "))))
  (is string= (format nil "- one~%  - two~%    #+begin_src make~%    all:~%    ~cgcc x~%    #+end_src~%" #\Tab)
      (org-text-after "j M-<right>" (format nil "- one~%- two~%  #+begin_src make~%  all:~%  ~cgcc x~%  #+end_src~%"
                                            #\Tab))))

(define-test (org agenda-entry-among-others-of-its-name)
  ;; a file changed since the agenda read it: an entry is found by its own text and its place among those of its
  ;; name, and not at all when that leaves a doubt
  (let* ((was (format nil "* TODO Call~%one~%* Other~%* TODO Call~%two~%* TODO Call~%two~%"))
         (entries (tuatara.defaults::org-agenda-file-entries "/nowhere/a.org" was)))
    (flet ((line (n now)
             (let ((buffer (org-internals-buffer (format nil now))))
               (unwind-protect
                    (let ((start (tuatara.defaults::org-agenda-entry-start buffer (nth n entries))))
                      (and start (tuatara.buffer:buffer-line-number buffer start)))
                 (tuatara.buffer:kill-buffer buffer)))))
      ;; three lines put in above: the first is where the second was
      (let ((now "x~%y~%z~%* TODO Call~%one~%* Other~%* TODO Call~%two~%* TODO Call~%two~%"))
        (is equal '(3 6 8) (list (line 0 now) (line 2 now) (line 3 now))))
      ;; the first with new text under it: still the first of three
      (is equal '(0 4 6) (let ((now "* TODO Call~%ONE~%more~%* Other~%* TODO Call~%two~%* TODO Call~%two~%"))
                           (list (line 0 now) (line 2 now) (line 3 now))))
      ;; one of the two alike taken away: the first is known by its text, those two are in doubt
      (is equal '(0 nil nil) (let ((now "* TODO Call~%one~%* Other~%* TODO Call~%two~%"))
                               (list (line 0 now) (line 2 now) (line 3 now))))
      (is eq nil (line 1 "* TODO Call~%one~%* Others~%")))))

(defun long-org-lines (count)
  "Lines of COUNT signs or pairs of them, each of a kind that a pattern with a
group repeated reads with a call for each."
  (flet ((times (text) (with-output-to-string (s) (dotimes (i count) (write-string text s)))))
    (list (format nil "https://a.b/~a" (times "x"))
          (format nil "https://a.b/~a" (times "(x)"))
          (format nil "[[file:~a][label]]" (times "x"))
          (format nil "[[file:~a]]" (times "\\]"))
          (format nil "x_{~a}" (times "y"))
          (format nil "x^{~a}" (times "{y}"))
          (format nil "\\foo~a" (times "{y}"))
          (format nil "\\foo~a" (times "[y]"))
          (format nil "{{{name(~a)}}}" (times "x"))
          (format nil "+~a" (times "--+"))
          (format nil ":~a:" (times "ab"))
          (format nil "#+options: d:(~a)" (times "\"a\" "))
          (format nil "#+options: ~a" (times "a:b "))
          (format nil "<2026-10-05 Mon~a>" (times " +1w"))
          (format nil "#+begin_src sh ~a~%x~%#+end_src" (times "-n ")))))

(define-test (org line-of-any-length-parsed)
  ;; no line is so long that reading it uses up the stack: in a parse, the agenda or an export
  (let ((lines (long-org-lines 200000)))
    (dolist (line lines)
      (let ((shown (subseq line 0 30)))
        (flet ((read-well (work)
                 (true (handler-case (progn (funcall work) t)
                         ((or error storage-condition) () nil))
                       "~a" shown)))
          (read-well (lambda () (tuatara.defaults::org-parse line)))
          (read-well (lambda ()
                       (tuatara.defaults::org-agenda-file-entries
                        "/nowhere/a.org" (format nil "* TODO ~a~%SCHEDULED: <2026-10-05 Mon>~%~a~%" line line))))
          (read-well (lambda () (tuatara.defaults::org-links-as-labels line)))
          (read-well (lambda () (tuatara.defaults::org-options-pairs line)))
          (read-well (lambda () (tuatara.defaults::clocktable-cut-headline line 20))))))
    ;; and each is read as a short one of its kind is
    (loop for line in lines
          for short in (long-org-lines 3)
          for form = (lambda (text)
                       (let ((types '()))
                         (tuatara.defaults::org-walk-tree
                          (tuatara.defaults::org-parse text)
                          (lambda (node) (push (tuatara.defaults::org-node-type node) types)))
                         (remove-duplicates types)))
          unless (search "2026" line)
            do (is equal (funcall form short) (funcall form line) "~a" short))))

(define-test (org links-scripts-and-commands-end-where-they-did)
  (flet ((first-of (type text)
           (let ((found nil))
             (tuatara.defaults::org-walk-tree
              (tuatara.defaults::org-parse text)
              (lambda (node)
                (when (and (null found) (eq (tuatara.defaults::org-node-type node) type)) (setf found node))))
             (and found (string-right-trim " " (subseq text (tuatara.defaults::org-node-begin found)
                                                       (tuatara.defaults::org-node-end found)))))))
    (loop for (type text what) in '((tuatara.defaults::link "see https://a.b/c_(d(e)f)." "https://a.b/c_(d(e)f)")
                                    (tuatara.defaults::link "see https://a.b/c, and" "https://a.b/c")
                                    (tuatara.defaults::link "see https://a.b/c/, and" "https://a.b/c/")
                                    (tuatara.defaults::link "(https://a.b/c)" "https://a.b/c")
                                    (tuatara.defaults::link "https://a.b(c d" "https://a.b")
                                    (tuatara.defaults::link "https:x" nil)
                                    (tuatara.defaults::link "https:xy" "https:xy")
                                    (tuatara.defaults::link "https:.,;" nil)
                                    (tuatara.defaults::link "[[a\\]b][c]]" "[[a\\]b][c]]")
                                    (tuatara.defaults::link "[[a[b][c]]" nil)
                                    (tuatara.defaults::link "[[]]" nil)
                                    (tuatara.defaults::subscript "a_{b{c}d} e" "_{b{c}d}")
                                    (tuatara.defaults::subscript "a_{b{c{d}}}" nil)
                                    (tuatara.defaults::subscript "a_{b" nil)
                                    (tuatara.defaults::subscript "a_-b.c. d" "_-b.c")
                                    (tuatara.defaults::superscript "a^* b" "^*")
                                    (tuatara.defaults::latex-fragment "\\foo*[a]{b}{c{d}}" "\\foo*[a]{b}")
                                    (tuatara.defaults::latex-fragment "\\foo{a} {b}" "\\foo{a}"))
          do (is equal what (first-of type text) "~a" text)))
  (is equal '(("H" . "2") ("d" . "(\"A B\" \"C\")") ("toc" . "nil") ("x" . "(a"))
      (tuatara.defaults::org-options-pairs "H:2 d:(\"A B\" \"C\") word toc:nil x:(a (b"))
  (is string= "[[a\\]b][lon...]]" (tuatara.defaults::clocktable-cut-headline "[[a\\]b][long label]]" 6)))

(define-modal-test (org date-put-on-a-rule-takes-its-place)
  ;; C-c . in a timestamp by rule puts the date in its place whole, as in any other's
  (let ((tuatara.defaults::*org-now* (encode-universal-time 0 0 12 23 12 2026)))
    (is equal '(4 33) (multiple-value-list
                       (tuatara.defaults::org-timestamp-around "See <%%(diary-float t 4 2) 10:00>, then" 12)))
    (is string= (format nil "* A~%See <2026-12-24 Thu>, then~%")
        (org-text-after (format nil "j C-u 1 0 l C-c . ~a RET RET" (typed-keys "2026-12-24"))
                        (format nil "* A~%See <%%(diary-float t 4 2)>, then~%")))))

(define-test (org markdown-bullet-is-no-heading)
  ;; a list's * in a Markdown file is no heading for its table of contents
  (let ((view (tuatara.defaults::toc-markdown-view (format nil "# One~%* apples~%** pears~%## Two~%"))))
    (is string= (format nil "* One~%  apples~% * pears~%** Two~%") view)))

(define-modal-test (org formulas-of-the-line-point-is-on)
  ;; a table's second #+TBLFM: line works out its own formulas
  (flet ((worked-out (down)
           (org-text-after (format nil "~{~a ~}C-c C-c" (make-list down :initial-element "j"))
                           (format nil "| 1 | 2 |   |~%#+TBLFM: $3=$1+$2~%#+TBLFM: $3=$1*10~%"))))
    (true (search "| 1 | 2 | 3 |" (worked-out 1)) "~a" (worked-out 1))
    (true (search "| 1 | 2 | 10 |" (worked-out 2)) "~a" (worked-out 2))))

(define-modal-test (org text-that-is-no-formula-stays-in-its-field)
  (dolist (field '("=see note" ":=see note" "=$1+1::$2" "=SUM(A1:A3)"))
    (let ((after (org-text-after "C-u 5 l TAB" (format nil "| a | ~a |~%| b | c |~%" field))))
      (true (search field after) "~a" after)
      (false (search "TBLFM" after) "~a" after)))
  ;; one that reads is taken as before, in a line's own #+TBLFM:
  (let ((after (org-text-after "C-u 5 l TAB" (format nil "| 4 | =$1+1 |~%| 5 | |~%"))))
    (true (search "| 4 | 5 |" after) "~a" after)
    (true (search "#+TBLFM: $2=$1+1" after) "~a" after)))

(define-modal-test (org every-formula-line-follows-the-columns)
  (let ((text (format nil "| 1 | 2 | 3 |~%#+TBLFM: $3=$2+1~%#+TBLFM: $2=$1+5::$3=$1~%")))
    ;; a column put in before the first, and the first taken out
    (let ((after (org-text-after "C-u 2 l M-S-<right>" text)))
      (true (search (format nil "#+TBLFM: $4=$3+1~%#+TBLFM: $3=$2+5::$4=$2~%") after) "~a" after))
    (let ((after (org-text-after "C-u 2 l M-S-<left>" text)))
      (true (search (format nil "#+TBLFM: $2=$1+1~%#+TBLFM: $1=$INVALID+5::$2=$INVALID~%") after) "~a" after))))

(define-test (org foreign-words-are-no-calls-targets-or-dates)
  ;; what a document says is printed as it says it, and gives a note no clock, date or call
  (loop for words in '("The page calls call_user_func(name) twice" "cat <<EOF>> out" "use src_dir{x} here"
                       "CLOCK: [2026-12-01 Tue 10:00]--[2026-12-01 Tue 11:00] =>  1:00" "clock: [2026-12-01 Tue 10:00]"
                       "SCHEDULED: <2026-12-24 Thu>" "DEADLINE: <2026-12-24 Thu>" "[cite:@smith]" "<<<radio>>>")
        for text = (format nil "* H~%~a~%" (tuatara.defaults::org-guarded-lines
                                             (tuatara.defaults::org-escaped-words words)))
        for types = '()
        do (tuatara.defaults::org-walk-tree (tuatara.defaults::org-parse text)
                                            (lambda (node) (push (tuatara.defaults::org-node-type node) types)))
           (is eq nil (intersection types '(tuatara.defaults::clock tuatara.defaults::planning tuatara.defaults::target
                                            tuatara.defaults::radio-target tuatara.defaults::citation
                                            tuatara.defaults::inline-src-block tuatara.defaults::inline-babel-call))
               "~a: ~a" words types))
  ;; and the words come back as they were
  (dolist (words (list "a call_x(1) src_c{2} <<a>> [cite:@b]"
                       (format nil "call~a_x <~:*~a< src~:*~a~:*~a_" (code-char #x200B))
                       "recall_x call src <a> \\foo @@x@@ {{{y}}} $1"))
    (is string= words (tuatara.defaults::org-safe-line-words (tuatara.defaults::org-safe-line words)))))

(define-test (org capture-date-after-the-drawer)
  ;; the day a capture is for goes under the planning line and the property drawer, which stay the heading's
  (let ((day (tuatara.dates:day-number 2026 12 24)))
    (flet ((dated (text) (multiple-value-list (tuatara.defaults::org-capture-on-day-text (format nil text) 3 day))))
      (is equal (list (format nil "* Meet~%:PROPERTIES:~%:ID: x~%:END:~%<2026-12-24 Thu>~%text") 3)
          (dated "* Meet~%:PROPERTIES:~%:ID: x~%:END:~%text"))
      (is equal (list (format nil "* Meet~%DEADLINE: <2026-12-30 Wed>~%:PROPERTIES:~%:END:~%<2026-12-24 Thu>") 3)
          (dated "* Meet~%DEADLINE: <2026-12-30 Wed>~%:PROPERTIES:~%:END:"))
      ;; a drawer never ended is text
      (is equal (list (format nil "* Meet~%<2026-12-24 Thu>~%:PROPERTIES:~%text") 3)
          (dated "* Meet~%:PROPERTIES:~%text")))))

(define-test (org habit-limit-kept)
  ;; a habit's limit stays on its timestamp when the task repeats or its date is changed
  (dolist (stamp '("<2026-12-20 Sun .+1w/2w -1d>" "<2026-12-20 Sun 10:00 ++2d/4d>" "<2026-12-20 Sun +1m>"))
    (is string= stamp (tuatara.defaults::org-ts-text (tuatara.defaults::org-read-ts stamp))))
  (is string= "SCHEDULED: <2026-12-30 Wed .+1w/2w -1d>"
      (tuatara.defaults::org-repeat-timestamps "SCHEDULED: <2026-12-20 Sun .+1w/2w -1d>"
                                               (encode-universal-time 0 0 12 23 12 2026)))
  (is string= "<2026-12-25 Fri .+1w/2w>"
      (tuatara.defaults::org-ts-text
       (tuatara.defaults::org-ts-keep-from (tuatara.defaults::org-read-ts "<2026-12-25 Fri>")
                                           (tuatara.defaults::org-read-ts "<2026-12-20 Sun .+1w/2w>")))))

(define-test (org every-other-week-on-days-of-one-week)
  ;; every two weeks on Monday and Wednesday, from a Wednesday: the Monday after is of the week between, passed over
  (flet ((days (start &rest weekdays)
           (let ((rule (tuatara.defaults::repeat-form (append '("repeats=weekly" "every=2") weekdays) start nil)))
             (loop repeat 4
                   for day = (tuatara.defaults::org-rule-next rule start)
                     then (tuatara.defaults::org-rule-next rule (1+ day))
                   collect (- day start)))))
    (let ((wednesday (tuatara.dates:day-number 2026 12 23)))
      (is equal '(0 12 14 26) (days wednesday "mon" "wed"))
      ;; all before the start's day: they begin in the week after, together
      (is equal '(3 5 17 19) (days (+ wednesday 2) "mon" "wed"))
      (is equal '(0 2 14 16) (days wednesday "wed" "fri")))))

(define-modal-test (org dynamic-block-ends-before-a-heading)
  ;; a block ends at its own #+END:, never past a headline: the headings after one never ended stay
  (flet ((blocks (text)
           (let ((text (format nil text)))
             (multiple-value-bind (blocks unended)
                 (tuatara.defaults::dblock-blocks (tuatara.defaults::org-parse text) text)
               (list (mapcar #'fourth blocks) (mapcar #'fourth unended))))))
    (is equal '(("b") ("a")) (blocks "#+BEGIN: a~%* H~%text~%#+BEGIN: b~%#+END:~%"))
    (is equal '(("b") ("a")) (blocks "#+BEGIN: a~%#+BEGIN: b~%#+END:~%"))
    ;; one inside another is part of it
    (is equal '(("a" "c") ()) (blocks "#+BEGIN: a~%#+BEGIN: b~%#+END:~%x~%#+END:~%#+BEGIN: c~%#+END:~%"))
    (is equal '(() ()) (blocks "#+begin_example~%#+BEGIN: a~%#+END:~%#+end_example~%")))
  (let ((text (format nil "* A~%#+BEGIN: clocktable :scope file~%* Mine~%my text~%#+END:~%")))
    (dolist (keys '("j C-c C-x C-u" "j C-c C-c" "C-u C-c C-x C-u"))
      (is string= text (org-text-after keys text) "~a" keys))
    (let ((f (run-keys "M-x o r g - m o d e RET j C-c C-x C-u" :text text :width 100 :height 12)))
      (true (tuatara.frontend.fake:fake-frame-showing f "clocktable on line 2 has no #+END:")))))

(define-modal-test (org dynamic-block-with-headings-made-again)
  ;; a writer's headings: the block is made again while its text is as it was made, headings after it untouched;
  ;; changed by hand, it is left, and said to be
  (let ((tuatara.defaults::*dblock-writers* (make-hash-table :test 'equalp))
        (times 0)
        (seen nil)
        (tail (format nil "* Mine~%text~%#+END:~%")))
    (setf (gethash "heads" tuatara.defaults::*dblock-writers*)
          (lambda (params)
            (setf seen (loop for (k v) on params by #'cddr unless (member k '(:name :content)) append (list k v)))
            (format nil "** Made ~d~%#+END:~%é~%" (incf times)))
          (gethash "plain" tuatara.defaults::*dblock-writers*)
          (lambda (params) (declare (ignore params)) (format nil "p~%")))
    (dolist (line-end (list "" (string #\Return)))
      (flet ((made (keys text)
               (setf times 0)
               (let ((after (uiop:with-temporary-file (:pathname path :type "org")
                              (alexandria:write-string-into-file
                               (cl-ppcre:regex-replace-all "\\n" text (format nil "~a~%" line-end)) path
                               :if-exists :supersede)
                              (unwind-protect
                                   (session-text (nth-value 1 (run-keys keys :file (namestring path)
                                                                             :width 100 :height 14)))
                                (forget-file-buffers)))))
                 ;; every line ends as the file's do
                 (is = (if (string= line-end "") 0 (count #\Newline after)) (count #\Return after))
                 (remove #\Return after))))
        (let* ((begin (format nil "* A~%#+BEGIN: heads :who x~%#+END:~%~a" tail))
               (once (made "j C-c C-x C-u" begin))
               (twice (made "j C-c C-x C-u C-c C-x C-u" begin)))
          (true (cl-ppcre:scan "\\A\\* A\\n#\\+BEGIN: heads :who x :made \"\\d+-[0-9a-f]{12}\"\\n\\*\\* Made 1\\n" once)
                "~a" once)
          (true (search (format nil "** Made 2~%#+END:~%é~%#+END:~%~a" tail) twice) "~a" twice)
          (false (search "Made 1" twice))
          (is equal '(:who "x") seen)
          ;; a parameter written after it, and all blocks at once
          (true (search "** Made 1" (made "C-u C-c C-x C-u"
                                          (cl-ppcre:regex-replace "( :who x)( :made \"[^\"]*\")" twice "\\2\\1"))))
          ;; changed by hand
          (let ((changed (cl-ppcre:regex-replace "Made 1" once "Mine 1")))
            (is string= changed (made "j C-c C-x C-u" changed))
            (let ((f (run-keys "M-x o r g - m o d e RET j C-c C-x C-u" :text changed :width 120 :height 14)))
              (true (tuatara.frontend.fake:fake-frame-showing f "heads on line 2 was changed since it was made"))))
          ;; so with its headings taken out
          (let ((changed (format nil "~a~%my own words~%#+END:~%~a"
                                 (subseq once 0 (position #\Newline once :start 5)) tail)))
            (is string= changed (made "j C-c C-x C-u" changed))
            (is string= changed (made "C-u C-c C-x C-u" changed)))
          ;; its text deleted, it is made as a new one
          (true (search "** Made 1" (made "j C-c C-x C-u"
                                          (format nil "~a~%#+END:~%~a"
                                                  (subseq once 0 (position #\Newline once :start 5)) tail)))))))
    ;; one inside a block that ends after it does not take the headings with it
    (let ((text (format nil "#+BEGIN: plain~%~a#+END:~%"
                        (org-text-after "C-c C-x C-u" (format nil "#+BEGIN: heads :who x~%#+END:~%")))))
      (multiple-value-bind (blocks unended)
          (tuatara.defaults::dblock-blocks (tuatara.defaults::org-parse text) text)
        (is equal '("heads") (mapcar #'fourth blocks))
        (is equal '("plain") (mapcar #'fourth unended))))
    ;; text with no headings says nothing of itself
    (is string= (format nil "#+BEGIN: plain~%p~%#+END:~%")
        (org-text-after "C-c C-x C-u" (format nil "#+BEGIN: plain~%#+END:~%")))))

(define-test (org title-that-links-to-itself-exported)
  ;; a heading whose title is a link to itself, or two to each other, or many in a row, is exported all the same
  (flet ((exported (text)
           (list (org-latex-of text) (getf (tuatara.defaults::org-html-parts text) :body))))
    (dolist (text (list (format nil "#+options: num:nil toc:t~%* A [[*A]]~%text~%")
                        (format nil "#+options: num:nil toc:t~%* [[*Two]]~%* Two~%* X [[*Y]]~%* Y [[*X]]~%")
                        (with-output-to-string (s)
                          (format s "#+options: num:nil~%")
                          (dotimes (i 40)
                            (format s "* T~d~%:PROPERTIES:~%:CUSTOM_ID: t~d~%:END:~%" i i)
                            (format s "* L~d [[#l~d]] [[#l~d]]~%:PROPERTIES:~%:CUSTOM_ID: l~d~%:END:~%"
                                    i (1+ i) (1+ i) i)))))
      (dolist (written (exported text))
        (true (stringp written))
        (true (< (length written) 400000))))))

(define-test (org noweb-counted-before-it-is-made)
  ;; a long line before a reference to a block of many lines costs what is kept of it, not what it would come to
  (let* ((names (make-hash-table :test 'equal))
         (block (tuatara.defaults::org-parse
                 (format nil "#+begin_src sh~%~a#+end_src~%"
                         (with-output-to-string (s) (dotimes (i 5000) (format s "x~%"))))))
         (code (format nil "~a<<a>>" (make-string 20000 :initial-element #\y))))
    (tuatara.defaults::org-walk-tree block (lambda (node)
                                             (when (eq (tuatara.defaults::org-node-type node)
                                                       'tuatara.defaults::src-block)
                                               (setf (gethash "a" names) node))))
    (is string= code (tuatara.defaults::org-expand-noweb code names))
    (true (< (tuatara.bench::least-garbage (lambda () (tuatara.defaults::org-expand-noweb code names))) 5000000))
    (is string= (format nil "- x~%- x") (subseq (tuatara.defaults::org-expand-noweb "- <<a>>" names) 0 7))))

(define-modal-test (org drawers-line-goes-past-no-block-or-caption)
  ;; the #+options: line that hides :EXPORT: drawers is written over a dynamic block or a captioned table at the top
  (let ((option "#+options: d:(not \"EXPORT\" \"LOGBOOK\")"))
    (flet ((after (text)
             (org-text-after "C-u 9 j M-x o r g - i n s e r t - e x p o r t - d r a w e r RET" (format nil text))))
      (let ((after (after "#+title: T~%#+BEGIN: clocktable~%#+END:~%* H")))
        (true (search (format nil "#+title: T~%~a~%#+BEGIN: clocktable" option) after) "~a" after))
      (let ((after (after "#+caption: C~%#+name: n~%| a |~%~%* H")))
        (is eql 0 (search (format nil "~a~%#+caption: C" option) after) "~a" after)))))

(define-modal-test (org export-drawer-stays-in-the-list)
  (let* ((after (org-text-after "C-u 2 j M-x o r g - i n s e r t - e x p o r t - d r a w e r RET"
                                (format nil "#+options: d:nil~%1. one~%   | a | b |~%2. two~%")))
         (lists 0))
    (tuatara.defaults::org-walk-tree (tuatara.defaults::org-parse after)
                                     (lambda (node)
                                       (when (eq (tuatara.defaults::org-node-type node) 'tuatara.defaults::plain-list)
                                         (incf lists))))
    (true (search (format nil "1. one~%   :EXPORT:~%   ") after) "~a" after)
    (true (search (format nil "~%   :END:~%   | a | b |~%2. two") after) "~a" after)
    (is = 1 lists)))

(define-modal-test (org new-item-keeps-a-counter)
  ;; items after a new one count on from the number a counter sets, moved items too
  (is string= (format nil "1. one~%2. ~%5. [@5] five~%6. six~%")
      (org-text-after "M-RET" (format nil "1. one~%5. [@5] five~%6. six~%")))
  (is string= (format nil "1. one~%2. sub~%5. [@5] five~%6. six~%")
      (org-text-after "j M-<left>" (format nil "1. one~%   1. sub~%5. [@5] five~%6. six~%"))))

(define-test (org citation-notes-with-brackets)
  ;; a note of a citation with a ] of its own goes to LaTeX in braces
  (let ((text (org-latex-of
               (format nil "#+cite_export: biblatex~%~%[cite:see [a] b @key p. 3 [x]] and [cite:@key p. 3]~%"))))
    (true (search "\\autocite[p. 3]{key}" text) "~a" text)
    (false (search "[p. 3 [x]]" text) "~a" text)))

(define-modal-test (org link-into-a-text-file-looked-for-in-the-background)
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "big.txt" dir)))
          (note (namestring (merge-pathnames "note.org" dir)))
          (searched '()))
      (alexandria:write-string-into-file (format nil "one~%two~%three needle~%") file)
      (alexandria:write-string-into-file (format nil "[[file:big.txt::needle]]~%") note)
      (let ((real (fdefinition 'tuatara.syntax:search-forward)))
        (unwind-protect
             (progn
               (setf (fdefinition 'tuatara.syntax:search-forward)
                     (lambda (&rest arguments)
                       (push (sb-thread:main-thread-p) searched)
                       (apply real arguments)))
               (let* ((found (session-awaited
                              (lambda (f)
                                (declare (ignore f))
                                (let ((buffer (tuatara.buffer:find-buffer "big.txt")))
                                  (and buffer (plusp (tuatara.buffer:buffer-point buffer)))))))
                      (editor (nth-value 1 (run-keys (list "C-c C-o" found) :file note)))
                      (buffer (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
                 (is string= "big.txt" (tuatara.buffer:buffer-name buffer))
                 (is = (length (format nil "one~%two~%three ")) (tuatara.buffer:buffer-point buffer))
                 (is equal '(nil) (remove-duplicates searched))))
          (setf (fdefinition 'tuatara.syntax:search-forward) real))))))

(define-test (org attr-org-words-kept)
  ;; what an #+ATTR_ORG: line says besides the width is kept when a picture is resized
  (flet ((resized (line width)
           (let ((buffer (org-internals-buffer (format nil "~a~%[[file:x.png]]~%" line))))
             (unwind-protect
                  (let ((at (1+ (length line))))
                    (tuatara.defaults::org-write-picture-width
                     buffer (tuatara.defaults::make-inline-picture at (+ at 14) "x.png") width)
                    (let ((text (tuatara.buffer:buffer-string buffer)))
                      (subseq text 0 (position #\Newline text))))
               (tuatara.buffer:kill-buffer buffer)))))
    (is string= "#+ATTR_ORG: 300 :align left :width 480" (resized "#+ATTR_ORG: 300 :align left" 480))
    (is string= "#+ATTR_ORG: 300 :align left :width 480" (resized "#+ATTR_ORG: 300 :width 20 :align left" 480))
    (is string= "#+ATTR_ORG: :width 480" (resized "#+ATTR_ORG: :width 20" 480))
    (is string= "#+ATTR_ORG: 300" (resized "#+ATTR_ORG: 300 :width 20" nil))
    (is string= "[[file:x.png]]" (resized "#+ATTR_ORG: :width 20" nil))))

(define-test (org export-notes-said-once-in-time)
  ;; notes of an export are said once each, in the order they came, however many there are
  (let ((tuatara.defaults::*org-export* (tuatara.defaults::make-org-export "" nil nil)))
    (true (< (nth-value 1 (measuring (dotimes (i 60000) (tuatara.defaults::export-note "Note ~d" (floor i 2))))) 2))
    (let ((notes (reverse (tuatara.defaults::org-export-notes tuatara.defaults::*org-export*))))
      (is = 30000 (length notes))
      (is equal '("Note 0" "Note 1") (subseq notes 0 2)))))

(define-test (org grid-lines-as-wide-as-the-category)
  (let ((tuatara.defaults::*org-agenda-category-width* 20))
    (is eql 22 (position #\1 (format nil "~{~a~}"
                                     (mapcar #'car (tuatara.defaults::org-agenda-grid-pieces
                                                    (tuatara.defaults::make-org-agenda-item
                                                     :type "grid" :time 1000 :title "---"))))))))

(define-modal-test (org part-exported-without-the-rest-of-the-notes-text)
  ;; a subtree or a selection takes the note's settings along, and none of the lines that write something elsewhere
  (let ((buffer (org-internals-buffer
                 (format nil "#+author: Ana~%#+latex_header: \\foo~%* One~%#+latex: SECRET~%#+toc: headlines~%~
                              #+include: \"other.org\"~%#+html: SECRET~%* Two~%#+latex: mine~%text~%"))))
    (unwind-protect
         (let ((tuatara.command:*current-buffer* buffer))
           (setf (tuatara.buffer:buffer-point buffer) (search "text" (tuatara.buffer:buffer-string buffer)))
           (is string= (format nil "#+author: Ana~%#+latex_header: \\foo~%#+title: Two~%* Two~%#+latex: mine~%text~%")
               (progn (tuatara.defaults::org-parse-now buffer)
                      (values (tuatara.export::org-export-part buffer :subtree)))))
      (tuatara.buffer:kill-buffer buffer))))

(define-test (org repeat-menu-keeps-the-repeater)
  ;; the menu opened on a date writes its repeater again as it was, its count or time changed; an hourly one is refused
  (flet ((again (stamp &rest more)
           (multiple-value-bind (value why)
               (tuatara.defaults::repeat-value
                (append more (tuatara.defaults::repeat-arguments-of (tuatara.defaults::org-read-ts stamp) 0)))
             (if value (tuatara.defaults::org-ts-text value) why))))
    (dolist (stamp '("<2026-12-28 Mon .+2w>" "<2026-12-28 Mon ++1m>" "<2026-12-28 Mon +3d>" "<2026-12-28 Mon .+1w/2w>"))
      (is string= stamp (again stamp)))
    (is string= "<2026-12-28 Mon 10:00 .+2w>" (again "<2026-12-28 Mon .+2w>" "time=10:00"))
    (true (search "every so many hours" (again "<2026-12-28 Mon 08:00 +2h>")))))

(defun latex-imported-note (latex)
  "The note template made of a LaTeX document whose body is LATEX, as text."
  (with-test-directory (dir)
    (flet ((place (name) (namestring (merge-pathnames name dir))))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\begin{document}~%~a~%\\end{document}~%" latex) (place "a.tex"))
      (tuatara.defaults::latex-import (place "a.tex") "x" :tex (place "x.tex") :note (place "n.org"))
      (alexandria:read-file-into-string (place "n.org")))))

(define-test (template-import latex-blocks-stay-in-their-list)
  ;; a block, a quote or a table in an item is as far in as the item's text, and the list goes on after it
  (loop for (block type) in '(("\\begin{verbatim}~%code~%  more~%\\end{verbatim}" tuatara.defaults::example-block)
                              ("\\begin{quote}~%Said so.~%\\end{quote}" tuatara.defaults::quote-block)
                              ("\\begin{tabular}{ll}~%a & b \\\\~%\\end{tabular}" tuatara.defaults::table))
        for note = (latex-imported-note
                    (format nil "\\section{One}~%\\begin{enumerate}~%\\item first~%~@?~%after~%\\item second~%\\end{enumerate}"
                            block))
        for tree = (tuatara.defaults::org-parse note)
        for lists = 0 for inside = nil
        do (tuatara.defaults::org-walk-tree
            tree (lambda (node)
                   (cond ((eq (tuatara.defaults::org-node-type node) 'tuatara.defaults::plain-list) (incf lists))
                         ((eq (tuatara.defaults::org-node-type node) type)
                          (setf inside (eq (tuatara.defaults::org-node-type (tuatara.defaults::org-node-parent node))
                                           'tuatara.defaults::item))))))
           (is = 1 lists "~a" note)
           (true inside "~a" note)))

(define-test (template-import latex-emphasis-beside-letters)
  ;; emphasis against a letter is read by Org as emphasis, a zero-width space between; none where Org needs none
  (flet ((bold (latex)
           (let ((note (latex-imported-note (format nil "\\section{One}~%~a" latex))) (found '()))
             (tuatara.defaults::org-walk-tree
              (tuatara.defaults::org-parse note)
              (lambda (node)
                (when (member (tuatara.defaults::org-node-type node) '(tuatara.defaults::bold tuatara.defaults::italic))
                  (push (tuatara.defaults::org-node-type node) found))))
             (values (reverse found) (count (char tuatara.defaults::*org-zero-width-space* 0) note)))))
    (is equal '((tuatara.defaults::bold) 2) (multiple-value-list (bold "un\\textbf{believ}able")))
    (is equal '((tuatara.defaults::bold) 0) (multiple-value-list (bold "so (\\textbf{believed}), then")))
    (is equal '((tuatara.defaults::bold tuatara.defaults::italic) 1)
        (multiple-value-list (bold "so \\textbf{one}\\emph{two} then")))))

(define-test (template-import latex-fields-found-in-time)
  ;; a template of very many labelled lines takes time with their number, not with its square
  (let ((latex (with-output-to-string (s)
                 (dotimes (i 30000)
                   (format s "Label ~a: value\\\\~%"
                           (map 'string (lambda (c) (code-char (+ 49 (char-code c)))) (princ-to-string i))))
                 (format s "\\section{One}~%text"))))
    (true (< (nth-value 1 (measuring (latex-imported-note latex))) 8))))

(define-test (office-view odp-grouped-title-and-footer-read)
  ;; a title inside a group is the slide's; what its footer, date and page number say is listed, named
  (with-test-directory (dir)
    (let* ((shape (lambda (class words)
                    (format nil "<draw:frame presentation:class='~a'><draw:text-box><text:p>~a</text:p></draw:text-box></draw:frame>"
                            class words)))
           (path (write-office-test-file
                  (merge-pathnames "g.odp" dir)
                  (odf-test-parts
                   "presentation"
                   (format nil "<draw:page draw:name='p'><draw:g>~a</draw:g>~a~a~a~a</draw:page>"
                           (funcall shape "title" "Kea survey") (funcall shape "outline" "Counted")
                           (funcall shape "footer" "Secret plan") (funcall shape "date-time" "1 May")
                           (funcall shape "page-number" "")))))
           (note (tuatara.defaults::odf-read-note path)))
      (note-has note (format nil "* Slide 1: Kea survey~%"))
      (note-has note "- Counted")
      (note-has note "- Footer: Secret plan")
      (note-has note "- Date: 1 May")
      (false (search "Page number" note)))))

(define-modal-test (org id-no-longer-there-said)
  (with-test-directory (dir)
    (let ((file (namestring (merge-pathnames "ids.org" dir))))
      (alexandria:write-string-into-file (format nil "* One~%") file)
      (true (search "No match for id:gone in ids.org"
                    (with-output-to-string (said)
                      (run-keys (list (lambda ()
                                        (tuatara.defaults::org-show-id file "gone")
                                        (write-string (or (last-message) "") said))))))))))

(define-test (org emphasis-beside-any-space)
  ;; a no-break or a zero-width space, or one of another width, is a space beside emphasis, as in Org
  (flet ((bold-p (before inside after)
           (let ((found nil))
             (tuatara.defaults::org-walk-tree
              (tuatara.defaults::org-parse (format nil "x~a*~aa*~ay~%" before inside after))
              (lambda (node) (when (eq (tuatara.defaults::org-node-type node) 'tuatara.defaults::bold) (setf found t))))
             found)))
    (dolist (code '(#x20 #xA0 #x2000 #x2009 #x200B #x202F #x205F #x3000))
      (true (bold-p (code-char code) "" " ") "~x before" code)
      (true (bold-p " " "" (code-char code)) "~x after" code)
      (false (bold-p " " (code-char code) " ") "~x inside" code))
    (dolist (code '(#x1FFF #x200C #x2060 #x61))
      (false (bold-p (code-char code) "" " ") "~x before" code)
      (false (bold-p " " "" (code-char code)) "~x after" code))))

(defun decrypted-text-moved (command answers &key (target-text "* Target~%"))
  "What is asked, what is said and what plain.org, a file of TARGET-TEXT, holds on
disk once COMMAND, a function of two buffers, has run and plain.org was saved: the
first buffer an agenda file whose text counts as decrypted, with the word KOKAKO all
over it, the second plain.org's. The questions are answered with ANSWERS in turn.
Three values: the prompts, the messages and the file's text."
  (with-test-directory (dir)
    (let* ((secret (namestring (merge-pathnames "20260101T090000--kokako__a.org" dir)))
           (target (namestring (merge-pathnames "plain.org" dir)))
           (tuatara.defaults::*org-agenda-files* (list secret))
           (tuatara.defaults::*org-stored-links* '())
           (asked '()) (said '()))
      (alexandria:write-string-into-file
       (format nil "#+title: KOKAKO title~%* KOKAKO task~%~
                    CLOCK: [2026-10-05 Mon 09:00]--[2026-10-05 Mon 11:00] =>  2:00~%~
                    KOKAKO text~%#+begin_src sh :tangle plain.sh~%echo KOKAKO~%#+end_src~%")
       secret)
      (alexandria:write-string-into-file (format nil target-text) target)
      (sb-int:encapsulate 'tuatara.command:yes-or-no-p* 'answered
                          (lambda (f prompt &rest more) (declare (ignore f more)) (push prompt asked) (pop answers)))
      (sb-int:encapsulate 'tuatara.command:message 'heard
                          (lambda (f control &rest arguments)
                            (push (apply #'format nil control arguments) said)
                            (apply f control arguments)))
      (unwind-protect
           (flet ((quiet (f)
                    (declare (ignore f))
                    (and (null tuatara.runtime:*jobs*)
                         (notany #'tuatara.io:saving-p tuatara.buffer:*buffers*))))
             (run-keys (let ((from nil) (into nil))
                         (actions-in-turn
                          (list (lambda ()
                                  (setf into (tuatara.defaults::buffer-visiting target)
                                        from (tuatara.io:visit-file secret)
                                        (tuatara.io:buffer-plaintext-p from) t))
                                (lambda ()
                                  (handler-case (funcall command from into)
                                    (tuatara.runtime:refusal (e) (push (princ-to-string e) said))))
                                (lambda ()
                                  (setf (tuatara.io:buffer-plaintext-p into) nil)
                                  (when (tuatara.buffer:buffer-modified-p into)
                                    (tuatara.defaults::save-buffer-with-care into))))
                          #'quiet))
                       :file target :width 100 :height 20)
             (values (reverse asked) (reverse said) (alexandria:read-file-into-string target)))
        (sb-int:unencapsulate 'tuatara.command:yes-or-no-p* 'answered)
        (sb-int:unencapsulate 'tuatara.command:message 'heard)
        (forget-file-buffers)))))

(define-modal-test (org decrypted-text-asked-about-before-it-moves)
  ;; a word of a decrypted buffer gets into a file that is not encrypted only when you say so
  (flet ((refile (secret target)
           (let ((tree (tuatara.defaults::org-parse-tree (tuatara.defaults::org-parse-now secret))))
             (tuatara.defaults::org-refile-subtree
              secret (tuatara.defaults::org-headline-titled tree "KOKAKO task")
              (list :olp (tuatara.io:native (tuatara.buffer:buffer-file target)) "Target"))))
         (capture (secret target)
           (setf (tuatara.buffer:buffer-point secret)
                 (search "KOKAKO text" (tuatara.buffer:buffer-string secret)))
           (tuatara.defaults::org-capture-with "Note" (list :olp (tuatara.io:native (tuatara.buffer:buffer-file target))
                                                             "Target")
                                               "* Seen %a" :origin secret)
           (tuatara.defaults::org-capture-finish))
         (link (secret target)
           (let ((tuatara.command:*current-buffer* secret))
             (setf (tuatara.buffer:buffer-point secret) (search "KOKAKO text" (tuatara.buffer:buffer-string secret)))
             (tuatara.command:call-command 'tuatara.defaults::org-store-link))
           (let ((tuatara.command:*current-buffer* target))
             (sb-int:encapsulate 'tuatara.defaults::read-link-target 'chosen
                                 (lambda (f buffer)
                                   (declare (ignore f buffer))
                                   (values-list (subseq (first tuatara.defaults::*org-stored-links*) 0 2))))
             (sb-int:encapsulate 'tuatara.defaults::insert-labelled-link 'labelled
                                 (lambda (f buffer region label link-of)
                                   (declare (ignore f region))
                                   (tuatara.buffer:buffer-insert buffer 0 (funcall link-of label))
                                   t))
             (unwind-protect (tuatara.command:call-command 'tuatara.defaults::insert-link)
               (sb-int:unencapsulate 'tuatara.defaults::read-link-target 'chosen)
               (sb-int:unencapsulate 'tuatara.defaults::insert-labelled-link 'labelled)))))
    (loop for (name command) in (list (list "refile" #'refile) (list "capture" #'capture) (list "link" #'link))
          do (multiple-value-bind (asked said text) (decrypted-text-moved command '(nil))
               (is equal '("Put decrypted text in an unencrypted file?") asked "~a" name)
               (false (search "KOKAKO" text) "~a: ~a" name text)
               (true (find-if (lambda (words) (search "was decrypted" words)) said) "~a: ~s" name said))
             (multiple-value-bind (asked said text) (decrypted-text-moved command '(t t t))
               (declare (ignore said))
               (is string= "Put decrypted text in an unencrypted file?" (first asked) "~a" name)
               (true (search "KOKAKO" text) "~a: ~a" name text))
             ;; into another buffer of decrypted text: nothing asked
             (is equal '()
                 (remove "Put decrypted text in an unencrypted file?"
                         (decrypted-text-moved (lambda (secret target)
                                                 (setf (tuatara.io:buffer-plaintext-p target) t)
                                                 (funcall command secret target))
                                               '(nil nil))
                         :test-not #'string=)
                 "~a" name)))
  ;; what gathers from several files leaves the decrypted ones out, and says so
  (dolist (block '("clocktable :scope agenda :maxlevel 3" "formatted-files :regexp \"kokako\""
                   "formatted-files-as-headings :regexp \"kokako\"" "formatted-links :regexp \"kokako\""))
    (multiple-value-bind (asked said text)
        (decrypted-text-moved (lambda (secret target)
                                (declare (ignore secret target))
                                (tuatara.command:call-command 'tuatara.defaults::org-update-all-dblocks))
                              '() :target-text (concatenate 'string "#+BEGIN: " block "~%#+END:~%"))
      (is equal '() asked "~a" block)
      (false (search "KOKAKO" text) "~a: ~a" block text)
      (true (find-if (lambda (words) (search "is left out: its text was decrypted" words)) said) "~a: ~s" block said)))
  ;; code files
  (multiple-value-bind (asked said)
      (decrypted-text-moved (lambda (secret target)
                              (declare (ignore target))
                              (tuatara.defaults::offer-code-files
                               secret (list (tuatara.defaults::make-code-file :path "/nowhere/plain.sh"
                                                                              :text "KOKAKO" :state :new))
                               nil))
                            '(nil))
    (is equal '("Write the code files unencrypted?") asked)
    (true (member "No code files written" said :test #'string=))))

(define-test (org very-many-headlines-change-level-at-once)
  ;; on a thread with a stack of the usual size: a headline for each argument of a call would not fit there
  (let ((buffer (tuatara.buffer:make-buffer "many" :text (with-output-to-string (s) (dotimes (i 200000) (format s "* a~%"))))))
    (sb-thread:join-thread
     (sb-thread:make-thread
      (lambda ()
        (let ((parse (tuatara.defaults::org-parse-now buffer)))
          (tuatara.defaults::org-change-levels
           parse (tuatara.defaults::org-headlines (tuatara.defaults::org-parse-tree parse)) 1))))
     :default nil)
    (is string= (format nil "** a~%** a~%") (subseq (tuatara.buffer:buffer-string buffer) 0 10))
    (is = (* 200000 5) (tuatara.buffer:buffer-size buffer))))
