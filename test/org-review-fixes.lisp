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
  (let ((tuatara.defaults::*docx-reading* (tuatara.defaults::docx-reading-of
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
        (tuatara.defaults::*odf-changes* (make-hash-table :test 'equal))
        (tuatara.defaults::*odf-open-changes* (list "a")))
    (setf (gethash "a" tuatara.defaults::*odf-changes*) (list :kind :inserted :from 0))
    (dotimes (i 200) (tuatara.defaults::odf-note-inserted (make-string 50 :initial-element #\x)))
    (true (< (length tuatara.defaults::*odf-inserted*)
             (+ tuatara.defaults::*office-value-length-limit* 100)))))
