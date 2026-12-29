;;;; test/org-file-lines.lisp --- Org readers and writers given the odd lines a file can hold.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test org-file-lines
  :description "Org's list counters, a dynamic block's parameters, the room a note made of an office file takes,
Word cells, lines a file holds that Org would read as structure, the capture's main file,
and picture widths in a file with CR LF line ends.")

(define-modal-test (org-file-lines checkbox-after-a-counter)
  ;; C-c C-c on an item whose counter comes before its box ticks the box and leaves the counter
  (let ((tuatara-user:*org-log-checkboxes* nil))
    (is string= (format nil "1. [@3] [X] Buy milk~%2. next~%")
        (org-text-after "C-c C-c" (format nil "1. [@3] [ ] Buy milk~%2. next~%")))
    (is string= (format nil "- [@start:4] [X] Buy milk~%")
        (org-text-after "C-c C-c" (format nil "- [@start:4] [ ] Buy milk~%")))
    (true (tuatara.defaults::org-checkbox-line-p "1. [@3] [ ] a"))
    (true (cl-ppcre:scan tuatara.defaults::*org-empty-item-scanner* "- [@3] [ ]"))
    (true (cl-ppcre:scan tuatara.defaults::*org-empty-item-scanner* "- [@3]"))))

(define-test (org-file-lines dynamic-block-parameters-named-end-and-none)
  ;; the words :end and :none are parameters like any, not the reader's own markers
  (is equal '(:end 5 :who "x") (tuatara.defaults::dblock-read-params ":end 5 :who \"x\""))
  (is equal '(:keys (:none 3) :after 1) (tuatara.defaults::dblock-read-params ":keys (:none 3) :after 1"))
  (is equal '(:a 1 :b (2 3)) (tuatara.defaults::dblock-read-params ":a 1 :b (2 3)")))

(define-test (org-file-lines workbook-cells-counted-as-written)
  ;; a cell of dollar signs is written nine times as long: the room of the note counts what is written
  (with-test-directory (dir)
    (let* ((dollars (make-string 200 :initial-element #\$))
           (xlsx (write-office-test-file
                  (merge-pathnames "dollars.xlsx" dir)
                  (replaced-parts *xlsx-test-parts*
                                  :|xl/sharedStrings.xml|
                                  (format nil "<sst xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'><si><t>~a</t></si></sst>" dollars)
                                  :|xl/worksheets/sheet1.xml|
                                  (format nil "<worksheet xmlns='http://schemas.openxmlformats.org/spreadsheetml/2006/main'><sheetData>~{<row r='~d'><c r='A~:*~d' t='s'><v>0</v></c></row>~}</sheetData></worksheet>"
                                          (loop for i from 1 to 200 collect i)))))
           (note (let ((tuatara.defaults::*office-note-size-limit* 100000)) (tuatara.defaults::xlsx-read-note xlsx))))
      (note-has note "The rest is left out: the note reached 100,000 characters")
      (true (< (length note) 150000) "~d" (length note)))))

(define-test (org-file-lines slide-paragraphs-counted-as-written)
  (with-test-directory (dir)
    (let* ((tuatara.defaults::*office-reading*
             (tuatara.defaults::docx-reading-of (write-docx-report (merge-pathnames "r.docx" dir))))
           (dollars (make-string 20 :initial-element #\$)))
      (setf (tuatara.defaults::office-reading-room tuatara.defaults::*office-reading*) 100)
      (fail (with-output-to-string (s) (tuatara.defaults::slide-item s dollars 0))
            'tuatara.defaults::office-note-full))))

(define-test (org-file-lines word-cell-text-box-written-once)
  (with-test-directory (dir)
    (let ((tuatara.defaults::*office-reading*
            (tuatara.defaults::docx-reading-of (write-docx-report (merge-pathnames "r.docx" dir)))))
      (let ((text (with-output-to-string (s)
                    (tuatara.defaults::docx-read-table
                     (first (tuatara.text:xml-children
                             (tuatara.text:xml-parse
                              (concatenate
                               'string
                               "<w:tbl xmlns:mc=\"urn:mc\" xmlns:wps=\"urn:wps\"><w:tr><w:tc><w:p><w:r><w:t>Outer</w:t></w:r><w:r>"
                               "<mc:AlternateContent><mc:Choice Requires=\"wps\"><w:drawing><wps:txbx><w:txbxContent>"
                               "<w:p><w:r><w:t>Boxed</w:t></w:r></w:p></w:txbxContent></wps:txbx></w:drawing></mc:Choice>"
                               "</mc:AlternateContent></w:r></w:p>"
                               "<w:tbl><w:tr><w:tc><w:p><w:r><w:t>Nested</w:t></w:r></w:p></w:tc></w:tr></w:tbl>"
                               "</w:tc></w:tr></w:tbl>"))))
                     s))))
        (is = 1 (tuatara.defaults::count-substring "Boxed" text) "~a" text)
        (is = 1 (tuatara.defaults::count-substring "Nested" text) "~a" text)))))

(define-test (org-file-lines foreign-lines-read-as-fixed-width-or-rule-guarded)
  (flet ((guarded (text) (tuatara.defaults::org-guarded-lines text)))
    (dolist (line '(": words" ":" "  : words" "-----" "--------  "))
      (is string= (concatenate 'string (subseq line 0 (position-if-not (lambda (c) (find c " \t")) line))
                               tuatara.defaults::*org-zero-width-space*
                               (subseq line (position-if-not (lambda (c) (find c " \t")) line)))
          (guarded line)))
    (dolist (line '("a: b" "----" "- item" "-----x"))
      (is string= line (guarded line)))))

(define-test (org-file-lines capture-main-file-is-the-agenda-s)
  (let ((tuatara-user:*org-agenda-files* '())
        (tuatara:*org-agenda-file-functions* (list (lambda () (list "/tmp/tuatara-none/given.org")))))
    (is string= "/tmp/tuatara-none/given.org" (tuatara.defaults::org-agenda-main-file)))
  (let ((tuatara-user:*org-agenda-files* '()) (tuatara:*org-agenda-file-functions* '()))
    (fail (tuatara.defaults::org-agenda-main-file) 'tuatara.runtime:refusal)))

(define-test (org-file-lines picture-width-keeps-crlf-line-ends)
  (with-plain-org
    (with-test-directory (dir)
      (picture-file dir "pic.png" 200 100)
      (flet ((resized (text keys)
               (multiple-value-bind (f editor) (picture-session dir text "C-x T p" :more keys :cell-pixels '(10 20))
                 (declare (ignore f))
                 (session-text editor)))
             (crlf (&rest lines) (format nil "~{~a~c~%~}" (loop for line in lines append (list line #\Return)))))
        (is string= (crlf "Above" "#+ATTR_ORG: :width 240" "[[file:pic.png]]" "Below")
            (resized (crlf "Above" "[[file:pic.png]]" "Below") "j C-c C-x w +"))
        (is string= (crlf "Above" "[[file:pic.png]]" "Below")
            (resized (crlf "Above" "#+ATTR_ORG: :width 150" "[[file:pic.png]]" "Below") "j j C-c C-x w 0"))))))
