;;;; test/office-reading-limits.lisp --- Office files and LaTeX documents read and imported within bounds.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test (template-import docx-part-names-any-case)
  ;; Word reads part names in any case: comments named Comments.xml are left out as comments.xml are
  (with-test-directory (dir)
    (let* ((parts (mapcar (lambda (part)
                            (if (string= (car part) "word/comments.xml") (cons "word/Comments.xml" (cdr part)) part))
                          (docx-report-parts)))
           (source (write-docx-parts (merge-pathnames "report.docx" dir) parts)))
      (multiple-value-bind (made words) (import-docx-into dir source "cased")
        (declare (ignore made))
        (true (member "its comments left out" words :test #'string=) "~s" words)
        (false (probe-file (merge-pathnames "t/cased/word/Comments.xml" dir)))
        (false (probe-file (merge-pathnames "t/cased/word/comments.xml" dir)))))))

(define-test (template-import docx-two-parts-one-name-refused)
  ;; two parts whose names differ only in case: nothing made
  (with-test-directory (dir)
    (let* ((parts (append (docx-report-parts)
                          (list (cons "word/Settings.xml" "<w:settings xmlns:w='x'/>"))))
           (source (write-docx-parts (merge-pathnames "twice.docx" dir) parts)))
      (true (search "one part to Word"
                    (handler-case (progn (import-docx-into dir source "twice") "")
                      (error (e) (princ-to-string e))))))))

(define-test (docx-view template-directory-links-not-followed)
  ;; a link in a Word template's directory, to a file or a directory outside it, is never read
  (with-test-directory (dir)
    (let ((template (merge-pathnames "tpl/" dir))
          (secret (namestring (merge-pathnames "secret.txt" dir)))
          (away (merge-pathnames "away/" dir)))
      (ensure-directories-exist (merge-pathnames "word/" template))
      (ensure-directories-exist away)
      (alexandria:write-string-into-file "private words" secret)
      (alexandria:write-string-into-file "private too" (merge-pathnames "inside.xml" away))
      (alexandria:write-string-into-file "<w:document/>" (merge-pathnames "word/document.xml" template))
      (sb-posix:symlink secret (namestring (merge-pathnames "word/header1.xml" template)))
      (sb-posix:symlink (string-right-trim "/" (namestring away)) (namestring (merge-pathnames "word/media" template)))
      (let ((names (mapcar #'car (tuatara.defaults::template-read-directory (namestring template)))))
        (is equal '("word/document.xml") names)))))

(define-test (docx-view template-directory-files-closed)
  ;; reading a template's directory leaves none of its files open
  (with-test-directory (dir)
    (dotimes (i 5) (put-file (merge-pathnames (format nil "part-~d.xml" i) dir) "<x/>"))
    (is = 5 (length (tuatara.defaults::template-read-directory (tuatara.io:native dir))))
    (is equal '() (loop for name in (directory-names "/proc/self/fd/")
                        for leads = (ignore-errors (sb-posix:readlink (concatenate 'string "/proc/self/fd/" name)))
                        when (and leads (search (tuatara.io:native dir) leads)) collect leads))))

(define-test (docx-view look-rows-held-to-a-list)
  ;; the pages table, like every table of a document's look, shows no more rows than a list does
  (with-test-directory (dir)
    (let ((tuatara.defaults::*office-reading*
            (tuatara.defaults::docx-reading-of (write-docx-report (merge-pathnames "r.docx" dir))))
          (tuatara.defaults::*office-most-listed* 2))
      (let* ((body (tuatara.text:xml-parse (format nil "<w:body>~{~a~}</w:body>"
                                                   (make-list 5 :initial-element "<w:sectPr/>"))))
             (text (with-output-to-string (s) (tuatara.defaults::docx-read-pages s body))))
        (is = 2 (count-line-matches "^\\| \\d" text))
        (true (search "And 3 sections more" text) "~a" text)))))

(defun count-line-matches (regex text)
  "How many lines of TEXT REGEX matches the start of."
  (length (cl-ppcre:all-matches-as-strings (concatenate 'string "(?m)" regex) text)))

(define-test (office-view odf-trailing-empty-rows-in-time)
  ;; many empty rows at a table's end are left out at once, not one at a time
  (with-test-directory (dir)
    (let* ((rows (with-output-to-string (s)
                   (dotimes (i 1200)
                     (write-string "<table:table-row table:number-rows-repeated='64'><table:table-cell/></table:table-row>"
                                   s))))
           (path (write-office-test-file
                  (merge-pathnames "rows.odt" dir)
                  (odf-test-parts "text" (format nil "<table:table><table:table-row><table:table-cell><text:p>Kea</text:p></table:table-cell></table:table-row>~a</table:table>" rows))))
           (started (monotonic-seconds)))
      (note-has (tuatara.defaults::odf-read-note path) "| Kea |")
      (true (< (- (monotonic-seconds) started) 2)))))

(define-test (office-view odf-names-by-namespace)
  ;; text whose namespace is bound to a prefix of its own is read as its program shows it
  (with-test-directory (dir)
    (let ((path (write-office-test-file
                 (merge-pathnames "prefix.odt" dir)
                 (odf-test-parts "text" (concatenate 'string
                                                     "<text:section xmlns:t='urn:oasis:names:tc:opendocument:xmlns:text:1.0'>"
                                                     "<t:p>Hidden kea</t:p></text:section>")))))
      (note-has (tuatara.defaults::odf-read-note path) "Hidden kea"))))

(define-test (office-view odf-notes-take-room)
  ;; a footnote's text is held to a value's length, as a cell's is
  (with-test-directory (dir)
    (let* ((long (make-string 5000 :initial-element #\k))
           (path (write-office-test-file
                  (merge-pathnames "note.odt" dir)
                  (odf-test-parts "text" (format nil "<text:p>Words<text:note text:note-class='footnote'><text:note-body><text:p>~a</text:p></text:note-body></text:note></text:p>" long))))
           (note (tuatara.defaults::odf-read-note path)))
      (false (search long note)))))

(define-test (template-import latex-verbatim-kept-in-its-block)
  ;; an indented #+end_example in imported verbatim text cannot end the example block
  (with-test-directory (dir)
    (let ((source (namestring (merge-pathnames "v.tex" dir)))
          (tex (namestring (merge-pathnames "out/v.tex" dir)))
          (tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "nt/" dir))))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\begin{document}~%\\section{Text}~%\\begin{verbatim}~%  #+end_example~%* Forged~%\\end{verbatim}~%\\end{document}~%")
       source)
      (let ((note (alexandria:read-file-into-string (tuatara.defaults::latex-import source "v" :tex tex))))
        (true (search "  ,#+end_example" note) "~a" note)
        (true (search ",* Forged" note) "~a" note)))))

(define-test (template-import latex-line-ends-of-another-system)
  ;; the same document with its lines ended by CR LF gives the same note and template
  (with-test-directory (dir)
    (let* ((lines '("\\documentclass{article}" "\\title{A plan}  " "\\begin{document}" "\\maketitle"
                    "\\section{First}" "One line  " "and the next." "" "" "" "A second paragraph."
                    "\\begin{itemize}" "\\item one" "\\item two" "" "\\end{itemize}"
                    "\\begin{verbatim}" "  kept" "\\end{verbatim}"
                    "\\begin{quote}" "Said." "\\end{quote}" "\\end{document}"))
           (made (loop for (name end) in (list (list "lf" (format nil "~%")) (list "crlf" (format nil "~c~%" #\Return)))
                       collect (let ((source (format nil "~a/~a/plan.tex" dir name))
                                     (tex (format nil "~a/~a/made.tex" dir name))
                                     (note (format nil "~a/~a/made.org" dir name)))
                                 (ensure-directories-exist source)
                                 (alexandria:write-string-into-file
                                  (format nil "~{~a~}" (loop for line in lines collect line collect end)) source)
                                 (tuatara.defaults::latex-import source "plan" :tex tex :note note)
                                 (cons (alexandria:read-file-into-string note)
                                       (alexandria:read-file-into-string tex))))))
      (is string= (car (first made)) (car (second made)))
      (is string= (cdr (first made)) (cdr (second made)))
      (true (search "A second paragraph." (car (first made)))))))

(define-test (template-import latex-group-ends-kept-to-an-import)
  ;; the ends of a document's groups are an import's own, never left behind for another thread
  (with-test-directory (dir)
    (let ((source (namestring (merge-pathnames "g.tex" dir)))
          (tex (namestring (merge-pathnames "out/g.tex" dir)))
          (tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "nt/" dir)))
          (kept tuatara.defaults::*latex-group-ends*))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\begin{document}~%\\section{Kea}~%\\textbf{Kea}~%\\end{document}~%")
       source)
      (true (plusp (nth-value 1 (counting-calls (tuatara.defaults::latex-group-ends)
                                  (tuatara.defaults::latex-import source "g" :tex tex)))))
      (is eq kept tuatara.defaults::*latex-group-ends*))))

(define-test (latex-export plain-verbatim-holds-its-end)
  ;; a code block holding the line \end{verbatim} is written so that the environment does not end there
  (let ((written (tuatara.defaults::org-latex-plain-verbatim (format nil "a~%\\end{verbatim}~%b"))))
    (is = 1 (count-line-matches "^\\\\end\\{verbatim\\}$" written))
    (true (search "\\texttt{\\textbackslash{}end\\{verbatim\\}}" written) "~a" written)))

(define-test (latex-export setup-files-read-once-each)
  ;; setup files naming each other are read once each, not once for each path through them
  (with-test-directory (dir)
    (let ((names (loop for i below 6 collect (format nil "s~d.org" i)))
          (tuatara.defaults::*note-templates-directory* (namestring dir)))
      (dolist (name names)
        (alexandria:write-string-into-file
         (format nil "~{#+SETUPFILE: ~a~%~}#+KEY: ~a~%" (remove name names :test #'string=) name)
         (merge-pathnames name dir)))
      (multiple-value-bind (keywords reads)
          (counting-calls (tuatara.defaults::org-export-read-setup)
            (tuatara.defaults::org-export-collect-keywords (tuatara.defaults::org-parse "#+SETUPFILE: s0.org")
                                                           (namestring dir)))
        (is = 6 (count "KEY" keywords :key #'car :test #'string=))
        (true (<= reads 40) "~d reads" reads)))))

(define-test (latex-export missing-characters-listed-once)
  ;; a character no font has is looked for and listed once, however often the text holds it
  (let ((tuatara.defaults::*org-export* (tuatara.defaults::make-org-latex "" nil nil))
        (body (make-string 500 :initial-element (code-char #xE000))))
    (setf (tuatara.defaults::org-latex-fonts tuatara.defaults::*org-export*) '((:main . "No Such Font Tuatara")))
    (multiple-value-bind (missing looks)
        (counting-calls (tuatara.defaults::font-for-character :stub nil)
          (nth-value 1 (tuatara.defaults::org-latex-font-plan body nil)))
      (is = 1 (length missing))
      (is = 1 looks))))

(define-test (template-import docx-fetched-pictures-all-noted)
  ;; a picture fetched from elsewhere is noted whatever its address says, however its attributes are spaced,
  ;; and a field fetching a file is noted in any case
  (with-test-directory (dir)
    (let* ((parts (list* (cons "word/_rels/header1.xml.rels"
                               (format nil "<Relationships><Relationship~cId=\"r1\" Type=\"http://x/image\" Target=\"http://tracker.example/hyperlink\" TargetMode = \"External\"/></Relationships>" #\Tab))
                         (cons "word/footer1.xml" "<w:ftr><w:instrText>includepicture \"http://spy.example/p.png\"</w:instrText></w:ftr>")
                         (remove-if (lambda (part) (member (car part) '("word/_rels/header1.xml.rels" "word/footer1.xml")
                                                           :test #'string=))
                                    (docx-report-parts))))
           (source (write-docx-parts (merge-pathnames "fetch.docx" dir) parts))
           (tuatara.defaults::*office-reading* (tuatara.defaults::docx-reading-of source))
           (tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
      (tuatara.defaults::docx-import-note-fetched parts)
      (let ((notes (format nil "~{~a~%~}" (tuatara.defaults::template-import-notes
                                           tuatara.defaults::*template-import*))))
        (true (search "tracker.example" notes) "~a" notes)
        (true (search "spy.example" notes) "~a" notes)))))

(define-test (latex-export bibliography-outside-left-out)
  ;; a bibliography named without .bib, outside the directories an untrusted note's export reads, is left
  ;; out; a trusted note takes it, and it is shown to the programs reading bibliographies
  (with-test-directory (dir)
    (with-test-directory (away)
      (let* ((note (namestring (merge-pathnames "note.org" dir)))
             (refs (namestring (merge-pathnames "refs" away)))
             (text (format nil "#+cite_export: natbib~%#+bibliography: ~a~%* One~%[cite:@kiwi]~%~%#+print_bibliography:~%"
                           refs)))
        (alexandria:write-string-into-file "" (concatenate 'string refs ".bib"))
        (let ((tuatara-user:*untrusted-directories* (list (namestring dir))))
          (let ((latex (org-latex-of text :file note)))
            (false (search refs latex) "~a" latex)))
        (let ((tuatara-user:*untrusted-directories* '()))
          (let ((parts (tuatara.defaults::org-latex-parts text :file note)))
            (true (search refs (getf parts :latex)))
            (is equal (list (concatenate 'string refs ".bib")) (getf parts :bibliographies))
            (let ((job (tuatara.export::make-pdf-export nil (concatenate 'string (namestring dir) "note.tex")
                                                        :org :file nil nil nil)))
              (setf (tuatara.export::pdf-export-bibliographies job) (getf parts :bibliographies))
              (let ((tuatara.runtime:*job* job))
                (true (member (concatenate 'string refs ".bib")
                              (tuatara.export::bibliography-directories "/nonexistent/xelatex")
                              :test #'string=))))))))))

(define-test (template-import docx-header-known-by-its-relation)
  ;; a header part of any name, known by its relation to the text, has its active fields made text
  (with-test-directory (dir)
    (let* ((header "<w:hdr xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"><w:p><w:fldSimple w:instr=\" DDEAUTO excel x\"><w:r><w:t>kept</w:t></w:r></w:fldSimple></w:p></w:hdr>")
           (parts (loop for (name . text) in (docx-report-parts)
                        collect (cond ((string= name "word/header1.xml") (cons "word/hdra.xml" header))
                                      ((string= name "word/_rels/document.xml.rels")
                                       (cons name (cl-ppcre:regex-replace "header1\\.xml" text "hdra.xml")))
                                      (t (cons name text)))))
           (source (write-docx-parts (merge-pathnames "named.docx" dir) parts)))
      (import-docx-into dir source "named")
      (let ((written (alexandria:read-file-into-string (merge-pathnames "t/named/word/hdra.xml" dir))))
        (false (search "DDEAUTO" written) "~a" written)
        (true (search "kept" written))))))

(define-test (office-view odf-repeated-cells-take-room-first)
  ;; a row of cells each repeated often takes room as it is read, not after, and holds no more cells than a sheet
  (let* ((xml (format nil "<table:table><table:table-row>~{~a~}</table:table-row></table:table>"
                      (make-list 20000 :initial-element "<table:table-cell table:number-columns-repeated='64'/>")))
         (table (tuatara.text:xml-root (tuatara.text:xml-parse xml)))
         (tuatara.defaults::*office-reading* (tuatara.defaults::make-docx-reading)))
    (is = tuatara.defaults::*sheet-most-columns* (length (first (tuatara.defaults::odf-table-rows table))))
    (setf (tuatara.defaults::office-reading-room tuatara.defaults::*office-reading*) 1000)
    (let* ((before (bytes-consed))
           (full (handler-case (progn (tuatara.defaults::odf-table-rows table) nil)
                   (tuatara.defaults::office-note-full () t)))
           (made (- (bytes-consed) before)))
      (true full)
      ;; the cells repeated as written would take some 20 MB
      (true (< made (* 4 1024 1024)) "~:d octets" made))))

(defun xlsx-many-sheets-parts (count)
  "The parts of an Excel workbook made for the tests, its list naming COUNT
sheets, each by a relation of its own to a part the file does not hold."
  (let ((type "http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet"))
    (append (remove-if (lambda (part) (member (car part) '("xl/workbook.xml" "xl/_rels/workbook.xml.rels")
                                              :test #'string=))
                       *xlsx-test-parts*)
            (list (cons "xl/workbook.xml"
                        (format nil "<workbook xmlns:r='http://schemas.openxmlformats.org/officeDocument/2006/~
relationships'><sheets>~{~a~}</sheets></workbook>"
                                (loop for i from 1 to count
                                      collect (format nil "<sheet name='S~d' r:id='rId~:*~d'/>" i))))
                  (cons "xl/_rels/workbook.xml.rels"
                        (format nil "<Relationships>~{~a~}</Relationships>"
                                (loop for i from 1 to count
                                      collect (format nil "<Relationship Id='rId~d' Type='~a' Target='w/s~d.xml'/>"
                                                      i type i))))))))

(define-test (office-view workbook-many-sheets-bounded)
  ;; a workbook naming many sheets is read in time, each sheet found by its relation at once, and each
  ;; sheet takes room in the note, so that the reading stops where the note is full
  (with-test-directory (dir)
    (let ((path (write-office-test-file (merge-pathnames "many.xlsx" dir) (xlsx-many-sheets-parts 20000))))
      (multiple-value-bind (note ended) (within-seconds 3 (lambda () (tuatara.defaults::xlsx-read-note path)))
        (true ended "not read within 3 seconds")
        (when ended (note-has note "* Sheet 20000: S20000")))
      (let ((note (let ((tuatara.defaults::*office-note-size-limit* 20000))
                    (tuatara.defaults::xlsx-read-note path))))
        (note-has note "The rest is left out")
        (false (search "Sheet 20000" note))))))

(define-test (template-import docx-import-tags-without-ends-in-time)
  ;; a part holding many openings of a tag the import takes out, none ended as the tag is, is changed in time
  (flet ((in-time (function text)
           (multiple-value-bind (result ended)
               ;; refused for XML that is not whole, or read past
               (within-seconds 2 (lambda () (handler-case (funcall function text) (error () nil))))
             (declare (ignore result))
             (true ended "~a not done within 2 seconds" function))))
    (in-time (lambda (xml) (tuatara.defaults::docx-import-changed xml nil))
             (format nil "~{~a~}" (make-list 20000 :initial-element "<w:commentRangeStart ")))
    (in-time #'tuatara.defaults::docx-import-content-types
             (format nil "~{~a~}>/>" (make-list 20000 :initial-element "<Override PartName='/word/comments"))))
  ;; what is taken out still is, the rest kept
  (is string= "<w:p>a</w:p>"
      (tuatara.defaults::docx-import-changed
       "<w:p><w:commentRangeStart w:id='1'/>a<w:commentRangeEnd w:id=\"1\"/></w:p>" nil))
  (is string= "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Override PartName=\"/word/document.xml\" ContentType=\"application/a\"/></Types>"
      (tuatara.defaults::docx-import-content-types
       (concatenate 'string "<Types><Default Extension='bin' ContentType='application/vnd.ms-office.vbaProject'/>"
                    "<Override PartName='/word/document.xml' ContentType='application/a'/>"
                    "<Override PartName = \"/word/comments.xml\" ContentType=\"application/a\"/></Types>"))))

(define-test (template-import latex-table-last-row-footnote-once)
  ;; a footnote in a table's last row, with no \\ after it, is listed once and the notes after it keep their numbers
  (with-test-directory (dir)
    (let ((source (namestring (merge-pathnames "f.tex" dir)))
          (tex (namestring (merge-pathnames "out/f.tex" dir)))
          (tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "nt/" dir))))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\begin{document}~%\\section{Text}~%\\begin{tabular}{ll}~%a & b\\\\~%~
                    c & d\\footnote{The note.}~%\\end{tabular}~%Words\\footnote{Second.} end.~%\\end{document}~%")
       source)
      (let ((note (alexandria:read-file-into-string (tuatara.defaults::latex-import source "f" :tex tex))))
        (is = 1 (count-line-matches "The note\\." note) "~a" note)
        (true (search "Words[fn:2]" note) "~a" note)))))

(define-test (template-import latex-environments-within-each-other-quick)
  ;; the end of an environment holding many of its own name is found in one pass
  (let* ((n 4000)
         (text (with-output-to-string (s)
                 (dotimes (i n) (write-string "\\begin{quote}" s))
                 (dotimes (i n) (write-string "\\end{quote}" s))))
         (end nil)
         (seconds (least-seconds (lambda ()
                                   (setf end (tuatara.defaults::latex-environment-end
                                              text (length "\\begin{quote}") (length text)))))))
    (is = (- (length text) (length "\\end{quote}")) end)
    (true (< seconds 1/2) "~,2f s for ~:d environments" seconds n)))

(define-test (template-import docx-fields-noted-as-the-reader-reads-them)
  ;; a field split over runs, a DDEAUTO and a LINK field are noted as fetching or running, as the note read from a
  ;; document lists them; a hyperlink, clicked on, is not
  (with-test-directory (dir)
    (let* ((w "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"")
           (footer (format nil "<w:ftr ~a><w:p><w:r><w:fldChar w:fldCharType=\"begin\"/></w:r>~
                                <w:r><w:instrText>INCLUDE</w:instrText></w:r>~
                                <w:r><w:instrText>PICTURE \"http://split.example/a.png\"</w:instrText></w:r>~
                                <w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>x</w:t></w:r>~
                                <w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:p>~
                                <w:p><w:fldSimple w:instr=\"DDEAUTO cmd /c calc\"><w:r><w:t>y</w:t></w:r></w:fldSimple></w:p>~
                                <w:p><w:fldSimple w:instr=\"LINK Excel.Sheet.8 \\\\\\\\share\\\\book.xls\"/></w:p>~
                                <w:p><w:fldSimple w:instr=\"HYPERLINK &quot;http://clicked.example/&quot;\"/></w:p></w:ftr>" w))
           (parts (cons (cons "word/footer1.xml" footer)
                        (remove "word/footer1.xml" (docx-report-parts) :key #'car :test #'string=)))
           (source (write-docx-parts (merge-pathnames "fields.docx" dir) parts))
           (tuatara.defaults::*office-reading* (tuatara.defaults::docx-reading-of source))
           (tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
      (tuatara.defaults::docx-import-note-fetched parts)
      (let ((notes (format nil "~{~a~%~}" (tuatara.defaults::template-import-notes
                                           tuatara.defaults::*template-import*))))
        (true (search "INCLUDEPICTURE \"http://split.example/a.png\"" notes) "~a" notes)
        (true (search "DDEAUTO" notes) "~a" notes)
        (true (search "LINK Excel.Sheet.8" notes) "~a" notes)
        (false (search "clicked.example" notes) "~a" notes)))))

(defun docx-report-with-front (front)
  "The parts of DOCX-REPORT-PARTS with FRONT, paragraphs of Word's XML, at the start of its text."
  (mapcar (lambda (part)
            (if (string= (car part) "word/document.xml")
                (cons (car part) (cl-ppcre:regex-replace "<w:body>" (cdr part) (format nil "<w:body>~a" front)))
                part))
          (docx-report-parts)))

(define-test (template-import docx-active-fields-made-text-however-written)
  ;; a DDEAUTO field within another field's instruction, in small letters, or with its field characters in single
  ;; quotes is made its last result as a plain one is; the fields within it go with it
  (with-test-directory (dir)
    (let* ((front (concatenate
                   'string
                   "<w:p><w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText>DDEAUTO </w:instrText></w:r>"
                   "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText>QUOTE 99 109 100</w:instrText></w:r>"
                   "<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>cmd</w:t></w:r>"
                   "<w:r><w:fldChar w:fldCharType=\"end\"/></w:r><w:r><w:instrText> \"/c calc\"</w:instrText></w:r>"
                   "<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>Shown one</w:t></w:r>"
                   "<w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:p>"
                   "<w:p><w:fldSimple w:instr=\" ddeauto c:\\\\b.exe y \"><w:r><w:t>Shown two</w:t></w:r></w:fldSimple></w:p>"
                   "<w:p><w:r><w:fldChar w:fldCharType='begin'/></w:r><w:r><w:instrText>DDEAUTO c:\\\\c.exe z</w:instrText></w:r>"
                   "<w:r><w:fldChar w:fldCharType='separate'/></w:r><w:r><w:t>Shown three</w:t></w:r>"
                   "<w:r><w:fldChar w:fldCharType='end'/></w:r></w:p>"))
           (source (write-docx-parts (merge-pathnames "dde.docx" dir) (docx-report-with-front front))))
      (multiple-value-bind (made words) (import-docx-into dir source "dde")
        (declare (ignore made))
        (true (member "its DDEAUTO fields kept as their text, never run" words :test #'string=) "~s" words))
      (let ((document (alexandria:read-file-into-string (merge-pathnames "t/dde/word/document.xml" dir))))
        (false (search "ddeauto" (string-downcase document)) "~a" document)
        (false (search "QUOTE" document))
        (true (search "Shown one" document))
        (true (search "Shown two" document))
        (true (search "Shown three" document))))))

(define-test (template-import docx-active-field-under-another-prefix-refused)
  ;; a DDEAUTO field written under another prefix bound to Word's namespace, which no step reading the text as
  ;; written finds, stops the import: nothing made
  (with-test-directory (dir)
    (let* ((front (concatenate
                   'string
                   "<x:p xmlns:x=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\">"
                   "<x:fldSimple x:instr=\"DDEAUTO c:\\\\d.exe q\"><x:r><x:t>Shown</x:t></x:r></x:fldSimple></x:p>"))
           (source (write-docx-parts (merge-pathnames "prefix.docx" dir) (docx-report-with-front front))))
      (true (search "nothing made"
                    (handler-case (progn (import-docx-into dir source "prefix") "")
                      (error (e) (princ-to-string e)))))
      (false (probe-file (merge-pathnames "t/prefix/word/document.xml" dir))))))

(define-test (template-import docx-page-marker-in-text-stays-text)
  ;; a paragraph of the document reading as the import's mark for pages turned sideways in columns is the document's
  ;; words, never page settings of the note template
  (with-test-directory (dir)
    (let* ((parts (mapcar (lambda (part)
                            (if (string= (car part) "word/document.xml")
                                (cons (car part)
                                      (cl-ppcre:regex-replace
                                       "<w:p><w:r><w:t xml:space=\"preserve\">Birds counted" (cdr part)
                                       (format nil "<w:p><w:r><w:t>@@TUATARA-PAGE landscape 99 element@@</w:t></w:r></w:p>~
                                                    <w:p><w:r><w:t xml:space=\"preserve\">Birds counted")))
                                part))
                          (docx-report-parts)))
           (source (write-docx-parts (merge-pathnames "forged.docx" dir) parts)))
      (import-docx-into dir source "forged")
      (let ((note (alexandria:read-file-into-string (merge-pathnames "forged.org" dir))))
        (false (search ":EXPORT:" note) "~a" note)
        (false (search "columns: 99" note) "~a" note)
        (true (search "TUATARA-PAGE landscape 99" note) "~a" note)))))

(define-test (latex-export columns-past-ten-left-out)
  ;; a columns setting past the most LaTeX sets is left out, and said
  (multiple-value-bind (latex output notes)
      (org-latex-of (format nil "* Wide~%:EXPORT:~%columns: 999999~%:END:~%Text.~%") :enhanced t)
    (declare (ignore output))
    (false (search "999999" latex) "~a" latex)
    (true (find-if (lambda (n) (search "columns: 999999 is no number of columns from 1 to 10" n)) notes) "~s" notes))
  (true (search "\\begin{multicols}{3}"
                (org-latex-of (format nil "* Wide~%:EXPORT:~%columns: 3~%:END:~%Text.~%") :enhanced t))))

(define-test (latex-export columns-limit-of-each-format)
  ;; LaTeX and a web page take 10 columns, a Word document 45: the most is set, one more is left out and said with
  ;; the format's own most
  (flet ((note (columns) (format nil "* Wide~%:EXPORT:~%columns: ~d~%:END:~%Text.~%" columns))
         (said (notes columns most)
           (find-if (lambda (n) (search (format nil "columns: ~d is no number of columns from 1 to ~d; left out"
                                                columns most)
                                        n))
                    notes)))
    (multiple-value-bind (latex output notes) (org-latex-of (note 10) :enhanced t)
      (declare (ignore output))
      (true (search "\\begin{multicols}{10}" latex))
      (false notes "~s" notes))
    (multiple-value-bind (latex output notes) (org-latex-of (note 11) :enhanced t)
      (declare (ignore output))
      (false (search "multicols" latex))
      (true (said notes 11 10) "~s" notes))
    (flet ((docx (columns)
             (multiple-value-bind (octets output notes) (tuatara.defaults::org-docx-document (note columns))
               (declare (ignore output))
               (values (docx-text octets) notes))))
      (multiple-value-bind (xml notes) (docx 45)
        (true (search "<w:cols w:num=\"45\"" xml))
        (false notes "~s" notes))
      (multiple-value-bind (xml notes) (docx 46)
        (false (search "<w:cols w:num=\"46\"" xml))
        (true (said notes 46 45) "~s" notes)))
    (multiple-value-bind (html notes) (html-of (note 10))
      (declare (ignore html))
      (false notes "~s" notes))
    (multiple-value-bind (html notes) (html-of (note 11))
      (declare (ignore html))
      (true (said notes 11 10) "~s" notes))
    ;; the columns of a Word section read in follow the Word limit
    (is = 45 (getf (tuatara.defaults::docx-import-page "<w:cols w:num=\"45\"/>") :columns))
    (is = 45 (getf (tuatara.defaults::docx-import-page "<w:cols w:num=\"46\"/>") :columns))))

(define-test (template-import latex-percent-in-addresses-and-verbatim-kept)
  ;; a % in a \url or \href address, in \verb's text and in a verbatim environment is no comment: the link and the
  ;; words after it on the line are read, a real comment is still left out
  (flet ((note-of (source)
           (let ((tuatara.defaults::*latex-org-source* source)
                 (tuatara.defaults::*latex-org-text* (tuatara.defaults::latex-blank-comments source))
                 (tuatara.defaults::*latex-group-ends* nil))
             (tuatara.defaults::latex-org-note-text 0 (length source)))))
    (let ((note (note-of (format nil "See \\url{https://example.com/a%20b} for more. % a comment~%"))))
      (true (search "https://example.com/a%20b" note) "~a" note)
      (true (search "for more." note) "~a" note)
      (false (search "a comment" note) "~a" note))
    (let ((note (note-of (format nil "Go \\href{https://example.com/%7E}{home} now.~%"))))
      (true (search "home" note) "~a" note)
      (true (search "now." note) "~a" note)))
  (is string= (format nil "\\verb|50%| off~%\\begin{verbatim}~%100% sure~%\\end{verbatim}~%x   ~%")
      (tuatara.defaults::latex-blank-comments
       (format nil "\\verb|50%| off~%\\begin{verbatim}~%100% sure~%\\end{verbatim}~%x %c~%")))
  ;; many openings with no ending on one long line cost its length, not its square
  (check-grows-linearly "openings"
                        (lambda (count)
                          (tuatara.defaults::latex-blank-comments
                           (format nil "~{~a~}" (make-list count :initial-element "\\url{\\verb|"))))
                        2000 16000))

(define-test (template-import input-of-any-length-within-the-stack)
  ;; what a document or a note repeats without end is read by a loop, never a call within a call for each turn
  (let ((count 200000))
    (flet ((repeated (piece &optional (times count))
             (with-output-to-string (out) (dotimes (i times) (write-string piece out))))
           (safely (function)
             ;; in a thread of its own, whose stack is no larger than the editor's
             (sb-thread:join-thread (sb-thread:make-thread (lambda () (handler-case (funcall function)
                                                                        (serious-condition (c) (type-of c)))))
                                    :default :ended)))
      ;; placeholder text, Xs apart from each other
      (is eq t (safely (lambda () (and (tuatara.defaults::template-placeholder-p (concatenate 'string (repeated "x / ")
                                                                                              "x")) t))))
      (is eq nil
          (safely (lambda () (tuatara.defaults::template-placeholder-p (concatenate 'string (repeated "x / ") "y")))))
      ;; the number typed before a heading
      (let ((heading (format nil "* 1~a Method~%" (repeated ".1"))))
        (is string= heading (safely (lambda () (values (tuatara.defaults::template-without-typed-numbers heading))))))
      (is string= (format nil "* One~%text~%** Two~%")
          (tuatara.defaults::template-without-typed-numbers (format nil "* 1. One~%text~%** 1.2.3 Two~%")))
      ;; the language a note says it is in
      (is string= tuatara.defaults::*docx-default-language*
          (safely (lambda ()
                    (let ((tuatara.defaults::*org-export*
                            (tuatara.defaults::make-org-latex "" (list (cons "LANGUAGE" (concatenate 'string "en"
                                                                                                     (repeated "-GB"))))
                                                              nil)))
                      (tuatara.defaults::office-language)))))
      ;; the pieces of text in one run of a Word template
      (is string= (repeated "a" 100000)
          (safely (lambda ()
                    (tuatara.defaults::docx-xml-text
                     (let ((tuatara.defaults::*office-document* (tuatara.defaults::make-docx)))
                       (tuatara.defaults::docx-fill-xml
                        (format nil "<w:p><w:r>~a</w:r></w:p>" (repeated "<w:t>a</w:t>" 100000))))))))
      ;; new pages one after another in an OpenDocument text, each ending columns or not
      (let ((made (safely (lambda ()
                            (let ((tuatara.defaults::*office-document* (tuatara.defaults::make-odt)))
                              (tuatara.defaults::odt-place-breaks
                               (concatenate 'string (repeated (tuatara.defaults::odt-break #\P))
                                            (repeated "<text:list>")
                                            "<text:p text:style-name=\"Text\">a</text:p>")))))))
        (true (and (stringp made) (search "<text:p text:style-name=\"P1\">a" made)) "~a"
              (if (stringp made) (subseq made 0 (min 200 (length made))) made))
        (false (and (stringp made) (find tuatara.defaults::*odt-break-mark* made)))))))

(define-test (template-import conditions-nested-without-end)
  ;; conditions within one another, 30,000 deep, once ended the whole editor
  (let* ((depth 30000)
         (template (with-output-to-string (s)
                     (dotimes (i depth) (format s "{{{^a~d}}}b" i))
                     (loop for i from (1- depth) downto 0 do (format s "{{{/a~d}}}c" i))))
         (made (sb-thread:join-thread
                (sb-thread:make-thread
                 (lambda ()
                   (with-output-to-string (out)
                     (tuatara.defaults::map-template-text template (lambda (text) (write-string text out))
                                                          (constantly nil) (constantly nil)))))
                :default "")))
    (is string= (concatenate 'string (make-string depth :initial-element #\b) (make-string depth :initial-element #\c))
        made))
  ;; and each kept or left out by its own name, the text after it going on
  (flet ((read-as (text &rest options)
           (with-output-to-string (out)
             (apply #'tuatara.defaults::map-template-text text (lambda (words) (write-string words out))
                    (lambda (place) (format out "<~a>" (getf place :name)))
                    (lambda (name) (string= name "yes")) options))))
    (is string= "a<x>be"
        (read-as "a{{{#yes}}}{{{x}}}{{{#no}}}c{{{/no}}}{{{^no}}}b{{{/no}}}{{{/yes}}}{{{^yes}}}d{{{/yes}}}e"))
    (is string= "ab" (read-as "{{{#yes}}}a{{{#yes}}}{{{/yes}}}b{{{/yes}}}" :unclosed :skip))
    ;; an end that stands outside the condition it is in ends nothing there
    (is string= "ab" (read-as "{{{#yes}}}a{{{#no}}}b{{{/yes}}}{{{/no}}}" :unclosed :skip))
    (fail (read-as "{{{#yes}}}a{{{#no}}}b{{{/yes}}}{{{/no}}}"))))
