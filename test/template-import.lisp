;;;; test/template-import.lisp --- Word and LaTeX documents given to fill in made templates and note templates.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test template-import
  :description "A Word or LaTeX document given to fill in is made a template, each field a place and its
text {{{body}}}, and a note template: its fields as keywords with comments, empty for placeholder text,
%date% for a date, then its text as Org with headings, lists, tables, pictures and footnotes. A Word
document's macros, comments and tracked changes are left out and what it fetches from elsewhere is said; a
LaTeX command taking in a file outside the template is made a comment. A picture outside the document's
directory is never taken, a part named to land outside the template refused, nothing is written beside the
document or over what exists, and a Tuatara template is taken as it is.")

(defparameter *survey-latex*
  "\\documentclass{article}
\\usepackage{graphicx}
\\newcommand{\\refnumber}{REF-XXXX} % the reference
\\newcommand{\\ownerName}{The Office}
\\newcommand{\\R}[1]{#1}
\\title{Site Survey}
\\author{A. Writer}
\\date{\\today}
\\begin{document}
\\maketitle
\\begin{tabular}{ll}
Version: & 0.1 \\\\
Reviewer: & [Enter reviewer name] \\\\
\\end{tabular}

Made for: The Office
\\section{Findings}
Some \\textbf{bold} and \\emph{italic} words, 50\\% done.\\footnote{A note.}
\\begin{itemize}
\\item First
\\item Second
\\end{itemize}
\\begin{table}
\\caption{Counts}
\\begin{tabular}{lr}
\\hline
Bird & Count \\\\
\\hline
Kea & 3 \\\\
\\end{tabular}
\\end{table}
\\includegraphics[width=3cm]{logo}
\\includegraphics{../secret.png}
\\subsection*{Scope}
\\section{Conclusion}
\\appendix
\\section{Terms}
Words.
\\end{document}
"
  "A LaTeX document to fill in, with each kind of field and text the import reads.")

(define-test (template-import latex-made-template)
  (with-test-directory (dir)
    (let* ((given (merge-pathnames "given/" dir))
           (source (namestring (merge-pathnames "survey.tex" given)))
           (templates (namestring (merge-pathnames "note-templates/" dir)))
           (tex (namestring (merge-pathnames "survey-template.tex" dir)))
           (tuatara.defaults::*note-templates-directory* templates))
      (ensure-directories-exist given)
      (alexandria:write-string-into-file *survey-latex* source)
      (alexandria:write-string-into-file "not really a picture" (merge-pathnames "logo.png" given))
      (alexandria:write-string-into-file "private" (merge-pathnames "secret.png" dir))
      (multiple-value-bind (made words) (tuatara.defaults::latex-import source "survey" :tex tex)
        (is string= (concatenate 'string templates "survey.org") made)
        (true (search "fields (" (first words)))
        (let ((note (alexandria:read-file-into-string made))
              (template (alexandria:read-file-into-string tex))
              (media (concatenate 'string templates "survey-media/")))
          (flet ((has (text in) (true (search text in) "~s in~%~a" text in)))
            ;; the template: each field a place, the text {{{body}}}, the note's packages loaded unless loaded
            (has "\\newcommand{\\refnumber}{{{{refnumber}}}}" template)
            (has "\\newcommand{\\ownerName}{{{{owner_name}}}}" template)
            (has "\\newcommand{\\R}[1]{#1}" template)
            (has "\\title{{{{title}}}}" template)
            (has "\\date{{{{date}}}}" template)
            (has "Version: & {{{version}}}" template)
            (has "Reviewer: & {{{reviewer}}}" template)
            (has "Made for: {{{made_for}}}" template)
            (has "{{{body}}}" template)
            (has "{{{packages}}}" template)
            (has "\\@ifpackageloaded" template)
            (false (search "Findings" template))
            ;; the note template: its fields as keywords
            (has "#+title: Site Survey" note)
            (has "#+template: survey" note)
            (has "redact:nil protect:nil" note)
            (has (format nil "# Refnumber, as REF-XXXX~%#+refnumber:~%") note)
            (has "#+owner_name: The Office" note)
            (has "#+date: %date%" note)
            (has "#+version: 0.1" note)
            (has (format nil "# Reviewer~%#+reviewer:~%") note)
            (has "#+made_for: The Office" note)
            ;; its text as Org
            (has "* Findings" note)
            (has "*bold*" note)
            (has "/italic/" note)
            (has "50% done.[fn:1]" note)
            (has "[fn:1] A note." note)
            (has "- First" note)
            (has "#+caption: Counts" note)
            (has (format nil "| Bird | Count |~%|-~%| Kea | 3 |") note)
            (has (format nil "[[file:~a]]" (tuatara.command:abbreviated-path (concatenate 'string media "logo.png"))) note)
            (has "[picture ../secret.png]" note)
            (has (format nil "** Scope~%:EXPORT:~%numbered: no~%:END:~%# Write the scope.") note)
            (has (format nil "* Conclusion~%# Write the conclusion.~%~%* Terms") note)
            (has "* Terms :appendix:" note)
            ;; the picture in its directory saved, the one outside it not; nothing beside the document
            (true (probe-file (concatenate 'string media "logo.png")))
            (is = 1 (length (tuatara.io:directory-entries media)))
            (is equal
                '("logo.png" "survey.tex")
                (sort (mapcar #'first (tuatara.io:directory-entries (namestring given))) #'string<))))
        ;; written over by none: a second import refused
        (fail (tuatara.defaults::latex-import source "survey" :tex tex))))))

(define-test (template-import latex-own-template)
  (with-test-directory (dir)
    (let* ((source (namestring (merge-pathnames "mine.tex" dir)))
           (tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "nt/" dir)))
           (tex (namestring (merge-pathnames "out/mine.tex" dir))))
      ;; a Tuatara template already: taken as it is, its places the fields
      (alexandria:write-string-into-file (format nil "\\documentclass{article}~%{{{packages}}}~%\\begin{document}~%Owner: {{{owner}}}~%{{{body}}}~%\\end{document}~%") source)
      (let ((note (alexandria:read-file-into-string (tuatara.defaults::latex-import source "mine" :tex tex))))
        (true (search (format nil "# Owner~%#+owner:~%") note))
        (false (search "#+packages" note))
        (is string= (alexandria:read-file-into-string source) (alexandria:read-file-into-string tex)))
      ;; groups within groups a hundred thousand deep: read in a moment, kept as written
      (alexandria:write-string-into-file (format nil "\\begin{document}~%\\section{Deep}~%~a~a~%\\end{document}~%"
                                                 (make-string 100000 :initial-element #\{)
                                                 (make-string 100000 :initial-element #\}))
                                         (merge-pathnames "deep.tex" dir))
      (true (tuatara.defaults::latex-import (namestring (merge-pathnames "deep.tex" dir)) "deep"
                                            :tex (namestring (merge-pathnames "out/deep.tex" dir))))
      ;; no document in it: refused, nothing made
      (alexandria:write-string-into-file "\\section{Only a part}" (merge-pathnames "part.tex" dir))
      (fail (tuatara.defaults::latex-import (namestring (merge-pathnames "part.tex" dir)) "part"
                                            :tex (namestring (merge-pathnames "out/part.tex" dir))))
      (false (probe-file (merge-pathnames "out/part.tex" dir))))))

(define-test (template-import placeholder-values)
  ;; what only shows where a value goes: the note template's keyword left empty
  (dolist (text '("REF-XXXX-20XX" "X X" "XXXX-XX-XX" "[Enter name]" "«Date»" "<Version>" "..." "___" ""))
    (true (tuatara.defaults::template-placeholder-p text) "~s" text))
  (dolist (text '("Request for data" "0.3" "XXL shirts" "Max" "The Office"))
    (false (tuatara.defaults::template-placeholder-p text) "~s" text)))

(define-test (template-import tagged-fields)
  (with-test-directory (dir)
    (let ((source (namestring (merge-pathnames "tagged.tex" dir)))
          (tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "nt/" dir))))
      ;; fields tagged before the import: each a keyword, named as tagged, a date's pattern kept
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\begin{document}~%Reference: {{{owner_ref}}}\\\\~%Due {{{due:date=d MMMM yyyy}}}~%\\section{Text}~%Words.~%\\end{document}~%")
       source)
      (let* ((tex (namestring (merge-pathnames "out/tagged.tex" dir)))
             (note (alexandria:read-file-into-string (tuatara.defaults::latex-import source "tagged" :tex tex))))
        (true (search (format nil "# Owner ref~%#+owner_ref:~%") note))
        (true (search (format nil "# Due, a date, as 2026-10-05; the document writes it d MMMM yyyy~%#+due: %date%") note))
        (true (search "* Text" note))
        (true (search "{{{due:date=d MMMM yyyy}}}" (alexandria:read-file-into-string tex)))))))

(define-test (template-import latex-outside-files)
  (with-test-directory (dir)
    (let ((source (namestring (merge-pathnames "outside.tex" dir)))
          (tex (namestring (merge-pathnames "out/outside.tex" dir)))
          (tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "nt/" dir))))
      ;; a file taken in from a home directory: a comment in the template made, and said
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\usepackage{graphicx}~%\\includegraphics{~~/x.png}~%\\begin{document}~%\\section{Text}~%Words.~%\\end{document}~%")
       source)
      (multiple-value-bind (made words) (tuatara.defaults::latex-import source "outside" :tex tex)
        (declare (ignore made))
        (let ((template (alexandria:read-file-into-string tex)))
          (true (search (format nil "~%%\\includegraphics{~~/x.png} (left out on import") template) "~a" template)
          (false (search (format nil "~%\\includegraphics{~~/x.png}") template)))
        (true (member "1 command taking in files outside it (~/..., /... or ../...) made comments" words
                      :test #'string=) "~s" words)))))

(define-test (template-import docx-made-template)
  (with-test-directory (dir)
    (let* ((source (write-docx-report (merge-pathnames "report.docm" dir)))
           (directory (namestring (merge-pathnames "pair/" dir)))
           (tex (namestring (merge-pathnames "pair.tex" dir)))
           (note-path (namestring (merge-pathnames "note.org" dir))))
      (multiple-value-bind (made words) (tuatara.defaults::docx-import source "pair"
                                                                       :directory directory
                                                                       :tex tex
                                                                       :note note-path)
        (is string= note-path made)
        (is string= "6 fields (issue_date, version, reviewer, title, made_for, plan_code)" (first words))
        (true (member "its macros left out" words :test #'string=))
        (true (member "its comments left out" words :test #'string=)))
      (let ((note (alexandria:read-file-into-string note-path))
            (document (alexandria:read-file-into-string (merge-pathnames "pair/word/document.xml" dir)))
            (design (alexandria:read-file-into-string (merge-pathnames "pair/tuatara.txt" dir)))
            (latex (alexandria:read-file-into-string tex)))
        (flet ((has (text in) (true (search text in) "~s in~%~a" text in)))
          ;; the template: its tracked changes accepted, no reference left to the comments left out
          (has "Kept words" document)
          (false (search "Struck words" document))
          (false (search "<w:ins" document))
          (false (search "commentReference" document))
          (false (search "commentRange" document))
          ;; the note: a keyword for each field, what kind of value, the text to write over
          (has "#+template: pair" note)
          (has "#+version: 0.3" note)
          (has (format nil "#+reviewer:~%") note)
          (false (search "#+reviewer: [Enter" note))
          (has (format nil "# Issue date, a date, as 2026-10-05; the document writes it d MMMM yyyy~%#+issue_date: %date%") note)
          (has "redact:nil protect:nil" note)
          (has "#+made_for: The Office" note)
          (has "* Findings" note)
          (has "1. First site" note)
          (has (format nil "#+caption: Counts~%| Both |") note)
          (false (search "Check" note))
          ;; the Word half: its cover kept, its fields places, its text {{{body}}}, the contents {{{contents}}}
          (has "{{{version}}}" document)
          (has "{{{issue_date}}}" document)
          (has "{{{contents}}}" document)
          (has "{{{body}}}" document)
          (false (search "Findings" document))
          (false (search "showingPlcHdr" document))
          (has "{{{plan_code}}}" (alexandria:read-file-into-string (merge-pathnames "pair/word/header1.xml" dir)))
          (false (probe-file (merge-pathnames "pair/word/vbaProject.bin" dir)))
          (false (probe-file (merge-pathnames "pair/word/comments.xml" dir)))
          (false (search "trackRevisions"
                         (alexandria:read-file-into-string (merge-pathnames "pair/word/settings.xml" dir))))
          (false (search "macroEnabled" (uiop:read-file-string (uiop:parse-native-namestring (namestring (merge-pathnames "pair/[Content_Types].xml" dir))))))
          (has "table style: BlueGrid" design)
          (has "numbers: 5" design)
          ;; the LaTeX half: its page, its places, its header
          (has "paperwidth=21.00cm" latex)
          (has "{{{body}}}" latex)
          (has "{{{version}}}" latex)
          (has "\\fancyhead[R]{Survey {{{plan_code}}} page \\thepage{}}" latex)
          ;; a date field's place in the LaTeX half keeps the document's pattern
          (has "{{{issue_date:date=d MMMM yyyy}}}" latex)))
      ;; written over by none: a second import refused
      (fail (tuatara.defaults::docx-import source "pair" :directory directory :tex tex :note note-path)))))

(defparameter *small-png*
  (coerce '(137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 0 1 0 0 0 1 8 2 0 0 0) '(vector (unsigned-byte 8)))
  "The octets a PNG picture of one pixel begins with.")

(define-test (template-import docx-note-and-pictures)
  (with-test-directory (dir)
    (let* ((w *docx-report-w*)
           (given (merge-pathnames "given/" dir))
           (templates (namestring (merge-pathnames "note-templates/" dir)))
           (source (namestring (merge-pathnames "form.docx" given)))
           (tuatara.defaults::*note-templates-directory* templates))
      (ensure-directories-exist given)
      (with-open-file (out source :direction :output :element-type '(unsigned-byte 8))
        (write-sequence (tuatara.defaults::zip-octets
                         `(("word/document.xml" . ,(format nil "<w:document ~a><w:body><w:p><w:r><w:t>Doc: {{{doc_ref}}}</w:t></w:r></w:p><w:p><w:pPr><w:pStyle w:val=\"Heading1\"/></w:pPr><w:r><w:t>Request</w:t></w:r></w:p><w:p><w:r><w:drawing><wp:inline><wp:docPr id=\"1\" name=\"Logo\"/><a:graphic><a:graphicData><a:blip r:embed=\"rId9\"/></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p></w:body></w:document>" w))
                           ("word/_rels/document.xml.rels" . "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId9\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/image\" Target=\"media/image1.png\"/></Relationships>")
                           ("word/media/image1.png" . ,*small-png*)))
                        out))
      ;; the note template in the note templates' directory, its picture beside it, linked by its whole path
      (let ((made (tuatara.defaults::docx-import source "form" :directory (namestring (merge-pathnames "form/" dir))
                                                               :tex (namestring (merge-pathnames "form.tex" dir))))
            (picture (concatenate 'string templates "form-media/image1.png")))
        (is string= (concatenate 'string templates "form.org") made)
        (true (probe-file picture))
        (true (search (format nil "[[file:~a]]" (tuatara.command:abbreviated-path picture))
                      (alexandria:read-file-into-string made)))
        (true (search "#+template: form" (alexandria:read-file-into-string made)))
        ;; a field tagged before the import a keyword of its own
        (true (search (format nil "# Doc ref~%#+doc_ref:~%") (alexandria:read-file-into-string made)))
        ;; nothing written beside the document given
        (is equal '("form.docx") (mapcar #'first (tuatara.io:directory-entries (namestring given))))
        ;; offered for each new note, and its picture taken into an export of a note kept anywhere (an untrusted
        ;; note's leaving out of the document given is the latex-export tests')
        (true (find "form" (tuatara.defaults::formatted-templates) :key #'first :test #'equal))
        (true (tuatara.defaults::org-export-file-allowed-p picture))))))

(defun wait-for-buffer (name &optional (tries 1000))
  "A turn waiting, without holding up the editor, until a buffer called NAME
is there or TRIES turns have gone."
  (lambda ()
    (unless (or (tuatara.buffer:find-buffer name) (<= tries 1))
      (sleep 0.01)
      (tuatara.frontend.fake:fake-queue-event (tuatara.command:editor-frontend tuatara.command:*editor*)
                                               (wait-for-buffer name (1- tries))))))

(define-test (template-import docx-made-by-command)
  (with-test-directory (dir)
    (let* ((source (namestring (write-docx-report (ensure-directories-exist (merge-pathnames "given/report.docx" dir)))))
           (templates (namestring (merge-pathnames "note-templates/" dir)))
           (fenced tuatara.defaults::*note-templates-directory*)
           (config (uiop:getenv "XDG_CONFIG_HOME")))
      ;; set, not bound: the import runs in a thread of its own
      (setf tuatara.defaults::*note-templates-directory* templates)
      (sb-posix:setenv "XDG_CONFIG_HOME" (namestring (merge-pathnames "config/" dir)) 1)
      (unwind-protect
        (multiple-value-bind (f editor)
            (run-keys (list (format nil
                                    "M-x e x p o r t - t e m p l a t e - f r o m - d o c x RET ~a C-j RET"
                                    (typed-keys source))
                            (wait-for-buffer "untitled"))
                      :width 120 :height 20)
          (declare (ignore f))
          (let ((note (tuatara.display:window-buffer (tuatara.command:editor-window editor))))
            ;; a new note begun from the note template, not yet saved anywhere
            (is string= "untitled" (tuatara.buffer:buffer-name note))
            (false (tuatara.buffer:buffer-file note))
            (true (search "#+template: report" (tuatara.buffer:buffer-string note)))
            (true (search "#+version: 0.3" (tuatara.buffer:buffer-string note)))
            (true (probe-file (concatenate 'string templates "report.org")))
            ;; nothing written beside the document given
            (is equal
                '("report.docx")
                (mapcar #'first (tuatara.io:directory-entries (namestring (merge-pathnames "given/" dir)))))
            (true (probe-file (merge-pathnames "config/tuatara/docx-templates/report/word/document.xml" dir)))))
        (setf tuatara.defaults::*note-templates-directory* fenced)
        (sb-posix:setenv "XDG_CONFIG_HOME" config 1)))))

(define-test (template-import docx-hostile-documents)
  (with-test-directory (dir)
    (let ((w *docx-report-w*))
      ;; parts named to land outside the template's directory: refused, nothing written anywhere
      (let ((path (namestring (merge-pathnames "slip.docx" dir))))
        (with-open-file (out path :direction :output :element-type '(unsigned-byte 8))
          (write-sequence (tuatara.defaults::zip-octets
                           `(("word/document.xml" . ,(format nil "<w:document ~a><w:body><w:p><w:r><w:t>Hi</w:t></w:r></w:p></w:body></w:document>" w))
                             ("../../escaped.txt" . "owned")
                             ("word/../../../escaped2.txt" . "owned")))
                          out))
        (fail (tuatara.defaults::docx-import path "slip" :directory (namestring (merge-pathnames "t/slip/" dir))
                                                         :tex (namestring (merge-pathnames "t/slip.tex" dir))
                                                         :note (namestring (merge-pathnames "slip.org" dir))))
        (false (probe-file (merge-pathnames "escaped.txt" dir)))
        (false (probe-file (merge-pathnames "t/" dir)))
        (false (probe-file (merge-pathnames "slip.org" dir))))
      ;; a directory's own entry, as zip -r makes them: nothing to refuse; a pictures' directory there already: refused
      (let ((path (namestring (merge-pathnames "directories.docx" dir))))
        (with-open-file (out path :direction :output :element-type '(unsigned-byte 8))
          (write-sequence (tuatara.defaults::zip-octets
                           `(("word/" . "")
                             ("word/document.xml" . ,(format nil "<w:document ~a><w:body><w:p><w:r><w:t>Hi</w:t></w:r></w:p></w:body></w:document>" w))))
                          out))
        (ensure-directories-exist (merge-pathnames "kept-media/" dir))
        (true (search "kept-media exists already"
                      (handler-case (progn (tuatara.defaults::docx-import path "kept" :directory (namestring (merge-pathnames "k/kept/" dir))
                                                                                       :tex (namestring (merge-pathnames "k/kept.tex" dir))
                                                                                       :note (namestring (merge-pathnames "kept.org" dir)))
                                           "")
                        (error (e) (princ-to-string e)))))
        (true (tuatara.defaults::docx-import path "directories"
                                             :directory (namestring (merge-pathnames "f/directories/" dir))
                                             :tex (namestring (merge-pathnames "f/directories.tex" dir))
                                             :note (namestring (merge-pathnames "directories.org" dir))))))))

(define-test (template-import docx-odd-bodies)
  ;; the importer on odd bodies: no body, one closing itself, an empty control
  (with-test-directory (dir)
    (flet ((imported (document)
             (let ((path (namestring (merge-pathnames "odd.docx" dir))))
               (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
                 (write-sequence (tuatara.defaults::zip-octets (list (cons "word/document.xml" document))) out))
               (let ((name (format nil "odd~d" (random 1000000))))
                 (tuatara.defaults::docx-import path name
                                                :directory (namestring (merge-pathnames (format nil "~a/" name) dir))
                                                          :tex (namestring (merge-pathnames (format nil "~a.tex" name) dir))
                                                          :note (namestring (merge-pathnames (format nil "~a.org" name) dir)))))))
      (fail (imported (format nil "<w:document ~a></w:document>" *docx-report-w*)))
      (true (imported (format nil "<w:document ~a><w:body/></w:document>" *docx-report-w*)))
      (true (imported (format nil "<w:document ~a><w:body><w:p><w:sdt><w:sdtPr><w:tag w:val=\"t\"/></w:sdtPr><w:sdtContent/></w:sdt></w:p><w:p><w:pPr><w:pStyle w:val=\"Heading1\"/></w:pPr><w:r><w:t>H</w:t></w:r></w:p></w:body></w:document>" *docx-report-w*))))))

(defun docx-sectioned-parts ()
  "The test report's parts, its text in sections: upright, then a table alone
on pages turned sideways, upright again, then an appendix sideways in two
columns with margins of its own, as Word writes sections."
  (let* ((w *docx-report-w*)
         (upright "<w:headerReference w:type=\"default\" r:id=\"rId4\"/><w:pgSz w:w=\"11906\" w:h=\"16838\"/><w:pgMar w:top=\"1440\" w:right=\"1440\" w:bottom=\"1440\" w:left=\"1440\" w:header=\"708\" w:footer=\"708\" w:gutter=\"0\"/><w:cols w:space=\"708\"/>")
         (sideways "<w:headerReference w:type=\"default\" r:id=\"rId4\"/><w:type w:val=\"nextPage\"/><w:pgSz w:w=\"16838\" w:h=\"11906\" w:orient=\"landscape\"/><w:pgMar w:top=\"1440\" w:right=\"1440\" w:bottom=\"1440\" w:left=\"1440\" w:header=\"708\" w:footer=\"708\" w:gutter=\"0\"/><w:cols w:space=\"708\"/>")
         (appendix "<w:headerReference w:type=\"default\" r:id=\"rId4\"/><w:type w:val=\"nextPage\"/><w:pgSz w:w=\"16838\" w:h=\"11906\" w:orient=\"landscape\"/><w:pgMar w:top=\"1134\" w:right=\"1134\" w:bottom=\"1134\" w:left=\"1134\" w:header=\"567\" w:footer=\"567\" w:gutter=\"0\"/><w:cols w:num=\"2\" w:space=\"567\"/>"))
    (flet ((p (text &key style) (format nil "<w:p>~@[<w:pPr><w:pStyle w:val=\"~a\"/></w:pPr>~]<w:r><w:t xml:space=\"preserve\">~a</w:t></w:r></w:p>" style text))
           (section-end (section) (format nil "<w:p><w:pPr><w:sectPr>~a</w:sectPr></w:pPr></w:p>" section)))
      (cons (cons "word/document.xml"
                  (concatenate 'string
                               (format nil "<w:document ~a><w:body>" w)
                               (p "Bird Survey" :style "Title")
                               (p "Findings" :style "Heading1") (p "Upright findings.")
                               (section-end upright)
                               "<w:tbl><w:tblPr><w:tblStyle w:val=\"BlueGrid\"/></w:tblPr><w:tr><w:tc><w:p><w:r><w:t>Wide</w:t></w:r></w:p></w:tc><w:tc><w:p><w:r><w:t>table</w:t></w:r></w:p></w:tc></w:tr></w:tbl>"
                               (section-end sideways)
                               (p "Discussion" :style "Heading1") (p "Upright again.")
                               (section-end upright)
                               (p "Appendix" :style "Heading1") (p "Notes run on in two columns.")
                               "<w:p><w:pPr><w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"7\"/></w:numPr></w:pPr><w:r><w:t>One</w:t></w:r></w:p>"
                               "<w:p><w:pPr><w:numPr><w:ilvl w:val=\"0\"/><w:numId w:val=\"7\"/></w:numPr></w:pPr><w:r><w:t>Two</w:t></w:r></w:p>"
                               (format nil "<w:sectPr>~a</w:sectPr></w:body></w:document>" appendix)))
            (remove "word/document.xml" (docx-report-parts) :key #'car :test #'string=)))))

(define-test (template-import docx-sections-kept)
  (with-test-directory (dir)
    (let ((source (namestring (merge-pathnames "sections.docx" dir)))
          (note-path (namestring (merge-pathnames "sections.org" dir))))
      (with-open-file (out source :direction :output :element-type '(unsigned-byte 8))
        (write-sequence (tuatara.defaults::zip-octets (docx-sectioned-parts)) out))
      (multiple-value-bind (made words)
          (tuatara.defaults::docx-import source "sect" :directory (namestring (merge-pathnames "sect/" dir))
                                                       :tex (namestring (merge-pathnames "sect.tex" dir))
                                                       :note note-path)
        (declare (ignore made))
        (let ((note (alexandria:read-file-into-string note-path)))
          (flet ((has (text) (true (search text note) "~s in~%~a" text note)))
            ;; the table alone sideways: its own drawer; the appendix: on its heading, all under it, sideways in two
            ;; columns
            (has (format nil ":EXPORT:~%page: landscape~%:END:~%|"))
            (has (format nil "* Appendix~%:EXPORT:~%page: landscape~%columns: 2~%:END:~%"))
            ;; the upright sections as they are, the drawers hidden from Org's own exports, the list whole
            (false (search (format nil "* Discussion~%:EXPORT:") note))
            (has "d:(not \"EXPORT\" \"LOGBOOK\")")
            (is = 2 (count-matches ":EXPORT:" note))
            (false (search "TUATARA-PAGE" note))))
        ;; said: what was kept, and that the appendix's own margins were not
        (true (find-if (lambda (w) (search "2 later sections on pages turned sideways" w)) words) "~s" words)
        (true (find-if (lambda (w) (search "own paper size or margins are not kept" w)) words)))
      ;; written again: Word's sections turned as they were, the PDF's pages too
      (let* ((note (cl-ppcre:regex-replace "#\\+template: sect"
                                           (alexandria:read-file-into-string note-path) "#+template: ./sect"))
             (all (docx-text (tuatara.defaults::org-docx-document note :file note-path)))
             (orients (let ((o '()))
                        (cl-ppcre:do-register-groups (attrs) ("<w:sectPr>.*?<w:pgSz([^>]*)/>" all)
                          (push (if (search "landscape" attrs) :sideways :upright) o))
                        (nreverse o))))
        ;; upright; the table; upright; the appendix's heading, its two columns, and the end balancing them
        (is equal '(:upright :sideways :upright :sideways :sideways :sideways) orients "~s" orients)
        ;; no upright section left empty after the appendix: the document's last is the appendix's own
        (true (search "w:orient=\"landscape\"" all :start2 (search "<w:sectPr>" all :from-end t))))
      (let ((latex (org-latex-of
                    (cl-ppcre:regex-replace "#\\+template: sect"
                                            (alexandria:read-file-into-string note-path) "#+template: ./sect")
                    :file note-path :enhanced t)))
        (is = 2 (count-matches "\\begin{tuataralandscape}" latex))
        (is = 2 (count-matches "\\end{tuataralandscape}" latex))))))

(define-test (template-import docx-fetched-from-elsewhere)
  (with-test-directory (dir)
    (let ((source (namestring (merge-pathnames "fetching.docx" dir)))
          (w *docx-report-w*))
      ;; a picture shown from a web address: named in what is said; a link clicked on is not
      (with-open-file (out source :direction :output :element-type '(unsigned-byte 8))
        (write-sequence (tuatara.defaults::zip-octets
                         `(("word/document.xml" . ,(format nil "<w:document ~a><w:body><w:p><w:r><w:t>Hi</w:t></w:r></w:p></w:body></w:document>" w))
                           ("word/_rels/document.xml.rels" . "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId9\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/image\" Target=\"http://example.com/seen.png\" TargetMode=\"External\"/><Relationship Id=\"rId10\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/hyperlink\" Target=\"http://example.com/clicked\" TargetMode=\"External\"/></Relationships>")))
                        out))
      (multiple-value-bind (made words)
          (tuatara.defaults::docx-import source "fetching" :directory (namestring (merge-pathnames "t/fetching/" dir))
                                                           :tex (namestring (merge-pathnames "t/fetching.tex" dir))
                                                           :note (namestring (merge-pathnames "fetching.org" dir)))
        (declare (ignore made))
        (let ((said (find-if (lambda (s) (search "fetches from elsewhere" s)) words)))
          (true (and said (search "http://example.com/seen.png" said)) "~s" words)
          (false (and said (search "clicked" said))))))))

(define-test (template-import docx-words-never-latex)
  ;; what a Word document says, its font's name and its header's words, never becomes LaTeX in the template
  (is string=
      "{{{title}}} \\textbackslash{}thing"
      (tuatara.defaults::docx-import-latex-text "<w:p><w:r><w:t>{{{title}}} \\thing</w:t></w:r></w:p>"))
  (let ((text (tuatara.defaults::docx-import-latex-text "<w:p><w:r><w:t>{{{x \\input{/etc/passwd} }}}</w:t></w:r></w:p>")))
    (false (search "\\input" text))
    (true (search "\\textbackslash{}input" text)))
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "font.docx" dir)))
          (tex (namestring (merge-pathnames "font.tex" dir))))
      (with-open-file (out path :direction :output :element-type '(unsigned-byte 8))
        (write-sequence (tuatara.defaults::zip-octets
                         `(("word/document.xml" . ,(format nil "<w:document ~a><w:body><w:p><w:r><w:t>Hi</w:t></w:r></w:p></w:body></w:document>" *docx-report-w*))
                           ("word/styles.xml" . ,(format nil "<w:styles ~a><w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii=\"No Such Font&#10;\\input{/etc/passwd}\"/></w:rPr></w:rPrDefault></w:docDefaults></w:styles>" *docx-report-w*))))
                        out))
      (true (tuatara.defaults::docx-import path "font" :directory (namestring (merge-pathnames "font/" dir)) :tex tex
                                                       :note (namestring (merge-pathnames "font.org" dir))))
      (let ((latex (alexandria:read-file-into-string tex)))
        (false (search "\\input{/etc/passwd}" latex))
        (false (cl-ppcre:scan "(?m)^\\\\input" latex))))))

(define-test (template-import picture-names-kept-apart)
  ;; two pictures of one name from two directories of a document: each saved under a name of its own
  (let ((pictures (tuatara.defaults::make-import-pictures)))
    (flet ((name (source)
             (tuatara.defaults::import-picture-file source "m" (tuatara.io:native-file-name source) pictures)))
      (is string= "m/a.png" (name "word/media/a.png"))
      (is string= "m/a (2).png" (name "word/x/a.png"))
      (is string= "m/a.png" (name "word/media/a.png"))
      (is string= "m/a (3).png" (name "word/y/a (3).png"))
      (is string= "m/a (4).png" (name "word/z/a.png"))
      (is equal '("word/z/a.png" . "m/a (4).png") (first (tuatara.defaults::import-pictures-saved pictures)))
      (is = 4 (length (tuatara.defaults::import-pictures-saved pictures)))))
  ;; many of one name in time with their number
  (let ((pictures (tuatara.defaults::make-import-pictures)))
    (true (< (nth-value 1 (measuring (dotimes (i 20000)
                                       (tuatara.defaults::import-picture-file (format nil "d~d/a.png" i) "m" "a.png"
                                                                              pictures))))
             2))))

(define-test (template-import latex-outside-files-every-form)
  ;; files above the document's directory, named without braces, read by \openin or tested for: each made a comment
  (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import))
        (outside '("\\input{../../.ssh/x}" "\\input /etc/passwd" "\\input/etc/passwd" "\\openin\\x=/etc/passwd"
                   "\\IfFileExists{/etc/passwd}" "\\includegraphics{\"~/x\"}" "\\import{sec/}{../../f}"
                   "\\includegraphics[width=2cm]{figs/../../x.png}"
                   "\\input[a][b]{ \"../x\"}" "\\openin3 = ../x" "\\import{../a}" "\\input*a/../../x"))
        (inside '("\\input{chapter}" "\\includegraphics[width=0.5\\textwidth]{figs/a.png}" "\\input{a}~\\cite{b}" "\\include{a/b}")))
    (let ((template (tuatara.defaults::latex-import-without-outside-files (format nil "~{~a~%~}"
                                                                                  (append outside inside)))))
      (dolist (line outside)
        (true (search (format nil "%~a (left out on import" line) template) "~a in~%~a" line template))
      (dolist (line inside)
        (true (search (format nil "~%~a~%" line) template) "~a in~%~a" line template)))))

(define-test (template-import template-name-whole)
  ;; a template's name ends where it ends: a line end after it is no part of a name
  (true (tuatara.export::template-name-p "kea-report_2"))
  (false (tuatara.export::template-name-p (format nil "kea~%")))
  (false (tuatara.export::template-name-p "-kea")))

(defun write-docx-parts (path parts)
  "Write PARTS, each (NAME . TEXT), as a Word document or an OpenDocument text at PATH; return PATH as a string."
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence (tuatara.defaults::zip-octets parts) out))
  (namestring path))

(defun import-docx-into (dir source name)
  "Import the Word document SOURCE as the template NAME, its files under DIR; its note template's path and what is
said of it."
  (tuatara.defaults::docx-import source name
                                 :directory (namestring (merge-pathnames (format nil "t/~a/" name) dir))
                                 :tex (namestring (merge-pathnames (format nil "t/~a.tex" name) dir))
                                 :note (namestring (merge-pathnames (format nil "~a.org" name) dir))))

(define-test (template-import docx-fields-in-linear-time)
  ;; field openers with no closer, and complex fields with no end, cost each part of the text once
  (flet ((seconds (count)
           (let ((xml (format nil "<w:body><w:p>~{~a~}</w:p></w:body>"
                              (make-list count :initial-element "<w:fldSimple w:instr=\"MERGEFIELD a\"><w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:t>x</w:t></w:r>"))))
             (max 1/1000 (least-seconds (lambda ()
                                          (let ((tuatara.defaults::*template-import*
                                                  (tuatara.defaults::make-template-import)))
                                            (tuatara.defaults::docx-import-form-fields xml))))))))
    (let ((small (seconds 1000)) (large (seconds 8000)))
      (true (< (/ large small) 24) "~,3fs for 1,000 openers, ~,3fs for 8,000" small large))))

(define-test (template-import docx-nested-controls-refused)
  ;; controls nested past the limit are refused, never followed down
  (with-test-directory (dir)
    (let* ((depth 100)
           (source (write-docx-parts
                    (merge-pathnames "nested.docx" dir)
                    `(("word/document.xml"
                       . ,(format nil "<w:document ~a><w:body>~a<w:p><w:r><w:t>Hi</w:t></w:r></w:p>~a</w:body></w:document>"
                                  *docx-report-w*
                                  (apply #'concatenate 'string (make-list depth :initial-element "<w:sdt><w:sdtContent>"))
                                  (apply #'concatenate 'string (make-list depth :initial-element "</w:sdtContent></w:sdt>"))))))))
      (true (search "nests content controls"
                    (handler-case (progn (import-docx-into dir source "nested") "")
                      (error (e) (princ-to-string e)))))
      (false (probe-file (merge-pathnames "t/" dir))))))

(define-test (template-import docx-failed-import-leaves-nothing)
  ;; a write that fails after others leaves nothing behind, and the import can be tried again
  (with-test-directory (dir)
    (let ((source (write-docx-parts
                   (merge-pathnames "plain.docx" dir)
                   `(("word/document.xml"
                      . ,(format nil "<w:document ~a><w:body><w:p><w:r><w:t>Hi</w:t></w:r></w:p></w:body></w:document>"
                                 *docx-report-w*)))))
          (directory (namestring (merge-pathnames "t/plain/" dir)))
          (tex (namestring (merge-pathnames "t/plain.tex" dir))))
      (alexandria:write-string-into-file "a file" (merge-pathnames "blocked" dir))
      (fail (tuatara.defaults::docx-import source "plain" :directory directory :tex tex
                                                          :note (namestring (merge-pathnames "blocked/plain.org" dir))))
      (false (probe-file directory))
      (false (probe-file tex))
      (true (tuatara.defaults::docx-import source "plain" :directory directory :tex tex
                                                          :note (namestring (merge-pathnames "plain.org" dir)))))))

(define-test (template-import docx-active-content-left-out)
  ;; a document's own design file never replaces the template's; fields that run or fetch, embedded objects and
  ;; mail merge never reach the template
  (with-test-directory (dir)
    (let* ((source (write-docx-parts
                    (merge-pathnames "active.docx" dir)
                    `(("word/document.xml"
                       . ,(format nil "<w:document ~a><w:body><w:p><w:r><w:t>Hi</w:t></w:r><w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText> DDEAUTO cmd \"/c calc\" </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>shown</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r><w:fldSimple w:instr=\" LINK Excel.Sheet x.xlsx \"><w:r><w:t>linked</w:t></w:r></w:fldSimple><w:r><w:object><o:OLEObject r:id=\"rId7\"/></w:object></w:r></w:p></w:body></w:document>"
                                  *docx-report-w*))
                      ("word/_rels/document.xml.rels"
                       . "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId7\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/oleObject\" Target=\"embeddings/oleObject1.bin\"/></Relationships>")
                      ("word/embeddings/oleObject1.bin" . "an object")
                      ("word/settings.xml"
                       . ,(format nil "<w:settings ~a><w:mailMerge><w:dataSource r:id=\"rId1\"/></w:mailMerge></w:settings>" *docx-report-w*))
                      ("tuatara.txt" . "numbers: 1\"/><w:evil/><x y=\"")))))
      (multiple-value-bind (made words) (import-docx-into dir source "active")
        (declare (ignore made))
        (flet ((part (name) (alexandria:read-file-into-string (merge-pathnames (format nil "t/active/~a" name) dir))))
          (let ((document (part "word/document.xml")))
            (false (search "DDEAUTO" document))
            (false (search "LINK" document))
            (false (search "w:object" document))
            (true (search "shown" document))
            (true (search "linked" document)))
          (false (search "embeddings" (part "word/_rels/document.xml.rels")))
          (false (probe-file (merge-pathnames "t/active/word/embeddings/oleObject1.bin" dir)))
          (false (search "mailMerge" (part "word/settings.xml")))
          (false (search "evil" (part "tuatara.txt")))
          (true (find-if (lambda (w) (search "DDEAUTO fields kept as their text" w)) words) "~s" words))))))

(define-test (template-import latex-unclosed-brackets-in-linear-time)
  ;; brackets that never close cost each part of the text once, however many of them there are
  (flet ((seconds (count)
           (let ((text (apply #'concatenate 'string (make-list count :initial-element "\\a[\\b{"))))
             (max 1/1000 (least-seconds
                          (lambda ()
                            (let ((tuatara.defaults::*latex-group-ends* nil))
                              (loop for i below (length text)
                                    when (find (char text i) "[{")
                                      do (tuatara.defaults::latex-group-end text i)))))))))
    (let ((small (seconds 2000)) (large (seconds 16000)))
      (true (< (/ large small) 24) "~,3fs for 2,000 commands, ~,3fs for 16,000" small large))))

(define-test (template-import latex-names-and-source-stay-text)
  ;; a picture's name ending the link, and raw LaTeX lines reading as Org, never become the note's structure
  (with-test-directory (dir)
    (let ((source (namestring (merge-pathnames "raw.tex" dir)))
          (tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "nt/" dir))))
      (alexandria:write-string-into-file "not really a picture" (merge-pathnames "a]]b.png" dir))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\begin{document}~%\\section{Text}~%\\includegraphics{a]]b.png}~%\\begin{equation}~%#+include: \"/etc/passwd\"~%* x~%\\end{equation}~%\\end{document}~%")
       source)
      (let ((note (alexandria:read-file-into-string
                   (tuatara.defaults::latex-import source "raw" :tex (namestring (merge-pathnames "out/raw.tex" dir))))))
        (false (search "[[file:" note) "~a" note)
        (false (cl-ppcre:scan "(?m)^(#\\+include|\\* x)" note) "~a" note)))))

(define-test (template-import docx-complex-fields-made-places)
  ;; a merge field written as a complex field, its instruction in w:instrText, is made a place
  (let* ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import))
         (xml (tuatara.defaults::docx-import-form-fields
               "<w:p><w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText xml:space=\"preserve\"> MERGEFIELD Client </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>«Client»</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:p>")))
    (true (search "{{{client}}}" xml) "~a" xml)
    (false (search "fldChar" xml) "~a" xml)))

(define-test (template-import docx-section-marks-in-linear-time)
  ;; a long section of pages turned sideways, full of headings, is marked in time in step with its length
  (let ((tuatara.defaults::*office-reading* (tuatara.defaults::docx-reading-of
                                             "s.docx" (tuatara.defaults::zip-octets '(("word/document.xml" . "<w:document/>")))))
        (sideways "<w:sectPr><w:pgSz w:w=\"16838\" w:h=\"11906\" w:orient=\"landscape\"/></w:sectPr>")
        (upright "<w:sectPr><w:pgSz w:w=\"11906\" w:h=\"16838\"/></w:sectPr>"))
    (flet ((seconds (count)
             (let ((tops (loop for i below count
                               collect (if (evenp i)
                                           "<w:p><w:pPr><w:outlineLvl w:val=\"1\"/></w:pPr><w:r><w:t>Head</w:t></w:r></w:p>"
                                           "<w:p><w:r><w:t>Words</w:t></w:r></w:p>"))))
               (max 1/1000 (least-seconds
                            (lambda ()
                              (tuatara.defaults::docx-import-section-marks
                               tops (make-list count :initial-element sideways) upright)))))))
      (let ((small (seconds 500)) (large (seconds 4000)))
        (true (< (/ large small) 24) "~,3fs for 500 elements, ~,3fs for 4,000" small large)))))

(define-test (template-import latex-file-name-on-one-line)
  ;; the name of the document a template is made from, a line end in it, stays on the template's comment line
  (with-test-directory (dir)
    (let* ((source (namestring (merge-pathnames (format nil "sur~%vey.tex") dir)))
           (tex (namestring (merge-pathnames "lines-template.tex" dir)))
           (tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "note-templates/" dir))))
      (alexandria:write-string-into-file *survey-latex* source)
      (tuatara.defaults::latex-import source "lines" :tex tex)
      (let ((template (alexandria:read-file-into-string tex)))
        (false (search (format nil "~%vey.tex") template) "~a" (subseq template 0 200))))))

;; an import writes the names it makes, never through a symbolic link put at one: what the link led to is
;; left as it was, and nothing is made where a link to no file led
(define-test (template-import import-never-through-a-link)
  (with-test-directory (dir)
    (let ((elsewhere (namestring (put-file (merge-pathnames "elsewhere.txt" dir) "mine")))
          (gone (namestring (merge-pathnames "gone.txt" dir)))
          (link (namestring (merge-pathnames "made/report.tex" dir)))
          (dangling (namestring (merge-pathnames "made/notes.org" dir))))
      (ensure-directories-exist link)
      (sb-posix:symlink elsewhere link)
      (sb-posix:symlink gone dangling)
      (tuatara.defaults::template-import-write link "the template")
      (tuatara.defaults::template-import-write dangling "the note")
      (is string= "mine" (file-text elsewhere))
      (false (probe-file gone))
      (is eq :regular (tuatara.io:path-kind link :follow nil))
      (is string= "the note" (file-text dangling)))))

(define-test (template-import outside-document-not-read)
  ;; a document from outside is refused before its template's name is asked, nothing of it read
  (with-test-directory (dir)
    (let* ((document (put-file (namestring (merge-pathnames "survey.tex" dir)) *survey-latex*))
           (tuatara-user:*untrusted-directories* (list (namestring dir)))
           (buffer (tuatara.buffer:make-buffer "template import of a test"))
           (asked 0) (read nil))
      (unwind-protect
           (with-messages-said (said)
             (with-functions-replaced ((tuatara.command:read-string (lambda (&rest arguments)
                                                                      (declare (ignore arguments))
                                                                      (incf asked)
                                                                      "survey")))
               (tuatara.command:with-buffer-current (buffer)
                 (tuatara.export::start-template-import (tuatara.io:native document)
                                                        (lambda (path name)
                                                          (declare (ignore path name))
                                                          (setf read t)
                                                          (values nil nil)))))
             (sleep 0.2)
             (is = 0 asked)
             (false read)
             (true (search "survey.tex is not made a template" (said)) "~a" (said)))
        (tuatara.buffer:kill-buffer buffer)))))

(define-test (template-import marked-document-not-read)
  ;; no command makes a template of a document marked as come from outside, wherever it is
  (with-test-directory (dir)
    (let ((buffer (tuatara.buffer:make-buffer "template import of a test")) (asked 0))
      (unwind-protect
           (tuatara.command:with-buffer-current (buffer)
             (loop for (command type) in '((tuatara.export::export-template-from-docx "docx")
                                           (tuatara.export::export-template-from-odt "odt")
                                           (tuatara.export::export-template-from-latex "tex"))
                   for path = (tuatara.io:native
                               (put-file (merge-pathnames (concatenate 'string "survey." type) dir) *survey-latex*))
                   do (tuatara.defaults::mark-from-outside path "/elsewhere/survey")
                      (with-messages-said (said)
                        (with-functions-replaced ((tuatara.defaults::read-native-path
                                                   (lambda (&rest arguments) (declare (ignore arguments)) path))
                                                  (tuatara.command:read-string
                                                   (lambda (&rest arguments)
                                                     (declare (ignore arguments))
                                                     (incf asked)
                                                     "")))
                          (funcall command))
                        (true (search "is not made a template" (said)) "~a" (said)))))
        (tuatara.buffer:kill-buffer buffer))
      (is = 0 asked))))

(define-test (template-import docx-header-in-another-case-and-even-page)
  ;; a header whose relation names its part in another case is read; the one of even pages is not the default's
  (with-test-directory (dir)
    (let ((path (namestring (merge-pathnames "cases.docx" dir)))
          (tex (namestring (merge-pathnames "cases.tex" dir))))
      (with-open-file (out path :direction :output :element-type '(unsigned-byte 8))
        (write-sequence
         (tuatara.defaults::zip-octets
          (append
           (mapcar (lambda (part)
                     (cond ((string= (car part) "word/_rels/document.xml.rels")
                            (cons (car part)
                                  (cl-ppcre:regex-replace
                                   "</Relationships>"
                                   (cl-ppcre:regex-replace "Target=\"header1.xml\"" (cdr part) "Target=\"Header1.xml\"")
                                   "<Relationship Id=\"rId8\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/header\" Target=\"header2.xml\"/></Relationships>")))
                           ((string= (car part) "word/document.xml")
                            (cons (car part)
                                  (cl-ppcre:regex-replace "<w:headerReference w:type=\"default\" r:id=\"rId4\"/>" (cdr part)
                                                          "<w:headerReference w:type=\"default\" r:id=\"rId4\"/><w:headerReference w:type=\"even\" r:id=\"rId8\"/>")))
                           (t part)))
                   (docx-report-parts))
           (list (cons "word/header2.xml"
                       (format nil "<w:hdr ~a><w:p><w:r><w:t>Even words</w:t></w:r></w:p></w:hdr>" *docx-report-w*)))))
         out))
      (let ((tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "nt/" dir))))
        (tuatara.defaults::docx-import path "cases" :directory (namestring (merge-pathnames "cases/" dir))
                                                    :tex tex :note (namestring (merge-pathnames "note.org" dir))))
      (let ((latex (alexandria:read-file-into-string tex)))
        (true (search "\\fancyhead[R]{Survey" latex))
        (false (search "Even words" latex))))))

(defun latex-note-of (latex)
  "LATEX, the inside of a LaTeX document, as the text of an Org note."
  (let* ((tuatara.defaults::*latex-org-source* latex)
         (tuatara.defaults::*latex-org-text* (tuatara.defaults::latex-blank-comments latex))
         (tuatara.defaults::*latex-group-ends* nil)
         (tuatara.defaults::*latex-org-levels* '("section" "subsection"))
         (tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
    (tuatara.defaults::latex-org-note-text 0 (length latex))))

(define-test (template-import latex-words-after-a-command-kept)
  ;; a command left out of the note takes its own groups with it and no more
  (loop for (latex note) in '(("\\noindent {Important words} after" "Important words after")
                              ("\\large{\\textbf{Title}} x" "*Title* x")
                              ("{\\bfseries {Bold name} rest}" "Bold name rest")
                              ("\\noindent [1] First" "[1] First")
                              ("\\centering{Word}" "Word")
                              ("\\label{sec:a}{Kept} b" "Kept b")
                              ("a \\setlength{\\parskip}{1pt}{Kept}" "a Kept")
                              ("a \\addcontentsline{toc}{section}{Left out} b" "a b")
                              ("a \\vspace*{2pt} b \\color[rgb]{1,0,0} c" "a b c")
                              ("a \\linebreak[4] b" "a b"))
        do (is string= note (cl-ppcre:regex-replace-all " +" (latex-note-of latex) " "))))

(define-test (template-import latex-environments-own-groups-left-out)
  (loop for (latex note) in '(("\\begin{figure}[ht]
Words
\\end{figure}" "Words")
                              ("\\begin{minipage}[t]{0.5\\textwidth}Hi\\end{minipage}" "Hi")
                              ("\\begin{multicols}{2}Hi\\end{multicols}" "Hi")
                              ("\\begin{wrapfigure}{r}{0.5\\textwidth}Hi\\end{wrapfigure}" "Hi")
                              ("\\begin{center}{Hi} [there]\\end{center}" "Hi [there]")
                              ("\\begin{lstlisting}[language=C, caption=x]
int x;
\\end{lstlisting}" "#+begin_src c
int x;
#+end_src")
                              ("\\begin{lstlisting}[numbers=left]
int x;
\\end{lstlisting}" "#+begin_example
int x;
#+end_example")
                              ("\\begin{minted}[linenos]{python}
x = 1
\\end{minted}" "#+begin_src python
x = 1
#+end_src")
                              ("\\begin{verbatim*}
a \\b {c}
\\end{verbatim*}" "#+begin_example
a \\b {c}
#+end_example")
                              ("\\begin{tabular}[t]{ll}
a & b \\\\ \\cmidrule(lr){1-2}
c & d
\\end{tabular}" "| a | b |
|-
| c | d |"))
        do (is string= note (latex-note-of latex))))

(define-test (template-import latex-renewed-commands-are-no-fields)
  ;; \renewcommand sets what LaTeX has already: the template keeps it, and only new commands are asked for
  (with-test-directory (dir)
    (let ((source (namestring (merge-pathnames "renewed.tex" dir)))
          (tex (namestring (merge-pathnames "out/renewed.tex" dir)))
          (tuatara.defaults::*note-templates-directory* (namestring (merge-pathnames "nt/" dir))))
      (alexandria:write-string-into-file
       (format nil "\\documentclass{article}~%\\renewcommand{\\arraystretch}{1.3}~%\\newcommand{\\refnumber}{REF-1}~%~
                    \\title{T}~%\\begin{document}~%\\maketitle~%\\section{One}~%Words \\refnumber~%\\end{document}~%")
       source)
      (let ((note (alexandria:read-file-into-string (tuatara.defaults::latex-import source "renewed" :tex tex)))
            (template (alexandria:read-file-into-string tex)))
        (true (search "\\renewcommand{\\arraystretch}{1.3}" template) "~a" template)
        (false (search "arraystretch" note) "~a" note)
        (true (search "REF-1" note) "~a" note)))))

(define-test (template-import docx-control-around-a-marked-word)
  ;; a spelling mark (w:proofErr) in a control within a line is no paragraph
  (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
    (is string= "<w:p><w:sdt><w:sdtPr><w:alias w:val=\"Name\"/></w:sdtPr><w:sdtContent><w:r><w:t>{{{name_field}}}</w:t></w:r></w:sdtContent></w:sdt></w:p>"
        (tuatara.defaults::docx-import-controls
         "<w:p><w:sdt><w:sdtPr><w:alias w:val=\"Name\"/></w:sdtPr><w:sdtContent><w:proofErr w:type=\"spellStart\"/><w:r><w:t>Bob</w:t></w:r></w:sdtContent></w:sdt></w:p>"))))

(defun docx-relations (&rest relations)
  "The XML of RELATIONS, each (ID TYPE TARGET) or with :OUTSIDE after it, TYPE's last word alone or whole."
  (format nil "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">~{~a~}</Relationships>"
          (loop for (id type target outside) in relations
                collect (format nil "<Relationship Id=\"~a\" Type=\"~:[http://schemas.openxmlformats.org/officeDocument/2006/relationships/~;~]~a\" Target=\"~a\"~:[~; TargetMode=\"External\"~]/>"
                                id (search "://" type) type target outside))))

(defun docx-of (path front relations &rest parts)
  "Write at PATH a Word document of a first page with FRONT, a heading and a line, with RELATIONS (DOCX-RELATIONS) and
PARTS, each (NAME . CONTENTS); return PATH as a string."
  (write-docx-parts
   path
   (append `(("word/document.xml"
              . ,(format nil "<w:document ~a xmlns:v=\"urn:schemas-microsoft-com:vml\"><w:body><w:p><w:r><w:t>Cover</w:t></w:r></w:p>~a<w:p><w:pPr><w:pStyle w:val=\"Heading1\"/></w:pPr><w:r><w:t>Findings</w:t></w:r></w:p><w:p><w:r><w:t>Text</w:t></w:r></w:p></w:body></w:document>"
                         *docx-report-w* front))
             ("word/_rels/document.xml.rels" . ,(apply #'docx-relations relations)))
           parts)))

(define-test (template-import docx-relations-left-out-however-named)
  ;; a left out part is told from the part's directory or the root; an address on the web is none, and a file's goes
  (with-test-directory (dir)
    (import-docx-into dir (docx-of (merge-pathnames "r.docx" dir) ""
                                   '(("a" "comments" "/word/comments.xml") ("b" "comments" "comments.xml")
                                     ("c" "customXml" "../customXml/item1.xml") ("d" "x" "../docProps/app.xml")
                                     ("e" "hyperlink" "people/x" t) ("h" "hyperlink" "https://x.example/" t)
                                     ("f" "styles" "styles.xml") ("g" "image" "NULL"))
                                   '("word/comments.xml" . "<w:comments/>") '("customXml/item1.xml" . "<x/>")
                                   '("docProps/app.xml" . "<x/>") '("word/styles.xml" . "<w:styles/>"))
                      "r")
    (let ((relations (tuatara.io:file-text (format nil "~at/r/word/_rels/document.xml.rels" (namestring dir)))))
      (is equal '("h" "f")
          (mapcar (lambda (match) (subseq match 4)) (cl-ppcre:all-matches-as-strings "Id=\"." relations))
          "~a" relations))))

(define-test (template-import docx-facts-of-its-writer-left-out)
  ;; who made the document, for whom, and a picture of its first page never reach the template
  (with-test-directory (dir)
    (let* ((source (write-docx-parts
                    (merge-pathnames "facts.docx" dir)
                    (append
                     (remove "_rels/.rels" (remove "[Content_Types].xml" (docx-report-parts) :key #'car :test #'string=)
                             :key #'car :test #'string=)
                     '(("[Content_Types].xml" . "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"xml\" ContentType=\"application/xml\"/><Override PartName=\"/docProps/app.xml\" ContentType=\"application/vnd.openxmlformats-officedocument.extended-properties+xml\"/><Override PartName=\"/customXml/itemProps1.xml\" ContentType=\"application/x\"/></Types>")
                       ("_rels/.rels" . "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" Target=\"word/document.xml\"/><Relationship Id=\"rId3\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/extended-properties\" Target=\"docProps/app.xml\"/><Relationship Id=\"rId4\" Type=\"http://schemas.openxmlformats.org/package/2006/relationships/metadata/thumbnail\" Target=\"docProps/thumbnail.jpeg\"/></Relationships>")
                       ("docProps/app.xml" . "<Properties><Company>Raglan Surveys</Company></Properties>")
                       ("docProps/custom.xml" . "<Properties><property name=\"Client\">Otago</property></Properties>")
                       ("docProps/thumbnail.jpeg" . "a picture")
                       ("customXml/item1.xml" . "<data>Otago</data>")
                       ("customXml/itemProps1.xml" . "<item/>")))))
           (words (nth-value 1 (import-docx-into dir source "facts"))))
      (flet ((there-p (name) (probe-file (merge-pathnames (format nil "t/facts/~a" name) dir)))
             (part (name) (tuatara.io:file-text (format nil "~at/facts/~a" (namestring dir) name))))
        (dolist (name '("docProps/app.xml" "docProps/custom.xml" "docProps/thumbnail.jpeg" "customXml/item1.xml"
                        "customXml/itemProps1.xml"))
          (false (there-p name) "~a" name))
        (false (search "Bird Survey" (part "docProps/core.xml")))
        (false (search "docProps/app.xml" (part "[Content_Types].xml")))
        (false (search "customXml" (part "[Content_Types].xml")))
        (let ((relations (part "_rels/.rels")))
          (true (search "word/document.xml" relations))
          (false (search "docProps" relations) "~a" relations))
        (true (find-if (lambda (w) (search "its properties, the picture" w)) words) "~s" words)))))

(defun docx-with-pictures (path &rest parts)
  "Write at PATH a Word document whose first page and text show good.png and bad.png, bad.png PostScript, with
PARTS besides, each (NAME . CONTENTS); return PATH as a string."
  (flet ((drawing (id &optional (more ""))
           (format nil "<w:p><w:r><w:t>~a:</w:t></w:r><w:r><w:drawing><a:blip r:embed=\"~:*~a\">~a</a:blip></w:drawing></w:r></w:p>"
                   id more)))
    (write-docx-parts
     path
     (append
      `(("word/document.xml"
         . ,(format nil "<w:document ~a><w:body>~a~a<w:p><w:pPr><w:pStyle w:val=\"Heading1\"/></w:pPr><w:r><w:t>Findings</w:t></w:r></w:p>~a~a</w:body></w:document>"
                    *docx-report-w*
                    (drawing "good" "<a:extLst><a:ext uri=\"x\"><asvg:svgBlip r:embed=\"svg\"/></a:ext></a:extLst>")
                    (drawing "bad") (drawing "good") (drawing "bad")))
        ("word/_rels/document.xml.rels"
         . ,(format nil "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">~:{<Relationship Id=\"~a\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/~a\" Target=\"~a\"/>~}</Relationships>"
                    '(("good" "image" "media/good.png") ("bad" "image" "media/bad.png") ("svg" "image" "media/logo.svg")
                      ("font" "font" "fonts/font1.odttf") ("table" "fontTable" "fontTable.xml")
                      ("theme" "image" "theme/theme1.xml"))))
        ("word/media/good.png" . ,*small-png*)
        ("word/media/bad.png" . "%!PS-Adobe-3.0 EPSF-3.0")
        ("word/media/logo.svg" . "<svg xmlns=\"http://www.w3.org/2000/svg\"/>")
        ("word/theme/theme1.xml" . "<a:theme/>")
        ("word/fonts/font1.odttf" . ,(coerce '(17 200 3 0 91 7) '(vector (unsigned-byte 8))))
        ("word/fontTable.xml" . "<w:fonts/>")
        ("word/_rels/fontTable.xml.rels" . ,(docx-relations '("f" "font" "fonts/font1.odttf")
                                                             '("g" "image" "fonts/font1.odttf")))
        ("word/other.bin" . "%!PS-Adobe-3.0 EPSF-3.0"))
      parts))))

(define-test (template-import docx-pictures-by-their-octets)
  ;; PostScript named as a picture, a font or anything else never reaches the template or the note's pictures
  (with-test-directory (dir)
    (multiple-value-bind (note words) (import-docx-into dir (docx-with-pictures (merge-pathnames "p.docx" dir)) "p")
      (flet ((there-p (name) (and (probe-file (merge-pathnames name dir)) t))
             (part (name) (tuatara.io:file-text (format nil "~at/p/word/~a" (namestring dir) name))))
        (dolist (name '("t/p/word/media/part_1.png" "p-media/good.png" "t/p/word/fonts/font1.odttf"
                        "t/p/word/theme/theme1.xml"))
          (true (there-p name) "~a" name))
        (dolist (name '("t/p/word/media/bad.png" "p-media/bad.png" "t/p/word/media/logo.svg" "t/p/word/other.bin"))
          (false (there-p name) "~a" name))
        ;; nothing names what is not there, and the picture kept is shown still
        (let ((document (part "document.xml")) (relations (part "_rels/document.xml.rels")))
          (true (search "<w:drawing><a:blip r:embed=\"good\">" document))
          (false (search "r:embed=\"bad\"" document))
          (true (search "bad:" document))
          (false (search "svgBlip" document))
          (true (search "media/part_1.png" relations))
          ;; a font is reached from the table of fonts alone, as a font
          (is = 1 (cl-ppcre:count-matches "fonts/font1.odttf" (part "_rels/fonttable.xml.rels")))
          (dolist (gone '("bad.png" "logo.svg" "theme1.xml" "font1.odttf")) (false (search gone relations) "~a" gone)))
        (let ((text (tuatara.io:file-text note)))
          (true (search "p-media/good.png]]" text))
          (false (search "bad.png]]" text)))
        (true (find-if (lambda (w) (search "no PNG, JPEG" w)) words) "~s" words)
        (true (find-if (lambda (w) (search "a template has no use for" w)) words) "~s" words)))))

(define-test (template-import docx-parts-named-as-xml-are-xml)
  ;; a part read here in one way and by a word processor in another is refused, and nothing is made
  (with-test-directory (dir)
    (loop for (name . contents)
            in `(("word/styles.xml" . "%!PS-Adobe-3.0 EPSF-3.0")
                 ("word/styles.xml" . "<?xml version=\"1.0\" encoding=\"UTF-7\"?><w:x/>")
                 ("word/styles.xml" . ,(format nil "<?xml version=\"1.0\"~va encoding=\"UTF-7\"?><w:x/>" 5000 ""))
                 ("word/styles.xml" . "<!-- a --><s:svg xmlns:s=\"http://www.w3.org/2000/svg\"/>")
                 ("word/styles.xml" . ,(coerce '(255 254 60 0 119 0) '(vector (unsigned-byte 8))))
                 ("word/styles.xml" . ,(coerce '(60 0 119 0 58 0 120 0 47 0 62 0) '(vector (unsigned-byte 8))))
                 ("word/styles.xml" . "<!DOCTYPE w:x [<!ATTLIST w:x w:instr CDATA \"DDEAUTO\">]><w:x/>"))
          for source = (docx-with-pictures (merge-pathnames "x.docx" dir) (cons name contents))
          do (fail (import-docx-into dir source "x") 'error "~a" contents)
             (false (probe-file (merge-pathnames "t/x/" dir)) "~a" contents))
    ;; a byte order mark is Word's own right
    (true (import-docx-into dir (docx-with-pictures (merge-pathnames "y.docx" dir)
                                                    (cons "word/styles.xml"
                                                          (format nil
                                                                  "~a<?xml version=\"1.0\" encoding=\"utf-8\"?><w:x/>"
                                                             (code-char #xFEFF))))
                            "y"))))

(define-test (template-import docx-hostile-parts-by-other-ways)
  ;; what runs or is taken in, reached by another directory, another main part, a long character number, a settings
  ;; part of another name, a document taken in or an add-in
  (let ((field "<w:p><w:fldSimple w:instr=\"~aDEAUTO cmd\"><w:r><w:t>x</w:t></w:r></w:fldSimple></w:p>")
        (section "<w:p><w:pPr><w:sectPr><w:headerReference w:type=\"default\" r:id=\"h\"/></w:sectPr></w:pPr></w:p>"))
    (flet ((header (first) (format nil "<w:hdr ~a>~@?</w:hdr>" *docx-report-w* field first)))
      (with-test-directory (dir)
        (loop for (front relations . parts)
                in `((,section (("h" "header" "../X/H.xml")) ("X/H.xml" . ,(header "D")))
                     (,section (("h" "header" "header1.xml")) ("word/header1.xml" . ,(header "&#00000000000068;")))
                     ("" () ("_rels/.rels" . ,(docx-relations '("a" "http://x.example/officeDocument" "word/document.xml")
                                                              '("b" "officeDocument" "x/evil.xml")))
                      ("x/evil.xml" . ,(header "D")))
                     ("<w:altChunk r:id=\"k\"/>" (("k" "aFChunk" "chunk.xml")) ("word/chunk.xml" . "<html/>"))
                     ("" (("s" "settings" "set.xml"))
                      ("word/set.xml" . ,(format nil "<w:settings ~a><w:mailMerge><w:query/></w:mailMerge></w:settings>"
                                                 *docx-report-w*)))
                     ("" () ("word/webextensions/taskpanes.xml" . "<x/>")
                      ("_rels/.rels" . ,(docx-relations '("a" "officeDocument" "word/document.xml")
                                                        '("b" "webextensiontaskpanes"
                                                          "word/webextensions/taskpanes.xml")))))
              for n from 1
              for name = (format nil "h~d" n)
              do (import-docx-into dir (apply #'docx-of (merge-pathnames "h.docx" dir) front relations parts) name)
                 (let ((files (directory (merge-pathnames (format nil "t/~a/**/*.*" name) dir))))
                   (true files)
                   (dolist (file (remove nil files :key #'pathname-name))
                     (false (cl-ppcre:scan "DEAUTO|evil|altChunk|aFChunk|mailMerge|taskpanes"
                                           (concatenate 'string (namestring file) (tuatara.io:file-text (namestring file))))
                            "~d: ~a" n file))))
        ;; a web picture is named however its relation says that it is outside
        (let ((words (nth-value 1 (import-docx-into
                                   dir (write-docx-parts
                                        (merge-pathnames "w.docx" dir)
                                        `(("word/document.xml" . ,(format nil "<w:document ~a><w:body><w:p/></w:body></w:document>"
                                                                          *docx-report-w*))
                                          ("word/_rels/document.xml.rels"
                                           . ,(cl-ppcre:regex-replace
                                               "\"External" (docx-relations '("l" "image" "http://example.org/a.png" t))
                                               "\"&#00000000000069;xternal"))))
                                   "w"))))
          (true (find-if (lambda (w) (search "http://example.org/a.png" w)) words) "~s" words))))))

(define-test (template-import instruction-left-out-whole)
  ;; an instruction ends at its ?>, whatever > or quotation mark it holds
  (is string= "<a>one</a>"
      (tuatara.defaults::office-change-elements "<a><?own a > it's Ana?>one</a>" (constantly nil))))

(define-test (template-import docx-nothing-left-dangling)
  ;; a part left out takes with it what names it and no more
  (with-test-directory (dir)
    (let ((kept "<w:drawing><a:blip r:embed=\"good\"></a:blip></w:drawing>"))
      (import-docx-into
       dir (docx-of (merge-pathnames "d.docx" dir)
                    (format nil "~a~{<w:p><w:r>~a</w:r></w:p>~}"
                            "<w:p><w:pPr><w:sectPr><w:printerSettings r:id=\"printer\"/></w:sectPr></w:pPr></w:p>"
                            '("<w:drawing><a:blip r:embed=\"good\"><a:ext uri=\"x\"><a14:imgLayer r:embed=\"photo\"/></a:ext></a:blip></w:drawing>"
                              "<w:drawing><w:txbxContent><w:p><w:r><w:t>In a box</w:t></w:r><w:r><w:drawing><a:blip r:embed=\"drawn\"/></w:drawing></w:r></w:p></w:txbxContent></w:drawing>"))
                    '(("good" "image" "media/my%20logo.png") ("photo" "hdphoto" "media/hdphoto1.wdp")
                      ("drawn" "image" "media/logo.emf") ("printer" "printerSettings" "printer.bin")
                      ("numbers" "numbering" "numbering.xml"))
                    `("word/media/my logo.png" . ,*small-png*) '("word/media/hdphoto1.wdp" . "photo")
                    '("word/media/logo.emf" . "drawing") '("word/printer.bin" . "printer")
                    (cons "word/numbering.xml"
                          (format nil "<w:numbering ~a>~:{<w:numPicBullet w:numPicBulletId=\"~a\"><w:pict><v:imagedata r:id=\"~a\"/></w:pict></w:numPicBullet>~}<w:lvlPicBulletId w:val=\"0\"/><w:lvlPicBulletId w:val=\"1\"/></w:numbering>"
                                  *docx-report-w* '((0 "g") (1 "e"))))
                    (cons "word/_rels/numbering.xml.rels"
                          (docx-relations '("g" "image" "media/my%20logo.png") '("e" "image" "media/logo.emf"))))
       "d")
      (flet ((part (name) (tuatara.io:file-text (format nil "~at/d/word/~a" (namestring dir) name))))
        (let ((document (part "document.xml")) (numbering (part "numbering.xml")))
          (true (search kept document) "~a" document)
          (true (search "In a box" document))
          (dolist (id '("photo" "drawn" "printer")) (false (search (format nil "\"~a\"" id) document) "~a" id))
          (true (search "<w:lvlPicBulletId w:val=\"0\"/>" numbering))
          (false (search "<w:lvlPicBulletId w:val=\"1\"/>" numbering))
          (is = 1 (cl-ppcre:count-matches "<w:numPicBullet " numbering)))))))

(define-test (template-import docx-fields-read-two-ways)
  ;; a field whose words are not the same to every program never runs, whichever of them reads it
  (with-test-directory (dir)
    (flet ((made (name inside &rest parts)
             (nth-value 1 (import-docx-into
                           dir (apply #'docx-of (merge-pathnames "f.docx" dir) inside
                                      '(("t" "fontTable" "fonts.xml") ("h" "header" "fonts.xml")
                                        ("link" "hyperlink" "http://example.org/a.png" t)
                                        ("page" "hyperlink" "http://example.org/page" t))
                                      parts)
                           name)))
           (field (words) (format nil "<w:p><w:r><w:fldChar w:fldCharType=\"begin\"/></w:r>~a<w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:p>" words))
           (words (text) (format nil "<w:r><w:instrText>~a</w:instrText></w:r>" text))
           (harmless (name)
             (let ((document (tuatara.io:file-text (format nil "~at/~a/word/document.xml" (namestring dir) name))))
               (dolist (active '("DDEAUTO" "OLEObject")) (false (search active document) "~a" document)))))
      (let ((page (words " PAGE ")) (run (words " DDEAUTO cmd ")))
        (made "a" (field (format nil "<mc:AlternateContent><mc:Choice Requires=\"zz\">~a</mc:Choice><mc:Fallback>~a</mc:Fallback></mc:AlternateContent>"
                                 page run)))
        (harmless "a")
        (made "b" (field (format nil "<zz:x>~a</zz:x>~a" page run)))
        (harmless "b")
        (made "c" "<w:p><w:r><w:pict><o:OLEObject r:id=\"x\"/></w:pict></w:r></w:p>")
        (harmless "c")
        (true (find-if (lambda (w) (search "DDEAUTO fields kept as their text" w))
                       (made "d" (field (words "&#160;DDEAUTO cmd")))))
        (true (made "e" (format nil "<w:p><w:r><mc:AlternateContent><mc:Choice Requires=\"wps\"><w:drawing><w:txbxContent>~a</w:txbxContent></w:drawing></mc:Choice></mc:AlternateContent></w:r></w:p>"
                                (field page))))
        ;; a picture fetched through what says it is a link is named, a link is not
        (let ((words (find-if (lambda (w) (search "it fetches" w)) (made "g" "<w:p><w:hyperlink r:id=\"page\"/><w:r><w:drawing><a:blip r:link=\"link\"/></w:drawing></w:r></w:p>"))))
          (true (search "example.org/a.png" words) "~a" words)
          (false (search "example.org/page" words)))
        ;; a table of fonts that shows something is none
        (made "i" "" `("word/fonts.xml" . "<w:fonts><w:p><w:drawing><a:blip r:embed=\"f\"/></w:drawing></w:p></w:fonts>")
              `("word/_rels/fonts.xml.rels" . ,(docx-relations '("f" "font" "fonts/f.odttf")))
              '("word/fonts/f.odttf" . "a drawing"))
        (false (search "f.odttf" (tuatara.io:file-text (format nil "~at/i/word/_rels/fonts.xml.rels" (namestring dir)))))))))

(define-test (template-import docx-drawing-left-out-alone)
  ;; one drawing of a group goes alone; a fill leaves no name behind, and a chart goes
  (with-test-directory (dir)
    (import-docx-into
     dir (docx-of (merge-pathnames "g.docx" dir)
                  "<w:p><w:r><w:drawing><wpg:wgp><wps:wsp><w:txbxContent><w:p><w:r><w:t>In a group</w:t></w:r></w:p></w:txbxContent></wps:wsp><pic:pic><a:blip r:embed=\"good\"/></pic:pic><pic:pic><a:blip r:embed=\"drawn\"/></pic:pic></wpg:wgp></w:drawing></w:r></w:p>"
                  '(("good" "image" "media/good.png") ("drawn" "image" "media/logo.emf") ("chart" "chart" "charts/chart1.xml")
                    ("header" "header" "header1.xml"))
                  `("word/media/good.png" . ,*small-png*) '("word/media/logo.emf" . "drawing")
                  '("word/header1.xml" . "<w:hdr><wps:spPr><a:blipFill><a:blip r:embed=\"e\"/></a:blipFill></wps:spPr></w:hdr>")
                  '("word/charts/chart1.xml" . "<c:chartSpace/>")
                  (cons "word/_rels/header1.xml.rels" (docx-relations '("e" "image" "media/logo.emf"))))
     "g")
    (flet ((part (name) (tuatara.io:file-text (format nil "~at/g/word/~a" (namestring dir) name))))
      (let ((document (part "document.xml")))
        (true (search "In a group" document))
        (true (search "\"good\"" document))
        (false (search "\"drawn\"" document)))
      (is string= "<w:hdr><wps:spPr><a:noFill/></wps:spPr></w:hdr>" (part "header1.xml"))
      (false (probe-file (merge-pathnames "t/g/word/charts/chart1.xml" dir))))))
