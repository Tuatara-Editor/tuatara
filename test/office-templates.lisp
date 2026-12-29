;;;; test/office-templates.lisp --- What a Word or OpenDocument template fills, keeps and says.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defun docx-from-template (dir document &rest arguments)
  "The document a note with the author Kim and the body Words. makes with a Word
template of the body DOCUMENT, written in DIR with ARGUMENTS (WRITE-DOCX-TEMPLATE):
its octets, and what the export said."
  (apply #'write-docx-template (merge-pathnames "t/" dir) document arguments)
  (docx-from-made-template dir))

(defun docx-from-made-template (dir)
  "The document DOCX-FROM-TEMPLATE makes, with the template t in DIR as it is there."
  (multiple-value-bind (octets named notes)
      (tuatara.defaults::org-docx-document (format nil "#+template: ./t~%#+author: Kim~%Words.~%")
                                           :file (namestring (merge-pathnames "note.org" dir)))
    (declare (ignore named))
    (values octets notes)))

(defun said-p (words notes)
  "True when one of NOTES, what an export or an import said, holds WORDS."
  (and (find-if (lambda (note) (search words note)) notes) t))

(define-test (template-import docx-place-filled-wherever-its-words-stand)
  ;; a place beside a tab or a line end, in XML laid out on lines, in a link, is filled as any other
  (with-test-directory (dir)
    (dolist (run '("<w:r><w:tab/><w:t>{{{author}}}</w:t></w:r>"
                   "<w:r><w:t>By</w:t><w:br/><w:t>{{{author}}}</w:t></w:r>"
                   "<w:r>~%  <w:t>{{{author}}}</w:t>~%</w:r>"
                   "<w:r><w:rPr>~%<w:b/>~%</w:rPr><w:t>{{{author}}}</w:t></w:r>"
                   "<w:hyperlink w:anchor=\"a\"><w:r><w:t>{{{author}}}</w:t></w:r></w:hyperlink>"
                   "<w:ins w:id=\"1\" w:author=\"A\"><w:r><w:t>{{{auth</w:t></w:r></w:ins><w:r><w:t>or}}}</w:t></w:r>"))
      (multiple-value-bind (octets notes)
          (docx-from-template dir (format nil "<w:p>~?</w:p><w:p><w:r><w:t>{{{body}}}</w:t></w:r></w:p>" run '()))
        (let ((document (archive-part octets "word/document.xml")))
          (true (search ">Kim</w:t>" document) "~a" run)
          (false (search "{{{" document) "~a" run)
          (true (search ">Words.</w:t>" document))
          (false (said-p "{{{author}}}" notes)))))))

(define-test (template-import docx-tab-beside-a-place-kept)
  ;; what stands beside the words of a place in its run stays where it was
  (with-test-directory (dir)
    (let ((document (archive-part
                     (docx-from-template dir "<w:p><w:r><w:t>By</w:t><w:tab/><w:t>{{{author}}}</w:t><w:br/><w:t>End</w:t></w:r></w:p><w:p><w:r><w:t>{{{body}}}</w:t></w:r></w:p>")
                     "word/document.xml")))
      (true (cl-ppcre:scan ">By</w:t>.*<w:tab/>.*>Kim</w:t>.*<w:br/>.*>End</w:t>" document) "~a" document))))

(define-test (template-import places-left-in-a-document-said)
  ;; a place where nothing is filled in is in the document as written, and the export says so
  (with-test-directory (dir)
    (multiple-value-bind (octets notes)
        (docx-from-template
         dir "<w:p><w:r><w:drawing><wp:docPr id=\"1\" name=\"a\" descr=\"{{{author}}}\"/></w:drawing></w:r><w:r><w:t>{{{author}}}</w:t></w:r></w:p><w:p><w:r><w:t>{{{body}}}</w:t></w:r></w:p>")
      (true (search "descr=\"{{{author}}}\"" (archive-part octets "word/document.xml")))
      (true (search ">Kim</w:t>" (archive-part octets "word/document.xml")))
      (true (said-p "{{{author}}} in word/document.xml where nothing is filled in" notes) "~s" notes))
    (ensure-directories-exist (merge-pathnames "o-odt/" dir))
    (alexandria:write-string-into-file
     (odt-content-xml "<text:p><text:a xlink:href=\"http://example.org/{{{author}}}\">{{{author}}}</text:a></text:p><text:p>{{{body}}}</text:p>")
     (merge-pathnames "o-odt/content.xml" dir))
    (multiple-value-bind (octets named notes)
        (tuatara.defaults::org-odt-document (format nil "#+template: ./o~%#+author: Kim~%Words.~%")
                                            :file (namestring (merge-pathnames "note.org" dir)))
      (declare (ignore named))
      (true (search ">Kim<" (archive-part octets "content.xml")))
      (true (said-p "{{{author}}} in content.xml where nothing is filled in" notes) "~s" notes))))

(define-test (template-import docx-header-of-any-name-filled)
  ;; a header is told by its relation to the text, whatever it is called, in the export as in the import
  (with-test-directory (dir)
    (write-docx-template (merge-pathnames "t/" dir) "<w:p><w:r><w:t>{{{body}}}</w:t></w:r></w:p>"
                         :header "<w:p><w:r><w:t>{{{author}}}</w:t></w:r></w:p>")
    (rename-file (merge-pathnames "t/word/header1.xml" dir) (merge-pathnames "t/word/hdr.xml" dir))
    (dolist (name '("t/[Content_Types].xml" "t/word/_rels/document.xml.rels"))
      (let ((path (uiop:parse-native-namestring (concatenate 'string (namestring dir) name))))
        (alexandria:write-string-into-file
         (cl-ppcre:regex-replace-all "header1\\.xml" (alexandria:read-file-into-string path) "hdr.xml") path
         :if-exists :supersede)))
    (true (search ">Kim</w:t>" (archive-part (docx-from-made-template dir) "word/hdr.xml")))))

(define-test (template-import docx-body-missing-or-twice-said)
  ;; a note's text with no place in the template, or two, is said in either format
  (with-test-directory (dir)
    (multiple-value-bind (octets notes) (docx-from-template dir "<w:p><w:r><w:t>Cover</w:t></w:r></w:p>")
      (false (search "Words." (archive-part octets "word/document.xml")))
      (true (said-p "has no {{{body}}} alone in a paragraph: the text is left out" notes) "~s" notes))
    (let ((body "<w:p><w:r><w:t>{{{body}}}</w:t></w:r></w:p>"))
      (multiple-value-bind (octets notes) (docx-from-template dir (concatenate 'string body body) :header body)
        (is = 1 (cl-ppcre:count-matches "Words\\." (archive-part octets "word/document.xml")))
        (dolist (part '("word/document.xml" "word/header1.xml"))
          (false (find-if (lambda (c) (<= #xD800 (char-code c) #xDFFF)) (archive-part octets part)) "~a" part))
        (true (said-p "has {{{body}}} more than once" notes) "~s" notes)
        (true (said-p "has {{{body}}} in a header or footer" notes) "~s" notes)))))

(define-test (template-import docx-placeholder-beside-a-tab-found)
  ;; the import finds placeholder text wherever the words of a paragraph stand
  (with-test-directory (dir)
    (import-docx-into dir (docx-of (merge-pathnames "p.docx" dir)
                                   "<w:p><w:r><w:tab/><w:t>[Enter name]</w:t></w:r></w:p>" '())
                      "p")
    (let ((document (tuatara.io:file-text (format nil "~at/p/word/document.xml" (namestring dir)))))
      (true (cl-ppcre:scan "<w:tab/>.*\\{\\{\\{name[a-z_]*\\}\\}\\}" document) "~a" document)
      (false (search "[Enter name]" document)))))

(defun template-file-texts (directory)
  "The files under DIRECTORY, a template's, each (NAME . TEXT)."
  (loop for file in (directory (merge-pathnames "**/*.*" directory))
        when (pathname-name file)
        collect (cons (enough-namestring file directory) (tuatara.io:file-text (namestring file)))))

(define-test (template-import template-names-nobody)
  ;; nothing in a template tells who wrote the document it was made from, who changed it, when, or where it was kept
  (with-test-directory (dir)
    (flet ((nobody (made)
             (true made)
             (loop for (name . text) in made
                   do (dolist (trace '("Kim Writer" "KW" "kwriter" "2019-0" "rsid" "00AB12CD" "docId"))
                        (false (search trace text) "~a in ~a:~%~a" trace name text)))))
      (let* ((who "w:id=\"7\" w:author=\"Kim Writer\" w:date=\"2019-03-04T05:06:07Z\"")
             (changes (loop for (name around) in '(("rPrChange" "rPr") ("pPrChange" "pPr"))
                            collect (format nil "<w:~a ~a><w:~a/></w:~a>" name who around name)))
             (paragraph (format nil "<w:p w:rsidR=\"00AB12CD\" w:rsidRDefault='00AB12CD'><w:pPr>~a</w:pPr><w:permStart w:id=\"1\" w:ed=\"kwriter\"/><w:r w:rsidRPr=\"00AB12CD\"><w:rPr><w:b/>~a</w:rPr><w:t>Kept words</w:t></w:r><w:permEnd w:id=\"1\"/></w:p>"
                                (second changes) (first changes)))
             (table (format nil "<w:tbl><w:tblPr><w:tblPrChange ~a/></w:tblPr><w:tblGrid><w:gridCol/><w:tblGridChange w:id=\"7\"/></w:tblGrid><w:tr><w:tblPrEx><w:tblPrExChange ~:*~a/></w:tblPrEx><w:trPr><w:trPrChange ~:*~a/><w:ins ~:*~a/></w:trPr><w:tc><w:tcPr><w:tcPrChange ~:*~a/><w:cellIns ~:*~a/><w:cellMerge ~:*~a/></w:tcPr>~a</w:tc></w:tr></w:tbl>"
                            who paragraph))
             (picture "<w:p><w:r><w:drawing><wp:docPr id=\"1\" name=\"Picture 1\" descr=\"C:\\Users\\kwriter\\Pictures\\logo.png\"/></w:drawing></w:r></w:p>")
             (link "<w:p><w:hyperlink r:id=\"file\"><w:r><w:t>the annex</w:t></w:r></w:hyperlink></w:p>")
             (section (format nil "<w:p><w:pPr><w:sectPr><w:sectPrChange ~a/></w:sectPr></w:pPr></w:p>" who))
             (w *docx-report-w*))
        (import-docx-into
         dir (docx-of (merge-pathnames "d.docx" dir) (concatenate 'string paragraph table picture link section)
                      '(("s" "styles" "styles.xml") ("n" "numbering" "numbering.xml") ("t" "settings" "settings.xml")
                        ("g" "glossaryDocument" "glossary/document.xml") ("h" "header" "header1.xml")
                        ("k" "x" "documenttasks/documenttasks1.xml")
                        ("file" "hyperlink" "file:///C:/Users/kwriter/annex.docx" t))
                      (cons "docProps/core.xml" "<cp:coreProperties xmlns:cp=\"urn:cp\" xmlns:dc=\"http://purl.org/dc/elements/1.1/\"><dc:creator>Kim Writer</dc:creator></cp:coreProperties>")
                      (cons "docProps/app.xml" "<Properties><Manager>Kim Writer</Manager></Properties>")
                      (cons "word/styles.xml" (format nil "<w:styles ~a><w:style w:styleId=\"A\"><w:rsid w:val=\"00AB12CD\"/><w:rPr>~a</w:rPr></w:style></w:styles>" w (first changes)))
                      (cons "word/numbering.xml" (format nil "<w:numbering ~a><w:abstractNum w:abstractNumId=\"1\"><w:lvl><w:pPr>~a</w:pPr></w:lvl></w:abstractNum></w:numbering>" w (second changes)))
                      (cons "word/glossary/document.xml" (format nil "<w:glossaryDocument ~a>~a<w:del ~a><w:r><w:delText>x</w:delText></w:r></w:del></w:glossaryDocument>" w paragraph who))
                      (cons "word/header1.xml" (format nil "<w:hdr ~a>~a</w:hdr>" w paragraph))
                      (cons "word/footnotes.xml" (format nil "<w:footnotes ~a><w:footnote w:type=\"separator\" w:id=\"-1\">~a</w:footnote></w:footnotes>" w paragraph))
                      (cons "word/people.xml" "<w15:people><w15:person w15:author=\"Kim Writer\"/></w15:people>")
                      (cons "word/documenttasks/documenttasks1.xml"
                            "<t:Tasks><t:Assign userId=\"kwriter\" userName=\"Kim Writer\"/></t:Tasks>")
                      (cons "word/settings.xml" (format nil "<w:settings ~a xmlns:w15=\"http://schemas.microsoft.com/office/word/2012/wordml\"><w:writeProtection w:userName=\"Kim Writer\"/><w:docVars><w:docVar w:name=\"by\" w:val=\"Kim Writer\"/></w:docVars><w:rsids><w:rsidRoot w:val=\"00AB12CD\"/></w:rsids><w15:docId w15:val=\"{00AB12CD}\"/><w:zoom w:percent=\"100\"/></w:settings>" w)))
         "d")
        (let ((made (template-file-texts (merge-pathnames "t/d/" dir))))
          (nobody made)
          (let ((document (cdr (assoc "word/document.xml" made :test #'string=))))
            (dolist (kept '("Kept words" "<w:b/>" "descr=\"\"" "the annex" "<w:tcPr>"))
              (true (search kept document) "~a" kept)))
          (true (search "w:zoom" (cdr (assoc "word/settings.xml" made :test #'string=))))))
      (let ((change "<office:change-info><dc:creator>Kim Writer</dc:creator><dc:date>2019-03-04</dc:date></office:change-info>"))
        (import-odt-into
         dir (write-odt-parts
              dir "o"
              `(("content.xml"
                 . ,(odt-content-xml
                     (format nil "<text:tracked-changes><text:changed-region text:id=\"c\"><text:insertion>~a</text:insertion></text:changed-region></text:tracked-changes><text:p>Kept words<office:annotation><dc:creator>Kim Writer</dc:creator><text:p>KW</text:p></office:annotation></text:p><text:p><draw:frame draw:name=\"/home/kwriter/logo.png\"><svg:desc>file:///home/kwriter/logo.png</svg:desc><svg:title>The firm</svg:title></draw:frame></text:p><text:h>One</text:h>" change)))
                ("styles.xml" . ,*odt-survey-styles*)
                ("meta.xml" . "<office:document-meta><office:meta><meta:initial-creator>Kim Writer</meta:initial-creator></office:meta></office:document-meta>")
                ("settings.xml" . "<office:document-settings xmlns:config=\"urn:oasis:names:tc:opendocument:xmlns:config:1.0\"><config:config-item config:name=\"PrinterName\" config:type=\"string\">kwriter</config:config-item><config:config-item config:name=\"Rsid\" config:type=\"int\">11211469</config:config-item></office:document-settings>")))
         "o")
        (let ((made (template-file-texts (merge-pathnames "o-odt/" dir))))
          (nobody made)
          (let ((content (cdr (assoc "content.xml" made :test #'string=))))
            (dolist (kept '("Kept words" "<svg:desc></svg:desc>" "The firm"))
              (true (search kept content) "~a" kept))))))))

(define-test (template-import docx-author-and-title-fields-made-places)
  ;; a field that shows who wrote the document, or its title, is a place: another report has its own
  (with-test-directory (dir)
    (flet ((field (instruction result)
             (format nil "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText> ~a </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>~a</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r>" instruction result)))
      (let ((note (import-docx-into
                   dir (docx-of (merge-pathnames "f.docx" dir)
                                (format nil "<w:p>~a</w:p><w:p><w:fldSimple w:instr=\"title\"><w:r><w:t>Bird Survey</w:t></w:r></w:fldSimple></w:p>"
                                        (field "AUTHOR \\* Upper" "KIM WRITER"))
                                '())
                   "f"))
            (document (tuatara.io:file-text (format nil "~at/f/word/document.xml" (namestring dir)))))
        (true (search "{{{author}}}" document) "~a" document)
        (true (search "{{{title}}}" document))
        (false (search "KIM WRITER" document))
        (note-holds (tuatara.io:file-text note) "#+title: Bird Survey")))))

(define-test (template-import docx-changes-accepted)
  ;; a row, a cell and a paragraph deleted are gone, one inserted stays; where the note is written from, notes stay
  (flet ((changed (xml &optional note)
           (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
             (tuatara.defaults::docx-import-changed xml note)))
         (row (properties text)
           (format nil "<w:tr><w:trPr>~a</w:trPr><w:tc><w:p><w:r><w:t>~a</w:t></w:r></w:p></w:tc></w:tr>" properties
                   text)))
    (is string= (format nil "<w:tbl>~a</w:tbl>" (row "" "a"))
        (changed (format nil "<w:tbl>~a~a</w:tbl>" (row "<w:ins w:id=\"1\"/>" "a") (row "<w:del w:id=\"1\"/>" "b"))))
    (is string= "<w:tr><w:tc><w:p/></w:tc></w:tr>"
        (changed "<w:tr><w:tc><w:p/></w:tc><w:tc><w:tcPr><w:cellDel w:id=\"1\"/></w:tcPr><w:p/></w:tc></w:tr>"))
    (is string= "<w:body><w:p><w:pPr><w:rPr></w:rPr></w:pPr><w:r><w:t>b</w:t></w:r></w:p></w:body>"
        (changed "<w:body><w:p><w:pPr><w:rPr><w:del w:id=\"1\"/></w:rPr></w:pPr><w:del w:id=\"2\"><w:r><w:delText>a</w:delText></w:r></w:del></w:p><w:p><w:pPr><w:rPr><w:del w:id=\"3\"/></w:rPr></w:pPr><w:r><w:t>b</w:t></w:r></w:p></w:body>"))
    (is string= "" (changed "<w:tbl><w:tr><w:trPr><w:del w:id=\"1\"/></w:trPr><w:tc><w:p/></w:tc></w:tr></w:tbl>"))
    (let ((note "<w:p><w:r><w:footnoteReference w:id=\"2\"/></w:r></w:p>"))
      (is string= "<w:p></w:p>" (changed note))
      (is string= note (changed note t)))
    ;; a CDATA section holds words
    (is string= "<w:t><![CDATA[a > <w:del/> b]]></w:t>" (changed "<w:t><![CDATA[a > <w:del/> b]]></w:t>"))))

(defun docx-changed (xml)
  "XML of a Word document as an import has it once its changes are accepted, and what the import says of it."
  (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
    (values (tuatara.defaults::docx-import-changed xml nil)
            (tuatara.defaults::template-import-notes tuatara.defaults::*template-import*))))

(define-test (template-import docx-changes-accepted-are-said)
  ;; whoever imports a document hears that it had changes, whatever kind they are
  (dolist (change '("<w:ins w:id='1'><w:r/></w:ins>" "<w:del w:id='1'><w:r/></w:del>" "<w:moveFrom><w:r/></w:moveFrom>"
                    "<w:moveTo><w:r/></w:moveTo>" "<w:r><w:rPr><w:rPrChange w:id='1'/></w:rPr></w:r>"
                    "<w14:conflictIns><w:r/></w14:conflictIns>" "<w14:conflictDel><w:r/></w14:conflictDel>"))
    (is equal '("its tracked changes left out, as if accepted")
        (nth-value 1 (docx-changed (format nil "<w:p>~a</w:p>" change)))
        "~a" change))
  (is eq '() (nth-value 1 (docx-changed "<w:p><w:r/></w:p>"))))

(define-test (template-import docx-conflicting-changes-accepted)
  ;; two people's changes at once are changes as others are
  (is string= "<w:p><w:r><w:t>new</w:t></w:r></w:p>"
      (docx-changed "<w:p><w14:conflictDel><w:r><w:delText>old</w:delText></w:r></w14:conflictDel><w14:conflictIns><w:r><w:t>new</w:t></w:r></w14:conflictIns></w:p>")))

(define-test (template-import docx-paragraph-of-a-deleted-end-joined)
  ;; the paragraph after one whose end was deleted goes on from it; a table, a section's end and nothing do not
  (flet ((ended (words &optional (more ""))
           (format nil "<w:p><w:pPr><w:jc w:val=\"left\"/><w:rPr><w:del w:id=\"1\"/></w:rPr>~a</w:pPr><w:r><w:t>~a</w:t></w:r></w:p>"
                   more words))
         (words (xml) (cl-ppcre:regex-replace-all "<w:pPr>.*?</w:pPr>|</?w:[rt]>" (docx-changed xml) "")))
    (is string= "<w:p>abc</w:p><w:p>d</w:p>"
        (words (format nil "~a~a<w:p w:rsidR=\"00AB12CD\"><w:pPr><w:jc w:val=\"right\"/></w:pPr><w:r><w:t>c</w:t></w:r></w:p><w:p><w:r><w:t>d</w:t></w:r></w:p>"
                       (ended "a") (ended "b"))))
    (is string= "<w:p>a</w:p>" (words (format nil "~a<w:p/>" (ended "a"))))
    (is string= "<w:p>a</w:p><w:tbl><w:tr><w:tc><w:p/></w:tc></w:tr></w:tbl>"
        (words (format nil "~a<w:tbl><w:tr><w:tc><w:p/></w:tc></w:tr></w:tbl>" (ended "a"))))
    (is string= "<w:p>a</w:p><w:p>b</w:p>"
        (words (format nil "~a<w:p><w:r><w:t>b</w:t></w:r></w:p>" (ended "a" "<w:sectPr/>"))))))

(define-test (template-import docx-changes-in-deep-tables-in-proportion)
  ;; a deletion in tables a hundred deep costs what its text does, not its text at each depth
  (let ((words (make-string 200000 :initial-element #\a)))
    (flet ((made (depth)
             (let ((xml (format nil "~{~a~}<w:p><w:del/><w:r><w:t>~a</w:t></w:r></w:p>~{~a~}"
                                (make-list depth :initial-element "<w:tbl><w:tr><w:tc><w:p/>") words
                                (make-list depth :initial-element "</w:tc></w:tr></w:tbl>"))))
               (let ((before (sb-ext:get-bytes-consed)))
                 (docx-changed xml)
                 (- (sb-ext:get-bytes-consed) before)))))
      (made 1)
      (true (< (made 100) (* 3 (made 1)))))))

(define-test (template-import docx-broken-xml-refused-by-the-part)
  ;; a document whose XML has no end is refused, the part named and said that nothing was made
  (with-test-directory (dir)
    (let ((words (handler-case (progn (import-docx-into dir
                                                        (docx-of (merge-pathnames "b.docx" dir) "<w:p><w:r></w:p>" '())
                                                        "b")
                                      "made")
                   (error (condition) (princ-to-string condition)))))
      (true (search "The document's XML in word/document.xml is not whole: nothing made" words) "~a" words))))

(define-test (template-import conditions-end-where-they-begin)
  ;; a condition begun in a cell or a control and ended outside it keeps what is between and says so: taking it
  ;; away would break the document; one within a cell leaves the cell a paragraph
  (flet ((kept (xml)
           (let ((tuatara.defaults::*org-export* (tuatara.defaults::make-org-export "" nil nil)))
             (values (tuatara.defaults::docx-with-last-paragraphs
                      (tuatara.defaults::office-keep-blocks xml '("w:p") #'tuatara.defaults::docx-paragraph-words))
                     (tuatara.defaults::org-export-notes tuatara.defaults::*org-export*))))
         (paragraph (words) (format nil "<w:p><w:r><w:t>~a</w:t></w:r></w:p>" words)))
    (let ((begun (paragraph "{{{#nowhere}}}")) (ended (paragraph "{{{/nowhere}}}")) (inside (paragraph "a")))
      (loop for (before between) in '(("<w:tbl><w:tr><w:tc>" "</w:tc></w:tr></w:tbl>")
                                      ("<w:sdt><w:sdtContent>" "</w:sdtContent></w:sdt>")
                                      ("<w:tbl><w:tr><w:tc>" "</w:tc><w:tc>"))
            for xml = (concatenate 'string before begun between inside ended)
            do (multiple-value-bind (made notes) (kept xml)
                 (is string= xml made)
                 (true (search "{{{#nowhere}}} ends in another cell" (format nil "~{~a~}" notes)) "~s" notes)))
      (is string= "<w:tc><w:tcPr/><w:p/></w:tc>"
          (kept (concatenate 'string "<w:tc><w:tcPr/>" begun inside ended "</w:tc>")))
      ;; the end beside the beginning is its own, whatever ends in between
      (is string= (concatenate 'string "<w:body>" inside "</w:body>")
          (kept (concatenate 'string "<w:body>" begun "<w:tbl><w:tr><w:tc>" ended "</w:tc></w:tr></w:tbl>" ended inside
                             "</w:body>"))))))

(define-test (template-import place-left-named-by-its-words)
  ;; what a tracked change took out of a place is not said to be in it
  (is string= "a{{{author}}}"
      (nth-value 1 (tuatara.defaults::template-words-elsewhere
                    "<w:p><w:r><w:t>a{{{auth</w:t></w:r><w:del><w:r><w:delText>gone</w:delText></w:r></w:del><w:r><w:instrText>PAGE</w:instrText><w:br/><w:t>or}}}</w:t></w:r></w:p>"))))

(defun docx-field-xml (instruction result)
  "A Word field of INSTRUCTION that last showed RESULT, as XML."
  (format nil "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText xml:space=\"preserve\"> ~a </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>~a</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r>"
          instruction result))

(defun docx-by (path who when)
  "Write at PATH a Word document whose words are the same whoever wrote it, everything else in it naming WHO, a
directory of theirs or WHEN; return PATH as a string."
  (let* ((there (format nil "C:\\Users\\~a\\~a.docx" who who))
         (fields (format nil "~{<w:p>~a</w:p>~}"
                         (append (loop for instruction in '("AUTHOR" "LASTSAVEDBY" "USERNAME" "USERINITIALS"
                                                            "USERADDRESS"
                                                            "INFO Author" "DOCPROPERTY Company" "DOCVARIABLE client"
                                                            "SUBJECT" "KEYWORDS" "COMMENTS" "NOSUCHFIELD")
                                       collect (docx-field-xml instruction who))
                                 (loop for instruction in '("FILENAME \\p" "TEMPLATE \\p")
                                       collect (docx-field-xml instruction there))
                                 (loop for instruction in '("DATE \\@ \"yyyy-MM-dd\"" "SAVEDATE" "TIME")
                                       collect (docx-field-xml instruction when))
                                 (list (docx-field-xml (format nil "DATE \\@ \"yyyy ~a\"" who) when)
                                       (docx-field-xml (format nil "REF ~a_place \\h" who) "Kept words")
                                       (docx-field-xml (format nil "HYPERLINK \"file:///~a\"" there) "Kept words")
                                       (docx-field-xml (format nil "HYPERLINK \"https://x.example/\" \\o \"~a\"" there)
                                                       "Kept words")
                                       (format nil "<w:fldSimple w:instr=\"FILENAME\"><w:r><w:t>~a</w:t></w:r></w:fldSimple>" there)))))
         (drawing (format nil "<w:p><w:bookmarkStart w:id=\"1\" w:name=\"~a_place\"/><w:hyperlink r:id=\"file\" w:tooltip=\"~a\"><w:r><w:t>Kept words</w:t></w:r></w:hyperlink><w:hyperlink w:anchor=\"~a_place\"><w:r><w:t>Kept words</w:t></w:r></w:hyperlink><w:r><w:drawing><wp:inline><wp:docPr id=\"1\" name=\"~a\" descr=\"~a\"/><a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/picture\"><pic:pic><pic:nvPicPr><pic:cNvPr id=\"0\" name=\"~a.png\"/></pic:nvPicPr><pic:blipFill><a:blip r:embed=\"picture\"/></pic:blipFill></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p><w:p><w:r><w:pict><v:shape id=\"~a\" href=\"~a\" style=\"width:10pt;~a:1\"><v:imagedata r:id=\"picture\" o:title=\"~a\"/><o:signatureline o:suggestedsigner=\"~a\"/></v:shape></w:pict></w:r></w:p>"
                          who there who who there who who there who who who))
         (marked (format nil "<w:p w14:paraId=\"~a\"><w:customXml w:uri=\"~a\" w:element=\"~a\"><w:customXmlPr><w:attr w:name=\"n\" w:val=\"~a\"/></w:customXmlPr><w:r><w:t>Kept words</w:t></w:r></w:customXml></w:p><w:sdt><w:sdtPr><w:tag w:val=\"client\"/><w:dataBinding w:xpath=\"/~a\"/><x:own xmlns:x=\"urn:~a\" by=\"~a\">~a</x:own></w:sdtPr><w:sdtContent><w:p><w:r><w:t>Kept words</w:t></w:r></w:p></w:sdtContent></w:sdt>"
                         who who who who who who who who)))
    (flet ((part (element inside)
             (format nil "<w:~a ~a xmlns:w14=\"http://schemas.microsoft.com/office/word/2010/wordml\" xmlns:o=\"urn:schemas-microsoft-com:office:office\" xmlns:v=\"urn:schemas-microsoft-com:vml\">~a</w:~a>"
                     element *docx-report-w* inside element)))
      (docx-of path (concatenate 'string fields drawing marked)
               `(("s" "styles" "styles.xml") ("t" "settings" "settings.xml") ("h" "header" "header1.xml")
                 ("g" "glossaryDocument" "glossary/document.xml") ("theme" "theme" "theme/theme1.xml")
                 ("c" "keyMapCustomizations" "customizations.xml") ("picture" "image" ,(format nil "media/~a.png" who))
                 ("file" "hyperlink" ,(format nil "../../~a/annex.docx" who) t) ("odd" ,who ,(format nil "~a.xml" who)))
               (cons (format nil "word/media/~a.png" who) *small-png*)
               (cons (format nil "word/~a.xml" who) (format nil "<x>~a</x>" who))
               (cons "word/styles.xml" (part "styles" (format nil "<w:style w:styleId=\"A\"><w:rPr><w:color w:val=\"auto\" w:themeColor=\"Kim ~a\"/></w:rPr></w:style>" who)))
               (cons "word/theme/theme1.xml" (format nil "<a:theme name=\"~a\"><a:themeElements><a:clrScheme name=\"~:*~a\"/></a:themeElements></a:theme>" who))
               (cons "word/header1.xml" (part "hdr" (concatenate 'string fields drawing)))
               (cons "word/glossary/document.xml" (part "glossaryDocument" fields))
               (cons "word/customizations.xml" (format nil "<wne:tcg><wne:macro wne:macroName=\"~a\"/></wne:tcg>" who))
               (cons "word/settings.xml"
                     (part "settings" (format nil "<w:zoom w:percent=\"100\"/><w:attachedSchema w:val=\"~a\"/><sl:schemaLibrary><sl:schema sl:manifestLocation=\"~a\"/></sl:schemaLibrary><w:captions><w:caption w:name=\"~a\"/></w:captions><w:smartTagType w:name=\"~a\"/>"
                                              who there who who)))
               (cons "docProps/core.xml" (format nil "<cp:coreProperties xmlns:cp=\"urn:cp\" xmlns:dc=\"http://purl.org/dc/elements/1.1/\"><dc:creator>~a</dc:creator><dc:subject>~:*~a</dc:subject></cp:coreProperties>" who))))))

(define-test (template-import docx-template-the-same-whoever-wrote-the-document)
  ;; two documents of the same words, all else in them naming other people, places and days, give one template
  (flet ((made (who when)
           (with-test-directory (dir)
             (multiple-value-bind (note words)
                 (import-docx-into dir (docx-by (merge-pathnames "d.docx" dir) who when) "d")
               (declare (ignore note))
               ;; all it made: the template, its LaTeX half and the note template
               (values (remove "d.docx" (template-file-texts dir) :key #'car :test #'string=) words)))))
    (multiple-value-bind (one words) (made "kimwriter" "2019-03-04")
      (let ((other (made "ollibergman" "2024-11-30")))
        (is equal '()
            (set-difference '("d.org" "t/d/word/document.xml" "t/d/word/header1.xml" "t/d/word/media/part_1.png")
                            (mapcar #'car one) :test #'string=))
        (is equal (mapcar #'car one) (mapcar #'car other))
        (loop for (name . text) in one
              for (nil . twin) in other
              do (is string= text twin "~a" name)
                 (false (search "kimwriter" text) "~a" name)
                 (false (search "2019-03" text) "~a" name)))
      ;; what went is said
      (let ((said (format nil "~{~a~%~}" words)))
        (dolist (word '("FILENAME" "USERADDRESS" "NOSUCHFIELD" "Company" "client" "Subject" "w:tooltip of w:hyperlink"
                        "its signature lines left out" "href of v:shape"))
          (true (search word said) "~a in ~a" word said))))))

(define-test (template-import odt-template-the-same-whoever-wrote-the-document)
  ;; as for a Word document
  (flet ((made (who when)
           (with-test-directory (dir)
             (let ((fields (format nil "~:{<text:p><text:~a>~a</text:~2:*~a></text:p>~}"
                                   (append (loop for name in '("file-name" "template-name" "printed-by"
                                                               "author-initials"
                                                               "sender-email" "sender-company" "creator"
                                                               "initial-creator"
                                                               "author-name" "subject" "keywords" "description"
                                                               "nosuchfield")
                                                 collect (list name who))
                                           (loop for name in '("creation-date" "modification-date" "print-date" "date")
                                                 collect (list name when)))))
                   (more (format nil "<text:p><text:user-defined text:name=\"client\">~a</text:user-defined><text:date text:date-value=\"~a\" text:fixed=\"true\">~:*~a</text:date><text:bookmark text:name=\"~2:*~a\"/><text:a xlink:href=\"https://x.example/\" office:name=\"~:*~a\" office:title=\"~:*~a\">Kept words</text:a><text:a xlink:href=\"../../~:*~a/a.odt\">Kept words</text:a><draw:frame draw:name=\"~:*~a\"><draw:image xlink:href=\"Pictures/~:*~a.png\" draw:filter-name=\"~:*~a\"/><svg:desc>/home/~:*~a/a.png</svg:desc></draw:frame></text:p><text:section text:name=\"~:*~a\"><text:p>Kept words</text:p></text:section>"
                                 who when)))
               (multiple-value-bind (note words)
                   (import-odt-into dir (write-odt-parts
                                         dir "o"
                                         `(("content.xml" . ,(odt-content-xml (concatenate 'string fields more)))
                                           ("styles.xml" . ,*odt-survey-styles*)
                                           (,(format nil "Pictures/~a.png" who) . ,*small-png*)
                                           ("meta.xml" . ,(format nil "<office:document-meta><office:meta><dc:creator xmlns:dc=\"http://purl.org/dc/elements/1.1/\">~a</dc:creator></office:meta></office:document-meta>" who))))
                                    "o")
                 (values (append (loop for file in '("content.xml" "styles.xml")
                                       collect (cons file (odt-made-part dir "o" file)))
                                 (list (cons "note" (tuatara.io:file-text note))))
                         words))))))
    (multiple-value-bind (one words) (made "kimwriter" "2019-03-04")
      (loop for (name . text) in one
            for (nil . twin) in (made "ollibergman" "2024-11-30")
            do (is string= text twin "~a" name)
               (false (search "kimwriter" text) "~a" name)
               (false (search "2019-03" text) "~a" name))
      (let ((said (format nil "~{~a~%~}" words)))
        (dolist (word '("file-name" "sender-email" "nosuchfield" "client" "office:title of text:a"))
          (true (search word said) "~a in ~a" word said))))))

(define-test (template-import new-note-has-its-own-author)
  ;; whoever wrote the document is not the author of the next report, wherever the document says it, in its text too
  (with-test-directory (dir)
    (let ((note (tuatara.io:file-text
                 (import-docx-into dir (docx-of (merge-pathnames "a.docx" dir)
                                                (format nil "<w:p>~a</w:p><w:tbl><w:tr><w:tc><w:p><w:r><w:t>Author</w:t></w:r></w:p></w:tc><w:tc><w:p><w:r><w:t>Kim Writer</w:t></w:r></w:p></w:tc></w:tr><w:tr><w:tc><w:p><w:r><w:t>Version</w:t></w:r></w:p></w:tc><w:tc><w:p><w:r><w:t>1.0</w:t></w:r></w:p></w:tc></w:tr></w:tbl><w:p><w:pPr><w:outlineLvl w:val=\"0\"/></w:pPr><w:r><w:t>First</w:t></w:r></w:p><w:p><w:r><w:t>Seen by </w:t></w:r>~:*~a</w:p>"
                                                        (docx-field-xml "AUTHOR" "Kim Writer"))
                                                '())
                                   "a"))))
      (note-holds note "#+author: %author%")
      (note-holds note "#+version: 1.0")
      (note-holds note "Seen by")
      (false (search "Kim Writer" note) "~a" note))))

(define-test (template-import docx-known-parts-stay-as-they-are)
  ;; what is known to name nobody is not touched: fields of pages and places, lists, shapes, a watermark, equations
  (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
    (dolist (xml (list (docx-field-xml "PAGE \\* MERGEFORMAT" "1") (docx-field-xml "PAGEREF _Toc123 \\h" "2")
                       (docx-field-xml "SEQ Figure \\* ARABIC" "1") (docx-field-xml "STYLEREF \"Heading 1\"" "One")
                       (docx-field-xml "HYPERLINK \"https://x.example/a\"" "a")
                       (docx-field-xml "HYPERLINK \\l \"_Toc1\"" "a")
                       "<w:lvl w:ilvl=\"0\" w:tplc=\"04090001\"><w:start w:val=\"1\"/><w:numFmt w:val=\"bullet\"/><w:lvlText w:val=\"%1)\"/><w:lvlJc w:val=\"left\"/><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hint=\"default\"/><w:color w:val=\"C0FFEE\" w:themeColor=\"accent1\" w:themeShade=\"BF\"/><w:lang w:val=\"sv-SE\"/></w:rPr></w:lvl>"
                       "<w:tbl><w:tblPr><w:tblStyle w:val=\"Table Grid\"/><w:tblW w:w=\"5000\" w:type=\"pct\"/><w:tblLook w:val=\"04A0\" w:firstRow=\"1\"/></w:tblPr></w:tbl>"
                       "<v:shape id=\"PowerPlusWaterMarkObject357476642\" o:spid=\"_x0000_s2049\" type=\"#_x0000_t136\" style=\"position:absolute;margin-left:0;width:412pt;mso-position-horizontal:center\" o:allowincell=\"f\" fillcolor=\"silver\" stroked=\"f\"><v:fill opacity=\".5\"/><v:textpath style=\"font-size:1pt\" string=\"DRAFT\"/><v:f eqn=\"sum @0 0 10800\"/><v:path o:connecttype=\"custom\" o:connectlocs=\"@9,0;@10,10800\" textboxrect=\"0,0,21600,21600\"/></v:shape>"
                       "<a:xfrm rot=\"5400000\"><a:off x=\"0\" y=\"0\"/><a:ext cx=\"914400\" cy=\"914400\"/></a:xfrm><a:prstGeom prst=\"roundRect\"><a:avLst><a:gd name=\"adj\" fmla=\"val 16667\"/></a:avLst></a:prstGeom><a:ln w=\"9525\"><a:solidFill><a:schemeClr val=\"accent1\"/></a:solidFill></a:ln>"
                       "<wp:positionH relativeFrom=\"column\"><wp:align>center</wp:align></wp:positionH><wp:positionV relativeFrom=\"page\"><wp:posOffset>-914400</wp:posOffset></wp:positionV>"
                       "<m:oMath><m:nary><m:naryPr><m:chr m:val=\"∑\"/><m:limLoc m:val=\"undOvr\"/></m:naryPr><m:e><m:r><m:rPr><m:sty m:val=\"p\"/></m:rPr><m:t>x</m:t></m:r></m:e></m:nary></m:oMath>"))
      (is string= xml (tuatara.defaults::docx-import-known (tuatara.defaults::docx-import-form-fields xml))))
    (is eq '() (tuatara.defaults::template-import-taken tuatara.defaults::*template-import*))))

(define-test (template-import fields-found-once-changes-are-accepted)
  ;; a field typed with tracking on is a field, and a paragraph that was once a heading is none
  (with-test-directory (dir)
    (let ((note (import-docx-into
                 dir (docx-of (merge-pathnames "c.docx" dir)
                              "<w:p><w:ins w:id=\"1\" w:author=\"A\"><w:r><w:t>[Enter name]</w:t></w:r></w:ins></w:p><w:p><w:r><w:t>Version: </w:t></w:r><w:ins w:id=\"2\"><w:r><w:t>1.0</w:t></w:r></w:ins></w:p><w:p><w:pPr><w:pPrChange w:id=\"3\"><w:pPr><w:pStyle w:val=\"Heading1\"/></w:pPr></w:pPrChange></w:pPr><w:r><w:t>Plain now</w:t></w:r></w:p>"
                              '())
                 "c"))
          (document (tuatara.io:file-text (format nil "~at/c/word/document.xml" (namestring dir)))))
      (false (search "[Enter name]" document))
      (true (search "{{{version}}}" document) "~a" document)
      (true (search "Plain now" document))
      (false (search "Plain now" (tuatara.io:file-text note))))
    ;; what was deleted before an OpenDocument text's cover does not make the cover a part of the text
    (import-odt-into dir (write-odt-parts dir "o" `(("content.xml" . ,(odt-content-xml "<text:tracked-changes><text:changed-region text:id=\"c\"><text:deletion><text:h>Gone</text:h></text:deletion></text:changed-region></text:tracked-changes><text:p>Cover words</text:p><text:p>[Enter name]</text:p><text:h>One</text:h>"))))
                     "o")
    (let ((content (odt-made-part dir "o" "content.xml")))
      (true (search "Cover words" content) "~a" content)
      (false (search "[Enter name]" content))
      (false (search "Gone" content)))))

(define-test (template-import docx-control-around-a-cell-keeps-the-row-whole)
  ;; a control around a cell has its place in the cell; one around a row is no field, those in it are
  (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
    (flet ((control (name inside)
             (format nil "<w:sdt><w:sdtPr><w:tag w:val=\"~a\"/></w:sdtPr><w:sdtContent>~a</w:sdtContent></w:sdt>" name
                     inside)))
      (is string= (format nil "<w:tbl><w:tr>~a</w:tr></w:tbl>"
                          (control "ver" "<w:tc><w:tcPr><w:tcW w:w=\"9\"/></w:tcPr><w:p><w:r><w:t>{{{ver}}}</w:t></w:r></w:p></w:tc>"))
          (tuatara.defaults::docx-import-controls
           (format nil "<w:tbl><w:tr>~a</w:tr></w:tbl>"
                   (control "ver" "<w:tc><w:tcPr><w:tcW w:w=\"9\"/></w:tcPr><w:p><w:r><w:t>1.0</w:t></w:r></w:p><w:p/></w:tc>"))))
      (is string= (control "row" (format nil "<w:tr><w:tc><w:p>~a</w:p></w:tc></w:tr>"
                                         (control "who" "<w:r><w:t>{{{who}}}</w:t></w:r>")))
          (tuatara.defaults::docx-import-controls
           (control "row" (format nil "<w:tr><w:tc><w:p>~a</w:p></w:tc></w:tr>"
                                  (control "who" "<w:r><w:t>Kim</w:t></w:r>"))))))))

(define-test (template-import picture-beside-a-label-kept)
  ;; a cell that shows a picture is no empty value to fill in, in either format
  (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
    (flet ((row (label value) (format nil "<w:tr><w:tc><w:p><w:r><w:t>~a</w:t></w:r></w:p></w:tc><w:tc><w:p><w:r>~a</w:r></w:p></w:tc></w:tr>" label value)))
      (let ((made (tuatara.defaults::docx-import-rows
                   (format nil "<w:tbl>~a~a</w:tbl>" (row "Logo" "<w:drawing><a:blip/></w:drawing>")
                           (row "Version" "<w:t>1</w:t>")))))
        (true (search "<w:drawing><a:blip/></w:drawing>" made))
        (true (search "{{{version}}}" made)))))
  (with-test-directory (dir)
    (flet ((row (label value) (format nil "<table:table-row><table:table-cell><text:p>~a</text:p></table:table-cell><table:table-cell><text:p>~a</text:p></table:table-cell></table:table-row>" label value)))
      (import-odt-into dir (write-odt-parts dir "o" `(("content.xml" . ,(odt-content-xml (format nil "<table:table>~a~a</table:table><text:h>One</text:h>" (row "Logo" "<draw:frame draw:name=\"mark\"/>") (row "Version" "1"))))))
                       "o")
      (let ((content (odt-made-part dir "o" "content.xml")))
        (true (search "<draw:frame draw:name=\"frame_1\"/>" content) "~a" content)
        (true (search "{{{version}}}" content))))))

(define-test (template-import docx-styles-known-by-name)
  ;; the title, the contents and the headings are told by what their styles are called, whatever their ids
  (with-test-directory (dir)
    (flet ((style (id name properties)
             (format nil "<w:style w:type=\"paragraph\" w:styleId=\"~a\"><w:name w:val=\"~a\"/>~a</w:style>" id name
                     properties))
           (p (style text)
             (format nil "<w:p><w:pPr><w:pStyle w:val=\"~a\"/></w:pPr><w:r><w:t>~a</w:t></w:r></w:p>" style text)))
      (let* ((source (write-docx-parts
                      (merge-pathnames "s.docx" dir)
                      `(("word/document.xml" . ,(format nil "<w:document ~a><w:body>~a~a~a~a</w:body></w:document>"
                                                        *docx-report-w*
                                                        (p "Rubrik" "My report") (p "Innehll1" "One 1")
                                                        "<w:p><w:pPr><w:pStyle w:val=\"Rubrik1\"/></w:pPr></w:p><w:p><w:r><w:t>Still the cover</w:t></w:r></w:p>"
                                                        (p "Rubrik1" "One")))
                        ("word/_rels/document.xml.rels" . ,(docx-relations '("s" "styles" "styles.xml")))
                        ("word/styles.xml" . ,(format nil "<w:styles ~a>~a~a~a</w:styles>" *docx-report-w*
                                                      (style "Rubrik" "Title" "") (style "Innehll1" "toc 1" "")
                                                      (style "Rubrik1" "heading 1"
                                                             "<w:rPr><w:b/><w:sz w:val=\"40\"/></w:rPr>"))))))
             (note (tuatara.io:file-text (import-docx-into dir source "s")))
             (document (tuatara.io:file-text (format nil "~at/s/word/document.xml" (namestring dir))))
             (latex (tuatara.io:file-text (format nil "~at/s.tex" (namestring dir)))))
        (dolist (kept '("{{{title}}}" "{{{contents}}}" "Still the cover"))
          (true (search kept document) "~a in ~a" kept document))
        (note-holds note "#+title: My report")
        (true (search "\\titleformat{\\section}{\\fontsize{20}{24}" latex) "~a" latex)))))

(define-test (template-import docx-page-numbers-however-written)
  ;; a page number written as a field in runs is one in the LaTeX half; words that look like its mark are words
  (flet ((field (name) (format nil "<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText> ~a </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>1</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r>" name)))
    (is string= "Page \\thepage{} of \\pageref{LastPage}"
        (tuatara.defaults::docx-import-latex-text
         (format nil "<w:p><w:r><w:t>Page </w:t></w:r>~a<w:r><w:t> of </w:t></w:r>~a</w:p>" (field "PAGE")
                 (field "NUMPAGES"))))
    (false (search "thepage"
                   (tuatara.defaults::docx-import-latex-text "<w:p><w:r><w:t>Write @@PAGE@@ here</w:t></w:r></w:p>")))))

(define-test (template-import import-writes-over-nothing-made-meanwhile)
  ;; a file made while the document was read is left as it is, and nothing is written
  (with-test-directory (dir)
    (let ((theirs (namestring (merge-pathnames "n.org" dir))) (ours (namestring (merge-pathnames "t/a.xml" dir))))
      (tuatara.io:replace-file theirs "theirs")
      (fail (tuatara.defaults::template-import-commit (list (namestring (merge-pathnames "t/" dir)) theirs)
                                                      (list (cons ours "a") (cons theirs "ours")))
            'error)
      (is string= "theirs" (tuatara.io:file-text theirs))
      (false (probe-file ours)))))

(define-test (template-import import-stopped-part-way-leaves-nothing)
  ;; an import that fails or is stopped while it writes takes away what it wrote, and can be done again; what is not
  ;; its own stays
  (dolist (stopped '(nil t))
    (with-test-directory (dir)
      (flet ((path (name) (namestring (merge-pathnames name dir))))
        (tuatara.io:replace-file (path "theirs.org") "theirs")
        (let ((places (list (path "t/") (path "n.org") (path "n-media/")))
              (files (list (cons (path "t/word/a.xml") "a") (cons (path "n-media/p.png") "p") (cons (path "n.org") "note")))
              (writes 0) (there '()))
          (sb-int:encapsulate 'tuatara.defaults::template-import-write 'part-way
                              (lambda (f &rest arguments)
                                (when (= (incf writes) 3)
                                  (setf there (list (probe-file (path "t/word/a.xml")) (probe-file (path "n-media/p.png"))))
                                  (if stopped (throw 'stopped :stopped) (error "The disk is full")))
                                (apply f arguments)))
          (unwind-protect
               (if stopped
                   (is eq :stopped (catch 'stopped (tuatara.defaults::template-import-commit places files)))
                   (fail (tuatara.defaults::template-import-commit places files) 'error))
            (sb-int:unencapsulate 'tuatara.defaults::template-import-write 'part-way))
          (true (every #'identity there))
          (dolist (place places)
            (false (tuatara.io:path-stamp place :follow nil :failure nil) "~a" place))
          (is string= "theirs" (tuatara.io:file-text (path "theirs.org")))
          (tuatara.defaults::template-import-commit places files)
          (is string= "note" (tuatara.io:file-text (path "n.org"))))))))

(define-test (template-import styles-and-relations-added-to-any-part)
  ;; what is added to a part whose root closes itself stands within it; a part with no such root is refused
  (is string= "<Relationships xmlns=\"x\"><R/></Relationships>"
      (tuatara.defaults::template-merge-into "<Relationships xmlns=\"x\"/>" "</Relationships>" "<R/>"))
  (fail (tuatara.defaults::template-merge-into "<other/>" "</Relationships>" "<R/>") 'error)
  ;; a template with no styles is given them with their type
  (with-test-directory (dir)
    (write-docx-template (merge-pathnames "t/" dir) "<w:p><w:r><w:t>{{{body}}}</w:t></w:r></w:p>")
    (delete-file (merge-pathnames "t/word/styles.xml" dir))
    (dolist (name '("t/[Content_Types].xml" "t/word/_rels/document.xml.rels"))
      (let ((path (uiop:parse-native-namestring (concatenate 'string (namestring dir) name))))
        (alexandria:write-string-into-file
         (cl-ppcre:regex-replace-all "<(?:Override|Relationship) [^>]*styles[^>]*>"
                                     (alexandria:read-file-into-string path) "")
         path :if-exists :supersede)))
    (true (cl-ppcre:scan "PartName=\"/word/styles\\.xml\"[^>]*wordprocessingml\\.styles\\+xml"
                         (archive-part (docx-from-made-template dir) "[Content_Types].xml")))))

(define-test (odt-templates odt-conditions-in-headings)
  ;; the marks of a condition may stand in headings, as they may in Word
  (with-test-directory (dir)
    (ensure-directories-exist (merge-pathnames "o-odt/" dir))
    (alexandria:write-string-into-file
     (odt-content-xml "<text:h>{{{#unit}}}</text:h><text:p>For the unit</text:p><text:h>{{{/unit}}}</text:h><text:p>{{{body}}}</text:p>")
     (merge-pathnames "o-odt/content.xml" dir))
    (let ((content (archive-part (tuatara.defaults::org-odt-document (format nil "#+template: ./o~%Words.~%")
                                                                     :file (namestring (merge-pathnames "note.org"
                                                                                                        dir)))
                                 "content.xml")))
      (false (search "For the unit" content))
      (true (search "Words." content)))))

(define-test (template-import template-places-read-in-time)
  ;; the pattern of a place is made once, not at each place read
  (true (< (least-seconds (lambda () (dotimes (i 10000) (tuatara.defaults::template-place "{{{author}}}")))) 0.1)))

(define-test (template-import docx-text-longer-than-a-note-cut)
  ;; a document of more words than a note may hold is imported, its text cut and said to be
  (with-test-directory (dir)
    (let* ((tuatara.defaults::*office-note-size-limit* 500)
           (source (docx-of (merge-pathnames "l.docx" dir) "" '()))
           (parts `(("word/document.xml"
                     . ,(format nil "<w:document ~a><w:body>~a~{<w:p><w:r><w:t>Line ~d of the text.</w:t></w:r></w:p>~}</w:body></w:document>"
                                *docx-report-w* (docx-test-paragraph "One" "<w:outlineLvl w:val=\"0\"/>")
                                (loop for n below 100 collect n))))))
      (write-docx-parts source parts)
      (let ((note (tuatara.io:file-text (import-docx-into dir source "l"))))
        (note-holds note "Line 0 of the text." "The rest is left out")
        (false (search "Line 99 " note))))))
