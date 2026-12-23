;;;; lisp/org/docx-templates.lisp --- Word templates: a Word document of one's own, its places filled by a note.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A Word template is the Word half of a template whose LaTeX half makes the
;;;; PDF: the note's #+template: NAME names both. It is a Word document
;;;; unpacked, its parts as files in a directory, ~/.config/tuatara/docx-templates/NAME/
;;;; (word/document.xml, word/styles.xml, its header, footer and pictures), so
;;;; that it can be kept as text and written from an Org note's blocks. Its
;;;; text has places as a LaTeX template has: {{{KEY}}} for the value of the
;;;; note's #+KEY: line, {{{KEY:raw}}} as written, {{{body}}} alone in a
;;;; paragraph for the note's text, {{{contents}}} alone in one for its
;;;; contents, {{{KEY:path}}} alone in one for a picture,
;;;; and {{{#KEY}}}...{{{/KEY}}} or {{{^KEY}}}...{{{/KEY}}} around what is kept
;;;; only when KEY has a value or has none, within a paragraph, around
;;;; paragraphs, or anywhere in a table's row for the whole row. A place Word
;;;; has split among runs of different looks is found all the same. The
;;;; template's styles, page, header and footer are kept; Tuatara adds the
;;;; styles, lists, footnotes and pictures the note needs.

(in-package #:tuatara.defaults)

(defun docx-templates-directory ()
  "Where your Word templates are: docx-templates/ in the configuration
directory (~/.config/tuatara/docx-templates/), each a directory NAME/."
  (config-path "docx-templates/"))

(defun docx-template-directory (value directory)
  "The directory of the Word half of the template VALUE names, a note's
#+template: in DIRECTORY (TEMPLATE-HALF-DIRECTORY), or NIL when there is none."
  (template-half-directory value directory (docx-templates-directory) "word/document.xml"))

;;; The text of runs

(defun docx-xml-text (xml)
  "The text of the runs in XML, the w:t elements' joined."
  (with-output-to-string (s)
    (cl-ppcre:do-register-groups (text) ("<w:t(?:\\s[^>]*)?>([^<]*)</w:t>" xml)
                                 (write-string (xml-text-value text) s))))

;;; Filling a paragraph whose places Word may have split among runs

(defun docx-run-items (paragraph)
  "The parts of PARAGRAPH's XML after its properties, each (KIND XML TEXT
PROPERTIES): :TEXT for a run of text alone (its text, its w:rPr), :OTHER for
anything else (a bookmark, a field, a picture), its text empty; as a second
value the paragraph's opening tag and properties, as a third its closing tag."
  (let* ((open-end (1+ (position #\> paragraph)))
         (close (- (length paragraph) (length "</w:p>")))
         (ppr (xml-element paragraph "w:pPr" :start open-end :end close))
         (start (if ppr (cdr ppr) open-end))
         (items (loop for (name . element) in (xml-top-elements paragraph start close)
                      collect (let* ((xml (subseq paragraph (car element) (cdr element)))
                                     (rpr (let ((r (xml-element xml "w:rPr"))) (and r (subseq xml (car r) (cdr r)))))
                                     (inner (and (string= name "w:r")
                                                 (cl-ppcre:regex-replace-all
                                                  "<w:rPr>.*?</w:rPr>|<w:rPr/>|<w:lastRenderedPageBreak/>" xml ""))))
                                (if (and inner
                                         (cl-ppcre:scan
                                          "^<w:r(?:\\s[^>]*)?>(?:<w:t(?:\\s[^>]*)?>[^<]*</w:t>|<w:t/>)*</w:r>$" inner))
                                    (list :text xml (docx-xml-text xml) rpr)
                                    (list :other xml "" nil))))))
    (values items (subseq paragraph 0 start) "</w:p>")))

(defun docx-with-properties (runs properties)
  "RUNS, as DOCX-RUN writes them, each given PROPERTIES (a run's w:rPr from a
template) when it has none of its own."
  (if (null properties)
      runs
      (let ((replacement (format nil "<w:r>~a" properties)))
        (cl-ppcre:regex-replace-all "<w:r>(?!<w:rPr>)" runs (lambda (match) (declare (ignore match)) replacement)
                                    :simple-calls t))))

(defun docx-fill-text (text properties)
  "TEXT of a template, its places and the conditions within it filled, as runs
looking as PROPERTIES says. A condition whose end is in another cell or
paragraph, kept or not by its row or run of paragraphs already
\(OFFICE-KEEP-ROWS), has its mark alone dropped."
  (with-output-to-string (out)
    (map-template-text
     text
     (lambda (words) (write-string (docx-with-properties (docx-run words) properties) out))
     (lambda (place)
       (let ((*template-date-format* (or (getf place :date) *template-date-format*))
             (size (getf place :size)))
         (write-string (docx-with-properties
                        (or (apply #'office-field (getf place :name) (getf place :way)
                                   (and size (list (first size) (office-length (second size)))))
                            "")
                        properties)
                       out)))
     #'office-has-value-p
     :unclosed :skip)))

(defun docx-fill-controls (paragraph)
  "PARAGRAPH with the places in its content controls (w:sdt, Word's fields)
filled, the controls kept: no longer showing their placeholder, a date
written in its control's format and the control set to it."
  (if (not (search "<w:sdt" paragraph))
      paragraph
      (xml-replace-elements
       paragraph "w:sdt"
       (lambda (xml)
         (let ((content (xml-element xml "w:sdtContent")))
           (if (or (null content) (not (search "{{{" xml :start2 (car content))))
               xml
               (let* ((properties (subseq xml 0 (car content)))
                      (inner (xml-element-inside xml content))
                      (*template-date-format* (xml-value properties "w:dateFormat"))
                      (filled (let ((p (docx-fill-paragraph (concatenate 'string "<w:p>" inner "</w:p>"))))
                                (subseq p (length "<w:p>") (- (length p) (length "</w:p>"))))))
                 (format nil "~a<w:sdtContent>~a</w:sdtContent></w:sdt>"
                         (cl-ppcre:regex-replace-all "<w:showingPlcHdr/>" properties "") filled)))))
       :start (1+ (position #\> paragraph)))))

(defun docx-fill-paragraph (paragraph)
  "PARAGRAPH, a w:p of a template, its places filled: each place, wherever it
is split among runs, replaced by what it stands for in the look of the run it
begins in, those in its content controls too (DOCX-FILL-CONTROLS); a
condition's marker left alone in a paragraph (its other end elsewhere) taken
away."
  (if (uiop:string-suffix-p paragraph "/>")
      ;; an empty paragraph, <w:p/>, has nothing to fill
      paragraph
      (let ((paragraph (docx-fill-controls paragraph)))
        (multiple-value-bind (items head tail) (docx-run-items paragraph)
          (let ((text (format nil "~{~a~}" (mapcar #'third items))))
            (cond ((not (search "{{{" text)) paragraph)
                  ;; each place within one run: each run filled in its own look, the label's and the value's apart
                  ((every (lambda (item)
                            (let ((item-text (third item)))
                              (and (= (search-count "{{{" item-text) (search-count "}}}" item-text))
                                   (not (cl-ppcre:scan "\\{\\{\\{[#^/]" item-text)))))
                          items)
                   (with-output-to-string (out)
                     (write-string head out)
                     (dolist (item items)
                       (write-string (if (and (eq (first item) :text) (search "{{{" (third item)))
                                         (docx-fill-text (third item) (fourth item))
                                         (second item))
                                     out))
                     (write-string tail out)))
                  ;; else the runs of text, joined into one in the first one's look, the rest kept around them
                  (t
                   (let ((properties (fourth (find :text items :key #'first)))
                         (written nil))
                     (with-output-to-string (out)
                       (write-string head out)
                       (dolist (item items)
                         (if (eq (first item) :other)
                             (write-string (second item) out)
                             (unless written
                               (write-string (docx-fill-text text properties) out)
                               (setf written t))))
                       (write-string tail out))))))))))

;;; Filling a template's XML

(defun docx-fill-xml (xml)
  "XML, a template's part, its places filled (rows, runs of paragraphs, then
each paragraph); a paragraph holding only {{{body}}} as *OFFICE-BODY-MARK*, one
holding only {{{NAME:path}}} as that picture."
  (xml-replace-elements
   (office-keep-blocks (office-keep-rows xml "w:tr" #'docx-xml-text) "w:p" #'docx-xml-text) "w:p"
   (lambda (paragraph-xml)
     (let ((text (string-trim '(#\Space #\Tab) (docx-xml-text paragraph-xml))))
       (concatenate
        'string
        ;; the note's text and contents begin a page when the paragraph that held them did
        (if (and (member text '("{{{body}}}" "{{{contents}}}") :test #'string=)
                 (search "<w:pageBreakBefore/>" paragraph-xml))
            "<w:p><w:r><w:br w:type=\"page\"/></w:r></w:p>"
            "")
        (multiple-value-bind (name way size) (office-place text)
          (cond ((string= text "{{{body}}}") *office-body-mark*)
                ;; the contents, unless #+OPTIONS: toc:nil leaves them out
                ((string= text "{{{contents}}}")
                 (let ((depth (org-export-contents-depth))) (if depth (docx-contents depth) "")))
                ((and name (eq way :path))
                 (let ((picture (apply #'office-field name :path size)))
                   (if picture
                       (multiple-value-bind (items head tail) (docx-run-items paragraph-xml)
                         (declare (ignore items))
                         (concatenate 'string head picture tail))
                       "")))
                (t (docx-fill-paragraph paragraph-xml)))))))))

(defun docx-header-part-p (name)
  "True when NAME, a part of a Word template, is one of its headers or
footers (word/header1.xml), in any case."
  (and (cl-ppcre:scan "(?i)^word/(header|footer)\\d*\\.xml$" name) t))

(defun docx-template-text (parts)
  "The text of the template PARTS' document, headers and footers, together,
where its places are."
  (format nil "~{~a~^ ~}"
          (loop for (name) in parts
                when (or (string= name "word/document.xml") (docx-header-part-p name))
                collect (docx-xml-text (template-part-text parts name)))))

;;; The template's parts with what the note needs

(defun docx-template-section (document)
  "Set the page of the document being written from the template's DOCUMENT
\(its last w:sectPr): its header and footer references, its size and margins,
and the width its text has."
  (let ((sections (xml-elements document "w:sectPr")))
    (when sections
      (let* ((section (subseq document (car (car (last sections))) (cdr (car (last sections)))))
             (references (format nil "~{~a~}" (mapcar (lambda (e) (subseq section (car e) (cdr e)))
                                                      (append (xml-elements section "w:headerReference")
                                                              (xml-elements section "w:footerReference")))))
             (size (xml-element section "w:pgSz"))
             (margins (xml-element section "w:pgMar"))
             (page (concatenate 'string
                                (if size (subseq section (car size) (cdr size)) "")
                                (if margins (subseq section (car margins) (cdr margins)) ""))))
        (setf (docx-section *office-document*)
              (list :references references :page page :title-page (and (search "<w:titlePg" section) t)))
        (let ((width (docx-page-number page "w:pgSz" "w:w"))
              (left (docx-page-number page "w:pgMar" "w:left"))
              (right (docx-page-number page "w:pgMar" "w:right")))
          (when (and width left right)
            (setf (docx-text-width *office-document*) (- width left right))))))))

(defun docx-template-start (parts)
  "Make the document being written fit the template PARTS: its page, its
text's size (*OFFICE-BASE-SIZE*) and its font's width (*OFFICE-CHARACTER-RATIO*),
its lists numbered above the template's own, its pictures named apart from
the template's."
  (docx-template-section (or (template-part-text parts "word/document.xml") ""))
  (let ((design (template-design parts :digits t)))
    ;; the margins of its table style's cells, or of its plain tables', Word's 108 when it says none
    (when (getf design :table-style)
      (let ((styles (or (template-part-text parts "word/styles.xml") "")))
        (setf (getf design :cell-margin)
              (or (loop for id in (list (getf design :table-style) "TableNormal")
                        for at = (search (format nil "w:styleId=\"~a\"" id) styles)
                        for end = (and at (search "</w:style>" styles :start2 at))
                        for found = (and end
                                         (nth-value 1 (cl-ppcre:scan-to-strings
                                                       "(?s)<w:tblCellMar>.*?<w:(?:left|start) w:w=\"(\\d+)\""
                                                       (subseq styles at end))))
                        when found return (parse-integer (aref found 0)))
                  108))))
    ;; the levels its bullets and numbers define: a list deeper than they go numbered by Tuatara
    (let ((numbering (or (template-part-text parts "word/numbering.xml") "")))
      (dolist (key '(:bullets :numbers))
        (let ((id (getf design key)))
          (when id
            (let* ((at (search (format nil "w:abstractNumId=\"~a\"" id) numbering))
                   (end (and at (search "</w:abstractNum>" numbering :start2 at))))
              (setf (getf design (if (eq key :bullets) :bullet-levels :number-levels))
                    (and end
                         (mapcar #'parse-integer
                                 (cl-ppcre:all-matches-as-strings "(?<=<w:lvl w:ilvl=\")\\d+"
                                                                  (subseq numbering at end))))))))))
    (setf (docx-design *office-document*) design))
  ;; its text's size, what the sizes of tables and code are parts of
  (let ((size (nth-value 1
                         (cl-ppcre:scan-to-strings "(?s)<w:rPrDefault>.*?<w:sz w:val=\"(\\d+)\""
                                                   (or (template-part-text parts "word/styles.xml") "")))))
    (when size (setf *office-base-size* (parse-integer (aref size 0)))))
  ;; its font's width, a monospaced one installed here measured
  (let ((font (nth-value 1
                         (cl-ppcre:scan-to-strings "(?s)<w:rPrDefault>.*?<w:rFonts[^>]*w:ascii=\"([^\"]+)\""
                                                   (or (template-part-text parts "word/styles.xml") "")))))
    (setf *office-character-ratio* (or (and font (font-character-ratio (aref font 0))) 3/5)))
  (let ((numbering (template-part-text parts "word/numbering.xml")) (top 2))
    (when numbering
      (cl-ppcre:do-register-groups (id) ("w:(?:abstractNumId|numId)=\"(\\d+)\"" numbering)
                                   (setf top (max top (parse-integer id)))))
    (setf (docx-list-base *office-document*) (1+ top)
          ;; named apart from the template's own pictures, when it has any
          (docx-media-prefix *office-document*)
          (if (find-if (lambda (part) (uiop:string-prefix-p "word/media/" (car part))) parts)
              "tuatara-image"
              "image"))))

(defun docx-template-document (parts body)
  "The document part of a Word document made from the template PARTS, BODY the
note's text written: the template's document filled, BODY in its place, the
text's own last section in place of the template's last when a break ends it and
nothing follows it in the template. With sections in the text, the first page
the first section's, and what follows columns going on on their page."
  (let* ((document (docx-fill-xml (template-part-text parts "word/document.xml")))
         ;; the text's own last section, when a break ends it and nothing follows it in the template,
         ;; in place of the template's last (no empty section after it)
         (last nil)
         (document (let ((at (search *office-body-mark* document)))
                     (if at
                         (let* ((after (subseq document (+ at (length *office-body-mark*))))
                                (final (search "<w:sectPr" after)))
                           (multiple-value-bind (folded section) (docx-fold-last-break body)
                             (if (and section final (not (cl-ppcre:scan "<w:p[\\s>]" (subseq after 0 final))))
                                 (let ((end (+ (search "</w:sectPr>" after :start2 final) (length "</w:sectPr>"))))
                                   (setf last t)
                                   (concatenate 'string (subseq document 0 at) folded (subseq after 0 final) section
                                                (subseq after end)))
                                 (concatenate 'string (subseq document 0 at) body after))))
                         document))))
    ;; sections in the text: the first page is the first section's, not the last's, and the text
    ;; after columns goes on on their page, the columns balanced, not on a new one; after pages
    ;; turned sideways, on a page of its own (the type Word takes when none is given); a template
    ;; with no page of its own, its last w:sectPr a break's inside a paragraph, is left as it is
    (let ((final (search "<w:sectPr" document :from-end t)))
      (if (and (getf (docx-section *office-document*) :broken) (not last) final
               (> final (or (search "</w:p>" document :from-end t) -1)))
          (let* ((last final)
                 (section (cl-ppcre:regex-replace-all "<w:type(?:\\s[^>]*)?/>"
                                                      (cl-ppcre:regex-replace "<w:titlePg(?:\\s[^>]*)?/>"
                                                                              (subseq document last) "")
                                                      ""))
                 (at (or (search "<w:pgSz" section) (search "</w:sectPr>" section))))
            (concatenate 'string (subseq document 0 last)
                         (subseq section 0 at)
                         (if (eq (getf (docx-section *office-document*) :start :continuous) :continuous)
                             "<w:type w:val=\"continuous\"/>" "")
                         (subseq section at)))
          document))))

(defun docx-template-styles (parts)
  "The styles of a Word document made from the template PARTS: its own, with
Tuatara's added where it has none of that name."
  (let ((ours (docx-styles (chosen-fonts)))
        (theirs (template-part-text parts "word/styles.xml")))
    (if (or (null theirs) (string= theirs ours))
        ours
        (template-merge-into theirs "</w:styles>"
                         (format nil "~{~a~}"
                                 (loop for (s . e) in (xml-elements ours "w:style")
                                       for style = (subseq ours s e)
                                       for id = (nth-value 1 (cl-ppcre:scan-to-strings "w:styleId=\"([^\"]+)\"" style))
                                       unless (and id (search (format nil "w:styleId=\"~a\"" (aref id 0)) theirs))
                                       collect style))))))

(defun docx-template-numbering (parts)
  "The lists of a Word document made from the template PARTS: its own with
the note's."
  (let ((theirs (template-part-text parts "word/numbering.xml")) (ours (docx-numbering)))
    (if (null theirs)
        ours
        (let ((abstracts (format nil "~{~a~}" (mapcar (lambda (e) (subseq ours (car e) (cdr e)))
                                                      (xml-elements ours "w:abstractNum"))))
              (nums (format nil "~{~a~}"
                            (mapcar (lambda (e) (subseq ours (car e) (cdr e))) (xml-elements ours "w:num")))))
          ;; Word wants every abstractNum before the first num
          (let* ((first-num (search "<w:num " theirs))
                 (with-abstracts (if first-num
                                     (concatenate 'string (subseq theirs 0 first-num) abstracts
                                                  (subseq theirs first-num))
                                     (template-merge-into theirs "</w:numbering>" abstracts))))
            (template-merge-into with-abstracts "</w:numbering>" nums))))))

(defun docx-template-footnotes (parts)
  "The footnotes of a Word document made from the template PARTS: its own
with the note's."
  (let ((theirs (template-part-text parts "word/footnotes.xml")) (ours (docx-footnotes-part)))
    (if (null theirs)
        ours
        (template-merge-into theirs "</w:footnotes>"
                         (format nil "~{~a~}" (loop for (s . e) in (xml-elements ours "w:footnote")
                                                    for note = (subseq ours s e)
                                                    unless (search "w:type=" note) collect note))))))

(defun docx-template-part-relations (parts part)
  "The relations of PART, a part of a Word document made from the template
PARTS other than its text, as a list of one part (NAME . XML): the template's
own with those to the pictures and links the note adds there; NIL when it adds
none."
  (let ((ours (docx-relations-of part))
        (name (office-relations-part part)))
    (when ours
      (list (cons name (template-merge-into (or (template-part-text parts name) (docx-relationships ""))
                                        "</Relationships>" (docx-relations-xml ours)))))))

(defun docx-template-relations (parts)
  "The relations of the document part of a Word document made from the
template PARTS: its own, with the parts of Tuatara's it lacks a relation to
and the pictures and links the note adds."
  (let* ((theirs (or (template-part-text parts "word/_rels/document.xml.rels")
                     (docx-relationships "")))
         ;; the parts of ours the template lacks a relation to, newest first as DOCX-RELATIONS-XML takes them
         (needed (remove nil
                         (list (and (not (search "/relationships/footnotes\"" theirs))
                                    (list "rIdTuataraFootnotes" "footnotes" "footnotes.xml" nil))
                               (and (not (search "/relationships/numbering\"" theirs))
                                    (list "rIdTuataraNumbering" "numbering" "numbering.xml" nil))
                               (and (not (search "/relationships/styles\"" theirs))
                                    (list "rIdTuataraStyles" "styles" "styles.xml" nil))))))
    (template-merge-into theirs "</Relationships>"
                     (concatenate 'string (docx-relations-xml needed)
                                  (docx-relations-xml (docx-relations-of "word/document.xml"))))))

(defun docx-template-types (parts)
  "The content types of a Word document made from the template PARTS: its
own (Tuatara's own template's when it has none), with those of the pictures and
parts Tuatara adds."
  (let ((theirs (or (template-part-text parts "[Content_Types].xml")
                    (template-part-text (built-in-docx-template) "[Content_Types].xml"))))
    (flet ((missing (part type)
             ;; a part's type, unless the template has one for it
             (unless (search part theirs)
               (format nil "<Override PartName=\"~a\" ~
ContentType=\"application/vnd.openxmlformats-~a+xml\"/>"
                       part type))))
      (template-merge-into theirs "</Types>"
                       (format nil "~{~a~}"
                               (remove nil
                                       (list (and (not (search "Extension=\"png\"" theirs))
                                                  "<Default Extension=\"png\" ContentType=\"image/png\"/>")
                                             (and (not (search "Extension=\"jpeg\"" theirs))
                                                  "<Default Extension=\"jpeg\" ContentType=\"image/jpeg\"/>")
                                             (missing "/word/numbering.xml" "officedocument.wordprocessingml.numbering")
                                             (missing "/word/footnotes.xml" "officedocument.wordprocessingml.footnotes")
                                             (missing "/docProps/core.xml" "package.core-properties"))))))))

(defun docx-template-other-parts (parts)
  "The parts of the template PARTS a Word document made from it takes as they
are, its headers and footers filled, each with its own relations when the
note adds pictures to it, those in place of the template's own relations of
that header; the template's design for Tuatara left out."
  (let ((made '()))
    (let ((others
           (loop for (name . octets) in parts
                 ;; what the template says of its design for Tuatara, never in the document
                 unless (string= name *template-design-file*)
                 append (if (docx-header-part-p name)
                            ;; a picture in a header is named in the header's own relations
                            (let* ((*docx-part* name)
                                   (filled (docx-fill-xml (template-part-text parts name)))
                                   (relations (docx-template-part-relations parts name)))
                              (setf made (append relations made))
                              (cons (cons name filled) relations))
                            (list (cons name octets))))))
      (remove-if (lambda (part)
                   (and (find (car part) made :key #'car :test #'string=) (not (member part made :test #'eq))))
                 others))))

(defun docx-template-package (parts body)
  "The parts of a Word document made from the template PARTS, BODY the note's
text written: the template's document filled, its styles with Tuatara's
added where it has none of that name, its lists and footnotes with the
note's, its relations and types with the pictures and links the note adds."
  (setf (org-export-refused *org-export*) (template-refused-pictures (docx-template-text parts)))
  ;; in this order: filling the document names its pictures in the relations, filling the headers adds theirs
  (let* ((document (docx-template-document parts body))
         (styles (docx-template-styles parts))
         (numbering (docx-template-numbering parts))
         (footnotes (docx-template-footnotes parts))
         (relations (docx-template-relations parts))
         (types (docx-template-types parts))
         (other-parts (docx-template-other-parts parts))
         (replaced (list (cons "[Content_Types].xml" types)
                         (cons "word/document.xml" document)
                         (cons "word/styles.xml" styles)
                         (cons "word/numbering.xml" numbering)
                         (cons "word/footnotes.xml" footnotes)
                         (cons "word/_rels/document.xml.rels" relations)
                         (cons "docProps/core.xml"
                               (docx-core (org-export-plain (org-export-title))
                                          (org-export-plain (or (org-export-keyword "AUTHOR") ""))))))
         (replaced (append replaced (docx-template-part-relations parts "word/footnotes.xml"))))
    ;; the content types first, as Word writes them; the template's other parts as they are; the note's pictures
    (append replaced
            (remove-duplicates (remove-if (lambda (part) (assoc (car part) replaced :test #'string=)) other-parts)
                               :key #'car :test #'string= :from-end t)
            (loop for (name . octets) in (reverse (docx-media *office-document*))
                  collect (cons (format nil "word/media/~a" name) octets)))))
