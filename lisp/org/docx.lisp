;;;; lisp/org/docx.lisp --- Org notes written as Word documents (.docx) by Tuatara itself.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-x org-export-docx writes the Org note of the buffer as a Word document:
;;;; the note walked as every export for a word processor walks it
;;;; (office-write.lisp), written by the methods here as Word's own XML
;;;; (WordprocessingML) in a zip archive (ZIP-OCTETS). The look is Tuatara's own
;;;; (Word's styles Normal, Heading 1 and so on), in the fonts the PDF's article
;;;; template takes, or that of a template (docx-templates.lisp).

(in-package #:tuatara.defaults)

(define-record (docx (:include office-document (back-end :docx) (called "a Word document"))
                     (:constructor make-docx ()) (:copier nil))
  "What a Word document being written gathers besides its text."
  (relations '()
             :documentation "The files and addresses the XML of DOCX names, for each part naming any (PART . RELATIONS),
each relation (ID TYPE TARGET EXTERNAL), the latest first.")
  (relation-ids (make-hash-table :test 'equal)
                :documentation "The id of each relation of DOCX by (PART TYPE TARGET) (DOCX-RELATION).")
  (drawings 0 :documentation "How many pictures DOCX shows.")
  (section '()
           :documentation "The page of DOCX, a plist, from which a section of columns takes its own: :REFERENCES,
the template's header and footer references as XML; :PAGE, its page size and margins as XML; :TITLE-PAGE, true when
its first page has a header of its own; :BROKEN, true once a section break is written; :START, how the section after
the last break begins, :CONTINUOUS or :NEXT-PAGE."))

;;; XML

(defparameter *docx-xml-declaration* "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>"
  "What every XML part of a Word document begins with.")

(defun docx-xml-part (control &rest arguments)
  "A part of a Word document: *DOCX-XML-DECLARATION*, a newline, then CONTROL
filled with ARGUMENTS as FORMAT fills it."
  (with-output-to-string (s) (apply #'docx-xml-part-to s control arguments)))

(defun docx-xml-part-to (stream control &rest arguments)
  "Write to STREAM the part DOCX-XML-PART makes of CONTROL and ARGUMENTS."
  (format stream "~a~%~?" *docx-xml-declaration* control arguments))

(defun docx-relationships (relationships)
  "A part of relationships (_rels/...rels) holding RELATIONSHIPS, Relationship elements as text."
  (docx-xml-part "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">~
~a</Relationships>"
                 relationships))

(defun docx-relations-xml (relations)
  "RELATIONS, each (ID TYPE TARGET EXTERNAL), as Relationship elements, the oldest first."
  (with-output-to-string (s)
    (dolist (r (reverse relations))
      (destructuring-bind (id type target external) r
        (format s "<Relationship Id=\"~a\" ~
Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/~a\" Target=\"~a\"~:[~; ~
TargetMode=\"External\"~]/>"
                id type (xml-escape target) external)))))

(defvar *docx-part* "word/document.xml"
  "The part of the Word document being written, whose relations what is written
names (DOCX-RELATION): its text, its footnotes, or a header or footer.")

(defun docx-relations-of (part)
  "The relations PART of the document being written has been given
\(DOCX-RELATION), the latest first."
  (cdr (assoc part (docx-relations *office-document*) :test #'string=)))

(defun docx-relation (type target &key external)
  "The id of a relation of the part being written (*DOCX-PART*) to TARGET, of
TYPE (image, hyperlink), made the first time it is asked for there: a relation
belongs to the part that names it."
  (let ((key (list *docx-part* type target)) (ids (docx-relation-ids *office-document*)))
    (or (gethash key ids)
        ;; a name of their own, so that a template's relations keep theirs
        (let ((id (format nil "rIdTuatara~d" (1+ (hash-table-count ids))))
              (entry (or (assoc *docx-part* (docx-relations *office-document*) :test #'string=)
                         (first (push (list *docx-part*) (docx-relations *office-document*))))))
          (push (list id type target external) (cdr entry))
          (setf (gethash key ids) id)))))

(defmethod office-bookmarked ((document docx) name text)
  "TEXT between Word's start and end of the bookmark NAME."
  (let ((id (incf (docx-next-bookmark document))))
    (format nil "<w:bookmarkStart w:id=\"~d\" w:name=\"~a\"/>~a<w:bookmarkEnd w:id=\"~d\"/>" id name text id)))

;;; Runs: text in one look

(defun docx-run-properties (look)
  "The w:rPr of LOOK (*OFFICE-LOOK*), in the order Word reads them; an empty string for none."
  (let ((parts (remove nil
                       (list (and (getf look :style)
                                  (format nil "<w:rStyle w:val=\"~a\"/>" (xml-escape (getf look :style))))
                             (and (getf look :code) "<w:rStyle w:val=\"VerbatimChar\"/>")
                             (and (getf look :bold) "<w:b/>")
                             (and (getf look :italic) "<w:i/>")
                             (and (getf look :strike) "<w:strike/>")
                             (and (getf look :bar) (format nil "<w:color w:val=\"~a\"/>" (docx-ink)))
                             (and (getf look :scale)
                                  (let ((size (round (* *office-base-size* (getf look :scale)))))
                                    (format nil "<w:sz w:val=\"~d\"/><w:szCs w:val=\"~d\"/>" size size)))
                             (and (getf look :underline) "<w:u w:val=\"single\"/>")
                             (and (getf look :bar)
                                  (format nil "<w:shd w:val=\"clear\" w:color=\"auto\" w:fill=\"~a\"/>" (docx-ink)))
                             (and (getf look :vert) (format nil "<w:vertAlign w:val=\"~a\"/>" (getf look :vert)))))))
    (if parts (format nil "<w:rPr>~{~a~}</w:rPr>" parts) "")))

(defun docx-run (text &optional (look *office-look*))
  "TEXT as runs in LOOK: a tab as w:tab, a line end as w:br."
  (if (zerop (length text))
      ""
      (with-output-to-string (out)
        (let ((properties (docx-run-properties look)))
          (format out "<w:r>~a" properties)
          (let ((start 0))
            (flet ((piece (end)
                     (when (< start end)
                       (format out "<w:t xml:space=\"preserve\">~a</w:t>" (xml-escape (subseq text start end))))))
              (loop for i from 0 below (length text)
                    for c = (char text i)
                    do (case c
                         (#\Tab (piece i) (write-string "<w:tab/>" out) (setf start (1+ i)))
                         (#\Newline (piece i) (write-string "<w:br/>" out) (setf start (1+ i)))))
              (piece (length text))))
          (write-string "</w:r>" out)))))

;;; Objects

(defun docx-ink ()
  "The colour of the lines, rules and links of a Word document (OFFICE-INK),
Word's own automatic colour when there is none."
  (or (office-ink) "auto"))

(defmethod office-run ((document docx) text look)
  "TEXT as Word's runs (DOCX-RUN)."
  (docx-run text look))

(defmethod office-line-break ((document docx))
  "A run holding a line end."
  "<w:r><w:br/></w:r>")

(defmethod office-linked ((document docx) target text &key external)
  "TEXT in a w:hyperlink, an address named by a relation of the part being written."
  (if external
      (format nil "<w:hyperlink r:id=\"~a\">~a</w:hyperlink>" (docx-relation "hyperlink" target :external t) text)
      (format nil "<w:hyperlink w:anchor=\"~a\">~a</w:hyperlink>" target text)))

(defmethod office-footnote ((document docx) node out)
  "The reference as a w:footnoteReference, the text among the document's footnotes."
  (let* ((*docx-part* "word/footnotes.xml")
         (definition (org-export-footnote-text
                      node
                      (lambda (inline)
                        (format nil "<w:p><w:pPr><w:pStyle w:val=\"FootnoteText\"/></w:pPr>~a</w:p>"
                                (office-objects inline)))
                      (lambda (found)
                        (with-output-to-string (s)
                          (let ((*office-paragraph-style* "FootnoteText"))
                            (office-elements found s))))))
         (id (+ 2 (length (docx-footnotes document)))))
    (push (cons id (if (and definition (search "<w:p" definition)) definition
                       (format nil "<w:p><w:pPr><w:pStyle w:val=\"FootnoteText\"/></w:pPr>~a</w:p>"
                               (or definition ""))))
          (docx-footnotes document))
    (format out "<w:r><w:rPr><w:rStyle w:val=\"FootnoteReference\"/></w:rPr><w:footnoteReference w:id=\"~d\"/></w:r>"
            id)))

;;; Pictures

(defmethod office-shown-picture ((document docx) name width height)
  "A run holding the picture in line with the text, its sizes in Word's English Metric Units."
  (let ((cx (* width 635)) (cy (round (* height 635)))
        (id (docx-relation "image" (format nil "media/~a" name)))
        (n (incf (docx-drawings document))))
    (format nil "<w:r><w:drawing><wp:inline ~
xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\" ~
xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\" distT=\"0\" distB=\"0\" distL=\"0\" ~
distR=\"0\"><wp:extent cx=\"~d\" cy=\"~d\"/>~
<wp:docPr id=\"~d\" name=\"Picture ~d\"/><a:graphic xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\">~
<a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/picture\"><pic:pic ~
xmlns:pic=\"http://schemas.openxmlformats.org/drawingml/2006/picture\">~
<pic:nvPicPr><pic:cNvPr id=\"~d\" name=\"~a\"/><pic:cNvPicPr/></pic:nvPicPr><pic:blipFill><a:blip r:embed=\"~a\"/>~
<a:stretch><a:fillRect/></a:stretch></pic:blipFill>~
<pic:spPr><a:xfrm><a:off x=\"0\" y=\"0\"/><a:ext cx=\"~d\" cy=\"~d\"/></a:xfrm><a:prstGeom prst=\"rect\"><a:avLst/>~
</a:prstGeom></pic:spPr></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r>"
            cx cy n n n name id cx cy)))

;;; Paragraphs

(defun docx-justify (side)
  "Word's name for SIDE, :LEFT, :RIGHT, :CENTRE or :JUSTIFY; NIL for NIL."
  (ecase side ((nil) nil) (:left "left") (:right "right") (:centre "center") (:justify "both")))

(defvar *docx-at-foot* nil
  "True while the paragraphs being written go in a frame at the foot of the page, as a signature does.")

(defmethod office-paragraph ((document docx) text &key style level justify keep-next page-break numbering)
  "A w:p, a heading in Word's style of its level, its properties in the order Word reads them."
  (let* ((style (if level (format nil "Heading~d" level) (or style *office-paragraph-style*)))
         (properties (remove nil (list (and style (format nil "<w:pStyle w:val=\"~a\"/>" (xml-escape style)))
                                       (and keep-next "<w:keepNext/>")
                                       (and page-break "<w:pageBreakBefore/>")
                                       (and *docx-at-foot*
                                            (format nil "<w:framePr w:w=\"~d\" w:wrap=\"around\" ~
w:vAnchor=\"margin\" w:hAnchor=\"margin\" w:yAlign=\"bottom\"/>"
                                                    (docx-text-width document)))
                                       (and numbering
                                            (format nil
                                                    "<w:numPr><w:ilvl w:val=\"~d\"/><w:numId w:val=\"~d\"/></w:numPr>"
                                                    (cdr numbering)
                                                    (car numbering)))
                                       (and *office-line-spacing*
                                            (format nil
                                                    "<w:spacing w:line=\"~d\" w:lineRule=\"auto\"/>"
                                                    (round (* 240 *office-line-spacing*))))
                                       (and (plusp *office-indent*)
                                            (not numbering)
                                            (format nil "<w:ind w:left=\"~d\"/>" *office-indent*))
                                       (and justify (format nil "<w:jc w:val=\"~a\"/>" (docx-justify justify)))))))
    (format nil "<w:p>~:[~*~;<w:pPr>~{~a~}</w:pPr>~]~a</w:p>~%" properties properties text)))

(defmethod office-side-by-side ((document docx) cells)
  "Two cells of a table without lines."
  (let ((half (floor (docx-text-width document) 2)))
    (format nil "<w:tbl><w:tblPr><w:tblW w:w=\"5000\" w:type=\"pct\"/><w:tblLayout w:type=\"fixed\"/>~
</w:tblPr><w:tblGrid><w:gridCol w:w=\"~d\"/><w:gridCol w:w=\"~d\"/></w:tblGrid><w:tr>~{<w:tc><w:tcPr><w:tcW ~
w:w=\"2500\" w:type=\"pct\"/><w:vAlign w:val=\"center\"/></w:tcPr>~a</w:tc>~}</w:tr></w:tbl>~%"
            half half cells)))

;;; Tables

(defun docx-table-borders (lines)
  "The borders of a table printing LINES (TABLE-LINES) as Word's XML, the
outer lines thicker, as the PDF's top and bottom rules are."
  (format nil "<w:tblBorders>~{<w:~a w:val=~:[\"nil\"~;\"single\" w:sz=\"~d\" w:space=\"0\" ~
w:color=\"~a\"~]/>~}</w:tblBorders>"
          (loop for (side line size) in '(("top" :top 12) ("left" :left 6) ("bottom" :bottom 12) ("right" :right 6)
                                          ("insideH" :rows 6) ("insideV" :columns 6))
                for on = (member line lines)
                collect side collect on when on collect size and collect (docx-ink))))

(defun docx-table-start (out table-style twips place borders header)
  "Write to OUT the start of a table: its properties and grid, TWIPS the width
of each column, PLACE where it stands (left, right, center), BORDERS its lines
or NIL; with TABLE-STYLE, the template's table style, its look with a header
row when HEADER is true."
  (if table-style
      ;; the template's own table style: its borders, shading and header row
      (format out "<w:tbl><w:tblPr><w:tblStyle w:val=\"~a\"/><w:tblW w:w=\"~d\" w:type=\"dxa\"/><w:jc ~
w:val=\"~a\"/>~
  ~@[~a~]<w:tblLayout w:type=\"fixed\"/><w:tblLook w:val=\"04A0\" w:firstRow=\"~:[0~;1~]\" w:lastRow=\"0\" ~
w:firstColumn=\"0\" w:lastColumn=\"0\" w:noHBand=\"0\" w:noVBand=\"1\"/></w:tblPr><w:tblGrid>~{<w:gridCol ~
w:w=\"~d\"/>~}</w:tblGrid>~%"
              (xml-escape table-style) (reduce #'+ twips) place borders header twips)
      (format out "<w:tbl><w:tblPr><w:tblW w:w=\"~d\" w:type=\"dxa\"/><w:jc w:val=\"~a\"/>~
  ~a<w:tblLayout w:type=\"fixed\"/><w:tblCellMar><w:left w:w=\"80\" w:type=\"dxa\"/><w:right w:w=\"80\" ~
w:type=\"dxa\"/></w:tblCellMar></w:tblPr><w:tblGrid>~{<w:gridCol w:w=\"~d\"/>~}</w:tblGrid>~%"
              (reduce #'+ twips) place borders twips)))

(defmethod office-write-table ((document docx) out &key widths place lines header repeat rows)
  "A w:tbl, its lines its own borders, or its style's."
  (docx-table-start out (getf (docx-design document) :table-style) widths (docx-justify place)
                    (and (listp lines) (docx-table-borders lines)) header)
  (loop for (in-header ruled cells) in rows
        do (format out "<w:tr>~:[~;<w:trPr><w:tblHeader/></w:trPr>~]" (and in-header repeat))
        (loop for cell in cells
              for width in widths
              do (format out "<w:tc><w:tcPr><w:tcW w:w=\"~d\" w:type=\"dxa\"/>~:[~*~;<w:tcBorders>~
<w:bottom w:val=\"single\" w:sz=\"6\" w:space=\"0\" w:color=\"~a\"/></w:tcBorders>~]</w:tcPr>~a</w:tc>"
                         width ruled (docx-ink) cell))
        (format out "</w:tr>~%"))
  (format out "</w:tbl>~%"))

;;; Sections and pages

(defmethod office-at-foot ((document docx) writer out)
  "Paragraphs in one frame at the foot of the page (*DOCX-AT-FOOT*)."
  (let ((*docx-at-foot* t)) (funcall writer out)))

(defmethod office-in-columns ((document docx) columns writer out)
  "A section of the page of its own."
  (write-string (docx-section-break 1) out)
  (funcall writer out)
  (write-string (docx-section-break columns) out))

(defun docx-page-number (page element attribute)
  "The number ATTRIBUTE of the ELEMENT in PAGE, a section's page XML, or NIL."
  (let ((value (xml-value page element attribute)))
    (whole-number value :digits-only t :most-digits 9)))

(defun docx-page-xml (&optional (landscape *office-landscape*))
  "The page of the document's sections as XML, its size and margins: as the
document or its template has it, or with LANDSCAPE turned sideways, its width
and height swapped (when it is upright) and said to be landscape."
  (let ((page (getf (docx-section *office-document*) :page "")))
    (if (not landscape)
        page
        (let ((width (docx-page-number page "w:pgSz" "w:w")) (height (docx-page-number page "w:pgSz" "w:h")))
          (if (and width height)
              (cl-ppcre:regex-replace "<w:pgSz\\s[^>]*?/>" page
                                      (format nil "<w:pgSz w:w=\"~d\" w:h=\"~d\" w:orient=\"landscape\"/>"
                                              (max width height) (min width height)))
              page)))))

(defmethod office-page-text-width ((document docx) landscape)
  "The page's width without its margins, as its section's XML gives them."
  (let* ((page (docx-page-xml landscape))
         (width (docx-page-number page "w:pgSz" "w:w"))
         (left (docx-page-number page "w:pgMar" "w:left"))
         (right (docx-page-number page "w:pgMar" "w:right")))
    (and width left right (- width left right))))

(defun docx-section-break (columns &key (next :continuous))
  "A paragraph ending a section of the page in COLUMNS columns, on pages as
*OFFICE-LANDSCAPE* says, begun as the section before it ended (on the same
page, or a new one after pages turned another way); the section after it
begins as NEXT says, :CONTINUOUS or :NEXT-PAGE. The first such section keeps
a first page of its own (its header and footer) when the document's page has
one."
  (let ((first (not (getf (docx-section *office-document*) :broken)))
        (start (getf (docx-section *office-document*) :start :continuous)))
    (setf (getf (docx-section *office-document*) :broken) t
          (getf (docx-section *office-document*) :start) next)
    (format nil "<w:p><w:pPr><w:sectPr>~a<w:type w:val=\"~:[nextPage~;continuous~]\"/>~a<w:cols w:num=\"~d\" ~
w:space=\"~d\"/>~:[~;<w:titlePg/>~]</w:sectPr></w:pPr></w:p>~%"
            (getf (docx-section *office-document*) :references "") (eq start :continuous) (docx-page-xml) columns
            *office-column-gap*
            (and first (getf (docx-section *office-document*) :title-page)))))

(defun docx-fold-last-break (body)
  "BODY, a document's text as XML, without the section break that ends it
when one does (nothing after it but blank space), and as a second value that
break's w:sectPr, to be the document's last section rather than an empty one
after it; BODY itself and NIL otherwise."
  (let* ((trimmed (string-right-trim '(#\Space #\Newline #\Tab) body))
         (closing "</w:sectPr></w:pPr></w:p>"))
    (if (alexandria:ends-with-subseq closing trimmed)
        (let ((start (search "<w:p><w:pPr><w:sectPr>" trimmed :from-end t)))
          (if start
              (values (subseq trimmed 0 start)
                      (subseq trimmed (+ start (length "<w:p><w:pPr>")) (- (length trimmed) (length "</w:pPr></w:p>"))))
              (values body nil)))
        (values body nil))))

(defmethod office-page-turn ((document docx))
  "The end of a section, the next from a page of its own; after columns, that
balances them on their page."
  (docx-section-break *office-columns* :next :next-page))

(defmethod office-page-break ((document docx))
  "A paragraph a line high holding a page break."
  #.(concatenate 'string "<w:p><w:pPr><w:spacing w:before=\"0\" w:after=\"0\" w:line=\"20\" w:lineRule=\"exact\"/>"
                 "</w:pPr><w:r><w:br w:type=\"page\"/></w:r></w:p>"))

(defmethod office-space ((document docx) twips)
  "An empty paragraph TWIPS high."
  (format nil "<w:p><w:pPr><w:spacing w:before=\"0\" w:after=\"0\" w:line=\"~d\" w:lineRule=\"exact\"/></w:pPr>~
</w:p>~%" (max 1 twips)))

(defmethod office-rule ((document docx))
  "An empty paragraph with a line under it."
  (format nil "<w:p><w:pPr><w:pBdr><w:bottom w:val=\"single\" w:sz=\"6\" w:space=\"1\" ~
w:color=\"~a\"/></w:pBdr></w:pPr></w:p>" (docx-ink)))

;;; The document around the text

(defparameter *docx-namespaces*
  #.(concatenate 'string "xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" "
                 "xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\" "
                 "xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\"")
  "The XML namespaces of a Word document's parts.")

(defun docx-contents (depth)
  "The contents of the document: a paragraph for each heading written of a
level up to DEPTH, its number and title linked to it, the page it is on
after a tab (a PAGEREF field, which Word and LibreOffice fill in)."
  (with-output-to-string (out)
    (format out
            "<w:p><w:pPr><w:pStyle w:val=\"TOCHeading\"/></w:pPr>~a</w:p>~%"
            (docx-run (export-language-word :contents)))
    (dolist (entry (reverse *office-contents*))
      (destructuring-bind (level number title bookmark) entry
        (when (<= level depth)
          (format out "<w:p><w:pPr><w:pStyle w:val=\"TOC~d\"/><w:tabs><w:tab w:val=\"right\" w:leader=\"dot\" ~
w:pos=\"~d\"/></w:tabs></w:pPr>~
<w:hyperlink w:anchor=\"~a\">~a<w:r><w:tab/></w:r><w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText ~
xml:space=\"preserve\"> PAGEREF ~a \\h </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r>~
<w:t>1</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:hyperlink></w:p>~%"
                  level (docx-text-width *office-document*) bookmark (docx-run (format nil "~@[~a  ~]~a" number title))
                  bookmark))))))

(defun docx-font (family)
  "The w:rFonts of the font FAMILY for every script; an empty string for NIL, Word's own."
  (if family
      (let ((family (xml-escape family)))
        (format nil "<w:rFonts w:ascii=\"~a\" w:hAnsi=\"~a\" w:cs=\"~a\" w:eastAsia=\"~a\"/>" family family family
                family))
      ""))

(defun docx-style (id name look fonts)
  "The paragraph style ID, shown as NAME, in LOOK (*OFFICE-STYLES*) as a
w:style, FONTS the families of its :FONT; its properties in the order Word
reads them."
  (destructuring-bind (&key (parent "Normal") next before after line left right align keep level font bold size) look
    (let ((paragraph (format nil "~:[~;<w:keepNext/><w:keepLines/>~]~:[~*~*~*~;<w:spacing~@[ w:before=\"~d\"~]~
~@[ w:after=\"~d\"~]~@[ w:line=\"~d\" w:lineRule=\"auto\"~]/>~]~:[~*~*~;<w:ind~@[ w:left=\"~d\"~]~
~@[ w:right=\"~d\"~]/>~]~@[<w:jc w:val=\"~a\"/>~]~@[<w:outlineLvl w:val=\"~d\"/>~]"
                             keep (or before after line) before after (and line (round (* 240 line)))
                             (or left right) left right (docx-justify align) (and level (1- level))))
          (run (format nil "~a~:[~;<w:b/>~]~:[~*~*~;<w:sz w:val=\"~d\"/><w:szCs w:val=\"~d\"/>~]"
                       (docx-font (getf fonts font)) bold size size size))
          (normal (string= id "Normal")))
      (format nil "<w:style w:type=\"paragraph\"~:[~; w:default=\"1\"~] w:styleId=\"~a\"><w:name w:val=\"~a\"/>~
~:[<w:basedOn w:val=\"~a\"/>~;~*~]~@[<w:next w:val=\"~a\"/>~]<w:qFormat/>~:[<w:pPr>~a</w:pPr>~;~*~]~
~:[<w:rPr>~a</w:rPr>~;~*~]</w:style>"
              normal id name normal parent next (string= paragraph "") paragraph (string= run "") run))))

(defun docx-styles (fonts)
  "styles.xml: the paragraph styles of *OFFICE-STYLES* and the character styles
the document uses, its text in FONTS, (MAIN SANS MONO) family names or NIL for
Word's own, in the note's language (OFFICE-LANGUAGE)."
  (destructuring-bind (main sans mono) fonts
    (with-output-to-string (s)
      (docx-xml-part-to s "<w:styles ~a>" *docx-namespaces*)
      (destructuring-bind (&key after line size) *office-text-look*
        (format s "<w:docDefaults><w:rPrDefault><w:rPr>~a<w:sz w:val=\"~d\"/><w:szCs w:val=\"~d\"/><w:lang ~
w:val=\"~a\"/></w:rPr></w:rPrDefault>~
<w:pPrDefault><w:pPr><w:spacing w:after=\"~d\" w:line=\"~d\" w:lineRule=\"auto\"/></w:pPr></w:pPrDefault>~
</w:docDefaults>" (docx-font main) size size (office-language) after (round (* 240 line))))
      (loop for (id name nil . look) in *office-styles*
            do (write-string (docx-style id name look (list :sans sans :mono mono)) s))
      (loop for (id name run) in `(("VerbatimChar" "Verbatim Char" ,(docx-font mono))
                                   ("Hyperlink" "Hyperlink" ,(format nil "<w:color w:val=\"~a\"/>" (docx-ink)))
                                   ("FootnoteReference" "footnote reference" "<w:vertAlign w:val=\"superscript\"/>"))
            do (format s "<w:style w:type=\"character\" w:styleId=\"~a\"><w:name w:val=\"~a\"/><w:rPr>~a</w:rPr>~
</w:style>" id name run))
      (format s "</w:styles>"))))

(defun docx-numbering ()
  "numbering.xml: a definition for each list written, its marks of KIND at
the level of its depth, set in as deep, counting from its start; or, where
a template says (TEMPLATE-DESIGN), the template's own bullets and
numbers, counting anew from the list's start."
  (with-output-to-string (s)
    (docx-xml-part-to s "<w:numbering ~a>" *docx-namespaces*)
    (let* ((lists (reverse (docx-lists *office-document*)))
           (design (docx-design *office-document*))
           ;; a template's own bullets and numbers for the note's lists, as it says (its tuatara.txt)
           (theirs (lambda (kind depth)
                     (case kind
                       (:bullet (and (member depth (getf design :bullet-levels)) (getf design :bullets)))
                       ((:decimal :decimal-paren)
                        (and (member depth (getf design :number-levels)) (getf design :numbers)))))))
      (dolist (entry lists)
        (destructuring-bind (id kind start depth) entry
          (unless (funcall theirs kind depth)
            (format s "<w:abstractNum w:abstractNumId=\"~d\"><w:multiLevelType w:val=\"hybridMultilevel\"/>" id)
            (dotimes (level 9)
              (multiple-value-bind (kind-name marks)
                  (ecase kind
                    (:bullet (values "bullet" (if (evenp level) "•" "–")))
                    (:none (values "none" ""))
                    (:decimal (values "decimal" (format nil "%~d." (1+ level))))
                    (:decimal-paren (values "decimal" (format nil "%~d)" (1+ level))))
                    (:lower-letter (values "lowerLetter" (format nil "%~d)" (1+ level))))
                    (:upper-letter (values "upperLetter" (format nil "%~d." (1+ level))))
                    (:lower-roman (values "lowerRoman" (format nil "%~d." (1+ level))))
                    (:upper-roman (values "upperRoman" (format nil "%~d." (1+ level)))))
                (format s "<w:lvl w:ilvl=\"~d\"><w:start w:val=\"~d\"/><w:numFmt w:val=\"~a\"/><w:lvlText ~
w:val=\"~a\"/><w:lvlJc w:val=\"left\"/><w:pPr><w:ind w:left=\"~d\" w:hanging=\"360\"/></w:pPr></w:lvl>"
                        level start kind-name marks (* 360 (+ level 2)))))
            (format s "</w:abstractNum>"))))
      (dolist (entry lists)
        (destructuring-bind (id kind start depth) entry
          (let ((abstract (funcall theirs kind depth)))
            (if abstract
                ;; the template's numbering, counting anew from the list's start at its level
                (format s "<w:num w:numId=\"~d\"><w:abstractNumId w:val=\"~a\"/><w:lvlOverride w:ilvl=\"~d\">~
<w:startOverride w:val=\"~d\"/></w:lvlOverride></w:num>"
                        id abstract depth start)
                (format s "<w:num w:numId=\"~d\"><w:abstractNumId w:val=\"~d\"/></w:num>" id id))))))
    (format s "</w:numbering>")))

(defun docx-footnotes-part ()
  "footnotes.xml: Word's separators, then each footnote written."
  (with-output-to-string (s)
    (docx-xml-part-to s "<w:footnotes ~a>~
<w:footnote w:type=\"separator\" w:id=\"0\"><w:p><w:r><w:separator/></w:r></w:p></w:footnote>~
<w:footnote w:type=\"continuationSeparator\" w:id=\"1\"><w:p><w:r><w:continuationSeparator/></w:r></w:p>~
</w:footnote>"
                      *docx-namespaces*)
    (dolist (note (reverse (docx-footnotes *office-document*)))
      (let ((xml (cdr note))
            (mark (concatenate 'string "<w:r><w:rPr><w:rStyle w:val=\"FootnoteReference\"/></w:rPr>"
                               "<w:footnoteRef/></w:r><w:r><w:t xml:space=\"preserve\"> </w:t></w:r>")))
        ;; the reference mark before the footnote's own text: in its first paragraph when that is where the
        ;; text starts, else (a table or a list) in a paragraph of its own
        (format s "<w:footnote w:id=\"~d\">~a</w:footnote>" (car note)
                (if (uiop:string-prefix-p "<w:p><w:pPr>" xml)
                    (let ((at (search "</w:pPr>" xml)))
                      (concatenate 'string (subseq xml 0 at) "</w:pPr>" mark (subseq xml (+ at 8))))
                    (concatenate 'string "<w:p><w:pPr><w:pStyle w:val=\"FootnoteText\"/></w:pPr>" mark "</w:p>"
                                 xml)))))
    (format s "</w:footnotes>")))

(defun docx-core (title author)
  "docProps/core.xml: the document's TITLE and AUTHOR as plain text, what they
hide left out ([redacted])."
  (docx-xml-part "<cp:coreProperties ~
xmlns:cp=\"http://schemas.openxmlformats.org/package/2006/metadata/core-properties\" ~
xmlns:dc=\"http://purl.org/dc/elements/1.1/\"><dc:title>~a</dc:title><dc:creator>~a</dc:creator></cp:coreProperties>"
                 (xml-escape title) (xml-escape author)))

(defun docx-place-paragraph (name &optional style)
  "A paragraph of a Word template holding the place NAME ({{{body}}}) alone, in the style STYLE when it is given."
  (format nil "<w:p>~@[<w:pPr><w:pStyle w:val=\"~a\"/></w:pPr>~]<w:r><w:t>{{{~a}}}</w:t></w:r></w:p>" style name))

(defun built-in-docx-template ()
  "Tuatara's own look for Word documents as a Word template's parts, each
(NAME . OCTETS) as TEMPLATE-READ-DIRECTORY gives a template's: an A4 page, its
number at the foot, the built-in styles (DOCX-STYLES), the note's title,
subtitle, author and date where it gives them, its contents unless #+OPTIONS:
toc:nil, then {{{body}}}. Filled by DOCX-TEMPLATE-PACKAGE as a template of
your own is."
  (flet ((octets (text) (tuatara.text:string-octets text))
         (kept (name style)
           ;; a paragraph of STYLE kept only when the note gives NAME a value
           (concatenate 'string (docx-place-paragraph (concatenate 'string "#" name)) (docx-place-paragraph name style)
                        (docx-place-paragraph (concatenate 'string "/" name)))))
    (mapcar (lambda (part) (cons (car part) (octets (cdr part))))
            (list (cons "[Content_Types].xml"
                        (docx-xml-part "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">~
<Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default ~
Extension=\"xml\" ContentType=\"application/xml\"/>~
<Default Extension=\"png\" ContentType=\"image/png\"/><Default Extension=\"jpeg\" ContentType=\"image/jpeg\"/>~
<Override PartName=\"/word/document.xml\" ~
ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml\"/>~
<Override PartName=\"/word/styles.xml\" ~
ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml\"/>~
<Override PartName=\"/word/numbering.xml\" ~
ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.numbering+xml\"/>~
<Override PartName=\"/word/settings.xml\" ~
ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.settings+xml\"/>~
<Override PartName=\"/word/footnotes.xml\" ~
ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.footnotes+xml\"/>~
<Override PartName=\"/word/footer1.xml\" ~
ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.footer+xml\"/>~
<Override PartName=\"/docProps/core.xml\" ~
ContentType=\"application/vnd.openxmlformats-package.core-properties+xml\"/></Types>"))
                  (cons "_rels/.rels"
                        (docx-relationships (format nil "<Relationship Id=\"rId1\" ~
Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" ~
Target=\"word/document.xml\"/>~
<Relationship Id=\"rId2\" ~
Type=\"http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties\" ~
Target=\"docProps/core.xml\"/>")))
                  (cons "word/document.xml"
                        (docx-xml-part "<w:document ~a><w:body>~a~a~a~a~a~a~
<w:sectPr><w:footerReference w:type=\"default\" r:id=\"rId5\"/><w:pgSz w:w=\"11906\" w:h=\"16838\"/>~
<w:pgMar w:top=\"1417\" w:right=\"1588\" w:bottom=\"1417\" w:left=\"1588\" w:header=\"709\" w:footer=\"709\" ~
w:gutter=\"0\"/><w:cols w:space=\"720\"/></w:sectPr></w:body></w:document>"
                                       *docx-namespaces*
                                       (kept "title" "Title") (kept "subtitle" "Subtitle") (kept "author" "Author")
                                       (kept "date" "Date")
                                       (docx-place-paragraph "contents") (docx-place-paragraph "body")))
                  (cons "word/styles.xml"
                        (docx-styles (chosen-fonts)))
                  (cons "word/settings.xml"
                        (docx-xml-part "<w:settings ~a><w:updateFields w:val=\"true\"/><w:defaultTabStop ~
w:val=\"720\"/>~
<w:footnotePr><w:footnote w:id=\"0\"/><w:footnote w:id=\"1\"/></w:footnotePr><w:compat><w:compatSetting ~
w:name=\"compatibilityMode\" w:uri=\"http://schemas.microsoft.com/office/word\" w:val=\"15\"/></w:compat>~
</w:settings>"
                                       *docx-namespaces*))
                  (cons "word/footer1.xml"
                        (docx-xml-part "<w:ftr ~a><w:p><w:pPr><w:pStyle w:val=\"Footer\"/></w:pPr>~
<w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText xml:space=\"preserve\"> PAGE </w:instrText></w:r>~
<w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>1</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/>~
</w:r></w:p></w:ftr>"
                                       *docx-namespaces*))
                  (cons "word/_rels/document.xml.rels"
                        (docx-relationships (format nil "<Relationship Id=\"rId1\" ~
Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles\" Target=\"styles.xml\"/>~
<Relationship Id=\"rId2\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/numbering\" ~
Target=\"numbering.xml\"/>~
<Relationship Id=\"rId3\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/settings\" ~
Target=\"settings.xml\"/>~
<Relationship Id=\"rId4\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/footnotes\" ~
Target=\"footnotes.xml\"/>~
<Relationship Id=\"rId5\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/footer\" ~
Target=\"footer1.xml\"/>")))))))

(defun org-docx-document (text &key file)
  "TEXT, an Org document, written as a Word document, FILE its file or NIL
\(ORG-OFFICE-DOCUMENT): its title, author and date first, the contents when
#+OPTIONS: toc says so, then its text, in the look of the Word half of its
#+template:, or in Tuatara's own. Returns the octets of the .docx; as a second
value where #+EXPORT_FILE_NAME says to write it, a full name ending in .docx,
or NIL; as a third what else to say of it, a list of sentences."
  (org-office-document
   (make-docx) text file
   (lambda (tree directory)
     (let* ((named (org-template-name))
            (own (own-office-template named directory 'docx-template-directory))
            ;; a template of your own, else Tuatara's own look,
            ;; both filled by DOCX-TEMPLATE-PACKAGE
            (parts (or own (built-in-docx-template))))
       (docx-template-start parts)
       (when own
         (setf (docx-tables-left *office-document*) (template-tables-left-p named directory)))
       (when (and named (null own))
         (export-note "The template ~a has no Word half (~a~a/): Tuatara's own look" named
                      (abbreviated-path (docx-templates-directory)) named))
       (office-number-everything tree)
       (let ((body (with-output-to-string (s) (office-element tree s))))
         (when own
           (dolist (note (template-pair-notes named (docx-template-text own) "Word" directory))
             (export-note "~a" note)))
         (zip-octets (docx-template-package parts body)))))))
