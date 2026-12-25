;;;; lisp/org/odt.lisp --- Org notes written as OpenDocument texts (.odt) by Tuatara itself.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; M-x org-export-odt writes the Org note of the buffer as an OpenDocument
;;;; text, LibreOffice's own kind of document: the note walked as every export
;;;; for a word processor walks it (office-write.lisp), written by the methods
;;;; here as OpenDocument 1.2 XML in a zip archive (ZIP-OCTETS). The look is
;;;; Tuatara's own (*OFFICE-STYLES*), the Word document's too.
;;;;
;;;; In an OpenDocument file what a paragraph, table or stretch of text has of
;;;; its own is a style with a name, kept before the text: ODT-STYLE gives the
;;;; name and keeps the style, one for all that look alike. A new page is not a
;;;; mark in the text either but part of the style of what comes after it, so
;;;; it is written as a mark, and given to what follows once all is written
;;;; (ODT-PLACE-BREAKS).

(in-package #:tuatara.defaults)

(define-record (odt (:include office-document (back-end :odt) (called "an OpenDocument text"))
                    (:constructor make-odt ()) (:copier nil))
  "What an OpenDocument text being written gathers besides its text."
  (styles '() :documentation "The styles made for the text of ODT (ODT-STYLE), each (NAME . SPECIFICATION), the latest
first.")
  (style-names (make-hash-table :test 'equal)
               :documentation "The name of each style made for ODT, by its specification.")
  (style-looks (make-hash-table :test 'equal)
               :documentation "The specification of each style made for ODT, by its name.")
  (items 0 :documentation "How many items of lists ODT has.")
  (begun '() :documentation "The lists of ODT an item of which is written, each (ID . NAME), NAME its last item's.")
  (frames 0 :documentation "How many frames ODT has, pictures and what stands at the foot of a page.")
  (sections 0 :documentation "How many sections of columns ODT has.")
  (notes 0 :documentation "How many footnotes ODT has.")
  (page '(:width 11906 :height 16838 :top 1417 :bottom 1417 :left 1588 :right 1588)
        :documentation "The page of ODT upright, its size and margins in twentieths of a point, a plist.")
  (masters '(:upright "Standard" :landscape "Landscape")
           :documentation "The names of the master pages of ODT, a plist: :UPRIGHT, :LANDSCAPE, and :FIRST, the one
its text begins when a template says one.")
  (prefix "" :documentation "What the names of the styles made for ODT begin with, to keep them from a template's.")
  (text-style "Standard" :documentation "The name in the file of the style the text's own paragraphs of ODT have.")
  (template-styles nil :documentation "The styles of the template ODT is made from (ODT-STYLE-TABLE), or NIL.")
  (foreign (make-hash-table :test 'equal)
           :documentation "The names of the styles a template made for its own text, which no other style can be based
on."))

;;; Measures, names and colours

(defparameter *odt-media-type* "application/vnd.oasis.opendocument.text"
  "The media type of an OpenDocument text, what its first part holds.")

(defun odt-length (twips)
  "TWIPS, a number of twentieths of a point, as OpenDocument writes a length: 13.5pt."
  (concatenate 'string (points-text (/ twips 20)) "pt"))

(defun odt-ink ()
  "The colour of the lines and links of an OpenDocument text (OFFICE-INK), #000000 when there is none."
  (concatenate 'string "#" (or (office-ink) "000000")))

(defun odt-style-name (shown)
  "The name in the file of the style shown as SHOWN, as LibreOffice makes it:
a character that a name may not have as its code between underscores,
Heading_20_1 for Heading 1."
  (with-output-to-string (s)
    (loop for c across shown
          for first = t then nil
          do (if (or (char<= #\a c #\z) (char<= #\A c #\Z) (and (not first) (or (char<= #\0 c #\9) (find c "-."))))
                 (write-char c s)
                 (format s "_~(~x~)_" (char-code c))))))

(defun odt-paragraph-style-name (style)
  "The name in the file of STYLE, a paragraph style as the walk over the note
names it (*OFFICE-STYLES*); the text's own (ODT-TEXT-STYLE) for one the document has not."
  (let ((shown (third (assoc style *office-styles* :test #'equal))))
    (if shown (odt-style-name shown) (odt-text-style *office-document*))))

;;; Styles made for the text

(defparameter *odt-style-prefixes*
  '(("paragraph" . "P") ("text" . "T") ("table" . "Table") ("table-column" . "Column") ("table-cell" . "Cell")
    ("section" . "Section") ("graphic" . "Frame"))
  "What the names of the styles made for the text begin with, by the kind of thing each is for.")

(defun odt-style (family &key parent properties text attributes within)
  "The name of a style made for the document being written, for FAMILY
\(paragraph, text, table, table-column, table-cell, section, graphic): the one
with the same looks when there is one already. Based on the style PARENT, a name
in the file; PROPERTIES the attributes of its family's properties as XML, WITHIN
the elements in them; TEXT the attributes of its text's properties; ATTRIBUTES
those of the style itself."
  (let ((specification (list family parent properties text attributes within)))
    (or (gethash specification (odt-style-names *office-document*))
        (let ((name (format nil "~a~a~d" (odt-prefix *office-document*)
                            (cdr (assoc family *odt-style-prefixes* :test #'string=))
                            (1+ (hash-table-count (odt-style-names *office-document*))))))
          (push (cons name specification) (odt-styles *office-document*))
          (setf (gethash name (odt-style-looks *office-document*)) specification
                (gethash specification (odt-style-names *office-document*)) name)))))

(defun odt-style-xml (name family parent properties text attributes within)
  "The style NAME as XML, its other arguments as ODT-STYLE takes them."
  (format nil "<style:style style:name=\"~a\" style:family=\"~a\"~@[ style:parent-style-name=\"~a\"~]~@[ ~a~]>~
~:[~*~*~*~*~;<style:~a-properties~@[ ~a~]>~@[~a~]</style:~a-properties>~]~@[<style:text-properties ~a/>~]~
</style:style>~%"
          name family parent attributes (or properties within) family properties within family text))

(defun odt-text-attributes (&key font bold italic size underline strike vert colour background)
  "Attributes of a style's text properties as XML, for every script alike: FONT,
a family; SIZE in half points; VERT, superscript or subscript; COLOUR and
BACKGROUND as #RRGGBB; NIL for none."
  (let ((parts '()))
    (flet ((add (control &rest arguments) (push (apply #'format nil control arguments) parts)))
      (when font
        (let ((family (xml-escape (format nil "'~a'" (remove #\' font)))))
          (add "fo:font-family=\"~a\" style:font-family-asian=\"~:*~a\" style:font-family-complex=\"~:*~a\"" family)))
      (when bold
        (add "fo:font-weight=\"bold\" style:font-weight-asian=\"bold\" style:font-weight-complex=\"bold\""))
      (when italic
        (add "fo:font-style=\"italic\" style:font-style-asian=\"italic\" style:font-style-complex=\"italic\""))
      (when size
        (add "fo:font-size=\"~apt\" style:font-size-asian=\"~:*~apt\" style:font-size-complex=\"~:*~apt\""
             (points-text (/ (round size) 2))))
      (when underline
        (add "style:text-underline-style=\"solid\" style:text-underline-width=\"auto\" ~
style:text-underline-color=\"font-color\""))
      (when strike (add "style:text-line-through-style=\"solid\""))
      (when vert (add "style:text-position=\"~a 58%\"" (if (string= vert "subscript") "sub" "super")))
      (when colour (add "fo:color=\"~a\"" colour))
      (when background (add "fo:background-color=\"~a\"" background)))
    (and parts (format nil "~{~a~^ ~}" (nreverse parts)))))

(defun odt-paragraph-attributes (&key before after left right line align keep break)
  "Attributes of a style's paragraph properties as XML, as *OFFICE-STYLES* gives
a look, BREAK true for one that begins a page; NIL for none."
  (let ((parts '()))
    (flet ((add (control &rest arguments) (push (apply #'format nil control arguments) parts)))
      (when before (add "fo:margin-top=\"~a\"" (odt-length before)))
      (when after (add "fo:margin-bottom=\"~a\"" (odt-length after)))
      (when left (add "fo:margin-left=\"~a\"" (odt-length left)))
      (when right (add "fo:margin-right=\"~a\"" (odt-length right)))
      (when line (add "fo:line-height=\"~d%\"" (round (* 100 line))))
      (when align (add "fo:text-align=\"~a\"" (ecase align
                                                (:left "left") (:right "right") (:centre "center")
                                                (:justify "justify"))))
      (when keep (add "fo:keep-with-next=\"always\""))
      (when break (add "fo:break-before=\"page\"")))
    (and parts (format nil "~{~a~^ ~}" (nreverse parts)))))

;;; Text

(defun odt-text (text)
  "TEXT as the text of a paragraph: a tab and a line end as their elements, and
each space at its start or after another as one of its own, which would be lost
as it is."
  (with-output-to-string (out)
    (let ((start 0) (n (length text)))
      (flet ((piece (end) (when (< start end) (xml-escape text :stream out :start start :end end))))
        (loop with i = 0
              while (< i n)
              do (let ((c (char text i)))
                   (cond ((char= c #\Tab) (piece i) (write-string "<text:tab/>" out) (setf start (incf i)))
                         ((char= c #\Newline) (piece i) (write-string "<text:line-break/>" out) (setf start (incf i)))
                         ((and (char= c #\Space) (or (zerop i) (find (char text (1- i)) '(#\Space #\Newline #\Tab))))
                          (piece i)
                          (let ((end (or (position #\Space text :start i :test #'char/=) n)))
                            (format out "<text:s text:c=\"~d\"/>" (- end i))
                            (setf start end i end)))
                         (t (incf i)))))
        (piece n)))))

(defun odt-span (style xml)
  "XML, text written already, in the character style STYLE, a name in the file."
  (format nil "<text:span text:style-name=\"~a\">~a</text:span>" style xml))

(defmethod office-run ((document odt) text look)
  "TEXT in a span of a style made for LOOK, within one of each named style it asks for."
  (if (zerop (length text))
      ""
      (let ((xml (odt-text text))
            (own (odt-text-attributes :bold (getf look :bold) :italic (getf look :italic)
                                      :size (and (getf look :scale) (* *office-base-size* (getf look :scale)))
                                      :underline (getf look :underline) :strike (getf look :strike)
                                      :vert (getf look :vert)
                                      :colour (and (getf look :bar) (odt-ink))
                                      :background (and (getf look :bar) (odt-ink)))))
        (when own (setf xml (odt-span (odt-style "text" :text own) xml)))
        (when (getf look :code) (setf xml (odt-span "Source_20_Text" xml)))
        (when (equal (getf look :style) "Hyperlink") (setf xml (odt-span "Internet_20_link" xml)))
        xml)))

(defmethod office-line-break ((document odt))
  "A text:line-break."
  "<text:line-break/>")

(defmethod office-bookmarked ((document odt) name text)
  "TEXT between the start and end of the bookmark NAME."
  (format nil "<text:bookmark-start text:name=\"~a\"/>~a<text:bookmark-end text:name=\"~:*~:*~a\"/>" name text))

(defmethod office-linked ((document odt) target text &key external)
  "TEXT in a text:a, a bookmark's name after a #."
  (format nil "<text:a xlink:type=\"simple\" xlink:href=\"~:[#~;~]~a\" text:style-name=\"Internet_20_link\" ~
text:visited-style-name=\"Internet_20_link\">~a</text:a>"
          external (xml-escape target) text))

(defvar *odt-in-note* nil
  "True while the text of a footnote is written, in which there can be no other.")

(defmethod office-footnote ((document odt) node out)
  "A text:note, its text within it; a footnote within a footnote as its words in brackets."
  (if *odt-in-note*
      (let ((words (org-export-footnote-text
                    node #'office-objects
                    (lambda (found)
                      (format nil "~{~a~^ ~}" (loop for child in (org-node-children found)
                                                    when (eq (org-node-type child) 'paragraph)
                                                    collect (office-objects child)))))))
        (format out "~a~a~a" (office-words " [") (or words "") (office-words "]")))
      (let* ((number (incf (odt-notes document)))
             (text (let ((*odt-in-note* t) (*office-indent* 0) (*office-line-spacing* nil))
                     (org-export-footnote-text
                      node
                      (lambda (inline) (office-paragraph document (office-objects inline) :style "FootnoteText"))
                      (lambda (found)
                        (with-output-to-string (s)
                          (let ((*office-paragraph-style* "FootnoteText")) (office-elements found s))))))))
        (format out "<text:note text:id=\"ftn~d\" text:note-class=\"footnote\"><text:note-citation>~:*~d~
</text:note-citation><text:note-body>~a</text:note-body></text:note>"
                number
                (if (and text (search "<text:p" text)) text (office-paragraph document "" :style "FootnoteText"))))))

(defmethod office-shown-picture ((document odt) name width height)
  "A frame in line with the text, the picture in it."
  (format nil "<draw:frame draw:style-name=\"~a\" draw:name=\"Picture ~d\" text:anchor-type=\"as-char\" ~
svg:width=\"~a\" svg:height=\"~a\"><draw:image xlink:href=\"Pictures/~a\" xlink:type=\"simple\" xlink:show=\"embed\" ~
xlink:actuate=\"onLoad\"/></draw:frame>"
          (odt-style "graphic" :properties "style:vertical-pos=\"top\" style:vertical-rel=\"baseline\"")
          (incf (odt-frames document)) (odt-length width) (odt-length height) name))

;;; Paragraphs and lists

(defun odt-list-style-name (list)
  "The name of the list style of LIST, one of the document being written (ID
KIND START DEPTH): the template's own for its bullets and for numbers from 1,
where its design names one that has such a mark as deep as the list stands, else
one made for the list (ODT-LIST-STYLES)."
  (destructuring-bind (id kind start depth) list
    (let* ((design (odt-design *office-document*))
           (own (case kind
                  (:bullet (getf design :bullets))
                  (:decimal (and (= start 1) (getf design :numbers)))))
           (style (and own (gethash (odf-style-key "list" own) (odt-template-styles *office-document*)))))
      (or (and style
               ;; a level left out is one LibreOffice has written as a number since
               (find-if (lambda (level)
                          (and (equal (xml-attribute level "text:level") (princ-to-string (1+ depth)))
                               (eq (eq kind :decimal) (equal (xml-name level) "text:list-level-style-number"))))
                        (remove-if-not #'consp (xml-children style)))
               (xml-escape own))
          (format nil "~aL~d" (odt-prefix *office-document*) id)))))

(defun odt-in-list (id depth paragraph)
  "PARAGRAPH, a paragraph's XML, as an item of the list ID at DEPTH (0 for one in
no other): a list of its own that goes on from the item before, so that what
else an item holds may stand between them, a table too."
  (let* ((document *office-document*)
         (name (format nil "item~d" (incf (odt-items document))))
         (before (assoc id (odt-begun document)))
         (style (odt-list-style-name (find id (odt-lists document) :key #'first))))
    (with-output-to-string (s)
      (format s "<text:list xml:id=\"~a\" text:style-name=\"~a\"~@[ text:continue-list=\"~a\"~]>"
              name style (cdr before))
      (loop repeat depth do (write-string "<text:list-item><text:list>" s))
      (format s "<text:list-item>~a</text:list-item>" paragraph)
      (loop repeat depth do (write-string "</text:list></text:list-item>" s))
      (format s "</text:list>~%")
      (if before
          (setf (cdr before) name)
          (push (cons id name) (odt-begun document))))))

(defmethod office-paragraph ((document odt) text &key style level justify keep-next page-break numbering)
  "A text:p, or a text:h for a heading, in its named style, or in one made from
it for what it has of its own."
  (let* ((parent (odt-paragraph-style-name (if level
                                               (format nil "Heading~d" level)
                                               (or style *office-paragraph-style*))))
         (own (odt-paragraph-attributes :left (and (plusp *office-indent*) (not numbering) *office-indent*)
                                        :line *office-line-spacing* :align justify :break page-break
                                        ;; a heading's named style keeps it so
                                        :keep (and keep-next (not level))))
         (name (if own (odt-style "paragraph" :parent parent :properties own) parent))
         (paragraph (if level
                        (format nil "<text:h text:style-name=\"~a\" ~
text:outline-level=\"~d\">~a</text:h>~%"
                                name level text)
                        (format nil "<text:p text:style-name=\"~a\">~a</text:p>~%" name text))))
    (if numbering
        (odt-in-list (car numbering) (cdr numbering) paragraph)
        paragraph)))

;;; New pages

(defparameter *odt-break-mark* (code-char #xD800)
  "What stands before the kind of a new page in the text until what follows it
is given it (ODT-PLACE-BREAKS): a lone surrogate, which no text read from a
file holds.")

(defun odt-break (kind)
  "The mark of a new page of KIND: #\\P as the page before it, #\\L turned
sideways, #\\S upright again, #\\F the page a template's text begins."
  (coerce (list *odt-break-mark* kind) 'string))

(defmethod office-page-break ((document odt))
  "A mark, the page begun by what comes after it."
  (odt-break #\P))

(defmethod office-page-turn ((document odt))
  "A mark, the pages after it of the other kind, whose master page what comes after it names."
  (odt-break (if *office-landscape* #\S #\L)))

(defun odt-begins-page (kind family style)
  "The name of STYLE, a paragraph's or a table's (FAMILY) name in the file, made
to begin a new page of KIND (ODT-BREAK)."
  (let ((master (getf (odt-masters *office-document*) (case kind (#\L :landscape) (#\S :upright) (#\F :first)))))
    (destructuring-bind (&optional family-made parent properties text attributes within)
        (gethash style (odt-style-looks *office-document*))
      (odt-style family :parent (if family-made parent style) :text text :within within
                 :properties (if master
                                 properties
                                 (if (search "fo:break-before" properties)
                                     properties
                                     (format nil "~@[~a ~]fo:break-before=\"page\"" properties)))
                 :attributes (if master (format nil "style:master-page-name=\"~a\"" (xml-escape master)) attributes)))))

(defparameter *odt-break-scanner*
  (cl-ppcre:create-scanner (format nil "^~a[PLSF]\\s*(?:</text:section>\\s*)?" *odt-break-mark*))
  "The mark of a new page, the end of columns after it or not.")

(defparameter *odt-list-begun-scanner* (cl-ppcre:create-scanner "^<text:list[^>]*>\\s*")
  "The beginning of a list or of one of its items.")

(defparameter *odt-after-break-scanner*
  (cl-ppcre:create-scanner "^(?:<(text:[ph]|table:table) (?:text|table):style-name=\"([^\"]*)\"|</|$)")
  "What a new page's marks stand before, the lists begun there passed: the
paragraph or table that begins the page, or the end of what they are in.")

(defun odt-break-kind (marks)
  "The kind of new page (ODT-BREAK) that MARKS, marks side by side, ask for: the
last that turns the page, else the page as before."
  (or (loop with kind = nil
            for at = (position *odt-break-mark* marks) then (position *odt-break-mark* marks :start (1+ at))
            while at
            do (when (find (char marks (1+ at)) "LSF") (setf kind (char marks (1+ at))))
            finally (return kind))
      #\P))

(defun odt-ends (marks)
  "The ends of columns that stand among MARKS, the marks themselves left out."
  (cl-ppcre:regex-replace-all (format nil "~a[PLSF]\\s*" *odt-break-mark*) marks ""))

(defun odt-place-breaks (xml)
  "XML, the text of the document being written, with each mark of a new page
\(ODT-BREAK) given to the paragraph or table after it, which begins the page; to
a line of its own before anything else; and left out where nothing follows, so
that no empty page ends the document. Of marks side by side the last that turns
the page counts. Complexity: O(the text)."
  (flet ((past-all (scanner from)
           ;; where what SCANNER finds, one after another from FROM, ends
           (loop for end = (nth-value 1 (cl-ppcre:scan scanner xml :start from))
                 while end do (setf from end)
                 finally (return from)))
         (search-break (from) (position *odt-break-mark* xml :start from)))
    (with-output-to-string (out)
      (loop with p = 0
            for at = (search-break p)
            while at
            do (write-string xml out :start p :end at)
               (let ((marks-end (past-all *odt-break-scanner* at)))
                 (let* ((marks (subseq xml at marks-end))
                        (kind (odt-break-kind marks))
                        (lists-end (past-all *odt-list-begun-scanner* marks-end)))
                   (multiple-value-bind (after end starts ends)
                       (cl-ppcre:scan *odt-after-break-scanner* xml :start lists-end)
                     (let* ((element (and after (aref starts 0) (subseq xml (aref starts 0) (aref ends 0))))
                            (style (and element (subseq xml (aref starts 1) (aref ends 1)))))
                       (write-string (odt-ends marks) out)
                       (cond ((and element (not (gethash style (odt-foreign *office-document*))))
                              (let ((family (if (string= element "table:table") "table" "paragraph")))
                                (write-string xml out :start marks-end :end lists-end)
                                (format out "<~a ~:[text~;table~]:style-name=\"~a\"" element (string= family "table")
                                        (odt-begins-page kind family style))
                                (setf p end)))
                             ;; before anything else, and before a paragraph of a template's in a style of its own
                             (t (unless (and after (null element))
                                  (format out "<text:p text:style-name=\"~a\"/>"
                                          (odt-begins-page kind "paragraph" (odt-space-style 1))))
                                (setf p marks-end)))))))
            finally (write-string xml out :start p)))))

(defun odt-space-style (twips)
  "The style of an empty line TWIPS high."
  (odt-style "paragraph" :parent "Standard" :text "fo:font-size=\"1pt\""
             :properties (format nil "fo:margin-top=\"0pt\" fo:margin-bottom=\"0pt\" fo:line-height=\"~a\""
                                 (odt-length (max 1 twips)))))

(defmethod office-space ((document odt) twips)
  "An empty paragraph TWIPS high."
  (format nil "<text:p text:style-name=\"~a\"/>~%" (odt-space-style twips)))

(defmethod office-rule ((document odt))
  "An empty paragraph with a line under it."
  (format nil "<text:p text:style-name=\"~a\"/>~%"
          (odt-style "paragraph" :parent "Standard"
                     :properties (format nil "fo:border-bottom=\"0.75pt solid ~a\"" (odt-ink)))))

;;; Tables

(defun odt-table (out widths place header rows)
  "Write a table to OUT, its columns WIDTHS wide, at PLACE (:LEFT, :RIGHT or
:CENTRE), its first HEADER rows again at the top of each page. ROWS are its
rows, each a list of (STYLE XML), a cell's style and its paragraphs."
  (flet ((row (cells)
           (format out "<table:table-row>~:{<table:table-cell table:style-name=\"~a\" ~
office:value-type=\"string\">~a</table:table-cell>~}</table:table-row>~%"
                   cells)))
    (format out "<table:table table:style-name=\"~a\">~{<table:table-column table:style-name=\"~a\"/>~}~%"
            (odt-style "table"
                       :properties (format nil "style:width=\"~a\" table:align=\"~a\"" (odt-length (reduce #'+ widths))
                                           (ecase place (:left "left") (:right "right") (:centre "center"))))
            (loop for width in widths
                  collect (odt-style "table-column"
                                     :properties (format nil "style:column-width=\"~a\"" (odt-length width)))))
    (when (plusp header)
      (format out "<table:table-header-rows>")
      (mapc #'row (subseq rows 0 header))
      (format out "</table:table-header-rows>"))
    (mapc #'row (nthcdr header rows))
    (format out "</table:table>~%")))

(defun odt-cell-style (&rest borders)
  "The style of a table's cell with BORDERS, a plist of :TOP, :BOTTOM, :LEFT and
:RIGHT, each the thickness of its line in points or NIL for none."
  (odt-style "table-cell"
             :properties (format nil "fo:padding-left=\"4pt\" fo:padding-right=\"4pt\" fo:padding-top=\"0pt\" ~
fo:padding-bottom=\"0pt\"~{ fo:border-~a=\"~a\"~}"
                                 (loop for side in '(:top :bottom :left :right)
                                       for points = (getf borders side)
                                       collect (string-downcase side)
                                       collect (if points
                                                   (format nil "~apt solid ~a" (points-text points) (odt-ink))
                                                   "none")))))

(defmethod office-write-table ((document odt) out &key widths place lines header repeat rows)
  "A table:table, each cell with the lines on its own sides, the outer ones
above and below thicker, as the PDF's rules are."
  (declare (ignore header))
  (let* ((lines (if (listp lines) lines '(:top :header :rules :bottom)))
         (last-row (1- (length rows)))
         (last-column (1- (length widths))))
    (flet ((on (line points) (and (member line lines) points)))
      (odt-table out widths place
                 (if repeat (count-if #'first rows) 0)
                 (loop for (nil ruled cells) in rows
                       for r from 0
                       collect (loop for cell in cells
                                     for c from 0
                                     collect (list (odt-cell-style
                                                    :top (and (zerop r) (on :top 3/2))
                                                    :bottom (if (= r last-row)
                                                                (on :bottom 3/2)
                                                                (and (or ruled (on :rows t)) 3/4))
                                                    :left (and (zerop c) (on :left 3/4))
                                                    :right (on (if (= c last-column) :right :columns) 3/4))
                                                   cell)))))))

(defmethod office-side-by-side ((document odt) cells)
  "Two cells of a table without lines."
  (let ((half (floor (odt-text-width document) 2))
        (style (odt-style "table-cell"
                          :properties "fo:border=\"none\" fo:padding=\"4pt\" style:vertical-align=\"middle\"")))
    (with-output-to-string (s)
      (odt-table s (list half half) :centre 0 (list (loop for cell in cells collect (list style cell)))))))

;;; Pages, columns and the foot of the page

(defmethod office-page-text-width ((document odt) landscape)
  "The page's width, its height when turned sideways, without its margins."
  (destructuring-bind (&key width height left right &allow-other-keys) (odt-page document)
    (- (if landscape (max width height) width) left right)))

(defmethod office-in-columns ((document odt) columns writer out)
  "A text:section, its columns of even length."
  (format out "<text:section text:style-name=\"~a\" text:name=\"Columns ~d\">~%"
          (odt-style "section" :properties "text:dont-balance-text-columns=\"false\""
                     :within (format nil "<style:columns fo:column-count=\"~d\" fo:column-gap=\"~a\"/>"
                                     columns (odt-length *office-column-gap*)))
          (incf (odt-sections document)))
  (funcall writer out)
  (format out "</text:section>~%"))

(defmethod office-at-foot ((document odt) writer out)
  "A text box in a frame at the foot of the page."
  (format out "<text:p text:style-name=\"~a\"><draw:frame draw:style-name=\"~a\" draw:name=\"Foot ~d\" ~
text:anchor-type=\"paragraph\" svg:width=\"~a\"><draw:text-box fo:min-height=\"12pt\">"
          (odt-space-style 20)
          (odt-style "graphic"
                     :properties (format nil "style:vertical-pos=\"bottom\" style:vertical-rel=\"page-content\" ~
style:horizontal-pos=\"left\" style:horizontal-rel=\"paragraph\" style:wrap=\"none\" fo:border=\"none\" ~
fo:padding=\"0pt\" draw:fill=\"none\" draw:stroke=\"none\""))
          (incf (odt-frames document)) (odt-length (odt-text-width document)))
  (funcall writer out)
  (format out "</draw:text-box></draw:frame></text:p>~%"))

;;; The document around the text

(defun odt-contents (depth)
  "The contents of the document: a line for each heading written of a level up
to DEPTH, its number and title linked to it, the page it is on after a tab, a
field LibreOffice fills in; made again as LibreOffice makes one when it is asked to."
  (with-output-to-string (out)
    (format out "<text:table-of-content text:name=\"Contents\"><text:table-of-content-source text:outline-level=\"~d\">~
<text:index-title-template text:style-name=\"Contents_20_Heading\">~a</text:index-title-template>"
            depth (xml-escape (export-language-word :contents)))
    (loop for level from 1 to 9
          do (format out "<text:table-of-content-entry-template text:outline-level=\"~d\" ~
text:style-name=\"Contents_20_~:*~d\"><text:index-entry-link-start/><text:index-entry-text/>~
<text:index-entry-tab-stop style:type=\"right\" style:leader-char=\".\"/><text:index-entry-page-number/>~
<text:index-entry-link-end/></text:table-of-content-entry-template>"
                     level))
    (format out "</text:table-of-content-source><text:index-body><text:index-title text:name=\"Contents Title\">~
<text:p text:style-name=\"Contents_20_Heading\">~a</text:p></text:index-title>~%"
            (xml-escape (export-language-word :contents)))
    (loop for (level number title bookmark) in (reverse *office-contents*)
          when (<= level depth)
          do (format out "<text:p text:style-name=\"Contents_20_~d\"><text:a xlink:type=\"simple\" ~
xlink:href=\"#~a\">~a<text:tab/><text:bookmark-ref text:reference-format=\"page\" text:ref-name=\"~a\">1~
</text:bookmark-ref></text:a></text:p>~%"
                     level bookmark (odt-text (format nil "~@[~a  ~]~a" number title)) bookmark))
    (format out "</text:index-body></text:table-of-content>~%")))

(defun odt-list-styles ()
  "A list style for each list written, its marks of the list's kind at every
level, set in as deep, counting from the list's start at its own."
  (with-output-to-string (s)
    (loop for (id kind start depth) in (reverse (odt-lists *office-document*))
          do (format s "<text:list-style style:name=\"~aL~d\">" (odt-prefix *office-document*) id)
          (dotimes (level 9)
            (destructuring-bind (format suffix)
                (ecase kind
                  (:bullet '(nil nil)) (:none '("" "")) (:decimal '("1" ".")) (:decimal-paren '("1" ")"))
                  (:lower-letter '("a" ")")) (:upper-letter '("A" ".")) (:lower-roman '("i" "."))
                  (:upper-roman '("I" ".")))
              (format s "<text:list-level-style-~:[bullet~;number~] text:level=\"~d\"" format (1+ level))
              (if format
                  (format s " style:num-format=\"~a\" style:num-suffix=\"~a\" text:start-value=\"~d\"" format suffix
                          (if (= level depth) start 1))
                  (format s " text:bullet-char=\"~a\"" (if (evenp level) "•" "–")))
              (format s "><style:list-level-properties text:list-level-position-and-space-mode=\"label-alignment\">~
<style:list-level-label-alignment text:label-followed-by=\"listtab\" text:list-tab-stop-position=\"~a\" ~
fo:text-indent=\"-18pt\" fo:margin-left=\"~:*~a\"/></style:list-level-properties>~
</text:list-level-style-~:[bullet~;number~]>"
                      (odt-length (* 360 (+ level 2))) format)))
          (format s "</text:list-style>~%"))))

(defun odt-namespaces ()
  "The XML namespaces the parts of an OpenDocument text are written with, each
\(PREFIX . URI), by the prefixes the standard has."
  (loop for prefix in '("office" "style" "text" "table" "draw" "fo" "svg" "xlink" "dc" "meta")
        collect (cons prefix (loop for name being the hash-keys of *odf-namespaces* using (hash-value has)
                                   when (string= has prefix) return name))))

(defparameter *xml-declaration* (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
  "What each part of an OpenDocument text begins with: it is XML, in UTF-8.")

(defun odt-part (root control &rest arguments)
  "A part of an OpenDocument text: the element ROOT of the office namespace
\(document-content) holding CONTROL filled with ARGUMENTS as FORMAT fills it."
  (format nil "~a<office:~a~:{ xmlns:~a=\"~a\"~} ~
office:version=\"1.2\">~?</office:~a>~%"
          *xml-declaration* root (loop for (prefix . uri) in (odt-namespaces) collect (list prefix uri))
          control arguments root))

(defun odt-made-styles ()
  "The styles made for the text being written (ODT-STYLE) as XML, in the order made."
  (format nil "~{~a~}" (mapcar (lambda (style) (apply #'odt-style-xml style))
                               (reverse (odt-styles *office-document*)))))

(defun odt-content (text)
  "content.xml: TEXT, the document's as written, after the styles made for it."
  ;; the marks placed first: they make styles too
  (let ((text (odt-place-breaks text)))
    (odt-part "document-content" "<office:automatic-styles>~a~a</office:automatic-styles><office:body><office:text>~%~a~
</office:text></office:body>"
              (odt-made-styles)
              (odt-list-styles) text)))

(defun odt-language-attributes ()
  "The language of the document (OFFICE-LANGUAGE) as attributes of a style's text: en and GB for en-GB."
  (let* ((parts (uiop:split-string (office-language) :separator "-"))
         (country (find-if (lambda (part) (and (= (length part) 2) (alpha-char-p (char part 0)))) (rest parts))))
    (format nil "fo:language=\"~a\" fo:country=\"~a\"" (string-downcase (first parts))
            (if country (string-upcase country) "none"))))

(defun odt-named-style (name shown look fonts)
  "The paragraph style shown as SHOWN, NAME in *OFFICE-STYLES*, in LOOK as XML,
FONTS the families of its :FONT."
  (destructuring-bind (&key parent next before after line left right align keep level font bold size) look
    (let* ((normal (string= name "Normal"))
           (heading (and level (<= level 9)))
           (entry (uiop:string-prefix-p "TOC" name)))
      (format nil "<style:style style:name=\"~a\" style:display-name=\"~a\" style:family=\"paragraph\"~
~@[ style:parent-style-name=\"~a\"~]~@[ style:next-style-name=\"~a\"~]~@[ style:default-outline-level=\"~d\"~] ~
style:class=\"~a\"><style:paragraph-properties~@[ ~a~]~:[~; fo:keep-together=\"always\"~]>~@[~a~]~
</style:paragraph-properties>~@[<style:text-properties ~a/>~]</style:style>~%"
              (odt-style-name shown) shown
              (and (not normal) (if parent (odt-paragraph-style-name parent) "Standard"))
              (and next (odt-paragraph-style-name next))
              (and level (if heading level ""))
              (cond (entry "index") ((string= name "Footer") "extra") (t "text"))
              (odt-paragraph-attributes :before before :after after :left left :right right :line line :align align
                                        :keep keep)
              keep
              ;; a line of the contents: its page against the right margin after dots
              (and entry (null level)
                   (format nil "<style:tab-stops><style:tab-stop style:position=\"~a\" style:type=\"right\" ~
style:leader-style=\"dotted\" style:leader-text=\".\"/></style:tab-stops>"
                           (odt-length (- (odt-text-width *office-document*) (or left 0)))))
              (odt-text-attributes :font (getf fonts font) :bold bold :size size)))))

(defun odt-master-pages ()
  "The document's pages as the two halves of styles.xml have them, as two
values: how they are laid out, and the pages Standard and Landscape, the page's
number at the foot of each."
  (destructuring-bind (&key width height top bottom left right) (odt-page *office-document*)
    (values
     (format nil "~:{<style:page-layout style:name=\"~a\"><style:page-layout-properties fo:page-width=\"~a\" ~
fo:page-height=\"~a\" style:print-orientation=\"~a\" fo:margin-top=\"~a\" fo:margin-bottom=\"~a\" ~
fo:margin-left=\"~a\" ~
fo:margin-right=\"~a\"/><style:footer-style><style:header-footer-properties fo:min-height=\"~a\" fo:margin-top=\"~a\"/>~
</style:footer-style></style:page-layout>~%~}"
             ;; the footer stands in the lower margin, half of it left under it, as the Word document's does
             (loop with foot = (floor bottom 2)
                   for (name wide high orientation) in `(("Upright" ,width ,height "portrait")
                                                         ("Sideways" ,(max width height) ,(min width height)
                                                                     "landscape"))
                   collect (append (list name (odt-length wide) (odt-length high) orientation)
                                   (mapcar #'odt-length (list top foot left right (- bottom foot)
                                                              (max 0 (- bottom foot 300)))))))
     (format nil "~:{<style:master-page style:name=\"~a\" style:page-layout-name=\"~a\"><style:footer><text:p ~
text:style-name=\"Footer\"><text:page-number text:select-page=\"current\">1</text:page-number></text:p></style:footer>~
</style:master-page>~%~}"
             '(("Standard" "Upright") ("Landscape" "Sideways"))))))

(defun odt-named-styles (fonts)
  "The styles of *OFFICE-STYLES* and the character styles the text uses, each
\(NAME . XML), NAME the one in the file, FONTS as ODT-STYLES-PART takes them."
  (destructuring-bind (sans mono) (rest fonts)
    (append (destructuring-bind (&key after line &allow-other-keys) *office-text-look*
              (loop for (name nil shown . look) in *office-styles*
                    collect (cons (odt-style-name shown)
                                  (odt-named-style name shown
                                                   (if (string= name "Normal") (list :after after :line line) look)
                                                   (list :sans sans :mono mono)))))
            (loop for (shown attributes) in (list (list "Source Text" (odt-text-attributes :font mono))
                                                  (list "Internet link" (odt-text-attributes :colour (odt-ink)))
                                                  (list "Footnote Symbol" (odt-text-attributes :vert "superscript"))
                                                  (list "Footnote anchor" (odt-text-attributes :vert "superscript")))
                  collect (cons (odt-style-name shown)
                                (format nil "<style:style style:name=\"~a\" style:display-name=\"~a\" ~
style:family=\"text\">~@[<style:text-properties ~a/>~]</style:style>~%"
                                        (odt-style-name shown) shown attributes))))))

(defun odt-footnote-configuration ()
  "How the document's footnotes are numbered and look, as styles.xml has it."
  (format nil "<text:notes-configuration text:note-class=\"footnote\" style:num-format=\"1\" style:num-suffix=\" \" ~
text:citation-style-name=\"Footnote_20_Symbol\" text:citation-body-style-name=\"Footnote_20_anchor\"/>"))

(defun odt-styles-part (fonts)
  "styles.xml: the document's named styles (ODT-NAMED-STYLES) and its pages, its
text in FONTS, (MAIN SANS MONO) family names or NIL for the program's own."
  (multiple-value-bind (layouts pages) (odt-master-pages)
    (odt-part "document-styles" "<office:styles><style:default-style style:family=\"paragraph\">~
<style:text-properties ~a ~a/></style:default-style>~%~{~a~}~a</office:styles><office:automatic-styles>~a~
</office:automatic-styles><office:master-styles>~a</office:master-styles>"
              (odt-text-attributes :font (first fonts) :size (getf *office-text-look* :size)) (odt-language-attributes)
              (mapcar #'cdr (odt-named-styles fonts)) (odt-footnote-configuration) layouts pages)))

(defun odt-meta (title author)
  "meta.xml: the document's TITLE and AUTHOR as plain text, what they hide left
out ([redacted]); nothing else of who made it, where or when."
  (odt-part "document-meta" "<office:meta>~:[<dc:title>~a</dc:title>~;~*~]~:[<meta:initial-creator>~a~
</meta:initial-creator><dc:creator>~:*~a</dc:creator>~;~*~]</office:meta>"
            (string= title "") (xml-escape title) (string= author "") (xml-escape author)))

(defparameter *odt-picture-types*
  '(("png" . "image/png") ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg") ("gif" . "image/gif") ("bmp" . "image/bmp")
    ("tif" . "image/tiff") ("tiff" . "image/tiff") ("webp" . "image/webp") ("svg" . "image/svg+xml")
    ("emf" . "image/x-emf") ("wmf" . "image/x-wmf"))
  "The media type of each kind of picture an OpenDocument text may hold, by the end of its file's name.")

(defun odt-manifest (parts)
  "META-INF/manifest.xml: what each of PARTS, (NAME . CONTENTS), is, of the
version of OpenDocument that content.xml among them says: LibreOffice opens no
file whose manifest names an older one than its text."
  (format nil "~a<manifest:manifest ~
xmlns:manifest=\"urn:oasis:names:tc:opendocument:xmlns:manifest:1.0\" manifest:version=\"~a\">~
<manifest:file-entry manifest:full-path=\"/\" manifest:version=\"~:*~a\" manifest:media-type=\"~a\"/>~
~:{<manifest:file-entry manifest:full-path=\"~a\" manifest:media-type=\"~a\"/>~}</manifest:manifest>~%"
          *xml-declaration*
          (xml-escape (or (xml-value (cdr (assoc "content.xml" parts :test #'string=))
                                     "office:document-content" "office:version")
                          "1.2"))
          *odt-media-type*
          (loop for (name) in parts
                collect (list name (cond ((uiop:string-suffix-p name ".xml") "text/xml")
                                         (t (or (cdr (assoc (string-downcase (or (tuatara.io:native-file-type name) ""))
                                                            *odt-picture-types* :test #'string=))
                                                "")))))))

(defun odt-front ()
  "The note's title, subtitle, author and date, each where it gives them, a
paragraph in its style, and its contents unless #+OPTIONS: toc:nil."
  (with-output-to-string (s)
    (loop for (name style) in '(("title" "Title") ("subtitle" "Subtitle") ("author" "Author") ("date" "Date"))
          for value = (office-field name :text)
          when value do (write-string (office-paragraph *office-document* value :style style) s))
    (let ((depth (org-export-contents-depth)))
      (when depth (write-string (odt-contents depth) s)))))

(defun org-odt-document (text &key file)
  "TEXT, an Org document, written as an OpenDocument text, FILE its file or NIL
\(ORG-OFFICE-DOCUMENT): its title, author and date first, the contents when
#+OPTIONS: toc says so, then its text, in the look of the OpenDocument half of
its #+template:, or in Tuatara's own. Returns the octets of the .odt; as a
second value where #+EXPORT_FILE_NAME says to write it, a full name ending in
.odt, or NIL; as a third what else to say of it, a list of sentences."
  (org-office-document
   (make-odt) text file
   (lambda (tree directory)
     (let* ((named (org-template-name))
            (own (own-office-template named directory 'odt-template-directory)))
       (cond (own
              (odt-template-start own)
              (setf (odt-tables-left *office-document*) (template-tables-left-p named directory))
              (dolist (note (template-pair-notes named (odt-template-text own) "OpenDocument" directory))
                (export-note "~a" note)))
             (named
              (export-note "The template ~a has no OpenDocument half (~a~a/): Tuatara's own look" named
                           (abbreviated-path (odt-templates-directory)) named)))
       (office-number-everything tree)
       (let* ((body (with-output-to-string (s) (office-element tree s)))
              ;; after the body, whose headings are the contents
              (made (if own
                        (odt-template-parts own body)
                        (list (cons "content.xml" (odt-content (concatenate 'string (odt-front) body)))
                              (cons "styles.xml" (odt-styles-part (chosen-fonts))))))
              (parts (append made
                             (list (cons "meta.xml" (odt-meta (org-export-plain (or (org-export-title) ""))
                                                              (org-export-plain
                                                               (or (org-export-keyword "AUTHOR") "")))))
                             (loop for (name . octets) in (reverse (odt-media *office-document*))
                                   collect (cons (concatenate 'string "Pictures/" name) octets)))))
         ;; first and as it is, so that the file's kind is read from its first octets
         (zip-octets (list* (cons "mimetype" *odt-media-type*)
                            (cons "META-INF/manifest.xml" (odt-manifest parts))
                            parts)))))))
