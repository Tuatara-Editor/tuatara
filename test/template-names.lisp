;;;; test/template-names.lisp --- What may name somebody is not in a template made from a document, or is said.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defparameter *names-planted*
  '("Kim Owner" "kimowner" "Kimowner" "KIMOWNER" "kim@example.org" "C:\\Users\\kimowner\\x" "/home/kimowner/x"
    "kim.owner: 2026" "../kimowner/x.odt")
  "What a document may name somebody by, tried in every place that takes words.")

(defun names-kept ()
  "The names the import under way says it kept (TEMPLATE-IMPORT-KEPT), of every kind."
  (loop for table being the hash-values of (tuatara.defaults::template-import-kept-names
                                            tuatara.defaults::*template-import*)
        append (alexandria:hash-table-values table)))

(defun names-kept-unsaid (function)
  "Those of *NAMES-PLANTED* that FUNCTION, an import's cleaning of XML called with each, leaves in what it returns
with nothing said of it."
  (remove-if-not (lambda (name)
                   (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import))
                         (tuatara.defaults::*odf-styles* (make-hash-table :test 'equal)))
                     (and (search name (funcall function name)) (not (member name (names-kept) :test #'string=)))))
                 *names-planted*))

(define-test (odt-templates no-attribute-keeps-a-name-unsaid)
  ;; a name in every attribute the format has, on elements that have it: out, or among what is said to be kept
  (with-open-file (in (asdf:system-relative-pathname :tuatara "test/odt-templates/attributes.txt"))
    (loop for line = (read-line in nil)
          while line
          unless (char= (char line 0) #\#)
            do (destructuring-bind (attribute &rest elements) (uiop:split-string line :separator " ")
                 (dolist (element elements)
                   (is equal '() (names-kept-unsaid
                                  (lambda (name)
                                    (tuatara.defaults::odt-import-clean
                                     (format nil "<~a ~a=\"~a\"></~a>" element attribute name element))))
                       "~a of ~a" attribute element))))))

(define-test (template-import no-word-attribute-keeps-a-name-unsaid)
  ;; the same for the attributes of a Word document that may hold a word, and for one not known
  (loop for (attribute . elements) in
        (cons '("w:foo" "w:zzz")
              (loop for attribute being the hash-keys of tuatara.defaults::*docx-known-attributes*
                      using (hash-value known)
                    collect (cons attribute (substitute (if (find #\: attribute) "w:zzz" "a:zzz") t
                                                        (alexandria:hash-table-keys known)))))
        ;; a field's instruction is looked at before, word by word
        unless (string= attribute "w:instr")
          do (dolist (element elements)
               (is equal '() (names-kept-unsaid
                              (lambda (name)
                                (tuatara.defaults::docx-import-known
                                 (format nil "<~a ~a=\"~a\"></~a>" element attribute name element))))
                   "~a of ~a" attribute element))))

(define-test (odt-templates words-of-the-format-are-kept)
  ;; numbers, measures, colours, the format's own words and the lines of a drawing stay as they are, a chain of
  ;; frames holds together, and a shape of a name not known is drawn by its lines
  (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
    (dolist (tag '("<style:text-properties fo:font-size=\"12pt\" fo:color=\"#102030\" fo:font-weight=\"bold\" style:text-position=\"super 58%\" style:font-name=\"Kiwi Sans\" fo:language=\"mi\" fo:country=\"NZ\" loext:hyphenation-word-char-count=\"no-limit\"/>"
                   "<style:paragraph-properties fo:border-top=\"0.06pt solid #000000\" fo:text-align=\"justify\" style:writing-mode=\"lr-tb\" fo:margin-left=\"-1.25cm\" style:shadow=\"#808080 0.18cm 0.18cm\"/>"
                   "<draw:enhanced-geometry svg:viewBox=\"0 0 21600 21600\" draw:type=\"ellipse\" draw:enhanced-path=\"U 10800 ?f0 $1 10800 0 360 Z N\"/>"
                   "<draw:equation draw:name=\"f0\" draw:formula=\"if(?f1 ,left+$0 *sin(45*(pi/180)),width-3)\"/>"
                   "<style:map style:condition=\"value()&gt;=0\" style:apply-style-name=\"N104P0\"/>"))
      (is string= tag (tuatara.defaults::odt-import-clean tag)))
    (is string= "<draw:frame draw:name=\"frame_1\"><draw:text-box draw:chain-next-name=\"frame_2\"/></draw:frame><draw:frame draw:name=\"frame_2\"/>"
        (tuatara.defaults::odt-import-clean "<draw:frame draw:name=\"Kim's\"><draw:text-box draw:chain-next-name=\"Kim's too\"/></draw:frame><draw:frame draw:name=\"Kim's too\"/>"))
    (is string= "<draw:enhanced-geometry draw:type=\"non-primitive\" draw:enhanced-path=\"M 0 0 L 1 1 N\"/>"
        (tuatara.defaults::odt-import-clean
         "<draw:enhanced-geometry draw:type=\"kimowner\" draw:enhanced-path=\"M 0 0 L 1 1 N\"/>"))))

;; a drawing of very many lines is looked at whole, and a look written to be slow to judge is judged at once
(define-test (odt-templates long-values-judged)
  (let* ((path (format nil "M 0 0~{ L ~d ~:*~d~} N" (alexandria:iota 60000)))
         (tag (format nil "<draw:enhanced-geometry draw:enhanced-path=\"~a\"/>" path)))
    (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
      (true (string= tag (tuatara.defaults::odt-import-clean tag))))
    (false (tuatara.defaults::office-made-of-p tuatara.defaults::*odt-drawing-value* (format nil "~a kim" path)))
    (true (tuatara.defaults::office-font-look-p "SemiBold Italic"))
    (true (< (nth-value 1 (measuring (false (tuatara.defaults::office-font-look-p
                                             (format nil "~{~a~}x" (make-list 400 :initial-element "light "))))))
             1))))

(define-test (template-import lines-of-a-drawing-are-no-names)
  ;; the letters that draw a line stay, however they stand together; a short name among them goes
  (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
    (dolist (path '("m10800,l,21600r21600,xe" "m@9,l@10,em@11,21600l@12,21600e"
                    "al10800,10800,10800,10800,@2@14nfxar@0,0,@1,1xnsem1,1l2,2e"))
      (let ((tag (format nil "<v:shapetype path=\"~a\"/>" path)))
        (is string= tag (tuatara.defaults::docx-import-known tag))))
    (dolist (name '("kim" "Kim" "mercer" "m1,1 kim l2,2"))
      (is string= "<v:shapetype/>"
          (tuatara.defaults::docx-import-known (format nil "<v:shapetype path=\"~a\"/>" name))))))

(define-test (template-import content-controls-lose-names-and-choices)
  ;; a control stays what it is; its title, its tag and what it offers to choose from are the document's
  (with-test-directory (dir)
    (multiple-value-bind (note words details)
        (import-docx-into dir (docx-of (merge-pathnames "c.docx" dir)
                                       "<w:p><w:sdt><w:sdtPr><w:alias w:val=\"C:\\Users\\kimowner\\a\"/><w:tag w:val=\"C:\\Users\\kimowner\\x\"/><w:dropDownList><w:listItem w:displayText=\"Jane Doe\" w:value=\"jane.doe@example.org\"/></w:dropDownList></w:sdtPr><w:sdtContent><w:r><w:t>Pick</w:t></w:r></w:sdtContent></w:sdt></w:p><w:p><w:sdt><w:sdtPr><w:tag w:val=\"opened\"/><w:date><w:dateFormat w:val=\"d MMMM 'Kim Owner' yyyy\"/></w:date></w:sdtPr><w:sdtContent><w:r><w:t>1 May</w:t></w:r></w:sdtContent></w:sdt></w:p><w:p><w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText> SAVEDATE \\@ \"d MMMM 'Kim Owner' yyyy\" </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>1</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:p>"
                                       '())
                          "c")
      (let ((document (alexandria:read-file-into-string (merge-pathnames "t/c/word/document.xml" dir)))
            (note (alexandria:read-file-into-string note)))
        (true (search "<w:dropDownList>" document) "~a" document)
        (dolist (name '("Jane" "jane.doe" "kimowner" "Kim Owner"))
          (false (search name document) "~a in ~a" name document))
        (dolist (name '("jane.doe" "kimowner" "Kim Owner")) (false (search name note) "~a in ~a" name note))
        (true (member "the names and choices of its content controls left out" words :test #'string=) "~s" words)
        (true (member "Kept, choice of a list: Jane Doe" details :test #'string=) "~s" details)))))

(define-test (template-import what-stays-and-names-is-said-once)
  ;; links, mail addresses, styles and fonts a person may have named, each kind counted, and listed apart
  (with-test-directory (dir)
    (multiple-value-bind (note words details)
        (import-docx-into dir (docx-of (merge-pathnames "k.docx" dir)
                                       "<w:p><w:hyperlink r:id=\"a\"><w:r><w:t>l</w:t></w:r></w:hyperlink><w:hyperlink r:id=\"b\"><w:r><w:t>m</w:t></w:r></w:hyperlink></w:p>"
                                       '(("a" "hyperlink" "https://example.org/kim" t)
                                         ("b" "hyperlink" "mailto:kim@example.org" t)
                                         ("s" "styles" "styles.xml"))
                                       (cons "word/styles.xml"
                                             (format nil "<w:styles ~a><w:style w:type=\"paragraph\" w:styleId=\"KimsReport\"><w:name w:val=\"Kims Report\"/><w:rPr><w:rFonts w:ascii=\"Kiwi Sans\"/></w:rPr></w:style><w:style w:type=\"paragraph\" w:styleId=\"Heading1\"><w:name w:val=\"heading 1\"/></w:style></w:styles>"
                                                     *docx-report-w*)))
                          "k")
      (declare (ignore note))
      (true (member "it keeps, and they may name somebody: 1 link, 1 mail address, 1 style name, 1 font name (each in *Messages*)"
                    words :test #'string=)
            "~s" words)
      (dolist (line '("Kept, link: https://example.org/kim" "Kept, mail address: kim@example.org"
                      "Kept, style name: Kims Report" "Kept, font name: Kiwi Sans"))
        (true (member line details :test #'string=) "~a in ~s" line details)))))

(defun webp-test-octets ()
  "A WebP made for the tests that holds the EXIF of a photograph alone."
  (let ((exif (octets-of "Exif" 0 0 *exif-test-tiff*)))
    (octets-of "RIFF" (le-octets (+ 4 8 (length exif) (mod (length exif) 2)) 4) "WEBP"
               "EXIF" (le-octets (length exif) 4) exif (if (oddp (length exif)) (octets-of 0) #()))))

(define-test (template-import pictures-with-data-of-their-own-are-named)
  ;; by the name each has in the template and the kinds of data alone, and the picture is left as it is; one with
  ;; none is not, and one whose data is not read is said to be
  (let ((pictures (list (cons "photo.jpg" (jpeg-test-octets)) (cons "scan.webp" (webp-test-octets))
                        (cons "plain.png" *small-png*)
                        (cons "note.png" (png-test-octets (cons "tEXt" (octets-of "Author" 0 "Ana Timaru")))))))
    (labels ((check (dir made words details expected)
               (true (find "3 pictures with data of their own" words :test #'search) "~s" words)
               (is = 3 (count "Kept, picture with data of its own" details :test #'search))
               (dolist (line expected) (true (member line details :test #'string=) "~s in ~s" line details))
               (let ((note (alexandria:read-file-into-string made)))
                 (dolist (text (append words details (list note)))
                   (dolist (value '("Ana" "Kea Cameras" "41.28")) (false (search value text) "~a in ~a" value text)))
                 (false (search "data of its own" note)))
               (true (find-if (lambda (file) (equalp (jpeg-test-octets) (alexandria:read-file-into-byte-vector file)))
                              (directory (merge-pathnames "**/*.jpg" dir)))))
             (lines (directory names)
               (loop for name in names
                     for kinds in '("camera, date, place (GPS), author, comment, program, a small picture within it"
                                    "camera, date, place (GPS), comment, program, a small picture within it" "author")
                     collect (format nil "Kept, picture with data of its own: ~a~a (~a)" directory name kinds)))
             (docx-import-of (dir pictures)
               (let ((relations (loop for (name) in pictures collect (list name "image" (format nil "media/~a" name)))))
                 (import-docx-into dir (apply #'docx-of (merge-pathnames "p.docx" dir)
                                              (format nil "~{<w:p><w:r><w:drawing><a:blip r:embed='~a'/></w:drawing></w:r></w:p>~}"
                                                      (mapcar #'car pictures))
                                              relations
                                              (loop for (name . octets) in pictures
                                                    collect (cons (format nil "word/media/~a" name) octets)))
                                   "p"))))
      (with-test-directory (dir)
        (multiple-value-bind (made words details) (docx-import-of dir pictures)
          (check dir made words details (lines "word/media/" '("part_1.jpg" "part_2.webp" "part_4.png")))))
      (with-test-directory (dir)
        (multiple-value-bind (made words details)
            (import-odt-into dir (write-odt-parts
                                  dir "p" (list* (cons "content.xml"
                                                       (odt-content-xml
                                                        (format nil "~{<text:p><draw:frame><draw:image xlink:href=\"Pictures/~a\"/></draw:frame></text:p>~}"
                                                                (mapcar #'car pictures))))
                                                 (loop for (name . octets) in pictures
                                                       collect (cons (format nil "Pictures/~a" name) octets))))
                             "p")
          (check dir made words details (lines "Pictures/" '("part_1.jpg" "part_2.webp" "part_4.png")))))
      ;; a broken one is kept, and what of it was not read is said
      (with-test-directory (dir)
        (let* ((tuatara.defaults::*metadata-xmp-most* 10)
               (broken (octets-of #xFF #xD8 #xFF #xE1 (be-octets 9 2) "Exif" 0 0 "I" "<x:xmpmeta broken</x:xmpmeta>")))
          (multiple-value-bind (made words details) (docx-import-of dir (list (cons "broken.jpg" broken)))
            (declare (ignore made))
            (true (find "1 picture whose own data could not be read" words :test #'search) "~s" words)
            (true (find "could not be read: word/media/part_1.jpg" details :test #'search) "~s" details)))))))

(define-test (template-import names-given-never-meet-the-documents-own)
  ;; a shape's place that has a name such as an import gives keeps apart from the one given
  (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
    (is string= "own_1" (tuatara.defaults::docx-guide-name "KimPlace"))
    (is equal '("own1" "own_2" "own_1") (mapcar #'tuatara.defaults::docx-guide-name '("own1" "own_1" "KimPlace")))
    (is equal '("e_1" "e_2" "e1" "e_1")
        (mapcar #'tuatara.defaults::odt-equation-name '("KimSum" "e_1" "e1" "KimSum")))))

(define-test (template-import nothing-said-that-is-not-so)
  ;; a field made text fetches nothing from the template; empty holders of macros and forms are no macros or forms
  (with-test-directory (dir)
    (let ((words (nth-value 1 (import-docx-into
                               dir (docx-of (merge-pathnames "f.docx" dir)
                                            (format nil "~{<w:p><w:r><w:fldChar w:fldCharType=\"begin\"/></w:r><w:r><w:instrText> ~a </w:instrText></w:r><w:r><w:fldChar w:fldCharType=\"separate\"/></w:r><w:r><w:t>shown</w:t></w:r><w:r><w:fldChar w:fldCharType=\"end\"/></w:r></w:p>~}"
                                                    '("DDEAUTO Excel a.xls b" "INCLUDETEXT c.docx"
                                                      "MACROBUTTON Go press"))
                                            '())
                               "f"))))
      (false (find-if (lambda (said) (search "fetches from elsewhere" said)) words) "~s" words))
    (flet ((said (name content)
             (nth-value 1 (import-odt-into dir (write-odt-parts dir name `(("content.xml" . ,content))) name))))
      (let ((words (said "empty" (cl-ppcre:regex-replace
                                  "<office:automatic-styles>"
                                  (odt-content-xml "<office:forms office:x=\"1\"></office:forms><text:p>Hi</text:p><text:h>H</text:h>")
                                  "<office:scripts></office:scripts><office:automatic-styles>"))))
        (false (member "its macros left out" words :test #'string=) "~s" words)
        (false (member "its forms left out" words :test #'string=) "~s" words))
      (true (member "its macros left out"
                    (said "held" (cl-ppcre:regex-replace
                                  "<office:automatic-styles>" (odt-content-xml "<text:p>Hi</text:p><text:h>H</text:h>")
                                  "<office:scripts><office:script script:language=\"x\">go()</office:script></office:scripts><office:automatic-styles>"))
                    :test #'string=)))))

(define-test (template-import diagrams-go-whole)
  ;; a diagram whose parts are missing leaves no frame of nothing in the page
  (let* ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import))
         (xml (tuatara.defaults::docx-import-known
               "<w:p><w:r><w:t>a</w:t></w:r><w:r><w:drawing><wp:inline><a:graphic><a:graphicData uri=\"http://schemas.openxmlformats.org/drawingml/2006/diagram\"><dgm:relIds r:dm=\"x\"/></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>")))
    (is string= "<w:p><w:r><w:t>a</w:t></w:r><w:r></w:r></w:p>" xml)
    (is equal '("its charts and diagrams left out")
        (tuatara.defaults::template-import-notes tuatara.defaults::*template-import*))))

(define-test (template-import tables-of-no-rows-go)
  ;; a condition that takes every row of a table takes the table, one within another too
  (flet ((left (xml) (tuatara.defaults::office-without-empty-tables xml "w:tbl" "w:tr")))
    (is string= "<w:p/>" (left "<w:tbl><w:tblPr/></w:tbl><w:p/>"))
    (is string= "<w:tbl><w:tr><w:tc><w:p/></w:tc></w:tr></w:tbl>"
        (left "<w:tbl><w:tr><w:tc><w:tbl><w:tblGrid/></w:tbl><w:p/></w:tc></w:tr></w:tbl>"))
    (let ((whole "<w:tbl><w:tblPr/><w:tr w:x=\"1\"><w:tc/></w:tr></w:tbl><w:tbl><w:tr/></w:tbl>"))
      (is eq whole (left whole)))))

(define-test (odt-templates lines-measured-as-in-the-document)
  ;; how finely lines are measured is a setting of the layout, whatever its name says of a printer
  (with-test-directory (dir)
    (flet ((settings (value)
             (import-odt-into dir
                              (write-odt-parts dir value
                                               `(("content.xml"
                                                  . ,(odt-content-xml "<text:p>Hi</text:p><text:h>H</text:h>"))
                                                 ("settings.xml" . ,(format nil "<office:document-settings ~a xmlns:config=\"urn:oasis:names:tc:opendocument:xmlns:config:1.0\"><office:settings><config:config-item config:name=\"PrinterIndependentLayout\" config:type=\"string\">~a</config:config-item><config:config-item config:name=\"PrinterName\" config:type=\"string\">Kims</config:config-item></office:settings></office:document-settings>"
                                                                            *odt-names* value))))
                              value)
             (alexandria:read-file-into-string (merge-pathnames (format nil "~a-odt/settings.xml" value) dir))))
      (true (search "config:name=\"PrinterIndependentLayout\" config:type=\"string\">high-resolution<"
                    (settings "high-resolution")))
      (false (search "Kims" (settings "disabled")))
      (false (search "PrinterIndependentLayout" (settings "kimowner"))))))

(defun design-kept (tag)
  "What the import of an OpenDocument text or, where TAG is none of its, of a Word document leaves of TAG."
  (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import))
        (tuatara.defaults::*odf-styles* (make-hash-table :test 'equal)))
    (if (cl-ppcre:scan "\\A<(?:a|w|wp|v|pic):" tag)
        (tuatara.defaults::docx-import-known tag)
        (tuatara.defaults::odt-import-clean tag))))

(define-test (odt-templates drawing-values-kept-as-the-standard-writes-them)
  ;; fractions, units, functions, exponents, an outline of several, a sum a person named; a name among them goes
  (loop for (element attribute . values) in
        '(("style:graphic-properties" "fo:clip" "rect(0.4925in, 1.5in, -0.1in, 0in)" "rect(1.2cm 0.5cm 0cm 3cm)"
           "rect(auto, 1pt, 2mm, 3pc)")
          ("draw:frame" "draw:transform" "rotate (0.5236) translate (1.2in 3.4in)" "matrix(1 0 0 1 2.5cm -1e-3cm)"
           "skewX (0.2) scale(.5,.5)")
          ("draw:path" "svg:d" "M0 0c1 2 3 4 5 6zM10-20l3 4" "m0 0h4000v3000h-4000zm1e2.5l.5.5zZ"
           "M 1,2 A 5 5 0 0 1 10 10 Z")
          ("draw:enhanced-geometry" "draw:enhanced-path" "M ?f0 0 L 21600 ?f1 X 0 $1 Y ?f2 $0 Z N F M 0 0 N"
           "U 10800 10800 ?f0 ?f0 0 360 ZN")
          ("draw:equation" "draw:formula" "$0 *cos(pi/180)-if(?f1 ,2,width)" "logheight/2+1.5e3")
          ("draw:polygon" "draw:points" "0,0 4000,500.5 -3000,3000"))
        do (dolist (value values)
             (let ((tag (format nil "<~a ~a=\"~a\"/>" element attribute value)))
               ;; what else the element must have is not asked here
               (is string= tag (design-kept tag))))
           (dolist (name '("Matt" "chaz" "JOHN" "mark 12" "Lena 1 2"))
             (false (search name (design-kept (format nil "<~a ~a=\"~a\"/>" element attribute name))) "~a in ~a" name
                    attribute)))
  (is string= "<draw:enhanced-geometry draw:enhanced-path=\"M ?e_1 0 L ?f3 1 N\"><draw:equation draw:name=\"e_1\" draw:formula=\"?f3 -1\"/></draw:enhanced-geometry>"
      (design-kept "<draw:enhanced-geometry draw:enhanced-path=\"M ?Kims_edge 0 L ?f3 1 N\"><draw:equation draw:name=\"Kims_edge\" draw:formula=\"?f3 -1\"/></draw:enhanced-geometry>")))

(define-test (odt-templates elements-keep-what-the-format-requires)
  ;; what cannot be there without a value goes whole or has another; a style a person named by where a file is has a
  ;; name still, the same wherever it is used
  (is string= "<draw:g></draw:g>" (design-kept "<draw:g><draw:path svg:viewBox=\"0 0 1 1\" svg:d=\"kim\"/></draw:g>"))
  (is string= "<style:style></style:style>"
      (design-kept "<style:style><style:map style:condition=\"Kim's\" style:apply-style-name=\"P1\"/></style:style>"))
  (is string= "<draw:line svg:x1=\"0cm\" svg:y1=\"1cm\"/>" (design-kept "<draw:line svg:x1=\"Kim's\" svg:y1=\"1cm\"/>"))
  (is string= "<style:style style:name=\"Own_style_1\"/><style:style style:name=\"P2\" style:parent-style-name=\"Own_style_1\"/>"
      (design-kept "<style:style style:name=\"C:/kim/a.ott\"/><style:style style:name=\"P2\" style:parent-style-name=\"C:/kim/a.ott\"/>")))

(define-test (template-import shapes-keep-what-the-format-requires)
  ;; the places a program gives a shape stay, one a person named is called another name wherever it stands, and a
  ;; value that goes leaves one that changes nothing
  (dolist (tag '("<a:rect l=\"textAreaLeft\" t=\"textAreaTop\" r=\"textAreaRight\" b=\"textAreaBottom\"/>"
                 "<a:pos x=\"GluePoint1X\" y=\"GluePoint12Y\"/>"
                 "<a:gd name=\"textAreaLeft\" fmla=\"*/ 5400 w 21600\"/>"
                 "<a:gd name=\"adj1\" fmla=\"val 25000\"/>"))
    (is string= tag (design-kept tag)))
  (is string= "<a:gd name=\"own_1\" fmla=\"+- own_2 0 w\"/><a:rect l=\"own_1\" t=\"t\" r=\"r\" b=\"own_2\"/><a:pt x=\"own_2\" y=\"0\"/>"
      (design-kept "<a:gd name=\"KimsEdge\" fmla=\"+- KimsTop 0 w\"/><a:rect l=\"KimsEdge\" t=\"t\" r=\"r\" b=\"KimsTop\"/><a:pt x=\"KimsTop\" y=\"0\"/>"))
  (is string= "<a:gd name=\"g1\" fmla=\"val 0\"/>" (design-kept "<a:gd name=\"g1\" fmla=\"Kim was here\"/>"))
  (is string= "<a:prstGeom prst=\"rect\"/>" (design-kept "<a:prstGeom prst=\"Kim's shape\"/>")))

(define-test (template-import numbers-that-may-name-are-said)
  ;; a personal, a telephone or a case number, wherever a name would be said; and a style a field's code names
  (flet ((said (function)
           (let ((tuatara.defaults::*template-import* (tuatara.defaults::make-template-import)))
             (funcall function)
             (names-kept))))
    (dolist (number '("19700101-1234" "+46 70 123 45 67" "2026-0099" "4711"))
      (is equal (list number) (said (lambda () (tuatara.defaults::template-described number))) "described ~a" number)
      (is equal (list number) (said (lambda () (tuatara.defaults::template-design-name number :styles))) "style ~a"
          number)
      (is equal (list number) (said (lambda () (tuatara.defaults::template-shown-words number))) "shown ~a" number)
      (is equal (list number) (said (lambda () (tuatara.defaults::template-field "f" :text :example number))) "field ~a"
          number))
    (dolist (name '("Heading 1" "P1234" "WW8Num12z0" "Table12.A1" "List 2"))
      (is equal '() (said (lambda () (tuatara.defaults::template-design-name name :styles))) "~a" name))
    (loop for (code . names) in '(("STYLEREF \"Kims head\"" "Kims head") ("TOC \\t \"Kims head,1\"" "Kims head")
                                  ("STYLEREF \"Heading 1\"") ("TOC \\o \"1-3\" \\h"))
          do (is equal names (said (lambda () (tuatara.defaults::docx-known-instruction code :named))) "~a" code))))

(define-test (template-import references-keep-to-their-bookmarks)
  ;; a field that shows a bookmark's words names it as the template does, however the field is written and however
  ;; often it is looked at, and never the place another bookmark has already
  (with-test-directory (dir)
    (flet ((marked (name)
             (format nil "<w:bookmarkStart w:id=\"1\" w:name=\"~a\"/><w:r><w:t>m</w:t></w:r><w:bookmarkEnd w:id=\"1\"/>"
                     name))
           (run (xml) (format nil "<w:r>~a</w:r>" xml)))
      (import-docx-into
       dir (docx-of (merge-pathnames "r.docx" dir)
                    (format nil "<w:p>~a~a</w:p><w:p>~a~a~a~a~a</w:p><w:p><w:fldSimple w:instr=\" REF place_1 \\h \">~a</w:fldSimple></w:p><w:p><w:fldSimple w:instr=\" REF Kims_mark \\h \">~a</w:fldSimple></w:p>"
                            (marked "Kims_mark") (marked "place_1") (run "<w:fldChar w:fldCharType=\"begin\"/>")
                            (run "<w:instrText> REF Kims_mark \\h </w:instrText>")
                            (run "<w:fldChar w:fldCharType=\"separate\"/>") (run "<w:t>m</w:t>")
                            (run "<w:fldChar w:fldCharType=\"end\"/>") (run "<w:t>m</w:t>") (run "<w:t>m</w:t>"))
                    '())
       "r")
      (let ((xml (alexandria:read-file-into-string (merge-pathnames "t/r/word/document.xml" dir))))
        (is equal '("place_2" "place_1")
            (loop for (name) in (mapcar (lambda (match) (cl-ppcre:all-matches-as-strings "place_\\d+" match))
                                        (cl-ppcre:all-matches-as-strings "<w:bookmarkStart[^>]*>" xml))
                  collect name))
        (is equal '("REF place_2" "REF place_1" "REF place_2") (cl-ppcre:all-matches-as-strings "REF \\w+" xml))))))

(define-test (template-import exports-name-pictures-with-data-of-their-own)
  ;; a picture that goes into a document as it is, or along with a page, is named with the kinds of data it carries, as
  ;; in a template; one with none is not, and the PDF export names the JPEG alone, a PNG's data staying out of a PDF
  (with-test-directory (dir)
    (let ((note (tuatara.io:native (merge-pathnames "note.org" dir)))
          (text (format nil "[[file:photo.jpg]]~%~%[[file:note.png]]~%~%[[file:plain.png]]~%~%[[file:note.png]]~%"))
          (photo "Kept, picture with data of its own: photo.jpg (camera, ")
          (png "Kept, picture with data of its own: note.png (author)")
          (tuatara-user:*untrusted-directories* '()))
      (loop for (name . octets) in (list (cons "photo.jpg" (jpeg-test-octets)) (cons "plain.png" *small-png*)
                                         (cons "note.png" (png-test-octets
                                                           (cons "tEXt" (octets-of "Author" 0 "Ana Timaru")))))
            do (alexandria:write-byte-vector-into-file octets (merge-pathnames name dir)))
      (flet ((check (what notes expected)
               (let ((kept (remove-if-not (lambda (note) (search "data of its own" note)) notes)))
                 (is = (length expected) (length kept) "~a: ~s" what notes)
                 (dolist (line expected) (true (find line kept :test #'search) "~a: no ~s in ~s" what line notes))
                 (false (find "Ana" kept :test #'search)))))
        (check "Word" (nth-value 2 (tuatara.defaults::org-docx-document text :file note)) (list photo png))
        (check "OpenDocument" (nth-value 2 (tuatara.defaults::org-odt-document text :file note)) (list photo png))
        (check "web page" (nth-value 2 (tuatara.defaults::org-html-document text :file note)) (list photo png))
        (dolist (enhanced '(nil t))
          (check "LaTeX" (getf (tuatara.defaults::org-latex-parts text :file note :enhanced enhanced) :notes)
                 (list photo))))
      ;; in *Messages* a line each, and in the message how many
      (with-messages-said (said)
        (is equal '("another" "it keeps 2 pictures that may tell of somebody (each in *Messages*)")
            (tuatara.defaults::kept-pictures-logged (list png "another" photo)))
        (true (search png (said)))
        (is equal '("it keeps a picture that may tell of somebody (named in *Messages*)")
            (tuatara.defaults::kept-pictures-logged (list png)))
        (is equal '() (tuatara.defaults::kept-pictures-logged '()))))))
