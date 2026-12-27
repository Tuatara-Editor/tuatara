;;;; test/office-words.lisp --- Every word an Office file shows is in the note read from it, wherever it stands.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defun odf-test-note (kind body &key (automatic "") (styles ""))
  "The note read from an OpenDocument file of KIND (text, spreadsheet,
presentation) whose body is the XML BODY, with AUTOMATIC among its styles and
STYLES the inside of its styles.xml."
  (tuatara.defaults::odf-read-note
   (format nil "test.~a" kind)
   :octets (tuatara.defaults::zip-octets (odf-test-parts kind body :automatic automatic :styles styles))))

(defun note-block (note start)
  "The lines of NOTE from the first beginning with START to the next empty one."
  (let* ((lines (uiop:split-string note :separator '(#\Newline)))
         (from (member start lines :test #'uiop:string-prefix-p)))
    (subseq from 0 (position "" from :test #'string=))))

;;; OpenDocument text

(define-test (office-view odf-words-in-every-shape)
  ;; the words written on a shape, and in each box of a group, are in the note, a picture beside them too
  (let ((note (odf-test-note
               "text"
               (concatenate 'string
                            "<text:p>Map <draw:custom-shape draw:name='Shape 1'><svg:title>Arrow</svg:title><text:p>north ridge</text:p></draw:custom-shape> end</text:p>"
                            "<text:p><draw:circle draw:name='C'><text:p>nest site</text:p></draw:circle></text:p>"
                            "<draw:g><draw:frame><draw:text-box><text:p>first box</text:p></draw:text-box></draw:frame><draw:g><draw:frame><draw:text-box><text:p>second box</text:p></draw:text-box></draw:frame></draw:g><draw:frame draw:name='Kea'><draw:image xlink:href='Pictures/kea.png'/></draw:frame></draw:g>"
                            "<text:p><draw:frame><draw:text-box><text:p><draw:frame><draw:image xlink:href='Pictures/kaka.png'/><svg:desc>A kaka</svg:desc></draw:frame>Figure 2</text:p></draw:text-box></draw:frame></text:p>"
                            "<text:p>Rule <draw:line draw:name='Line 3'/></text:p>"))))
    (note-holds note "Map [a drawing: Arrow] [text box: north ridge] end" "[text box: nest site]"
                "[text box: first box] [text box: second box] [picture Pictures/kea.png: Kea]"
                "[text box: [picture Pictures/kaka.png: A kaka]Figure 2]" "Rule [a drawing: Line 3]")))

(define-test (office-view odf-cells-read-as-text-is)
  ;; a cell's notes, comments, tracked changes, hidden words and shapes are read as a paragraph's are
  (let ((note (odf-test-note
               "text"
               (concatenate 'string
                            "<text:tracked-changes><text:changed-region text:id='d'><text:deletion><office:change-info><dc:creator>Ana</dc:creator></office:change-info><text:p>eleven</text:p></text:deletion></text:changed-region>"
                            "<text:changed-region text:id='i'><text:insertion><office:change-info><dc:creator>Bo</dc:creator></office:change-info></text:insertion></text:changed-region></text:tracked-changes>"
                            "<table:table><table:table-row>"
                            "<table:table-cell><text:h>Kea</text:h><text:p>seen<text:note text:note-class='footnote'><text:note-body><text:p>At dawn.</text:p></text:note-body></text:note></text:p></table:table-cell>"
                            "<table:table-cell><text:p>12<office:annotation><dc:creator>Cy</dc:creator><text:p>Check this</text:p></office:annotation></text:p></table:table-cell>"
                            "<table:table-cell><text:p><text:change text:change-id='d'/><text:change-start text:change-id='i'/>twelve<text:change-end text:change-id='i'/></text:p></table:table-cell>"
                            "<table:table-cell><text:p text:style-name='H'>secret | words</text:p></table:table-cell>"
                            "</table:table-row></table:table>")
               :automatic "<style:style style:name='H' style:family='paragraph'><style:text-properties text:display='none'/></style:style>")))
    (note-holds note "| Kea seen[fn:1] | 12[fn:c1] | +eleven+twelve | [hidden: secret \\vert{} words] |"
                "[fn:1] At dawn." "[fn:c1] Comment by Cy: Check this" "- Inserted by Bo, no time given :: twelve"
                "- Deleted by Ana, no time given :: eleven")))

(define-test (office-view odf-changes-between-paragraphs)
  ;; a tracked change over whole paragraphs, marked between them, has its words, and a deletion its place
  (let ((note (odf-test-note
               "text"
               (concatenate 'string
                            "<text:tracked-changes><text:changed-region text:id='i'><text:insertion><office:change-info><dc:creator>Ann</dc:creator></office:change-info></text:insertion></text:changed-region>"
                            "<text:changed-region text:id='d'><text:deletion><office:change-info><dc:creator>Bo</dc:creator></office:change-info><text:p>gone away</text:p></text:deletion></text:changed-region></text:tracked-changes>"
                            "<text:p>Before</text:p><text:change-start text:change-id='i'/><text:p>One more.</text:p><text:p>And another.</text:p><text:change-end text:change-id='i'/>"
                            "<text:change text:change-id='d'/><text:p>After</text:p>"))))
    (note-holds note "- Inserted by Ann, no time given :: One more. And another."
                (format nil "another.~%~%+gone away+~%~%After"))))

(define-test (office-view odf-open-insertions-in-time)
  ;; insertions begun and never ended, or ended in the order begun, take time in step with their number
  (flet ((seconds (n ended)
           (let ((body (with-output-to-string (s)
                         (format s "<text:tracked-changes>")
                         (dotimes (i n)
                           (format s "<text:changed-region text:id='c~d'><text:insertion/></text:changed-region>" i))
                         (format s "</text:tracked-changes><text:p>")
                         (dotimes (i n) (format s "<text:change-start text:change-id='c~d'/>" i))
                         (format s "~a" (make-string 2100 :initial-element #\x))
                         (dotimes (i n) (format s "<text:span>a</text:span>"))
                         (when ended (dotimes (i n) (format s "<text:change-end text:change-id='c~d'/>" i)))
                         (format s "</text:p>"))))
             (least-seconds (lambda () (odf-test-note "text" body))))))
    (dolist (ended '(nil t))
      (let ((small (seconds 1500 ended)) (large (seconds 12000 ended)))
        (true (< (/ large (max small 1/1000)) 24) "~,3fs for 1,500, ~,3fs for 12,000" small large)))))

(define-test (office-view odf-empty-rows-take-room)
  ;; a row of no cells repeated takes room in the note for each time it is given
  (let* ((tuatara.defaults::*office-note-size-limit* 5000)
         (note (odf-test-note "text" (format nil "<table:table>~{~a~}</table:table>"
                                              (make-list 200 :initial-element "<table:table-row table:number-rows-repeated='64'/>")))))
    (note-holds note "The rest is left out")))

(define-test (office-view odf-lists-go-on)
  ;; a list going on from one before has its numbers, one its own start, and a header none
  (flet ((item (text) (format nil "<text:list-item><text:p>~a</text:p></text:list-item>" text)))
    (let ((note (odf-test-note
                 "text"
                 (concatenate 'string
                              "<text:list xml:id='a' text:style-name='L'>" (item "One") (item "Two") "</text:list><text:p>Between</text:p>"
                              "<text:list text:style-name='L' text:continue-numbering='true'>" (item "Three") "</text:list><text:p>Again</text:p>"
                              "<text:list text:style-name='L'>" (item "Fresh") "</text:list><text:p>Back</text:p>"
                              "<text:list text:style-name='L' text:continue-list='a'><text:list-header><text:p>Heads</text:p></text:list-header>" (item "Third")
                              "<text:list-item text:start-value='7'><text:p>Seventh</text:p></text:list-item>" (item "Eighth") "</text:list><text:p>Other</text:p>"
                              "<text:list text:style-name='M'>" (item "Fourth") "</text:list>")
                 :automatic "<text:list-style style:name='L'><text:list-level-style-number text:level='1'/></text:list-style><text:list-style style:name='M'><text:list-level-style-number text:level='1' text:start-value='4'/></text:list-style>")))
      (note-holds note (format nil "1. One~%2. Two~%~%Between~%~%3. Three~%~%Again~%~%1. Fresh~%~%Back~%~%- Heads~%3. Third~%7. Seventh~%8. Eighth~%~%Other~%~%4. Fourth~%")))))

;;; OpenDocument spreadsheets and presentations

(define-test (office-view odf-sheet-shapes-and-headers)
  ;; what is drawn over a sheet, in a cell too, and what its pages are printed with
  (let ((note (odf-test-note
               "spreadsheet"
               (concatenate 'string
                            "<table:table table:name='S'><table:shapes><draw:frame><draw:text-box><text:p>over the sheet</text:p></draw:text-box></draw:frame></table:shapes>"
                            "<table:table-row><table:table-cell office:value-type='string'><text:p>Kea</text:p><office:annotation><text:p>a comment</text:p></office:annotation></table:table-cell></table:table-row>"
                            "<table:table-row><table:table-cell><draw:custom-shape><text:p>in a cell</text:p></draw:custom-shape></table:table-cell></table:table-row></table:table>")
               :styles "<office:master-styles><style:master-page style:name='Default'><style:header><text:p>Case 12</text:p></style:header><style:footer style:display='false'><text:p>Old footer</text:p></style:footer></style:master-page></office:master-styles>")))
    (note-holds note (format nil "Drawn over it:~%- over the sheet~%- in a cell~%")
                "- Header (page style Default) :: Case 12" "- Footer (page style Default, not shown) :: Old footer")
    (is = 1 (cl-ppcre:count-matches "a comment" note))))

(define-test (office-view odf-slide-words-in-every-shape)
  ;; a slide's words are read whatever kind of shape holds them, its comments apart
  (let ((kinds '("connector" "line" "circle" "regular-polygon" "polyline" "caption" "measure" "ellipse" "path")))
    (let ((note (odf-test-note
                 "presentation"
                 (format nil "<draw:page><office:annotation><dc:creator>Cy</dc:creator><text:p>a remark</text:p></office:annotation><draw:g>~{<draw:~a><svg:title>T</svg:title><text:p>words of ~:*~a</text:p></draw:~:*~a>~}</draw:g></draw:page>"
                         kinds))))
      (dolist (kind kinds) (note-holds note (format nil "- words of ~a~%" kind)))
      (is = 1 (cl-ppcre:count-matches "a remark" note)))))

;;; Word documents

(define-test (docx-view word-rows-and-cells-in-controls)
  ;; a row or a cell in a content control or custom XML is in the table as any other
  (flet ((cell (text) (format nil "<w:tc>~a</w:tc>" (docx-test-paragraph text)))
         (control (inside) (format nil "<w:sdt><w:sdtPr/><w:sdtContent>~a</w:sdtContent></w:sdt>" inside)))
    (let ((note (docx-test-note
                 (docx-test-body
                  (format nil "<w:tbl><w:tr>~a~a</w:tr>~a<w:customXml><w:tr>~a~a</w:tr></w:customXml></w:tbl>"
                          (cell "Bird") (control (cell "Count"))
                          (control (format nil "~a" (format nil "<w:tr>~a~a</w:tr>" (cell "Kea") (cell "12"))))
                          (cell "Kaka") (cell "3"))))))
      (note-holds note (format nil "| Bird | Count |~%|-~%| Kea | 12 |~%| Kaka | 3 |~%")))))

(define-test (docx-view word-every-text-box)
  ;; each text box of a group is read, with its picture, a heading's words in one no markup
  (let ((note (docx-test-note
               (cons "word/styles.xml" (format nil "<w:styles ~a><w:style w:styleId='H'><w:name w:val='heading 1'/></w:style></w:styles>" *ooxml-test-w*))
               (docx-test-body
                (format nil "<w:p><w:r><w:drawing><wgp>~{<w:txbxContent>~a</w:txbxContent>~}<a:blip xmlns:a='http://schemas.openxmlformats.org/drawingml/2006/main'/></wgp></w:drawing></w:r></w:p>"
                        (list (docx-test-paragraph "box one" "<w:pStyle w:val='H'/>") (docx-test-paragraph "box two")))))))
    (note-holds note "[text box: box one] [text box: box two] [picture]")))

(define-test (docx-view word-ruby-and-symbols)
  ;; words with their reading over them, and a symbol of a font, are in the text
  (note-holds (docx-test-note
               (docx-test-body "<w:p><w:r><w:ruby><w:rubyPr/><w:rt><w:r><w:t>kana</w:t></w:r></w:rt><w:rubyBase><w:r><w:t>base</w:t></w:r></w:rubyBase></w:ruby></w:r><w:r><w:t xml:space='preserve'> yes </w:t><w:sym w:font='Wingdings' w:char='F0FC'/><w:sym w:font='Arial' w:char='00E9'/></w:r></w:p>"))
              "base(kana) yes [symbol F0FC, Wingdings]é"))

(define-test (docx-view word-lists-and-headings-by-style)
  ;; an item by its style alone is one, at the level the list gives the style; a paragraph taken out of the
  ;; list is none; a style based on a heading's is a heading
  (let ((note (docx-test-note
               (cons "word/styles.xml"
                     (format nil "<w:styles ~a><w:style w:styleId='LB'><w:name w:val='List Bullet'/><w:pPr><w:numPr><w:numId w:val='1'/></w:numPr></w:pPr></w:style><w:style w:styleId='LN'><w:pPr><w:numPr><w:numId w:val='2'/></w:numPr></w:pPr></w:style><w:style w:styleId='LN2'><w:basedOn w:val='LN'/><w:pPr><w:numPr><w:numId w:val='2'/></w:numPr></w:pPr></w:style><w:style w:styleId='Mine'><w:basedOn w:val='LN'/></w:style><w:style w:styleId='H1'><w:name w:val='heading 1'/></w:style><w:style w:styleId='Part'><w:basedOn w:val='H1'/></w:style></w:styles>" *ooxml-test-w*))
               (cons "word/numbering.xml"
                     (format nil "<w:numbering ~a><w:abstractNum w:abstractNumId='0'><w:lvl w:ilvl='0'><w:numFmt w:val='bullet'/></w:lvl></w:abstractNum><w:abstractNum w:abstractNumId='1'><w:lvl w:ilvl='0'><w:start w:val='1'/><w:numFmt w:val='decimal'/><w:lvlText w:val='%1.'/></w:lvl><w:lvl w:ilvl='1'><w:start w:val='1'/><w:pStyle w:val='LN2'/><w:numFmt w:val='decimal'/><w:lvlText w:val='%2.'/></w:lvl></w:abstractNum><w:num w:numId='1'><w:abstractNumId w:val='0'/></w:num><w:num w:numId='2'><w:abstractNumId w:val='1'/></w:num></w:numbering>" *ooxml-test-w*))
               (docx-test-body
                (format nil "~{~a~}"
                        (loop for (text style more) in '(("Chapter" "Part") ("dot" "LB") ("first" "LN") ("inner" "LN2")
                                                         ("second" "Mine")
                                                         ("plain" "LN" "<w:numPr><w:numId w:val='0'/></w:numPr>"))
                              collect (docx-test-paragraph text (format nil "<w:pStyle w:val='~a'/>~@[~a~]" style more))))))))
    (note-holds note "** Chapter" (format nil "- dot~%1. first~%  1. inner~%2. second~%~%plain~%"))))

(define-test (docx-view word-headings-stay-in-their-line)
  ;; a paragraph of a heading's style in a comment or a header has no stars in the line it is written on
  (let* ((styles (cons "word/styles.xml" (format nil "<w:styles ~a><w:style w:styleId='H'><w:name w:val='heading 1'/></w:style></w:styles>" *ooxml-test-w*)))
         (heading (docx-test-paragraph "HEADWORDS" "<w:pStyle w:val='H'/>"))
         (note (docx-test-note
                styles
                (cons "word/_rels/document.xml.rels"
                      (format nil "<Relationships ~a><Relationship Id='r1' Type='~a/header' Target='header1.xml'/><Relationship Id='r2' Type='~:*~a/header' Target='header1.xml'/></Relationships>" *ooxml-test-relations* *ooxml-test-types*))
                (cons "word/header1.xml" (format nil "<w:hdr ~a>~a</w:hdr>" *ooxml-test-w* heading))
                (cons "word/comments.xml" (format nil "<w:comments ~a><w:comment w:id='4' w:author='An'>~a</w:comment></w:comments>" *ooxml-test-w* heading))
                (docx-test-body "<w:p><w:r><w:t>x</w:t><w:commentReference w:id='4'/></w:r></w:p>"))))
    (note-holds note "Comment by An: HEADWORDS")
    (is = 1 (cl-ppcre:count-matches "- Header \\(word/header1.xml\\) :: HEADWORDS" note))))

(define-test (docx-view pages-and-words-said-alike)
  (flet ((said (app)
           (first (note-block (docx-test-note (cons "docProps/app.xml" (format nil "<Properties xmlns='http://schemas.openxmlformats.org/officeDocument/2006/extended-properties'>~a</Properties>" app))
                                              (docx-test-body ""))
                              "- Pages, words"))))
    (is equal "- Pages, words :: 500 words" (said "<Words>500</Words>"))
    (is equal "- Pages, words :: 2 pages" (said "<Pages>2</Pages>"))
    (is equal "- Pages, words :: 2 pages, 500 words" (said "<Words>500</Words><Pages>2</Pages>"))))

(define-test (docx-view many-note-references-in-time)
  ;; references to notes and comments take time in step with their number
  (flet ((seconds (n)
           (let ((body (docx-test-body
                        (with-output-to-string (s)
                          (format s "<w:p>")
                          (dotimes (i n)
                            (format s "<w:r><w:footnoteReference w:id='~d'/><w:commentReference w:id='~:*~d'/></w:r>" i))
                          (format s "</w:p>")))))
             (least-seconds (lambda () (docx-test-note body))))))
    (let ((small (seconds 1500)) (large (seconds 12000)))
      (true (< (/ large (max small 1/1000)) 24) "~,3fs for 1,500, ~,3fs for 12,000" small large))))

;;; Excel workbooks

(define-test (office-view workbook-page-headers-read)
  ;; what a sheet's pages are printed with is said, its codes as words
  (is equal "left: Case 12 & co; centre: page [page] of [pages]; right: [file]"
      (tuatara.defaults::sheet-header-words "&L&\"Arial,Bold\"&12Case 12 && co&Cpage &P of &N&R&KFF0000&F"))
  (is equal "centre: Plain &" (tuatara.defaults::sheet-header-words "Plain &"))
  (is equal "" (tuatara.defaults::sheet-header-words "&L&B&C&R"))
  (with-test-directory (dir)
    (let* ((sheet (cdr (assoc "xl/worksheets/sheet2.xml" *xlsx-test-parts* :test #'string=)))
           (parts (replaced-parts *xlsx-test-parts* :|xl/worksheets/sheet2.xml|
                                  (cl-ppcre:regex-replace "</worksheet>" sheet "<headerFooter><oddHeader>&amp;LBo | Kaikoura</oddHeader><evenFooter>&amp;RDraft</evenFooter></headerFooter></worksheet>")))
           (note (tuatara.defaults::xlsx-read-note (write-office-test-file (merge-pathnames "h.xlsx" dir) parts))))
      (note-holds note (format nil "Printed on its pages:~%- Header :: left: Bo | Kaikoura~%- Footer, even pages :: right: Draft~%")))))
