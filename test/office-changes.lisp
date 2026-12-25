;;;; test/office-changes.lisp --- Every tracked change of a document is told of, with who made it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(defvar *changes-made* '()
  "The changes made for a test document, the last first, each (WHAT AUTHOR): what its list says it did.")

(defun change-made (name what &key (xml "") (more ""))
  "The XML of a change, the element NAME around XML with the attributes MORE, by an author no other change has;
WHAT, what the list of changes says it did."
  (let ((author (format nil "Author~dQ" (length *changes-made*))))
    (push (list what author) *changes-made*)
    (format nil "<w:~a w:id='~d' w:author='~a' w:date='2026-01-02T03:04:05Z'~a>~a</w:~a>" name (length *changes-made*)
            author more xml name)))

(defun random-properties (name random &rest changes)
  "The properties element NAME of a Word document with those of CHANGES, each (ELEMENT WHAT XML), that RANDOM picks."
  (format nil "<w:~a>~{~a~}</w:~a>" name
          (loop for (element what xml) in changes
                when (zerop (random 3 random)) collect (change-made element what :xml (or xml "")))
          name))

(defun random-changed-words (depth random)
  "Runs of a Word document with changes within changes, no deeper than DEPTH, as RANDOM picks them."
  (format nil "~{~a~}"
          (loop repeat (1+ (random 3 random))
                collect (let ((pick (if (plusp depth) (random 9 random) 0)))
                          (if (< 0 pick 7)
                              (destructuring-bind (name what)
                                  (elt '(("ins" "Inserted") ("del" "Deleted") ("moveFrom" "Moved from here")
                                         ("moveTo" "Moved here") ("ins" "Inserted") ("del" "Deleted"))
                                       (1- pick))
                                (change-made name what :xml (random-changed-words (1- depth) random)))
                              (format nil "<w:r>~a~a</w:r>"
                                      (random-properties "rPr" random '("rPrChange" "Formatting changed" "<w:rPr/>"))
                                      (if (= pick 7)
                                          (format nil
                                                  "<w:pict><v:textbox><w:txbxContent>~a</w:txbxContent></v:textbox></w:pict>"
                                                  (random-changed-blocks (1- depth) random))
                                          (format nil "<w:t>word~d</w:t>" (random 1000 random)))))))))

(defun random-changed-blocks (depth random)
  "Paragraphs and tables of a Word document with changes within changes, no deeper than DEPTH, as RANDOM picks them."
  (format nil "~{~a~}"
          (loop repeat (1+ (random 2 random))
                collect (if (and (plusp depth) (zerop (random 3 random)))
                            (format nil "<w:tbl>~a<w:tr>~a<w:tc>~a~a</w:tc></w:tr></w:tbl>"
                                    (random-properties "tblPr" random '("tblPrChange" "Formatting changed"))
                                    (random-properties "trPr" random '("ins" "Row inserted") '("del" "Row deleted")
                                                       '("trPrChange" "Formatting changed"))
                                    (random-properties "tcPr" random '("cellIns" "Cell inserted")
                                                       '("tcPrChange" "Formatting changed"))
                                    (random-changed-blocks (1- depth) random))
                            (format nil "<w:p><w:pPr>~a~a</w:pPr>~a</w:p>"
                                    (random-properties "rPr" random '("ins" "End of a paragraph inserted")
                                                       '("del" "End of a paragraph deleted"))
                                    (if (zerop (random 3 random))
                                        (change-made "pPrChange" "Formatting changed" :xml "<w:pPr/>")
                                        "")
                                    (random-changed-words depth random))))))

(defun changes-not-told (told &optional (made *changes-made*))
  "Those of MADE that TOLD, the lines listing a document's changes, does not name with what they did."
  (remove-if (lambda (change) (search (format nil "~a by ~a, 2026-01-02" (first change) (second change)) told)) made))

(defun imported-changes (dir name parts)
  "What the import of the Word document of PARTS as NAME in DIR says in a line, what it says in *Messages* alone, and
all it wrote."
  (multiple-value-bind (note words details)
      (import-docx-into dir (write-docx-parts (merge-pathnames name dir) parts) name)
    (values (format nil "~{~a~%~}" words) (format nil "~{~a~%~}" details)
            (format nil "~a~{~a~}" (alexandria:read-file-into-string note)
                    (mapcar (lambda (file) (alexandria:read-file-into-string file :external-format :latin-1))
                            (remove-if-not #'pathname-name
                                           (directory (merge-pathnames (format nil "t/~a/**/*.*" name) dir))))))))

(define-test (docx-view changes-within-changes-are-all-told)
  ;; changes at random within each other, each by an author of its own: every one named with what it did, in the
  ;; document as text and by the import, whose template names none
  (let ((tuatara.defaults::*office-most-listed* 2000) (random (sb-ext:seed-random-state 24)))
    (with-test-directory (dir)
      (dotimes (round 40)
        (let* ((*changes-made* '())
               (body (docx-test-body (random-changed-blocks 4 random))))
          (is equal '() (changes-not-told (docx-test-note body)) "as text, ~d" round)
          (when (and *changes-made* (< round 12))
            (multiple-value-bind (said details written) (imported-changes dir (format nil "r~d" round) (list body))
              (is equal '() (changes-not-told details) "at import, ~d" round)
              (true (search "its tracked changes left out, as if accepted: " said) "~a" said)
              (false (cl-ppcre:scan "Author[0-9]+Q" written) "~d" round))))))))

(define-test (docx-view every-element-of-a-change-is-told)
  ;; each element the format has for a tracked change, and one it has not: none passed over in silence
  (flet ((told (what body)
           (let ((note (docx-test-note (docx-test-body body))))
             (is equal '() (changes-not-told note) "~a in~%~a" what note))))
    (loop for (name what where) in
          '(("ins" "Inserted" "<w:p>@</w:p>") ("del" "Deleted" "<w:p>@</w:p>")
            ("moveFrom" "Moved from here" "<w:p>@</w:p>") ("moveTo" "Moved here" "<w:p>@</w:p>")
            ("moveFromRangeStart" "Beginning of words moved from here" "<w:p>@</w:p>")
            ("moveToRangeStart" "Beginning of words moved here" "<w:p>@</w:p>")
            ("customXmlInsRangeStart" "Content control or its marks changed" "<w:p>@</w:p>")
            ("customXmlDelRangeStart" "Content control or its marks changed" "<w:p>@</w:p>")
            ("customXmlMoveFromRangeStart" "Content control or its marks changed" "<w:p>@</w:p>")
            ("customXmlMoveToRangeStart" "Content control or its marks changed" "<w:p>@</w:p>")
            ("rPrChange" "Formatting changed" "<w:p><w:r><w:rPr>@</w:rPr><w:t>x</w:t></w:r></w:p>")
            ("rPrChange" "Formatting changed" "<w:p><w:pPr><w:rPr>@</w:rPr></w:pPr></w:p>")
            ("pPrChange" "Formatting changed" "<w:p><w:pPr>@</w:pPr></w:p>")
            ("sectPrChange" "Formatting changed" "<w:sectPr>@</w:sectPr>")
            ("sectPrChange" "Formatting changed" "<w:p><w:pPr><w:sectPr>@</w:sectPr></w:pPr></w:p>")
            ("numberingChange" "Numbering changed" "<w:p><w:pPr><w:numPr>@</w:numPr></w:pPr></w:p>")
            ("ins" "Numbering changed" "<w:p><w:pPr><w:numPr>@</w:numPr></w:pPr></w:p>")
            ("tblPrChange" "Formatting changed" "<w:tbl><w:tblPr>@</w:tblPr></w:tbl>")
            ("tblGridChange" "Column widths changed" "<w:tbl><w:tblGrid>@</w:tblGrid></w:tbl>")
            ("tblPrExChange" "Formatting changed" "<w:tbl><w:tr><w:tblPrEx>@</w:tblPrEx></w:tr></w:tbl>")
            ("trPrChange" "Formatting changed" "<w:tbl><w:tr><w:trPr>@</w:trPr></w:tr></w:tbl>")
            ("ins" "Row inserted" "<w:tbl><w:tr><w:trPr>@</w:trPr></w:tr></w:tbl>")
            ("del" "Row deleted" "<w:tbl><w:tr><w:trPr>@</w:trPr></w:tr></w:tbl>")
            ("tcPrChange" "Formatting changed" "<w:tbl><w:tr><w:tc><w:tcPr>@</w:tcPr></w:tc></w:tr></w:tbl>")
            ("cellIns" "Cell inserted" "<w:tbl><w:tr><w:tc><w:tcPr>@</w:tcPr></w:tc></w:tr></w:tbl>")
            ("cellDel" "Cell deleted" "<w:tbl><w:tr><w:tc><w:tcPr>@</w:tcPr></w:tc></w:tr></w:tbl>")
            ("cellMerge" "Cells merged or split" "<w:tbl><w:tr><w:tc><w:tcPr>@</w:tcPr></w:tc></w:tr></w:tbl>")
            ("fooChange" "Another change (w:fooChange)" "<w:p><w:r>@<w:t>x</w:t></w:r></w:p>"))
          do (let* ((*changes-made* '()) (xml (change-made name what)))
               (told name (cl-ppcre:regex-replace "@" where xml))))
    ;; those of Word's later form, with a namespace of their own
    (loop for (name what) in '(("conflictIns" "Inserted, against another's change")
                               ("conflictDel" "Deleted, against another's change")
                               ("customXmlConflictInsRangeStart" "Content control or its marks changed")
                               ("customXmlConflictDelRangeStart" "Content control or its marks changed"))
          do (let* ((*changes-made* '()) (xml (change-made name what)))
               (setf xml (cl-ppcre:regex-replace "<w:" xml "<c:")
                     xml (cl-ppcre:regex-replace "</w:" xml "</c:"))
               (told name (format nil "<w:p xmlns:c='http://schemas.microsoft.com/office/word/2010/wordml'>~a</w:p>"
                                  xml))))))

(define-test (docx-view changes-outside-the-text-are-told)
  ;; a header's, a footnote's, a style's: each with the part it is in, and by the import too
  (let ((*changes-made* '())
        (w "<w:~a xmlns:w='http://schemas.openxmlformats.org/wordprocessingml/2006/main'>~a</w:~a>"))
    (let ((parts (list (docx-test-body "<w:p><w:r><w:t>Nothing changed here</w:t></w:r></w:p>")
                       (cons "word/footnotes.xml"
                             (format nil w "footnotes" (format nil "<w:footnote w:id='2'><w:p>~a</w:p></w:footnote>"
                                                               (change-made "ins" "Inserted"
                                                                            :xml "<w:r><w:t>n</w:t></w:r>"))
                                     "footnotes"))
                       (cons "word/styles.xml"
                             (format nil w "styles"
                                     (format nil
                                             "<w:style w:styleId='A'><w:name w:val='Plain'/><w:rPr>~a</w:rPr></w:style>"
                                             (change-made "rPrChange" "Formatting changed" :xml "<w:rPr/>"))
                                     "styles")))))
      (let ((note (apply #'docx-test-note parts)))
        (is equal '() (changes-not-told note) "~a" note)
        (note-holds note "in word/footnotes.xml" "in word/styles.xml :: " "the style Plain"))
      (with-test-directory (dir)
        (multiple-value-bind (said details written) (imported-changes dir "outside" parts)
          (true (search "as if accepted: 1 by Author0Q, 1 by Author1Q" said) "~a" said)
          (is equal '() (changes-not-told details) "~a" details)
          (false (search "Author" written)))))))

(define-test (docx-view changes-of-two-in-opendocument-are-told)
  ;; words one person put in and another deleted, and a change in a header: all named, by the import too
  (flet ((change (name who &optional (words ""))
           (format nil "<text:~a><office:change-info><dc:creator>~a</dc:creator><dc:date>2026-01-02</dc:date></office:change-info>~a</text:~a>"
                   name who words name)))
    (let* ((parts `(("content.xml"
                     . ,(odt-content-xml
                         (format nil "<text:tracked-changes><text:changed-region text:id='c1'>~a~a</text:changed-region></text:tracked-changes><text:p>Kept<text:change text:change-id='c1'/></text:p>"
                                 (change "deletion" "Kim" "<text:p>gone</text:p>") (change "insertion" "Ann")))))))
      (with-test-directory (dir)
        (let* ((source (write-odt-parts dir "two" parts)) (note (tuatara.defaults::odf-read-note source)))
          (note-holds note "- Tracked changes :: 2 " "- Deleted by Kim, 2026-01-02, in what was inserted by Ann :: gone"
                      "- Inserted by Ann, 2026-01-02 :: gone")
          (multiple-value-bind (made words details) (import-odt-into dir source "two")
            (declare (ignore made))
            (true (member "its tracked changes left out, as if accepted: 1 by Ann, 1 by Kim (each in *Messages*)" words
                          :test #'string=)
                  "~s" words)
            (is = 2 (length details))))))))

(defun changed-parts (named)
  "The parts of a Word document with a change in each part that can hold words or looks, its relations among them:
NAMED, called with a kind of part and the number of it, gives what the part is called."
  (let ((parts '()) (relations '()) (types '()))
    (loop for (kind root xml) in
          '(("header" "hdr" "<w:p>@</w:p>") ("footer" "ftr" "<w:p>@</w:p>")
            ("footnotes" "footnotes" "<w:footnote w:id='2'><w:p>@</w:p></w:footnote>")
            ("endnotes" "endnotes" "<w:endnote w:id='2'><w:p>@</w:p></w:endnote>")
            ("comments" "comments" "<w:comment w:id='2' w:author='Cy'><w:p>@</w:p></w:comment>")
            ("styles" "styles" "<w:style w:styleId='A'><w:name w:val='Plain'/><w:rPr>@</w:rPr></w:style>")
            ("numbering" "numbering"
             "<w:abstractNum w:abstractNumId='1'><w:lvl w:ilvl='0'><w:rPr>@</w:rPr></w:lvl></w:abstractNum>")
            ("glossaryDocument" "glossaryDocument"
             "<w:docParts><w:docPart><w:docPartBody><w:p>@</w:p></w:docPartBody></w:docPart></w:docParts>")
            ("unheardOf" "unheardOf" "<w:p>@</w:p>"))
          for number from 1
          for name = (funcall named kind number)
          do (push (cons name (format nil "<w:~a ~a>~a</w:~a>" root *ooxml-test-w*
                                      (cl-ppcre:regex-replace
                                       "@" xml
                                       (if (member kind '("styles" "numbering") :test #'string=)
                                           (change-made "rPrChange" "Formatting changed" :xml "<w:rPr/>")
                                           (change-made "ins" "Inserted" :xml "<w:r><w:t>n</w:t></w:r>")))
                                      root))
                   parts)
             (push (format nil "<Relationship Id='r~d' Type='~a/~a' Target='/~a'/>" number *ooxml-test-types* kind name)
                   relations)
             (push (format nil "<Override PartName='/~a' ContentType='application/vnd.openxmlformats-officedocument.wordprocessingml.~a+xml'/>"
                           name kind)
                   types))
    (list* (cons "[Content_Types].xml"
                 (format nil "<Types xmlns='http://schemas.openxmlformats.org/package/2006/content-types'><Default Extension='xml' ContentType='application/xml'/>~{~a~}</Types>"
                         types))
           (cons "word/_rels/document.xml.rels"
                 (format nil "<Relationships ~a>~{~a~}</Relationships>" *ooxml-test-relations* relations))
           (docx-test-body "<w:p><w:r><w:t>Nothing changed here</w:t></w:r></w:p>")
           parts)))

(define-test (docx-view changes-told-wherever-their-part-is-kept)
  ;; a part is what its relation and its content type say, whatever it is called and wherever it is kept
  (flet ((told (named &optional without)
           (let* ((*changes-made* '())
                  (parts (remove without (changed-parts named) :key #'first :test #'equal))
                  (note (apply #'docx-test-note parts)))
             (is equal '() (changes-not-told note) "~a" note)
             (with-test-directory (dir)
               (is equal '() (changes-not-told (nth-value 1 (imported-changes dir "kept" parts))))))))
    (told (lambda (kind number) (declare (ignore number)) (format nil "word/~a.xml" kind)))
    (told (lambda (kind number) (declare (ignore kind)) (format nil "word/part~d.dat" number)))
    (told (lambda (kind number) (declare (ignore number)) (format nil "customXml/~a.xml" kind)))
    (told (lambda (kind number) (declare (ignore number)) (format nil "docProps/~a.XML" kind)))
    (told (lambda (kind number) (declare (ignore kind)) (format nil "media/image~d.png" number)))
    ;; by its type alone, and by its relation alone
    (told (lambda (kind number) (declare (ignore number)) (format nil "odd/~a" kind)) "word/_rels/document.xml.rels")
    (told (lambda (kind number) (declare (ignore number)) (format nil "odd/~a.dat" kind)) "[Content_Types].xml")))

(define-test (docx-view changes-told-whatever-is-missing-of-them)
  ;; no author, an empty one, no time, another prefix: listed, and what is missing said
  (flet ((told (xml &rest lines) (apply #'note-holds (docx-test-note (docx-test-body xml)) lines)))
    (told "<w:p><w:ins w:id='1'><w:r><w:t>new</w:t></w:r></w:ins></w:p>"
          "- Tracked changes :: 1 " "- Inserted by an unnamed author, no time given :: new")
    (told "<w:p><w:del><w:r><w:delText>old</w:delText></w:r></w:del></w:p>"
          "- Deleted by an unnamed author, no time given :: old")
    (told "<w:p><w:ins w:id='1' w:author='' w:date=''><w:r><w:t>new</w:t></w:r></w:ins></w:p>"
          "- Inserted by an unnamed author, no time given :: new")
    (told "<w:p><w:ins w:id='1' w:author='Ann'><w:del w:id='2'><w:r><w:delText>x</w:delText></w:r></w:del></w:ins></w:p>"
          "- Deleted by an unnamed author, no time given, in what was inserted by Ann :: x")
    (told "<w:p><w:pPr><w:pPrChange w:id='1'><w:pPr/></w:pPrChange></w:pPr><w:r><w:t>x</w:t></w:r></w:p>"
          "- Formatting changed by an unnamed author, no time given")
    (told "<w:p><w:moveFromRangeStart w:id='1' w:name='m'/></w:p>"
          "- Beginning of words moved from here by an unnamed author, no time given")
    (told (format nil "<y:p xmlns:y='~a'><y:ins y:id='1'><y:r><y:t>new</y:t></y:r></y:ins></y:p>"
                  "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
          "- Inserted by an unnamed author, no time given :: new")
    ;; in a part with nothing else to say a change is in it
    (note-holds (docx-test-note (docx-test-body "<w:p/>")
                                (cons "word/header1.xml"
                                      (format nil "<w:hdr ~a><w:p><w:ins><w:r><w:t>H</w:t></w:r></w:ins></w:p></w:hdr>"
                                              *ooxml-test-w*)))
                "- Inserted by an unnamed author, no time given, in word/header1.xml :: H")))

(defun odt-change (name who &optional (words "") (more ""))
  "The XML of a tracked change of an OpenDocument text, the element text:NAME, made by WHO, with WORDS in it and
MORE beside its author."
  (format nil "<text:~a><office:change-info><dc:creator>~a</dc:creator><dc:date>2026-01-02</dc:date>~a</office:change-info>~a</text:~a>"
          name who more words name))

(defun odt-region (id &rest changes)
  "The region ID of an OpenDocument text's tracked changes, with CHANGES in it."
  (format nil "<text:changed-region text:id='~a'>~{~a~}</text:changed-region>" id changes))

(defun odt-inserted (id xml)
  "XML between the marks of the tracked insertion ID."
  (format nil "<text:change-start text:change-id='~a'/>~a<text:change-end text:change-id='~a'/>" id xml id))

(defun odt-changed-note (regions body &optional (styles ""))
  "The note of an OpenDocument text with REGIONS its tracked changes and the XML BODY its text, STYLES in styles.xml."
  (with-test-directory (dir)
    (tuatara.defaults::odf-read-note
     (write-office-test-file (merge-pathnames "changed.odt" dir)
                             (odf-test-parts "text" (format nil "<text:tracked-changes>~a</text:tracked-changes>~a"
                                                            regions body)
                                             :styles styles)))))

(define-test (office-view opendocument-changes-of-every-kind-told)
  ;; every element of the list of changes is one, whatever it is and whatever it says of itself
  (flet ((told (regions body &rest lines) (apply #'note-holds (odt-changed-note regions body) lines)))
    (told (odt-region "a" (odt-change "UnknownChange" "Bo")) (format nil "<text:p>~a</text:p>" (odt-inserted "a" "mid"))
          "- Tracked changes :: 1 " "- A change of looks by Bo, 2026-01-02 :: mid")
    (told (odt-region "a" (odt-change "format-change" "Bo")) "<text:p>x</text:p>"
          "- Formatting changed by Bo, 2026-01-02 :: [no words]")
    (told (odt-region "a" (odt-change "strange-change" "Bo")) "<text:p>x</text:p>"
          "- Another change (text:strange-change) by Bo, 2026-01-02 :: ")
    (told "<text:changed-region text:id='a'/>" "<text:p>x</text:p>"
          "- Tracked changes :: 1 " "- Another change (text:changed-region) by an unnamed author, no time given")
    (told (odt-region "a" "<text:insertion/>") (format nil "<text:p>~a</text:p>" (odt-inserted "a" "new"))
          "- Inserted by an unnamed author, no time given :: new")
    ;; more than words
    (told (odt-region "a" (odt-change "deletion" "Bo" "<text:p>w<draw:frame><draw:image xlink:href='Pictures/a.png'/></draw:frame></text:p>"))
          "<text:p>x<text:change text:change-id='a'/></text:p>" "- Deleted by Bo, 2026-01-02 :: w[picture]")
    (told (odt-region "a" (odt-change "deletion" "Bo" "<text:p>w<text:note><text:note-citation>1</text:note-citation><text:note-body><text:p>said</text:p></text:note-body></text:note></text:p>"))
          "<text:p>x<text:change text:change-id='a'/></text:p>" "- Deleted by Bo, 2026-01-02 :: w[footnote: said]")
    (told (odt-region "a" (odt-change "insertion" "Bo"))
          (format nil "<text:p>x~a</text:p>"
                  (odt-inserted "a" "<draw:frame><draw:image xlink:href='Pictures/a.png'/></draw:frame>"))
          "- Inserted by Bo, 2026-01-02 :: [picture]")
    (told (odt-region "a" (odt-change "insertion" "Bo" "" "<text:p>as agreed</text:p>"))
          (format nil "<text:p>~a</text:p>" (odt-inserted "a" "new"))
          "- Inserted by Bo, 2026-01-02 :: new (remark: as agreed)")
    (told (concatenate 'string
                       (odt-region "a"
                                   (odt-change "deletion" "Bo" "<text:p>m</text:p>" "<loext:move-id>1</loext:move-id>"))
                       (odt-region "b" (odt-change "insertion" "Bo" "" "<loext:move-id>1</loext:move-id>")))
          (format nil "<text:p>x<text:change text:change-id='a'/>~a</text:p>" (odt-inserted "b" "m"))
          "- Moved from here by Bo, 2026-01-02 :: m" "- Moved here by Bo, 2026-01-02 :: m")
    ;; blanks and the end of a paragraph, each called what it is
    (loop for (xml said) in '(("<text:tab/>" "[tab]") ("<text:s text:c='3'/>" "[3 spaces]")
                              ("<text:line-break/>" "[line break]") ("</text:p><text:p>" "[end of a paragraph]"))
          do (told (odt-region "a" (odt-change "insertion" "Bo"))
                   (format nil "<text:p>x~ay</text:p>" (odt-inserted "a" xml))
                   (format nil "- Inserted by Bo, 2026-01-02 :: ~a" said)))))

(define-test (office-view opendocument-changes-apart-in-headers-and-notes)
  ;; a header has a list of its own with ids of its own; the words of a note within an insertion are not mixed with it
  (let ((note (odt-changed-note
               (concatenate 'string (odt-region "a" (odt-change "insertion" "Ann"))
                            (odt-region "b" (odt-change "insertion" "Kim")))
               (format nil "<text:p>~a</text:p>"
                       (odt-inserted "a" (format nil "one<text:note text:note-class='footnote'><text:note-citation>1</text:note-citation><text:note-body><text:p>~a</text:p></text:note-body></text:note>two"
                                                 (odt-inserted "b" "inner"))))
               (format nil "<office:master-styles><style:master-page style:name='Standard'><style:header><text:tracked-changes>~a</text:tracked-changes><text:p>~a</text:p></style:header><style:footer><text:tracked-changes>~a</text:tracked-changes><text:p>foot<text:change text:change-id='a'/></text:p></style:footer></style:master-page></office:master-styles>"
                       (odt-region "a" (odt-change "insertion" "Hal")) (odt-inserted "a" "head")
                       (odt-region "a" (odt-change "deletion" "Fay" "<text:p>gone</text:p>"))))))
    (note-holds note "- Tracked changes :: 4 " "- Inserted by Ann, 2026-01-02 :: one[footnote]two"
                "- Inserted by Kim, 2026-01-02 :: inner" "- Inserted by Hal, 2026-01-02 :: head"
                "- Deleted by Fay, 2026-01-02 :: gone")))

(define-test (office-view spreadsheet-changes-told)
  ;; each with its author, its time, its cell and what the cell held; one of no known kind by its name
  (with-test-directory (dir)
    (flet ((info (who)
             (format nil
                     "<office:change-info><dc:creator>~a</dc:creator><dc:date>2026-01-02</dc:date></office:change-info>"
                     who)))
      (note-holds
       (tuatara.defaults::odf-read-note
        (write-office-test-file
         (merge-pathnames "changed.ods" dir)
         (odf-test-parts
          "spreadsheet"
          (format nil "<table:tracked-changes><table:cell-content-change table:id='c1'><table:cell-address table:column='1' table:row='2' table:table='0'/>~a<table:previous><table:change-track-table-cell office:value-type='string'><text:p>oldword</text:p></table:change-track-table-cell></table:previous></table:cell-content-change><table:insertion table:id='c2' table:type='row' table:position='4' table:count='2' table:table='0' table:acceptance-state='accepted'>~a</table:insertion><table:deletion table:id='c3' table:type='column' table:position='1' table:table='0'/><table:strange table:id='c4'>~a</table:strange></table:tracked-changes><table:table table:name='Prices'><table:table-row><table:table-cell office:value-type='string'><text:p>new</text:p></table:table-cell></table:table-row></table:table>"
                  (info "Ann") (info "Bo") (info "Cy")))))
       "- Tracked changes :: 4 " "- Cell changed by Ann, 2026-01-02, cell B3 of Prices :: before: oldword"
       "- Inserted by Bo, 2026-01-02, 2 rows from 5 of Prices, accepted :: "
       "- Deleted by an unnamed author, no time given, 1 column from B of Prices :: "
       "- Another change (table:strange) by Cy, 2026-01-02"))))

(define-test (office-view spreadsheet-changes-of-two-sheets-and-within-another)
  ;; a movement names both sheets, or no place when it gives none; a change within another's has its own author
  (with-test-directory (dir)
    (flet ((info (who)
             (format nil
                     "<office:change-info><dc:creator>~a</dc:creator><dc:date>2026-01-02</dc:date></office:change-info>"
                     who))
           (range (name column sheet)
             (format nil "<table:~a-range-address table:start-column='~d' table:start-row='0' table:start-table='~d' table:end-column='~d' table:end-row='1' table:end-table='~d'/>"
                     name column sheet (1+ column) sheet)))
      (let ((note (tuatara.defaults::odf-read-note
                   (write-office-test-file
                    (merge-pathnames "moved.ods" dir)
                    (odf-test-parts
                     "spreadsheet"
                     (format nil "<table:tracked-changes><table:movement>~a~a~a</table:movement><table:movement><table:source-range-address/><table:target-range-address/>~a</table:movement><table:deletion table:type='row' table:position='2' table:table='0'>~a<table:deletions><table:cell-content-change><table:cell-address table:column='0' table:row='2' table:table='0'/>~a<table:previous><table:change-track-table-cell office:value-type='string'><text:p>oldword</text:p></table:change-track-table-cell></table:previous></table:cell-content-change></table:deletions></table:deletion></table:tracked-changes><table:table table:name='Prices'/><table:table table:name='Costs'/>"
                             (range "source" 0 0) (range "target" 3 1) (info "Cy") (info "Fay") (info "Kim")
                             (info "Ann")))))))
        (note-holds note "- Cells moved by Cy, 2026-01-02, A1:B2 of Prices to D1:E2 of Costs ::"
                    "- Cells moved by Fay, 2026-01-02 ::"
                    "- Deleted by Kim, 2026-01-02, 1 row from 3 of Prices :: [no words]"
                    "- Cell changed by Ann, 2026-01-02, cell A3 of Prices :: before: oldword")
        (false (search "NIL" note))))))

(define-test (office-view opendocument-marks-alone-and-twice-are-told)
  ;; marks no region describes are listed; of a region marked twice both words are
  (let ((note (odt-changed-note (odt-region "a" (odt-change "insertion" "Ann"))
                                (format nil "<text:p>~a gap ~a ~a</text:p>" (odt-inserted "a" "one")
                                        (odt-inserted "a" "two")
                                        (odt-inserted "zz" "stray")))))
    (note-holds note "- Inserted by Ann" ":: one ... two" "- Tracked changes :: 2 "
                "- A change marked in the text and not described by an unnamed author, no time given :: stray")))

(defun docx-header-of-type (type &optional (header "word/h.xml") &rest more)
  "The note of a Word document whose section refers to HEADER, its relation of TYPE, with a tracked change in it,
and with MORE parts."
  (apply #'docx-test-note
         (docx-test-body "<w:p><w:r><w:t>Text</w:t></w:r></w:p><w:sectPr><w:headerReference w:type='default' r:id='h'/></w:sectPr>")
         (cons "word/_rels/document.xml.rels"
               (format nil "<Relationships ~a><Relationship Id='h' Type='~a/~a' Target='/~a'/></Relationships>"
                       *ooxml-test-relations* *ooxml-test-types* type header))
         more))

(defun docx-header-xml (who words &optional (declaration ""))
  "The XML of a header in which WHO put WORDS in, DECLARATION before it."
  (format nil "~a<w:hdr ~a><w:p><w:r><w:t>Top</w:t></w:r><w:ins w:id='1' w:author='~a'><w:r><w:t>~a</w:t></w:r></w:ins></w:p></w:hdr>"
          declaration *ooxml-test-w* who words))

(define-test (docx-view headers-shown-by-their-reference)
  ;; whatever type its relation has and whatever it is called
  (loop for (type name) in '(("header" "word/h.xml") ("customXml" "word/h.xml") ("image" "word/h.png")
                             ("font" "customXml/item1.xml"))
        for note = (docx-header-of-type type name (cons name (docx-header-xml "Ann" "added")))
        do (note-holds note (format nil "- Header (~a) :: Top" name)
                       (format nil "- Inserted by Ann, no time given, in ~a :: added" name))
           (false (search "not shown here" note) "~a" type)))

(define-test (docx-view parts-with-words-not-shown-are-named)
  ;; a part that holds words and that nothing shows is said by name, one that holds none is not
  (let ((note (docx-header-of-type "header" "word/h.xml" (cons "word/h.xml" (docx-header-xml "Ann" "added"))
                                   (cons "word/media/odd.png" (docx-header-xml "Kim" "stray"))
                                   (cons "customXml/item1.xml" "<facts><client>Kea Ltd</client></facts>")
                                   (cons "customXml/item2.xml" "<facts a='1'/>"))))
    (note-holds note "- Parts with words not shown here :: customXml/item1.xml, word/media/odd.png"
                "- Inserted by Kim, no time given, in word/media/odd.png :: stray")
    (false (search "item2" note))))

(define-test (docx-view parts-read-in-their-own-encoding)
  ;; by the mark they begin with, else as they declare
  (flet ((octets (format mark text)
           (concatenate '(vector (unsigned-byte 8)) mark (sb-ext:string-to-octets text :external-format format))))
    (loop for octets in (list (octets :utf-16le #(#xFF #xFE) (docx-header-xml "Ann" "tōtara"))
                              (octets :utf-16be #(#xFE #xFF)
                                      (docx-header-xml "Ann" "tōtara" "<?xml version='1.0' encoding='UTF-16'?>"))
                              (octets :utf-16le #()
                                      (docx-header-xml "Ann" "tōtara" "<?xml version='1.0' encoding='UTF-16LE'?>"))
                              (octets :utf-8 #(#xEF #xBB #xBF) (docx-header-xml "Ann" "tōtara"))
                              (octets :iso-8859-13 #()
                                      (docx-header-xml "Ann" "tōtara" "<?xml version='1.0' encoding='ISO-8859-13'?>")))
          do (note-holds (docx-header-of-type "header" "word/h.xml" (cons "word/h.xml" octets))
                         "- Header (word/h.xml) :: Top" "- Inserted by Ann, no time given, in word/h.xml :: tōtara"))))

(define-test (docx-view two-parts-of-one-name-are-both-told)
  ;; each read once, and that there are two is said
  (loop for (second called) in '(("word/h.xml" "(second) word/h.xml") ("word/H.xml" "word/H.xml"))
        for note = (docx-header-of-type "header" "word/h.xml" (cons "word/h.xml" (docx-header-xml "Ann" "first"))
                                        (cons second (docx-header-xml "Kim" "other")))
        do (note-holds note (format nil "- Parts of one name :: word/h.xml and ~a (which" called)
                       "- Tracked changes :: 2 "
                       "- Inserted by Ann, no time given, in word/h.xml :: first"
                       (format nil "- Inserted by Kim, no time given, in ~a :: other" called)
                       (format nil "- Parts with words not shown here :: ~a" called))))
