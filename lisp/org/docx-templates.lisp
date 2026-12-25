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

;;; The words of paragraphs, and other words put in their place

(defparameter *docx-word-holders*
  '("w:hyperlink" "w:fldSimple" "w:ins" "w:moveTo" "w:smartTag" "w:sdt" "w:customXml" "w:bdo" "w:dir")
  "The elements of a Word document that may stand around a paragraph's runs,
whose words are the paragraph's: a link, a simple field, an insertion, a content
control and the like.")

(defparameter *docx-word-holders-deepest* 32
  "How many elements (*DOCX-WORD-HOLDERS*) a paragraph's runs may stand within
one another and still be among its words.")

(defun docx-run-child-words (name xml)
  "The words the element XML of a run, called NAME, stands for in its paragraph:
a w:t's text, a tab or a line end one character; an empty string for any other."
  (cond ((string= name "w:t") (xml-text-value (xml-element-inside xml (cons 0 (length xml)))))
        ((string= name "w:tab") (string #\Tab))
        ((or (string= name "w:cr") (and (string= name "w:br") (null (xml-value xml "w:br" "w:type"))))
         (string #\Newline))
        ((string= name "w:noBreakHyphen") "-")
        (t "")))

(defun docx-word-pieces (paragraph)
  "The pieces of PARAGRAPH, a w:p of a Word document, in order: (:MARKUP XML) for
XML that holds no words of its own, and for a run (:RUN XML TAG PROPERTIES
CHILDREN FORMAT), TAG its opening tag, PROPERTIES its w:rPr or an empty string,
CHILDREN each element in it as (XML . WORDS) (DOCX-RUN-CHILD-WORDS), and FORMAT
the date format of the content control it stands in, or NIL. The first piece is
the paragraph's opening tag with its properties. What a drawing in a run holds, a
text box's paragraphs, are no words of this one."
  (let ((pieces '()) (n (length paragraph)))
    (labels ((markup (start end)
               (push (list :markup (subseq paragraph start end)) pieces))
             (run (start end format)
               (multiple-value-bind (inner inner-end) (xml-element-inner paragraph (cons start end))
                 (let ((properties "") (children '()))
                   (loop for (name from . to) in (xml-top-elements paragraph inner inner-end)
                         for xml = (subseq paragraph from to)
                         do (cond ((string= name "w:rPr") (setf properties xml))
                                  ;; where a page once ended says nothing
                                  ((string= name "w:lastRenderedPageBreak"))
                                  (t (push (cons xml (docx-run-child-words name xml)) children))))
                   (push (list :run (subseq paragraph start end) (subseq paragraph start inner) properties
                               (nreverse children) format)
                         pieces))))
             (walk (start end format depth)
               (loop for (name from . to) in (xml-top-elements paragraph start end)
                     do (cond ((string= name "w:r") (run from to format))
                              ((and (member name *docx-word-holders* :test #'string=)
                                    (< depth *docx-word-holders-deepest*))
                               (let ((control (string= name "w:sdt")))
                                 (multiple-value-bind (inner inner-end)
                                     (let ((held (if control
                                                     (xml-element paragraph "w:sdtContent" :start from :end to)
                                                     (cons from to))))
                                       (if held (xml-element-inner paragraph held) (values to to)))
                                   (push (list :markup
                                               (let ((opened (subseq paragraph from inner)))
                                                 ;; a control with a place in it shows its placeholder no longer
                                                 (if (and control
                                                          (search "{{{" paragraph :start2 inner :end2 inner-end))
                                                     (cl-ppcre:regex-replace-all "<w:showingPlcHdr\\s*/>" opened "")
                                                     opened)))
                                         pieces)
                                   (walk inner inner-end
                                         (or (and control
                                                  (xml-value (subseq paragraph from inner) "w:dateFormat"))
                                             format)
                                         (1+ depth))
                                   (when (< inner-end to) (markup inner-end to)))))
                              (t (markup from to))))))
      (let* ((open (1+ (xml-tag-end paragraph 0)))
             (properties (xml-element paragraph "w:pPr" :start open))
             ;; those of the paragraph itself, not of one within it
             (start (if (and properties (not (cl-ppcre:scan "\\S" paragraph :start open :end (car properties))))
                        (cdr properties)
                        open)))
        (markup 0 start)
        (when (< start n)
          (multiple-value-bind (inner inner-end) (xml-element-inner paragraph (cons 0 n))
            (declare (ignore inner))
            (walk start inner-end nil 0)
            (markup inner-end n)))))
    (nreverse pieces)))

(defun docx-pieces-words (pieces)
  "The words of a paragraph whose PIECES are as DOCX-WORD-PIECES gives them, as one string."
  (with-output-to-string (out)
    (dolist (piece pieces)
      (when (eq (first piece) :run)
        (dolist (child (fifth piece)) (write-string (cdr child) out))))))

(defun docx-paragraph-words (paragraph)
  "The words of PARAGRAPH, a w:p of a Word document, a tab or a line end one
character, without those of a text box in it."
  (docx-pieces-words (docx-word-pieces paragraph)))

(defun docx-with-properties (runs properties)
  "RUNS, as DOCX-RUN writes them, each given PROPERTIES (a run's w:rPr from a
template) when it has none of its own."
  (if (null properties)
      runs
      (let ((replacement (format nil "<w:r>~a" properties)))
        (cl-ppcre:regex-replace-all "<w:r>(?!<w:rPr>)" runs (lambda (match) (declare (ignore match)) replacement)
                                    :simple-calls t))))

(defun docx-pieces-xml (pieces edits)
  "The XML of a paragraph whose PIECES are as DOCX-WORD-PIECES gives them, with
EDITS made, each (START END XML), in order and apart: XML, runs or an empty
string, in place of the words from START below END, in the look of the run they
begin in (a placeholder's grey style left out); everything else kept."
  (let ((at 0))
    (with-output-to-string (out)
      (loop for (kind xml tag properties children) in pieces
            do (if (eq kind :markup)
                   (write-string xml out)
                   (let ((made (make-string-output-stream)) (open nil) (touched nil)
                         (look (cl-ppcre:regex-replace-all "<w:rStyle w:val=\"PlaceholderText\"/>" properties "")))
                     (labels ((in-run (xml)
                                (unless open
                                  (write-string tag made)
                                  (write-string properties made)
                                  (setf open t))
                                (write-string xml made))
                              (end-run ()
                                (when open
                                  (write-string "</w:r>" made)
                                  (setf open nil))))
                       (loop for (child . words) in children
                             for end = (+ at (length words))
                             do (loop while (and edits (<= (second (first edits)) at)) do (pop edits))
                                (when (if (= end at)
                                          (progn (in-run child) nil)
                                          (office-map-edits
                                           words at edits
                                           (lambda (from to)
                                             (in-run (if (and (zerop from) (= to (length words)))
                                                         child
                                                         (format nil "<w:t xml:space=\"preserve\">~a</w:t>"
                                                                 (xml-escape words :start from :end to)))))
                                           (lambda (new)
                                             (end-run)
                                             (write-string (docx-with-properties new look) made))))
                                  (setf touched t))
                                (setf at end))
                       (end-run))
                     (write-string (if touched (get-output-stream-string made) xml) out)))))))

(defun docx-with-last-paragraphs (xml)
  "XML, a part of a Word document, with an empty paragraph at the end of each
table cell and text box that has none there, as Word opens no other."
  (cl-ppcre:regex-replace-all
   "(<w:tc(?:\\s[^>]*)?>|<w:tcPr/>|</w:tcPr>|<w:txbxContent>|</w:tbl>)(\\s*</w:(?:tc|txbxContent)>)"
   xml "\\1<w:p/>\\2"))

(defun docx-date-format-at (pieces)
  "A function of a position in the words of a paragraph's PIECES
\(DOCX-WORD-PIECES) that gives the date format of the content control there, or
NIL. Complexity: O(log PIECES) a call."
  (let* ((at 0)
         (runs (coerce (loop for (kind nil nil nil children format) in pieces
                             when (eq kind :run)
                               collect (cons (incf at (loop for (nil . words) in children sum (length words))) format))
                       'simple-vector)))
    (lambda (position)
      ;; the first run that ends after POSITION
      (let ((low 0) (high (length runs)))
        (loop while (< low high)
              do (let ((middle (floor (+ low high) 2)))
                   (if (< position (car (svref runs middle)))
                       (setf high middle)
                       (setf low (1+ middle)))))
        (and (< low (length runs)) (cdr (svref runs low)))))))

(defun docx-map-paragraphs (xml function)
  "XML, a part of a Word document, with each paragraph changed as FUNCTION says,
called with its words (DOCX-PARAGRAPH-WORDS), its opening tag with its
properties, and a function of a position in the words that gives the date format
of the content control there, or NIL. It returns NIL to leave the paragraph, a
string to have in its place, or a list of edits as DOCX-PIECES-XML takes them. The
paragraphs of a text box are changed before the one it stands in."
  (xml-replace-elements
   xml "w:p"
   (lambda (paragraph)
     (let* ((paragraph (if (search "<w:txbxContent" paragraph)
                           (xml-replace-elements
                            paragraph "w:txbxContent"
                            (lambda (box)
                              (multiple-value-bind (start end) (xml-element-inner box (cons 0 (length box)))
                                (concatenate 'string (subseq box 0 start)
                                             (docx-map-paragraphs (subseq box start end) function)
                                             (subseq box end)))))
                           paragraph))
            (pieces (docx-word-pieces paragraph))
            (change (funcall function (docx-pieces-words pieces) (second (first pieces))
                             (if (some #'sixth pieces)
                                 (docx-date-format-at pieces)
                                 (constantly nil)))))
       (cond ((stringp change) change)
             (change (docx-pieces-xml pieces change))
             (t paragraph))))))

;;; Filling a template's XML

(defun docx-fill-xml (xml)
  "XML, a template's part, its places filled (rows, runs of paragraphs, then
each paragraph); a paragraph holding only {{{body}}} as *OFFICE-BODY-MARK*, one
holding only {{{contents}}} as the contents, and one holding only a picture's
place that has none left out."
  (docx-map-paragraphs
   (docx-with-last-paragraphs
    (office-without-empty-tables
     (office-keep-blocks (office-keep-rows xml "w:tr" #'docx-xml-text) '("w:p") #'docx-paragraph-words)
     "w:tbl" "w:tr"))
   (lambda (words head format-at)
     (let ((alone (string-trim *blank-characters* words)))
       (flet ((page-begun ()
                ;; the note's text and contents begin a page when the paragraph that held them did
                (if (search "<w:pageBreakBefore/>" head) "<w:p><w:r><w:br w:type=\"page\"/></w:r></w:p>" "")))
         (cond ((not (search "{{{" words)) nil)
               ((string= alone "{{{body}}}") (concatenate 'string (page-begun) *office-body-mark*))
               ;; the contents, unless #+OPTIONS: toc:nil leaves them out
               ((string= alone "{{{contents}}}")
                (let ((depth (org-export-contents-depth)))
                  (concatenate 'string (page-begun) (if depth (docx-contents depth) ""))))
               (t (multiple-value-bind (name way) (office-place alone)
                    (if (and name (eq way :path) (not (office-has-value-p name)))
                        ""
                        (office-template-edits words format-at))))))))))

(defun docx-header-names (names relations)
  "Those of NAMES, the parts of a Word document whose text is word/document.xml,
that are its headers and footers: the ones its text's RELATIONS, that part as an
XML tree or NIL, lead to as such, whatever they are called, and any named as Word
names them (word/header1.xml); in any case, as Word finds parts."
  (let ((headers (make-hash-table :test 'equalp)))
    (dolist (relation (and relations (xml-find-all relations "Relationship" :local t)))
      (when (and (cl-ppcre:scan "(?i)/(?:header|footer)$" (or (xml-attribute relation "Type") ""))
                 (not (equal (xml-attribute relation "TargetMode") "External")))
        (let ((target (office-target-part "word/document.xml" (or (xml-attribute relation "Target") ""))))
          (setf (gethash target headers) t
                (gethash (tuatara.io:percent-decoded target) headers) t))))
    (remove-if-not (lambda (name)
                     (or (gethash name headers) (cl-ppcre:scan "(?i)^word/(?:header|footer)\\d*\\.xml$" name)))
                   names)))

(defun docx-template-header-names (parts)
  "The names of the headers and footers of the template PARTS (DOCX-HEADER-NAMES)."
  (let ((relations (template-part-text parts "word/_rels/document.xml.rels")))
    (docx-header-names (mapcar #'car parts) (and relations (xml-parse relations)))))

(defun docx-template-text (parts)
  "The text of the template PARTS' document, headers and footers, together,
where its places are."
  (format nil "~{~a~^ ~}"
          (mapcar (lambda (name) (docx-xml-text (or (template-part-text parts name) "")))
                  (cons "word/document.xml" (docx-template-header-names parts)))))

(defun docx-template-note-places-left (parts)
  "Say which places of the template PARTS are in the document as they are written,
for nothing is filled in there (TEMPLATE-NOTE-PLACES-LEFT)."
  (let ((filled (cons "word/document.xml" (docx-template-header-names parts))))
    (template-note-places-left
     (loop for (name) in parts
           when (cl-ppcre:scan "(?i)\\.(?:xml|rels)$" name) collect (cons name (template-part-text parts name)))
     (lambda (name xml)
       (with-output-to-string (out)
         (when (member name filled :test #'string=)
           (docx-map-paragraphs xml (lambda (words head date-format-at)
                                      (declare (ignore head date-format-at))
                                      (write-line words out)
                                      nil))))))))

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
         (document (multiple-value-bind (before after) (office-around-body document)
                     (if before
                         (let ((final (search "<w:sectPr" after)))
                           (multiple-value-bind (folded section) (docx-fold-last-break body)
                             (if (and section final (not (cl-ppcre:scan "<w:p[\\s>]" (subseq after 0 final))))
                                 (let ((end (+ (search "</w:sectPr>" after :start2 final) (length "</w:sectPr>"))))
                                   (setf last t)
                                   (concatenate 'string before folded (subseq after 0 final) section
                                                (subseq after end)))
                                 (concatenate 'string before body after))))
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
                                             (missing "/word/styles.xml" "officedocument.wordprocessingml.styles")
                                             (missing "/word/numbering.xml" "officedocument.wordprocessingml.numbering")
                                             (missing "/word/footnotes.xml" "officedocument.wordprocessingml.footnotes")
                                             (missing "/docProps/core.xml" "package.core-properties"))))))))

(defun docx-template-other-parts (parts)
  "The parts of the template PARTS a Word document made from it takes as they
are, its headers and footers filled, each with its own relations when the
note adds pictures to it, those in place of the template's own relations of
that header; the template's design for Tuatara left out."
  (let ((made '()) (headers (docx-template-header-names parts)))
    (let ((others
           (loop for (name . octets) in parts
                 ;; what the template says of its design for Tuatara, never in the document
                 unless (string= name *template-design-file*)
                 append (if (member name headers :test #'string=)
                            ;; a picture in a header is named in the header's own relations
                            (let* ((*docx-part* name)
                                   (filled (office-without-body (docx-fill-xml (template-part-text parts name))
                                                                *office-body-in-header*))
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
  (template-take-in (docx-template-text parts))
  (docx-template-note-places-left parts)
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
