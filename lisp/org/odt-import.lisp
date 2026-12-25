;;;; lisp/org/odt-import.lisp --- An OpenDocument text given made the OpenDocument half of a template.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; ODT-IMPORT reads an OpenDocument text and makes of it what
;;;; M-x export-template-from-odt promises:
;;;;
;;;; - The OpenDocument half of a template, odt-templates/NAME/: the document as
;;;;   it is up to its first heading, its headers, footers, styles and pages;
;;;;   the text from the first heading on become {{{body}}}, the contents
;;;;   {{{contents}}}, and each field a place, found as a Word document's are
;;;;   (template-import.lisp). What its text's paragraphs and lists look like
;;;;   goes into its tuatara.txt.
;;;;
;;;; - Its note template, when there is none of that name yet: a template made
;;;;   from a Word document has one, and is given its third half here.
;;;;
;;;; Only what makes the look of a text is kept. Of the file's parts these are
;;;; content.xml, styles.xml, the pictures they show, and of settings.xml its
;;;; switches for the layout. Of their XML what runs something, fetches from
;;;; elsewhere or tells of the document's writer is left out (ODT-IMPORT-CLEAN),
;;;; and the parts made are read again as the program that opens them reads
;;;; them, and refused if anything of the kind is still there
;;;; (ODT-IMPORT-REFUSE-ACTIVE). Nothing in the document is run or fetched, and
;;;; nothing is written beside it.

(in-package #:tuatara.defaults)

;;; What is left out

(defparameter *odt-import-left-out*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (words . names) in
          `((,*template-changes-left-out* "text:tracked-changes" "text:change" "text:change-start"
             "text:change-end" "table:tracked-changes" "office:change-info")
            ("its comments left out" "office:annotation" "office:annotation-end")
            ("its macros left out" "office:scripts" "office:event-listeners" "script:event-listener"
             "script:event-listeners" "presentation:event-listener" "text:script")
            ("its forms left out" "office:forms" "form:form" "draw:control" "xforms:model")
            ("its embedded objects left out" "draw:object" "draw:object-ole" "draw:applet" "draw:plugin"
             "draw:floating-frame" "math:math")
            ("its signature lines left out" "loext:signatureline")
            ("its pictures written into the text itself left out" "office:binary-data")
            ("what it takes from databases and other documents left out" "text:section-source" "office:dde-source"
             "text:dde-connection-decls" "text:dde-connection-decl" "table:table-source" "table:cell-range-source"
             "table:database-ranges" "table:database-source-sql" "table:database-source-table"
             "table:database-source-query" "form:connection-resource" "text:alphabetical-index-auto-mark-file"
             "text:database-next" "text:database-row-select")
            ("its hidden text left out" "text:hidden-text" "text:hidden-paragraph")
            (nil "text:variable-decls" "text:user-field-decls" "text:soft-page-break" "style:font-face-src"
             "svg:font-face-src"))
          do (dolist (name names) (setf (gethash name table) (or words t))))
    table)
  "The elements an import of an OpenDocument text leaves out whole, each with
what is said of it, or T when nothing is.")

(defun odt-import-picture-original (name)
  "The part of the document being imported whose name in the template is NAME (ODT-IMPORT-PICTURE-NAME)."
  (loop for (kind . original) being the hash-keys of (template-import-names *template-import*) using (hash-value own)
        when (and original (eq kind :part) (uiop:string-prefix-p (format nil "Pictures/~a" own) name)
                  (string= name (odt-import-picture-name original)))
          return original
        finally (return name)))

(defun odt-import-picture-p (address)
  "True when ADDRESS, what a picture of a document is, is a picture among its
own parts (OFFICE-PICTURE-PART-P)."
  (and (uiop:string-prefix-p "Pictures/" address) (safe-part-name-p address) (office-picture-part-p address)))

(defun odt-import-picture-name (part)
  "The name a template has for the picture PART of the document it is made from:
its own where LibreOffice gave it, else one like it with a number."
  (if (cl-ppcre:scan "\\APictures/(?:[0-9A-F]{8,64}|image\\d*)\\.[A-Za-z]{3,4}\\z" part)
      part
      (format nil "Pictures/~a~@[~a~]" (template-import-own-name :part part "part_~d")
              (cl-ppcre:scan-to-strings "\\.[A-Za-z]{1,5}\\z" part))))

(defun odt-import-reaching-p (name address)
  "True when the element NAME with the xlink:href ADDRESS leads anywhere but
where a template may: a link's to a page, anything else's to the document's own
pictures."
  (not (if (string= name "text:a") (template-import-link-p address) (odt-import-picture-p address))))

(defun odt-import-field (name tag kind)
  "What stands in a template for the field NAME of a document, its opening TAG,
of KIND (*ODT-KNOWN-ELEMENTS*), as OFFICE-CHANGE-ELEMENTS takes it: a place, its
field noted, or the field with nothing in it (:TODAY)."
  (labels ((of (attribute)
             (let ((value (xml-value tag name attribute))) (and value (plusp (length value)) value)))
           (gone () (template-import-took :fields (subseq name 5)) :drop)
           (place (key kind label &key shown)
             ;; with SHOWN its words are what the field has to begin with
             (lambda (inside)
               (let ((choices (mapcar #'xml-text-value
                                      (cl-ppcre:all-matches-as-strings
                                       #.(concatenate 'string "(?<=<loext:list-item loext:display-text=\")[^\"]+|"
                                                      "(?<=<text:label text:value=\")[^\"]+")
                                       inside))))
                 (template-field key (if choices :list kind)
                                 :example (and shown (string-trim " " (odt-xml-text inside)))
                                 :label label :choices choices))
               (format nil "{{{~a}}}" key)))
           (labelled (label &rest more)
             (apply #'place (template-field-key label)
                    (cond ((or (of "loext:date") (template-date-label-p label)) :date)
                          ((of "loext:checkbox") :checkbox)
                          (t :text))
                    (or (let ((alias (of "loext:alias"))) (and alias (template-design-name alias))) label) more))
           (fact (label)
             (template-import-took :facts label)
             (labelled label)))
    (ecase kind
      (:today (lambda (inside)
                (declare (ignore inside))
                (format nil "~a</~a>" (cl-ppcre:regex-replace "\\s*/>$" (odt-known-tag name tag) ">") name)))
      (:dated (place "date" :date "Date"))
      (:author (place "author" :text "Author"))
      (:title (place "title" :text "Title" :shown t))
      (:fact (fact (string-capitalize (subseq name 5))))
      (:named-fact (let ((label (or (of "text:name") (of "text:column-name")))) (or (and label (fact label)) (gone))))
      (:field (let ((label (template-field-name (of "loext:tag") (of "loext:alias") (of "text:description")
                                                (of "text:name"))))
                (if label (labelled label :shown t) :unwrap))))))

(defun odt-import-hidden-p (name tag)
  "True when the element NAME, its opening TAG, is one the document does not
show: words in a style that hides them, a section hidden, always or when its
condition holds, or a header that is off."
  (flet ((of (attribute) (xml-value tag name attribute)))
    (or (and (member name '("text:p" "text:h") :test #'string=)
             (member :hidden (odf-style-look "paragraph" (of "text:style-name"))))
        (and (member name '("text:span" "text:a") :test #'string=)
             (member :hidden (odf-style-look "text" (of "text:style-name"))))
        (and (string= name "table:table") (odf-style "table" (of "table:style-name") :hidden))
        (and (not (string= name "style:text-properties"))
             (or (member (of "text:display") '("none" "condition") :test #'equal)
                 (equal "true" (of "text:is-hidden"))))
        (equal "none" (of "draw:display"))
        (and (cl-ppcre:scan "\\Astyle:(?:header|footer)" name) (equal "false" (of "style:display"))))))

(defun odt-import-without-hidden-paragraphs (xml)
  "XML without the paragraphs a field in them hides (text:hidden-paragraph)."
  (if (search "<text:hidden-paragraph" xml)
      (office-change-elements
       xml
       (lambda (name tag)
         (cond ((string= name "text:hidden-paragraph") '(:mark :hidden))
               ((member name '("text:p" "text:h") :test #'string=)
                (list :ask tag (lambda (names marks)
                                 (declare (ignore names))
                                 (cond ((member :hidden marks)
                                        (template-import-note "its hidden text left out")
                                        nil)
                                       (t t))))))))
      xml))

(defun odt-import-clean (xml &key fields text leaving)
  "XML, of a document being imported (ODT-IMPORT-PLAIN), without what runs
something or fetches from elsewhere, and with what is known to name nobody alone
\(*ODT-KNOWN-ELEMENTS*, ODT-KNOWN-VALUE), the rest taken out and noted. Its fields
are places with FIELDS (ODT-IMPORT-FIELD). With TEXT, as the note's text is read
from it, only what tells of the writer goes, its other fields made their words.
The elements named in LEAVING are left out too."
  (office-change-elements
   xml
   (lambda (name tag)
     (let ((left-out (gethash name *odt-import-left-out*))
           (address (xml-value tag name "xlink:href"))
           (kind (if (or (uiop:string-prefix-p "text:" name) (string= name "loext:content-control"))
                     (gethash name *odt-known-elements*)
                     :kept)))
       (cond ((and (member name '("office:scripts" "office:forms") :test #'string=)
                   (not (uiop:string-suffix-p tag "/>")))
              ;; LibreOffice writes them in every text: only what is in one is a macro or a form
              (lambda (inside)
                (when (find #\< inside) (template-import-note left-out))
                ""))
             (left-out
              (when (and (stringp left-out) (not (member name '("office:scripts" "office:forms") :test #'string=)))
                (template-import-note left-out))
              :drop)
             ((member name leaving :test #'string=) :drop)
             ((odt-import-hidden-p name tag)
              (template-import-note "its hidden text left out")
              :drop)
             ((and address (odt-import-reaching-p name address))
              (cond ((string= name "text:a")
                     (template-import-note "its links to files and scripts made text")
                     :unwrap)
                    (t (template-import-note "what it shows from elsewhere left out")
                       :drop)))
             ((or (eq kind :telling) (and text (eq kind :author)) (and (null kind) (not text)))
              (template-import-took :fields (subseq name (1+ (position #\: name))))
              :drop)
             (text (if (member kind '(:kept :today)) (template-tag-without-paths tag) :unwrap))
             ((eq kind :words) :unwrap)
             ((not (eq kind :kept)) (if fields (odt-import-field name tag kind) :unwrap))
             ;; what a picture is called or described as may be where it was on its writer's computer
             ((and (member name '("svg:title" "svg:desc" "table:title" "table:desc") :test #'string=)
                   (not (uiop:string-suffix-p tag "/>")))
              (lambda (inside) (format nil "<~a>~a</~:*~:*~a>" name (template-described inside))))
             (t (or (odt-known-tag name tag) :drop)))))
   :words-p #'odt-known-words-p))

;;; What the file must be

(defparameter *odt-import-namespaces*
  (let ((table (make-hash-table :test 'equal)))
    (loop for uri being the hash-keys of *odf-namespaces* using (hash-value prefix)
          unless (member prefix '("form" "script" "anim" "smil" "presentation" "manifest" "meta" "dc" "chart"
                                    "dr3d") :test #'string=)
            do (setf (gethash uri table) prefix))
    (loop for (uri . prefix) in '(("urn:org:documentfoundation:names:experimental:office:xmlns:loext:1.0" . "loext")
                                  ("http://openoffice.org/2010/draw" . "drawooo")
                                  ("http://openoffice.org/2009/table" . "tableooo")
                                  ("http://www.w3.org/TR/css3-text/" . "css3t"))
          do (setf (gethash uri table) prefix))
    table)
  "The namespaces whose elements and attributes an import of an OpenDocument
text keeps, each with its prefix; those of any other are left out.")

(defun odt-import-prefix-kept-p (name)
  "True when NAME, an element's or an attribute's, has a prefix of *ODT-IMPORT-NAMESPACES*."
  (let ((colon (position #\: name)))
    (and colon
         (loop for prefix being the hash-values of *odt-import-namespaces*
               thereis (and (= colon (length prefix)) (string= prefix name :end2 colon))))))

(defun odt-import-attribute-kept-p (name)
  "True when an import keeps the attribute NAME: one of the format's own, or of
XML's an identity, a language or how blanks count; no formula, which may take
from another document, but a drawing's, and no password's sum."
  (or (member name '("xml:id" "xml:lang" "xml:space") :test #'string=)
      (and (odt-import-prefix-kept-p name)
           (not (cl-ppcre:scan "(?<!draw):formula\\z|:(?:protection-key.*|src|action|base)\\z" name)))))

(defun odt-import-plain (path name xml)
  "XML, the part NAME of the document at PATH being imported, written anew in
one form: said to be UTF-8, every value between double quotes, every character
that means something in XML an entity, its comments gone, and with them what is
in a namespace an import does not keep (*ODT-IMPORT-NAMESPACES*). So what is
looked for in it is found, however the file writes it. A part no office program
writes is refused: with a document type, a CDATA section, another encoding, or
a namespace the format has under a prefix that is not its own."
  (let ((standard (make-hash-table :test 'equal)) (open '()) (dropped 0) (*template-import-part* name))
    (dolist (table (list *odf-namespaces* *odt-import-namespaces*))
      (loop for prefix being the hash-values of table do (setf (gethash prefix standard) t)))
    (labels ((refused (what) (refuse "~a's ~a ~a, as no office program writes it: nothing made"
                                     (tuatara.io:native-file-name path) name what))
             (check-binding (prefix uri)
               (let ((own (or (gethash uri *odf-namespaces*) (gethash uri *odt-import-namespaces*))))
                 (when (if own (string/= own prefix) (gethash prefix standard))
                   (refused (format nil "writes the names of ~a with the prefix ~s" uri prefix)))))
             (write-tag (element start end empty out)
               (format out "<~a" element)
               (xml-map-attributes
                (lambda (attribute value)
                  (let ((value (xml-text-value value)))
                    (cond ((uiop:string-prefix-p "xmlns" attribute)
                           (when (gethash value *odt-import-namespaces*)
                             (format out " ~a=\"~a\"" attribute (xml-escape value))))
                          ((odt-import-attribute-kept-p attribute)
                           (format out " ~a=\"~a\"" attribute (xml-escape value))))))
                xml (+ start 1 (length element)) end)
               (write-string (if empty "/>" ">") out))
             (check-tag (element start end)
               (when (search "xmlns" xml :start2 start :end2 end)
                 (xml-map-attributes
                  (lambda (attribute value)
                    (when (uiop:string-prefix-p "xmlns" attribute)
                      (check-binding (if (find #\: attribute) (subseq attribute 6) "") (xml-text-value value))))
                  xml (+ start 1 (length element)) end))))
      (when (search "<![CDATA[" xml) (refused "holds a CDATA section"))
      (when (cl-ppcre:scan "<!(?!--)" xml) (refused "holds a document type"))
      (when (cl-ppcre:scan "<\\?(?!xml\\s)" xml) (refused "holds an instruction to a program"))
      (cl-ppcre:do-register-groups (encoding) ("\\A\\s*<\\?xml\\s[^>]*?encoding\\s*=\\s*[\"']([^\"']*)" xml)
        (unless (string-equal encoding "UTF-8") (refused (format nil "says it is ~s, not UTF-8" encoding))))
      (with-output-to-string (out)
        (write-string *xml-declaration* out)
        (office-map-tokens
         xml
         (lambda (start end kind)
           (ecase kind
             (:other)
             (:text (when (and open (zerop dropped)) (xml-escape (xml-text-value (subseq xml start end)) :stream out)))
             ((:open :empty)
              (let* ((element (office-tag-name xml start)) (kept (odt-import-prefix-kept-p element)))
                (check-tag element start end)
                (unless kept
                  (let ((words (gethash element *odt-import-left-out*)))
                    (when (stringp words) (template-import-note words))))
                (when (and kept (zerop dropped)) (write-tag element start end (eq kind :empty) out))
                (when (eq kind :open)
                  (unless kept (incf dropped))
                  (push (cons element kept) open)
                  (when (> (length open) *xml-deepest*)
                    (refuse "The document nests its XML more than ~d deep: nothing made" *xml-deepest*)))))
             (:close
              (destructuring-bind (&optional element . kept) (pop open)
                (unless (equal element (office-tag-name xml (1+ start))) (template-import-refuse-broken))
                (cond ((not kept) (decf dropped))
                      ((zerop dropped) (format out "</~a>" element))))))))
        (when open (template-import-refuse-broken))))))

(defun odt-import-refuse-active (path parts)
  "Refuse the document at PATH, being imported, when one of PARTS, the parts of
the template made of it, still holds something that runs or fetches: each read
again as XML, whatever its quotes and blanks, and every name and address in it
looked at."
  (loop for (name . xml) in parts
        when (uiop:string-suffix-p name ".xml")
          do (tuatara.runtime:job-check-stop)
             (labels ((refused (what)
                        (refuse "~a holds ~a in ~a that would still act when a text opens: nothing made"
                                (tuatara.io:native-file-name path) what name))
                      (walk (node)
                        (when (consp node)
                          (let ((element (xml-name node)))
                            (when (or (gethash element *odt-import-left-out*) (not (odt-import-prefix-kept-p element)))
                              (refused element))
                            (loop for (attribute . value) in (second node)
                                  do (when (or (not (or (uiop:string-prefix-p "xmlns" attribute)
                                                        (odt-import-attribute-kept-p attribute)))
                                               (and (cl-ppcre:scan "(?:\\A|:)href\\z" attribute)
                                                    (odt-import-reaching-p element
                                                                            (odt-import-picture-original value))))
                                       (refused (format nil "~a of ~a" attribute element)))))
                          (mapc #'walk (xml-children node)))))
               (mapc #'walk (xml-children (xml-standard-names (xml-parse xml) *odf-namespaces*))))))

;;; The document split: its front, its text

(defun odt-import-split (content)
  "CONTENT, a document's content.xml, split: as values the XML before what its
text holds, the front (up to the first heading), the elements of the text from
there on, each as XML, and what comes after them."
  (let* ((holder (or (xml-element content "office:text")
                     (refuse "The document is no OpenDocument text: nothing made"))))
    (multiple-value-bind (start end) (xml-element-inner content holder)
      (let* ((tops (xml-top-elements content start end))
             (text (member-if (lambda (top) (xml-element content "text:h" :start (cadr top) :end (cddr top))) tops))
             (split (if text (cadr (first text)) end)))
        (values (subseq content 0 start) (subseq content start split)
                (loop for (nil from . to) in text collect (subseq content from to))
                (subseq content end))))))

(defvar *odt-import-content* ""
  "The content.xml of the document being imported, in one form (ODT-IMPORT-PLAIN).")

(defun odt-import-own-style (name)
  "The style NAME the document being imported made for its text, as XML, or NIL."
  (and name (odt-named-element *odt-import-content* "style:style" name)))

(defun odt-import-page-style (xml)
  "The style of the first paragraph or heading in XML when it begins a page, or NIL."
  (cl-ppcre:do-register-groups (name) ("<text:[ph]\\s[^>]*?text:style-name=\"([^\"]*)\"" xml)
    (return-from odt-import-page-style
      (and (cl-ppcre:scan "fo:break-before=\"page\"|style:master-page-name=\"[^\"]"
                          (or (odt-import-own-style name)
                              ""))
           name)))
  nil)

(defun odt-import-place (key style)
  "A paragraph holding the place KEY alone, in STYLE, a name as the file writes it, or none."
  (format nil "<text:p~@[ text:style-name=\"~a\"~]>{{{~a}}}</text:p>" style key))

(defun odt-import-contents (front)
  "FRONT with its table of contents made a paragraph holding {{{contents}}}; as a
second value true when it had one."
  (let ((contents (xml-element front "text:table-of-content")))
    (if contents
        (values (concatenate 'string (subseq front 0 (car contents))
                             (odt-import-place "contents" (odt-import-page-style
                                                           (subseq front (car contents) (cdr contents))))
                             (subseq front (cdr contents)))
                t)
        (values front nil))))

;;; Fields

(defun odt-import-rows (xml)
  "XML with each row of a table of labels and values given a place in the cell of
each value (TEMPLATE-ROW-PLACES), in the look its first words had. A table with
a header row is left as it is."
  (xml-replace-elements
   xml "table:table"
   (lambda (table)
     (if (search "<table:table-header-rows" table)
         table
         (let* ((rows (map 'vector (lambda (row)
                                   (coerce (xml-elements table "table:table-cell" :start (car row) :end (cdr row))
                                           'vector))
                           (xml-elements table "table:table-row")))
                (places (template-row-places
                         (loop for row across rows
                               collect (loop for (start . end) across row
                                             collect (odt-xml-text (subseq table start end))))
                         (lambda (r c)
                           (destructuring-bind (start . end) (aref (aref rows r) c)
                             (search "<draw:" table :start2 start :end2 end)))))
                (p 0))
           (with-output-to-string (out)
             (loop for (r c key) in places
                   for (start . end) = (aref (aref rows r) c)
                   for cell = (subseq table start end)
                   do (write-string table out :start p :end start)
                      (format out "<table:table-cell~{ ~a~}><text:p~@[ text:style-name=\"~a\"~]>~
~:[{{{~a}}}~;<text:span text:style-name=\"~:*~a\">{{{~a}}}</text:span>~]</text:p></table:table-cell>"
                              ;; what the cell counted as, a number or a date, goes with its value
                              (cl-ppcre:all-matches-as-strings
                               "table:(?:style-name|number-columns-spanned|number-rows-spanned)=\"[^\"]*\""
                               (subseq cell 0 (xml-tag-end cell 0)))
                              (odt-import-raw-style cell "text:p") (odt-import-raw-style cell "text:span") key)
                      (setf p end))
             (write-string table out :start p)))))))

(defun odt-import-raw-style (xml element)
  "The text:style-name of the first ELEMENT in XML, as the file writes it, or NIL."
  (let* ((found (xml-element xml element))
         (tag (and found (subseq xml (car found) (xml-tag-end xml (car found))))))
    (and tag (nth-value 0 (cl-ppcre:scan-to-strings "(?<=text:style-name=\")[^\"]*" tag)))))

(defun odt-import-paragraphs (xml &key front)
  "XML with the fields its paragraphs show made places (TEMPLATE-PARAGRAPH-PLACES,
FRONT as it takes it), each in the look its words began in."
  (odt-map-paragraphs
   xml
   (lambda (text tag)
     (let* ((name (office-tag-name tag 0))
            (style (xml-value tag name "text:style-name")))
       (loop for (start end key) in (template-paragraph-places
                                     text :front front
                                          :style (find-if (lambda (shown) (odf-style-named-p style shown))
                                                          '("Title" "Subtitle")))
             collect (list start end (format nil "{{{~a}}}" key)))))))

;;; The design of the text, and its other parts

(defun odt-import-design (text)
  "What the document's text TEXT, its elements' XML, says of its design: the
lines of tuatara.txt, the style most of its paragraphs have, its lists' styles
and where its first table stands."
  (let ((counts (make-hash-table :test 'equal)) (bullets nil) (numbers nil) (position nil))
    (dolist (xml text)
      (let ((name (office-tag-name xml 0)))
        (cond ((string= name "text:p")
               (let* ((style (xml-value xml name "text:style-name"))
                      ;; a style made for one paragraph is based on the one it was given
                      (named (if (and style (cl-ppcre:scan "\\AP\\d+\\z" style))
                                 (odf-style "paragraph" style :parent)
                                 style)))
                 (when (and named (plusp (length (string-trim " " (odt-xml-text xml)))))
                   (incf (gethash named counts 0)))))
              ((string= name "text:list")
               (let ((style (xml-value xml name "text:style-name")))
                 (when style
                   (if (assoc 1 (odf-style "list" style :list))
                       (unless numbers (setf numbers style))
                       (unless bullets (setf bullets style))))))
              ((and (string= name "table:table") (null position))
               (let* ((style (odt-import-own-style (xml-value xml name "table:style-name")))
                      (align (and style (xml-value style "style:table-properties" "table:align"))))
                 (setf position (cond ((equal align "center") "centre")
                                      ((equal align "right") "right")
                                      (t "left"))))))))
    (format nil "# How the note's text follows this template's design: made by export-template-from-odt.~%~
text style: ~@[~a~]~%table position: ~@[~a~]~%bullets: ~@[~a~]~%numbers: ~@[~a~]~%"
            (let ((most nil))
              (maphash (lambda (name count) (when (or (null most) (> count (cdr most))) (setf most (cons name count))))
                       counts)
              (car most))
            position bullets numbers)))

(defun odt-import-settings ()
  "The settings.xml of the template made of the document being imported, or NIL
when it has none: of its settings the switches (true or false) that say how a
text is laid out, with how finely its lines are measured, and none that names a
printer, a file or a person, or says how the program saves."
  (let ((tree (office-reading-part "settings.xml")))
    (when tree
      (format nil "~a<office:document-settings ~
xmlns:office=\"urn:oasis:names:tc:opendocument:xmlns:office:1.0\" ~
xmlns:config=\"urn:oasis:names:tc:opendocument:xmlns:config:1.0\" xmlns:ooo=\"http://openoffice.org/2004/office\" ~
office:version=\"1.2\"><office:settings><config:config-item-set config:name=\"ooo:configuration-settings\">~
~:{<config:config-item config:name=\"~a\" config:type=\"~a\">~a</config:config-item>~}~
</config:config-item-set></office:settings></office:document-settings>~%"
              *xml-declaration*
              (loop for item in (xml-find-all tree "config:config-item")
                    for name = (or (xml-attribute item "config:name") "")
                    for value = (string-trim " " (xml-all-text item))
                    for type = (xml-attribute item "config:type")
                    when (or (and (equal type "boolean")
                                  (member value '("true" "false") :test #'string=)
                                  (cl-ppcre:scan "\\A[A-Za-z0-9]{1,80}\\z" name)
                                  (not (cl-ppcre:scan "(?i)print|read|user|save|load|embed|link|template|redline|data"
                                                      name)))
                             (and (equal type "string") (string= name "PrinterIndependentLayout")
                                  (member value '("disabled" "low-resolution" "high-resolution") :test #'string=)))
                      collect (list name type value))))))

(defun odt-import-pictures (parts)
  "The pictures of the document being imported that PARTS, the XML parts of the
template made of it, show, as parts too: not those of the text left out."
  (let ((names '()))
    (loop for (nil . xml) in parts
          do (cl-ppcre:do-register-groups (address) ("xlink:href=\"(Pictures/[^\"]*)\"" xml)
               (pushnew (xml-text-value address) names :test #'string=)))
    (loop for name in (nreverse names)
          for part = (odt-import-picture-original name)
          for octets = (and (odt-import-picture-p part) (office-reading-octets-of part))
          when octets collect (cons name octets))))

(defun odt-import-note-parts-left-out ()
  "Note the parts of the document being imported that are never a template's: its macros, objects and signatures."
  (dolist (entry (office-reading-entries *office-reading*))
    (let ((name (getf entry :name)))
      (cond ((some (lambda (directory) (uiop:string-prefix-p directory name)) *odf-macro-directories*)
             (template-import-note (gethash "office:scripts" *odt-import-left-out*)))
            ((cl-ppcre:scan "\\A(?:Object|ObjectReplacements)\\b" name)
             (template-import-note (gethash "draw:object" *odt-import-left-out*)))
            ((cl-ppcre:scan "(?i)signatures\\.xml\\z" name)
             (template-import-note "its signature left out"))))))

(defun odt-import-note (name text fields title contents)
  "The note template of the template NAME (TEMPLATE-NOTE-TEXT): TITLE, a keyword
for each of FIELDS, then the document's text TEXT, its elements' XML, as Org;
CONTENTS true for a table of contents. Headings numbered in the document, by
their style or typed, are numbered by the export."
  (let* ((*office-read-writing* t)
         (tree (xml-parse (format nil "<office:text>~{~a~}</office:text>" text)))
         (notes '())
         (body (odf-call-reading-text (lambda ()
                                        (prog1 (office-written-text (lambda (s) (odf-read-block (xml-root tree) s)))
                                          (setf notes (reverse *odf-notes*))))
                                      :changes (make-odf-changes))))
    (multiple-value-bind (body typed) (template-without-typed-numbers body)
      (template-note-text name (or title name) fields
                          (format nil "~a~:{~%[fn:~a] ~a~%~}" body
                                  (loop for (label . words) in notes collect (list label words)))
                          :contents contents
                          :numbered (or typed
                                        (and (cl-ppcre:scan "<text:outline-level-style\\s[^>]*style:num-format=\"[^\"]"
                                                            (or (office-reading-text "styles.xml") ""))
                                             t))))))

;;; The whole

(defun odt-import (path name &key (directory (concatenate 'string (odt-templates-directory) name "/"))
                               (note (concatenate 'string (note-templates-directory) name ".org")))
  "Make of the OpenDocument text at PATH the OpenDocument half of the template
NAME, in DIRECTORY, as this file's header says, and its note template NOTE with
its pictures in the directory NAME-media beside it, unless there is one: it is
kept as it is. Returns the note template's path, and what to say of
it as TEMPLATE-IMPORT-RESULT does. Signals an error when the document cannot be
read; writes over nothing that exists."
  (let* ((*office-reading* (office-reading-of path :namespaces *odf-namespaces*))
         (*template-import* (make-template-import))
         (media (template-import-media note name))
         (noted (and (tuatara.io:path-stamp note) t))
         (places (if noted (list directory) (list directory note media))))
    (template-import-check-free places)
    (template-import-check-parts path)
    (when (odf-locked-p)
      (refuse "~a is locked with a password, and is not read" (tuatara.io:native-file-name path)))
    (let ((content (or (office-reading-text "content.xml")
                       (refuse "~a holds no OpenDocument text" (tuatara.io:native-file-name path))))
          (styles (office-reading-text "styles.xml")))
      (setf content (odt-import-plain path "content.xml" content)
            styles (and styles (odt-import-plain path "styles.xml" styles)))
      (template-import-note-changes (odf-text-changes))
      (let ((*odf-styles* (odf-read-styles)) (*odt-import-content* content))
        (setf content (odt-import-without-hidden-paragraphs content))
        ;; what was deleted stands before the text, and is none of it
        (setf content (xml-replace-elements content "text:tracked-changes"
                                            (lambda (element)
                                              (declare (ignore element))
                                              (template-import-note (gethash "text:tracked-changes"
                                                                             *odt-import-left-out*))
                                              nil)))
        (multiple-value-bind (before front text after) (odt-import-split content)
          (multiple-value-bind (front contents) (odt-import-contents front)
            (let* ((front (odt-import-paragraphs
                           (odt-import-rows (odt-import-clean front :fields t :leaving '("text:note")))
                           :front t))
                   ;; the heads and tails of the file: opened and closed apart, so cleaned as one
                   (mark "<text:p>{{{body}}}</text:p>")
                   (frame (odt-import-clean (concatenate 'string before mark after)))
                   (at (search mark frame))
                   (content (concatenate 'string (subseq frame 0 at) front
                                         (odt-import-place "body" (and text (odt-import-page-style (first text))))
                                         (subseq frame (+ at (length mark)))))
                   ;; a header's styles are those of its own part, whatever the text has under their names
                   (styles (and styles
                                (let ((*odf-styles* (odf-read-styles '("styles.xml"))))
                                  (odt-import-paragraphs
                                   (odt-import-clean (odt-import-without-hidden-paragraphs styles) :fields t)))))
                   (parts (list* (cons "content.xml" content)
                                 (when styles (list (cons "styles.xml" styles)))))
                   (settings (odt-import-settings))
                   (parts (if settings (append parts (list (cons "settings.xml" settings))) parts))
                   (cleaned (loop for xml in text
                                  collect (odt-import-clean xml :text t :leaving '("text:table-of-content"
                                                                           "text:alphabetical-index"
                                                                           "text:illustration-index" "text:table-index"
                                                                           "text:object-index" "text:user-index")))))
              (odt-import-refuse-active path parts)
              (odt-import-note-parts-left-out)
              (let* ((parts (append parts (odt-import-pictures parts)
                                    (list (cons *template-design-file* (odt-import-design text)))))
                     (*office-read-media* (abbreviated-path media))
                     (*office-read-pictures* (make-import-pictures))
                     (written (unless noted
                                (odt-import-note name cleaned (template-import-fields *template-import*)
                                                 (template-import-title "meta.xml") contents))))
                (when noted (template-import-note "its note template was there already, and is as it was"))
                ;; written once all is made
                (template-import-commit
                 places
                 (append (loop for (part . contents) in parts
                               collect (cons (concatenate 'string directory part) contents))
                         (template-import-media-files parts #'odt-import-picture-p)
                         (when written (list (cons note written)))))
                (template-import-result note)))))))))
