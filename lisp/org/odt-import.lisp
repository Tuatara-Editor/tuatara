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
          '(("its tracked changes left out, as if accepted" "text:tracked-changes" "text:change" "text:change-start"
             "text:change-end")
            ("its comments left out" "office:annotation" "office:annotation-end")
            ("its macros left out" "office:scripts" "office:event-listeners" "script:event-listener"
             "script:event-listeners" "presentation:event-listener" "text:script")
            ("its forms left out" "office:forms" "form:form" "draw:control" "xforms:model")
            ("its embedded objects left out" "draw:object" "draw:object-ole" "draw:applet" "draw:plugin"
             "draw:floating-frame" "math:math")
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

(defparameter *odt-import-unwrapped*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (name '("placeholder" "conditional-text" "variable-set" "variable-get" "variable-input" "user-field-get"
                    "user-field-input" "user-defined" "expression" "execute-macro" "dde-connection" "database-display"
                    "database-name" "database-row-number" "file-name" "template-name" "sheet-name" "author-initials"
                    "sender-firstname" "sender-lastname" "sender-initials" "sender-title" "sender-position"
                    "sender-email" "sender-phone-private" "sender-fax" "sender-company" "sender-phone-work"
                    "sender-street" "sender-city" "sender-postal-code" "sender-country" "sender-state-or-province"
                    "subject" "keywords" "description" "printed-by" "print-time" "print-date" "creation-time"
                    "creation-date" "modification-time" "modification-date" "editing-cycles" "editing-duration"
                    "measure" "text-input" "drop-down" "title" "creator" "initial-creator" "author-name")
                  table)
      (setf (gethash (concatenate 'string "text:" name) table) t))
    (setf (gethash "loext:content-control" table) t)
    table)
  "The elements of an OpenDocument text, its fields, whose words an import keeps as text.")

(defun odt-import-link-p (address)
  "True when ADDRESS, what words of a document are linked to, is a page, mail or
a place in the document itself, never a script or a file."
  (and (cl-ppcre:scan "(?i)\\A(?:https?://|mailto:|#)" address) t))

(defun odt-import-picture-p (address)
  "True when ADDRESS, what a picture of a document is, is a picture among its
own parts (OFFICE-PICTURE-PART-P)."
  (and (uiop:string-prefix-p "Pictures/" address) (safe-part-name-p address) (office-picture-part-p address)))

(defun odt-import-reaching-p (name address)
  "True when the element NAME with the xlink:href ADDRESS leads anywhere but
where a template may: a link's to a page, anything else's to the document's own
pictures."
  (not (if (string= name "text:a") (odt-import-link-p address) (odt-import-picture-p address))))

;;; One pass over the XML

(defun odt-change-elements (xml decide)
  "XML with its elements changed as DECIDE says, called with the name and tag of
each in order: NIL keeps it, :DROP takes it away with all in it, :UNWRAP keeps
what is in it alone, and a function is called with the XML in it, changed
already, and returns what stands in the element's place. Comments and
declarations are left out, but for the one XML begins with. Complexity: O(XML)."
  ;; the elements open, innermost first: (WHAT OUT), OUT the stream written to before it
  (let ((open '()) (out (make-string-output-stream)) (dropped 0))
    (odt-map-tokens
     xml
     (lambda (start end kind)
       (ecase kind
         (:other (when (and (zerop start) (uiop:string-prefix-p "<?xml " xml))
                   (write-string xml out :start start :end end)))
         (:text (when (zerop dropped) (write-string xml out :start start :end end)))
         ((:open :empty)
          (let* ((empty (eq kind :empty))
                 (what (if (plusp dropped) :drop (funcall decide (odt-tag-name xml start) (subseq xml start end)))))
            (cond (empty (cond ((null what) (write-string xml out :start start :end end))
                               ((functionp what) (write-string (funcall what "") out))))
                  (t (push (list what out) open)
                     (when (> (length open) *xml-deepest*)
                       (refuse "The document nests its XML more than ~d deep: nothing made" *xml-deepest*))
                     (cond ((null what) (write-string xml out :start start :end end))
                           ((eq what :drop) (incf dropped))
                           ((functionp what) (setf out (make-string-output-stream))))))))
         (:close
          (destructuring-bind (&optional what before) (or (pop open) (refuse "The document's XML is not whole"))
            (cond ((null what) (write-string xml out :start start :end end))
                  ((eq what :drop) (decf dropped))
                  ((functionp what)
                   (let ((inside (get-output-stream-string out)))
                     (setf out before)
                     (write-string (funcall what inside) out)))))))))
    (when open (refuse "The document's XML is not whole"))
    (get-output-stream-string out)))

(defun odt-import-field (name tag)
  "What makes the field NAME of a document, its opening TAG, a place: a function
of the XML in it (ODT-CHANGE-ELEMENTS) that notes the field; NIL for an element
that is no field to fill, or says no name."
  (flet ((of (attribute)
           (let ((value (xml-value tag name attribute))) (and value (plusp (length value)) value)))
         (place (key kind label)
           (lambda (inside)
             (let ((choices (mapcar #'xml-text-value
                                    (cl-ppcre:all-matches-as-strings
                                     #.(concatenate 'string "(?<=<loext:list-item loext:display-text=\")[^\"]+|"
                                                    "(?<=<text:label text:value=\")[^\"]+")
                                     inside))))
               (template-field key (if choices :list kind) :example (string-trim " " (odt-xml-text inside))
                                                           :label label :choices choices))
             (format nil "{{{~a}}}" key))))
    (let ((label (cond ((string= name "loext:content-control") (or (of "loext:tag") (of "loext:alias")))
                       ((string= name "text:text-input") (of "text:description"))
                       ((member name '("text:drop-down" "text:user-defined" "text:user-field-get") :test #'string=)
                        (of "text:name")))))
      (cond (label (place (template-field-key label)
                          (cond ((or (of "loext:date") (template-date-label-p label)) :date)
                                ((of "loext:checkbox") :checkbox)
                                (t :text))
                          (or (of "loext:alias") label)))
            ((string= name "text:title") (place "title" :text "Title"))
            ((member name '("text:creator" "text:initial-creator" "text:author-name") :test #'string=)
             (place "author" :text "Author"))))))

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
      (let ((mark (string (code-char #xD800))))
        (odt-change-elements
         xml
         (lambda (name tag)
           (cond ((string= name "text:hidden-paragraph") (constantly mark))
                 ((member name '("text:p" "text:h") :test #'string=)
                  (lambda (inside)
                    (cond ((search mark inside) (template-import-note "its hidden text left out") "")
                          ((char= (char tag (- (length tag) 2)) #\/) tag)
                          (t (concatenate 'string tag inside "</" name ">")))))))))
      xml))

(defun odt-import-clean (xml &key fields leaving)
  "XML, of a document being imported (ODT-IMPORT-PLAIN), without what runs something, fetches from
elsewhere or tells of its writer, each noted (TEMPLATE-IMPORT-NOTE); its fields
places with FIELDS (ODT-IMPORT-FIELD), else their words; the elements named in
LEAVING left out too."
  (odt-change-elements
   xml
   (lambda (name tag)
     (let ((left-out (gethash name *odt-import-left-out*))
           (address (xml-value tag name "xlink:href")))
       (cond (left-out
              (when (stringp left-out) (template-import-note left-out))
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
             ((and fields (odt-import-field name tag)))
             ((gethash name *odt-import-unwrapped*) :unwrap))))))

;;; What the file must be

(defparameter *odt-import-namespaces*
  (let ((table (make-hash-table :test 'equal)))
    (loop for uri being the hash-keys of *odf-namespaces* using (hash-value prefix)
          unless (member prefix '("form" "script" "anim" "smil" "presentation" "manifest") :test #'string=)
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
from another document, and no password's sum."
  (or (member name '("xml:id" "xml:lang" "xml:space") :test #'string=)
      (and (odt-import-prefix-kept-p name)
           (not (cl-ppcre:scan ":(?:formula|protection-key.*|src|action|base)\\z" name)))))

(defun odt-import-plain (path name xml)
  "XML, the part NAME of the document at PATH being imported, written anew in
one form: said to be UTF-8, every value between double quotes, every character
that means something in XML an entity, its comments gone, and with them what is
in a namespace an import does not keep (*ODT-IMPORT-NAMESPACES*). So what is
looked for in it is found, however the file writes it. A part no office program
writes is refused: with a document type, a CDATA section, another encoding, or
a namespace the format has under a prefix that is not its own."
  (let ((standard (make-hash-table :test 'equal)) (open '()) (dropped 0))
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
        (odt-map-tokens
         xml
         (lambda (start end kind)
           (ecase kind
             (:other)
             (:text (when (and open (zerop dropped)) (xml-escape (xml-text-value (subseq xml start end)) :stream out)))
             ((:open :empty)
              (let* ((element (odt-tag-name xml start)) (kept (odt-import-prefix-kept-p element)))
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
                (unless (equal element (odt-tag-name xml (1+ start))) (refuse "The document's XML is not whole"))
                (cond ((not kept) (decf dropped))
                      ((zerop dropped) (format out "</~a>" element))))))))
        (when open (refuse "The document's XML is not whole"))))))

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
                                                    (odt-import-reaching-p element value)))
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
                                             collect (odt-xml-text (subseq table start end))))))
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
     (let* ((name (odt-tag-name tag 0))
            (style (xml-value tag name "text:style-name")))
       (loop for (start end key) in (template-paragraph-places
                                     text :front front :beside t
                                          :style (find-if (lambda (shown) (odf-style-named-p style shown))
                                                          '("Title" "Subtitle")))
             ;; the blanks after a label's colon stay
             collect (list (or (position-if-not #'blank-char-p text :start start :end end) start) end
                           (format nil "{{{~a}}}" key)))))))

;;; The design of the text, and its other parts

(defun odt-import-design (text)
  "What the document's text TEXT, its elements' XML, says of its design: the
lines of tuatara.txt, the style most of its paragraphs have, its lists' styles
and where its first table stands."
  (let ((counts (make-hash-table :test 'equal)) (bullets nil) (numbers nil) (position nil))
    (dolist (xml text)
      (let ((name (odt-tag-name xml 0)))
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
text is laid out, and none that names a printer, a file or a person, or says how
the program saves."
  (let ((tree (office-reading-part "settings.xml")))
    (when tree
      (format nil "~a<office:document-settings ~
xmlns:office=\"urn:oasis:names:tc:opendocument:xmlns:office:1.0\" ~
xmlns:config=\"urn:oasis:names:tc:opendocument:xmlns:config:1.0\" xmlns:ooo=\"http://openoffice.org/2004/office\" ~
office:version=\"1.2\"><office:settings><config:config-item-set config:name=\"ooo:configuration-settings\">~
~:{<config:config-item config:name=\"~a\" config:type=\"boolean\">~a</config:config-item>~}~
</config:config-item-set></office:settings></office:document-settings>~%"
              *xml-declaration*
              (loop for item in (xml-find-all tree "config:config-item")
                    for name = (or (xml-attribute item "config:name") "")
                    for value = (string-trim " " (xml-all-text item))
                    when (and (equal (xml-attribute item "config:type") "boolean")
                              (member value '("true" "false") :test #'string=)
                              (cl-ppcre:scan "\\A[A-Za-z0-9]{1,80}\\z" name)
                              (not (cl-ppcre:scan "(?i)print|read|user|save|load|embed|link|template|redline|data"
                                                  name)))
                      collect (list name value))))))

(defun odt-import-pictures (parts)
  "The pictures of the document being imported that PARTS, the XML parts of the
template made of it, show, as parts too: not those of the text left out."
  (let ((names '()))
    (loop for (nil . xml) in parts
          do (cl-ppcre:do-register-groups (address) ("xlink:href=\"(Pictures/[^\"]*)\"" xml)
               (pushnew (xml-text-value address) names :test #'string=)))
    (loop for name in (nreverse names)
          for octets = (and (odt-import-picture-p name) (office-reading-octets-of name))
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
         (*odf-changes* (make-hash-table :test 'equal))
         (*odf-open-changes* '())
         (*odf-inserted* (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
         (*odf-notes* '())
         (*odf-note-numbers* '())
         (*odf-list-counts* (make-hash-table :test 'equal))
         (tree (xml-parse (format nil "<office:text>~{~a~}</office:text>" text)))
         (body (office-written-text (lambda (s) (odf-read-block (xml-root tree) s))))
         (typed "(?m)^(\\*+ )\\d+(?:\\.\\d+)*\\.?\\s+")
         (numbered (or (cl-ppcre:scan typed body)
                       (cl-ppcre:scan "<text:outline-level-style\\s[^>]*style:num-format=\"[^\"]"
                                      (or (office-reading-text "styles.xml") "")))))
    (template-note-text name (or title name) fields
                        (format nil "~a~:{~%[fn:~a] ~a~%~}" (cl-ppcre:regex-replace-all typed body "\\1")
                                (loop for (label . words) in (reverse *odf-notes*) collect (list label words)))
                        :contents contents :numbered (and numbered t))))

(defun odt-import-title ()
  "The title of the document being imported: its title field's, else the one it gives of itself, or NIL."
  (or (third (find "title" (template-import-fields *template-import*) :key #'first :test #'string=))
      (let* ((meta (office-reading-part "meta.xml"))
             (title (and meta (first (xml-find-all meta "dc:title")))))
        (and title (plusp (length (xml-all-text title))) (xml-all-text title)))))

;;; The whole

(defun odt-import (path name &key (directory (concatenate 'string (odt-templates-directory) name "/"))
                               (note (concatenate 'string (note-templates-directory) name ".org")))
  "Make of the OpenDocument text at PATH the OpenDocument half of the template
NAME, in DIRECTORY, as this file's header says, and its note template NOTE with
its pictures in the directory NAME-media beside it, unless there is one: it is
kept as it is. Returns the note template's path, and as a second value what to
say of it, a list of sentences. Signals an error when the document cannot be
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
      (let ((*odf-styles* (odf-read-styles)) (*odt-import-content* content))
        (setf content (odt-import-without-hidden-paragraphs content))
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
                                  collect (odt-import-clean xml :leaving '("text:table-of-content"
                                                                           "text:alphabetical-index"
                                                                           "text:illustration-index" "text:table-index"
                                                                           "text:object-index" "text:user-index")))))
              (odt-import-refuse-active path parts)
              (odt-import-note-parts-left-out)
              (let* ((parts (append parts (odt-import-pictures parts)
                                    (list (cons *template-design-file* (odt-import-design text)))))
                     (*office-read-media* (abbreviated-path media))
                     (*office-read-pictures* '())
                     (written (unless noted
                                (odt-import-note name cleaned (template-import-fields *template-import*)
                                                 (odt-import-title) contents))))
                (when noted (template-import-note "its note template was there already, and is as it was"))
                ;; written once all is made
                (template-import-commit
                 places
                 (append (loop for (part . contents) in parts
                               collect (cons (concatenate 'string directory part) contents))
                         (loop for (part . file) in *office-read-pictures*
                               for octets = (and (odt-import-picture-p part) (office-reading-octets-of part))
                               when octets collect (cons (tuatara.io:native (tuatara.io:expand-path file)) octets))
                         (when written (list (cons note written)))))
                (template-import-result note)))))))))
