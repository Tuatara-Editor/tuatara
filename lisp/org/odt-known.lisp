;;;; lisp/org/odt-known.lisp --- What of an OpenDocument text names nobody, and so may be in a template made from it.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; As for a Word document (docx-known.lisp): nothing is looked for, what is
;;;; known to say nothing of who wrote the document stays, and the rest goes.
;;;;
;;;; - Of the elements of a text *ODT-KNOWN-ELEMENTS* says which stay.
;;;; - An attribute stays when its value is made of numbers, measures, colours
;;;;   and the few words the format has (*ODT-FORMAT-WORDS*).
;;;; - One that takes anything else is in *ODT-ATTRIBUTE-KINDS*: the name of a
;;;;   style or a font, which is kept and said, a place within the document,
;;;;   which gets a name with a number, the lines of a drawing, or a person's
;;;;   own words, which go whatever they are.
;;;;
;;;; What went is said when the import is done (TEMPLATE-IMPORT-TOOK), and what
;;;; stayed that a person may have named (TEMPLATE-IMPORT-KEPT).

(in-package #:tuatara.defaults)

;;; Elements

(defparameter *odt-known-elements*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (kind . names) in
          '(;; the text and what it is made of
            (:kept "p" "h" "span" "a" "s" "tab" "line-break" "list" "list-item" "list-header" "numbered-paragraph"
             "number" "section" "note" "note-citation" "note-body" "ruby" "ruby-base" "ruby-text" "bookmark"
             "bookmark-start" "bookmark-end" "reference-mark" "reference-mark-start" "reference-mark-end"
             "list-style" "list-level-style-number" "list-level-style-bullet" "list-level-style-image"
             "outline-style" "outline-level-style" "notes-configuration" "note-continuation-notice-forward"
             "note-continuation-notice-backward" "linenumbering-configuration" "linenumbering-separator"
             "sequence-decls" "sequence-decl" "table-of-content" "table-of-content-source"
             "table-of-content-entry-template" "index-title-template" "index-source-styles" "index-source-style"
             "index-body" "index-title" "index-entry-chapter" "index-entry-text" "index-entry-page-number"
             "index-entry-span" "index-entry-tab-stop" "index-entry-link-start" "index-entry-link-end" "toc-mark"
             "toc-mark-start" "toc-mark-end" "illustration-index" "illustration-index-source"
             "illustration-index-entry-template" "table-index" "table-index-source" "table-index-entry-template"
             ;; pages, numbers and places within the document
             "page-number" "page-count" "page-continuation" "page-variable-set" "page-variable-get" "chapter"
             "sequence" "bookmark-ref" "note-ref" "reference-ref" "sequence-ref" "paragraph-count" "word-count"
             "character-count" "table-count" "image-count" "object-count")
            (:today "date" "time")
            (:dated "creation-date" "modification-date" "print-date")
            (:author "creator" "initial-creator" "author-name")
            (:title "title")
            (:fact "subject" "keywords" "description")
            ;; what a person named, as it was and as it may be filled in
            (:named-fact "user-defined" "user-field-get" "database-display")
            (:field "text-input" "drop-down")
            (:words "placeholder" "conditional-text" "variable-set" "variable-get" "variable-input" "user-field-input"
             "expression" "execute-macro" "dde-connection" "measure" "meta" "meta-field" "bibliography-mark")
            ;; what tells of the writer or of where the document is, in its text too
            (:telling "file-name" "template-name" "author-initials" "printed-by" "sender-firstname" "sender-lastname"
             "sender-initials" "sender-title" "sender-position" "sender-email" "sender-phone-private" "sender-fax"
             "sender-company" "sender-phone-work" "sender-street" "sender-city" "sender-postal-code"
             "sender-country" "sender-state-or-province"))
          do (dolist (name names) (setf (gethash (concatenate 'string "text:" name) table) kind)))
    (setf (gethash "loext:content-control" table) :field)
    table)
  "The elements of an OpenDocument text's words an import knows, each with what
a template made from it has in its place: the element itself (:KEPT); the day a
report is opened (:TODAY); a place for the new note's date, author, title or fact
\(:DATED, :AUTHOR, :TITLE, :FACT), for one a person named (:NAMED-FACT) or for a
field to fill in (:FIELD); or its words alone (:WORDS). One the table has not is
taken out with its words, as one :TELLING is.")

(defun odt-known-words-p (name)
  "True when the element NAME of an OpenDocument text holds words the document shows."
  (or (uiop:string-prefix-p "text:" name)
      (member name '("number:text" "svg:title" "svg:desc" "table:title" "table:desc" "loext:content-control")
              :test #'string=)))

;;; Attributes

(defparameter *odt-attribute-kinds*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (kind attributes) in
          '((:style "style:name style:display-name draw:display-name draw:class-names
              draw:fill-gradient-name draw:fill-hatch-name draw:fill-image-name
              draw:marker-end draw:marker-start draw:opacity-name draw:stroke-dash draw:stroke-dash-names
              draw:style-name draw:text-style-name loext:linked-style-name loext:marker-style-name
              style:apply-style-name style:data-style-name style:leader-text-style style:list-style-name
              style:master-page-name style:next-style-name style:page-layout-name style:parent-style-name
              style:percentage-data-style-name style:register-truth-ref-style-name style:style-name
              style:text-line-through-text-style table:default-cell-style-name table:paragraph-style-name
              table:style-name table:template-name text:caption-sequence-name text:citation-body-style-name
              text:citation-style-name text:class-names text:cond-style-name text:default-style-name
              text:main-entry-style-name text:master-page-name text:style-name text:style-override
              text:visited-style-name")
            (:font "fo:font-family style:font-family-asian style:font-family-complex
              style:font-name style:font-name-asian style:font-name-complex svg:font-family")
            (:font-look "style:font-adornments style:font-style-name style:font-style-name-asian
              style:font-style-name-complex")
            ;; shown beside a number
            (:shown "loext:num-list-format style:num-prefix style:num-suffix")
            (:sign "style:char style:leader-char style:leader-text style:text-combine-end-char
              style:text-combine-start-char style:text-line-through-text text:bullet-char
              text:separation-character")
            (:identity "draw:caption-id draw:copy-of draw:end-shape draw:id draw:nav-order draw:start-shape
              text:continue-list text:id text:list-id xml:id")
            (:frame "draw:chain-next-name")
            (:outline "svg:d")
            (:enhanced-path "draw:enhanced-path drawooo:enhanced-path")
            (:drawing "draw:extrusion-first-light-direction draw:extrusion-rotation-center
              draw:extrusion-second-light-direction draw:extrusion-viewpoint
              draw:formula draw:glue-points draw:glue-point-leaving-directions
              draw:handle-polar draw:handle-position draw:handle-radius-range-maximum
              draw:handle-radius-range-minimum draw:handle-range-x-maximum draw:handle-range-x-minimum
              draw:handle-range-y-maximum draw:handle-range-y-minimum draw:modifiers draw:points draw:text-areas
              draw:transform drawooo:sub-view-size fo:clip svg:gradientTransform
              svg:viewBox")
            (:language "fo:country fo:language fo:script loext:reference-language number:country number:language
              number:rfc-language-tag number:script number:transliteration-country number:transliteration-language
              style:country-asian style:country-complex style:language-asian style:language-complex
              style:rfc-language-tag style:rfc-language-tag-asian style:rfc-language-tag-complex style:script-asian
              style:script-complex table:country table:language table:rfc-language-tag table:script xml:lang")
            (:number-form "style:num-format number:transliteration-format")
            (:condition "style:condition")
            (:currency "office:currency")
            (:shape "draw:type")
            ;; what LibreOffice makes itself: the dates and names it gives, the kind of a picture's file
            (:quietly-gone "draw:filter-name draw:mime-type loext:mime-type table:name text:date-value text:fixed
              text:time-value")
            ;; a person's own words, a number of theirs too
            (:gone "draw:archive draw:class-id draw:code draw:condition draw:data draw:engine draw:frame-name
              draw:help-id draw:master-page-name draw:notify-on-update-of-ranges draw:notify-on-update-of-table
              draw:object draw:value number:title office:name office:string-value office:target-frame-name
              office:title style:base-cell-address style:filter-name svg:name svg:string svg:unicode-range
              table:base-cell-address table:cell-address table:cell-range-address table:comment table:condition
              table:content-validation-name table:end-cell-address table:filter-name table:filter-options
              table:password table:print-ranges table:scenario-ranges table:source-name table:table-name table:title
              table:user-name table:value tableooo:display-name text:address text:annote text:author text:booktitle
              text:chapter text:column-name text:condition text:connection-name text:custom1 text:custom2
              text:custom3 text:custom4 text:custom5 text:database-name text:description text:edition text:editor
              text:filter-name text:formula text:help text:hint text:howpublished text:identifier text:index-name
              text:institution text:isbn text:issn text:journal text:key1 text:key1-phonetic text:key2
              text:key2-phonetic text:label text:month text:note text:number text:organizations text:pages
              text:placeholder text:prefix text:publisher text:report-type text:school text:section-name text:series
              text:string-value text:string-value-if-false text:string-value-if-true text:string-value-phonetic
              text:suffix text:table-name text:title text:url text:value text:volume text:year xlink:title"))
          do (dolist (attribute (cl-ppcre:split "\\s+" attributes)) (setf (gethash attribute table) kind)))
    table)
  "The attributes of an OpenDocument text whose value is no word of the format,
each with its kind, which ODT-KNOWN-VALUE tells apart.")

(defparameter *odt-plain-value*
  (cl-ppcre:create-scanner
   (concatenate 'string "\\A(?:[-+]?(?:\\d{1,9}(?:\\.\\d{0,17})?|\\.\\d{1,17})(?:[eE][-+]?\\d{1,3})?"
                        "(?:%|cm|mm|in|inch|pt|pc|px|em|rem|deg|grad|rad|\\*)?|#[0-9A-Fa-f]{6}|true|false|"
                        "P(?:\\d{1,6}Y)?(?:\\d{1,6}M)?(?:\\d{1,6}D)?"
                        "(?:T(?:\\d{1,6}H)?(?:\\d{1,6}M)?(?:[\\d.]{1,12}S)?)?)\\z"))
  "Matches what says nothing of anybody in a value of an OpenDocument text: a
number, a measure, a colour, a length of time, a yes or a no.")

(defparameter *odt-number*
  "[-+]?(?:\\d+\\.?\\d*|\\.\\d+)(?:[eE][-+]?\\d+)?"
  "How an OpenDocument text writes a number, a regular expression.")

(defparameter *odt-drawing-value*
  (cl-ppcre:create-scanner
   (concatenate 'string "[\\s,;()+*/-]+|" *odt-number* "(?:cm|mm|inch|in|pt|pc|px|em|deg|grad|rad|%)?(?![A-Za-z])|%|"
                        "\\?\\w+|\\$\\d+|"
                        "(?<![A-Za-z])(?:rotate|translate|scale|skew[XY]|matrix|rect|auto|left|top|right|bottom|"
                        "width|height|hasstroke|hasfill|[xy]stretch|logwidth|logheight|pi|sqrt|abs|sin|cos|tan|atan2?|"
                        "min|max|if|horizontal|vertical|none)(?![A-Za-z])"))
  "Matches a part of the places, turns, cuts and sums a drawing in an OpenDocument
text is made of (OFFICE-MADE-OF-P): a measure before the number it begins with.")

(defparameter *odt-outline*
  (cl-ppcre:create-scanner
   (concatenate 'string "[\\s,]+|" *odt-number* "|[zZ]|[mMlLhHvVcCsSqQtTaA](?=\\s*[-+.\\d])"))
  "Matches a part of an outline as the standard for vector drawings (SVG) writes
one: a letter that takes numbers has one after it, and may follow the end of the
outline before.")

(defparameter *odt-enhanced-path*
  (cl-ppcre:create-scanner
   (concatenate 'string "[\\s,]+|" *odt-number* "|\\?\\w+|\\$\\d+|[ZNFS](?![a-z])|(?<![A-Za-z])[HIJKOP](?![A-Za-z])|"
                        "[MLCTUABWVXYQG](?=\\s*[-+.\\d?$])|"
                        "(?<![A-Za-z])(?:left|top|right|bottom|width|height|[xy]stretch|logwidth|logheight)"
                        "(?![A-Za-z])"))
  "Matches a part of the lines of a shape as an OpenDocument text writes them.")

(defun odt-equation-name (name)
  "What a template calls the sum NAME of a shape: as it is where a program made it up (f12)."
  (if (cl-ppcre:scan "\\A[a-z]{1,8}\\d{1,5}\\z" name) name (template-import-own-name :equation name "e_~d")))

(defun odt-drawn-value (part value)
  "VALUE, what a shape in an OpenDocument text is placed or drawn by, when it is
nothing but matches of PART, else NIL; the sums it names called as the template
calls them (ODT-EQUATION-NAME)."
  (and (office-made-of-p part value)
       (cl-ppcre:regex-replace-all "\\?(\\w+)" value
                                   (lambda (match name) (declare (ignore match))
                                     (concatenate 'string "?" (odt-equation-name name)))
                                   :simple-calls t)))

(defparameter *odt-required*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (element . attributes) in
          '(("style:map" "style:condition") ("text:toc-mark" "text:string-value")
            ("draw:contour-path" "svg:d" "svg:viewBox") ("draw:contour-polygon" "draw:points" "svg:viewBox")
            ("draw:path" "svg:d" "svg:viewBox") ("draw:polygon" "draw:points" "svg:viewBox")
            ("draw:polyline" "draw:points" "svg:viewBox") ("draw:handle" "draw:handle-position")
            ("draw:marker" "svg:d" "svg:viewBox") ("draw:regular-polygon" "draw:corners")
            ("draw:glue-point" "draw:id" "svg:x" "svg:y") ("svg:stop" "svg:offset")
            ("draw:area-polygon" "draw:points" "svg:viewBox") ("style:tab-stop" "style:position")
            ("draw:gradient" ("draw:style" . "linear")) ("draw:hatch" ("draw:style" . "single"))
            ("draw:opacity" ("draw:style" . "linear"))
            ("draw:line" ("svg:x1" . "0cm") ("svg:x2" . "0cm") ("svg:y1" . "0cm") ("svg:y2" . "0cm"))
            ("text:list-level-style-bullet" ("text:bullet-char" . "•")))
          do (dolist (attribute attributes)
               (destructuring-bind (name . value) (alexandria:ensure-cons attribute)
                 (setf (gethash (list element name) table) (or value :whole)))))
    table)
  "The attributes the OpenDocument format requires of an element and whose value
may go, as (ELEMENT NAME): with what the element has instead, or :WHOLE where it
goes with the attribute.")

(defparameter *odt-shape-types*
  (cl-ppcre:create-scanner
   (concatenate 'string "\\A(?:non-primitive|(?:round-)?rectangle|ellipse|(?:isosceles|right)-triangle|parallelogram|"
                        "trapezoid|diamond|pentagon|hexagon|octagon|cross|ring|can|cube|paper|frame|smiley|sun|moon|"
                        "lightning|heart|forbidden|cloud|(?:left|right|up|down|left-right|up-down|quad)-arrow|star\\d*|"
                        "(?:left|right)-(?:bracket|brace)|(?:brace|bracket)-pair|line-callout-\\d|"
                        "(?:round-|rectangular-|round-rectangular-)?callout|cloud-callout|flowchart-(?:process|"
                        "decision|data|document|terminator|connector|preparation|merge|extract|sort|collate|card|or|"
                        "delay|display)|fontwork-plain-text|mso-spt\\d{1,3})\\z"))
  "Matches the names of the usual shapes of a drawing in an OpenDocument text.")

(defun odt-known-value (element name value)
  "VALUE, that of the attribute NAME of ELEMENT, as a template has it, or NIL
when it is not known to name nobody; T as a second value when nothing need be
said of its going."
  (let ((kind (gethash name *odt-attribute-kinds*)))
    (flet ((is (&rest names) (member name names :test #'string=))
           (of (regex) (cl-ppcre:scan regex element))
           (fits (regex) (and (cl-ppcre:scan regex value) value))
           (plain-p (word) (cl-ppcre:scan *odt-plain-value* word))
           (own (kind word format) (template-import-own-name kind word format)))
      (cond
        ((is "text:name" "text:ref-name")
         (cond ((and (is "text:name") (of "\\Atext:sequence")) (template-design-name value :styles))
               ((or (is "text:ref-name") (of "\\Atext:(?:bookmark|reference-mark|section|table-of|illus|table-index)"))
                (own :bookmark value "place_~d"))))
        ((is "draw:name")
         (cond ((of "\\A(?:draw:(?:gradient|hatch|fill-image|marker|stroke-dash|opacity)|svg:\\w+Gradient)\\z")
                (template-design-name value :styles))
               ((string= element "draw:equation") (odt-equation-name value))
               ((string= element "draw:frame") (own :frame value "frame_~d"))
               (t (values nil t))))
        ((is "loext:name") (if (string= element "loext:color") (template-design-name value :styles) "Office"))
        ((is "xlink:href")
         (cond ((string/= element "text:a") (odt-import-picture-name value))
               ((uiop:string-prefix-p "#" value)
                (concatenate 'string "#" (own :bookmark (subseq value 1) "place_~d")))
               (t (template-import-kept-link value) value)))
        ((and (is "style:name") (string= element "style:font-face")) (template-design-name value :fonts))
        ((and (is "table:name") (string= element "table:table-template")) (template-design-name value :styles))
        (kind
         (ecase kind
           (:style (template-design-name value :styles))
           (:font (template-design-name value :fonts))
           (:font-look (and (office-font-look-p value) value))
           (:shown (template-shown-words value))
           (:sign (and (<= (length value) 2) value))
           (:identity (if (every (lambda (word) (cl-ppcre:scan "\\A(?:id|list|ctrl|shape|cell|IMark)?\\d+\\z" word))
                                 (cl-ppcre:split "\\s+" value))
                          value
                          (format nil "~{~a~^ ~}" (loop for word in (cl-ppcre:split "\\s+" value)
                                                        collect (own :identity word "id_~d")))))
           (:frame (own :frame value "frame_~d"))
           (:drawing (odt-drawn-value *odt-drawing-value* value))
           (:outline (odt-drawn-value *odt-outline* value))
           (:enhanced-path (odt-drawn-value *odt-enhanced-path* value))
           (:language (fits *office-language*))
           (:number-form (fits "\\A(?:[AaIi1]|[^\\x00-\\x7f]?|(?:[^\\x00-\\x7f]+, ){2,}\\.\\.\\.)\\z"))
           (:condition (and (office-made-of-p "\\s+|value\\(\\)|and|or|[<>=!]{1,2}|-?[\\d.]{1,16}" value) value))
           (:currency (fits "\\A[A-Z]{3}\\z"))
           (:shape (cond ((string/= element "draw:enhanced-geometry")
                          (fits "\\A(?:standard|lines?|curve)\\z"))
                         ((fits *odt-shape-types*))
                         ;; it is drawn by the lines it holds, whatever it is called
                         (t "non-primitive")))
           (:quietly-gone (values nil t))
           (:gone nil)))
        ((every (lambda (word) (or (plain-p word) (gethash word *odt-format-words*))) (cl-ppcre:split "\\s+" value))
         value)))))

(defun odt-known-tag (name tag)
  "TAG, the opening tag of the element NAME of an OpenDocument text in the one
form an import writes it in (ODT-IMPORT-PLAIN), with the attributes alone that
are known to name nobody, each other one noted (TEMPLATE-IMPORT-TOOK); NIL when
the element is nothing without one that went (*ODT-REQUIRED*)."
  (with-output-to-string (out)
    (format out "<~a" name)
    (xml-map-attributes
     (lambda (attribute written)
       (if (uiop:string-prefix-p "xmlns" attribute)
           (format out " ~a=\"~a\"" attribute written)
           (multiple-value-bind (value quietly) (odt-known-value name attribute (xml-text-value written))
             (let ((required (and (null value) (gethash (list name attribute) *odt-required*))))
               (unless (or value quietly)
                 (template-import-took :words (format nil "~a of ~a" attribute name)))
               (cond ((eq required :whole) (return-from odt-known-tag nil))
                     ((or value required)
                      (format out " ~a=\"~a\"" attribute (xml-escape (or value required)))))))))
     tag (1+ (length name)) (- (length tag) (if (uiop:string-suffix-p tag "/>") 2 1)))
    (write-string (if (uiop:string-suffix-p tag "/>") "/>" ">") out)))
