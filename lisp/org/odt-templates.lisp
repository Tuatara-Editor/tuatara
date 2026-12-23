;;;; lisp/org/odt-templates.lisp --- OpenDocument templates: a text of one's own, its places filled by a note.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The OpenDocument half of a template, what M-x org-export-odt fills, is an
;;;; OpenDocument text unpacked, its parts as files in a directory,
;;;; ~/.config/tuatara/odt-templates/NAME/ (content.xml, styles.xml with its
;;;; headers and footers, Pictures/), for the note's #+template: NAME; for a
;;;; template beside the note, ./NAME, the directory NAME-odt/ there. It has the
;;;; places of the Word half (docx-templates.lisp), read the same way: {{{KEY}}},
;;;; {{{body}}} and {{{contents}}} alone in a paragraph, {{{KEY:path}}} for a
;;;; picture, and conditions within a paragraph, around paragraphs or in a
;;;; table's row. M-x export-template-from-odt makes one (odt-import.lisp).
;;;;
;;;; A paragraph's words may stand in spans within spans. Its tags are never
;;;; changed: words are replaced where they stand (ODT-MAP-PARAGRAPHS), so a
;;;; value has the look of the place it takes, and the XML stays whole.

(in-package #:tuatara.defaults)

(defun odt-templates-directory ()
  "Where the OpenDocument halves of your templates are: odt-templates/ in the
configuration directory (~/.config/tuatara/odt-templates/), each a directory
NAME/."
  (config-path "odt-templates/"))

(defun odt-template-directory (value directory)
  "The directory of the OpenDocument half of the template VALUE names, a note's
#+template: in DIRECTORY (TEMPLATE-HALF-DIRECTORY), or NIL when there is none."
  (template-half-directory value directory (odt-templates-directory) "content.xml" :suffix "-odt"))

;;; The words of paragraphs, and other words put in their place

(defun odt-map-tokens (xml function)
  "Call FUNCTION with each piece of XML in order, where it begins and ends and
what it is: :TEXT, :OPEN, :CLOSE or :EMPTY for a tag, :OTHER for a comment or a
declaration."
  (let ((p 0) (n (length xml)))
    (loop while (< p n)
          do (let* ((tag (char= (char xml p) #\<))
                    (next (and tag (< (1+ p) n) (char xml (1+ p))))
                    (comment (and (eql next #\!) (eql p (search "<!--" xml :start2 p :end2 (min n (+ p 4))))))
                    (end (cond ((not tag) (or (position #\< xml :start p) n))
                               (comment (let ((close (search "-->" xml :start2 (+ p 4)))) (if close (+ close 3) n)))
                               (t (let ((close (xml-tag-end xml p))) (if close (1+ close) n))))))
               (funcall function p end
                        (cond ((not tag) :text)
                              ((member next '(#\! #\?)) :other)
                              ((eql next #\/) :close)
                              ((and (> end (+ p 2)) (char= (char xml (- end 2)) #\/)) :empty)
                              (t :open)))
               (setf p end)))))

(defun odt-tag-name (xml start)
  "The name in the opening or empty tag of XML at START."
  (subseq xml (1+ start) (or (position-if (lambda (c) (find c '(#\Space #\Tab #\Newline #\Return #\/ #\>))) xml
                                          :start (1+ start))
                             (length xml))))

(defun odt-element-character (name)
  "The character the element NAME, one that holds nothing, stands for in a
paragraph's words, as a string: a space, a tab or a line end; NIL for another."
  (cond ((string= name "text:s") " ")
        ((string= name "text:tab") (string #\Tab))
        ((string= name "text:line-break") (string #\Newline))))

(defun odt-paragraph-holder-p (name)
  "True when the words within an element NAME of a paragraph are not the paragraph's own: a frame, a note, a comment."
  (or (string= name "text:note")
      (some (lambda (prefix) (uiop:string-prefix-p prefix name)) '("draw:" "svg:" "office:" "dr3d:" "dc:"))))

(defun odt-replace-in-chunks (chunks edits put)
  "Call PUT with each of CHUNKS, the pieces of a paragraph's words in order,
each (TOKEN START WORDS ELEMENT-P), and what stands for it once EDITS are made,
each (START END XML), in order and apart: XML where the words from START below
END begin, nothing for the rest of them. Not for a chunk no edit touches."
  (dolist (chunk chunks)
    (destructuring-bind (start words element-p) (rest chunk)
      (let ((end (+ start (length words))) (p start) (touched nil))
        ;; those before this chunk are done with
        (loop while (and edits (<= (second (first edits)) start)) do (pop edits))
        (let ((new (with-output-to-string (out)
                     (loop for (from to xml) in edits
                           while (< from end)
                           do (setf touched t)
                              (when (< p from) (xml-escape words :stream out :start (- p start) :end (- from start)))
                              (when (>= from start) (write-string xml out))
                              (setf p (max p (min to end))))
                     (when (and touched (< p end) (not element-p))
                       (xml-escape words :stream out :start (- p start))))))
          (when touched (funcall put chunk new)))))))

(defun odt-map-paragraphs (xml function)
  "XML, a part of an OpenDocument text, with each paragraph and heading changed
as FUNCTION says, called with its words (a tab, a line end or a space written as
an element one character) and its opening tag. It returns NIL to leave it, a
string to have in its place, or a list of (START END XML), in order and apart:
XML in place of the words from START below END, where they begin, every tag of
the paragraph kept. The words of what a paragraph holds, a frame's text box or a
note, are not its own: their paragraphs come first. Complexity: O(XML)."
  (let ((tokens (make-array 256 :adjustable t :fill-pointer 0))
        ;; the paragraphs and what holds others being read, innermost first: (NAME TOKEN CHUNKS LENGTH) or (NAME)
        (open '()))
    (labels ((add (words element-p)
               (let ((paragraph (first open)))
                 (when (rest paragraph)
                   (push (list (1- (fill-pointer tokens)) (fourth paragraph) words element-p) (third paragraph))
                   (incf (fourth paragraph) (length words)))))
             (finish (paragraph)
               (destructuring-bind (token chunks length) (rest paragraph)
                 (declare (ignore length))
                 (let* ((chunks (reverse chunks))
                        (change (funcall function (format nil "~{~a~}" (mapcar #'third chunks)) (aref tokens token))))
                   (cond ((stringp change)
                          (fill tokens "" :start token)
                          (setf (aref tokens token) change))
                         (change (odt-replace-in-chunks chunks change
                                                        (lambda (chunk new)
                                                          (setf (aref tokens (first chunk)) new)))))))))
      (odt-map-tokens
       xml
       (lambda (start end kind)
         (vector-push-extend (subseq xml start end) tokens)
         (case kind
           (:text (add (xml-text-value (subseq xml start end)) nil))
           (:empty (let ((character (odt-element-character (odt-tag-name xml start))))
                     (when character (add character t))))
           (:open (let ((name (odt-tag-name xml start)))
                    (cond ((member name '("text:p" "text:h") :test #'string=)
                           (push (list name (1- (fill-pointer tokens)) '() 0) open))
                          ((odt-paragraph-holder-p name) (push (list name) open)))))
           (:close (let ((name (odt-tag-name xml (1+ start))))
                     (when (equal name (first (first open)))
                       (let ((ended (pop open)))
                         (when (rest ended) (finish ended))))))))))
    (with-output-to-string (out) (loop for token across tokens do (write-string token out)))))

(defun odt-xml-text (xml)
  "The words of XML, a part of an OpenDocument text or an element of one, its tags left out."
  (with-output-to-string (out)
    (odt-map-tokens xml (lambda (start end kind)
                          (case kind
                            (:text (write-string (xml-text-value (subseq xml start end)) out))
                            (:empty (write-string (or (odt-element-character (odt-tag-name xml start)) "") out)))))))

;;; Filling

(defun odt-template-edits (text)
  "What stands for the places and conditions in TEXT, a paragraph's words, as
ODT-MAP-PARAGRAPHS takes it."
  (let ((edits '()) (p 0))
    (flet ((up-to (start) (when (< p start) (push (list p start "") edits))))
      (map-template-spans text
                          (lambda (start end)
                            (up-to start)
                            (setf p end))
                          (lambda (place start)
                            (up-to start)
                            (let ((*template-date-format* (getf place :date)) (size (getf place :size)))
                              (setf p (+ start (getf place :end)))
                              (push (list start p
                                          (or (apply #'office-field (getf place :name) (getf place :way)
                                                     (and size (list (first size) (office-length (second size)))))
                                              ""))
                                    edits)))
                          #'office-has-value-p :unclosed :skip)
      (up-to (length text)))
    (nreverse edits)))

(defun odt-fill-xml (xml)
  "XML, a part of a template, its places filled (rows, runs of paragraphs, then
each paragraph); a paragraph holding only {{{body}}} as *OFFICE-BODY-MARK*, one
holding only {{{contents}}} as the contents, and one holding only a picture's
place that has none left out."
  (odt-map-paragraphs
   (office-keep-blocks (office-keep-rows xml "table:table-row" #'odt-xml-text) "text:p" #'odt-xml-text)
   (lambda (text tag)
     (let ((alone (string-trim '(#\Space #\Tab) text)))
       (cond ((not (search "{{{" text)) nil)
             ((string= alone "{{{body}}}") (concatenate 'string (odt-page-begun tag) *office-body-mark*))
             ;; the contents, unless #+OPTIONS: toc:nil leaves them out
             ((string= alone "{{{contents}}}")
              (let ((depth (org-export-contents-depth)))
                (concatenate 'string (odt-page-begun tag) (if depth (odt-contents depth) ""))))
             (t (multiple-value-bind (name way) (office-place alone)
                  (if (and name (eq way :path) (not (office-has-value-p name)))
                      ""
                      (odt-template-edits text)))))))))

;;; What the template's styles and pages say

(defun odt-template-tree (parts name)
  "The part NAME of the template PARTS as an XML tree, its names as the standard writes them."
  (let ((text (template-part-text parts name)))
    (and text (xml-standard-names (xml-parse text) *odf-namespaces*))))

(defun odt-style-table (&rest trees)
  "The paragraph, table and list styles in TREES, by family and name (paragraph P1)."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (tree trees table)
      (when tree
        (dolist (style (append (xml-find-all tree "style:style") (xml-find-all tree "text:list-style")))
          (setf (gethash (odf-style-key (or (xml-attribute style "style:family") "list")
                                        (xml-attribute style "style:name"))
                         table)
                style))
        (dolist (style (xml-find-all tree "style:default-style"))
          (setf (gethash (xml-attribute style "style:family") table) style))))))

(defun odt-style-fact (styles name kind attribute)
  "The ATTRIBUTE of the KIND of properties (style:text-properties) that the
paragraph style NAME of STYLES (ODT-STYLE-TABLE) has, of its own, from the
styles it is based on, or from what all paragraphs have; NIL for none."
  (loop repeat 16
        for style = (and name (gethash (odf-style-key "paragraph" name) styles))
        while style
        do (let ((value (xml-attribute (xml-child style kind) attribute)))
             (when value (return-from odt-style-fact value))
             (setf name (xml-attribute style "style:parent-style-name"))))
  (let ((default (gethash "paragraph" styles)))
    (and default (xml-attribute (xml-child default kind) attribute))))

(defun odt-style-master (styles family name)
  "The master page that the style NAME of FAMILY in STYLES begins, or NIL."
  (let ((master (xml-attribute (gethash (odf-style-key family name) styles) "style:master-page-name")))
    (and master (plusp (length master)) master)))

(defun odt-page-begun (tag)
  "The mark of a new page (ODT-BREAK) when the paragraph of the template that TAG
opens begins one, else an empty string: what takes its place begins it too."
  (let* ((name (xml-value tag (odt-tag-name tag 0) "text:style-name"))
         (styles (odt-template-styles *office-document*))
         (master (and styles name (odt-style-master styles "paragraph" name))))
    (cond ((null styles) "")
          (master
           (setf (getf (odt-masters *office-document*) :first) master)
           (odt-break #\F))
          ((equal "page" (and name (odt-style-fact styles name "style:paragraph-properties" "fo:break-before")))
           (odt-break #\P))
          (t ""))))

(defun odt-template-body-master (content styles pages)
  "The master page the note's text stands on in the template whose content.xml
is CONTENT, its styles STYLES, PAGES its master pages: the last one begun up to
{{{body}}}, or the one that follows it where the text does not begin it; the
first when none is begun."
  (let ((body (or (search "{{{body}}}" content) (length content))) (last nil) (at 0))
    (cl-ppcre:do-scans (start end starts ends "<(text:[ph]|table:table)\\s[^>]*?(?:text|table):style-name=\"([^\"]*)\""
                        content nil :end body)
      (let ((master (odt-style-master styles
                                      (if (string= "table:table" content :start2 (aref starts 0) :end2 (aref ends 0))
                                          "table"
                                          "paragraph")
                                      (subseq content (aref starts 1) (aref ends 1)))))
        (when master (setf last master at start))))
    (flet ((page (name) (find name pages :key (lambda (p) (xml-attribute p "style:name")) :test #'equal)))
      (let* ((page (or (page last) (page "Standard") (first pages)))
             (next (page (xml-attribute page "style:next-style-name"))))
        ;; begun by the paragraph the text stands in for: the text's own first page
        (if (and next (search "<text:p" content :start2 (1+ at) :end2 body)) next page)))))

(defun odt-template-page (page tree)
  "The size and margins of the master page PAGE of TREE, a template's
styles.xml, as ODT-PAGE has them; those the template does not say left as they
are."
  (let* ((name (xml-attribute page "style:page-layout-name"))
         (layout (find name (xml-find-all tree "style:page-layout")
                       :key (lambda (l) (xml-attribute l "style:name")) :test #'equal))
         (properties (and layout (xml-child layout "style:page-layout-properties")))
         (all (xml-attribute properties "fo:margin")))
    (loop for (key standard) on (odt-page *office-document*) by #'cddr
          for written = (or (xml-attribute properties (ecase key
                                                        (:width "fo:page-width") (:height "fo:page-height")
                                                        (:top "fo:margin-top") (:bottom "fo:margin-bottom")
                                                        (:left "fo:margin-left") (:right "fo:margin-right")))
                            (and (not (member key '(:width :height))) all))
          append (list key (or (and written (office-length written)) standard)))))

(defun odt-template-start (parts)
  "Make the document being written fit the template PARTS: its page, its text's
size and its font's width, the style of its paragraphs and its lists, and the
names of what Tuatara adds kept apart from the template's."
  (let* ((document *office-document*)
         (content (odt-template-tree parts "content.xml"))
         (tree (odt-template-tree parts "styles.xml"))
         (styles (odt-style-table tree content))
         (pages (and tree (xml-find-all tree "style:master-page")))
         (design (template-design parts))
         (body (and pages (odt-template-body-master (template-part-text parts "content.xml") styles pages))))
    (when content
      (dolist (style (xml-children (first (xml-find-all content "office:automatic-styles"))))
        (when (consp style) (setf (gethash (xml-attribute style "style:name") (odt-foreign document)) t))))
    (setf (odt-template-styles document) styles
          (odt-prefix document) "Tuatara_"
          (odt-design document) (loop for (key value) on design by #'cddr
                                      ;; a list's style only while the template has it
                                      when (or (not (member key '(:bullets :numbers)))
                                               (gethash (odf-style-key "list" value) styles))
                                      append (list key value))
          (odt-media-prefix document) (if (find-if (lambda (part) (uiop:string-prefix-p "Pictures/" (car part))) parts)
                                          "tuatara-image"
                                          "image"))
    (let ((style (getf design :text-style)))
      (when (and style (gethash (odf-style-key "paragraph" style) styles))
        (setf (odt-text-style document) style)))
    (setf (odt-masters document) (list :upright (or (xml-attribute body "style:name") "Standard")
                                       :landscape "Tuatara_Landscape"))
    (when body
      (setf (odt-page document) (odt-template-page body tree))
      (let ((width (office-page-text-width document nil)))
        (when (plusp width) (setf (odt-text-width document) width))))
    (flet ((fact (attribute) (odt-style-fact styles (odt-text-style document) "style:text-properties" attribute)))
      (let ((size (let ((written (fact "fo:font-size"))) (and written (office-length written))))
            (font (let ((name (fact "style:font-name")))
                    (or (fact "fo:font-family")
                        (and name tree
                             (xml-attribute (find name (xml-find-all tree "style:font-face")
                                                  :key (lambda (f) (xml-attribute f "style:name")) :test #'equal)
                                            "svg:font-family"))))))
        ;; in half points; a share of another style's size is none
        (when (and size (<= 80 size 1440)) (setf *office-base-size* (round size 10)))
        (setf *office-character-ratio* (or (and font (font-character-ratio (string-trim "'\"" font))) 3/5))))))

;;; The parts of the document made

(defun odt-bind-namespaces (xml)
  "XML, a part of a template, with every namespace Tuatara writes with bound on
its first element; refused when it binds one of those prefixes to another. What
stands before that element is left out, and it is said to be UTF-8, as it is
written: said to be anything else, its words could be read as tags."
  (let* ((at (or (search "<office:document" xml) (refuse "The template holds a part that is no OpenDocument text's")))
         (end (xml-tag-end xml at))
         (tag (subseq xml at end))
         (added '()))
    (loop for (prefix . uri) in (odt-namespaces)
          for name = (concatenate 'string "xmlns:" prefix)
          for bound = (xml-value (concatenate 'string tag ">") (odt-tag-name xml at) name)
          do (cond ((null bound) (push (format nil " ~a=\"~a\"" name uri) added))
                   ((string/= bound uri)
                    (refuse "The template writes ~a: for ~a, not for what OpenDocument means by it" prefix bound))))
    (format nil "~a~a~{~a~}~a" *xml-declaration* tag (nreverse added) (subseq xml end))))

(defun odt-add-styles (xml holder before styles)
  "XML, a part of a template, with STYLES, XML of styles, at the end of its
element HOLDER, made in front of the element BEFORE when it has none."
  (let ((xml (cl-ppcre:regex-replace (format nil "<~a\\s*/>" holder) xml (format nil "<~a></~:*~a>" holder)))
        (closing (format nil "</~a>" holder)))
    (if (search closing xml)
        (template-merge-into xml closing styles)
        (let ((at (or (search (format nil "<~a" before) xml) (refuse "The template has no ~a" before))))
          (format nil "~a<~a>~a~a~a" (subseq xml 0 at) holder styles closing (subseq xml at))))))

(defun odt-named-element (xml element name)
  "The ELEMENT of XML whose style:name is NAME, as XML, or NIL."
  (loop for (start . end) in (xml-elements xml element)
        when (equal name (xml-value (subseq xml start end) element "style:name"))
          return (subseq xml start end)))

(defun odt-with-attributes (xml element values)
  "XML with VALUES, each (NAME . VALUE), the attributes of its first ELEMENT:
one that is there changed, one that is not added, one whose value is NIL taken
away."
  (let* ((at (car (or (xml-element xml element) (return-from odt-with-attributes xml))))
         (end (+ at 1 (length element)))
         (close (xml-tag-end xml at))
         (rest (subseq xml end close)))
    (loop for (name) in values
          do (setf rest (cl-ppcre:regex-replace-all (format nil "\\s~a\\s*=\\s*(?:\"[^\"]*\"|'[^']*')" name) rest "")))
    (format nil "~a~:{ ~a=\"~a\"~}~a~a" (subseq xml 0 end)
            (loop for (name . value) in values when value collect (list name (xml-escape value)))
            rest (subseq xml close))))

(defun odt-add-landscape (xml)
  "XML, a template's styles.xml filled, with the master page a note's sideways
pages take: the text's own, its headers and footers too, on its paper turned."
  (destructuring-bind (&key upright landscape &allow-other-keys) (odt-masters *office-document*)
    (let* ((master (or (odt-named-element xml "style:master-page" upright) "<style:master-page/>"))
           (layout (odt-named-element xml "style:page-layout"
                                      (xml-value master "style:master-page" "style:page-layout-name")))
           (page (odt-page *office-document*))
           (short (min (getf page :width) (getf page :height)))
           (long (max (getf page :width) (getf page :height)))
           (turned (concatenate 'string landscape "_page")))
      (odt-add-styles
       (odt-add-styles xml "office:automatic-styles" "office:master-styles"
                       (odt-with-attributes
                        (odt-with-attributes (or layout (format nil "<style:page-layout><style:page-layout-properties/>~
</style:page-layout>"))
                                             "style:page-layout" `(("style:name" . ,turned)))
                        "style:page-layout-properties"
                        `(("fo:page-width" . ,(odt-length long)) ("fo:page-height" . ,(odt-length short))
                          ("style:print-orientation" . "landscape"))))
       "office:master-styles" "office:master-styles"
       (odt-with-attributes master "style:master-page"
                            `(("style:name" . ,landscape) ("style:display-name" . nil)
                              ("style:page-layout-name" . ,turned) ("style:next-style-name" . nil)))))))

(defun odt-template-styles-part (xml)
  "XML, a template's styles.xml filled, with the styles Tuatara writes with that
it has none of, and its headings' own numbers left out, for the text has them
already."
  (let* ((xml (xml-replace-elements xml "text:outline-style" (constantly nil)))
         (xml (cl-ppcre:regex-replace-all "<style:style\\s[^>]*style:default-outline-level=\"\\d[^>]*>" xml
                                          (lambda (tag)
                                            (cl-ppcre:regex-replace "\\sstyle:list-style-name=\"[^\"]*\"" tag ""))
                                          :simple-calls t))
         (has (make-hash-table :test 'equal)))
    (cl-ppcre:do-register-groups (name) ("<style:style\\s[^>]*?style:name=\"([^\"]*)\"" xml)
      (setf (gethash name has) t))
    (odt-add-styles xml "office:styles" "office:master-styles"
                    (format nil "~{~a~}~:[~a~;~]"
                            (loop for (name . style) in (odt-named-styles (chosen-fonts))
                                  unless (gethash name has) collect style)
                            (cl-ppcre:scan "<text:notes-configuration\\s[^>]*text:note-class=\"footnote\"" xml)
                            (odt-footnote-configuration)))))

(defun odt-template-text (parts)
  "The words of the template PARTS, its text, headers and footers, together, where its places are."
  (format nil "~{~a~^ ~}" (loop for name in '("content.xml" "styles.xml")
                                for xml = (template-part-text parts name)
                                when xml collect (odt-xml-text xml))))

(defun odt-template-parts (parts body)
  "The parts of an OpenDocument text made from the template PARTS, BODY the
note's text written: its content and styles filled, with the styles they need
added, and its settings and pictures as they are. What says who made the
template is never among them."
  (setf (org-export-refused *org-export*) (template-refused-pictures (odt-template-text parts)))
  (let* ((content (odt-fill-xml (odt-bind-namespaces (template-part-text parts "content.xml"))))
         (at (search *office-body-mark* content))
         (content (if at
                      (concatenate 'string (subseq content 0 at) body
                                   (subseq content (+ at (length *office-body-mark*))))
                      (progn (export-note "The template has no {{{body}}} alone in a paragraph: the text is left out")
                             content)))
         (content (odt-place-breaks content))
         (turned (getf (odt-masters *office-document*) :landscape))
         (styles (odt-fill-xml (odt-bind-namespaces (or (template-part-text parts "styles.xml")
                                                        (odt-part "document-styles" "<office:master-styles/>")))))
         (styles (odt-template-styles-part styles))
         (styles (if (and turned (search (format nil "style:master-page-name=\"~a\"" turned) (odt-made-styles)))
                     (odt-add-landscape styles)
                     styles)))
    (list* (cons "content.xml" (odt-add-styles content "office:automatic-styles" "office:body"
                                               (concatenate 'string (odt-made-styles) (odt-list-styles))))
           ;; a picture in a header has its style there
           (cons "styles.xml" (odt-add-styles styles "office:automatic-styles" "office:master-styles"
                                              (odt-made-styles)))
           (loop for (name . octets) in parts
                 when (or (string= name "settings.xml") (uiop:string-prefix-p "Pictures/" name))
                   collect (cons name octets)))))
