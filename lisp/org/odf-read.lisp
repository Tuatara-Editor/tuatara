;;;; lisp/org/odf-read.lisp --- OpenDocument text, sheets and presentations read as Org text, by Tuatara, safely.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; An OpenDocument file, LibreOffice's own (.odt, .ott; .ods, .ots; .odp,
;;;; .otp), is a zip archive of XML parts: content.xml its text, meta.xml
;;;; what it says of itself, styles.xml its styles and its pages' headers and
;;;; footers. It is read by what all Office files share (office-package.lisp),
;;;; whose limits hold: the archive's (sizes, growth, checks), each part's and
;;;; the XML's (no entity of a DTD, nothing fetched, nesting and elements
;;;; held). What it is comes from what content.xml holds, never from the
;;;; file's name. Nothing in it is run: no formula is worked out, no macro
;;;; run, no link followed, no linked file fetched. One locked with a password
;;;; is said to be so, and not read.
;;;;
;;;; Text is written as a Word document's is: what the file says of itself,
;;;; its headers and footers, then its text, its headings, lists, tables,
;;;; notes, comments and tracked changes (a deletion struck through where it
;;;; was). A spreadsheet as an Excel workbook's sheets are (office-read.lisp),
;;;; its values those last saved, as the file shows them, and its cells'
;;;; comments listed. A presentation as a PowerPoint presentation's slides.

(in-package #:tuatara.defaults)

(defparameter *odf-list-items* '("text:list-item" "text:list-header")
  "The elements of an OpenDocument list that hold an item.")

(defparameter *odf-paragraphs* '("text:p" "text:h")
  "The elements of an OpenDocument file that are a paragraph.")

(defparameter *odf-table-cells* '("table:table-cell" "table:covered-table-cell")
  "The elements of an OpenDocument table's row that stand for a cell.")

(defparameter *odf-row-groups* '("table:table-header-rows" "table:table-rows" "table:table-row-group")
  "The elements of an OpenDocument table that hold rows of it.")

(defparameter *odf-shapes*
  '("draw:frame" "draw:g" "draw:custom-shape" "draw:rect" "draw:ellipse" "draw:circle" "draw:line" "draw:polyline"
    "draw:polygon" "draw:regular-polygon" "draw:path" "draw:connector" "draw:caption" "draw:measure" "dr3d:scene")
  "The elements of an OpenDocument file that are drawn: a frame with a
picture, a text box or an object in it, a shape, which may have words of its
own, and a group of them.")

(defparameter *odf-change-marks* '("text:change-start" "text:change-end" "text:change")
  "The elements of OpenDocument text that say where a tracked change is:
within a paragraph, or between paragraphs.")

(defvar *odf-styles* nil
  "The styles of the OpenDocument file being read, by name: each a plist of
:LOOK (what Org's markup can say of its text, as DOCX-READ-RUN-LOOK's),
:NAME (the name it is shown by), :PARENT, :HIDDEN (a sheet or slide not
shown), :LIST (for a list's style, the levels numbered, each (LEVEL . FIRST),
FIRST the number it begins with).")

(defvar *odf-notes* nil
  "The notes and comments met in the OpenDocument text being read, each
\(LABEL . TEXT), latest first.")

(define-record (odf-change (:copier nil))
  "A tracked change of the OpenDocument text being read."
  (kind nil :documentation "What ODF-CHANGE did: :INSERTED, :DELETED, :FORMAT or words that say it.")
  (moved nil :documentation "True when what ODF-CHANGE put in or took out was moved.")
  (author nil :documentation "Who made ODF-CHANGE, or NIL.")
  (date nil :documentation "When ODF-CHANGE was made, as the file writes it, or NIL.")
  (remark nil :documentation "What the maker of ODF-CHANGE wrote of it, or NIL.")
  (text "" :documentation "The words ODF-CHANGE deleted, as OFFICE-CHANGED-TEXT takes them.")
  (around '() :documentation "The changes of others ODF-CHANGE was made to, such as the words one put in and another
deleted: each an ODF-CHANGE.")
  (into nil :documentation "The *ODF-INSERTED* the words ODF-CHANGE inserted are in; NIL until they are met.")
  (from nil :documentation "Where the words ODF-CHANGE inserted begin; NIL until they are met.")
  (to nil :documentation "Where the words ODF-CHANGE inserted end; NIL while it is open."))

(define-record (odf-changes (:copier nil))
  "The tracked changes of the OpenDocument text being read."
  (listed '()
          :documentation "The tracked changes of the OpenDocument text being read, each an ODF-CHANGE, in its order.")
  (ids (make-hash-table :test 'equal)
       :documentation "The tracked changes of the OpenDocument text being read by id, the first of each.")
  (of-headers (make-hash-table)
              :documentation "Those of each header and footer of the OpenDocument text being read, a table by id.")
  (undescribed '()
               :documentation "Those of the OpenDocument text being read told by their marks alone, the last first."))

(defvar *odf-changes* (make-odf-changes)
  "The tracked changes of the OpenDocument text being read, an ODF-CHANGES.")

(defvar *odf-header-changes* nil
  "While a header or footer of an OpenDocument text is read, its own tracked changes, a table by id.")

(defvar *odf-open-changes* '()
  "The tracked changes of *ODF-CHANGES* the text being read is within, the
latest begun first, that one always open; one before it may have ended.")

(defvar *odf-inserted* nil
  "While an OpenDocument text is read, the text written within its tracked
insertions, in order, an adjustable string made when the first is met: each
insertion's text the stretch of it from its change's :FROM to its :TO, as much of
it as is shown (ODF-CHANGE-WORDS). A note and a header have one of their own.")

(defvar *odf-note-numbers* nil
  "While an OpenDocument text is read, how many footnotes, endnotes and
comments it has had so far, a plist of :FOOTNOTE, :ENDNOTE and :COMMENT.")

(defvar *odf-list-counts* nil
  "While an OpenDocument text is read, how far its lists were numbered, for
those that go on from one before: a table of each list's counts (a vector, by
level) by its id, and under :LAST those of the last list.")

;;; Styles

(defparameter *odf-namespaces*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (name . prefix) in '(("office" . "office") ("style" . "style") ("text" . "text") ("table" . "table")
                                   ("drawing" . "draw") ("xsl-fo-compatible" . "fo") ("meta" . "meta")
                                   ("datastyle" . "number") ("presentation" . "presentation")
                                   ("svg-compatible" . "svg") ("chart" . "chart") ("dr3d" . "dr3d")
                                   ("form" . "form") ("script" . "script") ("manifest" . "manifest")
                                   ("animation" . "anim") ("smil-compatible" . "smil") ("config" . "config"))
          do (setf (gethash (format nil "urn:oasis:names:tc:opendocument:xmlns:~a:1.0" name) table) prefix))
    (setf (gethash "http://www.w3.org/1999/xlink" table) "xlink"
          (gethash "http://purl.org/dc/elements/1.1/" table) "dc")
    table)
  "The prefix the OpenDocument standard writes each of its namespaces with, by
the namespace's name: the names the reader looks for are written so
\(XML-STANDARD-NAMES).")

(defun odf-style-key (family name)
  "What the style NAME of FAMILY (paragraph, text, table, list for a list
style) is kept under in a table of styles: two families may have one name."
  (concatenate 'string family " " name))

(defun odf-read-styles (&optional (parts '("styles.xml" "content.xml")))
  "The styles of the OpenDocument file being read (*ODF-STYLES*), from PARTS,
each over those before it, by family and name (ODF-STYLE-KEY): the look of
their text, the name each is shown by, whether a sheet's or slide's style hides
it, and a list style's numbered levels."
  (let ((styles (make-hash-table :test 'equal)))
    (dolist (part parts)
      (let ((tree (office-reading-part part)))
        (dolist (style (and tree (append (xml-find-all tree "style:style") (xml-find-all tree "text:list-style"))))
          (let ((text (xml-child style "style:text-properties"))
                (look '())
                (unset '()))
            (when text
              (flet ((on (name)
                       (let ((v (xml-attribute text name)))
                         (and v (not (member v '("none" "normal") :test #'string=)) v))))
                (let ((weight (on "fo:font-weight")))
                  (when (and weight (or (string= weight "bold") (>= (or (foreign-whole-number weight) 0) 600)))
                    (push :bold look)))
                (when (on "fo:font-style") (push :italic look))
                (when (on "style:text-underline-style") (push :underline look))
                (when (on "style:text-line-through-style") (push :strike look))
                (when (equal (xml-attribute text "text:display") "none") (push :hidden look))
                (let ((position (on "style:text-position")))
                  (cond ((null position))
                        ((or (uiop:string-prefix-p "super" position) (cl-ppcre:scan "^[1-9]" position))
                         (push :superscript look))
                        ((or (uiop:string-prefix-p "sub" position) (uiop:string-prefix-p "-" position))
                         (push :subscript look))))
                ;; what the style says is off, which a style it is based on may have on
                (loop for (name key) in '(("fo:font-weight" :bold) ("fo:font-style" :italic)
                                          ("style:text-underline-style" :underline)
                                          ("style:text-line-through-style" :strike) ("text:display" :hidden))
                      when (and (xml-attribute text name) (not (member key look))) do (push key unset))
                (when (and (xml-attribute text "style:text-position")
                           (not (member :superscript look)) (not (member :subscript look)))
                  (setf unset (list* :superscript :subscript unset)))))
            (setf (gethash (odf-style-key (or (xml-attribute style "style:family") "list")
                                          (xml-attribute style "style:name"))
                           styles)
                  (list :look look :unset unset
                        :name (or (xml-attribute style "style:display-name") (xml-attribute style "style:name"))
                        :parent (xml-attribute style "style:parent-style-name")
                        :hidden (some (lambda (p)
                                        (and (consp p)
                                             (or (equal (xml-attribute p "table:display") "false")
                                                 (equal (xml-attribute p "presentation:visibility") "hidden"))))
                                      (xml-children style))
                        :list (loop for level in (xml-children style)
                                    when (equal (xml-name level) "text:list-level-style-number")
                                    collect (cons (foreign-whole-number (xml-attribute level "text:level"))
                                                  (or (xml-number level "text:start-value") 1)))))))))
    styles))

(defun odf-style (family name key &optional (depth 0))
  "What the style NAME of FAMILY in the file being read says of KEY
\(ODF-READ-STYLES), from the style it is based on when it says nothing itself."
  (let ((style (and name (< depth 8) (gethash (odf-style-key family name) *odf-styles*))))
    (and style (or (getf style key) (odf-style family (getf style :parent) key (1+ depth))))))

(defun odf-style-look (family name &optional (depth 0))
  "The look of text in the style NAME of FAMILY (paragraph or text), a list of
:BOLD :ITALIC and the like: that of the style it is based on, but for what the
style itself turns off, and what it turns on."
  (let ((style (and name (< depth 8) (gethash (odf-style-key family name) *odf-styles*))))
    (and style (union (getf style :look)
                      (set-difference (odf-style-look family (getf style :parent) (1+ depth))
                                      (getf style :unset))))))

(defun odf-style-named-p (name shown)
  "True when the paragraph style NAME, or one it is based on, is shown by the name SHOWN (Title)."
  (loop repeat 8
        while name
        thereis (let ((style (gethash (odf-style-key "paragraph" name) *odf-styles*)))
                  (prog1 (string-equal (or (getf style :name) name) shown)
                    (setf name (getf style :parent))))))

;;; Text within a paragraph

(defun odf-write-spaces (element out)
  "Write to OUT the spaces ELEMENT, a text:s of the file being read, stands
for: as many as it says, from 1 to 1000, taken from the room left for the
note (OFFICE-SPEND)."
  (let ((count (max 1 (min 1000 (or (xml-number element "text:c") 1)))))
    (office-spend count)
    (loop repeat count do (write-char #\Space out))))

(defun odf-plain-text (node &key changed)
  "The text within NODE, a paragraph or what holds paragraphs, on one line:
its spaces as the file means them; notes, comments, who made a change or
comment and when, and what is not text left out. With CHANGED, as
OFFICE-CHANGED-TEXT takes it: the ends of paragraphs, line breaks and tabs as they
are, a note's words and a picture in brackets."
  (let ((paragraphs 0))
    (with-output-to-string (s)
      (labels ((walk (n)
                 (cond ((stringp n) (write-string (cl-ppcre:regex-replace-all "\\s+" n " ") s))
                       (t (let ((name (xml-name n)))
                            (cond ((string= name "text:s")
                                   (odf-write-spaces n s))
                                  ((member name '("text:tab" "text:line-break") :test #'string=)
                                   (write-char (cond ((not changed) #\Space) ((string= name "text:tab") #\Tab)
                                                     (t #\Newline))
                                               s))
                                  ((and changed (string= name "text:note"))
                                   (format s "[footnote: ~a]" (odf-plain-text (or (xml-child n "text:note-body") n))))
                                  ((and changed (string= name "office:annotation"))
                                   (format s "[comment: ~a]" (odf-plain-text n)))
                                  ((member name
                                           '("text:note" "office:annotation" "text:tracked-changes" "office:change-info"
                                             "dc:creator" "dc:date" "svg:title" "svg:desc")
                                           :test #'string=))
                                  ((and changed (member name *odf-shapes* :test #'string=))
                                   (let ((words (format nil "~{~a~^ ~}" (mapcar #'odf-plain-text (xml-children n)))))
                                     (write-string (if (string= "" (string-trim " " words)) (odf-shape-name n) words)
                                                   s)))
                                  ((member name '("text:p" "text:h") :test #'string=)
                                   (if changed
                                       (when (> (incf paragraphs) 1) (write-char #\Page s))
                                       (when (plusp (file-position s)) (write-char #\Space s)))
                                   (mapc #'walk (xml-children n)))
                                  (t (mapc #'walk (xml-children n)))))))))
        (if (stringp node) (walk node) (mapc #'walk (xml-children node)))))))

(defun odf-shape-name (shape)
  "What stands in the list of tracked changes for SHAPE, a frame or a shape of an OpenDocument text with no words."
  (cond ((xml-find-all shape "draw:image") "[picture]")
        ((or (xml-find-all shape "draw:object") (xml-find-all shape "draw:object-ole")) "[an embedded object]")
        (t "[a drawing]")))

(defun odf-paragraph-words (paragraph)
  "The text of PARAGRAPH, a paragraph or heading of the file being read, as Org
text (ODF-READ-INLINE), the blanks around it left out; [hidden: ...] when its
style hides it. A tracked insertion going on past its end has that end in its words."
  (let ((words (string-trim '(#\Space #\Tab)
                            (let ((*org-words-before* (list "")))
                              (with-output-to-string (s) (odf-read-inline paragraph s))))))
    (odf-note-inserted #.(string #\Page))
    (office-marked-text words (and (member :hidden (odf-style-look "paragraph"
                                                                   (xml-attribute paragraph "text:style-name")))
                                   '(:hidden)))))

(defun odf-hidden-section-p (element)
  "True when ELEMENT of an OpenDocument text is a section it does not show, or shows on a condition."
  (and (equal (xml-name element) "text:section")
       (member (xml-attribute element "text:display") '("none" "condition") :test #'equal)))

(defun odf-hidden-section-marks (section)
  "What the note says before and after the words of SECTION, one hidden
\(ODF-HIDDEN-SECTION-P), its name in both, as a list of two."
  (let ((name (office-line (or (xml-attribute section "text:name") "")))
        (condition (xml-attribute section "text:condition")))
    ;; its name is written twice
    (office-spend (length name))
    (list (format nil "[hidden section ~a~:[~;, shown when ~a~]:]" name
                  (equal (xml-attribute section "text:display") "condition") (office-line (or condition "")))
          (format nil "[end of hidden section ~a]" name))))

(defun odf-line-words (holder)
  "The words of HOLDER (a table's cell, a text box, a shape, a footnote) on one
line as Org text: its paragraphs, those of its lists and of what is within it,
its shapes (ODF-FRAME-WORDS), and its notes, comments and tracked changes
marked as they are in a paragraph. No more than *OFFICE-VALUE-LENGTH-LIMIT*
characters."
  (let ((pieces '()))
    (labels ((walk (node)
               (dolist (child (xml-children node))
                 (let ((name (xml-name child)))
                   (cond ((null name))
                         ((member name '("text:p" "text:h") :test #'string=) (add (odf-paragraph-words child)))
                         ((or (member name *odf-change-marks* :test #'string=)
                              (member name *odf-shapes* :test #'string=))
                          (add (with-output-to-string (s) (odf-read-inline-element child name s))))
                         ((member name '("svg:title" "svg:desc") :test #'string=))
                         ((odf-hidden-section-p child)
                          (destructuring-bind (before after) (odf-hidden-section-marks child)
                            (add before)
                            (walk child)
                            (add after)))
                         (t (walk child))))))
             (add (words)
               (when (plusp (length words)) (push words pieces))))
      (walk holder))
    (tuatara.display:shorten-string (org-safe-line (format nil "~{~a~^ ~}" (nreverse pieces)) :escaped t)
                                    *office-value-length-limit*)))

(defun odf-described (shape)
  "The title of SHAPE, a frame or a shape of an OpenDocument file, and the words that describe it; NIL for none."
  (office-described (loop for name in '("svg:title" "svg:desc")
                          for element = (xml-child shape name)
                          when element collect (xml-all-text element))))

(defun odf-drawn-words (frame)
  "What FRAME, a frame or a shape of the file being read, shows besides words:
[picture FILE: DESCRIPTION], [an embedded object: ITS PART] or [a drawing:
DESCRIPTION], its name where it has no description."
  (let* ((image (xml-child frame "draw:image"))
         (object (or (xml-child frame "draw:object-ole") (xml-child frame "draw:object")))
         (alt (or (odf-described frame) (office-described (list (xml-attribute frame "draw:name"))))))
    (cond (image (let ((part (xml-attribute image "xlink:href")))
                   (or (office-saved-picture part) (office-picture-words part alt))))
          (object (let ((href (xml-attribute object "xlink:href")))
                    (format nil "[an embedded object~@[: ~a~]]" (and href (plusp (length href)) (office-line href)))))
          (t (office-drawing-words alt)))))

(defun odf-frame-words (frame)
  "What FRAME, a frame or a shape (*ODF-SHAPES*) of a text, shows, in brackets:
the words in its text box or written on the shape itself as [text box: WORDS],
a picture or an object, or that it is a drawing (ODF-DRAWN-WORDS); of a group,
what describes it and what each shape in it shows, in order. The words take room
in the note (OFFICE-SPEND)."
  (if (string= (xml-name frame) "draw:g")
      (let ((pieces '()))
        ;; those of a group within it among them, so that no words are copied for each group around them
        (labels ((walk (group)
                   (let ((described (and (not *office-read-writing*) (odf-described group))))
                     (when described (push (office-drawing-words described) pieces)))
                   (dolist (child (xml-children group))
                     (dolist (shape (xml-outermost child *odf-shapes*))
                       (if (string= (xml-name shape) "draw:g")
                           (walk shape)
                           (push (odf-frame-words shape) pieces))))))
          (walk frame))
        (format nil "~{~a~^ ~}" (nreverse pieces)))
      (let* ((words (odf-line-words frame))
             (box (and (plusp (length words)) (format nil (if *office-read-writing* "~a" "[text box: ~a]") words)))
             (drawn (and (or (null box) (and (odf-described frame) (not *office-read-writing*))
                             (xml-child frame "draw:image") (xml-child frame "draw:object")
                             (xml-child frame "draw:object-ole"))
                         (odf-drawn-words frame))))
        (office-spend (length words))
        (format nil "~{~a~^ ~}" (remove nil (list drawn box))))))

(defun odf-comment (annotation)
  "The comment ANNOTATION (office:annotation) of the file being read, as a list
of who wrote it and when (each NIL when it does not say) and its words, on
one line."
  (flet ((of (name) (let ((e (xml-child annotation name))) (and e (xml-all-text e)))))
    (list (of "dc:creator") (of "dc:date")
          (format nil "~{~a~^ ~}" (mapcar (lambda (p) (string-trim " " (odf-plain-text p)))
                                          (xml-outermost annotation *odf-paragraphs*))))))

(defun odf-write-condition (element control out)
  "Write to OUT what CONTROL, a format control, makes of the condition of
ELEMENT (a conditional text or a field hiding its paragraph) and the words it
shows when the condition holds and when it does not, each as a value of the
note shows it."
  (format out control
          (office-line (or (xml-attribute element "text:condition") ""))
          (office-line (or (xml-attribute element "text:string-value-if-true") ""))
          (office-line (or (xml-attribute element "text:string-value-if-false") ""))))

(defun odf-note-inserted (words)
  "Add WORDS, just read, to *ODF-INSERTED* when they are within a tracked
insertion: only while one still open shows more of its text
\(*OFFICE-VALUE-LENGTH-LIMIT*). The one begun last has the most still to show, so it
alone is looked at."
  (when (and *odf-open-changes*
             (< (- (fill-pointer *odf-inserted*) (odf-change-from (first *odf-open-changes*)))
                *office-value-length-limit*))
    (loop for c across words do (vector-push-extend c *odf-inserted*))))

(defun odf-change-with-id (id)
  "The tracked change of ID, an ODF-CHANGE: one of the header being read before another of the text, or NIL."
  (or (and *odf-header-changes* (gethash id *odf-header-changes*)) (gethash id (odf-changes-ids *odf-changes*))))

(defun odf-note-undescribed-change (id)
  "A tracked change of ID, an ODF-CHANGE, listed for a mark in the text being read
whose change the file does not describe; NIL for a mark with no ID."
  (when id
    (let ((change (make-odf-change :kind "A change marked in the text and not described")))
      (push change (odf-changes-undescribed *odf-changes*))
      (setf (gethash id (or *odf-header-changes* (odf-changes-ids *odf-changes*))) change))))

(defun odf-change-mark (mark name out)
  "Take in MARK, named NAME, one of *ODF-CHANGE-MARKS* of the text being read:
the start or the end of a tracked insertion, or the place of a deletion, whose
text is written to OUT struck through."
  (let ((change (odf-change-with-id (xml-attribute mark "text:change-id"))))
    (when (and (null change) (string/= name "text:change-end"))
      (setf change (odf-note-undescribed-change (xml-attribute mark "text:change-id"))))
    (cond ((null change))
          ((string= name "text:change-start")
           ;; the words between its marks when they were met before stand first
           (when (odf-change-to change)
             (let ((words (odf-change-words change)))
               (when (< (length words) *office-value-length-limit*)
                 (setf (odf-change-text change) (format nil "~@[~a ... ~]" words)))))
           (unless *odf-inserted*
             (setf *odf-inserted* (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
           (setf (odf-change-into change) *odf-inserted*
                 (odf-change-from change) (fill-pointer *odf-inserted*) (odf-change-to change) nil)
           (push change *odf-open-changes*))
          ((string= name "text:change-end")
           (when (and (odf-change-from change) (null (odf-change-to change)))
             (setf (odf-change-to change) (fill-pointer (odf-change-into change)))
             ;; those ended go once nothing begun after them is open, so that each is looked at once
             (loop while (and *odf-open-changes* (odf-change-to (first *odf-open-changes*)))
                   do (pop *odf-open-changes*))))
          ((eq (odf-change-kind change) :deleted)
           (let ((text (string-trim *blank-characters* (substitute #\Space #\Page (odf-change-text change)))))
             (when (string/= text "")
               (write-string (office-marked-text (org-escaped-next-words text) '(:strike)) out)))))))

(defun odf-change-words (change)
  "The words of CHANGE, a tracked change of the text read, as the list of changes
shows them (OFFICE-CHANGED-TEXT): a deletion's, or as much of an insertion's as a
value shows (*OFFICE-VALUE-LENGTH-LIMIT*); NIL for none."
  (let ((from (odf-change-from change)))
    (office-changed-text (if from
                             (concatenate 'string
                                          (odf-change-text change)
                                          (subseq (odf-change-into change) from
                                                  (min (or (odf-change-to change)
                                                           (fill-pointer (odf-change-into change)))
                                                       (+ from *office-value-length-limit*))))
                             (odf-change-text change)))))

(defun odf-read-inline (node out)
  "Write the text, spans, links, notes and comments of NODE (a paragraph or
heading, or what it holds) to OUT as Org text. Neighbouring pieces of one look
are marked as one."
  (let ((runs (make-marked-runs out)))
    (dolist (child (xml-children node))
      (cond ((stringp child)
             (let ((words (cl-ppcre:regex-replace-all "\\s+" child " ")))
               (marked-run runs (org-escaped-next-words words) '())
               (odf-note-inserted words)))
            ((string= (xml-name child) "text:span")
             (let ((look (odf-style-look "text" (xml-attribute child "text:style-name"))))
               (marked-run runs (with-words-of-look (look)
                                  (with-output-to-string (s) (odf-read-inline child s)))
                           look)))
            (t (marked-runs-end runs)
               (odf-read-inline-element child (xml-name child) out))))
    (marked-runs-end runs)))

(defun odf-read-inline-element (child name out)
  "Write the element CHILD of a paragraph, named NAME and neither text nor a
span, to OUT as ODF-READ-INLINE does."
  (cond
    ((string= name "text:s")
     (let ((spaces (with-output-to-string (s) (odf-write-spaces child s))))
       (write-string spaces out)
       (odf-note-inserted spaces)))
    ((string= name "text:tab") (write-char #\Tab out) (odf-note-inserted #.(string #\Tab)))
    ((string= name "text:line-break") (format out "\\\\~%") (odf-note-inserted #.(string #\Newline)))
    ((string= name "text:a")
     (let ((words (with-output-to-string (s) (odf-read-inline child s)))
           (target (xml-attribute child "xlink:href")))
       (if (and target (plusp (length words)) (not (uiop:string-prefix-p "#" target)))
           (write-string (org-safe-link (office-value target) words) out)
           (write-string words out))))
    ((string= name "text:note")
     ;; footnotes 1, 2...; endnotes e1, e2...; comments c1, c2...
     (let ((label (if (equal (xml-attribute child "text:note-class") "endnote")
                      (format nil "e~d" (incf (getf *odf-note-numbers* :endnote 0)))
                      (format nil "~d" (incf (getf *odf-note-numbers* :footnote 0)))))
           ;; a tracked insertion the note is in is listed by the words of its own paragraphs
           (words (let ((*odf-open-changes* '()) (*odf-inserted* nil))
                    (odf-line-words (or (xml-child child "text:note-body") child)))))
       (office-spend (length words))
       (push (cons label words) *odf-notes*)
       (odf-note-inserted "[footnote]")
       (write-string (org-own-next-words (format nil "[fn:~a]" label)) out)))
    ((string= name "office:annotation")
     (let ((label (format nil "c~d" (incf (getf *odf-note-numbers* :comment 0)))))
       (destructuring-bind (author date words) (odf-comment child)
         (push (cons label (format nil "Comment by ~a~@[, ~a~]: ~a"
                                   (office-line (or author "someone"))
                                   (and date (office-line date))
                                   (office-line words)))
               *odf-notes*))
       (odf-note-inserted "[comment]")
       (write-string (org-own-next-words (format nil "[fn:~a]" label)) out)))
    ((member name *odf-change-marks* :test #'string=) (odf-change-mark child name out))
    ((string= name "text:ruby-text") (format out "(~a)" (with-output-to-string (s) (odf-read-inline child s))))
    ((string= name "text:hidden-text")
     (write-string (org-own-next-words
                    (format nil "[hidden: ~a]" (office-line (or (xml-attribute child "text:string-value") ""))))
                   out))
    ((string= name "text:conditional-text")
     (odf-read-inline child out)
     (odf-write-condition child " [conditional text, when ~a: ~a; else: ~a]" out))
    ((string= name "text:hidden-paragraph")
     (odf-write-condition child "[this paragraph hidden when ~a]" out))
    ((member name *odf-shapes* :test #'string=)
     (let ((before (if *odf-open-changes* (fill-pointer *odf-inserted*) 0)))
       (write-string (odf-frame-words child) out)
       (when (and *odf-open-changes*
                  (string= "" (string-trim *blank-characters* (subseq *odf-inserted* before))))
         (setf (fill-pointer *odf-inserted*) before)
         (odf-note-inserted (odf-shape-name child)))))
    ((member name
             '("text:bookmark"
               "text:bookmark-start"
               "text:bookmark-end"
               "text:soft-page-break"
               "text:reference-mark"
               "text:reference-mark-start" "text:reference-mark-end" "office:annotation-end"
               "text:alphabetical-index-mark"
               "text:toc-mark" "text:user-index-mark")
             :test #'string=))
    (t (odf-read-inline child out))))

;;; Blocks

(defun odf-list-counts (list style)
  "How far each level is numbered before the first item of LIST, an outermost
list of the text being read of the style STYLE, a vector of numbers by level:
0 for each, or where the list it goes on from stopped (text:continue-list,
text:continue-numbering), T then as a second value."
  (let* ((id (xml-attribute list "text:continue-list"))
         (before (or (and id (gethash id *odf-list-counts*))
                     (let ((last (gethash :last *odf-list-counts*)))
                       (and (equal (xml-attribute list "text:continue-numbering") "true")
                            (equal (car last) style)
                            (cdr last))))))
    (values (if before (copy-seq before) (make-array 9 :initial-element 0)) (and before t))))

(defun odf-read-list (list out level style counts continued)
  "Write the list LIST to OUT as an Org list at LEVEL (0 the outermost), its
items numbered when its style (STYLE when it names none) numbers that level,
from the number the style or an item says. COUNTS, a vector, holds the number
last given at each level; with CONTINUED the numbers go on from it. A list's
header is no item of it, and has no number."
  (let* ((style (or (xml-attribute list "text:style-name") style))
         (first-number (cdr (assoc (1+ level) (odf-style "list" style :list))))
         (continued (or continued (equal (xml-attribute list "text:continue-numbering") "true"))))
    (unless continued (setf (aref counts level) (1- (or first-number 1))))
    (dolist (item (xml-children list))
      (when (member (xml-name item) *odf-list-items* :test #'equal)
        (let ((first t)
              (numbered (and first-number (string= (xml-name item) "text:list-item")))
              (start (xml-number item "text:start-value")))
          (when start (setf (aref counts level) (1- start)))
          (dolist (part (xml-children item))
            (let ((name (xml-name part)))
              (cond ((member name '("text:p" "text:h") :test #'equal)
                     (let ((text (org-guarded-lines (odf-paragraph-words part))))
                       (office-spend (length text))
                       (format out "~a~a ~a~%" (spaces (* 2 level))
                               (cond ((not first) " ")
                                     (numbered (format nil "~d." (incf (aref counts level))))
                                     (t "-"))
                               (org-safe-line text :escaped t))
                       (setf first nil)))
                    ((equal name "text:list")
                     ;; a list going on from one before may open with an item that only holds its sub-list
                     (odf-read-list part out (min 8 (1+ level)) style counts (and continued first)))
                    ((equal name "table:table") (terpri out) (odf-read-table part out #'odf-line-words))))))
        (setf continued nil)))))

(defun odf-table-rows (table)
  "The rows of TABLE, a table of the file being read, each a list of its
cells' elements in order, a row or cell repeated given as often as it is,
within reason, and no more than *SHEET-MOST-COLUMNS* cells to a row; each cell
taken from the room left for the note (OFFICE-SPEND) before it is given, an
empty one too, and so each row; header rows and groups of rows taken in."
  (let ((rows '()))
    (labels ((repeats (element attribute)
               (max 1 (min 64 (or (xml-number element attribute) 1))))
             (row-cells (row)
               (let ((cells '()) (left *sheet-most-columns*))
                 (dolist (cell (xml-children row) (nreverse cells))
                   (when (and (plusp left) (member (xml-name cell) *odf-table-cells* :test #'equal))
                     (let ((repeat (min left (repeats cell "table:number-columns-repeated"))))
                       (office-spend repeat)
                       (decf left repeat)
                       (dotimes (i repeat) (push cell cells)))))))
             (walk (node)
               (dolist (child (xml-children node))
                 (let ((name (xml-name child)))
                   (cond ((equal name "table:table-row")
                          (let ((cells (row-cells child)))
                            ;; a row repeated is the same cells again, each taking room as before, and
                            ;; every row takes some itself, one of no cells too
                            (dotimes (i (repeats child "table:number-rows-repeated"))
                              (office-spend (if (zerop i) 1 (1+ (length cells))))
                              (push cells rows))))
                         ((member name *odf-row-groups* :test #'equal)
                          (walk child)))))))
      (walk table))
    (nreverse rows)))

(defun odf-read-table (table out cell-words)
  "Write TABLE, a table of OpenDocument text or a slide, to OUT as an Org
table, a rule under its first row, what is in each cell as CELL-WORDS, a
function of the cell, gives it, on one line of Org text (ODF-LINE-WORDS); a
cell joined over others written with those after it, so that the columns line
up, the words of such a one as hidden."
  (let* ((texts (make-hash-table :test 'eq))
         (rows (loop for row in (odf-table-rows table)
                     collect (loop for cell in row
                                   collect
                                   ;; a cell repeated is read once
                                   (let ((text (or (gethash cell texts)
                                                   (setf (gethash cell texts)
                                                         ;; one another is joined over does not show its words
                                                         (office-marked-text
                                                          (funcall cell-words cell)
                                                          (and (equal (xml-name cell) "table:covered-table-cell")
                                                               '(:hidden)))))))
                                     (office-spend (length text))
                                     text)))))
    ;; rows of empty cells at the end, as a table's last rows repeated often are, left out
    (setf rows (reverse (member-if-not (lambda (row) (every (lambda (c) (zerop (length c))) row)) (reverse rows))))
    (when rows (org-write-table-rows rows out))))

(defun odf-read-block (node out)
  "Write the headings, paragraphs, lists, tables and sections of NODE (the
text, a section, a cell, a header) to OUT as Org text."
  (dolist (child (xml-children node))
    (when (consp child)
      (let ((name (xml-name child)))
        (cond
          ((string= name "text:h")
           (let ((level (max 1 (min 8 (or (xml-number child "text:outline-level") 1))))
                 (text (odf-paragraph-words child)))
             (office-spend (length text))
             (format out "~a ~a~%~%" (make-string level :initial-element #\*)
                     (org-heading-words (org-safe-line text :escaped t)))))
          ((string= name "text:p")
           (let* ((style (xml-attribute child "text:style-name"))
                  (text (odf-paragraph-words child)))
             (office-spend (length text))
             (cond ((zerop (length text)))
                   ((and (odf-style-named-p style "Title") (not *office-read-writing*))
                    (format out "#+title: ~a~%~%" (org-safe-line text :escaped t)))
                   (t (format out "~a~%~%" (org-guarded-lines text))))))
          ((string= name "text:list")
           (let ((style (xml-attribute child "text:style-name")) (id (xml-attribute child "xml:id")))
             (multiple-value-bind (counts continued) (odf-list-counts child style)
               (odf-read-list child out 0 nil counts continued)
               (setf (gethash :last *odf-list-counts*) (cons style counts))
               (when id (setf (gethash id *odf-list-counts*) counts))))
           (terpri out))
          ((string= name "table:table") (odf-read-table child out #'odf-line-words))
          ((odf-hidden-section-p child)
           (destructuring-bind (before after) (odf-hidden-section-marks child)
             (format out "~a~%~%" before)
             (odf-read-block child out)
             (format out "~a~%~%" after)))
          ;; a tracked change of whole paragraphs or tables is marked between them
          ((or (member name *odf-shapes* :test #'string=) (member name *odf-change-marks* :test #'string=))
           (let ((text (with-output-to-string (s) (odf-read-inline-element child name s))))
             (office-spend (length text))
             (when (plusp (length text)) (format out "~a~%~%" text))))
          ((member name
                   '("text:tracked-changes"
                     "text:variable-decls"
                     "text:sequence-decls"
                     "text:user-field-decls"
                     "office:forms"
                     "table:named-expressions" "text:table-of-content-source" "text:alphabetical-index-source"
                     "text:illustration-index-source" "text:table-index-source" "text:object-index-source"
                     "text:user-index-source" "text:bibliography-source" "text:index-title-template")
                   :test #'string=))
          (t (odf-read-block child out)))))))

(defun odf-change-info-remark (info)
  "What the maker of a tracked change wrote of it, INFO its office:change-info or NIL; NIL for nothing."
  (let ((words (format nil "~{~a~^ ~}" (mapcar #'odf-plain-text (and info (xml-local-children info "p"))))))
    (and (string/= words "") words)))

(defun odf-read-change (change)
  "The ODF-CHANGE of CHANGE, an element that says a tracked change of an
OpenDocument text: text:insertion, text:deletion, with its words as they are, as
much of them as a value shows (OFFICE-VALUE), none once the note has no room left,
text:format-change, or another, told of by its name where there are no words for it."
  (let ((info (xml-child change "office:change-info")) (name (xml-name change)))
    (flet ((said (name) (let ((node (and info (xml-child info name)))) (and node (xml-all-text node)))))
      (make-odf-change :kind (cond ((string= name "text:insertion") :inserted) ((string= name "text:deletion") :deleted)
                                   ((string= name "text:format-change") :format)
                                   ;; LibreOffice's word for one to a paragraph's look
                                   ((string= name "text:UnknownChange") "A change of looks")
                                   (t (format nil "Another change (~a)" name)))
                       :moved (and info (xml-local-children info "move-id") t)
                       :author (said "dc:creator") :date (said "dc:date")
                       :remark (odf-change-info-remark info)
                       :text (if (string= name "text:deletion")
                                 (handler-case (office-value (odf-plain-text change :changed t))
                                   (office-note-full () ""))
                                 "")))))

(defparameter *odf-header-names*
  '(("style:header" . "Header") ("style:footer" . "Footer")
    ("style:header-left" . "Header, left pages") ("style:footer-left" . "Footer, left pages")
    ("style:header-first" . "Header, first page") ("style:footer-first" . "Footer, first page"))
  "The headers and footers of a page style of an OpenDocument file, each with what the note calls it.")

(defun odf-headers (tree)
  "The headers and footers of TREE, the styles of an OpenDocument file or NIL,
each a list of its element, the page style that has it and what the note calls it."
  (loop for page in (and tree (xml-find-all tree "style:master-page"))
        append (loop for part in (xml-children page)
                     for name = (cdr (assoc (xml-name part) *odf-header-names* :test #'equal))
                     when name collect (list part page name))))

(defun odf-read-changes ()
  "The tracked changes of the OpenDocument text being read, in its text and in its
headers and footers, as ODF-CHANGES has them: every element of its
text:tracked-changes is one, however little it says; one to what another had
changed holds that one too."
  (let ((changes (make-odf-changes)) (seen (make-hash-table)))
    (labels ((elements (node) (remove-if-not #'consp (xml-children node)))
             (take (region ids)
               (unless (gethash region seen)
                 (setf (gethash region seen) t)
                 (let* ((id (or (xml-attribute region "text:id") (xml-attribute region "xml:id")))
                        (made (mapcar #'odf-read-change
                                      (or (and (equal (xml-name region) "text:changed-region") (elements region))
                                          (list region))))
                        (first (first made)))
                   (setf (odf-change-around first) (rest made))
                   (push first (odf-changes-listed changes))
                   (when id
                     (dolist (table (list ids (odf-changes-ids changes)))
                       (when (and table (not (gethash id table))) (setf (gethash id table) first)))))))
             (take-all (node ids)
               (dolist (held (xml-find-all node "text:tracked-changes"))
                 (dolist (region (elements held)) (take region ids)))
               (dolist (region (xml-find-all node "text:changed-region")) (take region ids))))
      (let ((content (office-reading-part "content.xml")) (styles (office-reading-part "styles.xml")))
        (when content (take-all content nil))
        (loop for (header) in (odf-headers styles)
              for ids = (make-hash-table :test 'equal)
              do (take-all header ids)
                 (setf (gethash header (odf-changes-of-headers changes)) ids))
        (when styles (take-all styles nil))))
    (setf (odf-changes-listed changes) (nreverse (odf-changes-listed changes)))
    changes))

(defun odf-list-changes (changes)
  "CHANGES, an ODF-CHANGES, as OFFICE-CHANGES-SECTION lists them, in the order the
document names them, those to what another had changed before that one: each (KIND
AUTHOR DATE WORDS WITHIN)."
  (let ((listed '()) (count 0))
    (dolist (change (append (odf-changes-listed changes) (reverse (odf-changes-undescribed changes))) (nreverse listed))
      ;; the words of those listed alone
      (let ((words (or (and (< count *office-most-listed*) (odf-change-words change)) "[no words]")))
        (loop for (made around) on (cons change (odf-change-around change))
              for kind = (odf-change-kind made)
              do (incf count)
                 (push (list (cond ((not (odf-change-moved made)) kind)
                                   ((eq kind :inserted) "Moved here") ((eq kind :deleted) "Moved from here")
                                   (t kind))
                             (odf-change-author made) (odf-change-date made)
                             (format nil "~a~@[ (remark: ~a)~]" words (odf-change-remark made))
                             (and around
                                  (format nil "in what was ~:[inserted~;deleted~] by ~a"
                                          (eq (odf-change-kind around) :deleted)
                                          (office-change-author (odf-change-author around)))))
                       listed))))))

(defun odf-call-reading-text (function &key (changes (odf-read-changes)))
  "Call FUNCTION, which reads the text of the OpenDocument file being read, with
CHANGES, its tracked changes, an ODF-CHANGES, its notes and its lists counted from
the first."
  (let ((*odf-changes* changes)
        (*odf-open-changes* '())
        (*odf-inserted* nil)
        (*odf-notes* '())
        (*odf-note-numbers* '())
        (*odf-list-counts* (make-hash-table :test 'equal)))
    (funcall function)))

(defun odf-text-changes ()
  "The tracked changes of the OpenDocument text being read, as
OFFICE-CHANGES-SECTION lists them, each with its words; its text is read for them,
and takes no room from the note."
  (let ((room (office-reading-room *office-reading*)) (*odf-styles* (odf-read-styles)))
    (prog1 (odf-call-reading-text
            (lambda ()
              (when (odf-changes-listed *odf-changes*)
                (office-written-text #'odf-read-headers)
                (office-written-text
                 (lambda (s)
                   (dolist (body (xml-find-all (office-reading-part "content.xml") "office:text"))
                     (odf-read-block body s))))
                (odf-list-changes *odf-changes*))))
      (setf (office-reading-room *office-reading*) room))))

(defun odf-read-headers (out)
  "Write to OUT the section giving the text of the headers and footers of the
file's page styles, when they have any, their tracked changes marked; one its page
style does not show says so."
  (let ((lines '()))
    (loop for (part page kind) in (odf-headers (office-reading-part "styles.xml"))
          do (let ((text (let ((*odf-header-changes* (gethash part (odf-changes-of-headers *odf-changes*)))
                               (*odf-open-changes* '()) (*odf-inserted* nil))
                           (odf-line-words part))))
               (office-spend (length text))
               (when (plusp (length text))
                 (push (format nil "- ~a (page style ~a~:[~;, not shown~]) :: ~a~%" kind
                               (office-term (or (xml-attribute page "style:display-name")
                                                (xml-attribute page "style:name") ""))
                               (equal (xml-attribute part "style:display") "false")
                               text)
                       lines))))
    (when lines (format out "* Headers and footers~%~{~a~}~%" (nreverse lines)))))

;;; Spreadsheets

(defun odf-cell-value (cell)
  "The value of CELL, a cell of a spreadsheet, as text: as the file shows it,
last saved (a formula's last result, never worked out here); its value as
written when it shows none."
  (let ((shown (format nil "~{~a~^ ~}" (mapcar (lambda (p) (string-trim " " (odf-plain-text p)))
                                               (xml-outermost cell *odf-paragraphs*
                                                              :except (cons "office:annotation" *odf-shapes*))))))
    (if (plusp (length shown))
        shown
        (or (find-if (lambda (v) (and v (plusp (length v))))
                     (mapcar (lambda (a) (xml-attribute cell a))
                             '("office:string-value"
                               "office:value"
                               "office:date-value"
                               "office:time-value"
                               "office:boolean-value")))
            ""))))

(defun odf-sheet-write (table out left)
  "Write to OUT the cells of TABLE, a spreadsheet's sheet, as SHEET-WRITE-ROWS
does, its formulas as written, its cells' comments after them, at most
LEFT cells, each no longer than *OFFICE-VALUE-LENGTH-LIMIT* characters; then
what is drawn over it (SHEET-DRAWN-WRITE). Returns how many cells were
written."
  (let ((cells (make-sheet-cells left))
        (cell-values (make-hash-table :test 'eq))
        (row-at 0) (column-at 0))
    (labels ((shortened (text) (tuatara.display:shorten-string text *office-value-length-limit*))
             (value-of (cell)
               ;; a cell repeated, or in a row repeated, is read once
               (or (gethash cell cell-values)
                   (setf (gethash cell cell-values) (shortened (odf-cell-value cell)))))
             (repeat (node attribute most)
               (max 1 (min most (or (xml-number node attribute) 1))))
             (hidden-p (node)
               (member (xml-attribute node "table:visibility") '("collapse" "filter") :test #'equal))
             (walk-columns (node)
               (dolist (child (xml-children node))
                 (let ((name (xml-name child)))
                   (cond ((equal name "table:table-column")
                          (let ((repeat (repeat child "table:number-columns-repeated" *sheet-most-columns*)))
                            (when (hidden-p child)
                              (sheet-hide-columns cells (1+ column-at) (+ column-at repeat)))
                            (incf column-at repeat)))
                         ((member name '("table:table-columns" "table:table-header-columns" "table:table-column-group")
                                  :test #'equal)
                          (walk-columns child))))))
             (comment-of (note)
               (let ((author (xml-child note "dc:creator")))
                 (format nil "~@[by ~a: ~]~a"
                         (and author (org-safe-line (shortened (xml-all-text author))))
                         (org-safe-line (shortened (string-trim " " (odf-plain-text note)))))))
             (row-cells (row number hidden)
               (let ((column 0))
                 (dolist (cell (xml-children row))
                   (when (member (xml-name cell) *odf-table-cells* :test #'equal)
                     (let* ((repeat (repeat cell "table:number-columns-repeated" *sheet-most-columns*))
                            (value (value-of cell))
                            (formula (let ((f (xml-attribute cell "table:formula")))
                                       (and f (org-safe-line (shortened f)))))
                            (note (first (xml-local-children cell "annotation")))
                            (comment (and note (comment-of note))))
                       (if (or (plusp (length value)) formula note)
                           (dotimes (i repeat)
                             (incf column)
                             (when (or (> column *sheet-most-columns*)
                                       (not (sheet-add-cell cells number column value
                                                            :hidden hidden :formula formula
                                                            :covered (equal (xml-name cell) "table:covered-table-cell")
                                                            :comment (and (zerop i) comment))))
                               (return-from row-cells)))
                           (incf column repeat)))))))
             (walk-rows (node)
               (dolist (child (xml-children node))
                 (when (sheet-cells-cut cells) (return))
                 (let ((name (xml-name child)))
                   (cond ((equal name "table:table-row")
                          (let ((repeat (repeat child "table:number-rows-repeated" *sheet-most-rows*)))
                            (if (notany (lambda (c)
                                          (and (consp c)
                                               (or (plusp (length (value-of c))) (xml-attribute c "table:formula")
                                                   (xml-local-children c "annotation"))))
                                        (xml-children child))
                                (incf row-at repeat)
                                (dotimes (i repeat)
                                  (incf row-at)
                                  (when (or (sheet-cells-cut cells) (> row-at *sheet-most-rows*)) (return))
                                  (row-cells child row-at (hidden-p child))))))
                         ((member name *odf-row-groups* :test #'equal)
                          (walk-rows child)))))))
      (walk-columns table)
      (walk-rows table))
    (prog1 (sheet-cells-write cells out)
      ;; what is drawn over the sheet, and in its cells, shown over them
      (let ((drawn (xml-outermost table *odf-shapes* :except '("office:annotation"))))
        (when drawn
          (sheet-drawn-write (lambda (s) (odf-slide-write-shapes (list* "table:shapes" '() drawn) s)) out))))))

;;; Presentations

(defun odf-slide-cell-words (cell)
  "The words of CELL, a cell of a slide's table, on one line as Org text."
  (org-safe-line (tuatara.display:shorten-string (string-trim " " (odf-plain-text cell)) *office-value-length-limit*)))

(defparameter *odf-slide-side-words*
  '(("header" . "Header") ("footer" . "Footer") ("date-time" . "Date") ("page-number" . "Page number"))
  "The classes of a slide's shapes that hold no text of the slide's own, each
with the words that come before what one holds.")

(defun odf-slide-titles (node)
  "The words of each title shape in NODE, a slide, however deep in groups it is,
those of its notes and comments left out."
  (cond ((or (null (xml-name node))
             (member (xml-name node) '("presentation:notes" "office:annotation") :test #'string=)) '())
        ((equal (xml-attribute node "presentation:class") "title") (list (string-trim " " (odf-plain-text node))))
        (t (mapcan #'odf-slide-titles (xml-children node)))))

(defun odf-slide-write-shapes (node out &key notes)
  "Write to OUT the text of the shapes of NODE, a slide, its notes or what is
drawn over a sheet, in their order, as Org text: each paragraph an item of a
list, whatever kind of shape holds it, indented by its list's level; a table an
Org table; a picture by its description; what describes another shape or a group an
item [a drawing: WORDS]; a footer, a header, a date or a page number after a word
saying which it is; the title left out (it is the heading). With NOTES, the notes'
text alone."
  (labels ((walk-all (nodes level) (dolist (n nodes) (walk n level)))
           (picture-p (n)
             (and (string= (xml-name n) "draw:frame")
                  (not (xml-child n "draw:text-box")) (not (xml-child n "table:table"))
                  (or (xml-child n "draw:image") (xml-child n "draw:object") (xml-child n "draw:object-ole"))))
           (walk (n level)
             (when (and (member (xml-name n) *odf-shapes* :test #'equal) (odf-described n)
                        (or (not (picture-p n)) (xml-attribute n "presentation:class")))
               (format out "- ~a~%" (office-drawing-words (odf-described n))))
             (let ((name (xml-name n)) (class (and (consp n) (xml-attribute n "presentation:class"))))
               (cond ((or (null name) (member name '("presentation:notes" "office:annotation") :test #'string=)))
                     ((member class '("title" "page") :test #'equal))
                     ((assoc class *odf-slide-side-words* :test #'equal)
                      (let ((words (string-trim " " (odf-plain-text n))))
                        (when (plusp (length words))
                          (slide-item out (format nil "~a: ~a" (cdr (assoc class *odf-slide-side-words* :test #'equal))
                                                  words)
                                      level))))
                     ((member name '("text:p" "text:h") :test #'string=)
                      (slide-item out (string-trim " " (odf-plain-text n)) level))
                     ((string= name "text:list")
                      (dolist (item (xml-children n))
                        (when (member (xml-name item) *odf-list-items* :test #'equal)
                          (dolist (part (xml-children item))
                            ;; a list's items one level in from the list holding it
                            (walk part (if (equal (xml-name part) "text:list") (min 8 (1+ level)) level))))))
                     ((string= name "table:table") (fresh-line out) (odf-read-table n out #'odf-slide-cell-words))
                     ;; a table beside the picture of it drawn for programs that cannot read tables: the table
                     ((and (string= name "draw:frame") (xml-child n "table:table"))
                      (walk (xml-child n "table:table") level))
                     (t (when (picture-p n)
                          (format out "- ~a~%" (odf-drawn-words n)))
                        (walk-all (xml-children n) level))))))
    (walk-all (xml-children (or notes node)) 0)))

(defun odf-slide-write (page number out)
  "Write to OUT the slide PAGE of the presentation being read, its NUMBER in
order: a heading with its title, marked (hidden) when its style hides it, its
text, its speaker notes and its reviewers' comments under headings of their
own."
  (let ((title (format nil "~{~a~^ ~}" (odf-slide-titles page)))
        (notes (xml-child page "presentation:notes")))
    (slide-write-as-note out (format nil "Slide ~d" number)
                         (odf-style "drawing-page" (xml-attribute page "draw:style-name") :hidden)
                         title
                         (lambda (s) (odf-slide-write-shapes page s))
                         (and notes (lambda (s) (odf-slide-write-shapes page s :notes notes)))
                         (mapcar #'odf-comment (xml-find-all page "office:annotation")))))

;;; The note

(defparameter *odf-standard-parts*
  '("mimetype" "content.xml" "styles.xml" "meta.xml" "settings.xml" "manifest.rdf" "layout-cache"
    "META-INF/manifest.xml" "META-INF/documentsignatures.xml" "META-INF/macrosignatures.xml"
    "Thumbnails/thumbnail.png")
  "The parts of an OpenDocument file that are its own wherever it refers to
them: its text, styles, facts and settings, its manifest and signatures, its
thumbnail.")

(defparameter *odf-macro-directories* '("Basic/" "Scripts/" "Dialogs/")
  "The directories of an OpenDocument file that hold its macros and their
dialogues, listed as macros.")

(defparameter *odf-referred-directories* '("Pictures/" "ObjectReplacements/")
  "The directories of an OpenDocument file that hold its pictures and the
pictures shown for its objects: a file in them is its own when its content or
styles refer to it.")

(defun odf-standard-part-p (name referenced)
  "True when NAME, an entry of the OpenDocument file being read, is one of its
own parts, not a file embedded in it: one of *ODF-STANDARD-PARTS*, its
settings under Configurations2/, its macros (*ODF-MACRO-DIRECTORIES*, listed
as macros), or a picture of *ODF-REFERRED-DIRECTORIES* that REFERENCED, a
table of the names its content and styles refer to, holds."
  (or (member name *odf-standard-parts* :test #'string=)
      (uiop:string-prefix-p "Configurations2/" name)
      (some (lambda (directory) (uiop:string-prefix-p directory name)) *odf-macro-directories*)
      (and (some (lambda (directory) (uiop:string-prefix-p directory name)) *odf-referred-directories*)
           (gethash name referenced))))

(defun odf-references ()
  "The places the file being read refers to in its content and styles (links,
linked pictures, sections, sheets and data), as two values: the addresses
outside it, a list, none followed; and a table of the names of its own parts
it refers to (Pictures/1.png), each true."
  (let ((outside (make-hash-table :test 'equal))
        (inside (make-hash-table :test 'equal)))
    (dolist (part '("content.xml" "styles.xml"))
      (let ((tree (office-reading-part part)))
        (labels ((walk (n)
                   (when (consp n)
                     (dolist (attribute '("xlink:href" "table:href"))
                       (let ((href (xml-attribute n attribute)))
                         (when (and href (plusp (length href)) (not (uiop:string-prefix-p "#" href)))
                           (if (or (cl-ppcre:scan "^[A-Za-z][A-Za-z0-9+.-]*:" href) (uiop:string-prefix-p "/" href)
                                   (uiop:string-prefix-p "../" href))
                               (setf (gethash href outside) t)
                               (setf (gethash (string-left-trim "/" (if (uiop:string-prefix-p "./" href)
                                                                         (subseq href 2)
                                                                         href))
                                              inside)
                                     t)))))
                     (mapc #'walk (xml-children n)))))
          (when tree (walk tree)))))
    (values (alexandria:hash-table-keys outside) inside)))

(defun odf-minutes (duration)
  "DURATION, as the file writes a time spent (PT1H30M), in minutes, or NIL;
NIL for one with a number of more than nine digits."
  (multiple-value-bind (match parts)
      (cl-ppcre:scan-to-strings "^P(?:(\\d{1,9})D)?(?:T(?:(\\d{1,9})H)?(?:(\\d{1,9})M)?(?:[\\d.]{1,20}S)?)?$"
                                (or duration ""))
    (and match (+ (* 1440 (if (aref parts 0) (parse-integer (aref parts 0)) 0))
                  (* 60 (if (aref parts 1) (parse-integer (aref parts 1)) 0))
                  (if (aref parts 2) (parse-integer (aref parts 2)) 0)))))

(defun odf-read-about (path what &optional more)
  "The first section of the note (OFFICE-ABOUT-SECTION): what the file at
PATH is, WHAT in words \(a document, a spreadsheet, a presentation); what it
says of itself, then MORE (lines of the note, or NIL), then whether it holds
macros, embedded files or links outside it."
  (let* ((meta (office-reading-part "meta.xml"))
         (names (mapcar (lambda (e) (getf e :name)) (office-reading-entries *office-reading*)))
         (statistic (and meta (first (xml-find-all meta "meta:document-statistic"))))
         (template (and meta (first (xml-find-all meta "meta:template")))))
    (multiple-value-bind (outside referenced) (odf-references)
      (flet ((meta (name) (xml-first-text meta name)))
        (office-about-section
         what path
         (append
          (list (cons "Title" (meta "dc:title")) (cons "Subject" (meta "dc:subject"))
                (cons "Made by" (meta "meta:initial-creator")) (cons "Last changed by" (meta "dc:creator"))
                (cons "Made" (meta "meta:creation-date")) (cons "Last changed" (meta "dc:date"))
                (cons "Printed" (let ((by (meta "meta:printed-by")) (date (meta "meta:print-date")))
                                  (and (or by date) (format nil "~@[~a~]~:[~; by ~]~@[~a~]" date (and by date) by))))
                (cons "Revision" (meta "meta:editing-cycles"))
                (cons "Keywords"
                      (and meta (format nil "~{~a~^, ~}" (mapcar (lambda (k) (string-trim " " (xml-all-text k)))
                                                                 (xml-find-all meta "meta:keyword")))))
                (cons "Description" (meta "dc:description")) (cons "Program" (meta "meta:generator"))
                (cons "Template" (and template (format nil "~a (not fetched)"
                                                       (or (xml-attribute template "xlink:title")
                                                           (xml-attribute template "xlink:href") ""))))
                (cons "Editing time"
                      (let ((m (odf-minutes (meta "meta:editing-duration")))) (and m (format nil "~d minutes" m))))
                (cons "Pages, words" (and statistic
                                          (office-pages-words (xml-attribute statistic "meta:page-count")
                                                              (xml-attribute statistic "meta:word-count")))))
          (office-other-facts (and meta (first (xml-find-all meta "office:meta")))
                              '("dc:title" "dc:subject" "meta:initial-creator" "dc:creator" "meta:creation-date"
                                "dc:date" "meta:printed-by" "meta:print-date" "meta:editing-cycles" "meta:keyword"
                                "dc:description" "meta:generator" "meta:template" "meta:editing-duration"
                                "meta:document-statistic" "meta:user-defined"))
          (let ((fields (and meta (xml-find-all meta "meta:user-defined"))))
            (append (loop for field in fields
                          for n below *office-most-listed*
                          collect (cons (format nil "Field ~a" (or (xml-attribute field "meta:name") ""))
                                        (string-trim " " (xml-all-text field))))
                    (let ((more (- (length fields) *office-most-listed*)))
                      (and (plusp more) (list (cons "More fields" (format nil "~:d (*office-most-listed*)" more))))))))
         :more more
         :macros (remove-if-not (lambda (n)
                                  (and (some (lambda (directory) (uiop:string-prefix-p directory n))
                                             *odf-macro-directories*)
                                       (not (uiop:string-suffix-p n "/"))))
                                names)
         :events (remove-duplicates (loop for part in '("content.xml" "styles.xml")
                                          for tree = (office-reading-part part)
                                          append (and tree
                                                      (mapcar (lambda (e)
                                                                (or (xml-attribute e "xlink:href")
                                                                    (xml-attribute e "script:macro-name") ""))
                                                              (xml-find-all tree "script:event-listener"))))
                                    :test #'string=)
         :embedded (loop for n in names
                         unless (or (uiop:string-suffix-p n "/") (odf-standard-part-p n referenced))
                           collect (if (uiop:string-prefix-p "Object " n)
                                       (subseq n 0 (or (position #\/ n) (length n)))
                                       n))
         :outside outside)))))

(defun odf-data-connections (body)
  "The data connections of BODY, an OpenDocument file's body, as the note names
them: a database's name, a DDE connection's program, topic and item; none is
made."
  (append (mapcar (lambda (c) (or (xml-attribute c "table:database-name") (xml-attribute c "office:name") "unnamed"))
                  (append (xml-find-all body "table:database-source-sql")
                          (xml-find-all body "table:database-source-table")
                          (xml-find-all body "table:database-source-query")))
          (mapcar (lambda (c)
                    (format nil "~{~a~^ ~}" (remove nil (list (xml-attribute c "office:dde-application")
                                                              (xml-attribute c "office:dde-topic")
                                                              (xml-attribute c "office:dde-item")))))
                  (append (xml-find-all body "office:dde-source") (xml-find-all body "text:dde-connection-decl")))))

(defun odf-locked-p ()
  "True when the file being read is locked with a password: its manifest says its text is encrypted."
  (let ((manifest (office-reading-part "META-INF/manifest.xml")))
    (and manifest
         (some (lambda (entry) (and (equal (xml-attribute entry "manifest:full-path") "content.xml")
                                    (xml-child entry "manifest:encryption-data")))
               (xml-find-all manifest "manifest:file-entry")))))

;;; What the note leaves out

(defun decimal-digits (text places)
  "The digits of the number TEXT (-12.50, 1.2E3) rounded to its first PLACES, the
zeros at both ends left out: 125 for 12.5. NIL when TEXT is no such number, or has
more than 400 digits."
  (cl-ppcre:register-groups-bind (whole part)
      ("\\A[-+]?(\\d{0,200})(?:\\.(\\d{0,200}))?(?:[eE][-+]?\\d{1,6})?\\z" (string-trim *blank-characters* text))
    (let* ((digits (string-left-trim "0" (concatenate 'string whole part))) (over (- (length digits) places)))
      (string-right-trim "0" (cond ((string= digits "") "")
                                   ((<= over 0) digits)
                                   (t (format nil "~d" (floor (+ (parse-integer digits) (* 5 (expt 10 (1- over))))
                                                              (expt 10 over)))))))))

(defun decimal-value (text)
  "The number TEXT (-12.50, 1.2E-3) as a fraction, its sign left out; NIL for no such
number, one of more than 60 digits or one with a power of ten past the 60th."
  (cl-ppcre:register-groups-bind (whole part (#'parse-integer power))
      ("\\A[-+]?(\\d{1,30})(?:\\.(\\d{0,30}))?(?:[eE]([-+]?\\d{1,2}))?\\z" (string-trim *blank-characters* text))
    (when (<= (abs (or power 0)) 60)
      (* (/ (parse-integer (concatenate 'string whole part)) (expt 10 (length part))) (expt 10 (or power 0))))))

(defun odf-fraction-shown-p (value shown)
  "Whether SHOWN, the text of a cell, is the number VALUE as a fraction (1 1/2 for
1.5), and as a second value true when it is a fraction at all."
  (cl-ppcre:register-groups-bind ((#'parse-integer whole over under))
      ("\\A[^\\d/]*(?:(\\d{1,9})\\s{1,9})?(\\d{1,9})\\s?/\\s?(\\d{1,9})[^\\d/]*\\z" shown)
    (let ((number (decimal-value value)))
      (values (and number (plusp under) (<= (abs (- number (or whole 0) (/ over under))) (/ under))) t))))

(defun odf-time-shown-p (value shown)
  "Whether SHOWN, the text of a cell, is the number VALUE, in days, as a time of day
or how long something took (12:30, 90:15), within a minute, and as a second value
true when it is a time at all."
  (cl-ppcre:register-groups-bind ((#'parse-integer first second third))
      ("\\A[^\\d:]*(\\d{1,9}):(\\d{1,2})(?::(\\d{1,2}))?(?:[.,]\\d{1,9})?[^\\d:]*\\z" shown)
    (let ((days (decimal-value value)))
      (flet ((this-p (seconds)
               ;; of twelve hours as of twenty-four
               (let ((off (mod (- (* 86400 days) seconds) 43200))) (or (<= off 60) (>= off 43140)))))
        (values (and days (or (this-p (+ (* 3600 first) (* 60 second) (or third 0)))
                              (and (null third) (this-p (+ (* 60 first) second)))))
                t)))))

(defun odf-number-shown-p (value shown)
  "True when SHOWN, the text of a cell, can be the number VALUE as a cell's format
writes it: its digits, rounded, its point anywhere (12 % is 0.12, 3 thousand 3000),
a fraction or a time. Complexity: O(both lengths)."
  (dolist (test '(odf-fraction-shown-p odf-time-shown-p))
    (multiple-value-bind (same-p such-p) (funcall test value shown)
      (when such-p (return-from odf-number-shown-p same-p))))
  (let* ((plain (cl-ppcre:regex-replace-all "(?<![^\\W\\d_])(?>[^\\W\\d_]+)\\d+|[eE][-+]?\\d+" shown ""))
         (digits (remove-if-not #'digit-char-p plain))
         (counted (string-left-trim "0" digits)) (places (length counted)))
    (cond ((null (decimal-digits value 1)) (not (find-if #'alphanumericp value)))
          ((string= digits "") (string= (decimal-digits value 1) ""))
          ;; nothing but zeros: a number too small to be shown
          ((zerop places)
           (cl-ppcre:scan "\\A[-+]?0*(?:\\.|\\z)|[eE]-" (string-trim *blank-characters* value)))
          ;; 999.6 shown as 1000 has a digit more than it was rounded to
          (t (let ((ending (string-right-trim "0" counted)))
               (or (string= ending (decimal-digits value places))
                   (and (> places 1) (string= ending (decimal-digits value (1- places))))))))))

(defparameter *odf-value-shapes*
  '(("office:date-value" . "\\A-?\\d{4,9}-\\d\\d-\\d\\d(?:T[\\d:.]{1,30}(?:Z|[-+]\\d\\d:\\d\\d)?)?\\z")
    ("office:time-value" . "\\A-?P[\\dYMDTHS.,]{1,60}\\z")
    ("office:boolean-value" . "\\A(?:true|false)\\z"))
  "How a date, a time and a truth value of an OpenDocument cell are written, by the
attribute that holds one. What the cell shows is not compared with them.")

(defun odf-cell-shows-another-p (cell)
  "True when CELL, a cell of an OpenDocument file, has a value that is not what it
shows, the text the note has: other words, another number, or words where a date, a
time or a truth value belongs, or only a table within it."
  (let ((words (xml-attribute cell "office:string-value")) (number (xml-attribute cell "office:value"))
        (odd-p (loop for (attribute . shape) in *odf-value-shapes*
                     for value = (xml-attribute cell attribute)
                     thereis (and value (not (cl-ppcre:scan shape value))))))
    (when (or words number odd-p)
      ;; the cells of a table within it show their own, so that no text is read for each cell around it
      (let ((shown (format nil "~{~a~^ ~}"
                           (mapcar #'odf-plain-text
                                   (xml-outermost cell *odf-paragraphs*
                                                  :except (list* "office:annotation" "table:table" *odf-shapes*))))))
        (flet ((plain (text) (string-trim " " (cl-ppcre:regex-replace-all "\\s+" text " "))))
          (if (blank-text-p shown)
              ;; the value is in the note, but for a table's words in its place
              (and (xml-outermost cell '("table:table")) t)
              (or odd-p
                  (and words (string/= (plain words) (plain shown)))
                  (and number (not (odf-number-shown-p number shown))))))))))

(defparameter *odf-kinds-not-shown*
  (let ((mark '(("text:string-value" "text:key1" "text:key2" "text:string-value-phonetic") "index mark" "index marks"))
        (tip '(("office:title" "office:name" "xlink:title") "link's title or name" "links' titles or names"))
        (cell '(odf-cell-shows-another-p
                "cell whose value is not what it shows" "cells whose values are not what they show"))
        (control '(("form:label" "form:value" "form:current-value" "form:title" :text) "form control" "form controls")))
    (office-kinds-table
     `(,@(loop for name in '("button" "checkbox" "radio" "text" "textarea" "password" "file" "formatted-text" "number"
                             "date" "time" "fixed-text" "combobox" "image" "hidden" "generic-control" "frame"
                             "image-frame" "value-range" "column" "listbox")
               collect `(,(format nil "form:~a" name) ,@control))
       ("form:option" ("form:label" "form:value") "choice of a form" "choices of a form")
       ("form:item" ("form:label") "choice of a form" "choices of a form")
       ("text:alphabetical-index-mark" ,@mark) ("text:alphabetical-index-mark-start" ,@mark)
       ("text:toc-mark" ,@mark) ("text:toc-mark-start" ,@mark)
       ("text:user-index-mark" ,@mark) ("text:user-index-mark-start" ,@mark)
       ("text:a" ,@tip) ("draw:a" ,@tip)
       ("table:help-message" ("table:title" :text) "validation prompt" "validation prompts")
       ("table:error-message" ("table:title" :text) "validation prompt" "validation prompts")
       ("table:content-validation" ,(lambda (rule)
                                      (cl-ppcre:scan "\"[^\"]*[^\\W_]" (or (xml-attribute rule "table:condition") "")))
                                   "validation list" "validation lists")
       ("table:title" (:text) "table's title or description" "tables' titles or descriptions")
       ("table:desc" (:text) "table's title or description" "tables' titles or descriptions")
       ("table:named-range" ("table:name") "defined name" "defined names")
       ("table:named-expression" ("table:name") "defined name" "defined names")
       ("table:database-range" ,(lambda (range)
                                  (let ((name (xml-attribute range "table:name")))
                                    (and (office-words-p name) (not (uiop:string-prefix-p "__Anonymous" name)))))
                               "database range's name" "database ranges' names")
       ("table:data-pilot-table" ("table:name") "pivot table" "pivot tables")
       ("table:scenario" ("table:comment") "scenario" "scenarios")
       ("text:user-field-decl" ("text:name" "office:string-value") "field of its own" "fields of its own")
       ("text:placeholder" ("text:description") "placeholder's description" "placeholders' descriptions")
       ("presentation:show" ("presentation:name") "custom show's name" "custom shows' names")
       ("draw:page" ,(lambda (page) (office-named-by-hand-p (xml-attribute page "draw:name")))
                    "slide's own name" "slides' own names")
       ("table:table-cell" ,@cell) ("table:covered-table-cell" ,@cell))))
  "The kinds of words an OpenDocument file holds in its content and its styles and
that the note leaves out (OFFICE-KINDS-TABLE).")

(defparameter *odf-master-kinds*
  (office-kinds-table '(("style:master-page" (:text) "master with words" "masters with words")))
  "What the styles of an OpenDocument presentation hold besides, whose masters the note does not read.")

(defun odf-about-changes (about changes &key masters)
  "ABOUT, the first section of the note of the OpenDocument file being read, with
how many tracked CHANGES it has and what its content and styles hold that the note
leaves out, their MASTERS too when true (OFFICE-ABOUT-CHANGES)."
  (office-about-changes
   about changes
   :hidden (loop for part in '("content.xml" "styles.xml")
                 for tree = (office-reading-part part)
                 for kinds = (and tree (append (office-not-shown-in tree *odf-kinds-not-shown*)
                                               (and masters (office-not-shown-in tree *odf-master-kinds*))))
                 when kinds collect (cons part kinds))))

(defun odf-read-text-note (path body)
  "The note of the OpenDocument text whose BODY (office:text) is being read from PATH."
  (let ((about (odf-read-about path "document" (office-connections-line (odf-data-connections body)))))
    (odf-call-reading-text
     (lambda ()
       (let* ((headers (office-written-text #'odf-read-headers))
              (text (office-written-text (lambda (s) (odf-read-block body s))))
              (changes (odf-list-changes *odf-changes*))
              (notes (reverse *odf-notes*)))
         (concatenate 'string
                      (odf-about-changes about (length changes))
                      headers
                      (office-text-section text)
                      (office-changes-section changes)
                      (if notes
                          (format nil
                                  "* Footnotes~%~{[fn:~a] ~a~%~}"
                                  (loop for (label . words) in notes append (list label words)))
                          "")))))))

(defun odf-sheet-change-place (change names)
  "Where in a spreadsheet CHANGE, an element of its table:tracked-changes, was
made, in words, NAMES the names of its sheets, a vector: cell B3 of Prices; NIL
when it does not say."
  (labels ((sheet (number)
             (let ((number (foreign-whole-number number)))
               (cond ((null number) nil)
                     ((< -1 number (length names)) (aref names number))
                     (t (format nil "sheet ~d" (1+ number))))))
           (cell (node column row)
             (let ((column (foreign-whole-number (xml-attribute node column)))
                   (row (foreign-whole-number (xml-attribute node row))))
               (and column row (<= 0 column 99999) (format nil "~a~d" (sheet-column-letters (1+ column)) (1+ row)))))
           (range (node)
             (if (xml-attribute node "table:column")
                 (cell node "table:column" "table:row")
                 (let ((start (cell node "table:start-column" "table:start-row"))
                       (end (cell node "table:end-column" "table:end-row")))
                   (and start (format nil "~a~@[:~a~]" start (and (not (equal start end)) end))))))
           (range-sheet (node)
             (sheet (or (xml-attribute node "table:table") (xml-attribute node "table:start-table"))))
           (of (node name) (first (xml-local-children node name))))
    (let ((cell (of change "cell-address")) (from (of change "source-range-address"))
          (to (of change "target-range-address")) (type (xml-attribute change "table:type"))
          (position (foreign-whole-number (xml-attribute change "table:position")))
          (count (or (foreign-whole-number (xml-attribute change "table:count")) 1)))
      (cond ((and cell (range cell))
             (format nil "cell ~a~@[ of ~a~]" (range cell) (sheet (xml-attribute cell "table:table"))))
            ((and from to (range from) (range to))
             (format nil "~a~@[ of ~a~] to ~a~@[ of ~a~]" (range from) (range-sheet from) (range to) (range-sheet to)))
            ((and position type)
             (format nil "~d ~a~p from ~a~@[ of ~a~]" count type count
                     (if (and (string= type "column") (<= 0 position 99999))
                         (sheet-column-letters (1+ position))
                         (1+ position))
                     (and (string/= type "table") (sheet (xml-attribute change "table:table")))))))))

(defparameter *odf-sheet-changes*
  '("table:cell-content-change" "table:insertion" "table:deletion" "table:movement")
  "The elements that are a tracked change of an OpenDocument spreadsheet.")

(defun odf-sheet-changes-within (change)
  "CHANGE, an element of a spreadsheet's table:tracked-changes, and every tracked change written within it, in order."
  (cons change (loop for name in *odf-sheet-changes*
                     append (remove change (xml-find-all change name)))))

(defun odf-sheet-changes (body)
  "The tracked changes of the OpenDocument spreadsheet whose BODY is being read, as
OFFICE-CHANGES-SECTION lists them: every element of its table:tracked-changes, and
each within another that says who made it, with where it was made, what the cells
held before it, and whether it was accepted or rejected."
  (let ((names (map 'vector (lambda (sheet) (or (xml-attribute sheet "table:name") ""))
                    (xml-local-children body "table"))))
    (loop for held in (xml-find-all body "table:tracked-changes")
          append
          (loop for change in (loop for child in (xml-children held)
                                    when (consp child) append (odf-sheet-changes-within child))
                  collect
                  (let* ((name (xml-name change)) (info (xml-child change "office:change-info"))
                         (cells (remove "" (mapcar (lambda (cell)
                                                     (let ((formula (xml-attribute cell "table:formula")))
                                                       (format nil "~a~@[ (~a)~]" (odf-cell-value cell) formula)))
                                                   (loop for child in (xml-children change)
                                                         append (xml-outermost child '("table:change-track-table-cell")
                                                                               :except *odf-sheet-changes*)))
                                        :test #'string=))
                         (state (xml-attribute change "table:acceptance-state")))
                    (flet ((said (name) (let ((node (and info (xml-child info name)))) (and node (xml-all-text node)))))
                      (list (cond ((string= name "table:cell-content-change") "Cell changed")
                                  ((string= name "table:insertion") :inserted)
                                  ((string= name "table:deletion") :deleted)
                                  ((string= name "table:movement") "Cells moved")
                                  (t (format nil "Another change (~a)" name)))
                            (said "dc:creator") (said "dc:date")
                            (format nil "~a~@[ (remark: ~a)~]"
                                    (cond (cells (format nil "before: ~{~a~^, ~}" cells))
                                          ((string= name "table:cell-content-change") "[empty before]")
                                          (t "[no words]"))
                                    (odf-change-info-remark info))
                            (format nil "~@[~a~]~@[~a~]" (odf-sheet-change-place change names)
                                    (and state (string/= state "pending") (format nil ", ~a" state))))))))))

(defun odf-read-spreadsheet-note (path body)
  "The note of the OpenDocument spreadsheet whose BODY (office:spreadsheet) is being read from PATH."
  (let* ((sheets (xml-local-children body "table"))
         (hidden (count-if (lambda (sheet) (odf-style "table" (xml-attribute sheet "table:style-name") :hidden))
                           sheets))
         (left *sheet-most-cells*)
         (about (odf-read-about path "spreadsheet"
                                (with-output-to-string (s)
                                  (format s "- Sheets :: ~d~@[, ~d hidden~]~%"
                                          (length sheets) (and (plusp hidden) hidden))
                                  (write-string (office-connections-line (odf-data-connections body)) s)
                                  (format s "- Values :: as last saved with the file; ~
no formula is worked out here~%"))))
         (text (office-written-text
                (lambda (s)
                  (loop for sheet in sheets
                        for n from 1
                        for name = (office-value (or (xml-attribute sheet "table:name") ""))
                        do (office-spend 80)
                           (format s "* ~a~%"
                                   (org-heading-words (format nil "Sheet ~d: ~a~:[~; (hidden)~]" n
                                                              (org-safe-line name)
                                                              (odf-style "table"
                                                                         (xml-attribute sheet "table:style-name")
                                                                         :hidden))))
                        (if (<= left 0)
                            (format s
                                    "Not read: the first ~:d cells were (*sheet-most-cells*).~%~%"
                                    *sheet-most-cells*)
                            (decf left (odf-sheet-write sheet s left))))))))
    (let ((headers (odf-call-reading-text (lambda () (office-written-text #'odf-read-headers))))
          (changes (odf-sheet-changes body)))
      (concatenate 'string (odf-about-changes about (length changes)) headers text
                   (office-changes-section changes)))))

(defun odf-read-presentation-note (path body)
  "The note of the OpenDocument presentation (or drawing) whose BODY is being read from PATH."
  (let* ((pages (xml-local-children body "page"))
         (hidden (count-if (lambda (page) (odf-style "drawing-page" (xml-attribute page "draw:style-name") :hidden))
                           pages))
         (about (odf-read-about path "presentation"
                                (format nil "- Slides :: ~d~@[, ~d hidden~]~%~a" (length pages)
                                        (and (plusp hidden) hidden)
                                        (office-connections-line (odf-data-connections body)))))
         (text (office-written-text
                (lambda (s) (loop for page in pages for n from 1 do (odf-slide-write page n s))))))
    (concatenate 'string (odf-about-changes about 0 :masters t) text)))

(defun odf-read-note (path &key octets cancel)
  "The OpenDocument file at PATH (text, a spreadsheet or a presentation, by
what it holds) as an Org note, from its OCTETS when they are given, as this
file's header says, no larger than *OFFICE-NOTE-SIZE-LIMIT* characters; CANCEL,
a cons, stops the reading when its car turns true. Signals ZIP-ERROR or an
error when it cannot be read, or is locked with a password."
  (let ((*office-reading* (office-reading-of path :octets octets :cancel cancel :namespaces *odf-namespaces*)))
    (when (odf-locked-p)
      (refuse "~a is locked with a password, and is not read" (tuatara.io:native-file-name path)))
    (let* ((content (office-reading-part "content.xml"))
           (root (and content (xml-root content)))
           (body (and root (equal (xml-name root) "office:document-content") (xml-child root "office:body")))
           (kind (and body (find-if #'consp (xml-children body))))
           (*odf-styles* (odf-read-styles)))
      (office-note path
                   (cond ((null kind)
                          (refuse "~a holds no OpenDocument text, spreadsheet or presentation"
                                  (tuatara.io:native-file-name path)))
                         ((equal (xml-name kind) "office:text") (odf-read-text-note path kind))
                         ((equal (xml-name kind) "office:spreadsheet") (odf-read-spreadsheet-note path kind))
                         ((member (xml-name kind) '("office:presentation" "office:drawing") :test #'equal)
                          (odf-read-presentation-note path kind))
                         (t (refuse "~a holds ~a, which is not read as text"
                                    (tuatara.io:native-file-name path)
                                    (xml-local-name kind))))))))
