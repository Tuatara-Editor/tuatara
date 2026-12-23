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

(define-record (odf-change (:constructor make-odf-change (kind author date text)) (:copier nil))
  "A tracked change of the OpenDocument text being read."
  (kind nil :documentation "What ODF-CHANGE did: :INSERTED, :DELETED or :FORMAT.")
  (author nil :documentation "Who made ODF-CHANGE, or NIL.")
  (date nil :documentation "When ODF-CHANGE was made, as the file writes it, or NIL.")
  (text "" :documentation "The words ODF-CHANGE deleted.")
  (from nil :documentation "Where the words ODF-CHANGE inserted begin in *ODF-INSERTED*; NIL until they are met.")
  (to nil :documentation "Where the words ODF-CHANGE inserted end in *ODF-INSERTED*; NIL while it is open."))

(defvar *odf-changes* nil
  "The tracked changes of the OpenDocument text being read, each an ODF-CHANGE, by id.")

(defvar *odf-open-changes* '()
  "The tracked changes of *ODF-CHANGES* the text being read is within, the
latest begun first, that one always open; one before it may have ended.")

(defvar *odf-inserted* nil
  "While an OpenDocument text is read, the text written within its tracked
insertions, in order, an adjustable string: each insertion's text the
stretch of it from its change's :FROM to its :TO, as much of it as is shown
\(ODF-CHANGE-WORDS).")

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

(defun odf-plain-text (node)
  "The text within NODE, a paragraph or what holds paragraphs, on one line:
its spaces as the file means them; notes, comments, who made a change or
comment and when, and what is not text left out."
  (with-output-to-string (s)
    (labels ((walk (n)
               (cond ((stringp n) (write-string (cl-ppcre:regex-replace-all "\\s+" n " ") s))
                     (t (let ((name (xml-name n)))
                          (cond ((string= name "text:s")
                                 (odf-write-spaces n s))
                                ((member name '("text:tab" "text:line-break") :test #'string=) (write-char #\Space s))
                                ((member name
                                         '("text:note" "office:annotation" "text:tracked-changes" "office:change-info"
                                           "dc:creator" "dc:date" "svg:title" "svg:desc")
                                         :test #'string=))
                                ((member name '("text:p" "text:h") :test #'string=)
                                 (when (plusp (file-position s)) (write-char #\Space s))
                                 (mapc #'walk (xml-children n)))
                                (t (mapc #'walk (xml-children n)))))))))
      (if (stringp node) (walk node) (mapc #'walk (xml-children node))))))

(defun odf-paragraph-words (paragraph)
  "The text of PARAGRAPH, a paragraph or heading of the file being read, as Org
text (ODF-READ-INLINE), the blanks around it left out; [hidden: ...] when its
style hides it. A tracked insertion going on past its end has a space there."
  (let ((words (string-trim '(#\Space #\Tab) (with-output-to-string (s) (odf-read-inline paragraph s)))))
    (when *odf-open-changes* (odf-note-inserted " "))
    (office-marked-text words (and (member :hidden (odf-style-look "paragraph"
                                                                   (xml-attribute paragraph "text:style-name")))
                                   '(:hidden)))))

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
                         (t (walk child))))))
             (add (words)
               (when (plusp (length words)) (push words pieces))))
      (walk holder))
    (tuatara.display:shorten-string (org-safe-line (format nil "~{~a~^ ~}" (nreverse pieces)) :escaped t)
                                    *office-value-length-limit*)))

(defun odf-drawn-words (frame)
  "What FRAME, a frame or a shape of the file being read, shows besides words:
[picture FILE: DESCRIPTION], [an embedded object: ITS PART] or [a drawing:
DESCRIPTION], its name where it has no description."
  (let* ((image (xml-child frame "draw:image"))
         (object (or (xml-child frame "draw:object-ole") (xml-child frame "draw:object")))
         (alt (find-if (lambda (w) (and w (plusp (length w))))
                       (list (let ((desc (xml-child frame "svg:desc"))) (and desc (xml-all-text desc)))
                             (let ((title (xml-child frame "svg:title"))) (and title (xml-all-text title)))
                             (xml-attribute frame "draw:name")))))
    (cond (image (let ((part (xml-attribute image "xlink:href")))
                   (or (office-saved-picture part) (office-picture-words part alt))))
          (object (let ((href (xml-attribute object "xlink:href")))
                    (format nil "[an embedded object~@[: ~a~]]" (and href (plusp (length href)) (office-line href)))))
          (t (format nil "[a drawing~@[: ~a~]]" (and alt (office-line alt)))))))

(defun odf-frame-words (frame)
  "What FRAME, a frame or a shape (*ODF-SHAPES*) of a text, shows, in brackets:
the words in its text box or written on the shape itself as [text box: WORDS],
a picture or an object, or that it is a drawing (ODF-DRAWN-WORDS); of a group,
what each shape in it does, in order. The words take room in the note
\(OFFICE-SPEND)."
  (if (string= (xml-name frame) "draw:g")
      (format nil "~{~a~^ ~}" (mapcar #'odf-frame-words
                                      (mapcan (lambda (child) (xml-outermost child *odf-shapes*))
                                              (xml-children frame))))
      (let* ((words (odf-line-words frame))
             (box (and (plusp (length words)) (format nil (if *office-read-writing* "~a" "[text box: ~a]") words)))
             (drawn (and (or (null box) (xml-child frame "draw:image") (xml-child frame "draw:object")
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
                                          (xml-local-children annotation "p"))))))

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
  "Add WORDS, written within tracked insertions, to *ODF-INSERTED*: only while
an insertion still open shows more of its text (*OFFICE-VALUE-LENGTH-LIMIT*).
The one begun last has the most still to show, so it alone is looked at."
  (when (< (- (fill-pointer *odf-inserted*) (odf-change-from (first *odf-open-changes*)))
           *office-value-length-limit*)
    (loop for c across words do (vector-push-extend c *odf-inserted*))))

(defun odf-change-mark (mark name out)
  "Take in MARK, named NAME, one of *ODF-CHANGE-MARKS* of the text being read:
the start or the end of a tracked insertion, or the place of a deletion, whose
text is written to OUT struck through."
  (let ((change (gethash (xml-attribute mark "text:change-id") *odf-changes*)))
    (cond ((null change))
          ((string= name "text:change-start")
           (setf (odf-change-from change) (fill-pointer *odf-inserted*) (odf-change-to change) nil)
           (push change *odf-open-changes*))
          ((string= name "text:change-end")
           (when (and (odf-change-from change) (null (odf-change-to change)))
             (setf (odf-change-to change) (fill-pointer *odf-inserted*))
             ;; those ended go once nothing begun after them is open, so that each is looked at once
             (loop while (and *odf-open-changes* (odf-change-to (first *odf-open-changes*)))
                   do (pop *odf-open-changes*))))
          ((and (eq (odf-change-kind change) :deleted) (plusp (length (odf-change-text change))))
           (write-string (office-marked-text (org-escaped-words (odf-change-text change)) '(:strike)) out)))))

(defun odf-change-words (change)
  "The words of CHANGE, a tracked change of the text read (*ODF-CHANGES*), as
its list shows them: a deletion's, or as much of an insertion's as a value
shows (*OFFICE-VALUE-LENGTH-LIMIT*)."
  (let ((from (odf-change-from change)))
    (if from
        (string-trim " " (subseq *odf-inserted* from
                                 (min (or (odf-change-to change) (fill-pointer *odf-inserted*))
                                      (+ from *office-value-length-limit*))))
        (odf-change-text change))))

(defun odf-read-inline (node out)
  "Write the text, spans, links, notes and comments of NODE (a paragraph or
heading, or what it holds) to OUT as Org text. Neighbouring pieces of one look
are marked as one."
  (let ((runs (make-marked-runs out)))
    (dolist (child (xml-children node))
      (cond ((stringp child)
             (let ((words (cl-ppcre:regex-replace-all "\\s+" child " ")))
               (marked-run runs (org-escaped-words words) '())
               (when *odf-open-changes* (odf-note-inserted words))))
            ((string= (xml-name child) "text:span")
             (marked-run runs (with-output-to-string (s) (odf-read-inline child s))
                         (odf-style-look "text" (xml-attribute child "text:style-name"))))
            (t (marked-runs-end runs)
               (odf-read-inline-element child (xml-name child) out))))
    (marked-runs-end runs)))

(defun odf-read-inline-element (child name out)
  "Write the element CHILD of a paragraph, named NAME and neither text nor a
span, to OUT as ODF-READ-INLINE does."
  (cond
    ((string= name "text:s") (odf-write-spaces child out))
    ((string= name "text:tab") (write-char #\Tab out))
    ((string= name "text:line-break") (format out "\\\\~%"))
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
           (words (let ((*odf-open-changes* '()))
                    (odf-line-words (or (xml-child child "text:note-body") child)))))
       (office-spend (length words))
       (push (cons label words) *odf-notes*)
       (format out "[fn:~a]" label)))
    ((string= name "office:annotation")
     (let ((label (format nil "c~d" (incf (getf *odf-note-numbers* :comment 0)))))
       (destructuring-bind (author date words) (odf-comment child)
         (push (cons label (format nil "Comment by ~a~@[, ~a~]: ~a"
                                   (office-line (or author "someone"))
                                   (and date (office-line date))
                                   (office-line words)))
               *odf-notes*))
       (format out "[fn:~a]" label)))
    ((member name *odf-change-marks* :test #'string=) (odf-change-mark child name out))
    ((string= name "text:ruby-text") (format out "(~a)" (with-output-to-string (s) (odf-read-inline child s))))
    ((string= name "text:hidden-text")
     (format out "[hidden: ~a]" (office-line (or (xml-attribute child "text:string-value") ""))))
    ((string= name "text:conditional-text")
     (odf-read-inline child out)
     (odf-write-condition child " [conditional text, when ~a: ~a; else: ~a]" out))
    ((string= name "text:hidden-paragraph")
     (odf-write-condition child "[this paragraph hidden when ~a]" out))
    ((member name *odf-shapes* :test #'string=)
     (write-string (odf-frame-words child) out))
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
cell joined over others written with empty ones after it, so that the columns
line up."
  (let* ((texts (make-hash-table :test 'eq))
         (rows (loop for row in (odf-table-rows table)
                     collect (loop for cell in row
                                   collect (if (equal (xml-name cell) "table:covered-table-cell")
                                               ""
                                               ;; a cell repeated is read once
                                               (let ((text (or (gethash cell texts)
                                                               (setf (gethash cell texts) (funcall cell-words cell)))))
                                                 (office-spend (length text))
                                                 text))))))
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
          ((and (string= name "text:section") (member (xml-attribute child "text:display") '("none" "condition")
                                                       :test #'equal))
           (let ((section (office-line (or (xml-attribute child "text:name") "")))
                 (condition (xml-attribute child "text:condition")))
             ;; its name is written twice, before and after
             (office-spend (length section))
             (format out "[hidden section ~a~:[~;, shown when ~a~]:]~%~%" section
                     (equal (xml-attribute child "text:display") "condition")
                     (office-line (or condition "")))
             (odf-read-block child out)
             (format out "[end of hidden section ~a]~%~%" section)))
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

(defun odf-read-changes (text)
  "The tracked changes of TEXT, an OpenDocument text's body (*ODF-CHANGES*):
by id, each an ODF-CHANGE, a deletion with its words as they are, as much of
them as a value shows (OFFICE-VALUE); none once the note has no room left."
  (let ((changes (make-hash-table :test 'equal)))
    (dolist (region (xml-find-all text "text:changed-region"))
      (let ((change (find-if (lambda (c)
                               (member (xml-name c) '("text:insertion" "text:deletion" "text:format-change")
                                       :test #'equal))
                             (xml-children region))))
        (when change
          (let ((info (xml-child change "office:change-info")))
            (setf (gethash (or (xml-attribute region "text:id") (xml-attribute region "xml:id")) changes)
                  (make-odf-change (cond ((equal (xml-name change) "text:insertion") :inserted)
                                         ((equal (xml-name change) "text:deletion") :deleted)
                                         (t :format))
                                   (let ((a (and info (xml-child info "dc:creator")))) (and a (xml-all-text a)))
                                   (let ((d (and info (xml-child info "dc:date")))) (and d (xml-all-text d)))
                                   (if (equal (xml-name change) "text:deletion")
                                       (handler-case (office-value (string-trim " " (odf-plain-text change)))
                                         (office-note-full () ""))
                                       "")))))))
    changes))

(defun odf-read-headers (out)
  "Write to OUT the section giving the text of the headers and footers of the
file's page styles, when they have any; one its page style does not show says so."
  (let ((styles (office-reading-part "styles.xml")) (lines '()))
    (dolist (page (and styles (xml-find-all styles "style:master-page")))
      (dolist (part (xml-children page))
        (let ((kind (cdr (assoc (xml-name part) '(("style:header" . "Header") ("style:footer" . "Footer")
                                                  ("style:header-left" . "Header, left pages")
                                                  ("style:footer-left" . "Footer, left pages")
                                                  ("style:header-first" . "Header, first page")
                                                  ("style:footer-first" . "Footer, first page"))
                                :test #'equal))))
          (when kind
            (let ((text (office-line (string-trim " " (odf-plain-text part)))))
              (when (plusp (length text))
                (push (format nil "- ~a (page style ~a~:[~;, not shown~]) :: ~a~%" kind
                              (office-term (or (xml-attribute page "style:display-name")
                                                               (xml-attribute page "style:name") ""))
                              (equal (xml-attribute part "style:display") "false")
                              text)
                      lines)))))))
    (when lines (format out "* Headers and footers~%~{~a~}~%" (nreverse lines)))))

;;; Spreadsheets

(defun odf-cell-value (cell)
  "The value of CELL, a cell of a spreadsheet, as text: as the file shows it,
last saved (a formula's last result, never worked out here); its value as
written when it shows none."
  (let ((shown (format nil "~{~a~^ ~}" (mapcar (lambda (p) (string-trim " " (odf-plain-text p)))
                                               (xml-local-children cell "p")))))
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

(defun odf-slide-write-shapes (node out &key notes)
  "Write to OUT the text of the shapes of NODE, a slide, its notes or what is
drawn over a sheet, in their order, as Org text: each paragraph an item of a
list, whatever kind of shape holds it, indented by its list's level; a table an
Org table; a picture by its description; the title left out (it is the
heading). With NOTES, the notes' text alone."
  (labels ((walk-all (nodes level) (dolist (n nodes) (walk n level)))
           (walk (n level)
             (let ((name (xml-name n)) (class (and (consp n) (xml-attribute n "presentation:class"))))
               (cond ((or (null name) (member name '("presentation:notes" "office:annotation") :test #'string=)))
                     ((member class '("title" "page" "header" "footer" "date-time" "page-number") :test #'equal))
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
                     (t (when (and (string= name "draw:frame") (not (xml-child n "draw:text-box"))
                                   (or (xml-child n "draw:image") (xml-child n "draw:object")
                                       (xml-child n "draw:object-ole")))
                          (format out "- ~a~%" (odf-drawn-words n)))
                        (walk-all (xml-children n) level))))))
    (if notes
        (dolist (frame (xml-find-all notes "draw:frame"))
          (when (equal (xml-attribute frame "presentation:class") "notes") (walk-all (xml-children frame) 0)))
        (walk-all (xml-children node) 0))))

(defun odf-slide-write (page number out)
  "Write to OUT the slide PAGE of the presentation being read, its NUMBER in
order: a heading with its title, marked (hidden) when its style hides it, its
text, its speaker notes and its reviewers' comments under headings of their
own."
  (let ((title (format nil "~{~a~^ ~}"
                       (loop for frame in (xml-children page)
                             when (and (consp frame) (equal (xml-attribute frame "presentation:class") "title"))
                             collect (string-trim " " (odf-plain-text frame)))))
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

(defun odf-read-text-note (path body)
  "The note of the OpenDocument text whose BODY (office:text) is being read from PATH."
  (let* ((about (odf-read-about path "document" (office-connections-line (odf-data-connections body))))
         (*odf-changes* (odf-read-changes body))
         (*odf-open-changes* '())
         (*odf-inserted* (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
         (*odf-notes* '())
         (*odf-note-numbers* '())
         (*odf-list-counts* (make-hash-table :test 'equal))
         (headers (office-written-text #'odf-read-headers))
         (text (office-written-text (lambda (s) (odf-read-block body s))))
         (notes (reverse *odf-notes*)))
    (concatenate 'string
                 (office-about-changes about (hash-table-count *odf-changes*))
                 headers
                 (office-text-section text)
                 (let ((changes '()))
                   (maphash (lambda (id change) (push (cons id change) changes)) *odf-changes*)
                   (office-changes-section
                    (loop for (nil . change) in (sort changes #'string< :key #'car)
                          for n from 0
                          collect (list (odf-change-kind change) (odf-change-author change) (odf-change-date change)
                                        ;; the words of those listed alone
                                        (if (< n *office-most-listed*) (odf-change-words change) "")))))
                 (if notes
                     (format nil
                             "* Footnotes~%~{[fn:~a] ~a~%~}"
                             (loop for (label . words) in notes append (list label words)))
                     ""))))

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
    (concatenate 'string about (office-written-text #'odf-read-headers) text)))

(defun odf-read-presentation-note (path body)
  "The note of the OpenDocument presentation (or drawing) whose BODY is being read from PATH."
  (let* ((pages (xml-local-children body "page"))
         (hidden (count-if (lambda (page) (odf-style "drawing-page" (xml-attribute page "draw:style-name") :hidden))
                           pages)))
    (concatenate 'string
                 (odf-read-about path "presentation"
                                 (format nil "- Slides :: ~d~@[, ~d hidden~]~%~a" (length pages)
                                         (and (plusp hidden) hidden)
                                         (office-connections-line (odf-data-connections body))))
                 (office-written-text
                  (lambda (s) (loop for page in pages for n from 1 do (odf-slide-write page n s)))))))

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
