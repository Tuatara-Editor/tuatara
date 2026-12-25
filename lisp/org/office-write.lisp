;;;; lisp/org/office-write.lisp --- An Org note written for a word processor: what its formats share.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; The walk over a note that writes it for a word processor: its headings
;;;; numbered as the PDF numbers them, its lists, tables, pictures, links and
;;;; blocks, each as its :EXPORT: drawer says, what redact and protect hide a
;;;; black bar. What the walk finds is written by the format's own methods on
;;;; the document being written (*OFFICE-DOCUMENT*): docx.lisp has Word's, odt.lisp OpenDocument's. A
;;;; format adds a record that includes OFFICE-DOCUMENT and a method for each
;;;; generic function here. Lengths are in twentieths of a point throughout.

(in-package #:tuatara.defaults)

;;; The document being written

(define-record (office-document (:constructor nil) (:copier nil))
  "What a document for a word processor gathers while it is written, besides its
text, whatever its format; the record of a format includes it."
  (back-end nil :documentation "The export writing DOCUMENT, :DOCX or :ODT, the type of its file too.")
  (called "" :documentation "What a message calls DOCUMENT, a Word document or an OpenDocument text.")
  (media '() :documentation "The pictures of DOCUMENT, each (NAME . OCTETS), the latest first.")
  (pictures '()
            :documentation "The file each picture in the media of DOCUMENT was taken from, each (PATH NAME) with its
name there.")
  (media-prefix "image" :documentation "What the names of the pictures of DOCUMENT begin with.")
  (lists '()
         :documentation "The numbered and bulleted lists of DOCUMENT, each (ID KIND START DEPTH), the latest first.")
  (list-base 3 :documentation "The first number the lists of DOCUMENT take, above a template's.")
  (footnotes '() :documentation "The footnotes of DOCUMENT, each (ID . XML), the latest first.")
  (figures 0 :documentation "How many figures DOCUMENT has.")
  (tables 0 :documentation "How many tables DOCUMENT has.")
  (numbers (make-hash-table :test 'eq)
           :documentation "The number of each headline, captioned table and captioned picture of DOCUMENT, by node.")
  (bookmarks (make-hash-table :test 'eq) :documentation "The bookmark name of each node of DOCUMENT, by node.")
  (next-bookmark 0 :documentation "How many bookmarks DOCUMENT has given out.")
  (text-width 8730 :documentation "The width of the text of DOCUMENT, in twentieths of a point.")
  (design '()
          :documentation "What the template of DOCUMENT says of its design, a plist: :TABLE-STYLE, :TABLE-POSITION,
:CELL-MARGIN, :BULLETS, :NUMBERS, and the levels the last two define, :BULLET-LEVELS and :NUMBER-LEVELS.")
  (tables-left nil :documentation "True when the tables of DOCUMENT stand against the left margin unless they say."))

(defvar *office-document* nil
  "The document for a word processor being written, an OFFICE-DOCUMENT.")

;;; What a format writes itself

(defgeneric office-run (document text look)
  (:documentation "TEXT in LOOK (*OFFICE-LOOK*) as DOCUMENT's format writes it, its tabs and line
ends kept; an empty string for no text."))

(defgeneric office-line-break (document)
  (:documentation "A line end within a paragraph, as DOCUMENT's format writes it."))

(defgeneric office-paragraph (document text &key style level justify keep-next page-break numbering)
  (:documentation "A paragraph of TEXT, written already, as DOCUMENT's format writes it: in STYLE,
a style's name (else *OFFICE-PARAGRAPH-STYLE*), or a heading of LEVEL; set to
:LEFT, :RIGHT, :CENTRE or :JUSTIFY; on the page of the next one with
KEEP-NEXT; after a page break with PAGE-BREAK; an item of a list with
NUMBERING, (ID . DEPTH). Set in and spaced as *OFFICE-INDENT* and
*OFFICE-LINE-SPACING* say."))

(defgeneric office-bookmarked (document name text)
  (:documentation "TEXT, written already, within the bookmark NAME, as DOCUMENT's format writes it."))

(defgeneric office-linked (document target text &key external)
  (:documentation "TEXT, written already, as a link to TARGET, a bookmark of DOCUMENT or, with
EXTERNAL, an address, as DOCUMENT's format writes it."))

(defgeneric office-shown-picture (document name width height)
  (:documentation "The picture NAME of DOCUMENT's media shown WIDTH by HEIGHT (a rational, not
rounded), in twentieths of a point, as DOCUMENT's format writes it."))

(defgeneric office-footnote (document node out)
  (:documentation "Write the footnote reference NODE to OUT as DOCUMENT's format writes one, its
text (ORG-EXPORT-FOOTNOTE-TEXT) where the format keeps it."))

(defgeneric office-write-table (document out &key widths place lines header repeat rows)
  (:documentation "Write a table to OUT as DOCUMENT's format writes one, its columns as wide as
WIDTHS, standing at PLACE (:LEFT, :RIGHT or :CENTRE). LINES are those it
prints (TABLE-LINES), or :STYLE for those of the template's table style.
HEADER is how many rows its header takes with the rule under it, or NIL;
REPEAT is true when the header is again at the top of each page. ROWS are its
rows, each (IN-HEADER RULED CELLS): RULED with a line under it, each cell its
paragraph, written already."))

(defgeneric office-side-by-side (document cells)
  (:documentation "The two CELLS, written already, side by side, each half as wide as the text, as
DOCUMENT's format writes them."))

(defgeneric office-at-foot (document writer out)
  (:documentation "Call WRITER with OUT, what it writes at the foot of the page, as a signature is, as
DOCUMENT's format places it."))

(defgeneric office-in-columns (document columns writer out)
  (:documentation "Call WRITER with OUT, what it writes set in COLUMNS columns, as DOCUMENT's
format sets them."))

(defgeneric office-page-turn (document)
  (:documentation "What ends the pages before it, upright or turned sideways as *OFFICE-LANDSCAPE*
says, so that those after it are the other way, as DOCUMENT's format writes it."))

(defgeneric office-page-text-width (document landscape)
  (:documentation "The width the text has on DOCUMENT's page, turned sideways with LANDSCAPE, in
twentieths of a point; NIL when the page does not say."))

(defgeneric office-rule (document)
  (:documentation "A line from margin to margin, as DOCUMENT's format writes it."))

(defgeneric office-page-break (document)
  (:documentation "What ends the page, what follows it beginning a new one, as DOCUMENT's format
writes it."))

(defgeneric office-space (document twips)
  (:documentation "Space TWIPS high (twentieths of a point) between what is before and after it, as
DOCUMENT's format writes it."))

;;; Measures

(defvar *office-base-size* 22
  "The size of the text being written before any font setting, in half points:
11 points, or a template's own size.")

(defvar *office-character-ratio* 3/5
  "How wide a character of the text's font is, as a part of its size: a
monospaced font's own width when a template's font is one installed here
\(FONT-CHARACTER-RATIO), else Courier New's 0.6, the widest the text is likely
set in.")

(defun office-character-width ()
  "How wide a character is taken to be, in twentieths of a point, when a
table's columns or a code block's lines are measured: *OFFICE-CHARACTER-RATIO*
of *OFFICE-BASE-SIZE* (132 at 11 points in Courier New)."
  (round (* 10 *office-base-size* *office-character-ratio*)))

(defun font-file-tables (octets)
  "The tables of the TrueType or OpenType font OCTETS, each (TAG OFFSET LENGTH); NIL for another kind."
  (when (and (>= (length octets) 12)
             (member (tuatara.text:octets-integer octets 0 4 :big-endian t) '(#x00010000 #x4F54544F)))
    (loop for i below (tuatara.text:octets-integer octets 4 2 :big-endian t)
          for at = (+ 12 (* 16 i))
          while (<= (+ at 16) (length octets))
          collect (list (tuatara.text:octets-latin-1 octets :start at :end (+ at 4))
                        (tuatara.text:octets-integer octets (+ at 8) 4 :big-endian t)
                        (tuatara.text:octets-integer octets (+ at 12) 4 :big-endian t)))))

(defun font-file-ratio (file)
  "The width of a character of the font in FILE as a part of its size when it
is monospaced: nine in ten of its glyphs that width. NIL otherwise."
  (ignoring-errors-reported ("measuring the font ~a" file)
    (let* ((octets (tuatara.io:file-octets file))
           (tables (font-file-tables octets)))
      (flet ((table (tag) (second (assoc tag tables :test #'string=))))
        (let ((head (table "head")) (hhea (table "hhea")) (hmtx (table "hmtx")))
          (when (and head hhea hmtx)
            (let* ((units (tuatara.text:octets-integer octets (+ head 18) 2 :big-endian t))
                   (metrics (tuatara.text:octets-integer octets (+ hhea 34) 2 :big-endian t))
                   (widths (loop for i below metrics
                                 collect (tuatara.text:octets-integer octets (+ hmtx (* 4 i)) 2 :big-endian t)))
                   (counts (make-hash-table)))
              (dolist (w widths) (when (plusp w) (incf (gethash w counts 0))))
              (let ((common 0) (most 0))
                (maphash (lambda (w n) (when (> n most) (setf common w most n))) counts)
                (and (plusp units) (>= (* 10 most) (* 9 (count-if #'plusp widths)))
                     (/ common units))))))))))

(sb-ext:defglobal **font-ratios-kept** (make-hash-table :test 'equal :synchronized t)
  "What FONT-FILE-RATIO found of each font file looked at, as (MODIFIED . RATIO),
so that a font of tens of megabytes is read once, not at each export.")

(defun font-character-ratio (family)
  "The width of a character of the font FAMILY as a part of its size, when it
is installed here (fontconfig finds it by that name) and monospaced: nine in
ten of its glyphs that width. NIL otherwise. A font file is read again only
when it changed."
  (let* ((found (fontconfig-match family "%{family}|%{file}"))
         (bar (and found (position #\| found))))
    (when (and bar (member family (mapcar (lambda (name) (string-trim " " name))
                                          (uiop:split-string (subseq found 0 bar) :separator '(#\,)))
                           :test #'string-equal))
      (let* ((file (subseq found (1+ bar)))
             (stamp (tuatara.io:path-stamp file :failure nil))
             (modified (and stamp (tuatara.io:stamp-mtime stamp)))
             (kept (gethash file **font-ratios-kept**)))
        (if (and kept modified (equal (car kept) modified))
            (cdr kept)
            (let ((ratio (font-file-ratio file)))
              (when modified (setf (gethash file **font-ratios-kept**) (cons modified ratio)))
              ratio))))))

(defparameter *office-column-gap* 360
  "The space between the columns of a section of columns, in twentieths of a point (0.635 cm).")

(defvar *office-columns* 1
  "How many columns the text being written is set in.")

(defun office-length (value)
  "VALUE, a length as a setting gives it (5cm, 30mm, 2in, 22em, 12pt), in
twentieths of a point; a share (30%) of the text's width; NIL for neither."
  (multiple-value-bind (n unit) (setting-length value)
    (when n
      (round (* n (ecase unit
                    (:share (/ (office-document-text-width *office-document*) 100))
                    (:cm 567) (:mm 567/10) (:in 1440) (:em 220) (:pt 20)))))))

;;; Text in one look

(defvar *office-look* '()
  "The look of the text being written, a plist: :BOLD :ITALIC :UNDERLINE
:STRIKE :CODE :VERT (superscript or subscript) :SCALE (of *OFFICE-BASE-SIZE*)
:STYLE (a character style's name) :BAR (black on black).")

(defun office-words (text &rest look)
  "TEXT as the document being written has it, in the look of the text around it
\(*OFFICE-LOOK*) with LOOK added."
  (office-run *office-document* text (append look *office-look*)))

(defun office-ink ()
  "The colour of the lines, rules and links drawn on a document's white page, as
RRGGBB: the light theme's text colour (*LIGHT-THEME*); NIL when that has none."
  (let ((hex (tuatara.display:colour-hex
              (tuatara.display:face-attribute-in-theme :default :fg tuatara-user:*light-theme*))))
    (and hex (string-upcase (subseq hex 1)))))

(defun office-redaction (n)
  "A black bar as wide as N characters, as many letters n black on black, as
the PDF measures its box, holding none of what it hides."
  (office-words (make-string n :initial-element #\n) :bar t))

(defun office-special-strings (string)
  "STRING with Org's special strings as the characters they stand for: --- a
long dash, -- a short one, ... an ellipsis, \\- a place to break a word."
  (if (org-export-option "-")
      (let* ((s (cl-ppcre:regex-replace-all "---" string (string (code-char #x2014))))
             (s (cl-ppcre:regex-replace-all "--" s (string (code-char #x2013))))
             (s (cl-ppcre:regex-replace-all "\\.\\.\\." s (string (code-char #x2026)))))
        (cl-ppcre:regex-replace-all "\\\\-" s (string (code-char #xAD))))
      string))

(defvar *office-keep-lines* nil
  "True while the text written keeps its lines, as a verse's does.")

(defun office-plain-text (text)
  "TEXT, Org text between objects, in the look of the text around it: each line
end, with the spaces around it, one space, as a paragraph's lines are joined,
or kept with *OFFICE-KEEP-LINES*; each straight quote as the mark for it
\(EXPORT-SMART-QUOTES)."
  (let ((text (if *office-keep-lines* text (cl-ppcre:regex-replace-all "[ \\t]*\\n[ \\t]*" text " "))))
    (office-words (office-special-strings (export-smart-quotes text)))))

;;; Objects: the text of a paragraph, a cell, a headline

(defun office-bookmark (node)
  "The name of the bookmark at NODE, a headline or an element links lead to, made once."
  (let ((bookmarks (office-document-bookmarks *office-document*)))
    (or (gethash node bookmarks)
        (setf (gethash node bookmarks)
              (format nil "_Tuatara~d" (incf (office-document-next-bookmark *office-document*)))))))

(defun office-marked (node text)
  "TEXT, written already, within NODE's bookmark (OFFICE-BOOKMARK)."
  (office-bookmarked *office-document* (office-bookmark node) text))

(defun office-objects-between (objects begin end out)
  "Write the text from BEGIN below END to OUT, OBJECTS, the objects in it, as
their own and the rest as text."
  (org-export-objects-between objects begin end out
                              :text #'office-plain-text
                              :object #'office-object
                              :blank (lambda (n) (office-words (spaces n)))))

(defun office-objects (node)
  "The contents of NODE, text and objects, written, without the line end after it."
  (if (org-node-contents-begin node)
      (with-output-to-string (s)
        (office-objects-between (org-node-children node) (org-node-contents-begin node)
                                (let ((end (org-node-contents-end node)))
                                  (if (and (> end (org-node-contents-begin node))
                                           (char= #\Newline (char *org-export-text* (1- end))))
                                      (1- end)
                                      end))
                                s))
      ""))

(defun office-as-written (node)
  "NODE's text as it is written in the note."
  (office-words (org-export-written node)))

(defun office-string (string)
  "STRING, a line of Org text such as a keyword's value, written (ORG-EXPORT-LINE)."
  (let ((*org-export-text* string))
    (office-objects (org-export-line string))))

(defun office-plain-object (node out)
  "Write the words the object NODE of a title shows to OUT, without its markup:
a link's description or else its target, nothing for a footnote, a place or a
snippet of another export."
  (flet ((within () (write-string (org-export-contents-text node #'office-plain-objects) out)))
    (case (org-node-type node)
      ((bold italic underline strike-through radio-target) (within))
      ((code verbatim inline-src-block) (write-string (org-property node :value) out))
      (entity (write-string (or (and (org-export-option "e") (gethash (org-property node :name) *org-entities*))
                                (org-export-written node))
                            out))
      (link (if (org-node-contents-begin node)
                (within)
                (write-string (string-left-trim "*" (org-property node :path)) out)))
      ((subscript superscript) (if (org-export-script-p node) (within) (write-string (org-export-written node) out)))
      (line-break (write-char #\Space out))
      ((footnote-reference target export-snippet inline-babel-call) nil)
      (t (write-string (org-export-written node) out)))))

(defun office-plain-objects (objects begin end out)
  "Write the text from BEGIN below END to OUT, OBJECTS the objects in it, as plain words (OFFICE-PLAIN-OBJECT)."
  (org-export-objects-between objects begin end out
                              :text #'export-smart-quotes :object #'office-plain-object :blank #'spaces))

(defun office-plain-title (text)
  "TEXT, a heading's title as written once its macros are expanded, as plain
words for the contents and links: a hidden text [redacted], other export
snippets (@@latex:...@@), footnotes and places left out, a link as its words,
so that neither markup nor what is hidden shows."
  (let ((*org-export-text* (cl-ppcre:regex-replace-all *org-redaction-scanner* text *redacted-words*)))
    (string-trim " " (org-export-contents-text (org-parse-line *org-export-text*) #'office-plain-objects))))

(defun office-link-words (target)
  "What a link with no words of its own shows of TARGET: a heading's number
and title, Table N or Figure N for a captioned element, else its own words."
  (case (org-node-type target)
    (headline (let ((number (gethash target (office-document-numbers *office-document*))))
                (if (consp number)
                    (format nil "section ~a" (first number))
                    (office-plain-title (org-property target :raw-value)))))
    (t (or (let ((number (gethash target (office-document-numbers *office-document*)))) (and (stringp number) number))
           (org-property target :value) (org-property target :name) ""))))

(defun office-link (node out)
  "Write the link NODE to OUT: a picture shown, an address of the web or a
file as a link to it, a place in the note as a link to its bookmark, anything
else as its words (ORG-EXPORT-LINK-KIND)."
  (let* ((path (org-property node :path))
         ;; its words in the document's link style (blue and underlined, or black, as its styles say)
         (words (and (org-node-contents-begin node) (not (org-latex-image-link-p node))
                     (let ((*office-look* (list* :style "Hyperlink" *office-look*))) (office-objects node)))))
    (multiple-value-bind (kind value) (org-export-link-kind node #'org-latex-image-link-p)
      (write-string
       (ecase kind
         (:picture (office-picture node (org-export-attributes (org-node-parent node) "latex")))
         ((:address :file)
          (office-linked *office-document* (if (eq kind :file) (org-export-file-address value :whole t) value)
                         (or words (office-words path :style "Hyperlink"))
                         :external t))
         ((:heading :target)
          (office-linked *office-document* (office-bookmark value)
                         (or words (office-words (office-link-words value) :style "Hyperlink"))))
         (:plain (or words (office-words value))))
       out))))

(defun office-object (node out)
  "Write the object NODE, a part of a line, to OUT."
  (flet ((within (&rest look)
           (let ((*office-look* (append look *office-look*)))
             (write-string (office-objects node) out))))
    (case (org-node-type node)
      (bold (within :bold t))
      (italic (within :italic t))
      (underline (within :underline t))
      (strike-through (within :strike t))
      ((code verbatim inline-src-block)
       (write-string (office-words (org-property node :value) :code t) out))
      (entity (let ((character (gethash (org-property node :name) *org-entities*)))
                (write-string (if (and character (org-export-option "e"))
                                  (office-words character)
                                  (office-as-written node))
                              out)))
      (line-break (write-string (office-line-break *office-document*) out))
      (export-snippet
       ;; the mark of hidden text, the same for every word processor (ORG-EXPORT-REDACTION)
       (when (string-equal (org-property node :back-end) "docx")
         (let ((value (org-property node :value)))
           (when (uiop:string-prefix-p "redacted:" value)
             (write-string (office-redaction (org-redaction-width value)) out)))))
      (footnote-reference
       ;; left out, its text not written, when the option f says so
       (when (org-export-option "f") (office-footnote *office-document* node out)))
      (link (office-link node out))
      (target (write-string (office-marked node "") out))
      (radio-target (write-string (office-marked node (office-objects node)) out))
      (timestamp (when (org-export-option "<")
                   (write-string (office-words (org-property node :raw-value) :italic t) out)))
      ((subscript superscript)
       (if (org-export-script-p node)
           (within :vert (if (eq (org-node-type node) 'subscript) "subscript" "superscript"))
           (write-string (office-as-written node) out)))
      (macro (write-string (org-export-macro-expansion node (office-as-written node) #'office-string) out))
      ((inline-babel-call) nil)
      ;; what is left as written: a fragment of LaTeX, a macro not known, a citation
      (t (write-string (office-as-written node) out)))))

;;; Pictures

(defun office-media-name (picture)
  "The name the picture file PICTURE takes among the document's media, the
next free: image1.png, image2.jpeg."
  (let ((type (string-downcase (or (tuatara.io:native-file-type picture) ""))))
    (format nil "~a~d.~a" (office-document-media-prefix *office-document*)
            (1+ (length (office-document-media *office-document*)))
            (if (string= type "jpg") "jpeg" type))))

(defun office-picture-file (full asked)
  "The picture file to put in the document for FULL, the file a note names, made
into a PNG or JPEG where that can be; NIL when it cannot be shown or is outside
the directories an export may take files from (ORG-EXPORT-FILE-ALLOWED-P), a
note saying which unless it is outside them. A template ASKED for it: taken
from wherever the note names it."
  (multiple-value-bind (made why)
      (if (or asked (org-export-file-allowed-p full)) (latex-picture full) (values nil :outside))
    (cond ((and made
                (member (string-downcase (or (tuatara.io:native-file-type made) "")) '("png" "jpg" "jpeg")
                        :test #'string=))
           (if (> (tuatara.io:stamp-size (tuatara.io:path-stamp made)) *note-picture-limit*)
               (export-note "~a is too large a picture for ~a, more than ~d MB" (tuatara.io:native-file-name full)
                            (office-document-called *office-document*) (floor *note-picture-limit* 1048576))
               made))
          ((eq why :outside) nil)
          (why (export-note "~a" why))
          (t (export-note "~a: ~a takes PNG and JPEG pictures, not this one" (tuatara.io:native-file-name full)
                          (office-document-called *office-document*))))))

(defun office-media (picture)
  "The name of the picture file PICTURE among the media of the document being
written, put there the first time it is asked for."
  (or (second (assoc picture (office-document-pictures *office-document*) :test #'equal))
      (let ((name (office-media-name picture)))
        (push (cons name (tuatara.io:file-octets picture :limit *note-picture-limit*))
              (office-document-media *office-document*))
        (push (list picture name) (office-document-pictures *office-document*))
        name)))

(defun office-picture (link attributes &key width height asked)
  "The picture LINK leads to, in the document's media, as wide as the width
setting or WIDTH (twentieths of a point) says, or as high as HEIGHT says, else
its own width at 96 pixels an inch but never wider than the text; its file's
name in its place when it cannot be shown (OFFICE-PICTURE-FILE). A picture your
own template ASKED the note for ({{{logo:path}}}) shows from wherever the note
names it, as the PDF export's does."
  (let* ((full (org-export-found-path (org-property link :path)))
         (picture (office-picture-file full asked)))
    (when picture (export-note-kept-picture picture full *office-picture-kinds*))
    (if (null picture)
        (office-words (tuatara.io:native-file-name full))
        (multiple-value-bind (pw ph) (tuatara.io:file-picture-size picture)
          (let* ((sized (and pw ph (plusp pw) (plusp ph)))
                 (pw (if sized pw 400)) (ph (if sized ph 300))
                 (natural (* pw 15))    ; a pixel at 96 to the inch, in twentieths of a point
                 (wanted (or width (office-length (getf attributes :width)) (and height (round (* height pw) ph))))
                 (twips (min (office-document-text-width *office-document*) (or wanted natural))))
            (office-shown-picture *office-document* (office-media picture) twips (/ (* twips ph) pw)))))))

;;; Paragraphs

(defvar *office-paragraph-style* nil
  "The style of the paragraphs being written, or NIL for the normal one.")

(defvar *office-indent* 0
  "How far the paragraphs being written are set in, in twentieths of a point.")

(defvar *office-line-spacing* nil
  "The space between the lines of the paragraphs being written, as a word
processor counts it (1.5); NIL as their style has it.")

(defun office-number-everything (tree)
  "Give each heading of TREE its number, as the PDF numbers them (the annexes
anew, lettered: A, A.1, B), and each captioned table and picture its Table N or Figure N, in
OFFICE-DOCUMENT-NUMBERS, before anything is written, so that a link may name what
comes after it."
  (let ((counters (make-array 9 :initial-element 0)) (annex nil))
    (labels ((walk (node)
               (case (org-node-type node)
                 (headline
                  (unless (org-export-skipped-p node)
                    (let ((level (min 9 (1+ (- (org-property node :level) (org-export-min-level *org-export*))))))
                      (when (and (not annex)
                                 (or (some (lambda (tag) (string-equal tag "appendix")) (org-property node :tags))
                                     (string-equal (org-export-setting node "annex") "yes")))
                        (setf annex t)
                        (setf (gethash node (office-document-numbers *office-document*)) :annex)
                        (fill counters 0))
                      (when (org-export-numbered-p node)
                        (incf (aref counters (1- level)))
                        (fill counters 0 :start level)
                        (setf (gethash node (office-document-numbers *office-document*))
                              (list (format nil "~{~a~^.~}"
                                            (let ((numbers (coerce (subseq counters 0 level) 'list)))
                                              ;; in the annexes the first number a letter, A, A.1, B, as LaTeX letters
                                              ;; them
                                              (if (and annex (<= 1 (first numbers) 26))
                                                  (cons (code-char (+ 64 (first numbers))) (rest numbers))
                                                  numbers)))
                                    (eq (gethash node (office-document-numbers *office-document*)) :annex))))
                      (mapc #'walk (org-node-children node)))))
                 (table (when (getf (org-property node :affiliated) :caption)
                          (setf (gethash node (office-document-numbers *office-document*))
                                (format nil "~a ~d" (export-language-word :table)
                                        (incf (office-document-tables *office-document*))))))
                 (paragraph (when (and (getf (org-property node :affiliated) :caption)
                                       (let ((children (org-node-children node)))
                                         (and (= 1 (length children)) (org-latex-image-link-p (first children)))))
                              (setf (gethash node (office-document-numbers *office-document*))
                                    (format nil "~a ~d" (export-language-word :figure)
                                            (incf (office-document-figures *office-document*))))))
                 (t (mapc #'walk (org-node-children node))))))
      (walk tree))))

(defun office-caption (node kind &key (justify :centre))
  "The caption paragraph of NODE, its Table N or Figure N (OFFICE-NUMBER-EVERYTHING;
KIND :table or :figure) and its #+CAPTION, NODE's bookmark on it, aligned as
JUSTIFY says (centred, or left over a table at the left margin); NIL when it has none."
  (let ((caption (getf (org-property node :affiliated) :caption)))
    (when caption
      (let ((label (gethash node (office-document-numbers *office-document*))))
        (office-paragraph *office-document*
                          (office-marked node
                                         (concatenate 'string
                                                      (office-words (format nil "~a: " label))
                                                      (office-string caption)))
                          :style "Caption" :justify justify :keep-next (eq kind :table))))))

(defun office-text-paragraph (node out)
  "Write the paragraph NODE to OUT: a picture alone in it centred, or
against the margin its position names, with its caption under it; beside
the paragraph after it when its :EXPORT: drawer says beside; else its text,
set as its align says."
  (let* ((children (org-node-children node))
         (alone (org-export-picture-alone-p node)))
    (if (not alone)
        (write-string (office-paragraph *office-document* (office-objects node)
                                        :justify (export-paragraph-align node))
                      out)
        (let* ((attributes (picture-attributes node))
               (beside (org-export-setting node "beside"))
               (text (and beside (org-export-paragraph-after node))))
          (if text
              (let* ((half (floor (office-document-text-width *office-document*) 2))
                     (picture (concatenate 'string
                                           (office-paragraph *office-document*
                                                             (office-picture (first children) attributes
                                                                             :width (- half 200))
                                                             :justify :centre)
                                           (or (office-caption node :figure) "")))
                     (words (office-paragraph *office-document* (office-objects text))))
                (setf (gethash text (org-export-consumed *org-export*)) t)
                (write-string (office-side-by-side *office-document*
                                                   (if (string-equal beside "right")
                                                       (list words picture)
                                                       (list picture words)))
                              out))
              (let ((place (or (export-position node) :centre)))
                (write-string (office-paragraph *office-document* (office-picture (first children) attributes)
                                                :justify place
                                                :keep-next (getf (org-property node :affiliated) :caption))
                              out)
                (write-string (or (office-caption node :figure :justify place) "") out)))))))

;;; Headings: numbered as the PDF numbers them

(defvar *office-contents* '()
  "The headings written, the latest first, for the contents: each (LEVEL NUMBER TITLE BOOKMARK).")

(defun office-headline (headline out)
  "Write HEADLINE and what is under it to OUT: a heading in the style of its
level, its number before it as the PDF has it (the annexes numbered anew,
from a page of their own), its bookmark on it for links and the contents
\(unless its :EXPORT: drawer says contents: no)."
  (unless (org-export-skipped-p headline)
    (let* ((level (min 9 (1+ (- (org-property headline :level) (org-export-min-level *org-export*)))))
           (given (gethash headline (office-document-numbers *office-document*)))
           (annex (or (eq given :annex) (and (consp given) (second given))))
           (number (and (consp given) (first given)))
           (title (with-output-to-string (s)
                    (let ((todo (org-property headline :todo-keyword)))
                      (when (and todo (org-export-option "todo"))
                        (write-string (office-words (format nil "~a " todo) :bold t) s)))
                    (office-objects-between (org-property headline :title) (org-property headline :title-begin)
                                            (org-property headline :title-end) s))))
      (unless (export-setting-no-p headline "contents")
        (push (list level number (office-plain-title (org-property headline :raw-value)) (office-bookmark headline))
              *office-contents*))
      (write-string (office-paragraph *office-document*
                                      (office-marked headline
                                                     (concatenate 'string
                                                                  (if number
                                                                      (office-words (format nil "~a  " number))
                                                                      "")
                                                                  title))
                                      :level level :keep-next t :page-break annex)
                    out)
      (office-with-settings headline out
                            (lambda (s) (dolist (child (org-node-children headline)) (office-element child s)))))))

;;; Lists

(defun office-list-kind (node)
  "How the items of the list NODE are marked: :bullet, :none, :decimal,
:decimal-paren, :lower-letter, :upper-letter, :lower-roman or :upper-roman,
as its :EXPORT: drawer's style says, else as its first bullet is written."
  (let ((style (export-list-style (org-export-setting node "style")))
        (bullet (string-trim '(#\Space #\Tab) (or (org-property (first (org-node-children node)) :bullet) ""))))
    (cond (style (second style))
          ((not (eq (org-property node :type) 'ordered)) :bullet)
          ((zerop (length bullet)) :decimal)
          ((lower-case-p (char bullet 0)) :lower-letter)
          ((upper-case-p (char bullet 0)) :upper-letter)
          ((uiop:string-suffix-p bullet ")") :decimal-paren)
          (t :decimal))))

(defun office-list (node out)
  "Write the plain list NODE to OUT: each item a paragraph marked as the list
is (OFFICE-LIST-KIND), a checkbox before its words, a description's term in
bold; what else an item holds set in under its words."
  (let* ((depth (min 8
                     (count 'plain-list
                            (loop for up = (org-node-parent node) then (org-node-parent up) while up
                                  collect (org-node-type up)))))
         (descriptive (eq (org-property node :type) 'descriptive))
         (first-counter (org-property (first (org-node-children node)) :counter))
         (id (unless descriptive
               (let ((id (+ (office-document-list-base *office-document*)
                            (length (office-document-lists *office-document*)))))
                 (push (list id (office-list-kind node) (if (integerp first-counter) first-counter 1) depth)
                       (office-document-lists *office-document*))
                 id))))
    (dolist (item (org-node-children node))
      (let* ((children (org-node-children item))
             (first (and children (eq (org-node-type (first children)) 'paragraph) (first children)))
             (checkbox (case (org-property item :checkbox) (on "☒ ") (off "☐ ") (trans "☐ ")))
             (tag (org-property item :tag))
             (lead (concatenate 'string (if checkbox (office-words checkbox) "")
                                (if tag (concatenate 'string
                                                     (let ((*office-look* (list* :bold t *office-look*)))
                                                       (office-string tag))
                                                     (office-words " ")) ""))))
        (write-string (office-paragraph *office-document*
                                        (concatenate 'string lead (if first (office-objects first) ""))
                                        :numbering (and id (cons id depth))
                                        :style (or *office-paragraph-style* "ListParagraph"))
                      out)
        (let ((*office-indent* (* 360 (+ depth 2))))
          (dolist (child (if first (rest children) children))
            (office-element child out)))))))

;;; Tables

(defun office-table-widths (node columns special standard overhead text-width table-width)
  "The widths of the COLUMNS of the table NODE, in twentieths of a point, and
the scale its type is set in, NIL for its own size: as its :EXPORT: drawer's
widths say. Else each as wide as its widest cell and OVERHEAD (its margins and a
little to spare) when together they fit in TEXT-WIDTH, widened to it when the
table is given TABLE-WIDTH. Else the columns with words to wrap sharing what the
others leave, as the PDF's do. Still too wide, in smaller type. SPECIAL and
STANDARD are as ORG-EXPORT-TABLE-SHAPE found them."
  (multiple-value-bind (lengths widest wraps) (export-table-measure columns special standard)
    (declare (ignore widest))
    (let* ((widths (export-table-widths node columns))
           (characters (mapcar (lambda (l) (reduce #'max l :initial-value 0)) lengths))
           (natural (mapcar (lambda (n) (+ overhead (* (office-character-width) n))) characters))
           (scale nil))
      (values
       (if widths
           (let* ((given (loop for w in widths
                               for n in natural
                               collect (case w
                                         (:share :share)
                                         (:auto n)
                                         (t (or (office-length w) n)))))
                  (shares (count :share given))
                  (left-over (max 0 (- text-width (reduce #'+ (remove :share given))))))
             (mapcar (lambda (g) (if (eq g :share) (floor left-over (max 1 shares)) g)) given))
           (let* ((total (reduce #'+ natural))
                  (fixed (loop for w in natural for wrap in wraps unless wrap sum w))
                  (wrapping (- total fixed)))
             (when (and (> total text-width) (or (zerop wrapping) (>= fixed text-width)))
               (setf scale
                     (if (<= (+ (* overhead columns) (* (office-character-width) 10/11 (reduce #'+ characters)))
                             text-width) 10/11 9/11)
                     natural (mapcar (lambda (n) (+ overhead (round (* (office-character-width) n scale)))) characters)
                     total (reduce #'+ natural)
                     fixed (loop for w in natural for wrap in wraps unless wrap sum w)
                     wrapping (- total fixed)))
             (cond ((and table-width (<= total text-width))
                    ;; as wide as asked, every column widened as its text is wide
                    (loop with given = 0
                          for (w . more) on natural
                          for share = (if more (floor (* w text-width) total) (- text-width given))
                          do (incf given share)
                          collect share))
                   ((<= total text-width) natural)
                   ((and (plusp wrapping) (< fixed text-width))
                    (loop for w in natural for wrap in wraps
                          collect (if wrap (floor (* w (- text-width fixed)) wrapping) w)))
                   (t (mapcar (lambda (w) (floor (* w text-width) total)) natural)))))
       scale))))

(defun office-table-width (node)
  "The width the width setting of the table NODE gives it, in twentieths of a
point: the text's for full, a length no wider than the text; NIL for none."
  (let ((w (org-export-setting node "width")))
    (and w (if (string-equal w "full")
               (office-document-text-width *office-document*)
               (let ((l (office-length w)))
                 (and l (plusp l) (min l (office-document-text-width *office-document*))))))))

(defun office-table (node out)
  "Write the table NODE to OUT, its caption above it (Table N), its columns as
wide as their text but no wider together than the page, or as the :EXPORT:
drawer's widths say, or sharing the width it gives the table (full, margin to
margin) as their text does. In the middle of the page, or against the margin its
position names. Each aligned as it says or as its numbers are. The rows above
its first rule a header in bold, again at the top of each page unless the drawer
says repeat header: no. The lines its lines setting prints (TABLE-LINES), as the
PDF's are, above, under the header, between its parts and under it as standard.
With the template's table style, the style's unless the drawer gives lines."
  (if (not (eq (org-property node :type) 'org))
      (office-verbatim (org-export-written node (org-node-post-affiliated node)) out)
      (multiple-value-bind (rows special standard cookies columns) (org-export-table-shape node)
        (let* ((document *office-document*)
               (header (export-table-header rows))
               ;; against a margin when asked, or when the template's LaTeX half sets its tables so
               (design (office-document-design document))
               (table-style (getf design :table-style))
               (place (let ((position (or (org-export-setting node "position") (getf design :table-position))))
                        (or (find (export-side position) '(:left :right))
                            (if (and (null position) (office-document-tables-left document)) :left :centre))))
               ;; each cell's margins, as the table's style has them, and a little to spare: a character's
               ;; width when the font's own is not known (bold and capitals wider than the 0.6 taken)
               (overhead (+ (if (= *office-character-ratio* 3/5) (office-character-width) 10)
                            (* 2 (or (and table-style (getf design :cell-margin)) 80))))
               (table-width (office-table-width node))
               ;; the lines asked for, over the template's table style's
               (lines (if (or (null table-style) (org-export-setting node "lines")) (table-lines node) :style))
               (justify (coerce (export-column-alignments node columns special standard cookies) 'vector)))
          (multiple-value-bind (widths scale)
              (office-table-widths node columns special standard overhead
                                   (or table-width (office-document-text-width document)) table-width)
            (write-string (or (office-caption node :table :justify place) "") out)
            (flet ((written (row in-header)
                     (let ((cells (nthcdr (if special 1 0) (org-node-children row)))
                           (*office-look* (append (and in-header (not table-style) (list :bold t))
                                                  (and scale (list :scale scale))
                                                  *office-look*)))
                       (loop for i below columns
                             for cell = (pop cells)
                             collect (office-paragraph document (if cell (office-objects cell) "")
                                                       :style "Compact" :justify (aref justify i)))))
                   ;; under the header, or a rule of the table's own, as the lines say
                   (ruled-p (index next)
                     (and next (eq (org-property next :type) 'rule) (listp lines)
                          (if (eql (1+ index) header) (member :header lines) (member :rules lines))
                          t)))
              (office-write-table document out
                                  :widths widths :place place :lines lines :header header
                                  :repeat (not (export-setting-no-p node "repeat header"))
                                  :rows (loop for (row next) on rows
                                              for index from 0
                                              for in-header = (and header (< index header))
                                              unless (eq (org-property row :type) 'rule)
                                              collect (list in-header (ruled-p index next)
                                                            (written row in-header)))))
            ;; air under the table, as the PDF leaves
            (write-string (office-space document 160) out))))))

;;; Blocks

(defun office-verbatim (value out)
  "Write VALUE, code or an example as it is written, to OUT, a paragraph in the
SourceCode style for each of its lines; nothing for a value all blank."
  (let ((value (string-right-trim '(#\Newline) value)))
    (unless (zerop (length (string-trim '(#\Space #\Tab #\Newline) value)))
      (let* ((lines (uiop:split-string value :separator '(#\Newline)))
             (longest (reduce #'max lines :key #'length))
             (room (- (floor (- (office-document-text-width *office-document*)
                                (* *office-column-gap* (1- *office-columns*)))
                             *office-columns*)
                      220 *office-indent*))
             (asked (or (getf *office-look* :scale) 1))
             ;; lines too long for the column in smaller type, down to 8/11, as the PDF's would fit
             (scale (or (find-if (lambda (s) (<= (* longest (office-character-width) s) room))
                                 (remove-if (lambda (s) (> s asked)) (list asked 10/11 9/11 8/11)))
                        8/11))
             (*office-look* (if (= scale 1) *office-look* (list* :scale scale *office-look*))))
        (dolist (line lines)
          (write-string (office-paragraph *office-document* (office-words line) :style "SourceCode") out))))))

(defun office-with-settings (node out writer)
  "Call WRITER with OUT, what it writes set as NODE's :EXPORT: drawer says of any
element: set in by its indent, in the size of its font, its lines as far apart
as its spacing says, in its number of columns."
  (let ((indent (office-length (org-export-setting node "indent")))
        (spacing (export-line-spacing node))
        (size (org-font-share (org-export-setting node "font")))
        (columns (export-columns node)))
    (let ((*office-indent* (+ *office-indent* (or indent 0)))
          (*office-line-spacing* (or spacing *office-line-spacing*))
          (*office-look* (if size (list* :scale size *office-look*) *office-look*))
          (*office-columns* (or columns *office-columns*)))
      (if columns
          (office-in-columns *office-document* columns writer out)
          (funcall writer out)))))

(defvar *office-landscape* nil
  "True while what is written goes on pages turned sideways (a page: landscape setting).")

(defun office-with-page (node out writer)
  "Call WRITER with OUT, on pages turned sideways when NODE's run of them is
\(ORG-PAGE-RUN): from a page of its own, the text as wide as the page then gives
it, and the pages after upright again."
  (multiple-value-bind (page begins ends) (org-page-run node)
    ;; within pages turned already, as they are
    (if (or (null page) *office-landscape*)
        (funcall writer out)
        (let ((document *office-document*))
          (when begins (write-string (office-page-turn document) out))
          (let* ((*office-landscape* t)
                 (upright (office-document-text-width document))
                 (wide (office-page-text-width document t)))
            (unwind-protect
                 (progn (when wide (setf (office-document-text-width document) wide))
                        (funcall writer out)
                        (when ends (write-string (office-page-turn document) out)))
              (setf (office-document-text-width document) upright)))))))

(defun office-element (node out)
  "Write the element NODE to OUT, set as its :EXPORT: drawer says, a new page
and space before and after it as it says; nothing for one written already as
part of another."
  (unless (gethash node (org-export-consumed *org-export*))
    (call-with-export-breaks
     node out
     (lambda (out)
       (office-with-page node out
                         (lambda (out)
                           (if (eq (org-node-type node) 'headline)
                               (office-headline node out)
                               (office-with-settings node out (lambda (s) (office-element-itself node s)))))))
     :length #'office-length
     :page (lambda (out) (write-string (office-page-break *office-document*) out))
     :space (lambda (out twips) (write-string (office-space *office-document* twips) out)))))

(defun office-elements (node out)
  "Write the elements in NODE to OUT."
  (dolist (child (org-node-children node)) (office-element child out)))

(defun office-element-itself (node out)
  "Write the element NODE to OUT as its kind is written."
  (case (org-node-type node)
    ((org-data section dynamic-block) (office-elements node out))
    (paragraph (office-text-paragraph node out))
    (plain-list (office-list node out))
    (table (office-table node out))
    (src-block (office-verbatim (org-block-code node) out))
    ((example-block fixed-width) (office-verbatim (or (org-property node :value) "") out))
    (quote-block (let ((*office-paragraph-style* "Quote")) (office-elements node out)))
    (center-block (let ((*office-paragraph-style* "Centred")) (office-elements node out)))
    (verse-block (write-string (office-paragraph *office-document*
                                                 (let ((*office-keep-lines* t)) (office-objects node))
                                                 :style "Verse")
                               out))
    ;; a block of its own kind in a style of that name, when the document has it; a signature
    ;; its lines as written, at the foot of its page, the text going on on the next, as the PDF's
    (special-block (let* ((signature (string-equal (org-property node :type) "signature"))
                          (*office-paragraph-style* (string-capitalize (org-property node :type)))
                          (*office-keep-lines* signature))
                     (cond (signature
                            (office-at-foot *office-document* (lambda (out) (office-elements node out)) out)
                            (write-string (office-page-break *office-document*) out))
                           (t (office-elements node out)))))
    (horizontal-rule (write-string (office-rule *office-document*) out))
    (drawer (when (org-export-drawer-printed-p node) (office-elements node out)))
    ;; what is never written: properties, planning, clocks, comments, LaTeX of its own, footnotes' definitions (at their
    ;; references)
    (t nil)))

;;; The document around the text

(defparameter *office-styles*
  `(("Normal" "Normal" "Standard")
    ("Title" "Title" "Title" :next "Normal" :before 480 :after 240 :align :centre :font :sans :bold t :size 40)
    ("Subtitle" "Subtitle" "Subtitle" :align :centre :size 28)
    ("Author" "Author" "Author" :after 0 :align :centre)
    ("Date" "Date" "Date" :after 360 :align :centre)
    ,@(loop for level from 1 to 9
            for size in '(32 28 24 22 22 22 22 22 22)
            collect (list (format nil "Heading~d" level) (format nil "heading ~d" level) (format nil "Heading ~d" level)
                          :next "Normal" :keep t :before (if (= level 1) 360 240) :after 120 :level level
                          :font :sans :bold t :size size))
    ("TOCHeading" "TOC Heading" "Contents Heading" :parent "Heading1" :next "Normal" :level 10)
    ,@(loop for level from 1 to 9
            collect (list (format nil "TOC~d" level) (format nil "toc ~d" level) (format nil "Contents ~d" level)
                          :after 60 :left (* 220 (1- level))))
    ("Caption" "caption" "Caption" :before 120 :after 120 :size 20)
    ("Compact" "Compact" "Table Contents" :before 20 :after 20)
    ("ListParagraph" "List Paragraph" "List Paragraph" :after 60)
    ("SourceCode" "Source Code" "Preformatted Text" :after 0 :line 1 :left 220 :font :mono)
    ("Quote" "Quote" "Quotations" :left 720 :right 720)
    ("Centred" "Centred" "Centred" :align :centre)
    ("Verse" "Verse" "Verse" :left 720)
    ("Signature" "Signature" "Signature" :keep t :before 720 :after 0)
    ("FootnoteText" "footnote text" "Footnote" :after 0 :size 18)
    ("Footer" "footer" "Footer" :after 0 :align :right))
  "The paragraph styles of a document in Tuatara's own look, each (NAME WORD
OPENDOCUMENT . LOOK): NAME, as the walk over a note asks for it, the name Word
shows it by and the one LibreOffice does. LOOK is a plist of what differs from
the text's (*OFFICE-TEXT-LOOK*), or from the style :PARENT names: :NEXT, the
style after it; :BEFORE, :AFTER, :LEFT and :RIGHT, the space around it in
twentieths of a point; :LINE, the space between its lines; :ALIGN; :KEEP, on
the page of what follows it and in one piece; :LEVEL, a heading's, 10 for one
that is in no contents; :FONT, :SANS or :MONO; :BOLD; :SIZE in half points.")

(defparameter *office-text-look* '(:after 160 :line 11/10 :size 22)
  "The look of the text of a document in Tuatara's own look, as *OFFICE-STYLES*
gives a style's.")

(defun office-language ()
  "The language the document being written is in, for the spelling: what the
note's #+LANGUAGE: says (en, de-CH) when it is a language's code, else British
English (en-GB)."
  (let ((language (string-trim " " (or (and *org-export* (org-export-keyword "LANGUAGE")) ""))))
    (if (cl-ppcre:scan "^[A-Za-z]{2,8}(?:-[A-Za-z0-9]{1,8}){0,8}$" language) language *docx-default-language*)))

(defparameter *office-body-mark* (format nil "~c~cBODY~c" (code-char #xD800) (code-char #xD801) (code-char #xD800))
  "What stands for the note's text in a template's XML until the rest is
filled: lone surrogates around a word, which no text read from a file holds.")

(defun office-around-body (xml)
  "XML, a template's text filled, without the mark where the note's text goes
\(*OFFICE-BODY-MARK*), as two strings: what stands before it and what after. With
no such mark NIL, and it is said that the text is left out (EXPORT-NOTE); a second
mark is taken away, and said too."
  (let ((at (search *office-body-mark* xml)))
    (if at
        (let ((after (subseq xml (+ at (length *office-body-mark*)))))
          (values (subseq xml 0 at)
                  (office-without-body
                   after "The template has {{{body}}} more than once: the text is at the first of them alone")))
        (export-note "The template has no {{{body}}} alone in a paragraph: the text is left out"))))

(defun office-without-body (xml words)
  "XML, a template's part filled, with no mark of where the note's text goes
\(*OFFICE-BODY-MARK*); WORDS said of one there was (EXPORT-NOTE)."
  (cond ((search *office-body-mark* xml)
         (export-note "~a" words)
         (cl-ppcre:regex-replace-all *office-body-mark* xml ""))
        (t xml)))

(defparameter *office-body-in-header* "The template has {{{body}}} in a header or footer, where the text is not put"
  "What is said of a template with the note's text in a header or a footer.")

(defun template-condition-of (text)
  "The condition TEXT, a paragraph's or a row's text, opens alone or holds
whole: (NAME KEEP-WHEN-VALUE) for {{{#NAME}}} or {{{^NAME}}}; NIL for none."
  (multiple-value-bind (match groups) (cl-ppcre:scan-to-strings "\\{\\{\\{([#^])([A-Za-z][-\\w]*)\\}\\}\\}" text)
    (and match (list (string-downcase (aref groups 1)) (string= (aref groups 0) "#")))))

(defun office-keep-rows (xml row text-of)
  "XML, a template's part, with each table row (an element called ROW, its words
as TEXT-OF, a function of its XML, gives them) holding a condition, {{{#NAME}}} or {{{^NAME}}}
with its {{{/NAME}}}, kept when it holds or taken away."
  (xml-replace-elements
   xml row
   (lambda (row-xml)
     (let* ((text (funcall text-of row-xml))
            (condition (template-condition-of text)))
       (and (or (null condition)
                (not (search (format nil "{{{/~a}}}" (first condition)) text :test #'char-equal))
                (eq (second condition) (office-has-value-p (first condition))))
            row-xml)))))

(defun office-without-empty-tables (xml table row)
  "XML, a template's part, without the elements called TABLE that hold none called
ROW, as no office program opens one: a condition may have taken all of them. O(XML)."
  (let* ((opening (cl-ppcre:create-scanner (format nil "<~a[\\s>]" table))) (closing (format nil "</~a>" table))
         (row (cl-ppcre:create-scanner (format nil "<~a[\\s>/]" row)))
         (next-row (cl-ppcre:scan row xml)) (from 0) (kept '()))
    (loop for open = (cl-ppcre:scan opening xml) then (cl-ppcre:scan opening xml :start (1+ open))
          while open
          do (when (and next-row (< next-row open)) (setf next-row (cl-ppcre:scan row xml :start open)))
             (let ((close (search closing xml :start2 open)))
               (when (and close (or (null next-row) (< close next-row)))
                 (push (subseq xml from open) kept)
                 (setf from (+ close (length closing))))))
    (if kept (format nil "~{~a~}" (reverse (cons (subseq xml from) kept))) xml)))

(defun office-outermost-elements (xml names)
  "The elements of XML called one of NAMES that stand in no other of them, in order, each (BEGIN . END)."
  (let ((past 0))
    (loop for element in (sort (loop for name in names append (xml-elements xml name)) #'< :key #'car)
          when (>= (car element) past)
            collect element and do (setf past (cdr element)))))

(defun office-element-parents (xml elements)
  "Where the element around each of ELEMENTS of XML, conses of where one begins
and ends in order, itself begins: a table by where the element begins, with NIL
for one that stands in no other."
  (let ((parents (make-hash-table)) (open '()) (left elements))
    (block passed
      (office-map-tokens
       xml
       (lambda (start end kind)
         (declare (ignore end))
         (when (null left) (return-from passed))
         (when (member kind '(:open :empty))
           (when (= start (car (first left)))
             (setf (gethash start parents) (first open))
             (pop left)))
         (case kind
           (:open (push start open))
           (:close (pop open))))))
    parents))

(defun office-keep-blocks (xml paragraphs words-of)
  "XML, a template's part, with each run of paragraphs between a paragraph
holding only {{{#NAME}}} (or {{{^NAME}}}) and one holding only {{{/NAME}}} kept
when it holds or taken away, the two marks' paragraphs taken away; so too those
of a text box within a paragraph, by themselves. PARAGRAPHS names their elements,
and WORDS-OF, a function of the XML of one, gives its own words. Two marks go
together only where they stand side by side, in one cell, box or control: taking
away what is between others would break the document, so it is kept, and that is
said (EXPORT-NOTE)."
  (let* ((elements (office-outermost-elements xml paragraphs))
         (texts (mapcar (lambda (e) (string-trim *blank-characters* (funcall words-of (subseq xml (car e) (cdr e)))))
                        elements))
         (all (coerce elements 'vector))
         (parents (if (some (lambda (text) (uiop:string-prefix-p "{{{/" text)) texts)
                      (office-element-parents xml elements)
                      (make-hash-table)))
         ;; the numbers of the paragraphs that end each condition within one element, and anywhere, those
         ;; already passed taken off
         (ends (let ((table (make-hash-table :test 'equalp)))
                 (loop for text in texts
                       for (begin) in elements
                       for i from 0
                       when (uiop:string-prefix-p "{{{/" text)
                         do (push i (gethash (cons (gethash begin parents) text) table))
                            (push i (gethash text table)))
                 (loop for key being the hash-keys of table using (hash-value numbers)
                       do (setf (gethash key table) (reverse numbers)))
                 table))
         (openings (mapcar (lambda (name) (concatenate 'string "<" name)) paragraphs))
         ;; what is written in place of the paragraphs from one position to another, each (BEGIN END . XML)
         (changes '()))
    (loop for (begin . end) in elements
          for text in texts
          for i from 0
          do (multiple-value-bind (match groups)
                 (cl-ppcre:scan-to-strings "^\\{\\{\\{([#^])([A-Za-z][-\\w]*)\\}\\}\\}$" text)
               (when match
                 (let* ((name (string-downcase (aref groups 1)))
                        (closing (format nil "{{{/~a}}}" name))
                        (last (flet ((next (key)
                                       (loop while (and (gethash key ends) (<= (first (gethash key ends)) i))
                                             do (pop (gethash key ends)))
                                       (first (gethash key ends))))
                                (or (next (cons (gethash begin parents) closing))
                                    (when (next closing)
                                      (export-note "The template's condition ~a ends in another cell, box or control ~
than it begins in: all that stands between is in the document"
                                                   text)
                                      nil)))))
                   (when last
                     (let ((closed (aref all last)))
                       (if (eq (string= (aref groups 0) "#") (office-has-value-p name))
                           (progn (push (list* begin end "") changes)
                                  (push (list* (car closed) (cdr closed) "") changes))
                           ;; all from the opening mark's paragraph to the closing one's
                           (push (list* begin (cdr closed) "") changes)))))))
             (multiple-value-bind (inner inner-end) (xml-element-inner xml (cons begin end))
               (when (some (lambda (opening) (search opening xml :start2 inner :end2 inner-end)) openings)
                 (push (list* inner inner-end (office-keep-blocks (subseq xml inner inner-end) paragraphs words-of))
                       changes))))
    (with-output-to-string (out)
      (let ((p 0))
        (loop for (begin end . new) in (stable-sort (nreverse changes) #'< :key #'car)
              when (>= begin p)
                do (write-string xml out :start p :end begin)
                   (write-string new out)
                   (setf p end))
        (write-string xml out :start p)))))

(defun office-field (name way &key height width)
  "What the place NAME (read WAY, :TEXT, :RAW or :PATH) of a template stands for
in the note being written, as the document's format writes it; NIL when it has
no value. A picture is as HEIGHT or WIDTH (twentieths of a point) say, when
given."
  (let* ((key (string-upcase name))
         (values (cond ((string= name "title") (list (org-export-title)))
                       ((string= name "author") (let ((author (org-export-author))) (and author (list author))))
                       ((string= name "date") (and (org-export-option "date") (org-export-keyword-all "DATE")))
                       ((string= name "created") (list (org-export-created)))
                       (t (org-export-keyword-all key))))
         (values (remove-if (lambda (v) (or (null v) (zerop (length (string-trim '(#\Space #\Tab) v))))) values))
         ;; a date control's place: a date given written as the control asks
         (values (if *template-date-format*
                     (mapcar (lambda (v) (multiple-value-bind (y m d) (template-date-parts v)
                                           (if y (template-format-date *template-date-format* y m d) v)))
                             values)
                     values)))
    (org-refuse-hidden-as-written name way values)
    ;; a picture the note names from where it may not come: its place and its conditions empty
    (when (member name (org-export-refused *org-export*) :test #'string=)
      (setf values '()))
    (flet ((lines (function)
             (with-output-to-string (s)
               (loop for (value . more) on values
                     do (write-string (funcall function (string-trim '(#\Space #\Tab) value)) s)
                     (when more (write-string (office-line-break *office-document*) s))))))
      (when values
        (ecase way
          (:text (lines #'office-string))
          (:raw (lines #'office-words))
          (:path (let* ((path (template-picture-path (first values)))
                        (written (and path (format nil "[[file:~a]]" path)))
                        (link (and written
                                   (first (org-node-children
                                           (let ((tree (org-parse written)) (found nil))
                                             (org-walk-tree tree
                                                            (lambda (n)
                                                              (when (and (null found) (eq (org-node-type n) 'paragraph))
                                                                (setf found n))))
                                             found))))))
                   (and link (let ((*org-export-text* written))
                               (office-picture link '() :height height :width width :asked t))))))))))

(defun office-place (text)
  "The place TEXT is (TEMPLATE-PLACE), not a condition's mark, as NAME, WAY
\(:TEXT, :RAW or :PATH), as a third value the picture's size, (:HEIGHT
TWIPS) or (:WIDTH TWIPS), and as a fourth the date's pattern; NIL for one
that is no such place."
  (let ((place (template-place text :whole t)))
    (and place (null (getf place :condition))
         (values (getf place :name) (getf place :way)
                 (let ((size (getf place :size)))
                   (and size (list (first size) (office-length (second size)))))
                 (getf place :date)))))

(defun office-has-value-p (name)
  "True when the note being written gives the place NAME a value (asked as
text: nothing printed, so a hidden name in it is no matter)."
  (and (office-field name :text) t))

(defun office-template-edits (words &optional (date-format-at (constantly nil)))
  "What stands for the places and conditions in WORDS, a paragraph's of a template,
as OFFICE-MAP-EDITS takes it. DATE-FORMAT-AT, a function of a position in WORDS,
gives the format a date written there takes when its place names none, or NIL. A
condition whose end is elsewhere, kept or not by its row or run of paragraphs
already (OFFICE-KEEP-ROWS), has its mark alone dropped."
  (let ((edits '()) (p 0))
    (flet ((up-to (start) (when (< p start) (push (list p start "") edits))))
      (map-template-spans words
                          (lambda (start end)
                            (up-to start)
                            (setf p end))
                          (lambda (place start)
                            (up-to start)
                            (let ((*template-date-format* (or (getf place :date) (funcall date-format-at start)))
                                  (size (getf place :size)))
                              (setf p (+ start (getf place :end)))
                              (push (list start p
                                          (or (apply #'office-field (getf place :name) (getf place :way)
                                                     (and size (list (first size) (office-length (second size)))))
                                              ""))
                                    edits)))
                          #'office-has-value-p :unclosed :skip)
      (up-to (length words)))
    (nreverse edits)))

(defun org-office-document (document text file writer)
  "TEXT, an Org document from FILE (or NIL), written as DOCUMENT, a new
OFFICE-DOCUMENT: read as the enhanced PDF export reads it (its macros expanded,
what redact hides, and protect with #+OPTIONS: protect:t, never in it, its
:EXPORT: drawers' settings), then
WRITER called with its parse and its directory to write it. Returns what WRITER
returns, the file's octets; as a second value where #+EXPORT_FILE_NAME says to
write it, a full name ending in the export's type, or NIL; as a third what else
to say of it, a list of sentences."
  (with-org-export-reading (expanded tree directory) (text file :enhanced t
                                                           :format (office-document-back-end document))
    (let ((*office-base-size* *office-base-size*)
          (*office-character-ratio* *office-character-ratio*)
          (*office-document* document)
          (*office-contents* '())
          (*office-look* '())
          (*office-paragraph-style* nil)
          (*office-indent* 0))
      (values (funcall writer tree directory)
              (let ((tex (org-export-file-name text file)))
                (and tex (replaced-type tex (string-downcase (office-document-back-end document)))))
              (reverse (org-export-notes *org-export*))))))
