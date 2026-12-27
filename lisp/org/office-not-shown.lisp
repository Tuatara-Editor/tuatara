;;;; lisp/org/office-not-shown.lisp --- The words of an office file that its note does not show, by their parts.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; An office file holds words its page never shows: what a pivot table kept,
;;;; the tip of a link, a slide's layout. The note names the parts that hold
;;;; them, a part it does not read by its name alone, one it reads with how
;;;; many of each kind it leaves out.

(in-package #:tuatara.defaults)

;;; The same content more than one way

(defparameter *office-alternate-attributes* '("alt" "title" "o:title" "descr" "string")
  "The attributes that hold words of a drawing.")

(defun office-drawn-pieces (node)
  "The words of NODE, content of a Word document, a slide or a sheet, a list of
strings: of each paragraph, and of each attribute that describes a drawing; and as a
second value how many elements and pieces of text were gone through."
  (let ((pieces '()) (paragraph '()) (walked 0))
    (labels ((end-paragraph ()
               (when paragraph
                 (push (format nil "~{~a~}" (nreverse paragraph)) pieces)
                 (setf paragraph '())))
             (walk (n)
               (when (zerop (mod (incf walked) 4096)) (office-check-stop))
               (when (consp n)
                 (loop for (name . value) in (second n)
                       when (member name *office-alternate-attributes* :test #'string=)
                         do (push value pieces))
                 (let ((local (xml-local-name n)))
                   (cond ((member local '("t" "delText" "instrText" "delInstrText") :test #'equal)
                          (push (xml-all-text n) paragraph))
                         ((equal local "p") (end-paragraph) (mapc #'walk (xml-children n)) (end-paragraph))
                         (t (mapc #'walk (xml-children n))))))))
      (walk node)
      (end-paragraph))
    (values (nreverse pieces) walked)))

(defparameter *office-alternate-work* 10000000
  "The most letters, those looked through again counted again, an office file's
drawings are gone through for words another way to show them has alone, eight
elements or 64 characters gone through as one more: past it the note says that they
were not compared.")

(defun office-alternate-spend (letters)
  "Count LETTERS more of *OFFICE-ALTERNATE-WORK* as gone through in the file being
read; true while there is some left. Ends the reading when it is asked to stop."
  (office-check-stop)
  (<= (incf (gethash :alternate-work (office-reading-parts *office-reading*) 0) letters) *office-alternate-work*))

(defun letters-within-p (sought text)
  "True when the string SOUGHT, not empty, stands in TEXT. Complexity: O(both
lengths), whatever they hold, so that no text makes it slow."
  (declare (type (simple-array character (*)) sought text) (optimize speed (sb-ext:inhibit-warnings 3)))
  (let* ((n (length sought)) (at 0)
         ;; for each place in SOUGHT, how much of its beginning ends there too
         (back (make-array n :element-type 'fixnum :initial-element 0)))
    (declare (type fixnum n at))
    (flet ((after (at c)
             (declare (type fixnum at))
             (loop while (and (plusp at) (char/= c (schar sought at))) do (setf at (aref back (1- at))))
             (if (char= c (schar sought at)) (1+ at) at)))
      (loop for i of-type fixnum from 1 below n do (setf (aref back i) (setf at (after at (schar sought i)))))
      (setf at 0)
      (loop for c across text
            do (setf at (after at c))
            thereis (= at n)))))

(defun office-alternate-words (alternate shown)
  "The words the other ways ALTERNATE, an mc:AlternateContent, has to show its
content hold and SHOWN, the one the note has or NIL, does not, as one string, or
NIL: what an older program shows and a newer one never does. Blanks and marks
make no difference. As a second value what is to be said of those not compared,
past *OFFICE-ALTERNATE-WORK*, or NIL. Complexity: O(its text), and the work so bounded."
  (flet ((letters (text) (coerce (remove-if-not #'alphanumericp text) '(simple-array character (*)))))
    (let ((others (remove-if (lambda (option) (or (stringp option) (eq option shown))) (xml-children alternate))))
      (cond ((null others) nil)
            ((not (office-alternate-spend 1)) (values nil "words not compared with what is shown"))
            (t (let ((pieces '()) (known (make-hash-table :test 'equal)) (words '()) (uncompared 0))
                 (flet ((drawn (option)
                          (multiple-value-bind (held walked) (office-drawn-pieces option)
                            ;; one within another is gone through again for each, though it has no letter
                            (office-alternate-spend (floor (+ (* 8 walked) (reduce #'+ held :key #'length)) 64))
                            held)))
                   (setf pieces (delete "" (mapcan #'drawn others) :key #'letters :test #'string=))
                   (when pieces
                     (let ((all (letters (with-output-to-string (s)
                                           (dolist (piece (and shown (drawn shown)))
                                             (setf (gethash (letters piece) known) t)
                                             (write-string piece s))))))
                       (office-alternate-spend (length all))
                       (dolist (piece pieces)
                         (let ((letters (letters piece)))
                           (cond ((gethash letters known))
                                 ((not (office-alternate-spend (+ (length letters) (length all)))) (incf uncompared))
                                 ((letters-within-p letters all))
                                 (t (setf (gethash letters known) t)
                                    (push (string-trim *blank-characters* piece) words))))))))
                 (values (and words (format nil "~{~a~^; ~}" (nreverse words)))
                         (and (plusp uncompared)
                              (format nil "~:d paragraph~:p not compared with what is shown" uncompared)))))))))

(defun office-alternate-shown (alternate)
  "The one of the ways ALTERNATE, an mc:AlternateContent, has to show its content
that a note of a workbook or a presentation has: the first, what a program that
reads it shows; NIL for none."
  (or (first (xml-local-children alternate "Choice")) (first (xml-local-children alternate "Fallback"))))

;;; Kinds of words a part holds

(defun office-words-p (text)
  "True when TEXT, a string or NIL, has a letter or a digit."
  (and text (find-if #'alphanumericp text) t))

(defun office-quoted-words-p (element)
  "True when the text of ELEMENT, a formula or a condition, has words in quotes."
  (and (cl-ppcre:scan "\"[^\"]*[^\\W_]" (xml-all-text element *office-value-length-limit*)) t))

(defun office-named-by-hand-p (name)
  "True when NAME, what a file calls a slide, is one a person gave: not page1 or Slide 1, nor one a program made up."
  (and (office-words-p name) (not (cl-ppcre:scan "\\A[^\\W\\d]+[ _]?\\d+\\z" name))))

(defun office-kinds-table (rows)
  "A table of ROWS, each (ELEMENT WHEN ONE MORE), by ELEMENT, the name of an XML
element: such an element holds words the note leaves out, one called ONE, more
MORE, when WHEN is true of it, a function; or, for a list, when one of the
attributes it names has a word, or for :TEXT in it, the element's own text. With ONE
NIL the function gives what the element holds, a list of (ONE MORE)."
  (let ((table (make-hash-table :test 'equal)))
    (loop for (element . row) in (reverse rows) do (push row (gethash element table)))
    table))

(defparameter *ooxml-kinds-not-shown*
  (let ((tip '(("tooltip") "link tip" "link tips")))
    (office-kinds-table
     `(("hyperlink" ,@tip) ("hlinkClick" ,@tip) ("hlinkHover" ,@tip) ("hlinkMouseOver" ,@tip)
       ("dataValidation" ("promptTitle" "prompt" "errorTitle" "error") "validation prompt" "validation prompts")
       ("dataValidation" office-quoted-words-p "validation list" "validation lists")
       ("cfRule" ,(lambda (rule) (or (office-words-p (xml-attribute rule "text")) (office-quoted-words-p rule)))
                 "format rule with words" "format rules with words")
       ("numFmt" ,(lambda (format) (cl-ppcre:scan "\"[^\"]*[^\\W\\d_]" (or (xml-attribute format "formatCode") "")))
                 "number format with words" "number formats with words")
       ("scenario" ("name" "comment" "user") "scenario" "scenarios")
       ("protectedRange" ("name") "protected range's name" "protected ranges' names")
       ("definedName" ("comment" "description" "customMenu" "help" "statusBar")
                      "defined name's description" "defined names' descriptions")
       ("rPh" (:text) "reading of a cell's words" "readings of cells' words")
       ("fileSharing" ("userName") "name of who locked it" "names of who locked it")
       ("customWorkbookView" ("name") "view's name" "views' names")
       ("connection" ("description" "sourceFile") "data connection's description" "data connections' descriptions")
       ,@(loop for element in '("dbPr" "olapPr" "webPr" "textPr" "oledbPr")
               collect `(,element ("connection" "command" "localConnection" "url" "post" "sourceFile")
                                  "data connection's address or command" "data connections' addresses or commands"))
       ;; of another workbook, in its own part
       ("cell" (:text) "value kept of another workbook" "values kept of another workbook")
       ("sheetName" ("val") "sheet's name of another workbook" "sheets' names of another workbook")
       ("value" (:text) "value kept of a link" "values kept of a link")
       ("ddeItem" ("name") "linked item's name" "linked items' names")
       ("oleItem" ("name") "linked item's name" "linked items' names")
       ("section" ("name") "section's name" "sections' names")
       ("custShow" ("name") "custom show's name" "custom shows' names")
       ("cSld" ,(lambda (slide) (office-named-by-hand-p (xml-attribute slide "name")))
               "slide's own name" "slides' own names")
       ("AlternateContent" ,(lambda (alternate)
                              (multiple-value-bind (words uncompared)
                                  (office-alternate-words alternate (office-alternate-shown alternate))
                                (append (and words '(("drawing with other words for older programs"
                                                      "drawings with other words for older programs")))
                                        (and uncompared '(("drawing not compared" "drawings not compared"))))))
                           nil nil))))
  "The kinds of words an Excel workbook or a PowerPoint presentation holds in the
parts its note reads and that the note leaves out (OFFICE-KINDS-TABLE).")

(defun office-not-shown-in (node kinds)
  "What NODE, an XML tree the note reads, holds of KINDS (OFFICE-KINDS-TABLE), in the
order met, each (COUNT ONE MORE). Complexity: O(its elements and text), each text
looked at once however many elements it is in."
  (let ((found '()) (walked 0))
    (labels ((entry-of (one more)
               ;; the count of a kind, begun at 0 when it is first met
               (or (find one found :key #'second :test #'string=) (first (push (list 0 one more) found))))
             (holds-p (element when)
               (if (listp when)
                   (some (lambda (where) (and (stringp where) (office-words-p (xml-attribute element where)))) when)
                   (funcall when element)))
             (walk (n text-p)
               ;; with TEXT-P whether N has a word in its text
               (if (stringp n)
                   (and text-p (office-words-p n))
                   (let ((waiting '()) (words-p nil))
                     (when (zerop (mod (incf walked) 4096)) (office-check-stop))
                     (loop for (when one more) in (or (gethash (xml-name n) kinds)
                                                      (and (find #\: (xml-name n)) (gethash (xml-local-name n) kinds)))
                           for held = (holds-p n when)
                           do (cond (held (loop for (one more) in (if one (list (list one more)) held)
                                                do (incf (first (entry-of one more)))))
                                    ((and (listp when) (member :text when)) (push (entry-of one more) waiting))))
                     (dolist (child (xml-children n))
                       (when (walk child (or text-p waiting)) (setf words-p t)))
                     (when words-p (dolist (entry waiting) (incf (first entry))))
                     words-p))))
      (when node (walk node nil)))
    (delete 0 (nreverse found) :key #'first)))

(defun office-elements-read (node name shown &key outermost)
  "Every element called NAME, with its prefix or without, in NODE and under it, in
order, but for those in a way an mc:AlternateContent has to show its content that is
not the one the note has, what SHOWN, a function of it, gives. With OUTERMOST true
none of one within another."
  (let ((found '()))
    (labels ((walk (n)
               (when (consp n)
                 (let* ((local (xml-local-name n)) (named-p (or (string= local name) (string= (xml-name n) name))))
                   (when named-p (push n found))
                   (cond ((and named-p outermost))
                         ((string= local "AlternateContent") (walk (funcall shown n)))
                         (t (mapc #'walk (xml-children n))))))))
      (walk node))
    (nreverse found)))

;;; Parts

(defun office-xml-part-names (main)
  "The names of the parts of the file being read that are XML, MAIN, its main
part, first. What a part is called, what type it is given and how relations lead
to it say nothing of it (OFFICE-PART-XML-P); the relations and the content types
themselves are left out."
  (loop for name in (cons main (remove main (mapcar (lambda (entry) (getf entry :name))
                                                    (office-reading-entries *office-reading*))
                                       :test #'string-equal))
        when (and (not (cl-ppcre:scan (concatenate 'string "(?i)/\\z|_rels/[^/]*\\.rels\\z|"
                                                   "\\A(?:\\(\\S+\\) )?\\[Content_Types\\]\\.xml\\z")
                                      name))
                  (office-part-xml-p name))
          collect name))

(defun office-drawing-of-shown-p (part text)
  "True when PART of the file being read, whose text is TEXT, is the picture
stored of a diagram, and its words are all among those of the diagrams and charts
shown."
  (and (cl-ppcre:scan "<(?:\\w+:)?drawing\\s[^<>]*drawing/2008/diagram" text)
       (not (search "wordprocessingml" text))
       (let ((known (make-hash-table :test 'equal)))
         (loop for (words) being the hash-values of (office-reading-graphic-words *office-reading*)
               do (dolist (word words) (setf (gethash word known) t)))
         (every (lambda (word) (gethash word known)) (office-part-words part)))))

(defparameter *ooxml-furniture-parts*
  '("theme" "themeOverride" "styleSheet" "presentationPr" "viewPr" "tblStyleLst" "calcChain" "metadata" "layoutDef"
    "colorsDef" "styleDef" "chartStyle" "colorStyle" "clrMap")
  "The first elements of the parts of a workbook or a presentation that say how
things look and hold no text: their names are those of the program that wrote them.")

(defparameter *ooxml-word-attributes*
  '("name" "displayName" "caption" "v" "title" "prompt" "description" "tooltip" "comment" "alias" "userName" "text"
    "formula" "sourceName" "sourceFile")
  "The attributes that hold words for people to read in the parts of a workbook or
a presentation its note does not read, beside those ending in Caption.")

(defun map-tag-attributes (function text start)
  "Call FUNCTION with where the name and the value of each attribute of the tag of
XML TEXT beginning at START begin and end, four places. Returns where the tag
ends, past its > or at TEXT's end. Complexity: O(the tag)."
  (let ((n (length text)) (i (1+ start)) (name nil) (name-end nil))
    (flet ((blank-p (c) (find c *blank-characters*)))
      (loop
        (when (>= i n) (return n))
        (let ((c (char text i)))
          (cond ((char= c #\>) (return (1+ i)))
                ((or (char= c #\") (char= c #\'))
                 (let ((end (or (position c text :start (1+ i)) n)))
                   (when (and name name-end) (funcall function name name-end (1+ i) end))
                   (setf name nil name-end nil i (min n (1+ end)))))
                ((char= c #\=) (when name (setf name-end (or name-end i))) (incf i))
                ((blank-p c) (when (and name (null name-end)) (setf name-end i)) (incf i))
                (t (when (or (null name) name-end) (setf name i name-end nil)) (incf i))))))))

(defun ooxml-text-holds-words-p (text)
  "True when TEXT, that of a part of a workbook or a presentation, holds a word for
people to read: text, a name, a title, a value kept; in a part that only says how
things look (*OOXML-FURNITURE-PARTS*), text alone. What an old drawing says of its
shapes, numbers and flags, is none. Complexity: O(TEXT)."
  (let ((n (length text)) (i 0) (furniture-p nil) (begun-p nil))
    (labels ((words-p (start end) (find-if #'alphanumericp text :start start :end end))
             (local-start (start end)
               (let ((colon (position #\: text :start start :end end))) (if colon (1+ colon) start)))
             (named-p (start end names)
               (let ((start (local-start start end)))
                 (find-if (lambda (name) (and (= (length name) (- end start)) (string-at-p name text start end)))
                          names)))
             (past (closing from)
               (let ((at (search closing text :start2 (min n from)))) (if at (+ at (length closing)) n)))
             (quiet-text-p (start end)
               ;; before the end of an old drawing's own element a number or a flag; of a chart's style a width
               (or (and (< (+ end 3) n) (string-at-p "</" text end) (char= (char text (+ end 3)) #\:)
                        (find (char text (+ end 2)) "xvo")
                        (let ((value (string-trim *blank-characters* (subseq text start end))))
                          (or (every (lambda (c) (find c "-0123456789,. ")) value)
                              (member value '("true" "false" "t" "f") :test #'string-equal))))
                   (and furniture-p (string-at-p "</" text end)
                        (let ((stop (position #\> text :start end)))
                          (and stop (named-p (+ end 2) stop '("lineWidthScale")))))))
             (tag-holds-words-p (start)
               ;; the tag at START, and where it ends
               (let* ((name-end (or (position-if (lambda (c) (or (find c "/>") (find c *blank-characters*))) text
                                                 :start (1+ start))
                                    n))
                      (item-p (named-p (1+ start) name-end '("item" "tag")))
                      (found nil))
                 (unless (or begun-p (find (char text (min (1- n) (1+ start))) "!?"))
                   (setf begun-p t furniture-p (named-p (1+ start) name-end *ooxml-furniture-parts*)))
                 (let ((end (map-tag-attributes
                             (lambda (name name-end value value-end)
                               (when (and (not found) (not furniture-p)
                                          (or (named-p name name-end *ooxml-word-attributes*)
                                              (and (> (- name-end name) 7) (string-at-p "Caption" text (- name-end 7)))
                                              (and item-p (named-p name name-end '("val"))))
                                          (words-p value value-end))
                                 (setf found t)))
                             text start)))
                   (values found end)))))
      (loop
        (let ((tag (or (position #\< text :start i) n)))
          (when (and (words-p i tag) (not (quiet-text-p i tag))) (return t))
          (when (>= tag (1- n)) (return nil))
          (cond ((string-at-p "<!--" text tag) (setf i (past "-->" (+ tag 4))))
                ((string-at-p "<?" text tag) (setf i (past "?>" (+ tag 2))))
                ((string-at-p "<![CDATA[" text tag)
                 (let ((end (past "]]>" (+ tag 9))))
                   (when (words-p (+ tag 9) end) (return t))
                   (setf i end)))
                (t (multiple-value-bind (words-p end) (tag-holds-words-p tag)
                     (when words-p (return t))
                     (setf i end)))))))))

(defun ooxml-read-part (name &rest roots)
  "The part NAME of the workbook or presentation being read, as OFFICE-READING-PART
gives it, read for the words the note takes from a part whose first element is one
of ROOTS (*OOXML-TEXT-TAKEN*); given as something else, none is taken from it."
  (let ((entry (and name (office-entry name))) (parts (office-reading-parts *office-reading*)))
    (when entry
      (let ((key (list :read-as (getf entry :name))))
        (setf (gethash key parts) (union roots (gethash key parts) :test #'string=)))
      (office-reading-part name))))

(defun ooxml-cell-place (cell root)
  "Where the text of CELL, a cell of a sheet, stands (*OOXML-TEXT-TAKEN*): the note
shows the string of its own of one, the value of another."
  (declare (ignore root))
  (let ((type (xml-attribute cell "t")))
    (cond ((equal type "inlineStr") :own-string) ((equal type "b") :truth-cell) (t :cell))))

(defun ooxml-shape-place (shape root)
  "Where the text of SHAPE of a slide, its notes or a sheet's drawing, whose first
element is ROOT, stands (*OOXML-TEXT-TAKEN*): a notes page's number is not shown, nor
is what a sheet's drawing calls a title."
  (cond ((and (equal root "notes") (equal (slide-placeholder shape) "sldNum")) :plain)
        ((and (equal root "wsDr") (slide-title-p shape)) :lost)
        (t :shape)))

(defun ooxml-frame-place (frame root)
  "Where the text of FRAME, one of a slide or a sheet's drawing, stands
\(*OOXML-TEXT-TAKEN*): of a chart's or a diagram's the note has the other part's words."
  (declare (ignore root))
  (let ((uri (xml-attribute (office-graphic-data frame) "uri")))
    (if (and uri (cl-ppcre:scan "/(?:chart|diagram)\\z" uri)) :lost :start)))

(defun ooxml-comment-place (comment root)
  "Where the text of COMMENT, one on a slide, stands (*OOXML-TEXT-TAKEN*): in its
text, or in its paragraphs when it has none."
  (declare (ignore root))
  (if (xml-local-children comment "text") :old-comment :comment))

(defparameter *ooxml-text-taken*
  (let ((table (make-hash-table :test 'equal))
        (string '((:string "t" :taken) (:string "r" :run) (:run "t" :taken) (:any "rPh" :taken)))
        (chart '((:any "a:p" :chart-paragraph) (:chart-paragraph "a:t" :taken)
                 (:any "c:strCache" :names) (:names "c:v" :taken)
                 (:any "c:numCache" :numbers) (:numbers "c:v" :plain))))
    (loop for (roots . rows)
            in `((("worksheet" "chartsheet" "dialogsheet" "macrosheet")
                  (:any "row" :row) (:row "c" ooxml-cell-place) (:cell "v" :taken :once) (:cell "f" :taken :once)
                  (:truth-cell "v" :truth :once) (:truth-cell "f" :taken :once)
                  (:own-string "is" :string :once) (:own-string "f" :taken :once)
                  (:root "headerFooter" :header :once)
                  ,@(loop for (element) in '(("oddHeader") ("evenHeader") ("firstHeader") ("oddFooter") ("evenFooter")
                                             ("firstFooter"))
                          collect (list :header element :taken))
                  ,@string)
                 (("sst") (:any "si" :string) ,@string)
                 (("comments") (:any "author" :taken) (:any "comment" :note) (:note "text" :string :once) ,@string)
                 (("ThreadedComments") (:any "threadedComment" :note) (:note "text" :taken :once))
                 (("cmLst") (:any "cm" ooxml-comment-place) (:old-comment "text" :taken :once)
                            (:comment "p" :paragraph) (:paragraph "t" :taken))
                 (("wsDr" "sld" "notes")
                  (:start "sp" ooxml-shape-place) (:shape "p" :paragraph) (:paragraph "t" :taken)
                  (:start "tbl" :table) (:table "tr" :table-row) (:table-row "tc" :shape)
                  (:start "graphicFrame" ooxml-frame-place) (:start "pic" :lost))
                 (("chartSpace") ,@chart)
                 (("dataModel") ,@chart)
                 (("workbook") (:any "definedName" :taken))
                 (("presentation"))
                 ;; what a link kept is counted by its kind
                 (("externalLink") (:any "cell" :taken) (:any "value" :taken))
                 (("styleSheet")) (("connections")) (("personList")) (("cmAuthorLst")) (("authorLst"))
                 (("Properties")
                  ,@(loop for element in '("Company" "Manager" "Application" "Template" "HyperlinkBase" "TotalTime"
                                           "Slides")
                          collect (list :root element :taken :once))
                  ;; the names of the sheets, slides and fonts, and the size of a slide in words
                  (:root "TitlesOfParts" :taken) (:root "HeadingPairs" :taken) (:root "PresentationFormat" :taken)
                  (:root t :plain))
                 (("coreProperties")
                  ,@(loop for element in '("dc:title" "dc:subject" "dc:creator" "cp:lastModifiedBy" "dcterms:created"
                                           "dcterms:modified" "cp:lastPrinted" "cp:revision" "cp:keywords"
                                           "dc:description")
                          collect (list :root element :taken :once))
                  (:root t :taken)))
          do (let ((by-name (make-hash-table :test 'equal)))
               (loop for (place name to once) in rows do (push (list place to once) (gethash name by-name)))
               (dolist (root roots) (setf (gethash root table) by-name))))
    table)
  "Where the note of a workbook or a presentation takes text from in a part, by the
part's first element: a table from the name of an element, T for any other, to a
list of (PLACE TO ONCE), what stands in such an element in PLACE standing in TO, or
in what TO, a function of the element and the part's first element's name, gives.
In :TAKEN all text is shown, or told in another way; in :PLAIN numbers and flags
need no telling, in :TRUTH a truth value. :ANY is any place, :ROOT the first
element. With ONCE only the first of the name beside one another is taken.")

(defparameter *ooxml-places-kept*
  '(:start :shape :paragraph :comment :chart-paragraph :names :numbers :plain :elsewhere)
  "The places (*OOXML-TEXT-TAKEN*) an element that is not named there leaves its
text in; any other place it takes it out of, to where the note takes none.")

(defparameter *ooxml-values*
  (let ((formula-parents '("sparkline" "sparklineGroup" "webExtension" "strRef" "numRef" "multiLvlStrRef" "cat" "val"
                           "datalabelsRange" "formulaRef" "fullRef" "levelRef"))
        (table (make-hash-table :test 'equal)))
    (loop for (name parents test) in `(("col" ("from" "to") :plain) ("row" ("from" "to") :plain)
                                       ("colOff" ("from" "to") :plain) ("rowOff" ("from" "to") :plain)
                                       ("sqref" ("formulaRef" "fullRef" "levelRef") :formula) ("sqref" t :cells)
                                       ("id" t :id) ("tableStyleId" t :id) ("attrName" t :animated)
                                       ;; the words in quotes of these two are counted by their kind
                                       ("formula" ("cfRule") :condition) ("f" ("cfRule" "cfvo") :condition)
                                       ("f" ("formula1" "formula2") :condition)
                                       ("formula1" ("dataValidation") :condition)
                                       ("formula2" ("dataValidation") :condition)
                                       ("f" ,formula-parents :formula) ("formatCode" t :formula))
          do (push (list parents test) (gethash name table)))
    (loop for name being the hash-keys of table using (hash-value rows) do (setf (gethash name table) (reverse rows)))
    table)
  "The elements of the parts of a workbook or a presentation that hold a value for
the program alone, by name, each (PARENTS KIND), PARENTS the names of the elements it
stands in or T: of the KIND it is to be (OOXML-VALUE-P) it needs no telling.")

(defparameter *ooxml-value-scanners*
  (loop for (kind pattern)
          in `((:plain "\\A\\s*(?:[-+]?[\\d.,]+(?:[Ee][-+]?\\d+)?|(?i:true|false)|#[A-Z/0!?]+)\\s*\\z")
               (:truth "\\A\\s*(?:[01]|true|false)\\s*\\z")
               (:id "\\A\\s*\\{[-0-9A-Fa-f]{36}\\}\\s*\\z")
               ;; one place; of several each by itself
               (:cells ,(let ((cell "\\$?[A-Z]{1,3}\\$?\\d{1,7}") (column "\\$?[A-Z]{1,3}") (row "\\$?\\d{1,7}"))
                          (format nil "\\A(?:~a(?::~a)?|~a:~a|~a:~a)\\z" cell cell column column row row)))
               (:animated ,(concatenate 'string "\\A\\s*(?:ppt_[a-z]{1,2}|r|[xy]shear|image|Scale[XY]|fillcolor|"
                                        "(?:style|fill|stroke|shadow|extrusion|skew|imagedata|3d|am3d)"
                                        "(?:\\.[a-zA-Z]{1,20}){1,4})\\s*\\z")))
        collect (cons kind (cl-ppcre:create-scanner pattern)))
  "What a value for the program alone looks like, by its kind (OOXML-VALUE-P).")

(defparameter *ooxml-longest-formula* 8192
  "The most characters a formula has, as Excel counts them: a longer one is words.")

(defparameter *ooxml-longest-column* 255
  "The most characters the name of a table's column has in a formula.")

(defun ooxml-columns-end (text start)
  "Where the columns of a table that TEXT, a formula, names from its [ at START end,
past the last ]: [a b], [[#This Row],[a b]], a ' before a sign in a name; NIL when they
never end or a name is longer than *OOXML-LONGEST-COLUMN*."
  (let ((depth 0) (name start) (i start) (n (length text)))
    (loop while (and (< i n) (<= (- i name) *ooxml-longest-column*))
          do (case (char text i)
               (#\' (incf i))
               (#\[ (incf depth) (setf name (1+ i)))
               (#\] (when (zerop (decf depth)) (return (1+ i))) (setf name (1+ i))))
             (incf i))))

(defun ooxml-formula-p (text quoted-p)
  "True when TEXT looks like a formula: no two words side by side, but in the name of
a sheet ('My sheet'!A1) or a table's column (Table1[a b]), and with QUOTED-P
false none in quotes either. Complexity: O(TEXT), one pass."
  (let ((n (length text)) (i 0)
        ;; true after a word, :BLANK after a word and blanks
        (word nil))
    (and (<= n *ooxml-longest-formula*)
         (loop
           (when (>= i n) (return t))
           (let* ((c (char text i))
                  (quote-p (find c "\"'"))
                  (end (and quote-p (position c text :start (1+ i))))
                  (next (and end (< (1+ end) n) (char text (1+ end)))))
             (cond ((char= c #\")
                    (when (and (or (null end) (not quoted-p)) (find-if #'alphanumericp text :start i :end end))
                      (return nil))
                    (setf word nil i (if end (1+ end) n)))
                   ((and end (find next "'!")) (setf word nil i (1+ end)))
                   ;; after a table's name; brackets that never end are no formula's
                   ((and (char= c #\[) (plusp i) (or (alphanumericp (char text (1- i))) (find (char text (1- i)) "_.")))
                    (setf word nil i (or (ooxml-columns-end text i) (return nil))))
                   (t (cond ((find c *blank-characters*) (when word (setf word :blank)))
                            ((or (alpha-char-p c) (char= c #\_))
                             (when (eq word :blank) (return nil))
                             (setf word t))
                            (t (setf word nil)))
                      (incf i))))))))

(defun ooxml-value-p (text kind)
  "True when TEXT is a value of KIND: :PLAIN, a number, a flag or an error; :TRUTH, a
truth value; :CELLS, places of cells; :ID, a program's own number of something;
:ANIMATED, what an animation changes; :FORMULA, a formula with no words in quotes and
no two words side by side; :CONDITION, one that may have the first. Complexity:
O(TEXT)."
  (let ((scanner (cdr (assoc kind *ooxml-value-scanners*))))
    (case kind
      ((:formula :condition) (ooxml-formula-p text (eq kind :condition)))
      (:cells (flet ((blank-p (c) (find c *blank-characters*)))
                (loop for start = (position-if-not #'blank-p text) then (position-if-not #'blank-p text :start end)
                      while start
                      for end = (or (position-if #'blank-p text :start start) (length text))
                      always (cl-ppcre:scan scanner text :start start :end end))))
      (t (and (cl-ppcre:scan scanner text) t)))))

(defun ooxml-other-text (tree)
  "How many pieces of text TREE, a part a workbook's or a presentation's note is
made of, holds where the note takes none (*OOXML-TEXT-TAKEN*), but for the values a
program keeps for itself (*OOXML-VALUES*), as OFFICE-NOT-SHOWN-IN gives them: a list
of (COUNT ONE MORE), empty for none. Complexity: O(its text and elements)."
  (let* ((root (xml-root tree)) (root-name (xml-local-name root))
         (rows (gethash root-name *ooxml-text-taken*)) (count 0) (walked 0))
    (labels ((place-in (place name)
               ;; the row for an element called NAME in PLACE
               (let ((of-name (gethash name rows)))
                 (or (assoc place of-name) (assoc :any of-name)
                     (and (eq place :root) (or (assoc :start of-name) (assoc :root (gethash t rows)))))))
             (value-kind (name parent)
               (second (find-if (lambda (row) (or (eq (first row) t) (member parent (first row) :test #'string=)))
                                (gethash name *ooxml-values*))))
             (other-way-p (place name)
               ;; the words of what is not shown of a drawing are compared with what is
               (and (eq place :elsewhere) (member name '("t" "delText" "instrText" "delInstrText") :test #'string=)))
             (walk-text (text place)
               (when (and (office-words-p text)
                          (not (and (member place '(:plain :truth)) (ooxml-value-p text place))))
                 (incf count)))
             (walk (element name place shown)
               ;; SHOWN, of a drawing given more than one way the one shown, or T
               (let ((once '()))
                 (dolist (child (xml-children element))
                   (when (zerop (mod (incf walked) 4096)) (office-check-stop))
                   (if (stringp child)
                       (walk-text child place)
                       (let* ((local (xml-local-name child)) (kind (value-kind local name))
                              (place (if (or (eq shown t) (eq child shown)) place :elsewhere))
                              (row (or (place-in place (xml-name child)) (place-in place local))))
                         (cond (kind (let ((text (xml-all-text child)))
                                       (unless (or (not (office-words-p text)) (ooxml-value-p text kind))
                                         (incf count))))
                               ((other-way-p place local))
                               (t (let ((to (cond ((null row)
                                                   (cond ((eq place :root) :start)
                                                         ((member place *ooxml-places-kept*) place)
                                                         (t :lost)))
                                                  ((and (third row) (member local once :test #'string=)) :lost)
                                                  ((keywordp (second row)) (second row))
                                                  (t (funcall (second row) child root-name)))))
                                    (when (third row) (push local once))
                                    (unless (eq to :taken)
                                      (walk child local to
                                            (or (not (string= local "AlternateContent"))
                                                (office-alternate-shown child)))))))))))))
      (when root (walk root root-name :root t)))
    (and (plusp count) (list (list count "other piece of text" "other pieces of text")))))

(defun ooxml-parts-not-shown (main)
  "The parts of the workbook or presentation being read, its main one MAIN, with
words its note does not show, each (NAME . KINDS), KINDS as OFFICE-NOT-SHOWN-IN
gives them for a part the note reads and NIL for one it does not; and, as a second
value, the names of those that could not be read. Known once the note's text is
made. A part not read, or read as something it is not (OOXML-READ-PART), is looked
through as text. Complexity: O(the parts)."
  (let ((hidden '()) (unread '()) (read (office-reading-parts *office-reading*)))
    (ooxml-read-part main "workbook" "presentation")
    (ooxml-read-part "docProps/app.xml" "Properties")
    (ooxml-read-part "docProps/core.xml" "coreProperties")
    (flet ((shown-p (part root)
             (member root (if (gethash part (office-reading-graphic-words *office-reading*))
                              '("chartSpace" "dataModel")
                              (gethash (list :read-as part) read))
                     :test #'equal)))
      (dolist (part (office-xml-part-names main))
        (office-check-stop)
        (let ((tree (gethash part read)))
          (if (and tree (shown-p part (xml-local-name (xml-root tree))))
              (let ((kinds (append (office-not-shown-in tree *ooxml-kinds-not-shown*) (ooxml-other-text tree))))
                (when kinds (push (cons part kinds) hidden)))
              (handler-case
                  (let ((text (or (office-reading-text part :keep nil) "")))
                    (when (and (ooxml-text-holds-words-p text) (not (office-drawing-of-shown-p part text)))
                      (push (cons part (and tree (office-not-shown-in tree *ooxml-kinds-not-shown*))) hidden)))
                (error () (push part unread)))))))
    (values hidden unread)))

;;; What the note says of them

(defparameter *office-parts-of-a-directory* 3
  "How many parts of one directory a note names one by one; of more, the directory alone.")

(defun office-parts-said (parts)
  "PARTS, each (NAME . KINDS) as OOXML-PARTS-NOT-SHOWN gives them, a list of
strings: xl/worksheets/sheet1.xml (3 link tips); more than
*OFFICE-PARTS-OF-A-DIRECTORY* of one directory as one, ppt/slideLayouts/ (11 parts)."
  (let ((by-directory (make-hash-table :test 'equal)))
    (loop for part in parts
          do (push part (gethash (subseq (first part) 0 (1+ (or (position #\/ (first part) :from-end t) -1)))
                                 by-directory)))
    (flet ((kinds-said (kinds)
             (loop for (count one more) in kinds collect (format nil "~:d ~a" count (if (= count 1) one more))))
           (merged (kinds)
             (let ((all '()))
               (loop for (count one more) in kinds
                     do (let ((entry (find one all :key #'second :test #'string=)))
                          (if entry (incf (first entry) count) (push (list count one more) all))))
               (nreverse all))))
      (loop for directory being the hash-keys of by-directory using (hash-value held)
            if (and (string/= directory "") (> (length held) *office-parts-of-a-directory*))
              collect (format nil "~a (~:d parts~@[: ~{~a~^, ~}~])" directory (length held)
                              (kinds-said (merged (mapcan (lambda (part) (copy-list (rest part))) held))))
            else
              append (loop for (name . kinds) in held
                           collect (format nil "~a~@[ (~{~a~^, ~})~]" name (kinds-said kinds)))))))

(defun office-about-changes (about changes &key hidden unread more)
  "ABOUT, the first section of a note (OFFICE-ABOUT-SECTION), with what is known
only once the file's text has been read: MORE, lines of the note or NIL, how many
tracked CHANGES it has, the parts whose words the note does not show, HIDDEN
\(OFFICE-PARTS-SAID), and the names of those that could not be read, UNREAD, each
when there are any."
  (if (or (plusp changes) hidden unread more)
      (with-output-to-string (s)
        (format s "~a~%" (string-right-trim '(#\Newline) about))
        (when more (write-string more s))
        (when (plusp changes) (format s "- Tracked changes :: ~d (listed at the end)~%" changes))
        (loop for (label names) in `(("Parts with words not shown here" ,(office-parts-said hidden))
                                     ("Parts that could not be read" ,unread))
              when names
                do (format s "- ~a :: ~{~a~^, ~}~%" label (mapcar #'org-safe-line (office-listed names))))
        (terpri s))
      about))
