;;;; lisp/org/docx-read.lisp --- Word documents read as Org text, by Tuatara itself, safely.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A Word document (.docx) is read here as text: its zip archive unpacked
;;;; (ZIP-ENTRIES, INFLATE), its XML read by a reader that knows no DTD and
;;;; no entity but XML's five and numbered characters, so that nothing in the
;;;; file is fetched, expanded or run; each part no larger than
;;;; *ZIP-LARGEST-ENTRY*, the elements no deeper than *XML-DEEPEST*. It is
;;;; written as an Org note, with headings by their styles, lists by their
;;;; numbering, tables as Org tables, bold, italic and the rest as Org's
;;;; markup, links as links, footnotes and comments as Org footnotes, tracked
;;;; changes marked where they are (inserted underlined, deleted struck
;;;; through) and listed, hidden text marked [hidden: ...]. A first section
;;;; says what the file is: who made it and last changed it, when, with what
;;;; program and template, and whether it holds macros, embedded files or
;;;; links to places outside it, none of which is opened or run.

(in-package #:tuatara.defaults)

(defvar *docx-read-no-headings* nil
  "True while a part of a Word document whose text is no section of the note is
read (a footnote, a comment, a header, a text box): a paragraph styled as a
heading is written as text, so that it never begins a section of the note.")

(defvar *docx-change-here* '()
  "What the tracked changes around what is being read of a Word document did,
each :INSERTED or :DELETED, the innermost first.")

(defvar *docx-number-doubts* '()
  "Why the numbered paragraphs of a Word document being read may not count, as
DOCX-NEXT-NUMBER takes them: :DELETED in a deleted row or cell, :MERGED in a cell
covered by the one above it.")

(define-record (docx-reading (:include office-reading) (:copier nil))
  "A Word document being read, an OFFICE-READING with its STYLES (by id),
NUMBERING (its lists, DOCX-READ-LISTS), FOOTNOTES (endnotes as eID) and
COMMENTS by id, and COMMENT-ORDER and COMMENTS-MET, those met in its text."
  (styles (make-hash-table :test 'equal)
          :documentation "The styles of a Word document being read, an id to a plist of its :NAME, the style it is
:BASED on, its :OUTLINE level and the :LIST its paragraphs are items of, (NUMBER . LEVEL).")
  (numbering (make-hash-table :test 'equal)
             :documentation "The lists of a Word document being read, each a DOCX-LIST by its number.")
  (footnotes (make-hash-table :test 'equal)
             :documentation "The footnotes of a Word document being read, and its endnotes as eID, by id.")
  (number-questions '()
                    :documentation "The questions of *DOCX-NUMBER-QUESTIONS* that made a number of a Word document being
read not certain.")
  (comments (make-hash-table :test 'equal) :documentation "The comments of a Word document being read, by id.")
  (story-counts (make-hash-table)
                :documentation "The counts of numbered paragraphs that go on from one header, note or text box of a Word
document being read to the next of its kind (DOCX-STORY-COUNTS).")
  (comment-order '() :documentation "The ids of the comments met in a Word document being read, the latest first.")
  (comments-met (make-hash-table :test 'equal)
                :documentation "The ids of the comments met in a Word document being read, each true."))

(defun docx-reading-of (path &optional octets cancel)
  "The DOCX-READING of the Word document at PATH, as OFFICE-READING-OF reads
it: from its OCTETS when they are given, CANCEL stopping it."
  (office-reading-of path :octets octets :cancel cancel :make #'make-docx-reading))

(defun docx-note-questions (differing)
  "Note for the document's notes which questions of *DOCX-NUMBER-QUESTIONS* made
a number not certain: DIFFERING, the sets of questions answered with yes that gave
another number than no to all, those that hold another of them passed over."
  (let ((known (docx-reading-number-questions *office-reading*)))
    (dolist (set differing)
      (when (and (set-difference set known)
                 (notany (lambda (other) (and (not (eq other set)) (subsetp other set) (not (subsetp set other))))
                         differing))
        (setf known (union set known))))
    (setf (docx-reading-number-questions *office-reading*) known)))

(defun docx-numbers-section ()
  "The section of the note of the Word document being read that says why numbers
in it are not certain, each reason once; an empty string when all are."
  (let ((questions (docx-reading-number-questions *office-reading*)))
    (if (null questions)
        ""
        (format nil "* Numbers not certain~%These depend on the program that shows the document, ~
or on what it shows:~%~{- ~a~%~}~%"
                (loop for (question . words) in *docx-number-questions*
                      when (member question questions) collect words)))))

(defvar *docx-reading-from* nil
  "The name of the part being read when it is not the main part (a header,
footer, footnote or comment), whose own relations its links and pictures use;
NIL for the main part.")

(defun docx-style-list (style)
  "The number of the list the paragraphs of STYLE, a w:style of a Word document,
are items of, or NIL."
  (xml-attribute (xml-child (xml-child (xml-child style "w:pPr") "w:numPr") "w:numId") "w:val"))

(defun docx-keep-note (id note notes times)
  "Keep NOTE, a footnote or a comment of a Word document, in the table NOTES by its
ID; a second one of an ID as ID (2), which nothing refers to, so that each is told.
TIMES is a table of how many had each. Complexity: O(1), however many share one."
  (let ((n (incf (gethash id times 0))))
    (setf (gethash (if (= n 1)
                       id
                       (loop for own = (format nil "~@[~a ~](~d)" id n)
                             while (nth-value 1 (gethash own notes))
                             do (setf n (incf (gethash id times)))
                             finally (return own)))
                   notes)
          note)))

(defun docx-reading-setup ()
  "Read the document's styles, numbering, footnotes and comments."
  (let ((r *office-reading*) (times (make-hash-table :test 'equal)))
    (let ((numbering (office-reading-part (office-related-part "/numbering" "word/numbering.xml")))
          (styles (office-reading-part (office-related-part "/styles" "word/styles.xml")))
          ;; the level of a list a paragraph style stands for, by the list's number and the style
          (style-levels (make-hash-table :test 'equal)))
      (when numbering
        (let ((style-nodes (make-hash-table :test 'equal)))
          (dolist (style (and styles (xml-find-all styles "w:style")))
            (setf (gethash (xml-attribute style "w:styleId") style-nodes) style))
          (setf (values (docx-reading-numbering r) style-levels)
                (docx-read-lists numbering (lambda (id) (docx-style-list (gethash id style-nodes)))))))
      (dolist (style (and styles (xml-find-all styles "w:style")))
        (let* ((id (xml-attribute style "w:styleId"))
               (numpr (xml-child (xml-child style "w:pPr") "w:numPr"))
               (list-id (docx-style-list style)))
          (setf (gethash id (docx-reading-styles r))
                (list :node style
                      :name (xml-attribute (xml-child style "w:name") "w:val")
                      :based (xml-attribute (xml-child style "w:basedOn") "w:val")
                      :outline (xml-number (first (xml-find-all style "w:outlineLvl")) "w:val")
                      :list (and list-id
                                 (cons list-id (or (gethash (cons list-id id) style-levels)
                                                   (xml-number (xml-child numpr "w:ilvl") "w:val")
                                                   0))))))))
    (loop for (part element kind) in (list (list (office-related-part "/footnotes" "word/footnotes.xml")
                                                 "w:footnote" :footnote)
                                           (list (office-related-part "/endnotes" "word/endnotes.xml")
                                                 "w:endnote" :endnote))
          do (let ((notes (office-reading-part part)))
               (dolist (note (and notes (office-elements-read notes element #'office-alternate-shown)))
                 (unless (xml-attribute note "w:type")
                   (docx-keep-note (docx-read-note-label kind (xml-attribute note "w:id")) note
                                   (docx-reading-footnotes r) times)))))
    (clrhash times)
    (let ((comments (office-reading-part (office-related-part "/comments" "word/comments.xml"))))
      (dolist (comment (and comments (office-elements-read comments "w:comment" #'office-alternate-shown)))
        (docx-keep-note (xml-attribute comment "w:id") comment (docx-reading-comments r) times)))))

;;; Runs and paragraphs as Org text

(defun docx-read-on-p (element)
  "True when ELEMENT, one of Word's switches (w:b, w:i, w:u and the like), is
there and not turned off: its w:val is not 0, false, off or none."
  (and element (not (member (xml-attribute element "w:val") '("0" "false" "off" "none") :test #'equal))))

(defun docx-read-run-look (run)
  "The look of the run RUN that Org's markup can say: a list of :BOLD :ITALIC
:UNDERLINE :STRIKE :HIDDEN :SUPERSCRIPT :SUBSCRIPT. Bold and italic the run's
character style gives count when the run does not say."
  (let ((rpr (xml-child run "w:rPr")) (look '()))
    (when rpr
      (let* ((style-id (xml-attribute (xml-child rpr "w:rStyle") "w:val"))
             (styled (and style-id (docx-read-style-look style-id))))
        (flet ((on (name &optional style-key)
                 (let ((element (xml-child rpr name)))
                   (if (or element (null style-key))
                       (docx-read-on-p element)
                       (getf styled style-key)))))
          (when (on "w:b" :bold) (push :bold look))
          (when (on "w:i" :italic) (push :italic look))
          (when (on "w:u") (push :underline look))
          (when (or (on "w:strike") (on "w:dstrike")) (push :strike look))
          (when (on "w:vanish") (push :hidden look))
          (let ((vert (xml-child rpr "w:vertAlign")))
            (cond ((equal (xml-attribute vert "w:val") "superscript") (push :superscript look))
                  ((equal (xml-attribute vert "w:val") "subscript") (push :subscript look)))))))
    look))

(defun docx-read-label (id)
  "ID, a note's or a comment's id in a Word document, as an Org footnote's
label may have it: its letters, digits, - and _ only, never markup of its own."
  (cl-ppcre:regex-replace-all "[^A-Za-z0-9_-]" (or id "") "_"))

(defun docx-read-note-label (kind id)
  "The label of the Org footnote standing for the note or comment ID of a Word
document, KIND :FOOTNOTE, :ENDNOTE or :COMMENT (DOCX-READ-LABEL): an endnote's
e and its id (e1), a comment's c and its id (c1), a footnote's its id (1),
with f before it when that begins with c, e or f. No two kinds share a label."
  (let ((label (docx-read-label id)))
    (ecase kind
      (:footnote (if (and (plusp (length label)) (find (char-downcase (char label 0)) "cef"))
                     (concatenate 'string "f" label)
                     label))
      (:endnote (concatenate 'string "e" label))
      (:comment (concatenate 'string "c" label)))))

(defun docx-read-math (node)
  "The equation NODE (Office Math) as a line of text: x^{2}, x_{i}, (a)/(b), √(x),
√[3](x), ∑_{i=1}^{n}x, [a, b; c, d] for a matrix."
  (labels ((text (n)
             (if (stringp n)
                 ""
                 (let ((name (xml-name n)))
                   (labels ((part (child-name) (let ((c (xml-child n child-name))) (if c (text c) "")))
                            (parts (child-name separator)
                              (format nil (format nil "~~{~~a~~^~a~~}" separator)
                                      (loop for c in (xml-children n)
                                            when (equal (xml-name c) child-name) collect (text c))))
                            (sign (properties child-name standard)
                              ;; a sign the equation names itself, one character, or none; STANDARD when it names none
                              (let* ((c (xml-child (xml-child n properties) child-name))
                                     (value (and c (or (xml-attribute c "m:val") ""))))
                                (cond ((null c) standard)
                                      ((string= value "") "")
                                      (t (org-escaped-words (subseq value 0 1))))))
                            (on-p (properties child-name)
                              (let ((c (xml-child (xml-child n properties) child-name)))
                                (and c (not (member (xml-attribute c "m:val") '("0" "false" "off") :test #'equal)))))
                            (script (mark words) (if (string= words "") "" (format nil "~a{~a}" mark words))))
                     (cond ((member name '("m:t" "w:t" "w:delText") :test #'string=)
                            (org-escaped-next-words (xml-all-text n)))
                           ((string= name "m:sSup") (format nil "~a^{~a}" (part "m:e") (part "m:sup")))
                           ((string= name "m:sSub") (format nil "~a_{~a}" (part "m:e") (part "m:sub")))
                           ((string= name "m:sSubSup")
                            (format nil "~a_{~a}^{~a}" (part "m:e") (part "m:sub") (part "m:sup")))
                           ((string= name "m:f") (format nil "(~a)/(~a)" (part "m:num") (part "m:den")))
                           ((string= name "m:sPre")
                            (format nil "~a~a~a" (script "_" (part "m:sub")) (script "^" (part "m:sup")) (part "m:e")))
                           ((string= name "m:rad")
                            (let ((degree (if (on-p "m:radPr" "m:degHide") "" (part "m:deg"))))
                              (format nil "√~:[[~a]~;~*~](~a)" (string= degree "") degree (part "m:e"))))
                           ((string= name "m:d")
                            (format nil "~a~a~a" (sign "m:dPr" "m:begChr" "(")
                                    (parts "m:e" (let ((between (sign "m:dPr" "m:sepChr" "|")))
                                                   (if (string= between "~") "~~" between)))
                                    (sign "m:dPr" "m:endChr" ")")))
                           ((string= name "m:nary")
                            (format nil "~a~a~a~a" (sign "m:naryPr" "m:chr" "∫") (script "_" (part "m:sub"))
                                    (script "^" (part "m:sup")) (part "m:e")))
                           ((string= name "m:limLow") (format nil "~a~a" (part "m:e") (script "_" (part "m:lim"))))
                           ((string= name "m:limUpp") (format nil "~a~a" (part "m:e") (script "^" (part "m:lim"))))
                           ((string= name "m:func") (format nil "~a ~a" (part "m:fName") (part "m:e")))
                           ;; an accent over what it stands on, a hat unless said
                           ((string= name "m:acc")
                            (format nil "~a~a" (part "m:e") (sign "m:accPr" "m:chr" (string (code-char #x302)))))
                           ((string= name "m:m") (format nil "[~a]" (parts "m:mr" "; ")))
                           ((string= name "m:mr") (parts "m:e" ", "))
                           ((string= name "m:eqArr") (parts "m:e" "; "))
                           ;; how a part of it looks (m:fPr, w:rPr)
                           ((uiop:string-suffix-p name "Pr") "")
                           (t (format nil "~{~a~}" (mapcar #'text (xml-children n))))))))))
    (text node)))

(defparameter *docx-equations* '("m:oMath" "m:oMathPara")
  "The elements of a Word document that hold an equation, in a paragraph or between two.")

(defun docx-equation-words (equation)
  "What a note has for EQUATION, one of *DOCX-EQUATIONS*: [equation: ITS LINE] (DOCX-READ-MATH)."
  (format nil (if *office-read-writing* "~a" "[equation: ~a]") (docx-read-math equation)))

;;; What Word shows only when asked

(defun docx-words-aside (label words)
  "WORDS, a list of strings or NIL, of a Word document that no page shows, as the
note has them where they stand: [LABEL: WORDS], each once; NIL when they say
nothing or the document is read to write in."
  (let ((said (and (not *office-read-writing*) (office-described words))))
    (and said (format nil "[~a: ~a]" label (office-line said)))))

(defun docx-child-values (element &rest names)
  "The w:val of each child of ELEMENT, or NIL, called one of NAMES, in order."
  (loop for child in (and element (xml-children element))
        when (member (xml-name child) names :test #'equal)
          collect (xml-attribute child "w:val")))

(defun docx-choices-words (choices)
  "CHOICES, those a list of a form has, as one string, choices A, B; NIL for none with a word."
  (let ((choices (remove-duplicates (remove-if-not #'office-words-p choices) :test #'equal :from-end t)))
    (and choices (format nil "choices ~{~a~^, ~}" choices))))

(defun docx-form-field-words (character)
  "What the form's field that CHARACTER, a w:fldChar, begins says of itself, as
\[form field: ...]: its name and help, what stood in it at first, its choices,
whether its box is checked, and the macros it names, none run; NIL for no such field."
  (let ((data (xml-child character "w:ffData")))
    (when data
      (let ((box (xml-child data "w:checkBox")) (choices (xml-child data "w:ddList")))
        (flet ((labelled (label words) (and (office-words-p words) (format nil "~a ~a" label words)))
               (value (name) (docx-child-values data name)))
          (docx-words-aside
           "form field"
           (append (docx-child-values data "w:name" "w:helpText" "w:statusText")
                   (list (labelled "at first" (first (docx-child-values (xml-child data "w:textInput") "w:default")))
                         (docx-choices-words (docx-child-values choices "w:listEntry"))
                         (let ((state (and box (or (xml-child box "w:checked") (xml-child box "w:default")))))
                           (cond ((null box) nil)
                                 ((and state
                                       (member (xml-attribute state "w:val") '(nil "1" "true" "on") :test #'equal))
                                  "checked")
                                 (t "not checked"))))
                   (mapcar (lambda (macro) (labelled "macro when entered, not run:" macro)) (value "w:entryMacro"))
                   (mapcar (lambda (macro) (labelled "macro when left, not run:" macro)) (value "w:exitMacro")))))))))

(defun docx-control-words (control)
  "What CONTROL, a w:sdt, says of itself, as [control: ...]: its title, its tag and its choices; NIL for nothing."
  (let ((properties (xml-child control "w:sdtPr")))
    (docx-words-aside "control"
                      (append (docx-child-values properties "w:alias" "w:tag")
                              (list (docx-choices-words
                                     (loop for item in (and properties (xml-find-all properties "w:listItem"))
                                           collect (xml-attribute item "w:displayText")
                                           collect (xml-attribute item "w:value"))))))))

(defun docx-table-described (table)
  "The title and the description TABLE, a w:tbl, has for who cannot see it, as [table: ...]; NIL for none."
  (docx-words-aside "table"
                    (docx-child-values (xml-child table "w:tblPr") "w:tblCaption" "w:tblDescription")))

(defparameter *docx-table-contents*
  '("w:tr" "w:tc" "w:p" "w:r" "w:tbl" "w:altChunk" "m:oMath" "m:oMathPara")
  "The elements of a table of a Word document that hold its words.")

(defun docx-table-words (table)
  "What describes TABLE, a w:tbl (DOCX-TABLE-DESCRIBED), and what stands around its
rows and cells says: a control of itself, and the words of rows and cells for older
programs (DOCX-OLDER-WORDS); NIL for none."
  (let ((pieces (list (docx-table-described table))))
    (labels ((walk (node)
               (dolist (child (xml-children node))
                 (let ((name (xml-name child)))
                   (cond ((or (null name)
                              (and (string/= name "w:tr") (member name *docx-table-contents* :test #'string=))))
                         ((string= name "mc:AlternateContent")
                          (push (docx-older-words child) pieces)
                          (walk (office-alternate-shown child)))
                         (t (when (string= name "w:sdt") (push (docx-control-words child) pieces))
                            (walk child)))))))
      (unless *office-read-writing* (walk table)))
    (let ((said (remove nil (nreverse pieces)))) (and said (format nil "~{~a~^ ~}" said)))))

(defun docx-older-words (alternate)
  "The words only a program that reads another form of ALTERNATE, an
mc:AlternateContent, than the note has would show (OFFICE-ALTERNATE-WORDS), as
\[for other programs: WORDS], those not compared said before them; NIL for none."
  (unless *office-read-writing*
    (multiple-value-bind (words uncompared) (office-alternate-words alternate (office-alternate-shown alternate))
      (if words
          (docx-words-aside (format nil "for other programs~@[, ~a~]" uncompared) (list words))
          (and uncompared (format nil "[for other programs, ~a]" uncompared))))))

(defun docx-current-relations ()
  "The relations of the part being read: the main part's, or those of the
header, footer, footnote or comment bound in *DOCX-READING-FROM*."
  (office-part-relations (or *docx-reading-from* (office-main-part))))

(defparameter *docx-quiet-fields*
  '("PAGE" "NUMPAGES" "SECTIONPAGES" "SECTION" "PAGEREF" "NOTEREF" "REF" "SEQ" "TOC" "TC" "STYLEREF" "LISTNUM"
    "DATE" "TIME" "CREATEDATE" "SAVEDATE" "PRINTDATE" "EDITTIME" "NUMWORDS" "NUMCHARS")
  "The fields of a Word document that only number, refer within it or tell
the time, whose instructions the note leaves out where they stand: their
results, the words Word last showed, stay.")

(defparameter *docx-reaching-fields*
  '(("INCLUDEPICTURE" . :noted) ("INCLUDETEXT" . :noted) ("INCLUDE" . :noted) ("EMBED" . :noted)
    ("LINK" . :as-text) ("IMPORT" . :as-text) ("DDE" . :as-text) ("DDEAUTO" . :as-text) ("DATABASE" . :as-text)
    ("MACROBUTTON" . :as-text))
  "The fields of a Word document that fetch from elsewhere, run a program or
a macro, or hold an embedded object, when the document is opened or the field
updated, each (NAME . IMPORTED). The note lists them all in its first
section, none run. A template imported from the document keeps those
IMPORTED :AS-TEXT only as their last result, and those :NOTED as they are,
named in what the import says.")

(defun docx-field-name (instruction)
  "The name of the Word field of INSTRUCTION, its first word, in capitals, as
Word reads field names in any case: HYPERLINK for hyperlink \"https://...\".
Names are ASCII: any other character, a no-break space among them, stands
between words."
  (flet ((name-char-p (c) (and (char< #\Space c #\Rubout) (char/= c #\"))))
    (let ((start (position-if #'name-char-p instruction)))
      (if start
          (string-upcase (subseq instruction start (position-if-not #'name-char-p instruction :start start)))
          ""))))

(defun docx-field-words (instruction)
  "The words of INSTRUCTION, a Word field's, each quoted one with its quotes."
  (cl-ppcre:all-matches-as-strings "\"[^\"]*\"?|[^\\s\"]+" (string-trim *blank-characters* instruction)))

(defun docx-field-imported (instruction)
  "How a template imported from a Word document keeps the field of
INSTRUCTION when it is one of *DOCX-REACHING-FIELDS*: :AS-TEXT or :NOTED;
NIL for any other field."
  (cdr (assoc (docx-field-name instruction) *docx-reaching-fields* :test #'string=)))

(defun docx-field-reach (instruction)
  "What the Word field of INSTRUCTION (HYPERLINK \"https://...\") reaches for,
as two values: :LINK and the address of a HYPERLINK field to a place outside
the document, the first of its words that is no switch nor the argument of
\\l, \\o or \\t, wherever it stands, with the place \\l names there after a #,
and as a third true when it says more than that (a tip, a frame); :REACHES and
INSTRUCTION, trimmed, for one of *DOCX-REACHING-FIELDS*; :QUIET for one of *DOCX-QUIET-FIELDS* and a
HYPERLINK to a place within the document (\\l) alone; NIL for any other, a
HYPERLINK of neither among them."
  (let* ((text (string-trim *blank-characters* instruction))
         (words (docx-field-words text))
         (name (docx-field-name text)))
    (cond ((string= name "HYPERLINK")
           (let ((address nil) (within nil) (more nil) (rest (rest words)))
             (loop while rest
                   do (let ((word (pop rest)))
                        (cond ((char/= (char word 0) #\\)
                               (if address (setf more t) (setf address (string-trim "\"" word))))
                              ;; \l, \o and \t take an argument (a place within, a tip, a frame); \m and \n none
                              ((string-equal word "\\l") (setf within (string-trim "\"" (or (pop rest) ""))))
                              (t (setf more t)
                                 (when (member word '("\\o" "\\t") :test #'string-equal) (pop rest))))))
             (cond ((plusp (length address))
                    (values :link
                            (if (and (plusp (length within)) (not (find #\# address)))
                                (format nil "~a#~a" address within)
                                address)
                            more))
                   (within :quiet))))
          ((docx-field-imported text) (values :reaches text))
          ((member name *docx-quiet-fields* :test #'string=) :quiet))))

(defun docx-quiet-field-says (instruction)
  "INSTRUCTION, trimmed, when it is of a field the note leaves out where it stands
\(*DOCX-QUIET-FIELDS*) and has words of its own: a style's name, an entry of the
contents, a place's name but for one Word gave; NIL for any other. How its result is
written (\\* ARABIC, \\@ \"d MMMM\") is no such word."
  (let ((text (string-trim *blank-characters* instruction)))
    (and (eq (docx-field-reach text) :quiet)
         (let ((rest (rest (docx-field-words text))))
           (loop while rest
                 do (let ((word (pop rest)))
                      (cond ((member word '("\\*" "\\@" "\\#") :test #'string=) (pop rest))
                            ((char= (char word 0) #\\))
                            ((cl-ppcre:scan "\\A\"?_(?:Ref|Toc|Hlk)\\d+\"?\\z" word))
                            ((cl-ppcre:scan "[^\\W\\d_]" word) (return t))))))
         text)))

(defvar *docx-fields-open* :none
  "While a part of a Word document is read (its body, a note, a comment, a
text box), the fields begun in it and not yet ended, the innermost first: each
a string stream gathering its instruction, or NIL once the instruction has
been given; :NONE outside one.")

(defun docx-field-instruction-done (sink)
  "Call SINK with the instruction of the innermost field open
\(*DOCX-FIELDS-OPEN*) when it has not been given yet."
  (let ((top (and (consp *docx-fields-open*) (car *docx-fields-open*))))
    (when top
      (setf (car *docx-fields-open*) nil)
      (funcall sink (get-output-stream-string top)))))

(defun docx-fields-within (sink function)
  "Call FUNCTION, of no arguments, with the fields begun gathered afresh
\(*DOCX-FIELDS-OPEN*), as a part of a Word document is read; then call SINK
with the instruction of each field never ended, the innermost first. Returns
what FUNCTION returns."
  (let ((*docx-fields-open* '()))
    (multiple-value-prog1 (funcall function)
      (loop while *docx-fields-open* do (docx-field-instruction-done sink) (pop *docx-fields-open*)))))

(defparameter *docx-field-elements* '("w:fldChar" "w:instrText" "w:delInstrText")
  "The elements of a Word document that begin, divide and end a field, and
that hold a piece of its instruction (DOCX-FIELD-STEP).")

(defun docx-field-step (node sink)
  "When NODE, an element of a part of a Word document, is a field's character
\(its beginning, the start of its result, its end) or a piece of its
instruction (w:instrText, w:delInstrText), take it into the fields open
\(*DOCX-FIELDS-OPEN*), calling SINK with each field's instruction once it is
whole, however many runs and paragraphs it is written in; a piece outside any
field is given as it is. True when NODE was one of them."
  (let ((name (xml-name node)))
    (cond ((string= name "w:fldChar")
           (let ((type (xml-attribute node "w:fldCharType")))
             (unless (eq *docx-fields-open* :none)
               (cond ((equal type "begin") (push (make-string-output-stream) *docx-fields-open*))
                     ((equal type "separate") (docx-field-instruction-done sink))
                     ((equal type "end") (docx-field-instruction-done sink) (pop *docx-fields-open*)))))
           t)
          ((member name *docx-field-elements* :test #'string=)
           (let ((top (and (consp *docx-fields-open*) (car *docx-fields-open*))))
             (if top
                 (write-string (xml-all-text node) top)
                 (funcall sink (xml-all-text node))))
           t))))

(defparameter *docx-field-scopes* '("w:body" "w:footnote" "w:endnote" "w:comment" "w:txbxContent")
  "The elements of a Word document's parts read on their own, a field begun
in one never ended in another: its body, each note and comment, each text
box.")

(defun docx-field-instructions (tree)
  "The instructions of the fields in TREE, a part of a Word document, in
order, as its text is read (DOCX-FIELD-STEP): each field's joined from its
beginning to its result, however many runs and paragraphs it is written in,
and each simple field's w:instr."
  (let ((found '()))
    (flet ((found (instruction) (push instruction found)))
      (labels ((walk (node)
                 (when (consp node)
                   (let ((name (xml-name node)))
                     (cond ((docx-field-step node #'found))
                           ((member name *docx-field-scopes* :test #'string=)
                            (docx-fields-within #'found (lambda () (mapc #'walk (xml-children node)))))
                           (t (when (string= name "w:fldSimple")
                                (found (or (xml-attribute node "w:instr") "")))
                              (mapc #'walk (xml-children node))))))))
        (docx-fields-within #'found (lambda () (walk tree)))))
    (nreverse found)))

(defun docx-divided-field-p (tree)
  "True when a piece of a field in TREE, a part of a Word document, stands within
an element that is not Word's own, below the text or text box it belongs to: one
program reads what is in such an element (mc:Choice, mc:Fallback), another passes
over it, and the field's instruction is not the same to both."
  (labels ((walk (node foreign)
             (when (consp node)
               (let ((name (xml-name node)))
                 (or (and foreign (member name *docx-field-elements* :test #'string=))
                     (let ((foreign (and (not (member name *docx-field-scopes* :test #'string=))
                                         (or foreign (not (uiop:string-prefix-p "w:" name))))))
                       (some (lambda (child) (walk child foreign)) (xml-children node))))))))
    (let ((root (xml-root tree)))
      (some (lambda (child) (walk child nil)) (and root (xml-children root))))))

(defun docx-write-field (instruction out)
  "Write to OUT the field of INSTRUCTION where it stands, as [field: ...],
unless the document is read to write in or the field is one of
*DOCX-QUIET-FIELDS*."
  (let ((text (string-trim *blank-characters* instruction)))
    (unless (or *office-read-writing* (zerop (length text)) (eq (docx-field-reach text) :quiet))
      (write-string (org-own-next-words (format nil "[field: ~a]" (office-line text))) out))))

(defun docx-field-writer (out)
  "The function that writes a field's instruction to OUT where it stands
\(DOCX-WRITE-FIELD), for DOCX-FIELD-STEP."
  (lambda (instruction) (docx-write-field instruction out)))

(defun docx-symbol-words (symbol)
  "The character SYMBOL, a w:sym of a Word document, stands for, as Org text; one
that is only a place in a font of symbols as [symbol F0FC, Wingdings], its
number and its font."
  (let* ((written (or (xml-attribute symbol "w:char") ""))
         (code (whole-number written :radix 16 :most-digits 6 :digits-only t)))
    ;; a font's own places are Word's for a font of symbols: no character by itself
    (if (and code (<= 32 code (1- char-code-limit)) (not (<= #xD800 code #xF8FF)))
        (org-escaped-next-words (string (code-char code)))
        (org-own-next-words
         (format nil "[symbol ~a~@[, ~a~]]" (office-line written)
                 (let ((font (xml-attribute symbol "w:font"))) (and font (office-line font))))))))

(defun docx-read-story (node kind &optional (from *docx-reading-from*))
  "The text of NODE, a part of a Word document read on its own, as Org text: a
:HEADER, :FOOTER, :FOOTNOTE, :ENDNOTE, :COMMENT or :TEXT-BOX, KIND, that stands in
the part FROM. Its headings are text, its fields and its numbered paragraphs its
own."
  (let ((*docx-reading-from* from) (*docx-read-no-headings* t) (*docx-fields-open* :none)
        (*docx-number-doubts* '()))
    (docx-counted-story kind (docx-reading-story-counts *office-reading*)
                        (lambda () (with-output-to-string (s) (docx-read-block node s))))))

(defun docx-read-body (body out)
  "Write the text of BODY, a Word document's body, to OUT as Org text, its
numbered paragraphs counted from its beginning."
  (let ((*docx-counts* (list (make-docx-count)))) (docx-read-block body out)))

(defun docx-read-text-box (box)
  "The words of BOX, a text box's content in a Word document, on one line as Org text."
  (string-trim " " (org-safe-line (docx-read-story box :text-box) :escaped t)))

(defun docx-read-drawn (part out)
  "Write to OUT what PART, a drawing of a Word document, shows: the words of
each of its text boxes as [text box: WORDS], in order; words drawn as a shape (a
watermark) as [drawn words: WORDS]; a chart's or a diagram's words; its
pictures, and for a drawing of none of these a picture of no name; with the words
that describe it (DOCX-DRAWING-DESCRIBED)."
  (let ((alt (docx-drawing-described part))
        (boxes (xml-outermost part '("w:txbxContent") :except '("mc:Fallback")))
        (pieces '()))
    (dolist (box boxes)
      (push (format nil (if *office-read-writing* "~a" "[text box: ~a]") (docx-read-text-box box)) pieces))
    (dolist (shape (xml-outermost part '("v:textpath") :except '("w:txbxContent" "mc:Fallback")))
      (let ((words (xml-attribute shape "string")))
        (when (plusp (length words)) (push (format nil "[drawn words: ~a]" (office-line words)) pieces))))
    (multiple-value-bind (graphic words more) (office-graphic-words part (docx-current-relations))
      (if graphic
          (push (format nil "[~(~a~)~[~:;, ~:*~:d more left out~]~@[: ~a~]]" graphic more
                        (and words (office-line (format nil "~{~a~^; ~}" words))))
                pieces)
          (let ((blips (xml-outermost part '("a:blip") :except '("w:txbxContent" "mc:Fallback"))))
            (when (and alt pieces (null blips) (not *office-read-writing*)) (push (office-drawing-words alt) pieces))
            (dolist (blip (or blips (and (null pieces) (list nil))))
              (push (docx-picture-words (and blip (office-relation-target (docx-current-relations)
                                                                          (xml-attribute blip "r:embed")))
                                        alt)
                    pieces)))))
    (dolist (alternate (xml-outermost part '("mc:AlternateContent") :except '("w:txbxContent")))
      (let ((older (docx-older-words alternate))) (when older (push older pieces))))
    (write-string (org-own-next-words (format nil "~{~a~^ ~}" (nreverse pieces))) out)))

(defun docx-drawing-described (part)
  "The words that describe PART, a drawing of a Word document, for who cannot see
it, and its title, those of its pictures and shapes themselves too (often a file's
name or path) and the tip of its link; those of what is in its text boxes left out;
NIL for none. To write in, the drawing's own alone."
  (let ((except '("w:txbxContent" "mc:Fallback")))
    (flet ((values-of (names attributes)
             (loop for element in (xml-outermost part names :except except)
                   append (loop for attribute in attributes collect (xml-attribute element attribute)))))
      (let ((shapes '("v:shape" "v:rect" "v:roundrect" "v:oval" "v:line" "v:group")))
        (office-described
         (append (values-of '("wp:docPr") '("title" "descr"))
                 (values-of shapes '("alt"))
                 (unless *office-read-writing*
                   (append (values-of shapes '("title"))
                           (values-of '("pic:cNvPr" "wps:cNvPr") '("title" "descr"))
                           (values-of '("a:hlinkClick" "a:hlinkHover") '("tooltip"))
                           (values-of '("v:imagedata") '("o:title"))))))))))

(defun docx-picture-words (target alt)
  "How the picture of the part TARGET of a Word document (or NIL), described by
ALT, is written: [picture ...] (OFFICE-PICTURE-WORDS), or where the document is
read to write in and its pictures are saved, a link to its file."
  (or (office-saved-picture target) (office-picture-words target alt)))

(defun docx-note-reference (kind id)
  "How the words of a paragraph refer to the note of KIND called ID (DOCX-READ-NOTE-LABEL): [fn:1]."
  (org-own-next-words (format nil "[fn:~a]" (docx-read-note-label kind id))))

(defun docx-read-run-part (part out)
  "Write PART, what a run holds (its text, a symbol, a tab, a break, a note's
reference, a picture, a text box, a field's instruction), to OUT as Org text."
  (when (consp part)
    (let ((pn (xml-name part)))
      (cond ((member pn '("w:t" "w:delText") :test #'string=)
             (write-string (org-escaped-next-words (xml-all-text part)) out))
            ;; one put in or taken out, which no mark would show, by its name
            ((and (docx-change-marks) (member pn '("w:tab" "w:ptab" "w:br" "w:cr") :test #'string=))
             (write-string (org-own-next-words (if (member pn '("w:tab" "w:ptab") :test #'string=)
                                                   "[tab]"
                                                   "[line break]"))
                           out))
            ;; w:ptab is one to a place of the line, as between the parts of a header
            ((member pn '("w:tab" "w:ptab") :test #'string=) (write-char #\Tab out))
            ((member pn '("w:br" "w:cr") :test #'string=)
             (if (equal (xml-attribute part "w:type") "page") (write-string " " out) (format out "\\\\~%")))
            ((string= pn "w:noBreakHyphen") (write-char #\- out))
            ((string= pn "w:sym") (write-string (docx-symbol-words part) out))
            ;; the words with their reading after them in brackets
            ((string= pn "w:ruby")
             (flet ((words (name)
                      (let ((held (xml-child part name)))
                        (if held (with-output-to-string (s) (docx-read-inline held s)) ""))))
               (format out "~a~@[(~a)~]" (words "w:rubyBase")
                       (let ((reading (words "w:rt"))) (and (plusp (length reading)) reading)))))
            ((string= pn "w:footnoteReference")
             (write-string (docx-note-reference :footnote (xml-attribute part "w:id")) out))
            ((string= pn "w:endnoteReference")
             (write-string (docx-note-reference :endnote (xml-attribute part "w:id")) out))
            ((and *office-read-writing* (string= pn "w:commentReference")))
            ((string= pn "w:commentReference")
             (let ((id (xml-attribute part "w:id")))
               (unless (gethash id (docx-reading-comments-met *office-reading*))
                 (setf (gethash id (docx-reading-comments-met *office-reading*)) t)
                 (push id (docx-reading-comment-order *office-reading*)))
               (write-string (docx-note-reference :comment id) out)))
            ;; Word's newer form and an older one for other programs: the newer read, never both
            ((string= pn "mc:AlternateContent")
             (let ((choice (office-alternate-shown part)))
               (when choice (dolist (c (xml-children choice)) (docx-read-run-part c out)))
               (format out "~@[ ~a~]" (docx-older-words part))))
            ((member pn '("w:drawing" "w:pict") :test #'string=) (docx-read-drawn part out))
            ((string= pn "w:object") (write-string (org-own-next-words "[an embedded object]") out))
            ((member pn *docx-field-elements* :test #'string=)
             (write-string (org-own-next-words (or (docx-form-field-words part) "")) out)
             (docx-field-step part (docx-field-writer out)))
            ((string= pn "w:rPr"))
            ;; an element not known: what is in it
            (t (dolist (held (xml-children part)) (docx-read-run-part held out)))))))

;;; Tracked changes

(defun docx-change-marks ()
  "The look of words within the tracked changes around them (*DOCX-CHANGE-HERE*):
underlined when put in, struck when taken out, both when one put in was taken out;
none in a note to write in, where the changes are accepted."
  (and (not *office-read-writing*)
       (append (and (member :inserted *docx-change-here*) '(:underline))
               (and (member :deleted *docx-change-here*) '(:strike)))))

(defun docx-read-changed (changes function)
  "Call FUNCTION, of no arguments, as what each of CHANGES, elements of tracked
changes of a Word document, holds is read, one within another."
  (let* ((did (reverse (mapcar #'docx-change-did changes)))
         (*docx-change-here* (append did *docx-change-here*))
         (*docx-number-doubts* (if (member :deleted did)
                                   (cons :deleted *docx-number-doubts*)
                                   *docx-number-doubts*)))
    (unless (and *office-read-writing* (member :deleted *docx-change-here*))
      (funcall function))))

(defun docx-read-inline (node out)
  "Write the runs, links, fields, changes and marks in NODE (a paragraph or
what it holds) to OUT as Org text. A field's instruction is written where its result begins
\(DOCX-WRITE-FIELD); one never ended, at the end of what is read on its own
\(*DOCX-FIELD-SCOPES*)."
  (let ((*org-words-before* (or *org-words-before* (list ""))))
    (if (eq *docx-fields-open* :none)
        (docx-fields-within (docx-field-writer out) (lambda () (docx-read-inline-children node out)))
        (docx-read-inline-children node out))))

(defun docx-links-made-simple (nodes)
  "NODES, what a paragraph of a Word document or a part of it holds, with each
link written as a field in runs of their own (its beginning, HYPERLINK and the
address, the words, its end) made the one element of a simple field (w:fldSimple)
that says the same: the link's address and its words are then read alike however
it is written. A field begun or ended elsewhere, one of several in a run, or one
with a field in its address stays as it is. Complexity: O(NODES)."
  (flet ((field-character (node)
           ;; what field character alone the run NODE holds
           (and (equal (xml-name node) "w:r")
                (let ((characters (remove-if-not (lambda (part) (equal (xml-name part) "w:fldChar"))
                                                 (xml-children node))))
                  (and characters (null (rest characters)) (xml-attribute (first characters) "w:fldCharType"))))))
    (if (notany #'field-character nodes)
        nodes
        (let* ((nodes (coerce nodes 'simple-vector)) (n (length nodes))
               ;; the number of the run that ends each field, and that its words begin after, by its beginning's
               (ends (make-array n :initial-element nil)) (separates (make-array n :initial-element nil))
               (open '()) (made '()) (i 0))
          (dotimes (k n)
            (let ((type (field-character (svref nodes k))))
              (cond ((equal type "begin")
                     ;; one begun in the instruction of another
                     (when (and open (null (svref separates (first open)))) (setf (svref separates (first open)) :none))
                     (push k open))
                    ((and open (equal type "separate") (null (svref separates (first open))))
                     (setf (svref separates (first open)) k))
                    ((and open (equal type "end")) (setf (svref ends (pop open)) k)))))
          (loop while (< i n)
                do (let* ((end (svref ends i)) (separate (svref separates i))
                          (instruction (and end (integerp separate)
                                            (with-output-to-string (words)
                                              (loop for k from i to separate
                                                    do (dolist (part (xml-children (svref nodes k)))
                                                         (when (equal (xml-name part) "w:instrText")
                                                           (write-string (xml-all-text part) words))))))))
                     (cond ((and instruction (eq (docx-field-reach instruction) :link))
                            (push (list* "w:fldSimple" (list (cons "w:instr" instruction))
                                         (coerce (subseq nodes (1+ separate) end) 'list))
                                  made)
                            (setf i (1+ end)))
                           (t (push (svref nodes i) made) (incf i)))))
          (nreverse made)))))

(defun docx-read-inline-children (node out)
  "Write what NODE holds to OUT as DOCX-READ-INLINE does, within a paragraph
whose fields are open (*DOCX-FIELDS-OPEN*)."
  (let ((runs (make-marked-runs out)))
    (dolist (child (docx-links-made-simple (xml-children node)))
      (when (consp child)
        (let ((name (xml-name child)))
          (cond
            ((string= name "w:r")
             ;; runs of one look, split by spell-checking or editing marks, are marked as one
             (let ((look (append (docx-change-marks) (docx-read-run-look child))))
               (marked-run runs (with-words-of-look (look)
                                  (with-output-to-string (s)
                                    (dolist (part (xml-children child))
                                      (docx-read-run-part part s))))
                           look)))
            ((member name '("w:pPr" "w:proofErr" "w:bookmarkStart" "w:bookmarkEnd" "w:permStart" "w:permEnd")
                     :test #'string=)
             nil)
            (t (marked-runs-end runs)
               (docx-read-inline-other child name out))))))
    (marked-runs-end runs)))

(defun docx-read-inline-other (child name out)
  "Write the inline element CHILD of a paragraph, named NAME and not a run, to
OUT as DOCX-READ-INLINE-CHILDREN does."
  (cond
    ((string= name "w:hyperlink")
     ;; a link within the document (its contents, a cross-reference) as its words
     (let* ((words (with-output-to-string (s) (docx-read-inline child s)))
            (target (office-relation-address (docx-current-relations) (xml-attribute child "r:id")))
            (within (xml-attribute child "w:anchor")))
       (if (and target (plusp (length words)))
           (write-string (org-safe-link (office-value (if (and (plusp (length within)) (not (find #\# target)))
                                                          (format nil "~a#~a" target within)
                                                          target))
                                        words)
                         out)
           (write-string words out))
       (format out "~@[ ~a~]" (docx-words-aside "tip" (list (xml-attribute child "w:tooltip")
                                                            (xml-attribute child "w:docLocation"))))))
    ((docx-change-did child) (docx-read-changed (list child) (lambda () (docx-read-inline child out))))
    ((member name *docx-equations* :test #'string=)
     ;; its own words are read apart from those before it
     (write-string (org-own-next-words (let ((*org-words-before* (list ""))) (docx-equation-words child))) out))
    ((string= name "mc:AlternateContent")
     (let ((choice (office-alternate-shown child)))
       (when choice (docx-read-inline choice out))
       (format out "~@[ ~a~]" (docx-older-words child))))
    ((string= name "w:fldSimple")
     (let ((instruction (or (xml-attribute child "w:instr") "")))
       (multiple-value-bind (reach address more) (docx-field-reach instruction)
         (let ((words (with-output-to-string (s) (docx-read-inline child s))))
           (if (and (eq reach :link) (plusp (length words)))
               ;; what the link does not say, its tip or its frame, said before it as another field's is
               (progn (when more (docx-write-field instruction out))
                      (write-string (org-safe-link (office-value address) words) out))
               (progn (docx-write-field instruction out) (write-string words out)))))))
    ;; what stands around runs, an element not known too: what is in it
    (t (when (string= name "w:sdt")
         (write-string (org-own-next-words (format nil "~@[~a ~]" (docx-control-words child))) out))
       (docx-read-inline child out))))

(defun docx-read-style-inherited (style reader)
  "What READER, a function of a style's plist (DOCX-READING-STYLES), gives of
STYLE, a style's id, or when it gives NIL, of the nearest of the styles it is
based on that it gives something of."
  (loop for id = style then (getf known :based)
        for known = (and id (gethash id (docx-reading-styles *office-reading*)))
        repeat 20
        while known
        thereis (funcall reader known)))

(defun docx-read-heading-level (style own)
  "The heading level of a paragraph of the style STYLE (its id, or NIL) whose
own outline level is OWN (or NIL): 1 for a first-level heading, by its own
level, else its style's, by that one's level or its name, heading N, or those
of the styles it is based on; NIL for no heading, a level below 0 or past 8
none."
  (flet ((named-level (name)
           (multiple-value-bind (m g) (cl-ppcre:scan-to-strings "(?i)^heading\\s*(\\d)$" (or name ""))
             (and m (1- (parse-integer (aref g 0)))))))
    (let ((outline (or own
                       (docx-read-style-inherited style (lambda (known)
                                                          (or (getf known :outline)
                                                              (named-level (getf known :name)))))
                       (named-level style))))
      (and outline (<= 0 outline 8) (1+ outline)))))

(defun docx-read-heading-style (level)
  "The id of the style the Word document being read gives headings of LEVEL, 1 for
the first: the one named heading LEVEL, whatever language its id is in; else one
of that level; NIL for none."
  (let ((other nil))
    (loop for id being the hash-keys of (docx-reading-styles *office-reading*) using (hash-value style)
          do (cond ((string-equal (or (getf style :name) "") (format nil "heading ~d" level))
                    (return-from docx-read-heading-style id))
                   ((and (null other)
                         (member (xml-attribute (getf style :node) "w:type") '(nil "paragraph") :test #'equal)
                         (eql level (docx-read-heading-level id nil)))
                    (setf other id))))
    other))

(defun docx-read-number (paragraph)
  "The DOCX-NUMBER of PARAGRAPH, the next one read of a Word document, when it is
an item of a list, by itself or by its style (List Bullet), counted with those
read before it whatever else it is; NIL when it is of none."
  (let* ((ppr (xml-child paragraph "w:pPr"))
         (numpr (xml-child ppr "w:numPr"))
         (styled (docx-read-style-inherited (xml-attribute (xml-child ppr "w:pStyle") "w:val")
                                            (lambda (known) (getf known :list))))
         (id (or (xml-attribute (xml-child numpr "w:numId") "w:val") (car styled)))
         (level (max 0 (min 8 (or (xml-number (xml-child numpr "w:ilvl") "w:val")
                                  (and (equal id (car styled)) (cdr styled))
                                  0)))))
    ;; the list numbered 0 is none: a paragraph taken out of its style's list
    (when (and id (not (equal id "0")))
      (let ((mark (xml-child ppr "w:rPr")))
        (docx-next-number (docx-reading-numbering *office-reading*) id level
                          :doubts (append (and (some (lambda (child) (eq (docx-change-did child) :deleted))
                                                     (and mark (xml-children mark)))
                                               '(:deleted))
                                          (and (docx-read-on-p (xml-child mark "w:vanish")) '(:hidden))
                                          *docx-number-doubts*))))))

(defun docx-read-paragraph-kind (paragraph)
  "What PARAGRAPH is: (:HEADING LEVEL), (:TITLE), or NIL for text or an item of a
list (DOCX-READ-NUMBER)."
  (let* ((ppr (xml-child paragraph "w:pPr"))
         (style (xml-attribute (xml-child ppr "w:pStyle") "w:val"))
         (heading (docx-read-heading-level style (xml-number (xml-child ppr "w:outlineLvl") "w:val"))))
    (cond (heading (list :heading heading))
          ((and style (cl-ppcre:scan "(?i)^title$" (docx-read-style-name style))) (list :title)))))

(defun docx-read-paragraph-words (paragraph)
  "The words of PARAGRAPH of a Word document as Org text, on as many lines as it
breaks them in: a ¶ marked after them where a tracked change put in or took out
the end of the paragraph but not all of its words."
  (let ((text (string-right-trim '(#\Space #\Tab)
                                 (let ((*org-words-before* (list "")))
                                   (with-output-to-string (s) (docx-read-inline paragraph s)))))
        ;; where every word is part of the change, or it stands in one that did the same, it says so already
        (ends (and (not *office-read-writing*)
                   (remove-if (lambda (end)
                                (or (member (docx-change-did end) *docx-change-here*) (docx-end-said-p paragraph end)))
                              (docx-end-changes paragraph)))))
    (if (null ends)
        text
        (string-left-trim " " (format nil "~a ~a" text
                                      (let ((*docx-change-here* (mapcar #'docx-change-did ends)))
                                        (office-marked-text "¶" (docx-change-marks))))))))

(defun docx-read-held (node name function)
  "Call FUNCTION with each element called NAME (w:tr, w:tc) that NODE, an element
of a Word document, holds itself, in order: right in it, or in what stands around
its rows and cells there, one within another: a tracked change, as which it is read
\(DOCX-READ-CHANGED), the form of an mc:AlternateContent that is read
\(OFFICE-ALTERNATE-SHOWN), or any other element. Words in no such element (a paragraph
between two rows) are given in one of their own."
  (labels ((walk (n)
             (dolist (child (xml-children n))
               (let ((child-name (xml-name child)))
                 (cond ((null child-name))
                       ((string= child-name name) (funcall function child))
                       ((member child-name *docx-table-contents* :test #'string=)
                        (funcall function (list name '() child)))
                       ((docx-change-did child) (docx-read-changed (list child) (lambda () (walk child))))
                       ((string= child-name "mc:AlternateContent") (walk (office-alternate-shown child)))
                       (t (walk child)))))))
    (walk node)))

(defvar *docx-covered-cells* nil
  "While a table of a Word document is read, those of its cells the one above is joined
over (DOCX-COVERED-CELLS), a hash table.")

(defun docx-cell-span (cell)
  "How many columns CELL of a table of a Word document takes, 63 at most."
  (max 1 (min 63 (or (xml-number (first (xml-find-all (xml-child cell "w:tcPr") "w:gridSpan")) "w:val") 1))))

(defun docx-covered-cells (table)
  "A hash table of the cells of TABLE, a table of a Word document, that the one above is
joined over, which no page shows: those that go on with a merge (w:vMerge) in a column where
the row above has a cell of one. Complexity: O(the elements around its rows and cells)."
  (let ((covered (make-hash-table :test 'eq)) (above '()))
    (docx-read-held
     table "w:tr"
     (lambda (row)
       (let ((column (or (xml-number (xml-child (xml-child row "w:trPr") "w:gridBefore") "w:val") 0))
             (merged '()))
         (docx-read-held
          row "w:tc"
          (lambda (cell)
            (let ((merge (xml-child (xml-child cell "w:tcPr") "w:vMerge")))
              ;; ABOVE has the first column and the one after the last of each, in order, as those met here
              (loop while (and above (<= (cdr (first above)) column)) do (pop above))
              (when merge
                (when (and above (<= (car (first above)) column)
                           (member (xml-attribute merge "w:val") '(nil "continue") :test #'equal))
                  (setf (gethash cell covered) t))
                (push (cons column (+ column (docx-cell-span cell))) merged)))
            (incf column (docx-cell-span cell))))
         (setf above (nreverse merged)))))
    covered))

(defun docx-covered-p (part)
  "True when PART, a row or a cell of the table of a Word document being read, is a cell
that the one above it is joined over (DOCX-COVERED-CELLS)."
  (and *docx-covered-cells* (gethash part *docx-covered-cells*)))

(defun docx-read-within (part function)
  "Call FUNCTION, of no arguments, as PART of a table of a Word document, a row or
a cell, is read: its words marked as put in or taken out with it by a tracked
change, and those of a cell covered by the one above it known as such."
  (let* ((properties (xml-child part (if (string= (xml-name part) "w:tr") "w:trPr" "w:tcPr")))
         (*docx-number-doubts* (if (docx-covered-p part)
                                   (cons :merged *docx-number-doubts*)
                                   *docx-number-doubts*)))
    (docx-read-changed (remove-if-not #'docx-change-did (and properties (xml-children properties))) function)))

(defun docx-chunk-words (chunk)
  "What says that the document shows CHUNK, a w:altChunk, a piece of another document, which is not read."
  (let ((target (office-relation-target (docx-current-relations) (xml-attribute chunk "r:id"))))
    (format nil "[a chunk of another document shown here~@[: ~a~], not read]" (and target (office-line target)))))

(defun docx-read-cell (cell)
  "The words of CELL of a table of a Word document, on one line as Org text: each
of its paragraphs, those of a table in it too, an item of a list after what the
document shows before it; as hidden when the cell above is joined over it, and so
too the words of such a cell of a table in it."
  (let ((words '()))
    (labels ((joined (cell)
               (office-marked-text (format nil "~{~a~^ ~}" (nreverse (shiftf words '())))
                                   (and (docx-covered-p cell) (not *office-read-writing*) '(:hidden))))
             (walk (node)
               (dolist (child (xml-children node))
                 (let ((name (xml-name child)))
                   (cond ((null name))
                         ((string= name "w:p")
                          (let* ((number (docx-read-number child))
                                 (text (string-trim " " (docx-read-paragraph-words child))))
                            (push (format nil "~@[~a ~]~a" (and number (not *office-read-writing*)
                                                                (docx-number-said number))
                                          text)
                                  words)))
                         ((member name '("w:tr" "w:tc") :test #'string=)
                          (let ((before (shiftf words '())))
                            (docx-read-within child (lambda () (walk child)))
                            (when words (push (joined child) before))
                            (setf words before)))
                         ((docx-change-did child) (docx-read-changed (list child) (lambda () (walk child))))
                         ((member name *docx-equations* :test #'string=)
                          (push (docx-equation-words child) words))
                         ((string= name "w:altChunk") (push (docx-chunk-words child) words))
                         ((string= name "mc:AlternateContent")
                          (let ((choice (office-alternate-shown child)) (older (docx-older-words child)))
                            (when choice (walk choice))
                            (when older (push older words))))
                         ((string= name "w:r") (push (docx-read-paragraph-words (list "w:p" '() child)) words))
                         ;; a table, what stands around its rows told as it is met, and any other element
                         (t (let ((said (cond ((string= name "w:tbl") (docx-table-described child))
                                              ((string= name "w:sdt") (docx-control-words child)))))
                              (when said (push said words)))
                            (if (string= name "w:tbl")
                                (let ((*docx-covered-cells* (docx-covered-cells child))) (walk child))
                                (walk child))))))))
      (docx-read-within cell (lambda () (walk cell)))
      (joined cell))))

(defun docx-read-table (table out)
  "Write the table TABLE to OUT as an Org table, a rule under its first row."
  (let ((rows '()) (*docx-covered-cells* (docx-covered-cells table)))
    (docx-read-held
     table "w:tr"
     (lambda (row)
       (let ((cells '()))
         (docx-read-within
          row
          (lambda ()
            (docx-read-held
             row "w:tc"
             (lambda (cell)
               ;; a cell spanning columns, empty ones after it, so that the columns line up;
               ;; each cell takes room in the note, an empty one too
               (let ((text (docx-read-cell cell))
                     (span (docx-cell-span cell)))
                 (office-spend (+ (length text) span))
                 (push text cells)
                 (loop repeat (1- span) do (push "" cells)))))))
         (when cells (push (nreverse cells) rows)))))
    (org-write-table-rows (nreverse rows) out)))

(defun docx-caption-p (paragraph)
  "True when PARAGRAPH, a w:p, has the style Word gives the caption of a table or a picture."
  (let* ((ppr (xml-child paragraph "w:pPr")) (style (and ppr (xml-child ppr "w:pStyle"))))
    (and style (string-equal (docx-read-style-name (xml-attribute style "w:val")) "caption"))))

(defun docx-write-item (text number written out)
  "Write the item TEXT of a list to OUT with its NUMBER, a DOCX-NUMBER: as the
document shows it, or in a note to write in as Org writes a list, which counts
from 1 itself unless an item says its number. WRITTEN is a table of the last
number of each level of the list."
  (let* ((level (docx-number-level number)) (count (docx-number-count number))
         (begins (and count (/= count (1+ (gethash level written 0))))))
    (loop for deeper from (1+ level) to 8 do (remhash deeper written))
    (setf (gethash level written) (or count 0))
    (format out "~a~a ~a~%" (spaces (* 2 level))
            (if *office-read-writing*
                (format nil "~:[-~;~:*~d.~]~@[ [@~d]~]" count (and begins count))
                (docx-item-mark number))
            text)))

(defun docx-write-block-words (text out)
  "Write TEXT, Org text that stands between the paragraphs of a Word document, to OUT as a paragraph of its own."
  (office-spend (length text))
  (format out "~a~%~%" text))

(defun docx-read-block (node out)
  "Write the paragraphs and tables of NODE (a body, a cell, a note) to OUT as
Org text: a heading's words kept from Org's meaning (ORG-HEADING-WORDS), one with
no words read as the empty paragraph it looks like; a numbered item, heading or
title with what the document shows before it (DOCX-ITEM-MARK), and in a note to
write in an item alone, told the number to go on from; a chunk of another
document said to be there. The fields begun in NODE may end in a later paragraph
of it (DOCX-FIELD-STEP)."
  (when (eq *docx-fields-open* :none)
    (return-from docx-read-block
      (docx-fields-within (docx-field-writer out) (lambda () (docx-read-block node out)))))
  (let* ((in-list nil) (captioned nil)
         ;; in a note to write in, the last number of each level of the list being written
         (written (make-hash-table))
         (elements (remove-if-not #'consp (xml-children node)))
         (following elements))
    (dolist (child elements)
      (pop following)
      (when (consp child)
        (let ((name (xml-name child)))
          (cond
            ;; to write in, a caption before a table its #+caption:
            ((and *office-read-writing* (string= name "w:p")
                  (docx-caption-p child) (equal (xml-name (first following)) "w:tbl"))
             (docx-read-number child)
             (format out "#+caption: ~a~%"
                     (string-trim " " (org-safe-line (with-output-to-string (s) (docx-read-inline child s))
                                                     :escaped t)))
             (setf captioned t))
            ((string= name "w:p")
             (let* ((number (docx-read-number child))
                    (kind (and (not *docx-read-no-headings*) (docx-read-paragraph-kind child)))
                    (text (docx-read-paragraph-words child))
                    (blank (blank-text-p text))
                    (kind (if blank nil kind))
                    ;; what the document shows before a heading, a title or a heading of no words
                    (said (and number (not *office-read-writing*) (docx-number-said number)))
                    (item (and number (not kind)
                               (not (and blank *office-read-writing* (docx-read-paragraph-kind child)))))
                    ;; each line Org would read as structure set in by a space, after a break too
                    (text (if (eq (first kind) :heading) text (org-guarded-lines text))))
               (office-spend (length text))
               ;; a list ended by a blank line, so that what follows is not taken into its last item
               (when (and in-list (not item) (or kind (not blank)))
                 (terpri out)
                 (setf in-list nil))
               (cond
                 ((eq (first kind) :heading)
                  (format out "~a ~@[~a ~]~a~%~%" (make-string (second kind) :initial-element #\*) said
                          (org-heading-words (org-safe-line text :escaped t))))
                 (kind (format out "#+title: ~@[~a ~]~a~%~%" said (org-safe-line text :escaped t)))
                 (item (unless in-list (clrhash written))
                       (setf in-list t)
                       (docx-write-item text number written out))
                 ((not blank) (format out "~a~%~%" text)))))
            ((string= name "w:tbl")
             (setf in-list nil)
             (unless captioned (terpri out))
             (setf captioned nil)
             (let ((said (docx-table-words child))) (when said (docx-write-block-words said out)))
             (docx-read-table child out))
            ;; a chunk of another document (HTML, RTF, a document) Word shows here, listed as embedded
            ((string= name "w:altChunk")
             (when in-list (terpri out) (setf in-list nil))
             (docx-write-block-words (docx-chunk-words child) out))
            ((member name *docx-equations* :test #'string=)
             (when in-list (terpri out) (setf in-list nil))
             (docx-write-block-words (org-guarded-lines (docx-equation-words child)) out))
            ((string= name "mc:AlternateContent")
             (let ((choice (office-alternate-shown child)) (older (docx-older-words child)))
               (when choice (docx-read-block choice out))
               (when older (docx-write-block-words older out))))
            ;; paragraphs put in or taken out whole
            ((docx-change-did child) (docx-read-changed (list child) (lambda () (docx-read-block child out))))
            ((string= name "w:r")
             (docx-write-block-words (org-guarded-lines (docx-read-paragraph-words (list "w:p" '() child))) out))
            ;; what stands around paragraphs, an element not known too: what is in it
            (t (let ((said (and (string= name "w:sdt") (docx-control-words child))))
                 (when said (docx-write-block-words said out)))
               (docx-read-block child out))))))))

;;; Its look: pages, fonts, styles, what is set by hand

(defun docx-twips-cm (twips)
  "TWIPS, twentieths of a point, in centimetres, as words: 2.54."
  (format nil "~,2f" (/ twips 567.0)))

(defun points-text (points)
  "POINTS, a number, as LaTeX and words take it: 12 or 13.5, never 27/2."
  (if (integerp points)
      (format nil "~d" points)
      (string-right-trim "." (string-right-trim "0" (format nil "~,2f" (float points))))))

(defun docx-twips-pt (twips)
  "TWIPS, twentieths of a point, in points, as words: 12 or 13.5."
  (points-text (/ twips 20)))

(defun docx-read-theme-fonts ()
  "The document's theme's fonts: its headings' and its text's, two values, or NIL."
  (let ((theme (office-reading-part (office-related-part "/theme" "word/theme/theme1.xml"))))
    (flet ((latin (name) (let* ((font (and theme (first (xml-find-all theme name))))
                                (latin (and font (xml-child font "a:latin"))))
                           (and latin (xml-attribute latin "typeface")))))
      (values (latin "a:majorFont") (latin "a:minorFont")))))

(defun docx-read-properties (ppr rpr)
  "What the paragraph properties PPR and run properties RPR say of a look, a
plist of those they set: :FONT (a name, or (:THEME :MAJOR) or (:THEME :MINOR)),
:SIZE (half points), :BOLD, :ITALIC, :CAPS, :COLOUR (RRGGBB), :BEFORE, :AFTER, :LINE and
:LINE-RULE, :LEFT, :FIRST, :HANGING, :ALIGN."
  (let ((look '()))
    (flet ((put (key value) (setf (getf look key) value))
           (on (element) (docx-read-on-p element)))
      (when rpr
        (let ((fonts (xml-child rpr "w:rFonts")))
          (when fonts
            (let ((name (xml-attribute fonts "w:ascii")) (theme (xml-attribute fonts "w:asciiTheme")))
              (cond (name (put :font name))
                    (theme (put :font (list :theme (if (search "major" theme) :major :minor))))))))
        (let ((size (xml-number (xml-child rpr "w:sz") "w:val"))) (when size (put :size size)))
        (let ((colour (xml-attribute (xml-child rpr "w:color") "w:val")))
          (when (and colour (cl-ppcre:scan "^[0-9A-Fa-f]{6}$" colour)) (put :colour colour)))
        (loop for (name key) in '(("w:b" :bold) ("w:i" :italic) ("w:caps" :caps) ("w:smallCaps" :caps))
              for element = (xml-child rpr name)
              when element do (put key (on element))))
      (when ppr
        (let ((spacing (xml-child ppr "w:spacing")))
          (when spacing
            (loop for (attribute key) in '(("w:before" :before) ("w:after" :after) ("w:line" :line))
                  for value = (xml-number spacing attribute)
                  when value do (put key value))
            (when (xml-attribute spacing "w:lineRule") (put :line-rule (xml-attribute spacing "w:lineRule")))))
        (let ((indent (xml-child ppr "w:ind")))
          (when indent
            (loop for (attributes key) in '((("w:left" "w:start") :left)
                                            (("w:firstLine") :first)
                                            (("w:hanging") :hanging))
                  for value = (some (lambda (a) (xml-number indent a)) attributes)
                  when value do (put key value))))
        (let ((align (xml-child ppr "w:jc"))) (when align (put :align (xml-attribute align "w:val"))))))
    look))

(defun docx-read-merge (under over)
  "The look OVER on top of UNDER, both plists as DOCX-READ-PROPERTIES gives."
  (let ((merged (copy-list under)))
    (loop for (key value) on over by #'cddr do (setf (getf merged key) value))
    merged))

(defun docx-read-defaults ()
  "The look of text before any style, the document's defaults."
  (let* ((styles (office-reading-part (office-related-part "/styles" "word/styles.xml")))
         (defaults (and styles (first (xml-find-all styles "w:docDefaults"))))
         (rpr (and defaults (first (xml-find-all defaults "w:rPr"))))
         (ppr (and defaults (first (xml-find-all defaults "w:pPr")))))
    (docx-read-merge '(:size 20) (docx-read-properties ppr rpr))))

(defun docx-read-style-look (id &optional (depth 0))
  "The look of the style ID, through the styles it is based on, without the
defaults; worked out once for each style."
  (flet ((look ()
           (let ((style (getf (gethash id (docx-reading-styles *office-reading*)) :node)))
             (if (or (null style) (> depth 20))
                 '()
                 (let ((based (xml-child style "w:basedOn")))
                   (docx-read-merge (if based (docx-read-style-look (xml-attribute based "w:val") (1+ depth)) '())
                                    (docx-read-properties (xml-child style "w:pPr") (xml-child style "w:rPr"))))))))
    (if (plusp depth)
        (look)
        (let ((known (office-reading-parts *office-reading*)) (key (list :style-look id)))
          (multiple-value-bind (look found) (gethash key known)
            (if found look (setf (gethash key known) (look))))))))

(defun docx-read-default-style ()
  "The id of the style of paragraphs that name none (Normal)."
  (loop for id being the hash-keys of (docx-reading-styles *office-reading*) using (hash-value style)
        for node = (getf style :node)
        when (and (equal (xml-attribute node "w:type") "paragraph") (xml-flag-p node "w:default"))
        return id))

(defun docx-read-style-name (id)
  "The name the style ID is shown by."
  (or (getf (gethash id (docx-reading-styles *office-reading*)) :name) id))

(defun docx-read-font-name (font major minor)
  "FONT as DOCX-READ-PROPERTIES gives it, a name: a theme's font by its name, and which it is."
  (cond ((stringp font) font)
        ((equal font '(:theme :major)) (format nil "~a (the theme's headings font)" (or major "unknown")))
        ((equal font '(:theme :minor)) (format nil "~a (the theme's text font)" (or minor "unknown")))
        (t "unknown")))

(defun docx-read-lines-words (look)
  "LOOK's line spacing as words: single, 1.15 lines, exactly 14 pt, at least 12 pt."
  (let ((line (getf look :line)) (rule (getf look :line-rule)))
    (cond ((null line) "single")
          ((equal rule "exact") (format nil "exactly ~a pt" (docx-twips-pt line)))
          ((equal rule "atLeast") (format nil "at least ~a pt" (docx-twips-pt line)))
          ((= line 240) "single")
          (t (format nil "~a lines" (points-text (/ line 240)))))))

(defun docx-read-indent-words (look)
  "LOOK's indentation as words, or an empty string."
  (let ((left (getf look :left)) (first (getf look :first)) (hanging (getf look :hanging)))
    (format nil "~{~a~^, ~}"
            (remove nil (list (and left (plusp left) (format nil "~a cm" (docx-twips-cm left)))
                              (and first (plusp first) (format nil "first line ~a cm" (docx-twips-cm first)))
                              (and hanging (plusp hanging) (format nil "hanging ~a cm" (docx-twips-cm hanging))))))))

(defun docx-read-align-words (align)
  "Word's alignment ALIGN in words: left, centred, right, justified."
  (cond ((null align) "left")
        ((member align '("both" "distribute") :test #'string=) "justified")
        ((string= align "center") "centred")
        ((member align '("start") :test #'string=) "left")
        ((member align '("end") :test #'string=) "right")
        (t align)))

(defparameter *docx-read-most-stand-ins* 16
  "The most fonts a document uses that are not installed whose stand-in, the
font shown in their place, the note of a Word document names.")

(defun docx-read-font-here (family installed stand-ins)
  "Whether FAMILY is installed here, as words: installed, or shown in what
stands in for it; INSTALLED, the families installed (INSTALLED-FONT-FAMILIES
of every kind), or NIL when fontconfig is not here. STAND-INS, a cons whose
car counts the stand-ins asked for so far: past *DOCX-READ-MOST-STAND-INS*
a missing font is said to be missing alone."
  (cond ((null installed) "not known (no fontconfig)")
        ((gethash family installed) "installed")
        ((>= (car stand-ins) *docx-read-most-stand-ins*) "not installed")
        (t (incf (car stand-ins))
           (let* ((found (fontconfig-match family "%{family}|%{familylang}"))
                  (bar (and found (position #\| found)))
                  (shown (and bar (own-family (subseq found 0 bar)
                                              (string-trim '(#\Newline) (subseq found (1+ bar)))))))
             (if (and shown (plusp (length shown)))
                 (format nil "not installed: shown in ~a" shown)
                 "not installed")))))

(defun docx-read-font-alternatives ()
  "A hash table from the name of each font in the document's table of fonts
to the font it names to stand in where it is missing."
  (let ((table (office-reading-part (office-related-part "/fontTable" "word/fontTable.xml")))
        (alternatives (make-hash-table :test 'equal)))
    (dolist (font (and table (xml-find-all table "w:font")) alternatives)
      (let ((alt (xml-child font "w:altName")))
        (when alt (setf (gethash (xml-attribute font "w:name") alternatives) (xml-attribute alt "w:val")))))))

(defun docx-read-first-words (node)
  "The first words of the text of NODE, at most 40 characters and an ellipsis."
  ;; the start of the text alone: a paragraph's nested ones never walked whole again
  (let ((text (string-trim " " (xml-all-text node 200))))
    (if (> (length text) 40) (format nil "~a..." (subseq text 0 40)) text)))

(defun docx-read-pages (s body)
  "Write to stream S the table of the pages of each section of BODY, a
document's body: its paper, margins, columns and headers and footers."
  (format s "** Pages~%| Section | Paper | Margins: top, bottom, left, right | Columns | Headers, footers |~%|-~%")
  (office-write-lines
   s (loop for section in (and body (xml-find-all body "w:sectPr")) for n from 1 collect (cons n section))
   (lambda (numbered)
     (destructuring-bind (n . section) numbered
       (let* ((size (xml-child section "w:pgSz"))
             (margins (xml-child section "w:pgMar"))
             (cols (xml-child section "w:cols"))
             (w (xml-number size "w:w")) (h (xml-number size "w:h"))
             (paper (and w h (let ((short (min w h)) (long (max w h)))
                               (loop for (name sw sh) in '(("A4" 11906 16838)
                                                           ("Letter" 12240 15840)
                                                           ("Legal" 12240 20160)
                                                           ("A3" 16838 23811)
                                                           ("A5" 8391 11906))
                                     when (and (< (abs (- short sw)) 30) (< (abs (- long sh)) 30)) return name))))
             (columns (or (xml-number cols "w:num") 1)))
         (format nil "| ~d | ~:[~a × ~a cm~*~;~*~*~a~]~@[, ~a~] | ~{~a~^, ~} cm | ~d~:[~*~;, ~a ~
cm apart~] | ~a |~%"
                 n paper (if w (docx-twips-cm w) "?") (if h (docx-twips-cm h) "?") paper
                 (and w h (if (> w h) "landscape" "portrait"))
                 (mapcar (lambda (a) (let ((v (xml-number margins a))) (if v (docx-twips-cm v) "?")))
                         '("w:top" "w:bottom" "w:left" "w:right"))
                 columns (> columns 1)
                 (let ((space (xml-number cols "w:space"))) (if space (docx-twips-cm space) "?"))
                 (format nil "~d~:[~;, the first page its own~]"
                         (+ (length (xml-find-all section "w:headerReference"))
                            (length (xml-find-all section "w:footerReference")))
                         (xml-child section "w:titlePg"))))))
   "| And ~:d sections more (*office-most-listed*) |~%"))

(defun docx-read-by-hand-words (look)
  "What LOOK, a paragraph's properties set by hand, sets, as a list of words:
spacing before and after, lines, indentation and alignment."
  (remove nil (list (and (getf look :before) (format nil "~a pt before" (docx-twips-pt (getf look :before))))
                    (and (getf look :after) (format nil "~a pt after" (docx-twips-pt (getf look :after))))
                    (and (getf look :line) (format nil "lines ~a" (docx-read-lines-words look)))
                    (let ((indent (docx-read-indent-words look)))
                      (and (plusp (length indent)) (format nil "indented ~a" indent)))
                    (and (getf look :align) (docx-read-align-words (getf look :align))))))

(defun docx-read-paragraph-styles (paragraphs normal)
  "What PARAGRAPHS, those of a Word document's body, say of its styles, as
four values: a table of how many paragraphs use each style, by its id (NORMAL,
the default style's, for those naming none); the styles in the order first
used; the paragraphs set by hand, each (FIRST-WORDS . PROPERTIES), at most
*OFFICE-MOST-LISTED* of them, the last first; and how many there are."
  (let ((used (make-hash-table :test 'equal)) (order '()) (by-hand '()) (count 0))
    (dolist (paragraph paragraphs)
      (let* ((ppr (xml-child paragraph "w:pPr"))
             (style (or (let ((s (and ppr (xml-child ppr "w:pStyle")))) (and s (xml-attribute s "w:val"))) normal
                        "Normal"))
             (direct (docx-read-properties ppr nil)))
        (unless (gethash style used) (push style order))
        (incf (gethash style used 0))
        (office-spend 0)
        (when direct
          (let ((words (docx-read-first-words paragraph)))
            (when (plusp (length words))
              (incf count)
              (when (<= count *office-most-listed*)
                (push (cons words direct) by-hand)))))))
    (values used (nreverse order) by-hand count)))

(defun docx-read-run-fonts (body major minor use-font)
  "Read the runs of BODY, a Word document's body, each once wherever it is
nested: USE-FONT, a function of a font and where it is used, is called for each
font a run's character style or the run itself sets (MAJOR and MINOR the
theme's fonts). Returns a table of the runs whose font or size is set by hand,
by those words, each (COUNT FIRST-WORDS)."
  (let ((by-hand (make-hash-table :test 'equal)))
    (dolist (run (and body (xml-find-all body "w:r")) by-hand)
      (let* ((rpr (xml-child run "w:rPr"))
             (character (let ((s (and rpr (xml-child rpr "w:rStyle")))) (and s (xml-attribute s "w:val"))))
             (own (docx-read-properties nil rpr)))
        (when character
          (let ((font (getf (docx-read-style-look character) :font)))
            (when font (funcall use-font font (format nil "~a (character style)" (docx-read-style-name character))))))
        (when (or (getf own :font) (getf own :size))
          (let ((key (format nil
                             "~@[~a~]~@[, ~a pt~]"
                             (and (getf own :font) (docx-read-font-name (getf own :font) major minor))
                             (and (getf own :size) (docx-twips-pt (* 10 (getf own :size)))))))
            (when (getf own :font) (funcall use-font (getf own :font) "set by hand"))
            (let ((entry (gethash key by-hand)))
              (setf (gethash key by-hand)
                    (list (1+ (or (first entry) 0)) (or (second entry) (docx-read-first-words run)))))))))))

(defun docx-read-look (s)
  "Write to S the section saying how the document looks: its pages, the fonts
it uses and whether they are installed here, the paragraph styles used with
their size and spacing, and what is set by hand (at most *OFFICE-MOST-LISTED*
paragraphs), each line taken from the room left for the note (OFFICE-SPEND)."
  (multiple-value-bind (major minor) (docx-read-theme-fonts)
    (let* ((document (office-reading-part (office-main-part)))
           (body (and document (first (xml-find-all document "w:body"))))
           (paragraphs (and body (xml-find-all body "w:p")))
           (defaults (docx-read-defaults))
           (normal (docx-read-default-style))
           (fonts (make-hash-table :test 'equal))
           (font-table (docx-read-font-alternatives)))
      (flet ((use-font (font where)
               (let ((name (docx-read-font-name font major minor)))
                 (pushnew where (gethash name fonts) :test #'string=)))
             (cell (text) (org-table-field-text (org-safe-line text))))
        (multiple-value-bind (used order by-hand-paragraphs by-hand-count)
            (docx-read-paragraph-styles paragraphs normal)
          (let ((by-hand-runs (docx-read-run-fonts body major minor #'use-font)))
            (format s "* Its look~%~%")
            (docx-read-pages s body)
            (format s "~%** Paragraph styles used~%~
| Style | Paragraphs | Font | Size | Before | After | Lines | Indent | Align |~%|-~%")
            ;; the fonts of every style are counted, the rows of no more of them than a list shows
            (let ((looks (loop for id in order
                               collect (cons id (docx-read-merge
                                                 defaults
                                                 (docx-read-merge (if (and normal (not (equal id normal)))
                                                                      (docx-read-style-look normal) '())
                                                                  (docx-read-style-look id)))))))
              (loop for (id . look) in looks
                    when (getf look :font) do (use-font (getf look :font) (docx-read-style-name id)))
              (office-write-lines
               s looks
               (lambda (styled)
                 (destructuring-bind (id . look) styled
                   (format nil "| ~a | ~d | ~a~:[~; bold~]~:[~; italic~] | ~a pt | ~a pt | ~a pt | ~a | ~a | ~a |~%"
                           (cell (docx-read-style-name id)) (gethash id used)
                           (if (getf look :font) (cell (docx-read-font-name (getf look :font) major minor)) "?")
                           (getf look :bold) (getf look :italic)
                           (docx-twips-pt (* 10 (or (getf look :size) 20)))
                           (docx-twips-pt (or (getf look :before) 0)) (docx-twips-pt (or (getf look :after) 0))
                           (docx-read-lines-words look) (docx-read-indent-words look)
                           (docx-read-align-words (getf look :align)))))
               "| And ~:d styles more (*office-most-listed*) |~%"))
            (format s "~%** Fonts~%| Font | Used by | Stands in where missing | Here |~%|-~%")
            (let ((names '()) (installed (installed-font-families :every-kind t)) (stand-ins (list 0)))
              (maphash (lambda (name where) (push (cons name (reverse where)) names)) fonts)
              (office-write-lines
               s (sort names #'string< :key #'car)
               (lambda (entry)
                 (let ((family (let ((paren (search " (" (car entry))))
                                 (if paren (subseq (car entry) 0 paren) (car entry))))
                       (users (cdr entry)))
                   (format nil "| ~a | ~{~a~^, ~}~@[, and ~:d more~] | ~a | ~a |~%"
                           (cell (car entry))
                           (mapcar #'cell (subseq users 0 (min (length users) *office-most-listed*)))
                           (and (> (length users) *office-most-listed*) (- (length users) *office-most-listed*))
                           (cell (or (gethash family font-table) ""))
                           (if (string= family "unknown") "" (docx-read-font-here family installed stand-ins)))))
               "| And ~:d fonts more (*office-most-listed*) |~%"))
            (when (or by-hand-paragraphs (plusp (hash-table-count by-hand-runs)))
              (format s "~%** Set by hand, not by a style~%")
              (dolist (entry (reverse by-hand-paragraphs))
                (let ((line (format nil "- Paragraph \"~a\" :: ~{~a~^, ~}~%"
                                    (org-safe-line (car entry)) (docx-read-by-hand-words (cdr entry)))))
                  (office-spend (length line))
                  (write-string line s)))
              (when (> by-hand-count *office-most-listed*)
                (format s "- And ~:d paragraphs more (*office-most-listed*)~%" (- by-hand-count *office-most-listed*)))
              (office-write-lines
               s (loop for key being the hash-keys of by-hand-runs using (hash-value value) collect (cons key value))
               (lambda (run)
                 (destructuring-bind (key . value) run
                   (format nil "- Text in ~a :: ~d run~:p, first \"~a\"~%"
                           (org-safe-term key) (first value) (org-safe-line (second value)))))
               "- And ~:d fonts and sizes more set by hand (*office-most-listed*)~%"))
            (terpri s)))))))

(defun docx-header-parts ()
  "The headers and footers of the Word document being read, by the names of their
parts, each (\"Header\" . PART) or (\"Footer\" . PART): those its sections refer
to, whatever type their relations have, and those a relation's type says are one."
  (let* ((main (office-main-part)) (relations (office-part-relations main)) (parts '()))
    (flet ((note (kind part) (when part (pushnew (cons kind part) parts :test #'equal))))
      (loop for (kind reference type) in '(("Header" "w:headerReference" "/header")
                                           ("Footer" "w:footerReference" "/footer"))
            do (let ((seen (make-hash-table :test 'equal)))
                 ;; a section each may have one: each part once
                 (dolist (element (xml-find-all (office-reading-part main) reference))
                   (let ((id (xml-attribute element "r:id")))
                     (unless (gethash id seen)
                       (setf (gethash id seen) t)
                       (note kind (office-relation-target relations id))))))
               (dolist (relation (office-related-all relations type))
                 (note kind (getf relation :target)))))
    (sort parts #'string< :key #'cdr)))

(defun docx-older-notes (part)
  "How many forms PART of the Word document read, its footnotes, endnotes or
comments, has around whole notes with words the form read has not; NIL for none."
  (when (loop for (kind usual) in '(("/footnotes" "word/footnotes.xml") ("/endnotes" "word/endnotes.xml")
                                    ("/comments" "word/comments.xml"))
                thereis (string= part (office-part-name (office-related-part kind usual))))
    (let ((count (count-if #'docx-older-words
                           (xml-outermost (office-reading-part part) '("mc:AlternateContent")
                                          :except '("w:footnote" "w:endnote" "w:comment")))))
      (and (plusp count) count))))

(defun docx-field-data-held (text words-too)
  "What TEXT, that of a part of a Word document, holds of the data of fields, and with
WORDS-TOO of other text, as OFFICE-NOT-SHOWN-IN gives them; counted in the text, so
that a part not whole is told of too. Complexity: O(TEXT)."
  (flet ((counted (scanner text)
           (let ((count 0)) (cl-ppcre:do-scans (start end begins ends scanner text count) (incf count)))))
    (let ((data (counted "<(?:[^<>\\s/:]+:)?fldData[\\s/>]" text))
          (other (if words-too
                     (counted "(?:>|<!\\[CDATA\\[)[^<>\\w]*\\w[^<]*"
                              (cl-ppcre:regex-replace-all "<(?:[^<>\\s/:]+:)?fldData(?:\\s[^<>]*)?>[^<]*" text ""))
                     0)))
      (append (and (plusp data) (list (list data "field's own data" "fields' own data")))
              (and (plusp other) (list (list other "piece of text" "pieces of text")))))))

(defun docx-parts-not-shown ()
  "The parts of the Word document read whose words its note does not show, as
OFFICE-PARTS-SAID takes them, and the names of those that could not be read, as
two lists: known once the note's text is made. Shown are its text, its headers and
footers, its notes and comments, the charts and diagrams met and what it says of
itself; a drawing's stored picture of a diagram is, when the diagram's words are
the same."
  (let ((shown (make-hash-table :test 'equal)) (graphics (office-reading-graphic-words *office-reading*))
        (hidden '()) (unread '()))
    (dolist (part (list* (office-main-part) "docProps/core.xml" "docProps/app.xml"
                         (office-related-part "/footnotes" "word/footnotes.xml")
                         (office-related-part "/endnotes" "word/endnotes.xml")
                         (office-related-part "/comments" "word/comments.xml")
                         (append (mapcar #'cdr (docx-header-parts)) (alexandria:hash-table-keys graphics))))
      (when part (setf (gethash (office-part-name part) shown) t)))
    (loop for (part . holds) in (docx-text-parts)
          for shown-p = (gethash part shown)
          for older = (and (member :words holds) (docx-older-notes part))
          for kinds = (append (and (member :data holds)
                                   (docx-field-data-held (office-reading-text part :keep nil) (not shown-p)))
                              (and older (list (list older "note with other words for other programs"
                                                     "notes with other words for other programs"))))
          do (cond ((member :unread holds) (push part unread))
                   (kinds (push (cons part kinds) hidden))
                   ((or shown-p (member :data holds) (not (member :words holds))))
                   ((not (office-drawing-of-shown-p part (office-reading-text part :keep nil)))
                    (push (list part) hidden))))
    (values hidden unread)))

(defun docx-read-headers (s)
  "Write to S the section giving the text of the document's headers and
footers, when it has any."
  (let ((parts (docx-header-parts)))
    (when parts
      (format s "* Headers and footers~%")
      (dolist (part parts)
        (let ((tree (office-reading-part (cdr part)))
              (kind (if (string= (car part) "Header") :header :footer)))
          (format s "- ~a (~a) :: ~a~%" (car part) (org-safe-term (cdr part))
                  (if tree
                      (string-trim " " (org-safe-line (docx-read-story (xml-root tree) kind (cdr part)) :escaped t))
                      ""))))
      (terpri s))))

;;; The note

(defun docx-reaching-fields ()
  "The fields of the Word document being read that reach outside it, as two
lists: the addresses its HYPERLINK fields link to, and the instructions of
those that fetch from elsewhere or run something (*DOCX-REACHING-FIELDS*); and as a
third those of the fields left out where they stand that have words of their own
\(DOCX-QUIET-FIELD-SAYS); from every part of it that has one (DOCX-TEXT-PARTS).
None is run."
  (let ((links '()) (reaching '()) (quiet '()))
    (loop for (part . holds) in (docx-text-parts)
          when (member :fields holds) do
      (dolist (instruction (docx-field-instructions (office-reading-part part)))
        (multiple-value-bind (reach what) (docx-field-reach instruction)
          (case reach
            (:link (push what links))
            (:reaches (push (tuatara.display:shorten-string what *office-value-length-limit*) reaching))
            (:quiet (let ((says (docx-quiet-field-says instruction))) (when says (push says quiet))))))))
    (values links reaching quiet)))

(defun docx-read-about (path)
  "The first section of the note of the Word document at PATH
\(OFFICE-PACKAGE-ABOUT), with the template attached to it, its variables, the
fields left out where they stand, those that fetch or run (DOCX-REACHING-FIELDS) and
its comments."
  (let* ((settings-part (office-related-part "/settings" "word/settings.xml"))
         (settings (office-reading-part settings-part))
         (attached (and settings (first (xml-find-all settings "w:attachedTemplate"))))
         (template (and attached (office-relation-address (office-part-relations settings-part)
                                                          (xml-attribute attached "r:id"))))
         (variables (loop for variable in (and settings (xml-find-all settings "w:docVar"))
                          collect (format nil "~a = ~a" (xml-attribute variable "w:name")
                                          (xml-attribute variable "w:val")))))
    (multiple-value-bind (links reaching quiet) (docx-reaching-fields)
      (office-package-about path :what "document" :program "Word" :usual "word/document.xml"
                                 :more (flet ((line (label words)
                                                (and words (format nil "- ~a :: ~{~a~^, ~}~%" label
                                                                   (mapcar #'metadata-line (office-listed words))))))
                                         (format nil "~@[- Attached template :: ~a (not fetched)~%~]~@[~a~]~@[~a~]"
                                                 (and template (org-safe-line template))
                                                 (line "Document variables" variables)
                                                 (line "Fields that number or refer" quiet)))
                                 :outside links :reaching reaching
                                 :comments (hash-table-count (docx-reading-comments *office-reading*))))))

(defun docx-read-footnote-lines (text out)
  "Write to OUT the definition of each footnote and endnote TEXT, Org text read
of a Word document, refers to ([fn:1], [fn:e1], by their labels as
DOCX-READ-LABEL writes them), in the order first referred to, as Org
footnotes; true when there was one."
  (let ((ids '()) (met (make-hash-table :test 'equal)))
    (cl-ppcre:do-register-groups (id) ("\\[fn:([A-Za-z0-9_-]+)\\]" text)
      (unless (gethash id met)
        (setf (gethash id met) t)
        (push id ids)))
    (let ((any nil))
      (dolist (id (reverse ids) any)
        (let ((note (gethash id (docx-reading-footnotes *office-reading*))))
          (when note
            (setf any t)
            (let ((words (if (char= (char id 0) #\e)
                             (docx-read-story note :endnote (office-related-part "/endnotes" "word/endnotes.xml"))
                             (docx-read-story note :footnote (office-related-part "/footnotes" "word/footnotes.xml")))))
              (format out "[fn:~a] ~a~%" id (string-trim '(#\Space #\Newline) words)))))))))

(defun docx-comment-words (id comment)
  "What the note says of COMMENT, a w:comment of the Word document being read: who
wrote it, when, and its words, on one line; ID, its id, told when it is not NIL."
  (format nil "Comment ~@[~a ~]by ~a~@[, ~a~]: ~a"
          (and id (office-line id))
          (office-line (or (xml-attribute comment "w:author") "someone"))
          (let ((date (xml-attribute comment "w:date"))) (and date (office-line date)))
          (string-trim " " (org-safe-line (docx-read-story comment :comment
                                                           (office-related-part "/comments" "word/comments.xml"))
                                          :escaped t))))

(defun docx-read-loose-notes (text out)
  "Write to OUT a section with the footnotes, endnotes and comments the Word
document being read holds that TEXT, Org text read of it, refers to nowhere,
which Word does not show; nothing when there are none."
  (let ((met (make-hash-table :test 'equal)) (lines '()))
    (cl-ppcre:do-register-groups (id) ("\\[fn:([A-Za-z0-9_-]+)\\]" text) (setf (gethash id met) t))
    (loop for id being the hash-keys of (docx-reading-footnotes *office-reading*) using (hash-value note)
          unless (gethash id met)
            do (let* ((endnote (uiop:string-prefix-p "e" id))
                      (kind (if endnote :endnote :footnote))
                      (part (if endnote
                                (office-related-part "/endnotes" "word/endnotes.xml")
                                (office-related-part "/footnotes" "word/footnotes.xml")))
                      (words (string-trim " " (org-safe-line (docx-read-story note kind part) :escaped t))))
                 (unless (blank-text-p words)
                   (push (format nil "~:[Footnote~;Endnote~] ~a: ~a" endnote (string-left-trim "e" id) words) lines))))
    (loop for id being the hash-keys of (docx-reading-comments *office-reading*) using (hash-value comment)
          unless (gethash id (docx-reading-comments-met *office-reading*))
            do (push (docx-comment-words id comment) lines))
    (when lines
      (format out "* Notes nothing in the text refers to~%")
      (office-write-lines out (nreverse lines) (lambda (line) (format nil "- ~a~%" line)))
      (terpri out))))

(defun docx-read-note (path &key octets cancel)
  "The Word document at PATH as an Org note, read as this file's header says,
from its OCTETS when they are given, no larger than *OFFICE-NOTE-SIZE-LIMIT*
characters; CANCEL, a cons, stops the reading when its car turns true.
Signals ZIP-ERROR or an error when it cannot be read."
  (let ((*office-reading* (docx-reading-of path octets cancel)))
    (docx-reading-setup)
    (let* ((document (office-main-tree path "word/document.xml" "document" "Word document"))
           (about (docx-read-about path))
           (body (first (xml-find-all document "w:body")))
           (look (office-written-text #'docx-read-look))
           (headers (office-written-text #'docx-read-headers))
           (text (office-written-text (lambda (s) (when body (docx-read-body body s)))))
           (notes (office-written-text
                   (lambda (s)
                     (docx-read-footnote-lines text s)
                     (dolist (id (reverse (docx-reading-comment-order *office-reading*)))
                       (let ((comment (gethash id (docx-reading-comments *office-reading*))))
                         (when comment
                           (format s "[fn:~a] ~a~%" (docx-read-note-label :comment id)
                                   (docx-comment-words nil comment))))))))
           ;; in a note already full, what refers to a footnote may be in the words left out
           (loose (if (minusp (office-reading-room *office-reading*))
                      ""
                      (office-written-text (lambda (s) (docx-read-loose-notes text s)))))
           (changes (docx-changes-listed)))
      (office-note path
                   (multiple-value-bind (hidden unread) (docx-parts-not-shown)
                     (office-about-changes about (length changes) :hidden hidden :unread unread))
                   look
                   headers
                   (office-text-section text)
                   (office-changes-section changes)
                   (docx-numbers-section)
                   loose
                   (if (plusp (length notes)) (format nil "* Footnotes~%~a" notes) "")))))
