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

(defun docx-read-directory (directory)
  "Every file under DIRECTORY, a Word template unpacked, as (NAME . OCTETS), NAME
its path from DIRECTORY with /, sorted; backups left out (FILES-UNDER). A
symbolic link is never followed, nor a file reached through one: what it names
may be a file of yours from elsewhere, so it is left out, and said to be
\(EXPORT-NOTE). Signals a FILE-SYSTEM-ERROR when its files take more than
*OFFICE-LARGEST-UNPACKED* octets together."
  (let ((left *office-largest-unpacked*)
        (links '()))
    (multiple-value-bind (files more) (files-under directory :hidden t)
      (when more
        (export-note "The template's directory holds more files than are read: those past them are left out"))
      (prog1 (sort (loop for (path . relative) in files
                        for stamp = (tuatara.io:path-stamp path :follow nil :failure nil)
                        ;; a link to a directory is listed as one, and walked through: what is below it too
                        if (not (and stamp (eq (tuatara.io:stamp-kind stamp) :regular)
                                     (tuatara.io:really-within-p path directory)))
                          do (push relative links)
                        else
                          collect (let ((fd (tuatara.io:open-for-reading path t :accept '(:regular) :follow nil)))
                                    (unwind-protect
                                         (let ((octets (tuatara.io:fd-octets fd path
                                                                             (tuatara.io:stamp-size
                                                                              (tuatara.io:fd-stamp fd path))
                                                                             left)))
                                           (decf left (length octets))
                                           (cons relative octets))
                                      (sb-posix:close fd))))
                  #'string< :key #'car)
       (when links
         (export-note "The template's ~{~a~^, ~} left out: a link is not followed" (nreverse links)))))))

(defvar *docx-read-no-headings* nil
  "True while a part of a Word document whose text is no section of the note is
read (a footnote, a comment, a header, a text box): a paragraph styled as a
heading is written as text, so that it never begins a section of the note.")

(defvar *docx-in-change* nil
  "True while the text of a tracked change is read: a change within it is
part of it, not noted again.")

(define-record (docx-reading (:include office-reading) (:copier nil))
  "A Word document being read, an OFFICE-READING with its STYLES (by id),
NUMBERING (list kinds by number and level), FOOTNOTES (endnotes as eID) and
COMMENTS by id, COMMENT-ORDER and COMMENTS-MET, those met in its text, and
CHANGES, the tracked changes met, each (KIND AUTHOR DATE TEXT)."
  (styles (make-hash-table :test 'equal)
          :documentation "The styles of a Word document being read, an id to a plist of its :NAME, the style it is
:BASED on, its :OUTLINE level and the :LIST its paragraphs are items of, (NUMBER . LEVEL).")
  (numbering (make-hash-table :test 'equal)
             :documentation "The list kinds of a Word document being read, by number and level.")
  (footnotes (make-hash-table :test 'equal)
             :documentation "The footnotes of a Word document being read, and its endnotes as eID, by id.")
  (comments (make-hash-table :test 'equal) :documentation "The comments of a Word document being read, by id.")
  (changes '()
           :documentation "The tracked changes met in a Word document being read, each (KIND AUTHOR DATE TEXT), the
latest first.")
  (comment-order '() :documentation "The ids of the comments met in a Word document being read, the latest first.")
  (comments-met (make-hash-table :test 'equal)
                :documentation "The ids of the comments met in a Word document being read, each true."))

(defun docx-reading-of (path &optional octets cancel)
  "The DOCX-READING of the Word document at PATH, as OFFICE-READING-OF reads
it: from its OCTETS when they are given, CANCEL stopping it."
  (office-reading-of path :octets octets :cancel cancel :make #'make-docx-reading))

(defvar *docx-read-media* nil
  "Where a Word document read to write in has its pictures saved, a directory's
name as its links write it (~ for your home directory), or NIL; the pictures
linked are gathered in *DOCX-READ-PICTURES*, each (TARGET . FILE).")

(defvar *docx-read-pictures* '()
  "The pictures a Word document read to write in links to, each (TARGET . FILE).")

(defvar *docx-reading-from* nil
  "The name of the part being read when it is not the main part (a header,
footer, footnote or comment), whose own relations its links and pictures use;
NIL for the main part.")

(defun docx-reading-setup ()
  "Read the document's styles, numbering, footnotes and comments."
  (let ((r *office-reading*))
    (let ((numbering (office-reading-part (office-related-part "/numbering" "word/numbering.xml")))
          (styles (office-reading-part (office-related-part "/styles" "word/styles.xml")))
          ;; the level of a list a paragraph style stands for, by the list's number and the style
          (style-levels (make-hash-table :test 'equal)))
      (when numbering
        (let ((abstracts (make-hash-table :test 'equal)))
          (dolist (a (xml-find-all numbering "w:abstractNum"))
            (setf (gethash (xml-attribute a "w:abstractNumId") abstracts)
                  (loop for lvl in (xml-find-all a "w:lvl")
                        collect (list (xml-number lvl "w:ilvl")
                                      (xml-attribute (xml-child lvl "w:numFmt") "w:val")
                                      (xml-attribute (xml-child lvl "w:pStyle") "w:val")))))
          (dolist (num (xml-find-all numbering "w:num"))
            (let* ((id (xml-attribute num "w:numId"))
                   (levels (gethash (xml-attribute (xml-child num "w:abstractNumId") "w:val") abstracts)))
              (setf (gethash id (docx-reading-numbering r))
                    (loop for (level format style) in levels
                          when style do (setf (gethash (cons id style) style-levels) level)
                          collect (cons level format)))))))
      (dolist (style (and styles (xml-find-all styles "w:style")))
        (let* ((id (xml-attribute style "w:styleId"))
               (ppr (xml-child style "w:pPr"))
               (numpr (xml-child ppr "w:numPr"))
               (list-id (xml-attribute (xml-child numpr "w:numId") "w:val")))
          (setf (gethash id (docx-reading-styles r))
                (list :name (xml-attribute (xml-child style "w:name") "w:val")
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
               (dolist (note (and notes (xml-find-all notes element)))
                 (unless (xml-attribute note "w:type")
                   (setf (gethash (docx-read-note-label kind (xml-attribute note "w:id"))
                                  (docx-reading-footnotes r)) note)))))
    (let ((comments (office-reading-part (office-related-part "/comments" "word/comments.xml"))))
      (dolist (comment (and comments (xml-find-all comments "w:comment")))
        (setf (gethash (xml-attribute comment "w:id") (docx-reading-comments r)) comment)))))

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
  "The equation NODE (Office Math) as a line of text: x^{2}, x_{i}, (a)/(b), √(x)."
  (labels ((text (n)
             (if (stringp n)
                 ""
                 (let ((name (xml-name n)))
                   (flet ((part (child-name) (let ((c (xml-child n child-name))) (if c (text c) ""))))
                     (cond ((string= name "m:t") (org-escaped-words (xml-all-text n)))
                           ((string= name "m:sSup") (format nil "~a^{~a}" (part "m:e") (part "m:sup")))
                           ((string= name "m:sSub") (format nil "~a_{~a}" (part "m:e") (part "m:sub")))
                           ((string= name "m:sSubSup")
                            (format nil "~a_{~a}^{~a}" (part "m:e") (part "m:sub") (part "m:sup")))
                           ((string= name "m:f") (format nil "(~a)/(~a)" (part "m:num") (part "m:den")))
                           ((string= name "m:rad") (format nil "√(~a)" (part "m:e")))
                           ((member name
                                    '("m:rPr" "m:ctrlPr" "m:fPr" "m:radPr" "m:sSupPr" "m:sSubPr" "w:rPr")
                                    :test #'string=) "")
                           (t (format nil "~{~a~}" (mapcar #'text (xml-children n))))))))))
    (text node)))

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
Word reads field names in any case: HYPERLINK for hyperlink \"https://...\"."
  (let ((start (position-if-not (lambda (c) (find c *blank-characters*)) instruction)))
    (if start
        (string-upcase (subseq instruction start (or (position-if (lambda (c) (or (find c *blank-characters*)
                                                                                    (char= c #\")))
                                                                   instruction :start start)
                                                      (length instruction))))
        "")))

(defun docx-field-imported (instruction)
  "How a template imported from a Word document keeps the field of
INSTRUCTION when it is one of *DOCX-REACHING-FIELDS*: :AS-TEXT or :NOTED;
NIL for any other field."
  (cdr (assoc (docx-field-name instruction) *docx-reaching-fields* :test #'string=)))

(defun docx-field-reach (instruction)
  "What the Word field of INSTRUCTION (HYPERLINK \"https://...\") reaches for,
as two values: :LINK and the address of a HYPERLINK field to a place outside
the document, the first of its words that is no switch nor the argument of
\\l, \\o or \\t, wherever it stands; :REACHES and INSTRUCTION, trimmed, for one
of *DOCX-REACHING-FIELDS*; :QUIET for one of *DOCX-QUIET-FIELDS* and a
HYPERLINK to a place within the document (\\l) alone; NIL for any other, a
HYPERLINK of neither among them."
  (let* ((text (string-trim *blank-characters* instruction))
         (words (cl-ppcre:all-matches-as-strings "\"[^\"]*\"?|[^\\s\"]+" text))
         (name (docx-field-name text)))
    (cond ((string= name "HYPERLINK")
           (let ((address nil) (within nil))
             (loop for (word next) on (rest words)
                   with skip = nil
                   do (cond (skip (setf skip nil))
                            ((char= (char word 0) #\\)
                             ;; \l, \o and \t take an argument (a place within, a tip, a frame); \m and \n none
                             (when (member (string-downcase word) '("\\l" "\\o" "\\t") :test #'string=)
                               (when (string-equal word "\\l") (setf within t))
                               (setf skip (and next t))))
                            (t (setf address (string-trim "\"" word)) (loop-finish))))
             (cond ((plusp (length address)) (values :link address))
                   (within :quiet))))
          ((docx-field-imported text) (values :reaches text))
          ((member name *docx-quiet-fields* :test #'string=) :quiet))))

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

(defun docx-write-field (instruction out)
  "Write to OUT the field of INSTRUCTION where it stands, as [field: ...],
unless the document is read to write in or the field is one of
*DOCX-QUIET-FIELDS*."
  (let ((text (string-trim *blank-characters* instruction)))
    (unless (or *office-read-writing* (zerop (length text)) (eq (docx-field-reach text) :quiet))
      (format out "[field: ~a]" (office-line text)))))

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
        (org-escaped-words (string (code-char code)))
        (format nil "[symbol ~a~@[, ~a~]]" (office-line written)
                (let ((font (xml-attribute symbol "w:font"))) (and font (office-line font)))))))

(defun docx-read-text-box (box)
  "The words of BOX, a text box's content in a Word document, on one line as Org text."
  (let ((*docx-fields-open* :none) (*docx-read-no-headings* t))
    (string-trim " " (org-safe-line (with-output-to-string (s) (docx-read-block box s)) :escaped t))))

(defun docx-read-drawn (part out)
  "Write to OUT what PART, a drawing of a Word document, shows: the words of
each of its text boxes as [text box: WORDS], in order; a chart's or a diagram's
words; its pictures, and for a drawing of none of these a picture of no name."
  (let ((boxes (xml-outermost part '("w:txbxContent") :except '("mc:Fallback")))
        (pieces '()))
    (dolist (box boxes)
      (push (format nil (if *office-read-writing* "~a" "[text box: ~a]") (docx-read-text-box box)) pieces))
    (multiple-value-bind (graphic words more) (office-graphic-words part (docx-current-relations))
      (if graphic
          (push (format nil "[~(~a~)~@[: ~a~]]" graphic
                        (and words
                             (org-safe-line
                              (office-value (format nil "~{~a~^; ~}~[~:;; and ~:*~:d more~]" words more)))))
                pieces)
          (let* ((doc (first (xml-find-all part "wp:docPr")))
                 (alt (and doc (or (xml-attribute doc "descr") (xml-attribute doc "title"))))
                 (blips (xml-outermost part '("a:blip") :except '("w:txbxContent" "mc:Fallback"))))
            (dolist (blip (or blips (and (null boxes) (list nil))))
              (push (docx-picture-words (and blip (office-relation-target (docx-current-relations)
                                                                          (xml-attribute blip "r:embed")))
                                        alt)
                    pieces)))))
    (format out "~{~a~^ ~}" (nreverse pieces))))

(defun docx-picture-words (target alt)
  "How the picture of the part TARGET of a Word document (or NIL), described by
ALT, is written: [picture ...] (OFFICE-PICTURE-WORDS), or where the document is
read to write in and its pictures are saved, a link to its file."
  (if (and *office-read-writing* *docx-read-media* target
           (safe-part-name-p (tuatara.io:native-file-name target) :link t))
      (let ((file (import-picture-file target *docx-read-media* (tuatara.io:native-file-name target)
                                       *docx-read-pictures*)))
        (pushnew (cons target file) *docx-read-pictures* :test #'equal)
        (format nil "[[file:~a]]" file))
      (office-picture-words target alt)))

(defun docx-read-run-part (part out)
  "Write PART, what a run holds (its text, a symbol, a tab, a break, a note's
reference, a picture, a text box, a field's instruction), to OUT as Org text."
  (when (consp part)
    (let ((pn (xml-name part)))
      (cond ((member pn '("w:t" "w:delText") :test #'string=)
             (write-string (org-escaped-words (xml-all-text part)) out))
            ((string= pn "w:tab") (write-char #\Tab out))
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
             (format out "[fn:~a]" (docx-read-note-label :footnote (xml-attribute part "w:id"))))
            ((string= pn "w:endnoteReference")
             (format out "[fn:~a]" (docx-read-note-label :endnote (xml-attribute part "w:id"))))
            ((and *office-read-writing* (string= pn "w:commentReference")))
            ((string= pn "w:commentReference")
             (let ((id (xml-attribute part "w:id")))
               (unless (gethash id (docx-reading-comments-met *office-reading*))
                 (setf (gethash id (docx-reading-comments-met *office-reading*)) t)
                 (push id (docx-reading-comment-order *office-reading*)))
               (format out "[fn:~a]" (docx-read-note-label :comment id))))
            ;; Word's newer form and an older one for other programs: the newer read, never both
            ((string= pn "mc:AlternateContent")
             (let ((choice (or (xml-child part "mc:Choice") (xml-child part "mc:Fallback"))))
               (when choice (dolist (c (xml-children choice)) (docx-read-run-part c out)))))
            ((member pn '("w:drawing" "w:pict") :test #'string=) (docx-read-drawn part out))
            ((string= pn "w:object") (write-string "[an embedded object]" out))
            ((member pn *docx-field-elements* :test #'string=) (docx-field-step part (docx-field-writer out)))))))

(defun docx-read-inline (node out &key change)
  "Write the runs, links, fields, changes and marks in NODE (a paragraph or
what it holds) to OUT as Org text; CHANGE, :INSERTED or :DELETED, while within
a tracked change. A field's instruction is written where its result begins
\(DOCX-WRITE-FIELD); one never ended, at the end of what is read on its own
\(*DOCX-FIELD-SCOPES*)."
  (if (eq *docx-fields-open* :none)
      (docx-fields-within (docx-field-writer out) (lambda () (docx-read-inline-children node out change)))
      (docx-read-inline-children node out change)))

(defun docx-read-inline-children (node out change)
  "Write what NODE holds to OUT as DOCX-READ-INLINE does, within a paragraph
whose fields are open (*DOCX-FIELDS-OPEN*); CHANGE as there."
  (let ((runs (make-marked-runs out)))
    (dolist (child (xml-children node))
      (when (consp child)
        (let ((name (xml-name child)))
          (cond
            ((string= name "w:r")
             ;; runs of one look, split by spell-checking or editing marks, are marked as one
             (marked-run runs (with-output-to-string (s)
                                (dolist (part (xml-children child))
                                  (docx-read-run-part part s)))
                         (append (case change (:inserted '(:underline)) (:deleted '(:strike)))
                                 (docx-read-run-look child))))
            ((member name '("w:pPr" "w:proofErr" "w:bookmarkStart" "w:bookmarkEnd" "w:permStart" "w:permEnd")
                     :test #'string=)
             nil)
            (t (marked-runs-end runs)
               (docx-read-inline-other child name out change))))))
    (marked-runs-end runs)))

(defun docx-read-inline-other (child name out change)
  "Write the inline element CHILD of a paragraph, named NAME and not a run, to
OUT as DOCX-READ-INLINE-CHILDREN does, CHANGE as there."
  (cond
    ((string= name "w:hyperlink")
     ;; a link within the document (its contents, a cross-reference) as its words
     (let* ((words (with-output-to-string (s) (docx-read-inline child s :change change)))
            (target (office-relation-address (docx-current-relations) (xml-attribute child "r:id"))))
       (if (and target (plusp (length words)))
           (write-string (org-safe-link (office-value target) words) out)
           (write-string words out))))
    ((member name '("w:ins" "w:del" "w:moveFrom" "w:moveTo") :test #'string=)
     (let ((kind (if (member name '("w:ins" "w:moveTo") :test #'string=) :inserted :deleted)))
       ;; the outermost change noted with all its text; one within it is part of it, so
       ;; that changes nested deep never copy the same text again at each level
       (unless *docx-in-change*
         (push (list kind (xml-attribute child "w:author") (xml-attribute child "w:date")
                     (xml-all-text child (1+ *office-value-length-limit*)))
               (docx-reading-changes *office-reading*)))
       (let ((*docx-in-change* t))
         (cond ((not *office-read-writing*) (docx-read-inline child out :change kind))
               ;; to write in: what the changes made, accepted
               ((eq kind :inserted) (docx-read-inline child out))))))
    ((member name '("m:oMath" "m:oMathPara") :test #'string=)
     (format out (if *office-read-writing* "~a" "[equation: ~a]") (docx-read-math child)))
    ((string= name "mc:AlternateContent")
     (let ((choice (or (xml-child child "mc:Choice") (xml-child child "mc:Fallback"))))
       (when choice (docx-read-inline choice out :change change))))
    ((string= name "w:fldSimple")
     (let ((instruction (or (xml-attribute child "w:instr") "")))
       (multiple-value-bind (reach address) (docx-field-reach instruction)
         (let ((words (with-output-to-string (s) (docx-read-inline child s :change change))))
           (if (and (eq reach :link) (plusp (length words)))
               (write-string (org-safe-link (office-value address) words) out)
               (progn (docx-write-field instruction out) (write-string words out)))))))
    ((member name '("w:smartTag" "w:sdt" "w:sdtContent" "w:customXml" "w:bdo" "w:dir") :test #'string=)
     (docx-read-inline child out :change change))))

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

(defun docx-read-paragraph-kind (paragraph)
  "What PARAGRAPH is: (:HEADING LEVEL), (:TITLE), (:ITEM LEVEL ORDERED LIST),
LIST the number of the list it is an item of, by itself or by its style (List
Bullet), or NIL for text."
  (let* ((ppr (xml-child paragraph "w:pPr"))
         (style (let ((s (and ppr (xml-child ppr "w:pStyle")))) (and s (xml-attribute s "w:val"))))
         (heading (docx-read-heading-level
                   style (let ((o (and ppr (xml-child ppr "w:outlineLvl"))))
                           (and o (foreign-whole-number (xml-attribute o "w:val"))))))
         (numpr (and ppr (xml-child ppr "w:numPr")))
         (styled (docx-read-style-inherited style (lambda (known) (getf known :list))))
         (id (or (xml-attribute (xml-child numpr "w:numId") "w:val") (car styled)))
         (level (max 0 (min 8 (or (xml-number (xml-child numpr "w:ilvl") "w:val")
                                  (and (equal id (car styled)) (cdr styled))
                                  0)))))
    (cond (heading (list :heading heading))
          ((and style (cl-ppcre:scan "(?i)^title$" (docx-read-style-name style))) (list :title))
          ;; the list numbered 0 is none: a paragraph taken out of its style's list
          ((and id (not (equal id "0")))
           (let ((format (cdr (assoc level (gethash id (docx-reading-numbering *office-reading*))))))
             (list :item level (and format (not (member format '("bullet" "none") :test #'string=))) id))))))

(defparameter *docx-wrappers* '("w:sdt" "w:sdtContent" "w:customXml")
  "The elements of a Word document that stand around its text, rows or cells and
say something of them: a content control (a form's field, a section repeated)
and custom XML.")

(defun docx-held-in (node name &optional (through *docx-wrappers*))
  "The elements called NAME (w:p, w:tr, w:tc) that NODE, an element of a Word
document, holds itself, in order: right in it, or in one of THROUGH, names of
elements, in it."
  (let ((found '()))
    (labels ((walk (n)
               (dolist (child (xml-children n))
                 (let ((child-name (xml-name child)))
                   (cond ((null child-name))
                         ((string= child-name name) (push child found))
                         ((member child-name through :test #'string=) (walk child)))))))
      (walk node))
    (nreverse found)))

(defun docx-read-table (table out)
  "Write the table TABLE to OUT as an Org table, a rule under its first row."
  (org-write-table-rows
   (loop for row in (docx-held-in table "w:tr")
         collect (mapcan (lambda (cell)
                           (let ((text (format nil "~{~a~^ ~}"
                                               (mapcar (lambda (p)
                                                         (string-trim " " (with-output-to-string (s)
                                                                            (docx-read-inline p s))))
                                                       ;; those of a table in the cell too
                                                       (docx-held-in cell "w:p" (list* "w:tbl" "w:tr" "w:tc"
                                                                                       *docx-wrappers*))))))
                             ;; a cell spanning columns, empty ones after it, so that the columns line up;
                             ;; each cell takes room in the note, an empty one too
                             (let ((span (max 1 (min 63 (or (foreign-whole-number
                                                             (xml-attribute
                                                              (first (xml-find-all (xml-child cell "w:tcPr")
                                                                                   "w:gridSpan"))
                                                              "w:val"))
                                                            1)))))
                               (office-spend (+ (length text) span))
                               (cons text (make-list (1- span) :initial-element "")))))
                         (docx-held-in row "w:tc")))
   out))

(defun docx-read-block (node out)
  "Write the paragraphs and tables of NODE (a body, a cell, a note) to OUT as
Org text: a heading's words kept from Org's meaning (ORG-HEADING-WORDS), a
numbered item counted within its list and level, from 1 again under each item
above it and after a heading; a chunk of another document Word shows in its
place said to be there, not read. The fields begun in NODE may end in a later
paragraph of it (DOCX-FIELD-STEP)."
  (when (eq *docx-fields-open* :none)
    (return-from docx-read-block
      (docx-fields-within (docx-field-writer out) (lambda () (docx-read-block node out)))))
  (let* ((numbers (make-hash-table :test 'equal)) (in-list nil) (captioned nil)
         (elements (remove-if-not #'consp (xml-children node)))
         (following elements))
    (dolist (child elements)
      (pop following)
      (when (consp child)
        (let ((name (xml-name child)))
          (cond
            ;; to write in, a caption before a table its #+caption:
            ((and *office-read-writing* (string= name "w:p")
                  (let* ((ppr (xml-child child "w:pPr")) (style (and ppr (xml-child ppr "w:pStyle"))))
                    (and style (string-equal (docx-read-style-name (xml-attribute style "w:val")) "caption")))
                  (and following (equal (xml-name (first following)) "w:tbl")))
             (format out "#+caption: ~a~%"
                     (string-trim " " (org-safe-line (with-output-to-string (s) (docx-read-inline child s))
                                                     :escaped t)))
             (setf captioned t))
            ((string= name "w:p")
             (let* ((kind (let ((kind (docx-read-paragraph-kind child)))
                            (if (and *docx-read-no-headings* (member (first kind) '(:heading :title))) nil kind)))
                    (text (string-right-trim '(#\Space #\Tab) (with-output-to-string (s) (docx-read-inline child s))))
                    ;; each line Org would read as structure set in by a space, after a break too
                    (text (if (eq (first kind) :heading) text (org-guarded-lines text))))
               (office-spend (length text))
               ;; a list ended by a blank line, so that what follows is not taken into its last item
               (when (and in-list (not (eq (first kind) :item)) (or kind (plusp (length text))))
                 (terpri out)
                 (setf in-list nil))
               (case (first kind)
                 (:heading (clrhash numbers)
                  (format out "~a ~a~%~%" (make-string (second kind) :initial-element #\*)
                          (org-heading-words (org-safe-line text :escaped t))))
                 (:title (format out "#+title: ~a~%~%" (org-safe-line text :escaped t)))
                 (:item (setf in-list t)
                        (destructuring-bind (level ordered list) (rest kind)
                          ;; the deeper levels of the list, of 0 to 8, begin again under this item
                          (loop for deeper from (1+ level) to 8 do (remhash (cons list deeper) numbers))
                          (format out "~a~a ~a~%" (spaces (* 2 level))
                                  (if ordered (format nil "~d." (incf (gethash (cons list level) numbers 0))) "-")
                                  text)))
                 (t (clrhash numbers)
                    (if (zerop (length text)) nil (format out "~a~%~%" text))))))
            ((string= name "w:tbl")
             (clrhash numbers) (setf in-list nil)
             (unless captioned (terpri out))
             (setf captioned nil)
             (docx-read-table child out))
            ;; a chunk of another document (HTML, RTF, a document) Word shows here, listed as embedded
            ((string= name "w:altChunk")
             (let* ((target (office-relation-target (docx-current-relations) (xml-attribute child "r:id")))
                    (text (format nil "[a chunk of another document shown here~@[: ~a~], not read]"
                                  (and target (office-line target)))))
               (office-spend (length text))
               (when in-list (terpri out) (setf in-list nil))
               (format out "~a~%~%" text)))
            ((member name *docx-wrappers* :test #'string=) (docx-read-block child out))))))))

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

(defun docx-read-style-nodes ()
  "The document's styles, a table of their elements by id, made once."
  (or (gethash :style-nodes (office-reading-parts *office-reading*))
      (setf (gethash :style-nodes (office-reading-parts *office-reading*))
            (let ((table (make-hash-table :test 'equal))
                  (styles (office-reading-part (office-related-part "/styles" "word/styles.xml"))))
              (dolist (style (and styles (xml-find-all styles "w:style")) table)
                (setf (gethash (xml-attribute style "w:styleId") table) style))))))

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
           (let ((style (gethash id (docx-read-style-nodes))))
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
  (loop for id being the hash-keys of (docx-read-style-nodes) using (hash-value style)
        when (and (equal (xml-attribute style "w:type") "paragraph") (equal (xml-attribute style "w:default") "1"))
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

(defun docx-read-headers (s)
  "Write to S the section giving the text of the document's headers and
footers, when it has any."
  (let ((parts '()))
    (dolist (rel (office-part-relations (office-main-part)))
      (let ((type (getf rel :type)))
        (when (and (not (getf rel :outside))
                   (or (uiop:string-suffix-p type "/header") (uiop:string-suffix-p type "/footer")))
          (push (cons (if (uiop:string-suffix-p type "/header") "Header" "Footer") (getf rel :target)) parts))))
    (when parts
      (format s "* Headers and footers~%")
      (dolist (part (sort (remove-duplicates parts :test #'equal) #'string< :key #'cdr))
        (let ((tree (office-reading-part (cdr part)))
              (*docx-read-no-headings* t)
              (*docx-reading-from* (cdr part)))
          (format s "- ~a (~a) :: ~a~%" (car part) (org-safe-term (cdr part))
                  (if tree
                      (string-trim " " (org-safe-line (with-output-to-string (b)
                                                        (dolist (root (xml-children tree))
                                                          (when (consp root) (docx-read-block root b))))
                                                      :escaped t))
                      ""))))
      (terpri s))))

;;; The note

(defun docx-reaching-fields ()
  "The fields of the Word document being read that reach outside it, as two
lists: the addresses its HYPERLINK fields link to, and the instructions of
those that fetch from elsewhere or run something (*DOCX-REACHING-FIELDS*);
from its main part and the parts it relates to that hold text (headers,
footers, notes, comments, its glossary of building blocks). None is run."
  (let* ((main (office-main-part))
         (parts (cons main (mapcar (lambda (relation) (getf relation :target))
                                   (office-related-all (office-part-relations main) "/header" "/footer" "/footnotes"
                                                       "/endnotes" "/comments" "/glossaryDocument"))))
         (links '()) (reaching '()))
    (dolist (part (remove-duplicates parts :test #'equal))
      (dolist (instruction (docx-field-instructions (office-reading-part part)))
        (multiple-value-bind (reach what) (docx-field-reach instruction)
          (case reach
            (:link (push what links))
            (:reaches (push (tuatara.display:shorten-string what *office-value-length-limit*) reaching))))))
    (values links reaching)))

(defun docx-read-about (path)
  "The first section of the note of the Word document at PATH
\(OFFICE-PACKAGE-ABOUT), with the template attached to it, the fields that fetch
or run (DOCX-REACHING-FIELDS) and its comments."
  (let* ((settings-part (office-related-part "/settings" "word/settings.xml"))
         (settings (office-reading-part settings-part))
         (attached (and settings (first (xml-find-all settings "w:attachedTemplate"))))
         (template (and attached (office-relation-address (office-part-relations settings-part)
                                                          (xml-attribute attached "r:id")))))
    (multiple-value-bind (links reaching) (docx-reaching-fields)
      (office-package-about path :what "document" :program "Word" :usual "word/document.xml"
                                 :more (and template (format nil "- Attached template :: ~a (not fetched)~%"
                                                             (org-safe-line template)))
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
            (let ((*docx-reading-from* (if (char= (char id 0) #\e)
                                            (office-related-part "/endnotes" "word/endnotes.xml")
                                            (office-related-part "/footnotes" "word/footnotes.xml")))
                  (*docx-read-no-headings* t))
              (format out "[fn:~a] ~a~%" id (string-trim '(#\Space #\Newline)
                                                         (with-output-to-string (n) (docx-read-block note n)))))))))))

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
           (text (office-written-text (lambda (s) (when body (docx-read-block body s)))))
           (notes (office-written-text
                   (lambda (s)
                     (docx-read-footnote-lines text s)
                     (dolist (id (reverse (docx-reading-comment-order *office-reading*)))
                       (let ((comment (gethash id (docx-reading-comments *office-reading*))))
                         (when comment
                           (format s
                                   "[fn:~a] Comment by ~a~@[, ~a~]: ~a~%"
                                   (docx-read-note-label :comment id)
                                   (office-line (or (xml-attribute comment "w:author") "someone"))
                                   (let ((date (xml-attribute comment "w:date")))
                                     (and date (office-line date)))
                                   (let ((*docx-reading-from* (office-related-part "/comments" "word/comments.xml"))
                                         (*docx-read-no-headings* t))
                                     (string-trim " "
                                                  (org-safe-line (with-output-to-string (n) (docx-read-block comment n))
                                                                 :escaped t))))))))))
           (changes (office-changes-section (reverse (docx-reading-changes *office-reading*)))))
      (office-note path
                   (office-about-changes about (length (docx-reading-changes *office-reading*)))
                   look
                   headers
                   (office-text-section text)
                   changes
                   (if (plusp (length notes)) (format nil "* Footnotes~%~a" notes) "")))))
