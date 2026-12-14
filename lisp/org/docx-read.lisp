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

(defparameter *docx-largest-unpacked* (* 256 1024 1024)
  "The most octets the parts read of a Word document, an Excel workbook or a
PowerPoint presentation may take unpacked, together: past it the document is
refused, as made to exhaust the memory.")

(defun docx-read-directory (directory)
  "Every file under DIRECTORY, a Word template unpacked, as (NAME . OCTETS), NAME
its path from DIRECTORY with /, sorted; backups left out (FILES-UNDER). A
symbolic link is never followed, nor a file reached through one: what it names
may be a file of yours from elsewhere, so it is left out, and said to be
\(EXPORT-NOTE). Signals a FILE-SYSTEM-ERROR when its files take more than
*DOCX-LARGEST-UNPACKED* octets together."
  (let ((left *docx-largest-unpacked*)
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

(defparameter *docx-largest-xml* (* 32 1024 1024)
  "The most octets one XML part of a document read may take unpacked (a Word
document's text, styles, notes; a workbook's sheet; a slide); a picture is
held only to *ZIP-LARGEST-ENTRY*.")

(define-setting *office-note-size-limit* (* 16 1024 1024)
  "The most characters a note read from an office file may have.
Office files are Word documents, Excel workbooks, PowerPoint presentations and
OpenDocument files. Past the limit the rest of the text is left out, and the
note says so, so that a file whose few octets stand for text copied many times
cannot fill the memory.
- a size: a whole number of octets, or words such as \"32M\"; 16 MB as standard."
  :values (octets 1 *))

(define-setting *office-value-length-limit* 2000
  "The most characters of one value an office file's note shows.
A value is a cell of a sheet or a table, or a formula; a longer one is cut
after a word, with ..."
  :values (integer 1 *))

(defparameter *office-most-listed* 500
  "The most lines a list in an office file's note shows, such as its
paragraphs set by hand or the addresses outside it it links to; the rest are
counted, and the note says how many.")

(defparameter *ooxml-namespaces*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (prefix . names)
            in '(("w" "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
                  "http://purl.oclc.org/ooxml/wordprocessingml/main")
                 ("a" "http://schemas.openxmlformats.org/drawingml/2006/main"
                  "http://purl.oclc.org/ooxml/drawingml/main")
                 ("m" "http://schemas.openxmlformats.org/officeDocument/2006/math"
                  "http://purl.oclc.org/ooxml/officeDocument/math")
                 ("r" "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
                  "http://purl.oclc.org/ooxml/officeDocument/relationships")
                 ("wp" "http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing"
                  "http://purl.oclc.org/ooxml/drawingml/wordprocessingDrawing")
                 ("pic" "http://schemas.openxmlformats.org/drawingml/2006/picture"
                  "http://purl.oclc.org/ooxml/drawingml/picture")
                 ("c" "http://schemas.openxmlformats.org/drawingml/2006/chart"
                  "http://purl.oclc.org/ooxml/drawingml/chart")
                 ("dgm" "http://schemas.openxmlformats.org/drawingml/2006/diagram"
                  "http://purl.oclc.org/ooxml/drawingml/diagram")
                 ("p" "http://schemas.openxmlformats.org/presentationml/2006/main"
                  "http://purl.oclc.org/ooxml/presentationml/main")
                 ("" "http://schemas.openxmlformats.org/spreadsheetml/2006/main"
                  "http://purl.oclc.org/ooxml/spreadsheetml/main"
                  "http://schemas.openxmlformats.org/package/2006/relationships"
                  "http://schemas.openxmlformats.org/package/2006/content-types"
                  "http://schemas.openxmlformats.org/officeDocument/2006/extended-properties"
                  "http://purl.oclc.org/ooxml/officeDocument/extendedProperties")
                 ("mc" "http://schemas.openxmlformats.org/markup-compatibility/2006")
                 ("wps" "http://schemas.microsoft.com/office/word/2010/wordprocessingShape")
                 ("v" "urn:schemas-microsoft-com:vml")
                 ("cp" "http://schemas.openxmlformats.org/package/2006/metadata/core-properties")
                 ("dc" "http://purl.org/dc/elements/1.1/")
                 ("dcterms" "http://purl.org/dc/terms/"))
          do (dolist (name names) (setf (gethash name table) prefix)))
    table)
  "The prefix the parts of a Word document, an Excel workbook or a PowerPoint
presentation are read with for each of their namespaces, by the namespace's
name (both the usual one and that of the strict standard): the names the
readers look for are written so, the empty string for none (the cells of a
workbook, the relations).")

(defvar *docx-read-no-headings* nil
  "True while a part of a Word document whose text sits under a heading of the
note is read (a footnote): a paragraph styled as a heading is written as
text, so that it never begins a section of the note.")

(defvar *docx-in-change* nil
  "True while the text of a tracked change is read: a change within it is
part of it, not noted again.")

;;; The document's parts

(defun docx-entries-by (entries key)
  "A table of the zip ENTRIES by what KEY, a function of a name, makes of
their names, the first of each."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (entry entries table)
      (let ((name (funcall key (getf entry :name))))
        (unless (gethash name table) (setf (gethash name table) entry))))))

(define-record (docx-reading (:constructor make-docx-reading
                                          (octets entries cancel &optional (namespaces *ooxml-namespaces*)
                                           &aux (by-name (docx-entries-by entries #'identity))
                                                (by-lower-name (docx-entries-by entries #'string-downcase))))
                            (:copier nil))
  "A Word document, an Excel workbook or a PowerPoint presentation being read:
its OCTETS, its zip ENTRIES, BY-NAME and BY-LOWER-NAME, the entries by their
names as written and in small letters (the first of each). NAMESPACES, the
prefixes its parts' names are read with (*OOXML-NAMESPACES* unless given,
XML-STANDARD-NAMES). The PARTS read so far by name, as XML trees, and their
TEXTS; the RELATIONS of each part read so far
\(DOCX-PART-RELATIONS), and RELATION-IDS, each list of them by id. Of a
Word document, its STYLES (id to name and outline level), NUMBERING (list kinds
by number and level), FOOTNOTES (endnotes as eID) and COMMENTS by id, CHANGES,
the tracked changes met, each (KIND AUTHOR DATE TEXT). GRAPHIC-WORDS, the words
of its charts and diagrams by part. UNPACKED, the octets of
its parts unpacked so far, each counted once (the names in UNPACKED-NAMES), held
to *DOCX-LARGEST-UNPACKED*. ELEMENTS, the XML
elements of its parts read so far, held to *XML-MOST-ELEMENTS*. ROOM, the
characters its note may still take (*OFFICE-NOTE-SIZE-LIMIT*). CANCEL, a cons
whose car turns true to stop the reading, or NIL."
  (octets nil :documentation "The octets of the file DOCX-READING reads.")
  (entries nil :documentation "The zip entries of DOCX-READING.")
  (cancel nil :documentation "A cons whose car turns true to stop the reading of DOCX-READING, or NIL.")
  (namespaces *ooxml-namespaces*
              :documentation "The prefixes the parts of DOCX-READING are read with, by namespace (XML-STANDARD-NAMES).")
  (unpacked 0 :documentation "The octets of its parts that DOCX-READING has unpacked so far, each counted once.")
  (elements 0 :documentation "How many XML elements DOCX-READING has read so far, held to *XML-MOST-ELEMENTS*.")
  (room *office-note-size-limit*
        :documentation "The characters the note of DOCX-READING may still take, from *OFFICE-NOTE-SIZE-LIMIT*.")
  (by-name nil :documentation "The entries of DOCX-READING by their names as written, the first of each.")
  (by-lower-name nil :documentation "The entries of DOCX-READING by their names in small letters, the first of each.")
  (parts (make-hash-table :test 'equal) :documentation "The parts DOCX-READING has read so far, XML trees by name.")
  (texts (make-hash-table :test 'equal) :documentation "The text of the parts DOCX-READING has read so far, by name.")
  (unpacked-names (make-hash-table :test 'equal)
                  :documentation "The names of the parts already counted in the unpacked octets of DOCX-READING.")
  (relations (make-hash-table :test 'equal)
             :documentation "The relations of each part DOCX-READING has read so far, by part name
\(DOCX-PART-RELATIONS).")
  (relation-ids (make-hash-table :test 'eq)
                :documentation "Of each list of relations of DOCX-READING looked in by id, its relations by id
\(DOCX-RELATION-WITH-ID).")
  (styles (make-hash-table :test 'equal)
          :documentation "The styles of a Word document being read, an id to a name and outline level.")
  (numbering (make-hash-table :test 'equal)
             :documentation "The list kinds of a Word document being read, by number and level.")
  (footnotes (make-hash-table :test 'equal)
             :documentation "The footnotes of a Word document being read, and its endnotes as eID, by id.")
  (comments (make-hash-table :test 'equal) :documentation "The comments of a Word document being read, by id.")
  (changes '()
           :documentation "The tracked changes met in a Word document being read, each (KIND AUTHOR DATE TEXT), the
latest first.")
  (comment-order '() :documentation "The ids of the comments met in a Word document being read, the latest first.")
  (graphic-words (make-hash-table :test 'equal)
                 :documentation "The words of each chart or diagram part DOCX-READING has read so far, by part name,
each (WORDS . MORE) as OFFICE-GRAPHIC-WORDS gives them."))

(define-condition office-note-full (error) ()
  (:report "The note has as many characters as *OFFICE-NOTE-SIZE-LIMIT* allows")
  (:documentation "Signalled when the note read from an office file would take more than
*OFFICE-NOTE-SIZE-LIMIT* characters."))

(defvar *docx-read-writing* nil
  "True while a Word document is read as a note to write in rather than to
look at: its tracked changes accepted, its hidden text and comments left
out, a text box's text as it is, a picture a link to its file under
*DOCX-READ-MEDIA*.")

(defvar *docx-read-media* nil
  "Where a Word document read to write in has its pictures saved, a directory's
name as its links write it (~ for your home directory), or NIL; the pictures
linked are gathered in *DOCX-READ-PICTURES*, each (TARGET . FILE).")

(defvar *docx-read-pictures* '()
  "The pictures a Word document read to write in links to, each (TARGET . FILE).")

(defvar *docx-reading* nil
  "The DOCX-READING of the Word document, Excel workbook or PowerPoint
presentation being read.")

(defvar *docx-reading-from* nil
  "The name of the part being read when it is not the main part (a header,
footer, footnote or comment), whose own relations its links and pictures use;
NIL for the main part.")

(defun docx-reading-part (name)
  "The part NAME of the document being read, as an XML tree, or NIL when it
has none; its elements and those of the parts read before it no more than
*XML-MOST-ELEMENTS* together. Its names are written with the prefixes the
reading gives their namespaces (XML-STANDARD-NAMES), whatever the file binds."
  (let ((reading *docx-reading*))
    (multiple-value-bind (tree found) (gethash name (docx-reading-parts reading))
      (if found
          tree
          (setf (gethash name (docx-reading-parts reading))
                (let ((text (docx-reading-text name :keep nil)))
                  (and text
                       (multiple-value-bind (tree elements)
                           (xml-parse text :most (- *xml-most-elements* (docx-reading-elements reading)))
                         (incf (docx-reading-elements reading) elements)
                         (xml-standard-names tree (docx-reading-namespaces reading))))))))))

(defun docx-reading-of (path &optional octets cancel (namespaces *ooxml-namespaces*))
  "A DOCX-READING of the document at PATH, a zip archive, from its OCTETS when
they are given; the file is read whole (TUATARA.IO:FILE-OCTETS, held to
*DOCX-LARGEST-FILE*) when they are not. CANCEL, a cons, stops the reading
when its car turns true; NAMESPACES, the prefixes its parts are read with
\(*OOXML-NAMESPACES* unless given). Signals ZIP-ERROR for one that is no zip
archive, or one locked."
  (let ((octets (or octets (tuatara.io:file-octets path :limit *docx-largest-file*))))
    (make-docx-reading octets (zip-entries octets) cancel namespaces)))

(defun office-check-stop ()
  "End the reading of the office file being read, TUATARA.RUNTIME:JOB-STOPPED,
when it has been asked to stop."
  (when (car (docx-reading-cancel *docx-reading*)) (error 'tuatara.runtime:job-stopped))
  (tuatara.runtime:job-check-stop))

(defun office-spend (characters)
  "Take CHARACTERS from the room left for the note of the office file being
read, signalling OFFICE-NOTE-FULL when there is none left; and end the
reading there, TUATARA.RUNTIME:JOB-STOPPED, when it has been asked to stop."
  (office-check-stop)
  (when (minusp (decf (docx-reading-room *docx-reading*) characters))
    (error 'office-note-full)))

(defun office-room-for (characters)
  "True when the note of the office file being read had room for CHARACTERS
more, which are then taken from it (OFFICE-SPEND); NIL, nothing signalled,
when it is full."
  (handler-case (progn (office-spend characters) t)
    (office-note-full () nil)))

(defun office-write-lines (s items line &optional (more "- And ~:d more (*office-most-listed*)~%"))
  "Write to stream S the line LINE, a function of one of ITEMS, makes of each
of them, at most *OFFICE-MOST-LISTED*, each taken from the room left for the
note (OFFICE-SPEND); then, when there are more, MORE, a format control, with
how many."
  (loop for item in items
        repeat *office-most-listed*
        do (let ((text (funcall line item)))
             (office-spend (length text))
             (write-string text s)))
  (let ((left (- (length items) *office-most-listed*)))
    (when (plusp left)
      (format s more left))))

(defun office-value (text)
  "TEXT, a value an office file holds (a cell's, a formula), no longer than
*OFFICE-VALUE-LENGTH-LIMIT* characters, its length taken from the room left for
the note (OFFICE-SPEND)."
  (let ((text (tuatara.display:shorten-string text *office-value-length-limit*)))
    (office-spend (length text))
    text))

(defun office-line (text)
  "TEXT, a value an office file holds, as OFFICE-VALUE takes it, written so that
it stays on one line of the note and holds no markup of its own (ORG-SAFE-LINE)."
  (org-safe-line (office-value text)))

(defun office-term (text)
  "TEXT, a value an office file holds, as OFFICE-VALUE takes it, written as one
term of the note (ORG-SAFE-TERM)."
  (org-safe-term (office-value text)))

(defun office-picture-words (target alt)
  "How the note tells of a picture: [picture TARGET: ALT], the file it shows and
the words describing it, each left out when NIL or empty."
  (format nil "[picture~@[ ~a~]~@[: ~a~]]"
          (and target (plusp (length target)) (office-line target))
          (and alt (plusp (length alt)) (office-line alt))))

(defun office-written-text (writer)
  "What WRITER, a function of a stream, writes to it, as a string: a section
of an office file's note, or a part of one; cut where the note reached
*OFFICE-NOTE-SIZE-LIMIT* characters (OFFICE-NOTE-FULL), and said there. Each
section that takes room in the note is written through this."
  (let ((out (make-string-output-stream)))
    (handler-case (funcall writer out)
      (office-note-full ()
        (format out
                "~&~%The rest is left out: the note reached ~:d characters (*office-note-size-limit*).~%~%"
                *office-note-size-limit*)))
    (get-output-stream-string out)))

(defun docx-main-tree (path usual root what)
  "The main part of the document being read (DOCX-MAIN-PART, USUAL as
standard) as an XML tree whose root element is ROOT whatever its prefix
\(document, workbook, presentation); an error saying the file at PATH holds
no WHAT (a Word document) otherwise."
  (let ((tree (docx-reading-part (docx-main-part usual))))
    (if (and tree (equal (xml-local-name (xml-root tree)) root))
        tree
        (refuse "~a holds no ~a" (tuatara.io:native-file-name path) what))))

(defun docx-entry (name)
  "The zip entry of the part NAME of the document being read: of that name,
else of that name in any case, as Word finds parts; NIL when it has none."
  (or (gethash name (docx-reading-by-name *docx-reading*))
      (gethash (string-downcase name) (docx-reading-by-lower-name *docx-reading*))))

(defun docx-main-part (&optional (usual "word/document.xml"))
  "The name of the document's main part, the one its program shows: the one
its _rels/.rels names, USUAL as standard (word/document.xml for a Word
document, xl/workbook.xml for an Excel workbook, ppt/presentation.xml for a
PowerPoint presentation)."
  (or (gethash :main (docx-reading-parts *docx-reading*))
      (setf (gethash :main (docx-reading-parts *docx-reading*))
            (or (let ((rels (docx-reading-part "_rels/.rels")))
                  (loop for rel in (and rels (xml-find-all rels "Relationship"))
                        when (uiop:string-suffix-p (or (xml-attribute rel "Type") "") "/officeDocument")
                        return (let ((target (string-left-trim "/" (or (xml-attribute rel "Target") ""))))
                                 (and (docx-entry target) (getf (docx-entry target) :name)))))
                usual))))

(defparameter *docx-longest-target* 4096
  "The most characters a relation's target in an Office file may have and
still lead to a part of it.")

(defun docx-target-part (part target)
  "The name of the part TARGET, a relation's target written in PART, stands
for: from the archive's top when it begins with /, else from PART's directory,
each .. going a directory up (never above the top). A TARGET longer than
*DOCX-LONGEST-TARGET* characters stands for no part: the empty name."
  (if (> (length target) *docx-longest-target*)
      ""
      (let ((pieces (if (and (plusp (length target)) (char= (char target 0) #\/))
                        '()
                        (reverse (butlast (uiop:split-string part :separator '(#\/)))))))
        (dolist (piece (uiop:split-string target :separator '(#\/)))
          (cond ((member piece '("" ".") :test #'string=))
                ((string= piece "..") (pop pieces))
                (t (push piece pieces))))
        (format nil "~{~a~^/~}" (nreverse pieces)))))

(defun docx-part-relations (part)
  "The relations of PART of the document being read, each a plist (:ID :TARGET
:TYPE :OUTSIDE), TARGET the name of the part it leads to (DOCX-TARGET-PART),
or for one leading outside the document (OUTSIDE true) the address as written."
  (let ((known (docx-reading-relations *docx-reading*)))
    (multiple-value-bind (relations found) (gethash part known)
      (if found
          relations
          (setf (gethash part known)
                (let ((rels (docx-reading-part (docx-relations-part part))))
                  (loop for rel in (and rels (xml-find-all rels "Relationship"))
                        for outside = (equal (xml-attribute rel "TargetMode") "External")
                        collect (list :id (xml-attribute rel "Id")
                                      :type (or (xml-attribute rel "Type") "")
                                      :outside outside
                                      :target (if outside
                                                  (or (xml-attribute rel "Target") "")
                                                  (docx-target-part part (or (xml-attribute rel "Target") "")))))))))))

(defun docx-relation-with-id (relations id)
  "The relation among RELATIONS (DOCX-PART-RELATIONS) whose id is ID, the
first with it, or NIL; found at once however many relations there are, each
list's relations taken by id the first time it is looked in."
  (when (and id relations)
    (let ((by-list (docx-reading-relation-ids *docx-reading*)))
      (values (gethash id (or (gethash relations by-list)
                              (setf (gethash relations by-list)
                                    (let ((by-id (make-hash-table :test 'equal)))
                                      (dolist (relation (reverse relations) by-id)
                                        (setf (gethash (getf relation :id) by-id) relation))))))))))

(defun docx-relation-target (relations id)
  "The part of the document the relation ID among RELATIONS leads to, or NIL
for none or one leading outside the document."
  (let ((relation (docx-relation-with-id relations id)))
    (and relation (not (getf relation :outside)) (getf relation :target))))

(defun docx-relation-address (relations id)
  "The address outside the document, a web address or a path, the relation ID
among RELATIONS leads to, or NIL for none or one leading to a part of the
document."
  (let ((relation (docx-relation-with-id relations id)))
    (and relation (getf relation :outside) (getf relation :target))))

(defun docx-related-all (relations &rest kinds)
  "The relations among RELATIONS (DOCX-PART-RELATIONS) to parts of the
document whose types end in one of KINDS (/comments, /notesSlide), in order."
  (remove-if-not (lambda (r)
                   (and (not (getf r :outside))
                        (some (lambda (kind) (uiop:string-suffix-p (getf r :type) kind)) kinds)))
                 relations))

(defun docx-related (relations kind)
  "The first relation among RELATIONS (DOCX-PART-RELATIONS) of the KIND that
ends its type (/sharedStrings, /notesSlide), to a part of the document, or
NIL."
  (first (docx-related-all relations kind)))

(defun docx-related-part (kind usual)
  "The name of the part of the Word document being read that the first
relation of its main part of the KIND that ends its type (/styles,
/comments) leads to, as Word finds the part whatever it is called; USUAL
\(word/styles.xml) when the main part has no such relation. Worked out once
for each KIND."
  (let ((key (list :related kind)) (parts (docx-reading-parts *docx-reading*)))
    (or (gethash key parts)
        (setf (gethash key parts)
              (let ((related (docx-related (docx-part-relations (docx-main-part)) kind)))
                (if related (getf related :target) usual))))))

(defun docx-relations-part (part)
  "The name of the part holding the relations of PART: word/_rels/document.xml.rels for word/document.xml."
  (let ((slash (position #\/ part :from-end t)))
    (format nil "~a_rels/~a.rels" (if slash (subseq part 0 (1+ slash)) "") (if slash (subseq part (1+ slash)) part))))

(defun docx-reading-octets-of (name)
  "The octets of the part NAME of the document being read, unpacked, or NIL
when it has none; an error when they would take the document's parts past
*DOCX-LARGEST-UNPACKED* together, each part counted once however often it is
read."
  (let ((entry (docx-entry name)) (reading *docx-reading*))
    (when entry
      (unless (gethash (getf entry :name) (docx-reading-unpacked-names reading))
        (setf (gethash (getf entry :name) (docx-reading-unpacked-names reading)) t)
        (when (> (incf (docx-reading-unpacked reading) (getf entry :size)) *docx-largest-unpacked*)
          (refuse "The document's parts unpacked take more than ~:d octets together" *docx-largest-unpacked*)))
      (zip-entry-octets (docx-reading-octets reading) entry))))

(defun docx-reading-text (name &key (keep t))
  "The part NAME of the document being read as text (UTF-8, what is not as ?),
or NIL; an error when it is larger than *DOCX-LARGEST-XML*. With KEEP, as
standard, the text is kept, and a part is unpacked once however often its text
is asked for."
  (let ((entry (docx-entry name)) (texts (docx-reading-texts *docx-reading*)))
    (when (and entry (> (getf entry :size) *docx-largest-xml*))
      (refuse "The document's part ~a takes ~:d octets unpacked, more than ~:d" name (getf entry :size)
              *docx-largest-xml*))
    (multiple-value-bind (text found) (gethash name texts)
      (cond (found text)
            (t (let* ((octets (docx-reading-octets-of name))
                      (text (and octets (tuatara.text:lenient-string octets))))
                 (if keep (setf (gethash name texts) text) text)))))))

(defun docx-reading-setup ()
  "Read the document's styles, numbering, footnotes and comments."
  (let ((r *docx-reading*))
    (let ((styles (docx-reading-part (docx-related-part "/styles" "word/styles.xml"))))
      (dolist (style (and styles (xml-find-all styles "w:style")))
        (let* ((name (let ((n (xml-child style "w:name"))) (and n (xml-attribute n "w:val"))))
               (outline (let ((o (xml-find-all style "w:outlineLvl")))
                          (and o (foreign-whole-number (xml-attribute (first o) "w:val"))))))
          (setf (gethash (xml-attribute style "w:styleId") (docx-reading-styles r)) (list name outline)))))
    (let ((numbering (docx-reading-part (docx-related-part "/numbering" "word/numbering.xml"))))
      (when numbering
        (let ((abstracts (make-hash-table :test 'equal)))
          (dolist (a (xml-find-all numbering "w:abstractNum"))
            (setf (gethash (xml-attribute a "w:abstractNumId") abstracts)
                  (loop for lvl in (xml-find-all a "w:lvl")
                        collect (cons (foreign-whole-number (xml-attribute lvl "w:ilvl"))
                                      (let ((f (xml-child lvl "w:numFmt"))) (and f (xml-attribute f "w:val")))))))
          (dolist (num (xml-find-all numbering "w:num"))
            (let ((abstract (xml-child num "w:abstractNumId")))
              (setf (gethash (xml-attribute num "w:numId") (docx-reading-numbering r))
                    (and abstract (gethash (xml-attribute abstract "w:val") abstracts))))))))
    (loop for (part element kind) in (list (list (docx-related-part "/footnotes" "word/footnotes.xml")
                                                 "w:footnote" :footnote)
                                           (list (docx-related-part "/endnotes" "word/endnotes.xml")
                                                 "w:endnote" :endnote))
          do (let ((notes (docx-reading-part part)))
               (dolist (note (and notes (xml-find-all notes element)))
                 (unless (xml-attribute note "w:type")
                   (setf (gethash (docx-read-note-label kind (xml-attribute note "w:id"))
                                  (docx-reading-footnotes r)) note)))))
    (let ((comments (docx-reading-part (docx-related-part "/comments" "word/comments.xml"))))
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

(defun docx-read-marked (text look &optional before after)
  "TEXT with Org's markup for LOOK around it, when it has letters at its ends;
hidden text as [hidden: TEXT]. BEFORE and AFTER, the characters written next
to it (or NIL), keep a mark off an end that touches a letter or digit there,
where Org would not read one."
  (let ((trimmed (string-trim " " text)))
    (if (zerop (length trimmed))
        text
        (let* ((lead (subseq text 0 (position-if-not (lambda (c) (char= c #\Space)) text)))
               (tail (subseq text (1+ (position-if-not (lambda (c) (char= c #\Space)) text :from-end t))))
               (inner trimmed))
          (when (member :hidden look)
            (if *docx-read-writing*
                (return-from docx-read-marked (if (and (plusp (length lead)) (plusp (length tail))) " " ""))
                (setf inner (format nil "[hidden: ~a]" inner))))
          (cond ((member :superscript look) (setf inner (format nil "^{~a}" inner)))
                ((member :subscript look) (setf inner (format nil "_{~a}" inner))))
          ;; a mark is kept from text beginning or ending with its character, where Org would end it,
          ;; and from a word cut by the look changing
          (loop for (key mark) in '((:bold "*") (:italic "/") (:underline "_") (:strike "+"))
                when (and (member key look)
                          (char/= (char mark 0) (char inner 0))
                          (char/= (char mark 0) (char inner (1- (length inner))))
                          (not (and before (zerop (length lead)) (alphanumericp before)))
                          (not (and after (zerop (length tail)) (alphanumericp after))))
                do (setf inner (concatenate 'string mark inner mark)))
          (concatenate 'string lead inner tail)))))

(define-record (marked-runs (:constructor make-marked-runs (out)) (:copier nil))
  "Text being written to OUT as runs of one look each: neighbouring runs of the
same look are marked as one (MARKED-RUN, MARKED-RUNS-END)."
  (out nil :read-only t :documentation "The stream a MARKED-RUNS writes its marked text to.")
  (look nil :documentation "The look shared by the runs gathered in a MARKED-RUNS, as a list of marks.")
  (text '() :documentation "The pieces of text gathered in a MARKED-RUNS, last first.")
  (before nil :documentation "The last character a MARKED-RUNS wrote, or NIL at the start of a paragraph."))

(defun marked-runs-end (runs &optional next)
  "Write the run RUNS holds (DOCX-READ-MARKED), NEXT the text coming after it, if known.
Call it before anything else is written to the stream of RUNS, and at the end."
  (when (marked-runs-text runs)
    (let ((text (apply #'concatenate 'string (reverse (marked-runs-text runs)))))
      (write-string (docx-read-marked text (marked-runs-look runs) (marked-runs-before runs)
                                      (and next (plusp (length next)) (char next 0)))
                    (marked-runs-out runs))
      (setf (marked-runs-before runs) (and (plusp (length text)) (char text (1- (length text))))
            (marked-runs-text runs) '())))
  (when (null next) (setf (marked-runs-before runs) nil)))

(defun marked-run (runs text look)
  "Add the TEXT of a run of LOOK to RUNS: joined to the run before it when that
has the same look, else that one is written first."
  (when (plusp (length text))
    (if (and (marked-runs-text runs) (subsetp look (marked-runs-look runs)) (subsetp (marked-runs-look runs) look))
        (push text (marked-runs-text runs))
        (progn (marked-runs-end runs text)
               (setf (marked-runs-look runs) look
                     (marked-runs-text runs) (list text))))))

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

(defun xml-flag-p (node name)
  "True when the attribute NAME of the element NODE is 1 or true."
  (and (member (xml-attribute node name) '("1" "true") :test #'equal) t))

(defun office-part-words (target)
  "The words of the chart or diagram part TARGET of the file being read (a
diagram's text, a chart's titles, series names and labels), each paragraph
once, in order, as two values: at most *OFFICE-MOST-LISTED* of them, and how
many more there are. Each part is walked once in a reading, however many
drawings name it, and the walk stops when the reading is asked to."
  (let ((reading *docx-reading*))
    (destructuring-bind (words . more)
        (or (gethash target (docx-reading-graphic-words reading))
            (setf (gethash target (docx-reading-graphic-words reading))
                  (let ((tree (docx-reading-part target))
                        (seen (make-hash-table :test 'equal))
                        (words '()) (kept 0) (more 0) (walked 0))
                    (labels ((add (text)
                               (let ((text (string-trim *blank-characters* text)))
                                 (when (and (plusp (length text)) (not (gethash text seen)))
                                   (setf (gethash text seen) t)
                                   (if (< kept *office-most-listed*)
                                       (progn (push text words) (incf kept))
                                       (incf more)))))
                             (walk (node cached)
                               ;; CACHED within a chart's c:strCache, whose values are its words
                               (when (consp node)
                                 (when (zerop (mod (incf walked) 4096)) (office-check-stop))
                                 (let ((name (xml-name node)))
                                   (cond ((string= name "a:p")
                                          (add (format nil "~{~a~}" (mapcar #'xml-all-text (xml-find-all node "a:t")))))
                                         ((and cached (string= name "c:v")) (add (xml-all-text node)))
                                         (t (let ((cached (or cached (string= name "c:strCache"))))
                                              (dolist (child (xml-children node)) (walk child cached)))))))))
                      (walk tree nil))
                    (cons (nreverse words) more))))
      (values words more))))

(defun office-graphic-words (frame relations)
  "What FRAME, a drawing of a Word document or a slide, shows from another
part when it is a chart or a SmartArt diagram, as three values: :CHART or
:DIAGRAM, then the words of the part it names by one of RELATIONS and how
many more it has, as OFFICE-PART-WORDS gives them; NIL when it is neither."
  (let* ((data (first (xml-find-all frame "a:graphicData")))
         (uri (or (and data (xml-attribute data "uri")) ""))
         (kind (cond ((uiop:string-suffix-p uri "/chart") :chart) ((uiop:string-suffix-p uri "/diagram") :diagram))))
    (when kind
      (let ((target (docx-relation-target
                     relations (if (eq kind :chart)
                                   (xml-attribute (first (xml-find-all data "c:chart")) "r:id")
                                   (xml-attribute (first (xml-find-all data "dgm:relIds")) "r:dm")))))
        (multiple-value-bind (words more) (if target (office-part-words target) (values '() 0))
          (values kind words more))))))

(defun docx-current-relations ()
  "The relations of the part being read: the main part's, or those of the
header, footer, footnote or comment bound in *DOCX-READING-FROM*."
  (docx-part-relations (or *docx-reading-from* (docx-main-part))))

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
    (unless (or *docx-read-writing* (zerop (length text)) (eq (docx-field-reach text) :quiet))
      (format out "[field: ~a]" (office-line text)))))

(defun docx-field-writer (out)
  "The function that writes a field's instruction to OUT where it stands
\(DOCX-WRITE-FIELD), for DOCX-FIELD-STEP."
  (lambda (instruction) (docx-write-field instruction out)))

(defun docx-read-run-part (part out)
  "Write PART, what a run holds (its text, a tab, a break, a note's
reference, a picture, a text box, a field's instruction), to OUT as Org text."
  (when (consp part)
    (let ((pn (xml-name part)))
      (cond ((member pn '("w:t" "w:delText") :test #'string=)
             (write-string (org-escaped-words (xml-all-text part)) out))
            ((string= pn "w:tab") (write-char #\Tab out))
            ((member pn '("w:br" "w:cr") :test #'string=)
             (if (equal (xml-attribute part "w:type") "page") (write-string " " out) (format out "\\\\~%")))
            ((string= pn "w:noBreakHyphen") (write-char #\- out))
            ((string= pn "w:footnoteReference")
             (format out "[fn:~a]" (docx-read-note-label :footnote (xml-attribute part "w:id"))))
            ((string= pn "w:endnoteReference")
             (format out "[fn:~a]" (docx-read-note-label :endnote (xml-attribute part "w:id"))))
            ((and *docx-read-writing* (string= pn "w:commentReference")))
            ((string= pn "w:commentReference")
             (let ((id (xml-attribute part "w:id")))
               (pushnew id (docx-reading-comment-order *docx-reading*) :test #'equal)
               (format out "[fn:~a]" (docx-read-note-label :comment id))))
            ;; Word's newer form and an older one for other programs: the newer read, never both
            ((string= pn "mc:AlternateContent")
             (let ((choice (or (xml-child part "mc:Choice") (xml-child part "mc:Fallback"))))
               (when choice (dolist (c (xml-children choice)) (docx-read-run-part c out)))))
            ((member pn '("w:drawing" "w:pict") :test #'string=)
             (let ((box (first (xml-find-all part "w:txbxContent"))))
               (if box
                   (format out (if *docx-read-writing* "~a" "[text box: ~a]")
                           (string-trim " "
                                        (org-safe-line (with-output-to-string (b)
                                                         (let ((*docx-fields-open* :none)) (docx-read-block box b)))
                                                       :escaped t)))
                   (multiple-value-bind (graphic words more) (office-graphic-words part (docx-current-relations))
                     (if graphic
                         (format out "[~(~a~)~@[: ~a~]]" graphic
                                 (and words
                                      (org-safe-line
                                       (office-value (format nil "~{~a~^; ~}~[~:;; and ~:*~:d more~]" words more)))))
                         (let* ((blip (first (xml-find-all part "a:blip")))
                                (target (and blip
                                             (docx-relation-target (docx-current-relations)
                                                                   (xml-attribute blip "r:embed"))))
                                (doc (first (xml-find-all part "wp:docPr")))
                                (alt (and doc (or (xml-attribute doc "descr") (xml-attribute doc "title")))))
                           (if (and *docx-read-writing* *docx-read-media* target
                                    (safe-part-name-p (tuatara.io:native-file-name target) :link t))
                               (let ((file (import-picture-file target
                                                                *docx-read-media*
                                                                (tuatara.io:native-file-name target)
                                                                *docx-read-pictures*)))
                                 (pushnew (cons target file) *docx-read-pictures* :test #'equal)
                                 (format out "[[file:~a]]" file))
                               (write-string (office-picture-words target alt) out))))))))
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
            (target (docx-relation-address (docx-current-relations) (xml-attribute child "r:id"))))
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
               (docx-reading-changes *docx-reading*)))
       (let ((*docx-in-change* t))
         (cond ((not *docx-read-writing*) (docx-read-inline child out :change kind))
               ;; to write in: what the changes made, accepted
               ((eq kind :inserted) (docx-read-inline child out))))))
    ((member name '("m:oMath" "m:oMathPara") :test #'string=)
     (format out (if *docx-read-writing* "~a" "[equation: ~a]") (docx-read-math child)))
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

(defun docx-read-heading-level (style own)
  "The heading level of a paragraph of the style STYLE (its id, or NIL) whose
own outline level is OWN (or NIL): 1 for a first-level heading, by its own
level, else its style's, else a style named heading N; NIL for no heading,
a level below 0 or past 8 none."
  (let* ((known (and style (gethash style (docx-reading-styles *docx-reading*))))
         (outline (or own
                      (second known)
                      (let ((name (or (first known) style "")))
                        (multiple-value-bind (m g) (cl-ppcre:scan-to-strings "(?i)^heading\\s*(\\d)$" name)
                          (and m (1- (parse-integer (aref g 0)))))))))
    (and outline (<= 0 outline 8) (1+ outline))))

(defun docx-read-paragraph-kind (paragraph)
  "What PARAGRAPH is: (:HEADING LEVEL), (:TITLE), (:ITEM LEVEL ORDERED LIST),
LIST the number of the list it is an item of, or NIL for text."
  (let* ((ppr (xml-child paragraph "w:pPr"))
         (style (let ((s (and ppr (xml-child ppr "w:pStyle")))) (and s (xml-attribute s "w:val"))))
         (known (and style (gethash style (docx-reading-styles *docx-reading*))))
         (heading (docx-read-heading-level
                   style (let ((o (and ppr (xml-child ppr "w:outlineLvl"))))
                           (and o (foreign-whole-number (xml-attribute o "w:val"))))))
         (numpr (and ppr (xml-child ppr "w:numPr"))))
    (cond (heading (list :heading heading))
          ((and style (cl-ppcre:scan "(?i)^title$" (or (first known) style))) (list :title))
          (numpr (let* ((id (let ((e (xml-child numpr "w:numId"))) (and e (xml-attribute e "w:val"))))
                        (level (max 0 (min 8 (or (let ((e (xml-child numpr "w:ilvl")))
                                                   (and e (foreign-whole-number (xml-attribute e "w:val"))))
                                                 0))))
                        (format (cdr (assoc level (gethash id (docx-reading-numbering *docx-reading*))))))
                   (and id (not (equal id "0"))
                        (list :item level (and format (not (member format '("bullet" "none") :test #'string=)))
                              id)))))))

(defun docx-own-paragraphs (node)
  "The paragraphs NODE, a table cell, holds itself, in order: its own, those in
the content controls and custom XML around them and those of a table in it, not
those of a text box in one of its paragraphs (those are read with that one)."
  (loop for child in (xml-children node)
        when (consp child)
          append (let ((name (xml-name child)))
                   (cond ((string= name "w:p") (list child))
                         ((member name '("w:sdt" "w:sdtContent" "w:customXml" "w:tbl" "w:tr" "w:tc")
                                  :test #'string=)
                          (docx-own-paragraphs child))))))

(defun docx-read-table (table out)
  "Write the table TABLE to OUT as an Org table, a rule under its first row."
  (org-write-table-rows
   (loop for row in (remove-if-not (lambda (n) (equal (xml-name n) "w:tr")) (xml-children table))
         collect (mapcan (lambda (cell)
                           (let ((text (format nil "~{~a~^ ~}"
                                               (mapcar (lambda (p)
                                                         (string-trim " " (with-output-to-string (s)
                                                                            (docx-read-inline p s))))
                                                       (docx-own-paragraphs cell)))))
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
                         (remove-if-not (lambda (n) (equal (xml-name n) "w:tc")) (xml-children row))))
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
            ((and *docx-read-writing* (string= name "w:p")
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
             (let* ((target (docx-relation-target (docx-current-relations) (xml-attribute child "r:id")))
                    (text (format nil "[a chunk of another document shown here~@[: ~a~], not read]"
                                  (and target (office-line target)))))
               (office-spend (length text))
               (when in-list (terpri out) (setf in-list nil))
               (format out "~a~%~%" text)))
            ((member name '("w:sdt" "w:sdtContent" "w:customXml") :test #'string=) (docx-read-block child out))))))))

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

(defun docx-read-number (element attribute)
  "ELEMENT's ATTRIBUTE as an integer, or NIL."
  (and element (foreign-whole-number (xml-attribute element attribute))))

(defun docx-read-theme-fonts ()
  "The document's theme's fonts: its headings' and its text's, two values, or NIL."
  (let ((theme (docx-reading-part (docx-related-part "/theme" "word/theme/theme1.xml"))))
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
        (let ((size (docx-read-number (xml-child rpr "w:sz") "w:val"))) (when size (put :size size)))
        (let ((colour (xml-attribute (xml-child rpr "w:color") "w:val")))
          (when (and colour (cl-ppcre:scan "^[0-9A-Fa-f]{6}$" colour)) (put :colour colour)))
        (loop for (name key) in '(("w:b" :bold) ("w:i" :italic) ("w:caps" :caps) ("w:smallCaps" :caps))
              for element = (xml-child rpr name)
              when element do (put key (on element))))
      (when ppr
        (let ((spacing (xml-child ppr "w:spacing")))
          (when spacing
            (loop for (attribute key) in '(("w:before" :before) ("w:after" :after) ("w:line" :line))
                  for value = (docx-read-number spacing attribute)
                  when value do (put key value))
            (when (xml-attribute spacing "w:lineRule") (put :line-rule (xml-attribute spacing "w:lineRule")))))
        (let ((indent (xml-child ppr "w:ind")))
          (when indent
            (loop for (attributes key) in '((("w:left" "w:start") :left)
                                            (("w:firstLine") :first)
                                            (("w:hanging") :hanging))
                  for value = (some (lambda (a) (docx-read-number indent a)) attributes)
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
  (or (gethash :style-nodes (docx-reading-parts *docx-reading*))
      (setf (gethash :style-nodes (docx-reading-parts *docx-reading*))
            (let ((table (make-hash-table :test 'equal))
                  (styles (docx-reading-part (docx-related-part "/styles" "word/styles.xml"))))
              (dolist (style (and styles (xml-find-all styles "w:style")) table)
                (setf (gethash (xml-attribute style "w:styleId") table) style))))))

(defun docx-read-defaults ()
  "The look of text before any style, the document's defaults."
  (let* ((styles (docx-reading-part (docx-related-part "/styles" "word/styles.xml")))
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
        (let ((known (docx-reading-parts *docx-reading*)) (key (list :style-look id)))
          (multiple-value-bind (look found) (gethash key known)
            (if found look (setf (gethash key known) (look))))))))

(defun docx-read-default-style ()
  "The id of the style of paragraphs that name none (Normal)."
  (loop for id being the hash-keys of (docx-read-style-nodes) using (hash-value style)
        when (and (equal (xml-attribute style "w:type") "paragraph") (equal (xml-attribute style "w:default") "1"))
        return id))

(defun docx-read-style-name (id)
  "The name the style ID is shown by."
  (or (first (gethash id (docx-reading-styles *docx-reading*))) id))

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
  (let ((table (docx-reading-part (docx-related-part "/fontTable" "word/fontTable.xml")))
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
             (w (docx-read-number size "w:w")) (h (docx-read-number size "w:h"))
             (paper (and w h (let ((short (min w h)) (long (max w h)))
                               (loop for (name sw sh) in '(("A4" 11906 16838)
                                                           ("Letter" 12240 15840)
                                                           ("Legal" 12240 20160)
                                                           ("A3" 16838 23811)
                                                           ("A5" 8391 11906))
                                     when (and (< (abs (- short sw)) 30) (< (abs (- long sh)) 30)) return name))))
             (columns (or (docx-read-number cols "w:num") 1)))
         (format nil "| ~d | ~:[~a × ~a cm~*~;~*~*~a~]~@[, ~a~] | ~{~a~^, ~} cm | ~d~:[~*~;, ~a ~
cm apart~] | ~a |~%"
                 n paper (if w (docx-twips-cm w) "?") (if h (docx-twips-cm h) "?") paper
                 (and w h (if (> w h) "landscape" "portrait"))
                 (mapcar (lambda (a) (let ((v (docx-read-number margins a))) (if v (docx-twips-cm v) "?")))
                         '("w:top" "w:bottom" "w:left" "w:right"))
                 columns (> columns 1)
                 (let ((space (docx-read-number cols "w:space"))) (if space (docx-twips-cm space) "?"))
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
    (let* ((document (docx-reading-part (docx-main-part)))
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
    (dolist (rel (docx-part-relations (docx-main-part)))
      (let ((type (getf rel :type)))
        (when (and (not (getf rel :outside))
                   (or (uiop:string-suffix-p type "/header") (uiop:string-suffix-p type "/footer")))
          (pushnew (cons (if (uiop:string-suffix-p type "/header") "Header" "Footer") (getf rel :target)) parts
                   :test #'equal))))
    (when parts
      (format s "* Headers and footers~%")
      (dolist (part (sort parts #'string< :key #'cdr))
        (let ((tree (docx-reading-part (cdr part)))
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

(defun metadata-value (text)
  "TEXT, a value a file holds, as the note shows it: its first
*METADATA-VALUE-MOST* characters, on one line, kept from being read as markup
\(ORG-SAFE-LINE), and how many characters it has when they are more. It is cut
before it is kept from markup, so that a long value is never escaped whole and
the cut never falls within what keeps a character from markup."
  (let ((text (string-trim '(#\Space #\Tab #\Nul) (or text "")))
        (most *metadata-value-most*))
    (if (> (length text) most)
        (format nil "~a... (~:d characters)" (org-safe-line (subseq text 0 most)) (length text))
        (org-safe-line text))))

(defun metadata-lines (fields out)
  "Write to OUT a line - LABEL :: VALUE for each of FIELDS, each (LABEL .
VALUE), both as METADATA-VALUE shows them; those with no value left out.
Two colons or more in a label, which a file names itself, are written as
one, so that the line's first :: always ends its label, for Org and for a
program reading the note."
  (loop for (label . value) in fields
        when (plusp (length value))
        do (format out "- ~a :: ~a~%" (org-safe-term (metadata-value label) :escaped t) (metadata-value value))))

(defun office-about-section (what path fields &key more macros events embedded outside reaching (comments 0))
  "The first section of a note read from the office file at PATH, WHAT in
words (a document, a workbook, a presentation): its name and size, FIELDS,
what it says of itself as (LABEL . VALUE) (METADATA-LINES), then MORE (lines
of the note, or NIL), then the names of the MACROS it holds, of the macros
EVENTS start, of its EMBEDDED files, the addresses OUTSIDE it it links to and
the fields REACHING outside it or running a program, none of which is run,
opened or followed, each list as OFFICE-LISTED gives it; and how many
COMMENTS it has. Its length is taken from the room left for the note, the
lists ending where it is full; the section is read before the file's text,
so that what it says has room first."
  (with-output-to-string (s)
    (let ((head (with-output-to-string (h)
                  (format h "* About this ~a~%" what)
                  (metadata-lines (cons (cons "File" (format nil "~a (~a)" (tuatara.io:native-file-name path)
                                                             (octets-words (length (docx-reading-octets
                                                                                    *docx-reading*)))))
                                        fields)
                                  h)
                  (when more (write-string more h)))))
      (office-room-for (length head))
      (write-string head s))
    (when macros
      (format s "- Macros :: yes (~{~a~^, ~}), never run~%" (mapcar #'org-safe-line (office-listed macros))))
    (flet ((names (label names after)
             (when names
               (format s "- ~a :: ~{~a~^, ~} ~a~%" label (mapcar #'org-safe-line (office-listed names)) after))))
      (names "Macros run on events" events "(never run)")
      (names "Embedded files" embedded "(not opened)")
      (names "Links outside it" outside "(none followed)")
      (names "Fields that fetch or run" reaching "(none run)"))
    (when (plusp comments) (format s "- Comments :: ~d~%" comments))
    (terpri s)))

(defun office-about-changes (about changes)
  "ABOUT, the first section of a note (OFFICE-ABOUT-SECTION), with a last line
saying how many tracked CHANGES the file has, when it has any: they are
known only once its text has been read."
  (if (plusp changes)
      (format nil "~a~%- Tracked changes :: ~d (listed at the end)~%~%" (string-right-trim '(#\Newline) about) changes)
      about))

(defun office-changes-section (changes)
  "The section listing CHANGES, the tracked changes of a document, each (KIND
AUTHOR DATE WORDS), KIND :INSERTED, :DELETED or another for formatting
changed; an empty string when there are none. At most *OFFICE-MOST-LISTED*
are listed, the rest counted, each value as long as a value is shown
\(OFFICE-VALUE), the section cut where the note is full."
  (if (null changes)
      ""
      (office-written-text
       (lambda (s)
         (format s "* Tracked changes~%")
         (office-write-lines
          s changes
          (lambda (change)
            (destructuring-bind (kind author date words) change
              (format nil "- ~a by ~a~@[, ~a~] :: ~a~%"
                      (case kind (:inserted "Inserted") (:deleted "Deleted") (t "Formatting changed"))
                      (office-term (or author "someone"))
                      (and date (office-term date))
                      (office-line words)))))
         (terpri s)))))

(defun office-note (path &rest sections)
  "The note read from the office file at PATH: its name as the title, then SECTIONS, strings, one after the other."
  (apply #'concatenate 'string (format nil "#+title: ~a~%~%" (org-safe-line (tuatara.io:native-file-name path)))
         sections))

(defun office-text-section (text)
  "The section holding TEXT, a document's own text read as a note, its headings put below the section's."
  (concatenate 'string (format nil "* The text~%~%") (org-shift-levels text 1)))

(defun docx-read-about (path &key (what "document") (program "Word") (usual "word/document.xml") more events)
  "The first section of the note (OFFICE-ABOUT-SECTION): what the document at
PATH is, WHAT in words \(a document, a workbook, a presentation), made for
PROGRAM (Word, Excel, PowerPoint), whose main part is USUAL as standard; what
the file says of itself, then MORE (lines of the note, or NIL), then whether
it holds macros, the names of the macros EVENTS start, embedded files, links
outside it or fields that fetch or run (DOCX-PACKAGE-HOLDINGS,
DOCX-REACHING-FIELDS)."
  (let* ((core (docx-reading-part "docProps/core.xml"))
         (app (docx-reading-part "docProps/app.xml"))
         ;; a Word document's settings, by its relation: the attached template it names
         (settings-part (and (string= program "Word") (docx-related-part "/settings" "word/settings.xml")))
         (settings (and settings-part (docx-reading-part settings-part))))
    (multiple-value-bind (macros embedded outside) (docx-package-holdings (docx-main-part usual))
      (multiple-value-bind (links reaching) (if (string= program "Word") (docx-reaching-fields) (values '() '()))
        (flet ((core (name) (xml-first-text core name))
               (app (name) (xml-first-text app name)))
          (office-about-section
           what path
           (list (cons "Title" (core "dc:title")) (cons "Subject" (core "dc:subject"))
                 (cons "Made by" (core "dc:creator")) (cons "Last changed by" (core "cp:lastModifiedBy"))
                 (cons "Made" (core "dcterms:created")) (cons "Last changed" (core "dcterms:modified"))
                 (cons "Printed" (core "cp:lastPrinted")) (cons "Revision" (core "cp:revision"))
                 (cons "Keywords" (core "cp:keywords")) (cons "Description" (core "dc:description"))
                 (cons "Company" (app "Company")) (cons "Program" (app "Application"))
                 (cons "Template" (app "Template"))
                 (cons "Editing time" (let ((m (app "TotalTime"))) (and m (format nil "~a minutes" m))))
                 (cons "Pages, words"
                       (let ((p (app "Pages")) (w (app "Words")))
                         (and (or p w) (format nil "~@[~a pages~]~@[, ~a words~]" p w))))
                 (cons "Slides" (let ((n (app "Slides")) (hidden (app "HiddenSlides")) (notes (app "Notes")))
                                  (and n (format nil "~a~@[, ~a hidden~]~@[, ~a with notes~]" n
                                                 (and (not (equal hidden "0")) hidden)
                                                 (and (not (equal notes "0")) notes))))))
           :more (with-output-to-string (s)
                   (let ((attached (and settings (first (xml-find-all settings "w:attachedTemplate")))))
                     (when attached
                       (let ((target (docx-relation-address (docx-part-relations settings-part)
                                                            (xml-attribute attached "r:id"))))
                         (when target (format s "- Attached template :: ~a (not fetched)~%" (org-safe-line target))))))
                   ;; the part its program shows is elsewhere than usual: said, and what is under the usual name too
                   (let ((main (docx-main-part usual)))
                     (unless (string= main usual)
                       (format s "- Main part :: ~a, as _rels/.rels says (what ~a shows)~:[~;; it also holds ~a, which ~
~a does not show~]~%"
                               (org-safe-line main) program (docx-entry usual) usual program)))
                   (when more (write-string more s)))
           :macros macros
           :events events
           :embedded embedded
           :outside (append outside links)
           :reaching reaching
           :comments (hash-table-count (docx-reading-comments *docx-reading*))))))))

(defun office-listed (names)
  "NAMES, strings, as a list a note shows: sorted, each once and no longer
than *OFFICE-VALUE-LENGTH-LIMIT* characters, at most *OFFICE-MOST-LISTED* of
them, then how many more there are (and 12 more). Each is taken from the room
left for the note (OFFICE-SPEND), the list ending where the note is full."
  (let* ((seen (make-hash-table :test 'equal))
         (keys (sort (loop for name in names
                           unless (gethash name seen) collect (setf (gethash name seen) name))
                     #'string<))
         (shown (loop for key in keys
                      for n below *office-most-listed*
                      for text = (tuatara.display:shorten-string key *office-value-length-limit*)
                      while (office-room-for (length text))
                      collect text))
         (more (- (length keys) (length shown))))
    (if (plusp more)
        (append shown (list (format nil "and ~:d more" more)))
        shown)))

(defun office-connections-line (connections)
  "The line of a note's first section saying a file's data CONNECTIONS, names
as OFFICE-LISTED gives them, none made; the empty string for none."
  (if connections
      (format nil "- Data connections :: ~{~a~^, ~} (none made)~%" (mapcar #'org-safe-line (office-listed connections)))
      ""))

(defparameter *office-embedding-relations* '("/oleobject" "/package" "/control" "/activexcontrolbinary" "/afchunk")
  "How the type of a relation of an Office file ends, in small letters, when
the part it leads to is embedded in it: an OLE object, a package (a document
within the document), an ActiveX control, a chunk of another document Word
takes into its text.")

(defun docx-package-holdings (main)
  "What the document being read holds that its program may run, open or
fetch, as three lists, none of them run, opened or followed: the parts that
are macros, those embedded in it, and the addresses outside it its relations
lead to. A part is found by the type of each relation leading to it (as its
program finds it, whatever it is called), by the type [Content_Types].xml
gives it, and by its name, in any case. MAIN, the main part's name, is
among the macros, said so, when its type says it holds macros and no part
of macros is found."
  (let ((macros '()) (embedded '()) (outside '()))
    (flet ((kind-of (text)
             (let ((lower (string-downcase text)))
               (cond ((or (search "vba" lower) (search "macrosheet" lower)) :macro)
                     ((or (some (lambda (end) (uiop:string-suffix-p lower end)) *office-embedding-relations*)
                          (search "oleobject" lower) (search "activex" lower))
                      :embedded)))))
      (dolist (entry (docx-reading-entries *docx-reading*))
        (multiple-value-bind (rels pieces)
            (cl-ppcre:scan-to-strings "(?i)^(.*?)_rels/([^/]*)\\.rels$" (getf entry :name))
          (if rels
              (let ((part (concatenate 'string (aref pieces 0) (aref pieces 1)))
                    (tree (docx-reading-part (getf entry :name))))
                (dolist (rel (and tree (xml-find-all tree "Relationship")))
                  (let ((target (or (xml-attribute rel "Target") "")))
                    (if (equal (xml-attribute rel "TargetMode") "External")
                        (push target outside)
                        (case (kind-of (or (xml-attribute rel "Type") ""))
                          (:macro (push (docx-target-part part target) macros))
                          (:embedded (push (docx-target-part part target) embedded)))))))
              (let* ((name (getf entry :name)) (lower (string-downcase name)))
                (cond ((or (search "vbaproject" lower) (search "vbadata" lower) (search "/macrosheets/" lower))
                       (push name macros))
                      ((or (search "/embeddings/" lower) (search "/activex/" lower))
                       (push name embedded)))))))
      (let ((types (docx-reading-part "[Content_Types].xml")) (enabled nil))
        (dolist (override (and types (xml-find-all types "Override")))
          (let ((part (string-left-trim "/" (or (xml-attribute override "PartName") "")))
                (type (or (xml-attribute override "ContentType") "")))
            (case (kind-of type)
              (:macro (push part macros))
              (:embedded (push part embedded)))
            (when (and (string-equal part main) (search "macroenabled" (string-downcase type)))
              (setf enabled t))))
        (when (and enabled (null macros))
          (push (format nil "~a: its type says it holds macros" main) macros))))
    (values macros embedded outside)))

(defun docx-reaching-fields ()
  "The fields of the Word document being read that reach outside it, as two
lists: the addresses its HYPERLINK fields link to, and the instructions of
those that fetch from elsewhere or run something (*DOCX-REACHING-FIELDS*);
from its main part and the parts it relates to that hold text (headers,
footers, notes, comments, its glossary of building blocks). None is run."
  (let* ((main (docx-main-part))
         (parts (cons main (mapcar (lambda (relation) (getf relation :target))
                                   (docx-related-all (docx-part-relations main) "/header" "/footer" "/footnotes"
                                                     "/endnotes" "/comments" "/glossaryDocument"))))
         (links '()) (reaching '()))
    (dolist (part (remove-duplicates parts :test #'equal))
      (dolist (instruction (docx-field-instructions (docx-reading-part part)))
        (multiple-value-bind (reach what) (docx-field-reach instruction)
          (case reach
            (:link (push what links))
            (:reaches (push (tuatara.display:shorten-string what *office-value-length-limit*) reaching))))))
    (values links reaching)))

(defun docx-read-footnote-lines (text out)
  "Write to OUT the definition of each footnote and endnote TEXT, Org text read
of a Word document, refers to ([fn:1], [fn:e1], by their labels as
DOCX-READ-LABEL writes them), in the order first referred to, as Org
footnotes; true when there was one."
  (let ((ids '()))
    (cl-ppcre:do-register-groups (id) ("\\[fn:([A-Za-z0-9_-]+)\\]" text) (pushnew id ids :test #'string=))
    (let ((any nil))
      (dolist (id (reverse ids) any)
        (let ((note (gethash id (docx-reading-footnotes *docx-reading*))))
          (when note
            (setf any t)
            (let ((*docx-reading-from* (if (char= (char id 0) #\e)
                                            (docx-related-part "/endnotes" "word/endnotes.xml")
                                            (docx-related-part "/footnotes" "word/footnotes.xml")))
                  (*docx-read-no-headings* t))
              (format out "[fn:~a] ~a~%" id (string-trim '(#\Space #\Newline)
                                                         (with-output-to-string (n) (docx-read-block note n)))))))))))

(defun docx-read-note (path &key octets cancel)
  "The Word document at PATH as an Org note, read as this file's header says,
from its OCTETS when they are given, no larger than *OFFICE-NOTE-SIZE-LIMIT*
characters; CANCEL, a cons, stops the reading when its car turns true.
Signals ZIP-ERROR or an error when it cannot be read."
  (let ((*docx-reading* (docx-reading-of path octets cancel)))
    (docx-reading-setup)
    (let* ((document (docx-main-tree path "word/document.xml" "document" "Word document"))
           (about (docx-read-about path))
           (body (first (xml-find-all document "w:body")))
           (look (office-written-text #'docx-read-look))
           (headers (office-written-text #'docx-read-headers))
           (text (office-written-text (lambda (s) (when body (docx-read-block body s)))))
           (notes (office-written-text
                   (lambda (s)
                     (docx-read-footnote-lines text s)
                     (dolist (id (reverse (docx-reading-comment-order *docx-reading*)))
                       (let ((comment (gethash id (docx-reading-comments *docx-reading*))))
                         (when comment
                           (format s
                                   "[fn:~a] Comment by ~a~@[, ~a~]: ~a~%"
                                   (docx-read-note-label :comment id)
                                   (office-line (or (xml-attribute comment "w:author") "someone"))
                                   (let ((date (xml-attribute comment "w:date")))
                                     (and date (office-line date)))
                                   (let ((*docx-reading-from* (docx-related-part "/comments" "word/comments.xml")))
                                     (string-trim " "
                                                  (org-safe-line (with-output-to-string (n) (docx-read-block comment n))
                                                                 :escaped t))))))))))
           (changes (office-changes-section (reverse (docx-reading-changes *docx-reading*)))))
      (office-note path
                   (office-about-changes about (length (docx-reading-changes *docx-reading*)))
                   look
                   headers
                   (office-text-section text)
                   changes
                   (if (plusp (length notes)) (format nil "* Footnotes~%~a" notes) "")))))
