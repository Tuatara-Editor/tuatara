;;;; lisp/org/office-package.lisp --- What every Office file read as a note shares: its archive, limits and note.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A Word document, an Excel workbook, a PowerPoint presentation and an
;;;; OpenDocument file are each a zip archive of XML parts. What reading them
;;;; has in common is here, used by docx-read.lisp, office-read.lisp and
;;;; odf-read.lisp:
;;;;
;;;; - the file being read (OFFICE-READING), its parts unpacked and read once
;;;;   each, no larger than the limits set here, and the relations between
;;;;   them;
;;;;
;;;; - the note's frame: its first section, saying what the file is and what
;;;;   in it could run, the tracked changes, and the room the note may take;
;;;;   and
;;;;
;;;; - words written as Org text: marked as they look, and kept from being
;;;;   read as markup of their own.

(in-package #:tuatara.defaults)

(defparameter *office-largest-unpacked* (* 256 1024 1024)
  "The most octets the parts read of a Word document, an Excel workbook or a
PowerPoint presentation may take unpacked, together: past it the document is
refused, as made to exhaust the memory.")

(defparameter *office-largest-xml* (* 32 1024 1024)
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
                 ("w14" "http://schemas.microsoft.com/office/word/2010/wordml")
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

(defun office-entries-by (entries key)
  "A table of the zip ENTRIES by what KEY, a function of a name, makes of
their names, the first of each."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (entry entries table)
      (let ((name (funcall key (getf entry :name))))
        (unless (gethash name table) (setf (gethash name table) entry))))))

(define-record (office-reading (:copier nil))
  "An Office file being read: its OCTETS, its zip ENTRIES, BY-NAME and
BY-LOWER-NAME, the entries by their names as written and in small letters (the
first of each). NAMESPACES, the prefixes its parts' names are read with
\(*OOXML-NAMESPACES* unless given, XML-STANDARD-NAMES). What is kept of a part is
kept under the name its entry has (OFFICE-ENTRY), so once, however many ways the
file writes that name: the PARTS read so far, as XML trees, and their TEXTS; the
RELATIONS of each part read so far
\(OFFICE-PART-RELATIONS), and RELATION-IDS, each list of them by id.
GRAPHIC-WORDS, the words of its charts and diagrams by part. UNPACKED, the
octets of its parts unpacked so far, each counted once (the names in
UNPACKED-NAMES), held to *OFFICE-LARGEST-UNPACKED*. ELEMENTS, the XML elements
of its parts read so far, held to *XML-MOST-ELEMENTS*. ROOM, the characters its
note may still take (*OFFICE-NOTE-SIZE-LIMIT*). CANCEL, a cons whose car turns
true to stop the reading, or NIL. FAULTS, what is wrong with its parts that
are not whole."
  (octets nil :documentation "The octets of the file OFFICE-READING reads.")
  (entries nil :documentation "The zip entries of OFFICE-READING.")
  (cancel nil :documentation "A cons whose car turns true to stop the reading of OFFICE-READING, or NIL.")
  (namespaces *ooxml-namespaces*
              :documentation "The prefixes the parts of OFFICE-READING are read with, by namespace
\(XML-STANDARD-NAMES).")
  (faults '() :documentation "The parts of OFFICE-READING read so far that are not whole XML, the latest first,
each its name and what is wrong with it in words.")
  (unpacked 0 :documentation "The octets of its parts that OFFICE-READING has unpacked so far, each counted once.")
  (elements 0 :documentation "How many XML elements OFFICE-READING has read so far, held to *XML-MOST-ELEMENTS*.")
  (room *office-note-size-limit*
        :documentation "The characters the note of OFFICE-READING may still take, from *OFFICE-NOTE-SIZE-LIMIT*.")
  (by-name nil :documentation "The entries of OFFICE-READING by their names as written, the first of each.")
  (by-lower-name nil :documentation "The entries of OFFICE-READING by their names in small letters, the first of each.")
  (parts (make-hash-table :test 'equal) :documentation "The parts OFFICE-READING has read so far, XML trees by name.")
  (texts (make-hash-table :test 'equal) :documentation "The text of the parts OFFICE-READING has read so far, by name.")
  (unpacked-names (make-hash-table :test 'equal)
                  :documentation "The names of the parts already counted in the unpacked octets of OFFICE-READING.")
  (relations (make-hash-table :test 'equal)
             :documentation "The relations of each part OFFICE-READING has read so far, by part name
\(OFFICE-PART-RELATIONS).")
  (relation-ids (make-hash-table :test 'eq)
                :documentation "Of each list of relations of OFFICE-READING looked in by id, its relations by id
\(OFFICE-RELATION-WITH-ID).")
  (graphic-words (make-hash-table :test 'equal)
                 :documentation "The words of each chart or diagram part OFFICE-READING has read so far, by part name,
each (WORDS . MORE) as OFFICE-GRAPHIC-WORDS gives them.")
  (pictures (make-hash-table :test 'equal)
            :documentation "Whether each part of OFFICE-READING asked about is a picture, by its
name (OFFICE-PICTURE-PART-P)."))

(define-condition office-note-full (error) ()
  (:report "The note has as many characters as *OFFICE-NOTE-SIZE-LIMIT* allows")
  (:documentation "Signalled when the note read from an office file would take more than
*OFFICE-NOTE-SIZE-LIMIT* characters."))

(defvar *office-reading* nil
  "The OFFICE-READING of the Office file being read.")

(defvar *office-read-writing* nil
  "True while an office document is read as a note to write in rather than to
look at: its tracked changes accepted, its hidden text and comments left
out, a text box's text as it is, a picture a link to its file under
*OFFICE-READ-MEDIA*.")

(defvar *office-read-media* nil
  "Where an office document read to write in has its pictures saved, a directory's
name as its links write it (~ for your home directory), or NIL; the pictures
linked are gathered in *OFFICE-READ-PICTURES*.")

(defvar *office-read-pictures* nil
  "The pictures an office document read to write in links to, as IMPORT-PICTURES.")

(defun office-picture-part-p (name)
  "True when the part NAME of the document being read is a picture a template or
a note may keep, a PNG, JPEG, GIF, BMP, TIFF or WebP by its octets, whatever its
name says: LibreOffice goes by them too, and hands PostScript to a program."
  (office-part-once #'office-reading-pictures name
                    (lambda (name)
                      (let ((octets (office-reading-octets-of name)))
                        (and (member (nth-value 1 (tuatara.io:octets-kind
                                                   (subseq octets 0 (min 65536 (length octets)))))
                                     *office-picture-kinds*)
                             t)))))

(defun office-saved-picture (part)
  "A link to the file the picture of PART, a part of the document being read to
write in, is saved as under *OFFICE-READ-MEDIA*, noted in *OFFICE-READ-PICTURES*;
NIL where pictures are not saved, the part is no picture (OFFICE-PICTURE-PART-P)
or its name may be no file's."
  (when (and *office-read-writing* *office-read-media* part
             (safe-part-name-p (tuatara.io:native-file-name part) :link t)
             (office-picture-part-p part))
    (format nil "[[file:~a]]" (import-picture-file part *office-read-media* (tuatara.io:native-file-name part)
                                                   *office-read-pictures*))))

(defun office-reading-part (name)
  "The part NAME of the document being read, as an XML tree, or NIL when it
has none; its elements and those of the parts read before it no more than
*XML-MOST-ELEMENTS* together. Its names are written with the prefixes the
reading gives their namespaces (XML-STANDARD-NAMES), whatever the file binds.
One that is not whole is read as far as it goes, and the note says so."
  (office-part-once #'office-reading-parts name
                    (lambda (name)
                      (let ((reading *office-reading*))
                        (multiple-value-bind (tree elements fault)
                            (xml-parse (office-reading-text name :keep nil)
                                       :most (- *xml-most-elements* (office-reading-elements reading)))
                          (unless (or fault (xml-root tree)) (setf fault "it holds no element"))
                          (when fault (push (cons (office-part-name name) fault) (office-reading-faults reading)))
                          (incf (office-reading-elements reading) elements)
                          (xml-standard-names tree (office-reading-namespaces reading)))))))

(defun office-entries-told-apart (entries)
  "The zip ENTRIES, each with a name of its own: a second one of a name is called
\(second) and that name, its :NAMED the name it has in the file, so that each is
read, and what is said of one is not taken for the other's. O(ENTRIES)."
  (let ((counts (make-hash-table :test 'equal)) (names (make-hash-table :test 'equal)))
    (dolist (entry entries) (setf (gethash (getf entry :name) names) t))
    (loop for entry in entries
          for name = (getf entry :name)
          collect (if (= 1 (incf (gethash name counts 0)))
                      entry
                      (let ((own (loop for own = (format nil "(~:r) ~a" (gethash name counts) name)
                                       while (gethash own names)
                                       do (incf (gethash name counts))
                                       finally (return own))))
                        (setf (gethash own names) t)
                        (list* :name own :named name entry))))))

(defun office-reading-of (path &key octets cancel (namespaces *ooxml-namespaces*) (make #'make-office-reading))
  "The OFFICE-READING of the document at PATH, a zip archive, from its OCTETS
when they are given; the file is read whole (TUATARA.IO:FILE-OCTETS, held to
*DOCX-LARGEST-FILE*) when they are not. CANCEL, a cons, stops the reading when
its car turns true; NAMESPACES, the prefixes its parts are read with; MAKE, what
makes the reading, of one kind of file when it keeps more. Signals ZIP-ERROR
for one that is no zip archive, or one locked."
  (let* ((octets (or octets (tuatara.io:file-octets path :limit *office-largest-file*)))
         (entries (office-entries-told-apart (zip-entries octets))))
    (funcall make :octets octets :entries entries :cancel cancel :namespaces namespaces
                  :by-name (office-entries-by entries #'identity)
                  :by-lower-name (office-entries-by entries #'string-downcase))))

(defun office-check-stop ()
  "End the reading of the office file being read, TUATARA.RUNTIME:JOB-STOPPED,
when it has been asked to stop."
  (when (car (office-reading-cancel *office-reading*)) (error 'tuatara.runtime:job-stopped))
  (tuatara.runtime:job-check-stop))

(defun office-spend (characters)
  "Take CHARACTERS from the room left for the note of the office file being
read, signalling OFFICE-NOTE-FULL when there is none left; and end the
reading there, TUATARA.RUNTIME:JOB-STOPPED, when it has been asked to stop."
  (office-check-stop)
  (when (minusp (decf (office-reading-room *office-reading*) characters))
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

(defun office-described (&rest words)
  "WORDS, what a file says a picture or a shape shows (its title, its
description), each a string or NIL, as one: each once, one after another; NIL
when they say nothing."
  (let ((said (remove-duplicates (remove-if #'blank-text-p (remove nil words)) :test #'equal :from-end t)))
    (and said (format nil "~{~a~^; ~}" said))))

(defun office-drawing-words (alt)
  "How the note tells of a shape that is no picture: [a drawing: ALT], the words
describing it left out when NIL."
  (format nil "[a drawing~@[: ~a~]]" (and alt (office-line alt))))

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

(defun office-main-tree (path usual root what)
  "The main part of the document being read (OFFICE-MAIN-PART, USUAL as
standard) as an XML tree whose root element is ROOT whatever its prefix
\(document, workbook, presentation); an error saying the file at PATH holds
no WHAT (a Word document) otherwise."
  (let ((tree (office-reading-part (office-main-part usual))))
    (if (and tree (equal (xml-local-name (xml-root tree)) root))
        tree
        (refuse "~a holds no ~a" (tuatara.io:native-file-name path) what))))

(defun office-entry (name)
  "The zip entry of the part NAME of the document being read: of that name,
else of that name in any case, as Word finds parts; NIL when it has none."
  (or (gethash name (office-reading-by-name *office-reading*))
      (gethash (string-downcase name) (office-reading-by-lower-name *office-reading*))))

(defun office-part-name (name)
  "The name the document being read has the part NAME under (word/header1.xml
for Word/Header1.xml), or NAME itself when it has no such part."
  (or (getf (office-entry name) :name) name))

(defun office-part-once (table name maker)
  "What MAKER, a function of a part's name, makes of the part NAME of the
document being read, made the first time it is asked for and kept in the TABLE of
the reading, one of its accessors (OFFICE-READING-PARTS), under the name the part
has there; NIL, nothing kept, when the document has no such part."
  (let ((entry (office-entry name)))
    (when entry
      (let ((name (getf entry :name)) (kept (funcall table *office-reading*)))
        (multiple-value-bind (value found) (gethash name kept)
          (if found value (setf (gethash name kept) (funcall maker name))))))))

(defun office-main-part (&optional (usual "word/document.xml"))
  "The name of the document's main part, the one its program shows: the one
its _rels/.rels names, USUAL as standard (word/document.xml for a Word
document, xl/workbook.xml for an Excel workbook, ppt/presentation.xml for a
PowerPoint presentation)."
  (or (gethash :main (office-reading-parts *office-reading*))
      (setf (gethash :main (office-reading-parts *office-reading*))
            (or (let ((rels (office-reading-part "_rels/.rels")))
                  (loop for rel in (and rels (xml-find-all rels "Relationship"))
                        when (uiop:string-suffix-p (or (xml-attribute rel "Type") "") "/officeDocument")
                        return (let ((target (string-left-trim "/" (or (xml-attribute rel "Target") ""))))
                                 (and (office-entry target) (getf (office-entry target) :name)))))
                usual))))

(defparameter *office-longest-target* 4096
  "The most characters a relation's target in an Office file may have and
still lead to a part of it.")

(defun office-target-part (part target)
  "The name of the part TARGET, a relation's target written in PART, stands
for: from the archive's top when it begins with /, else from PART's directory,
each .. going a directory up (never above the top). A TARGET longer than
*OFFICE-LONGEST-TARGET* characters stands for no part: the empty name."
  (if (> (length target) *office-longest-target*)
      ""
      (let ((pieces (if (and (plusp (length target)) (char= (char target 0) #\/))
                        '()
                        (reverse (butlast (uiop:split-string part :separator '(#\/)))))))
        (dolist (piece (uiop:split-string target :separator '(#\/)))
          (cond ((member piece '("" ".") :test #'string=))
                ((string= piece "..") (pop pieces))
                (t (push piece pieces))))
        (format nil "~{~a~^/~}" (nreverse pieces)))))

(defun office-part-relations (part)
  "The relations of PART of the document being read, each a plist (:ID :TARGET
:TYPE :OUTSIDE), TARGET the name of the part it leads to (OFFICE-TARGET-PART), as
the document has it (OFFICE-PART-NAME), or for one leading outside the document
\(OUTSIDE true) the address as written."
  (office-part-once #'office-reading-relations (office-relations-part part)
                    (lambda (name)
                      (loop for rel in (xml-find-all (office-reading-part name) "Relationship")
                            for outside = (equal (xml-attribute rel "TargetMode") "External")
                            collect (list :id (xml-attribute rel "Id")
                                          :type (or (xml-attribute rel "Type") "")
                                          :outside outside
                                          :target (let ((target (or (xml-attribute rel "Target") "")))
                                                    (if outside
                                                        target
                                                        (office-part-name (office-target-part part target)))))))))

(defun office-relation-with-id (relations id)
  "The relation among RELATIONS (OFFICE-PART-RELATIONS) whose id is ID, the
first with it, or NIL; found at once however many relations there are, each
list's relations taken by id the first time it is looked in."
  (when (and id relations)
    (let ((by-list (office-reading-relation-ids *office-reading*)))
      (values (gethash id (or (gethash relations by-list)
                              (setf (gethash relations by-list)
                                    (let ((by-id (make-hash-table :test 'equal)))
                                      (dolist (relation (reverse relations) by-id)
                                        (setf (gethash (getf relation :id) by-id) relation))))))))))

(defun office-relation-target (relations id)
  "The part of the document the relation ID among RELATIONS leads to, or NIL
for none or one leading outside the document."
  (let ((relation (office-relation-with-id relations id)))
    (and relation (not (getf relation :outside)) (getf relation :target))))

(defun office-relation-address (relations id)
  "The address outside the document, a web address or a path, the relation ID
among RELATIONS leads to, or NIL for none or one leading to a part of the
document."
  (let ((relation (office-relation-with-id relations id)))
    (and relation (getf relation :outside) (getf relation :target))))

(defun office-related-all (relations &rest kinds)
  "The relations among RELATIONS (OFFICE-PART-RELATIONS) to parts of the
document whose types end in one of KINDS (/comments, /notesSlide), in order."
  (remove-if-not (lambda (r)
                   (and (not (getf r :outside))
                        (some (lambda (kind) (uiop:string-suffix-p (getf r :type) kind)) kinds)))
                 relations))

(defun office-related (relations kind)
  "The first relation among RELATIONS (OFFICE-PART-RELATIONS) of the KIND that
ends its type (/sharedStrings, /notesSlide), to a part of the document, or
NIL."
  (first (office-related-all relations kind)))

(defun office-related-part (kind usual)
  "The name of the part of the Word document being read that the first
relation of its main part of the KIND that ends its type (/styles,
/comments) leads to, as Word finds the part whatever it is called; USUAL
\(word/styles.xml) when the main part has no such relation. Worked out once
for each KIND."
  (let ((key (list :related kind)) (parts (office-reading-parts *office-reading*)))
    (or (gethash key parts)
        (setf (gethash key parts)
              (let ((related (office-related (office-part-relations (office-main-part)) kind)))
                (if related (getf related :target) usual))))))

(defun office-relations-part (part)
  "The name of the part holding the relations of PART: word/_rels/document.xml.rels for word/document.xml."
  (let ((slash (position #\/ part :from-end t)))
    (format nil "~a_rels/~a.rels" (if slash (subseq part 0 (1+ slash)) "") (if slash (subseq part (1+ slash)) part))))

(defun office-reading-octets-of (name)
  "The octets of the part NAME of the document being read, unpacked, or NIL
when it has none; an error when they would take the document's parts past
*OFFICE-LARGEST-UNPACKED* together, each part counted once however often it is
read."
  (let ((entry (office-entry name)) (reading *office-reading*))
    (when entry
      (unless (gethash (getf entry :name) (office-reading-unpacked-names reading))
        (setf (gethash (getf entry :name) (office-reading-unpacked-names reading)) t)
        (when (> (incf (office-reading-unpacked reading) (getf entry :size)) *office-largest-unpacked*)
          (refuse "The document's parts unpacked take more than ~:d octets together" *office-largest-unpacked*)))
      (zip-entry-octets (office-reading-octets reading) entry))))

(defun office-xml-encoding (octets)
  "The encoding OCTETS, the beginning of an XML part or all of it, are in when it
is not UTF-8, as the name of a charset: what their byte-order mark says, else
their first two characters (<? or an element) in UTF-16, else the encoding the
part declares, where it is one known here; NIL for UTF-8."
  (flet ((begins (&rest first) (and (>= (length octets) (length first)) (every #'eql first octets))))
    (cond ((or (begins 0 0 #xFE #xFF) (begins 0 0 0 #x3C)) "utf-32be")
          ((or (begins #xFF #xFE 0 0) (begins #x3C 0 0 0)) "utf-32le")
          ((or (begins #xFE #xFF) (begins 0 #x3C)) "utf-16be")
          ((or (begins #xFF #xFE) (begins #x3C 0)) "utf-16le")
          ((begins #xEF #xBB #xBF) nil)
          (t (cl-ppcre:register-groups-bind (declared)
                 ("\\A\\s*<\\?xml\\s[^>]*?encoding\\s*=\\s*[\"']([^\"']*)"
                  (tuatara.text:octets-latin-1 octets :end (min 256 (length octets))))
               ;; one of two or four octets a character would have been seen above
               (and (tuatara.text:charset-encoding declared)
                    (not (cl-ppcre:scan "(?i)utf|ucs|ascii" declared))
                    declared))))))

(defun office-xml-text (octets)
  "OCTETS, those of a part of an office file, as text, read in the encoding they
are in (OFFICE-XML-ENCODING); what is none of it as ? in UTF-8. Every part read as
text is read here."
  (let ((encoding (office-xml-encoding octets)))
    (string-left-trim '(#\ZERO_WIDTH_NO-BREAK_SPACE) ; a byte-order mark
                      (if encoding
                          (tuatara.text:charset-text octets encoding)
                          (tuatara.text:lenient-string octets)))))

(defun office-part-xml-p (name)
  "True when the part NAME of the document being read begins as XML does, by its
first octets, the rest not unpacked: whatever it is called and said to be. One that
cannot be unpacked counts as one, so that it is told of."
  (let ((entry (office-entry name)))
    (when entry
      (destructuring-bind (&key data packed method &allow-other-keys) entry
        (handler-case
            (let* ((octets (office-reading-octets *office-reading*)) (end (min (length octets) (+ data packed)))
                   (head (if (eql method 0)
                             (subseq octets (min data end) (min end (+ data 1024)))
                             (tuatara.io:inflate octets :start (min data end) :end end
                                                        :limit 1024 :size 1024 :prefix t))))
              (cl-ppcre:scan "\\A\\s*<" (office-xml-text head)))
          (tuatara.io:zip-error () t))))))

(defun office-reading-text (name &key (keep t))
  "The part NAME of the document being read as text (OFFICE-XML-TEXT),
or NIL; an error when it is larger than *OFFICE-LARGEST-XML*. With KEEP, as
standard, the text is kept, and a part is unpacked once however often its text
is asked for."
  (let ((entry (office-entry name)))
    (when entry
      (when (> (getf entry :size) *office-largest-xml*)
        (refuse "The document's part ~a takes ~:d octets unpacked, more than ~:d" name (getf entry :size)
                *office-largest-xml*))
      (flet ((text (name) (office-xml-text (office-reading-octets-of name))))
        (cond (keep (office-part-once #'office-reading-texts name #'text))
              ((gethash (getf entry :name) (office-reading-texts *office-reading*)))
              (t (text name)))))))

(defun office-marked-text (text look &optional before after)
  "TEXT with Org's markup for LOOK around it, when it has letters at its ends,
the blanks and line breaks (\\\\ at a line's end) there outside the marks; hidden
text as [hidden: TEXT]. BEFORE and AFTER, the characters written next
to it (or NIL), keep a mark off an end that touches a letter or digit there,
where Org would not read one."
  (let ((start 0) (end (length text)))
    (loop while (< start end)
          do (cond ((blank-char-p (char text start)) (incf start))
                   ((string-at-p (format nil "\\\\~%") text start end) (incf start 3))
                   (t (return))))
    (loop while (< start end)
          do (cond ((and (<= (+ start 3) end) (string-at-p (format nil "\\\\~%") text (- end 3))) (decf end 3))
                   ((blank-char-p (char text (1- end))) (decf end))
                   (t (return))))
    (if (= start end)
        text
        (let ((lead (subseq text 0 start)) (tail (subseq text end)) (inner (subseq text start end)))
          (when (member :hidden look)
            (if *office-read-writing*
                (return-from office-marked-text (if (and (plusp (length lead)) (plusp (length tail))) " " ""))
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

(defmacro with-words-of-look ((look) &body body)
  "Run BODY, which gives the words of a run of LOOK, with the words before it
(*ORG-WORDS-BEFORE*) afterwards as they were when OFFICE-MARKED-TEXT leaves out
the run, so that the pieces on both sides of it are seen as next to each other."
  (let ((before (gensym "BEFORE")))
    `(let ((,before (first *org-words-before*)))
       (prog1 (progn ,@body)
         (when (and ,before *office-read-writing* (member :hidden ,look))
           (setf (first *org-words-before*) ,before))))))

(define-record (marked-runs (:constructor make-marked-runs (out)) (:copier nil))
  "Text being written to OUT as runs of one look each: neighbouring runs of the
same look are marked as one (MARKED-RUN, MARKED-RUNS-END)."
  (out nil :read-only t :documentation "The stream a MARKED-RUNS writes its marked text to.")
  (look nil :documentation "The look shared by the runs gathered in a MARKED-RUNS, as a list of marks.")
  (text '() :documentation "The pieces of text gathered in a MARKED-RUNS, last first.")
  (before nil :documentation "The last character a MARKED-RUNS wrote, or NIL at the start of a paragraph."))

(defun marked-runs-end (runs &optional next)
  "Write the run RUNS holds (OFFICE-MARKED-TEXT), NEXT the text coming after it, if known.
Call it before anything else is written to the stream of RUNS, and at the end."
  (when (marked-runs-text runs)
    (let ((text (with-output-to-string (s) (dolist (piece (reverse (marked-runs-text runs))) (write-string piece s)))))
      (write-string (office-marked-text text (marked-runs-look runs) (marked-runs-before runs)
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

(defun xml-flag-p (node name)
  "True when the attribute NAME of the element NODE is 1, true or on."
  (and (member (xml-attribute node name) '("1" "true" "on") :test #'equal) t))

(defun office-part-words (target)
  "The words of the chart or diagram part TARGET of the file being read (a
diagram's text, a chart's titles, series names and labels), each paragraph
once, in order, as two values: at most *OFFICE-MOST-LISTED* of them, and how
many more there are. Each part is walked once in a reading, however many
drawings name it, and the walk stops when the reading is asked to."
  (flet ((words (name)
           (let ((seen (make-hash-table :test 'equal))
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
               (walk (office-reading-part name) nil))
             (cons (nreverse words) more))))
    (destructuring-bind (&optional words . more) (office-part-once #'office-reading-graphic-words target #'words)
      (values words (or more 0)))))

(defun office-graphic-data (frame)
  "The a:graphicData of FRAME, a drawing of a Word document or a slide, what it shows;
NIL for none. One of a drawing within it is not looked for."
  (loop for child in (xml-children frame)
        thereis (first (xml-outermost child '("a:graphicData") :except '("p:graphicFrame" "w:drawing")))))

(defun office-graphic-words (frame relations)
  "What FRAME, a drawing of a Word document or a slide, shows from another
part when it is a chart or a SmartArt diagram, as three values: :CHART or
:DIAGRAM, then the words of the part it names by one of RELATIONS and how
many more it has, as OFFICE-PART-WORDS gives them; NIL when it is neither."
  (let* ((data (office-graphic-data frame))
         (uri (or (and data (xml-attribute data "uri")) ""))
         (kind (cond ((uiop:string-suffix-p uri "/chart") :chart) ((uiop:string-suffix-p uri "/diagram") :diagram))))
    (when kind
      (let ((target (office-relation-target
                     relations (if (eq kind :chart)
                                   (xml-attribute (first (xml-find-all data "c:chart")) "r:id")
                                   (xml-attribute (first (xml-find-all data "dgm:relIds")) "r:dm")))))
        (multiple-value-bind (words more) (if target (office-part-words target) (values '() 0))
          (values kind words more))))))

(defun xml-number (element attribute)
  "ELEMENT's ATTRIBUTE as an integer, or NIL."
  (and element (foreign-whole-number (xml-attribute element attribute))))

(defun metadata-line (text)
  "TEXT, words of a file (its name, a value in it), as a line of a note shows
them: each character that hides, or turns text round, as its code
\(ESCAPE-CONTROLS), and none read as markup (ORG-SAFE-LINE). All words of a file
go into the notes on it through here."
  (org-safe-line (escape-controls text)))

(defun metadata-value (text)
  "TEXT, a value a file holds, as the note shows it: its first
*METADATA-VALUE-MOST* characters, on one line, each that hides or turns text
round shown as its code and kept from being read as markup (METADATA-LINE), and
how many characters it has when they are more. It is cut first, so that a long
value is never escaped whole and the cut never falls within what keeps a
character from markup."
  (let ((text (string-trim '(#\Space #\Tab #\Nul) (or text "")))
        (most *metadata-value-most*))
    (flet ((shown (text)
             ;; line ends become a space, which is how a value of several lines is shown
             (metadata-line (if (find-if (lambda (c) (member c '(#\Return #\Newline #\Tab))) text)
                                (cl-ppcre:regex-replace-all "[\\r\\n\\t]+" text " ")
                                text))))
      (if (> (length text) most)
          (format nil "~a... (~:d characters)" (shown (subseq text 0 most)) (length text))
          (shown text)))))

(defun metadata-lines (fields out)
  "Write to OUT a line - LABEL :: VALUE for each of FIELDS, each (LABEL .
VALUE), both as METADATA-VALUE shows them; those with no value left out.
Two colons or more in a label, which a file names itself, are written as
one, so that the line's first :: always ends its label, for Org and for a
program reading the note."
  (loop for (label . value) in fields
        when (plusp (length value))
        do (format out "- ~a :: ~a~%" (org-safe-term (metadata-value label) :escaped t) (metadata-value value))))

(defun office-parts-of-one-name ()
  "What the note says of the parts of the file being read whose names another part
has too, in any case: each name with those its parts are called by here."
  (let ((by-name (make-hash-table :test 'equal)))
    (dolist (entry (office-reading-entries *office-reading*))
      (unless (uiop:string-suffix-p (getf entry :name) "/") ; a directory's
        (push (getf entry :name) (gethash (string-downcase (or (getf entry :named) (getf entry :name))) by-name))))
    (loop for names being the hash-values of by-name
          when (rest names) collect (format nil "~{~a~^ and ~}" (reverse names)))))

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
                                                             (octets-words (length (office-reading-octets
                                                                                    *office-reading*)))))
                                        fields)
                                  h)
                  (when more (write-string more h)))))
      (office-room-for (length head))
      (write-string head s))
    (let ((twins (office-parts-of-one-name)))
      (when twins
        (format s "- Parts of one name :: ~{~a~^, ~} (which of them a program shows is not certain)~%"
                (mapcar #'metadata-line (office-listed twins)))))
    (when macros
      (format s "- Macros :: yes (~{~a~^, ~}), never run~%" (mapcar #'metadata-line (office-listed macros))))
    (flet ((names (label names after)
             (when names
               (format s "- ~a :: ~{~a~^, ~} ~a~%" label (mapcar #'metadata-line (office-listed names)) after))))
      (names "Macros run on events" events "(never run)")
      (names "Embedded files" embedded "(not opened)")
      (names "Links outside it" outside "(none followed)")
      (names "Fields that fetch or run" reaching "(none run)"))
    (when (plusp comments) (format s "- Comments :: ~d~%" comments))
    (terpri s)))

(define-record (office-output (:constructor make-office-output (text)))
  "What a pass over a document's XML has written so far."
  (text "" :type (simple-array character (*))
           :documentation "What a pass over a document's XML has written, with room after it.")
  (fill 0 :type fixnum :documentation "How many characters of its text a pass over a document's XML has written."))

(defun office-put (output string start end)
  "Write STRING from START below END at the end of OUTPUT, an OFFICE-OUTPUT."
  (let* ((fill (office-output-fill output)) (needed (+ fill (- end start))))
    (when (> needed (length (office-output-text output)))
      (setf (office-output-text output)
            (replace (make-string (* 2 needed)) (office-output-text output) :end2 fill)))
    (replace (office-output-text output) string :start1 fill :start2 start :end2 end)
    (setf (office-output-fill output) needed)))

(defun office-output-from (output start)
  "What OUTPUT, an OFFICE-OUTPUT, holds from START on."
  (subseq (office-output-text output) start (office-output-fill output)))

(defun office-pages-words (pages words)
  "How a note says how many PAGES and WORDS a document says it has, each as it
writes them, or NIL: 2 pages, 40 words; NIL for neither."
  (and (or pages words) (format nil "~@[~a pages~]~:[~;, ~]~@[~a words~]" pages (and pages words) words)))

(defun office-change-author (author)
  "AUTHOR, whom a document names as who made a tracked change, or what the note says where it names nobody."
  (if (or (null author) (string= "" (string-trim *blank-characters* author))) "an unnamed author" author))

(defun office-changes-by (changes)
  "Who made CHANGES, as OFFICE-CHANGES-SECTION takes them, and how many each: 3 by Ann."
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (change changes) (incf (gethash (office-change-author (second change)) counts 0)))
    (loop for author in (office-listed (sort (alexandria:hash-table-keys counts) #'string<))
          collect (format nil "~@[~d by ~]~a" (gethash author counts) (office-line author)))))

(defun office-changed-text (text)
  "TEXT, what a tracked change put in or took out, as the list of changes shows
it: a page break (#\\Page) in it is the end of a paragraph; where it is blanks
alone each is said ([tab], [3 spaces]); NIL where there is none."
  (cond ((string= text "") nil)
        ((string/= "" (string-trim *blank-characters* text))
         (string-trim *blank-characters* (substitute #\Space #\Page text)))
        (t (format nil "~{~a~^ ~}"
                   (loop with start = 0
                         while (< start (length text))
                         collect (let* ((char (char text start))
                                        (end (or (position char text :start start :test #'char/=) (length text)))
                                        (count (- end start))
                                        (one (case char
                                               (#\Tab "tab") (#\Newline "line break") (#\Page "end of a paragraph")
                                               (t "space"))))
                                   (setf start end)
                                   (cond ((= count 1) (format nil "[~a]" one))
                                         ((char= char #\Page) (format nil "[~d ends of paragraphs]" count))
                                         (t (format nil "[~d ~as]" count one)))))))))

(defun office-change-words (change)
  "What the note says of CHANGE, as OFFICE-CHANGES-SECTION takes them, as a term
and its words; that it has no author or no time said."
  (destructuring-bind (kind author date words &optional within) change
    (format nil "~a by ~a, ~a~@[, ~a~] :: ~a"
            (cond ((eq kind :inserted) "Inserted") ((eq kind :deleted) "Deleted")
                  ((stringp kind) (office-term kind)) (t "Formatting changed"))
            (office-term (office-change-author author))
            (if (or (null date) (string= date "")) "no time given" (office-term date))
            (and within (string/= within "") (office-term within))
            (office-line words))))

(defun office-changes-section (changes)
  "The section listing CHANGES, the tracked changes of a document, each (KIND
AUTHOR DATE WORDS WITHIN), KIND :INSERTED, :DELETED, words that say it, or another
for formatting changed, WITHIN where it stands or none; an empty string when there
are none. At most *OFFICE-MOST-LISTED* are listed, the rest counted, with who made
how many of all, each value as long as a value is shown (OFFICE-VALUE), the
section cut where the note is full."
  (if (null changes)
      ""
      (office-written-text
       (lambda (s)
         (format s "* Tracked changes~%")
         (office-write-lines s changes (lambda (change) (format nil "- ~a~%" (office-change-words change))))
         (when (> (length changes) *office-most-listed*)
           (format s "- All of them :: ~{~a~^, ~}~%" (office-changes-by changes)))
         (terpri s)))))

(defun office-note (path &rest sections)
  "The note read from the office file at PATH: its name as the title, what is
wrong with the parts of it that are not whole XML, read as far as they go, then
SECTIONS, strings, one after the other."
  (let ((faults (reverse (office-reading-faults *office-reading*))))
    (apply #'concatenate 'string (format nil "#+title: ~a~%~%" (metadata-line (tuatara.io:native-file-name path)))
           (if faults
               (format nil "* Damaged~%Words may be missing below: these parts of the file are not whole.~%~
                            ~{- ~a~%~}~@[- And ~:d more~%~]~%"
                       (loop for (name . fault) in faults
                             repeat *office-most-listed*
                             collect (format nil "~a :: ~a" (org-safe-term (metadata-value name) :escaped t)
                                             (metadata-value fault)))
                       (let ((more (- (length faults) *office-most-listed*))) (and (plusp more) more)))
               "")
           sections)))

(defun office-text-section (text)
  "The section holding TEXT, a document's own text read as a note, its headings put below the section's."
  (concatenate 'string (format nil "* The text~%~%") (org-shift-levels text 1)))

(defun office-other-facts (holder told)
  "What a file says of itself in HOLDER, the element that holds its facts, or
NIL, besides the elements called one of TOLD, each (LABEL . VALUE) for
METADATA-LINES: Category, Language, whatever it names; at most
*OFFICE-MOST-LISTED* of them, the rest counted."
  (let* ((others (remove-if (lambda (child) (or (null (xml-name child)) (member (xml-name child) told :test #'string=)))
                            (and holder (xml-children holder))))
         (more (- (length others) *office-most-listed*)))
    (append (loop for child in others
                  repeat *office-most-listed*
                  collect (cons (string-capitalize (substitute #\Space #\- (cl-ppcre:regex-replace-all
                                                                            "(?<=[a-z])(?=[A-Z])" (xml-local-name child) " "))
                                                   :end 1)
                                (string-trim " " (xml-all-text child))))
            (and (plusp more) (list (cons "More facts" (format nil "~:d (*office-most-listed*)" more)))))))

(defun office-package-about (path &key what program usual more events outside reaching (comments 0))
  "The first section of the note (OFFICE-ABOUT-SECTION): what the file at PATH
is, WHAT in words (a document, a workbook, a presentation), made for PROGRAM
\(Word, Excel, PowerPoint), whose main part is USUAL as standard; what the file
says of itself, then MORE (lines of the note, or NIL), then whether it holds
macros, the names of the macros EVENTS start, embedded files, links outside it
\(OFFICE-PACKAGE-HOLDINGS), those of OUTSIDE too, the fields REACHING outside it
and how many COMMENTS it has."
  (let ((core (office-reading-part "docProps/core.xml"))
        (app (office-reading-part "docProps/app.xml")))
    (multiple-value-bind (macros embedded links) (office-package-holdings (office-main-part usual))
      (flet ((core (name) (xml-first-text core name))
             (app (name) (xml-first-text app name)))
        (office-about-section
         what path
         (append
          (list (cons "Title" (core "dc:title")) (cons "Subject" (core "dc:subject"))
                (cons "Made by" (core "dc:creator")) (cons "Last changed by" (core "cp:lastModifiedBy"))
                (cons "Made" (core "dcterms:created")) (cons "Last changed" (core "dcterms:modified"))
                (cons "Printed" (core "cp:lastPrinted")) (cons "Revision" (core "cp:revision"))
                (cons "Keywords" (core "cp:keywords")) (cons "Description" (core "dc:description"))
                (cons "Company" (app "Company")) (cons "Manager" (app "Manager"))
                (cons "Program" (app "Application")) (cons "Template" (app "Template"))
                (cons "Base of its links" (app "HyperlinkBase"))
                (cons "Editing time" (let ((m (app "TotalTime"))) (and m (format nil "~a minutes" m))))
                (cons "Pages, words"
                      (let ((p (app "Pages")) (w (app "Words")))
                        (office-pages-words p w)))
                (cons "Slides" (let ((n (app "Slides")) (hidden (app "HiddenSlides")) (notes (app "Notes")))
                                 (and n (format nil "~a~@[, ~a hidden~]~@[, ~a with notes~]" n
                                                (and (not (equal hidden "0")) hidden)
                                                (and (not (equal notes "0")) notes))))))
          (office-other-facts (and core (xml-root core))
                              '("dc:title" "dc:subject" "dc:creator" "cp:lastModifiedBy" "dcterms:created"
                                "dcterms:modified" "cp:lastPrinted" "cp:revision" "cp:keywords" "dc:description")))
         :more (with-output-to-string (s)
                 ;; the part its program shows is elsewhere than usual: said, and what is under the usual name too
                 (let ((main (office-main-part usual)))
                   (unless (string= main usual)
                     (format s "- Main part :: ~a, as _rels/.rels says (what ~a shows)~:[~;; it also holds ~a, which ~
~a does not show~]~%"
                             (org-safe-line main) program (office-entry usual) usual program)))
                 (when more (write-string more s)))
         :macros macros
         :events events
         :embedded embedded
         :outside (append links outside)
         :reaching reaching
         :comments comments)))))

(defun office-listed (names)
  "NAMES, strings, as a list a note shows: sorted, each once and no longer
than *OFFICE-VALUE-LENGTH-LIMIT* characters, at most *OFFICE-MOST-LISTED* of
them, then how many more there are (and 12 more). While an office file is read
each is taken from the room left for the note (OFFICE-SPEND), the list ending
where the note is full."
  (let* ((seen (make-hash-table :test 'equal))
         (keys (sort (loop for name in names
                           unless (gethash name seen) collect (setf (gethash name seen) name))
                     #'string<))
         (shown (loop for key in keys
                      for n below *office-most-listed*
                      for text = (tuatara.display:shorten-string key *office-value-length-limit*)
                      while (or (null *office-reading*) (office-room-for (length text)))
                      collect text))
         (more (- (length keys) (length shown))))
    (if (plusp more)
        (append shown (list (format nil "and ~:d more" more)))
        shown)))

(defun office-connections-line (connections)
  "The line of a note's first section saying a file's data CONNECTIONS, names
as OFFICE-LISTED gives them, none made; the empty string for none."
  (if connections
      (format nil "- Data connections :: ~{~a~^, ~} (none made)~%" (mapcar #'metadata-line (office-listed connections)))
      ""))

(defparameter *office-embedding-relations* '("/oleobject" "/package" "/control" "/activexcontrolbinary" "/afchunk")
  "How the type of a relation of an Office file ends, in small letters, when
the part it leads to is embedded in it: an OLE object, a package (a document
within the document), an ActiveX control, a chunk of another document Word
takes into its text.")

(defun office-package-holdings (main)
  "What the document being read holds that its program may run, open or
fetch, as three lists, none of them run, opened or followed: the parts that
are macros, those embedded in it, and the addresses outside it its relations
lead to. A part is found by the type of each relation leading to it (as its
program finds it, whatever it is called), by the type [Content_Types].xml
gives it, by itself or by its ending, and by its name, in any case. MAIN, the
main part's name, is among the macros, said so, when its type says it holds
macros and no part of macros is found."
  (let ((macros '()) (embedded '()) (outside '()))
    (flet ((kind-of (text)
             (let ((lower (string-downcase text)))
               (cond ((or (search "vba" lower) (search "macrosheet" lower)) :macro)
                     ((or (some (lambda (end) (uiop:string-suffix-p lower end)) *office-embedding-relations*)
                          (search "oleobject" lower) (search "activex" lower))
                      :embedded)))))
      (dolist (entry (office-reading-entries *office-reading*))
        (multiple-value-bind (rels pieces)
            (cl-ppcre:scan-to-strings "(?i)^(.*?)_rels/([^/]*)\\.rels$" (getf entry :name))
          (if rels
              (let ((part (concatenate 'string (aref pieces 0) (aref pieces 1)))
                    (tree (office-reading-part (getf entry :name))))
                (dolist (rel (and tree (xml-find-all tree "Relationship")))
                  (let ((target (or (xml-attribute rel "Target") "")))
                    (if (equal (xml-attribute rel "TargetMode") "External")
                        (push target outside)
                        (case (kind-of (or (xml-attribute rel "Type") ""))
                          (:macro (push (office-part-name (office-target-part part target)) macros))
                          (:embedded (push (office-part-name (office-target-part part target)) embedded)))))))
              (let* ((name (getf entry :name)) (lower (string-downcase name)))
                (cond ((or (search "vbaproject" lower) (search "vbadata" lower) (search "/macrosheets/" lower))
                       (push name macros))
                      ((or (search "/embeddings/" lower) (search "/activex/" lower))
                       (push name embedded)))))))
      (let ((types (office-reading-part "[Content_Types].xml")) (enabled nil)
            (typed (make-hash-table :test 'equalp)) (endings (make-hash-table :test 'equalp)))
        (dolist (override (and types (xml-find-all types "Override")))
          (let ((part (string-left-trim "/" (or (xml-attribute override "PartName") "")))
                (type (or (xml-attribute override "ContentType") "")))
            (setf (gethash part typed) t)
            (case (kind-of type)
              (:macro (push part macros))
              (:embedded (push part embedded)))
            (when (and (string-equal part main) (search "macroenabled" (string-downcase type)))
              (setf enabled t))))
        ;; the type of an ending is that of each part with it that has none of its own
        (dolist (default (and types (xml-find-all types "Default")))
          (let ((kind (kind-of (or (xml-attribute default "ContentType") ""))))
            (when kind (setf (gethash (or (xml-attribute default "Extension") "") endings) kind))))
        (when (plusp (hash-table-count endings))
          (dolist (entry (office-reading-entries *office-reading*))
            (let* ((name (getf entry :name)) (dot (position #\. name :from-end t)))
              (unless (or (null dot) (gethash name typed))
                (case (gethash (subseq name (1+ dot)) endings)
                  (:macro (push name macros))
                  (:embedded (push name embedded)))))))
        (when (and enabled (null macros))
          (push (format nil "~a: its type says it holds macros" main) macros))))
    (values macros embedded outside)))

(defun own-office-template (named directory find)
  "The parts of the half of the template NAMED a note in DIRECTORY has, as
TEMPLATE-READ-DIRECTORY gives them, FIND the function of both that finds its directory;
NIL when it has none. Read once for one document (ORG-READ-ONCE)."
  (and named
       (org-read-once (list find named directory)
                      (lambda ()
                        (let ((half (funcall find named directory)))
                          (and half (template-read-directory half)))))))

(defun template-read-directory (directory)
  "Every file under DIRECTORY, a half of a template unpacked, as (NAME .
OCTETS), NAME its path from DIRECTORY with /, sorted; backups left out (FILES-UNDER). A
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
