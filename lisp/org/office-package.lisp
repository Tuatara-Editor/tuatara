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
\(*OOXML-NAMESPACES* unless given, XML-STANDARD-NAMES). The PARTS read so far by
name, as XML trees, and their TEXTS; the RELATIONS of each part read so far
\(OFFICE-PART-RELATIONS), and RELATION-IDS, each list of them by id.
GRAPHIC-WORDS, the words of its charts and diagrams by part. UNPACKED, the
octets of its parts unpacked so far, each counted once (the names in
UNPACKED-NAMES), held to *OFFICE-LARGEST-UNPACKED*. ELEMENTS, the XML elements
of its parts read so far, held to *XML-MOST-ELEMENTS*. ROOM, the characters its
note may still take (*OFFICE-NOTE-SIZE-LIMIT*). CANCEL, a cons whose car turns
true to stop the reading, or NIL."
  (octets nil :documentation "The octets of the file OFFICE-READING reads.")
  (entries nil :documentation "The zip entries of OFFICE-READING.")
  (cancel nil :documentation "A cons whose car turns true to stop the reading of OFFICE-READING, or NIL.")
  (namespaces *ooxml-namespaces*
              :documentation "The prefixes the parts of OFFICE-READING are read with, by namespace
\(XML-STANDARD-NAMES).")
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
            :documentation "Whether each part of OFFICE-READING asked about is a picture, by name (OFFICE-PICTURE-PART-P)."))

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
linked are gathered in *OFFICE-READ-PICTURES*, each (TARGET . FILE).")

(defvar *office-read-pictures* '()
  "The pictures an office document read to write in links to, each (TARGET . FILE).")

(defun office-picture-part-p (name)
  "True when the part NAME of the document being read is a picture a template or
a note may keep, a PNG, JPEG, GIF, BMP, TIFF or WebP by its octets, whatever its
name says: LibreOffice goes by them too, and hands PostScript to a program."
  (let ((known (office-reading-pictures *office-reading*)))
    (multiple-value-bind (picture found) (gethash name known)
      (if found
          picture
          (setf (gethash name known)
                (let ((octets (office-reading-octets-of name)))
                  (and octets
                       (member (nth-value 1 (tuatara.io:octets-kind (subseq octets 0 (min 65536 (length octets)))))
                               '(:png :jpeg :gif :bmp :tiff :webp))
                       t)))))))

(defun office-saved-picture (part)
  "A link to the file the picture of PART, a part of the document being read to
write in, is saved as under *OFFICE-READ-MEDIA*, noted in *OFFICE-READ-PICTURES*;
NIL where pictures are not saved, the part is no picture (OFFICE-PICTURE-PART-P)
or its name may be no file's."
  (when (and *office-read-writing* *office-read-media* part
             (safe-part-name-p (tuatara.io:native-file-name part) :link t)
             (office-picture-part-p part))
    (let ((file (import-picture-file part *office-read-media* (tuatara.io:native-file-name part)
                                     *office-read-pictures*)))
      (pushnew (cons part file) *office-read-pictures* :test #'equal)
      (format nil "[[file:~a]]" file))))

(defun office-reading-part (name)
  "The part NAME of the document being read, as an XML tree, or NIL when it
has none; its elements and those of the parts read before it no more than
*XML-MOST-ELEMENTS* together. Its names are written with the prefixes the
reading gives their namespaces (XML-STANDARD-NAMES), whatever the file binds."
  (let ((reading *office-reading*))
    (multiple-value-bind (tree found) (gethash name (office-reading-parts reading))
      (if found
          tree
          (setf (gethash name (office-reading-parts reading))
                (let ((text (office-reading-text name :keep nil)))
                  (and text
                       (multiple-value-bind (tree elements)
                           (xml-parse text :most (- *xml-most-elements* (office-reading-elements reading)))
                         (incf (office-reading-elements reading) elements)
                         (xml-standard-names tree (office-reading-namespaces reading))))))))))

(defun office-reading-of (path &key octets cancel (namespaces *ooxml-namespaces*) (make #'make-office-reading))
  "The OFFICE-READING of the document at PATH, a zip archive, from its OCTETS
when they are given; the file is read whole (TUATARA.IO:FILE-OCTETS, held to
*DOCX-LARGEST-FILE*) when they are not. CANCEL, a cons, stops the reading when
its car turns true; NAMESPACES, the prefixes its parts are read with; MAKE, what
makes the reading, of one kind of file when it keeps more. Signals ZIP-ERROR
for one that is no zip archive, or one locked."
  (let* ((octets (or octets (tuatara.io:file-octets path :limit *docx-largest-file*)))
         (entries (zip-entries octets)))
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
:TYPE :OUTSIDE), TARGET the name of the part it leads to (OFFICE-TARGET-PART),
or for one leading outside the document (OUTSIDE true) the address as written."
  (let ((known (office-reading-relations *office-reading*)))
    (multiple-value-bind (relations found) (gethash part known)
      (if found
          relations
          (setf (gethash part known)
                (let ((rels (office-reading-part (office-relations-part part))))
                  (loop for rel in (and rels (xml-find-all rels "Relationship"))
                        for outside = (equal (xml-attribute rel "TargetMode") "External")
                        collect (list :id (xml-attribute rel "Id")
                                      :type (or (xml-attribute rel "Type") "")
                                      :outside outside
                                      :target (let ((target (or (xml-attribute rel "Target") "")))
                                                (if outside target (office-target-part part target)))))))))))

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

(defun office-reading-text (name &key (keep t))
  "The part NAME of the document being read as text (UTF-8, what is not as ?),
or NIL; an error when it is larger than *OFFICE-LARGEST-XML*. With KEEP, as
standard, the text is kept, and a part is unpacked once however often its text
is asked for."
  (let ((entry (office-entry name)) (texts (office-reading-texts *office-reading*)))
    (when (and entry (> (getf entry :size) *office-largest-xml*))
      (refuse "The document's part ~a takes ~:d octets unpacked, more than ~:d" name (getf entry :size)
              *office-largest-xml*))
    (multiple-value-bind (text found) (gethash name texts)
      (cond (found text)
            (t (let* ((octets (office-reading-octets-of name))
                      (text (and octets (tuatara.text:lenient-string octets))))
                 (if keep (setf (gethash name texts) text) text)))))))

(defun office-marked-text (text look &optional before after)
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
    (let ((text (apply #'concatenate 'string (reverse (marked-runs-text runs)))))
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
  "True when the attribute NAME of the element NODE is 1 or true."
  (and (member (xml-attribute node name) '("1" "true") :test #'equal) t))

(defun office-part-words (target)
  "The words of the chart or diagram part TARGET of the file being read (a
diagram's text, a chart's titles, series names and labels), each paragraph
once, in order, as two values: at most *OFFICE-MOST-LISTED* of them, and how
many more there are. Each part is walked once in a reading, however many
drawings name it, and the walk stops when the reading is asked to."
  (let ((reading *office-reading*))
    (destructuring-bind (words . more)
        (or (gethash target (office-reading-graphic-words reading))
            (setf (gethash target (office-reading-graphic-words reading))
                  (let ((tree (office-reading-part target))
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
      (let ((target (office-relation-target
                     relations (if (eq kind :chart)
                                   (xml-attribute (first (xml-find-all data "c:chart")) "r:id")
                                   (xml-attribute (first (xml-find-all data "dgm:relIds")) "r:dm")))))
        (multiple-value-bind (words more) (if target (office-part-words target) (values '() 0))
          (values kind words more))))))

(defun xml-number (element attribute)
  "ELEMENT's ATTRIBUTE as an integer, or NIL."
  (and element (foreign-whole-number (xml-attribute element attribute))))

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
                                                             (octets-words (length (office-reading-octets
                                                                                    *office-reading*)))))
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

(defun office-pages-words (pages words)
  "How a note says how many PAGES and WORDS a document says it has, each as it
writes them, or NIL: 2 pages, 40 words; NIL for neither."
  (and (or pages words) (format nil "~@[~a pages~]~:[~;, ~]~@[~a words~]" pages (and pages words) words)))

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
                       (office-pages-words p w)))
               (cons "Slides" (let ((n (app "Slides")) (hidden (app "HiddenSlides")) (notes (app "Notes")))
                                (and n (format nil "~a~@[, ~a hidden~]~@[, ~a with notes~]" n
                                               (and (not (equal hidden "0")) hidden)
                                               (and (not (equal notes "0")) notes))))))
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

(defun office-package-holdings (main)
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
                          (:macro (push (office-target-part part target) macros))
                          (:embedded (push (office-target-part part target) embedded)))))))
              (let* ((name (getf entry :name)) (lower (string-downcase name)))
                (cond ((or (search "vbaproject" lower) (search "vbadata" lower) (search "/macrosheets/" lower))
                       (push name macros))
                      ((or (search "/embeddings/" lower) (search "/activex/" lower))
                       (push name embedded)))))))
      (let ((types (office-reading-part "[Content_Types].xml")) (enabled nil))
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
