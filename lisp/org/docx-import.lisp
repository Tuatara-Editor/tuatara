;;;; lisp/org/docx-import.lisp --- A Word document given made a template pair and an Org note to write in.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; DOCX-IMPORT reads a Word document someone gave you to write a report in
;;;; and makes of it what M-x export-template-from-docx promises:
;;;;
;;;; - The Word half of a template, docx-templates/NAME/, the document as it
;;;;   is up to its first heading (its cover, contents, facts), its headers,
;;;;   footers, styles, theme and page; the text from the first heading on
;;;;   become {{{body}}}, the contents {{{contents}}}, and each field a place,
;;;;   whether a content control (its tag or title), a form field (its name), a merge
;;;;   field, placeholder text ([Enter name], <Version>, «Date»), a table row
;;;;   or a paragraph labelled "Version: 0.1", the title and subtitle. What
;;;;   the text's tables and lists look like goes into its tuatara.txt.
;;;;   Macros, comments, tracked changes, the link to an attached template and
;;;;   tracking turned on are left out, and every part a template has no use for
;;;;   (DOCX-IMPORT-PART-LEFT-OUT), pictures told by their octets.
;;;;
;;;; - Its LaTeX half, latex-templates/NAME.tex: the same page, fonts, sizes,
;;;;   spacing, headers and footers as LaTeX can say them, near enough.
;;;;
;;;; - Its note template, note-templates/NAME.org, that each new note to
;;;;   write in begins from: #+template: NAME, a keyword for each field with
;;;;   what the document had in it (a comment says what kind of value it
;;;;   takes, such as a date in what format, one of a list, text), and the document's
;;;;   text as Org (its changes accepted, its hidden text and comments left
;;;;   out, its pictures saved in note-templates/NAME-media/ and linked by
;;;;   their whole path, so that a note anywhere shows them).
;;;;
;;;; Nothing is written beside the document.
;;;;
;;;; The document is read as docx-read.lisp reads it: nothing in it run,
;;;; fetched or expanded.

(in-package #:tuatara.defaults)

(defun docx-import-place-run (key properties)
  "A run holding the place KEY in the look PROPERTIES (a w:rPr or NIL), a
placeholder's grey style left out."
  (format nil "<w:r>~a<w:t>{{{~a}}}</w:t></w:r>"
          (cl-ppcre:regex-replace-all "<w:rStyle w:val=\"PlaceholderText\"/>" (or properties "") "")
          key))

(defun docx-import-first-properties (xml)
  "The w:rPr of the first run in XML, or NIL."
  (let ((run (xml-element xml "w:r")))
    (and run (let ((rpr (xml-element xml "w:rPr" :start (car run) :end (cdr run))))
               (and rpr (subseq xml (car rpr) (cdr rpr)))))))

(defun docx-import-place-paragraph (key xml)
  "A paragraph holding the place KEY alone, in the look of the first paragraph of
XML and of its first run."
  (let* ((paragraph (xml-element xml "w:p"))
         (paragraph (and paragraph (subseq xml (car paragraph) (cdr paragraph))))
         (properties (and paragraph (xml-element paragraph "w:pPr"))))
    (format nil "<w:p>~@[~a~]~a</w:p>" (and properties (subseq paragraph (car properties) (cdr properties)))
            (docx-import-place-run key (and paragraph (docx-import-first-properties paragraph))))))

(defun docx-import-place-cell (key cell)
  "CELL, a table's w:tc, holding the place KEY alone, its own properties and the
look its words had kept."
  (let ((properties (xml-element cell "w:tcPr")))
    (format nil "<w:tc>~@[~a~]~a</w:tc>" (and properties (subseq cell (car properties) (cdr properties)))
            (docx-import-place-paragraph key cell))))

;;; Fields in the XML

(defparameter *docx-import-deepest-controls* 32
  "The most content controls within one another a Word document imported may
have; a deeper one is refused, as made to exhaust the import.")

(defun docx-import-controls (xml &optional (depth 0))
  "XML with each content control holding a field (one with a tag or a title,
not the contents) given a place in its content, the control kept: in a control
around a table's cells the first cell holds it. One around rows is no field, those
within it looked at. DEPTH is how many controls XML is within."
  (xml-replace-elements
   xml "w:sdt"
   (lambda (sdt)
     (tuatara.runtime:job-check-stop)
     (let* ((pr-span (xml-element sdt "w:sdtPr"))
            (pr (if pr-span (subseq sdt (car pr-span) (cdr pr-span)) ""))
            (content (xml-element sdt "w:sdtContent"))
            (alias (xml-value pr "w:alias"))
            (held (and content
                       (multiple-value-bind (start end) (xml-element-inner sdt content)
                         (mapcar #'first (xml-top-elements sdt start end)))))
            (name (template-field-name (xml-value pr "w:tag") alias)))
       (if (or (null name) (null content) (search "docPartGallery" pr) (member "w:tr" held :test #'string=))
           ;; no field of its own; one within it still found
           (cond ((not (and content (search "<w:sdt" sdt :start2 (1+ (car content))))) sdt)
                 ((>= depth *docx-import-deepest-controls*)
                  (refuse "The document nests content controls more than ~d deep: nothing made"
                          *docx-import-deepest-controls*))
                 (t (concatenate 'string (subseq sdt 0 (car content))
                                 (docx-import-controls (subseq sdt (car content)) (1+ depth)))))
           (let* ((key (template-field-key name))
                  (inner (xml-element-inside sdt content))
                  (placeholder (search "<w:showingPlcHdr" pr))
                  (text (string-trim " " (docx-xml-text inner)))
                  (date (xml-value pr "w:dateFormat"))
                  (full (nth-value 1 (cl-ppcre:scan-to-strings "w:fullDate=\"(\\d{4}-\\d\\d-\\d\\d)" pr)))
                  (choices (mapcar (lambda (e) (xml-text-value (subseq e 0 (position #\" e))))
                                   (cl-ppcre:all-matches-as-strings "(?<=<w:listItem w:displayText=\")[^\"]*\"" pr)))
                  (kind (cond (date :date) (choices :list) ((search "w14:checkbox" pr) :checkbox) (t :text)))
                  (example (cond (placeholder nil)
                                 ((and date full) (aref full 0))
                                 ((plusp (length text)) text))))
             (template-field key kind :example example :label (template-field-name alias name)
                             :format (and date (docx-known-date-format-p date) date) :choices choices)
             (format nil "~a<w:sdtContent>~a</w:sdtContent></w:sdt>"
                     (cl-ppcre:regex-replace-all "<w:showingPlcHdr/>" (subseq sdt 0 (car content)) "")
                     (cond ((member "w:tc" held :test #'string=)
                            (let ((cell (xml-element inner "w:tc")))
                              (concatenate 'string (subseq inner 0 (car cell))
                                           (docx-import-place-cell key (subseq inner (car cell) (cdr cell)))
                                           (subseq inner (cdr cell)))))
                           ;; a control around paragraphs: one paragraph, the first's look, holding the place
                           ((xml-element inner "w:p") (docx-import-place-paragraph key inner))
                           (t (docx-import-place-run key (docx-import-first-properties inner)))))))))))

(defun docx-field-character (xml run)
  "What field character the run of XML at RUN holds: :BEGIN, :SEPARATE or
:END, or NIL for none, its attribute in either kind of quotes. RUN is a cons
of where the run begins and ends."
  (multiple-value-bind (match groups)
      (cl-ppcre:scan-to-strings "w:fldCharType\\s*=\\s*([\"'])(begin|separate|end)\\1" xml
                                :start (car run) :end (cdr run))
    (and match (cdr (assoc (aref groups 1) '(("begin" . :begin) ("separate" . :separate) ("end" . :end))
                           :test #'string=)))))

(defun docx-import-replace-fields (xml function)
  "XML with each complex field (its begin, instruction, separate, result and
end each in runs of their own) replaced by what FUNCTION returns of its
instruction, its XML and the XML of the runs of its result: a string; :RESULT
to keep its result alone, the fields within the result looked at in turn; or
NIL to keep the field as it is, the fields within it looked at. The
instruction of a field holding another is its own words, those of the fields
within it left out. Each run is looked at once."
  (let* ((runs (coerce (xml-elements xml "w:r") 'simple-vector))
         (n (length runs))
         (kinds (map 'simple-vector (lambda (run) (docx-field-character xml run)) runs))
         (ends (make-array n :initial-element nil))
         (separates (make-array n :initial-element nil))
         ;; the ends of the fields kept as their result, whose runs are left out where they stand
         (dropped (make-array n :initial-element nil))
         (open '()))
    ;; each begin's separate and end
    (dotimes (i n)
      (case (svref kinds i)
        (:begin (push i open))
        (:separate (when (and open (null (svref separates (first open)))) (setf (svref separates (first open)) i)))
        (:end (when open (setf (svref ends (pop open)) i)))))
    (flet ((instruction (i stop)
             ;; the words of the instruction runs from I below STOP, those of the fields begun within left out
             (with-output-to-string (words)
               (let ((j i))
                 (loop while (< j stop)
                       do (if (and (> j i) (eq (svref kinds j) :begin) (svref ends j))
                              (setf j (1+ (svref ends j)))
                              (progn
                                (dolist (e (xml-elements xml "w:instrText"
                                                         :start (car (svref runs j)) :end (cdr (svref runs j))))
                                  (write-string (xml-text-value (xml-element-inside xml e)) words))
                                (incf j))))))))
      (let ((out (make-string-output-stream)) (p 0) (i 0))
        (loop while (< i n)
              do (let ((end (svref ends i)))
                   (cond
                     ((svref dropped i)
                      (write-string xml out :start p :end (car (svref runs i)))
                      (setf p (cdr (svref runs i)))
                      (incf i))
                     ((null end) (incf i))
                     (t
                      (let* ((start (car (svref runs i)))
                             (stop (cdr (svref runs end)))
                             (separate (svref separates i))
                             (result (if separate (subseq xml (cdr (svref runs separate)) (car (svref runs end))) ""))
                             (replacement (progn (tuatara.runtime:job-check-stop)
                                                 (funcall function (instruction i (or separate end))
                                                          (subseq xml start stop) result))))
                        (cond ((stringp replacement)
                               (write-string xml out :start p :end start)
                               (write-string replacement out)
                               (setf p stop i (1+ end)))
                              ((and (eq replacement :result) separate)
                               ;; the begin, the instruction and the separate left out; the end once reached
                               (write-string xml out :start p :end start)
                               (setf p (cdr (svref runs separate))
                                     (svref dropped end) t
                                     i (1+ separate)))
                              ((eq replacement :result)
                               (write-string xml out :start p :end start)
                               (setf p stop i (1+ end)))
                              (t (incf i))))))))
        (write-string xml out :start p)
        (get-output-stream-string out)))))

(defun docx-import-replace-simple-fields (xml function)
  "XML with each simple field (w:fldSimple) replaced by what FUNCTION returns
of its instruction, its XML and the XML of its result: a string, or NIL to keep
it as it is."
  (xml-replace-elements xml "w:fldSimple"
                        (lambda (field)
                          (or (funcall function (or (xml-value field "w:fldSimple" "w:instr") "") field
                                       (xml-element-inside field (cons 0 (length field))))
                              field))))

(defun docx-import-field-written (instruction result)
  "The runs of a Word field of INSTRUCTION that last showed RESULT, runs as XML."
  (flet ((mark (type) (format nil "<w:r><w:fldChar w:fldCharType=\"~a\"/></w:r>" type)))
    (format nil "~a<w:r><w:instrText xml:space=\"preserve\"> ~a </w:instrText></w:r>~a~a~a"
            (mark "begin") (xml-escape instruction) (mark "separate") result (mark "end"))))

(defun docx-import-form-field (instruction field result)
  "The run of the place that the form or merge field of INSTRUCTION is (FORMTEXT,
FORMDROPDOWN, FORMCHECKBOX, MERGEFIELD), its XML FIELD and its last result
RESULT, its field noted."
  (let* ((name (docx-field-name instruction))
         (label (or (if (string= name "MERGEFIELD")
                        (let ((word (second (docx-field-words instruction)))) (and word (string-trim "\"" word)))
                        (xml-value field "w:name"))
                    "field"))
         (key (template-field-key label))
         (choices (mapcar (lambda (e) (xml-text-value (subseq e 0 (position #\" e))))
                          (cl-ppcre:all-matches-as-strings "(?<=<w:listEntry w:val=\")[^\"]*\"" field)))
         (example (and (member name '("FORMTEXT" "FORMDROPDOWN") :test #'string=)
                       (string-trim '(#\Space #\Tab #\Newline #\No-break_space #\U+2002) (docx-xml-text result)))))
    (template-field key (cond (choices :list) ((string= name "FORMCHECKBOX") :checkbox) (t :text))
                    :label label :choices choices :example (and (plusp (length example)) example))
    (docx-import-place-run key (docx-import-first-properties result))))

(defun docx-import-field (instruction field result &key text)
  "What stands in a template for the Word field of INSTRUCTION, FIELD its XML and
RESULT that of what it last showed, as DOCX-IMPORT-REPLACE-FIELDS takes it: NIL
to keep the field, :RESULT for what it showed, or other runs. A field to fill in,
and one that shows a fact of the document, is a place (DOCX-KNOWN-FIELD); one
that shows a page or a place within the document stays; any other is taken out,
and that is noted. With TEXT, as the note's text is read from it, only what tells
of the writer goes, and the rest stays as it is."
  (multiple-value-bind (kind fact) (docx-known-field instruction)
    (let ((name (docx-field-name instruction)))
      (labels ((place (key type label &rest more)
                 (apply #'template-field key type :label label more)
                 (docx-import-place-run key (docx-import-first-properties result)))
               (gone () (template-import-took :fields (if (string= name "") "with no name" name)) "")
               (as-text ()
                 (template-import-note (format nil "its ~a fields kept as their text, never run" name))
                 :result)
               (written (new &optional (shown result))
                 ;; the same field with other words, unless there are fields in what it showed
                 (if (cl-ppcre:scan "<w:fld(?:Char|Simple)[\\s/>]" shown)
                     :result
                     (docx-import-field-written new shown))))
        (cond
          (text (when (member kind '(:author :telling)) (gone)))
          ((member name '("FORMTEXT" "FORMDROPDOWN" "FORMCHECKBOX" "MERGEFIELD") :test #'string=)
           (docx-import-form-field instruction field result))
          ((string= name "HYPERLINK")
           (multiple-value-bind (reach address more) (docx-field-reach instruction)
             (destructuring-bind (&optional page (within "")) (and address (cl-ppcre:split "#" address :limit 2))
               (cond ((eq reach :quiet)
                      (let* ((words (docx-field-words instruction))
                             (at (position "\\l" words :test #'string-equal))
                             (place (and at (string-trim "\"" (or (nth (1+ at) words) ""))))
                             (new (and place (docx-import-bookmark place))))
                        (cond ((null new) :result)
                              ((and (string= new place) (<= (length words) 4)
                                    (every (lambda (word) (or (string-equal word "\\h") (search place word)))
                                           (nthcdr (1+ at) words)))
                               nil)
                              (t (written (format nil "HYPERLINK \\l \"~a\"" new))))))
                     ((not (and (eq reach :link) (template-import-link-p address)))
                      (template-import-note "its links to files on a computer made text")
                      :result)
                     ((progn (template-import-kept-link address) more)
                      (written (format nil "HYPERLINK \"~a\"~:[ \\l \"~a\"~;~]" page (string= within "")
                                            within)))))))
          (t
           (ecase kind
             ((:kept :named :bookmark)
              (let ((new (docx-known-instruction instruction kind)))
                (unless (string= new (format nil "~{~a~^ ~}" (docx-field-words instruction)))
                  (written new))))
             (:today (docx-import-field-written (docx-known-instruction instruction kind)
                                                (format nil "<w:r>~@[~a~]</w:r>"
                                                        (docx-import-first-properties result))))
             (:dated (place "date" :date "Date"
                            :format (cl-ppcre:register-groups-bind (format)
                                        ("\\\\@\\s*\"([^\"]*)\"" instruction)
                                      (and (docx-known-date-format-p format) format))))
             (:author (place "author" :text "Author"))
             (:title (let ((shown (string-trim " " (docx-xml-text result))))
                       (place "title" :text "Title" :example (and (plusp (length shown)) shown))))
             (:fact (template-import-took :facts fact)
              (place (template-field-key fact) (if (template-date-label-p fact) :date :text) fact))
             (:fetched (let ((address (find-if (lambda (word) (template-import-link-p (string-trim "\"" word)))
                                               (docx-field-words instruction))))
                         (unless address (as-text))))
             (:as-text (as-text))
             ((nil :telling) (gone)))))))))

(defun docx-import-form-fields (xml &key text)
  "XML, a part of a Word document being imported, with each of its fields as a
template has it (DOCX-IMPORT-FIELD, which takes TEXT)."
  (flet ((instead (new field)
           ;; a field over several paragraphs leaves them standing
           (if (and (stringp new) (search "</w:p>" field))
               (concatenate 'string new (xml-replace-elements field "w:r" (constantly nil)))
               new)))
    (docx-import-replace-fields
     (docx-import-replace-simple-fields xml (lambda (instruction field inner)
                                              (let ((new (docx-import-field instruction field inner :text text)))
                                                (if (eq new :result) inner new))))
     (lambda (instruction field result)
       (instead (docx-import-field instruction field result :text text) field)))))

(defparameter *docx-import-dropped*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (words . names) in
          `(;; tracked changes, those to the formatting too: each names who made it, and when
            (,*template-changes-left-out* "w:rPrChange" "w:pPrChange" "w:sectPrChange" "w:tblPrChange" "w:tblPrExChange"
             "w:trPrChange" "w:tcPrChange" "w:tblGridChange" "w:numberingChange" "w:cellIns" "w:cellDel"
             "w:cellMerge" "w:moveFromRangeStart" "w:moveFromRangeEnd" "w:moveToRangeStart" "w:moveToRangeEnd"
             "w:customXmlInsRangeStart" "w:customXmlInsRangeEnd" "w:customXmlDelRangeStart"
             "w:customXmlDelRangeEnd" "w:customXmlMoveFromRangeStart" "w:customXmlMoveFromRangeEnd"
             "w:customXmlMoveToRangeStart" "w:customXmlMoveToRangeEnd")
            ;; where comments stand, and who may change what is protected
            (t "w:commentRangeStart" "w:commentRangeEnd" "w:permStart" "w:permEnd")
            ;; of the settings: the attached template, tracking and protection, variables, and what tells one
            ;; document and each time it was worked on from another
            (t "w:attachedTemplate" "w:trackRevisions" "w:documentProtection" "w:writeProtection" "w:docVars"
             "w:saveThroughXslt" "w:rsids" "w:rsid" "w14:docId" "w15:docId")
            ("its mail merge data source left out" "w:mailMerge")
            ("the documents taken into it left out" "w:altChunk")
            ("its embedded objects and controls left out" "w:object" "w:control"))
          do (dolist (name names) (setf (gethash name table) words)))
    table)
  "The elements of a Word document that a template made from it has none of, each
with what an import says of it, or T when nothing is.")

(defun docx-import-joined (xml)
  "XML, a part of a Word document whose changes are accepted, with each paragraph
whose end was deleted (its last character U+0002) joined to the next one, in the
look of the first; one with no paragraph right after it, or one that ends a
section, stays apart."
  (let* ((mark (string (code-char 2))) (at (search mark xml)))
    (if (null at)
        xml
        (cl-ppcre:regex-replace-all
         (format nil "~a</w:p>(?:\\s*<w:p(?:\\s[^>]*)?/?>(?:<w:pPr/>|<w:pPr>.*?</w:pPr>)?)?" mark) xml
         (lambda (match)
           (let ((next (position #\< match :start (1+ (position #\> match)))))
             (cond ((or (null next) (search "<w:sectPr" match)) (subseq match 1))
                   ;; the next one is empty
                   ((uiop:string-suffix-p match "/>") "</w:p>")
                   (t ""))))
         :simple-calls t))))

(defun docx-import-changed (xml note)
  "XML, a part of a Word document being imported, with its tracked changes
accepted: what was deleted gone, a row, a cell and a paragraph of nothing else
too, a paragraph whose end was deleted joined to the next, what was inserted kept
as it is; and with nothing in it that names whoever wrote or changed it, nor what
only its writer's Word had a use for (*DOCX-IMPORT-DROPPED*, each noted). The
references to its comments, footnotes and endnotes, whose notes a template does
not keep, go too, so that Word finds nothing missing; with NOTE, as the note
template is written from it, only those to comments do, and its objects stay."
  (labels ((asking (tag function) (list :ask tag function))
           (passing (tag from to)
             ;; an element of properties: the mark FROM within it is the mark TO of what they are of
             (asking tag (lambda (names marks)
                           (values t (append (and (member from marks) (list to))
                                             (and (member "w:sectPr" names :test #'string=) '(:section)))))))
           (holding (tag mark names)
             ;; an element that goes with its MARK, or when changes left none of NAMES in it
             (asking tag (lambda (kept marks)
                           (and (not (member mark marks)) (intersection names kept :test #'string=) t)))))
    (let ((xml (if (find (code-char 2) xml) (remove (code-char 2) xml) xml)))
      (docx-import-joined
       (office-change-elements
        xml
        (lambda (name tag)
          (let ((words (gethash name *docx-import-dropped*))
                (tag (template-tag-without-paths
                      (if (search "w:rsid" tag)
                          (cl-ppcre:regex-replace-all "\\sw:rsid\\w*\\s*=\\s*(?:\"[^\"]*\"|'[^']*')" tag "")
                          tag))))
            (flet ((is (&rest names) (member name names :test #'string=)))
              (cond ((and note (is "w:altChunk" "w:object" "w:control")) tag)
                    ((is "w:del" "w:moveFrom" "w:cellDel" "w14:conflictDel")
                     (template-import-note *template-changes-left-out*)
                     '(:mark :deleted))
                    (words (when (stringp words) (template-import-note words))
                           :drop)
                    ((is "w:ins" "w:moveTo" "w14:conflictIns")
                     (template-import-note *template-changes-left-out*)
                     :unwrap)
                    ((if note (is "w:commentReference") (is "w:commentReference" "w:footnoteReference"
                                                            "w:endnoteReference"))
                     '(:mark :reference))
                    ((is "w:r") (asking tag (lambda (names marks)
                                              (declare (ignore names))
                                              (and (not (member :reference marks)) t))))
                    ((is "w:rPr") (passing tag :deleted :end))
                    ((is "w:pPr") (passing tag :end :end-deleted))
                    ((is "w:trPr") (passing tag :deleted :row))
                    ((is "w:tcPr") (passing tag :deleted :cell))
                    ((is "w:p")
                     (asking tag (lambda (names marks)
                                   (cond ((not (member :end-deleted marks)) t)
                                         ((member :section marks) t)
                                         ((null (remove "w:pPr" names :test #'string=)) nil)
                                         (t (string (code-char 2)))))))
                    ((is "w:tc")
                     (asking tag (lambda (names marks)
                                   (cond ((member :cell marks) nil)
                                         ;; a cell ends in a paragraph
                                         ((or (null (remove "w:tcPr" names :test #'string=))
                                              (string= (first names) "w:tbl"))
                                          "<w:p/>")
                                         (t t)))))
                    ((is "w:tr") (holding tag :row '("w:tc" "w:sdt" "w:customXml")))
                    ((is "w:tbl") (holding tag nil '("w:tr" "w:sdt" "w:customXml")))
                    (t tag))))))))))

(defun docx-import-paragraphs (xml &key front)
  "XML with the fields its paragraphs show, those in its text boxes too, made
places (TEMPLATE-PARAGRAPH-PLACES, FRONT as it takes it), each in the look its
words began in."
  (docx-map-paragraphs
   xml
   (lambda (words head date-format-at)
     (declare (ignore date-format-at))
     (let ((style (xml-value head "w:pStyle")))
       (loop for (start end key) in (template-paragraph-places
                                     words :front front
                                           :style (and style
                                                       (find (docx-read-style-name style) '("Title" "Subtitle")
                                                             :test #'string-equal)))
             collect (list start end (docx-import-place-run key nil)))))))

(defun docx-import-rows (xml)
  "XML with each row of a table of labels and values given a place in the cell
of each value (TEMPLATE-ROW-PLACES): Version | 0.1 becomes Version |
{{{version}}}. A table with a header row is left as it is."
  (xml-replace-elements
   xml "w:tbl"
   (lambda (tbl)
     (if (search "<w:tblHeader" tbl)
         tbl
         (let* ((rows (loop for row in (xml-elements tbl "w:tr")
                            collect (xml-elements tbl "w:tc" :start (car row) :end (cdr row))))
                (places (template-row-places
                         (loop for row in rows
                               collect (loop for (start . end) in row collect (docx-xml-text (subseq tbl start end))))
                         (lambda (r c)
                           (destructuring-bind (start . end) (nth c (nth r rows))
                             (cl-ppcre:scan "<w:(?:drawing|pict|object)[\\s>]" tbl :start start :end end)))))
                (q 0))
           (with-output-to-string (out)
             (loop for (r c key) in places
                   for (start . end) = (nth c (nth r rows))
                   do (write-string tbl out :start q :end start)
                      (write-string (docx-import-place-cell key (subseq tbl start end)) out)
                      (setf q end))
             (write-string tbl out :start q)))))))

(defun docx-import-fields-in (xml &key front)
  "XML, a part or the document's front, with its fields made places
(controls, form fields, rows of labels, then each paragraph); FRONT as
DOCX-IMPORT-PARAGRAPHS takes it."
  (let ((xml (docx-import-form-fields (docx-import-controls xml))))
    (docx-import-paragraphs (if front (docx-import-rows xml) xml) :front front)))

;;; The document split: its front, its text, its page

(defun docx-import-heading-level (paragraph-xml)
  "The heading level of the paragraph PARAGRAPH-XML, 1 for a first-level
heading, by its style's outline level or name; NIL for a paragraph that is
no heading (the contents' heading neither)."
  (let ((style (xml-value paragraph-xml "w:pStyle"))
        (own (xml-value paragraph-xml "w:outlineLvl")))
    (docx-read-heading-level style (and own (foreign-whole-number own)))))

(defun docx-import-split (document)
  "The document's XML DOCUMENT split: as values its front (the XML before
its first heading), its text's top elements' XML, the w:sectPr of the
section its text begins in, the XML before the body's content and after
it, and the w:sectPr of the section each of the text's top elements is in, in order."
  (let* ((body (or (xml-element document "w:body") (refuse "The document has no body: nothing made")))
         (inner-start (nth-value 0 (xml-element-inner document body)))
         (inner-end (nth-value 1 (xml-element-inner document body)))
         (tops (xml-top-elements document inner-start inner-end))
         (final (find "w:sectPr" tops :key #'first :test #'string= :from-end t))
         (content (remove final tops))
         (start (or (position-if (lambda (top)
                                   (and (string= (first top) "w:p")
                                        (let ((xml (subseq document (cadr top) (cddr top))))
                                          ;; one of no words and no picture looks like an empty paragraph, and is one
                                          (and (or (not (blank-text-p (docx-xml-text xml)))
                                                   (cl-ppcre:scan "<w:(?:drawing|pict|object)[\\s>]" xml))
                                               (docx-import-heading-level xml)))))
                                 content)
                    (length content)))
         (front (subseq content 0 start))
         (text (subseq content start))
         (breaks (remove-if-not (lambda (top)
                                  (and (string= (first top) "w:p")
                                       (search "<w:sectPr" document :start2 (cadr top) :end2 (cddr top))))
                                text))
         (section (if breaks
                      (let ((span (xml-element document "w:sectPr" :start (cadr (first breaks))
                                               :end (cddr (first breaks)))))
                        (subseq document (car span) (cdr span)))
                      (and final (subseq document (cadr final) (cddr final))))))
    (values (if front (subseq document (cadr (first front)) (cddr (car (last front)))) "")
            (mapcar (lambda (top) (subseq document (cadr top) (cddr top))) text)
            section
            (subseq document 0 inner-start)
            (subseq document inner-end)
            ;; each top of the text's section: the w:sectPr of the paragraph ending it, or the document's last
            (let ((governing '()) (count 0) (breaking (make-hash-table :test 'eq)))
              (dolist (top breaks) (setf (gethash top breaking) t))
              (dolist (top text)
                (incf count)
                (when (gethash top breaking)
                  (let* ((span (xml-element document "w:sectPr" :start (cadr top) :end (cddr top)))
                         (xml (subseq document (car span) (cdr span))))
                    (setf governing (nreconc (make-list count :initial-element xml) governing) count 0))))
              (nreconc governing
                       (make-list count :initial-element (and final (subseq document (cadr final) (cddr final)))))))))

(defun docx-import-contents (front)
  "FRONT with its table of contents, a content control of contents or a TOC
field's paragraphs, made a paragraph holding {{{contents}}}; as a second
value true when it had one."
  (let ((control (find-if (lambda (span) (search "Table of Contents" front :start2 (car span) :end2 (cdr span)))
                          (xml-elements front "w:sdt"))))
    (if control
        (values (concatenate 'string (subseq front 0 (car control)) (docx-place-paragraph "contents")
                             (subseq front (cdr control)))
                t)
        (let ((paragraphs (remove-if-not (lambda (span)
                                           (let* ((xml (subseq front (car span) (cdr span)))
                                                  (style (xml-value xml "w:pStyle")))
                                             (or (cl-ppcre:scan "<w:instrText[^>]*>\\s*TOC\\s" xml)
                                                 (and style (cl-ppcre:scan "(?i)^toc(?:\\s|\\d|heading|$)"
                                                                           (docx-read-style-name style))))))
                                         (xml-elements front "w:p"))))
          (if paragraphs
              (values (concatenate 'string (subseq front 0 (car (first paragraphs))) (docx-place-paragraph "contents")
                                   (subseq front (cdr (car (last paragraphs)))))
                      t)
              (values front nil))))))

;;; The design of the text, for tuatara.txt

(defun docx-import-design (text-xml)
  "What the document's text TEXT-XML (its top elements) says of its design:
the lines of tuatara.txt, its tables' style and its lists' numberings."
  (let* ((all (format nil "~{~a~}" text-xml))
         (table-style (xml-value all "w:tblStyle"))
         ;; Word's tables stand at the left margin unless they say otherwise
         (table-position (let ((table (xml-element all "w:tblPr")))
                           (and table
                                (let ((jc (xml-value (subseq all (car table) (cdr table)) "w:jc")))
                                  (cond ((equal jc "center") "centre")
                                        ((member jc '("right" "end") :test #'equal) "right")
                                        (t "left"))))))
         (seen (make-hash-table :test 'equal))
         (bullets nil) (numbers nil))
    (block scan
      (cl-ppcre:do-register-groups (id) ("<w:numId w:val=\"(\\d+)\"" all)
        (when (and bullets numbers) (return-from scan))
        (unless (gethash id seen)
          (setf (gethash id seen) t)
          (let* ((list (gethash id (docx-reading-numbering *office-reading*)))
                 (abstract (and list (docx-list-named list)))
                 (known (and list (svref (docx-list-levels list) 0)))
                 (kind (and known (docx-level-format known))))
            (when abstract
              (cond ((and (equal kind "bullet") (null bullets)) (setf bullets abstract))
                    ((and kind (not (member kind '("bullet" "none") :test #'string=)) (null numbers))
                     (setf numbers abstract))))))))
    (with-output-to-string (s)
      (format s "# How the note's text follows this template's design: made by export-template-from-docx.~%")
      (format s "table style: ~@[~a~]~%table position: ~@[~a~]~%bullets: ~@[~a~]~%numbers: ~@[~a~]~%" table-style
              table-position bullets numbers))))

;;; The LaTeX half

(defun docx-import-latex-place (place)
  "PLACE, {{{KEY}}}, as the LaTeX half writes it: with the date pattern of
the field KEY when it is a date's, {{{KEY:date=d MMMM yyyy}}}."
  (let* ((key (string-trim "{}" place))
         (field (and *template-import*
                     (gethash key (template-import-known *template-import*)))))
    (if (and field (eq (second field) :date) (fifth field) (not (find #\} (fifth field))))
        (format nil "{{{~a:date=~a}}}" key (fifth field))
        place)))

(defun docx-import-latex-text (xml)
  "The text of XML, a header's or a paragraph's, for LaTeX: escaped, its
places kept (a date field's with its pattern, {{{date:date=d MMMM yyyy}}},
so that the PDF writes the date as the document does), a page number field
\\thepage, the number of pages \\pageref{LastPage}. What looks like a place
but is none (TEMPLATE-PLACE) is escaped as the rest is: a document's words
never become LaTeX."
  ;; characters XML cannot hold stand for the two fields, so that no words of a document do
  (let ((page (code-char 1)) (pages (code-char 2)))
    (flet ((mark (instruction field result)
             (declare (ignore field result))
             (let ((mark (cdr (assoc (docx-field-name instruction) (list (cons "PAGE" page) (cons "NUMPAGES" pages))
                                     :test #'string=))))
               (and mark (format nil "<w:r><w:t>~a</w:t></w:r>" mark)))))
      (let* ((xml (remove pages (remove page xml)))
             (xml (docx-import-replace-fields (docx-import-replace-simple-fields xml #'mark) #'mark))
             (text (string-trim " " (docx-xml-text xml)))
             (pieces (cl-ppcre:split "(\\{\\{\\{[^}]*\\}\\}\\}|[\\x01\\x02])" text :with-registers-p t)))
        (format nil "~{~a~}" (mapcar (lambda (piece)
                                       (cond ((string= piece (string page)) "\\thepage{}")
                                             ((string= piece (string pages)) "\\pageref{LastPage}")
                                             ((template-place piece :whole t) (docx-import-latex-place piece))
                                             (t (latex-escape piece))))
                                     pieces))))))

(defun docx-import-latex-headers (s headers)
  "Write to S the page style of the LaTeX half of a template: HEADERS, each
\(KIND . XML) of the Word document's header and footer parts, KIND :HEADER,
:FIRST-HEADER, :FOOTER or :FIRST-FOOTER, as fancyhdr's head and foot, the
first page's in a page style of its own."
  (flet ((side (xml) (cond ((search "w:val=\"right\"" xml) "R") ((search "w:val=\"center\"" xml) "C") (t "L"))))
    (format s "\\pagestyle{fancy}~%\\fancyhf{}~%\\renewcommand{\\headrulewidth}{0pt}~%")
    (loop for (kind . xml) in headers
          when (member kind '(:header :footer))
          do (format s "\\fancy~:[foot~;head~][~a]{~a}~%" (eq kind :header) (side xml) (docx-import-latex-text xml)))
    (let ((firsts (remove-if-not (lambda (h) (member (car h) '(:first-header :first-footer))) headers)))
      (when firsts
        (format s "\\fancypagestyle{firstpage}{\\fancyhf{}\\renewcommand{\\headrulewidth}{0pt}~%")
        (loop for (kind . xml) in firsts
              do (format s "  \\fancy~:[foot~;head~][~a]{~a}~%" (eq kind :first-header) (side xml)
                         (docx-import-latex-text xml)))
        (format s "}~%")))))

(defun docx-import-latex-front (s front-xml normal)
  "Write to S the front of the LaTeX half of a template, FRONT-XML the
paragraphs before the Word document's text: a paragraph a line, in the size
and colour of its style when that is not NORMAL's, a table a tabular, a
content control's inside as it is, the places and words as they are."
  (labels ((style-look (pxml)
             (let ((id (xml-value pxml "w:pStyle")))
               (and id (docx-read-merge normal (docx-read-style-look id)))))
           (styled (pxml text)
             ;; a paragraph of a style of its own (the title's) in its size and colour
             (let ((look (style-look pxml)))
               (if (and look
                        (or (getf look :colour) (/= (or (getf look :size) 22) (or (getf normal :size) 22))))
                   (let ((points (/ (or (getf look :size) 22) 2)))
                     (format nil
                             "{\\fontsize{~a}{~a}\\selectfont~:[~;\\bfseries~]~@[\\color[HTML]{~a}~] ~a\\par}~%"
                             (points-text points) (points-text (* 6/5 points)) (getf look :bold)
                             (getf look :colour) text))
                   (format nil "~a\\par~%" text))))
           (front (xml)
             (dolist (top (xml-top-elements xml 0 (length xml)))
               (let ((element (subseq xml (cadr top) (cddr top))))
                 (cond
                   ((string= (first top) "w:p")
                    (let ((text (docx-import-latex-text element)))
                      (cond ((search "{{{contents}}}" text) (format s "\\tableofcontents~%\\clearpage~%"))
                            ((search "{{{subtitle}}}" text)
                             (format s "{{{#subtitle}}}~a{{{/subtitle}}}" (styled element text)))
                            ((plusp (length text)) (write-string (styled element text) s)))))
                   ((string= (first top) "w:tbl")
                    (let ((rows (loop for (from . to) in (xml-elements element "w:tr")
                                      collect (loop for (start . end) in (xml-elements element "w:tc"
                                                                                       :start from :end to)
                                                    collect (docx-import-latex-text
                                                             (subseq element start end))))))
                      (format s "\\begin{tabular}{@{}~{~a~}@{}}~%~{~{~a~^ & ~}\\\\~%~}\\end{tabular}\\par~%"
                              (make-list (reduce #'max rows :key #'length :initial-value 1)
                                         :initial-element "l") rows)))
                   ((member (first top) '("w:sdt" "w:sdtContent") :test #'string=)
                    (let ((content (xml-element element "w:sdtContent")))
                      (when content
                        (front (xml-element-inside element content))))))))))
    (front front-xml)))

(defun docx-import-latex (name front-xml headers section fields contents)
  "The LaTeX half of the template NAME: the page SECTION (a w:sectPr) gives,
the fonts, sizes and spacing of the document's styles, HEADERS (each
(KIND . XML) of its header and footer parts, KIND :HEADER, :FIRST-HEADER,
:FOOTER or :FIRST-FOOTER), its front's paragraphs FRONT-XML as plain lines,
FIELDS for its places and CONTENTS true for a table of contents."
  (multiple-value-bind (major minor) (docx-read-theme-fonts)
    (let* ((defaults (docx-read-defaults))
           (normal-id (docx-read-default-style))
           (normal (docx-read-merge defaults (if normal-id (docx-read-style-look normal-id) '())))
           (font-name (lambda (look) (let ((font (getf look :font)))
                                       (cond ((stringp font) font)
                                             ((equal font '(:theme :major)) major)
                                             ((equal font '(:theme :minor)) minor)))))
           (body-font (funcall font-name normal))
           (size (/ (or (getf normal :size) 22) 2))
           (families (installed-font-families))
           (installed (lambda (font) (and font (gethash font families))))
           (width (docx-page-number (or section "") "w:pgSz" "w:w"))
           (height (docx-page-number (or section "") "w:pgSz" "w:h"))
           (columns (or (docx-page-number (or section "") "w:cols" "w:num") 1)))
      (flet ((number (attribute element-name) (docx-page-number (or section "") element-name attribute))
             (cm (twips &optional (fallback 1440)) (format nil "~acm" (docx-twips-cm (or twips fallback))))
             (heading (level command)
               (let* ((id (docx-read-heading-style level))
                      (look (docx-read-merge normal (and id (docx-read-style-look id))))
                      (font (funcall font-name look))
                      (points (/ (or (getf look :size) 22) 2)))
                 (format nil "\\titleformat{\\~a}{~:[~*~;\\fontspec{~a}~]\\fontsize{~a}{~a}\\selectfont~
~:[~;\\bfseries~]~@[\\color[HTML]{~a}~]}{\\the~a}{1em}{}~%\\titlespacing*{\\~a}{0pt}{~apt}{~apt}~%"
                         command (and font (not (equal font body-font)) (funcall installed font)) font
                         (points-text points) (points-text (* 6/5 points)) (getf look :bold) (getf look :colour) command
                         command (docx-twips-pt (or (getf look :before) 0))
                         (docx-twips-pt (or (getf look :after) 0))))))
        (with-output-to-string (s)
          (format s "% Created {{{created}}} with Tuatara, template ~a: made by export-template-from-docx from a Word~%"
                  name)
          (format s "% document, its design as near as LaTeX says it; change it as you like.~%")
          (format s "% Intended LaTeX compiler: {{{engine}}}~%")
          (format s "\\documentclass[~dpt]{article}~%" (cond ((<= size 10) 10) ((<= size 11) 11) (t 12)))
          (format s "\\usepackage[paperwidth=~a, paperheight=~a, top=~a, bottom=~a, left=~a, right=~a]{geometry}~%"
                  (cm width 11906) (cm height 16838) (cm (number "w:top" "w:pgMar"))
                  (cm (number "w:bottom" "w:pgMar")) (cm (number "w:left" "w:pgMar")) (cm (number "w:right" "w:pgMar")))
          (format s "{{{packages}}}~:[{{{fonts}}}% ~a is not installed here: Tuatara's own fonts stand in for ~
it~%~;\\setmainfont{~a}~%~]{{{font_fallbacks}}}"
                  (funcall installed body-font)
                  (if (funcall installed body-font) body-font
                      (latex-escape (substitute-if #\Space (lambda (c) (member c '(#\Newline #\Return)))
                                                   (or body-font "")))))
          (format s "\\usepackage{xcolor}~%\\usepackage{titlesec}~%\\usepackage{fancyhdr}~%\\usepackage{lastpage}~%~
~:[~;\\usepackage{multicol}~%~]"
                  (> columns 1))
          (format s "\\setlength{\\parindent}{0pt}~%\\setlength{\\parskip}{~apt}~%\\linespread{~,2f}~%"
                  (docx-twips-pt (or (getf normal :after) 0))
                  (let ((line (getf normal :line)))
                    (if (and line (equal (or (getf normal :line-rule) "auto") "auto")) (/ line 240.0) 1.0)))
          (format s
                  "\\renewcommand{\\normalsize}{\\fontsize{~a}{~a}\\selectfont}\\normalsize~%"
                  (points-text size)
                  (points-text (* 6/5 size)))
          (write-string (heading 1 "section") s)
          (write-string (heading 2 "subsection") s)
          (write-string (heading 3 "subsubsection") s)
          (format s "{{{latex_header}}}\\hypersetup{colorlinks=true, linkcolor=black, urlcolor=black, ~
citecolor=black, pdftitle={{{{pdftitle}}}}, pdfauthor={{{{pdfauthor}}}}}~%")
          (docx-import-latex-headers s headers)
          (format s "\\begin{document}~%~:[~;\\thispagestyle{firstpage}~%~]" (find :first-header headers :key #'car))
          (docx-import-latex-front s front-xml normal)
          (unless (search "{{{contents}}}" front-xml)
            (when contents (format s "\\tableofcontents~%")))
          ;; fields the front has no place for (and the headers neither), each a line
          (dolist (field fields)
            (unless (or (search (format nil "{{{~a}}}" (first field)) front-xml)
                        (some (lambda (header) (search (format nil "{{{~a}}}" (first field)) (cdr header))) headers)
                        (member (first field) '("title" "subtitle") :test #'string=))
              (format s "{{{#~a}}}~a: {{{~a}}}\\par~%{{{/~a}}}" (first field) (latex-escape (or (fourth field)
                                                                                                (first field)))
                      (first field) (first field))))
          (format s "~:[~*~;\\begin{multicols}{~d}~%~]{{{body}}}~%~:[~;\\end{multicols}~%~]\\end{document}~%"
                  (> columns 1) columns (> columns 1)))))))

;;; The note

;;; Later sections: pages turned sideways and columns, kept as the note's page settings

(defun docx-import-page (section)
  "What the w:sectPr SECTION sets of its pages, a list: :LANDSCAPE true for
pages turned sideways, :COLUMNS their number, :SIZE (SHORT LONG) the paper's
sides in twentieths of a point, :MARGINS (TOP RIGHT BOTTOM LEFT)."
  (let* ((section (or section ""))
         (width (docx-page-number section "w:pgSz" "w:w"))
         (height (docx-page-number section "w:pgSz" "w:h"))
         (columns (or (docx-page-number section "w:cols" "w:num") 1)))
    (list :landscape (or (and (search "w:orient=\"landscape\"" section) t) (and width height (> width height)))
          :columns (max 1 (min (export-most-columns :docx) columns))
          :size (and width height (list (min width height) (max width height)))
          :margins (mapcar (lambda (side) (docx-page-number section "w:pgMar" side))
                           '("w:top" "w:right" "w:bottom" "w:left")))))

(defvar *docx-import-page-key* ""
  "While a Word document is imported, the word no one can guess
\(TUATARA.IO:RANDOM-NAME) that its page settings' markers hold
\(DOCX-IMPORT-MARKER), so that no paragraph of the document's own, which reads
as it is written, is ever taken for one.")

(defun docx-import-marker (landscape columns scope)
  "A paragraph standing for a page setting in the text read: LANDSCAPE, the
number of COLUMNS, SCOPE :heading or :element, and *DOCX-IMPORT-PAGE-KEY*;
DOCX-IMPORT-PAGE-DRAWERS makes it an :EXPORT: drawer."
  (format nil "<w:p><w:r><w:t>@@TUATARA-PAGE ~a ~:[upright~;landscape~] ~d ~(~a~)@@</w:t></w:r></w:p>"
          *docx-import-page-key* landscape columns scope))

(defun docx-import-section-marks (text-xml governing main)
  "TEXT-XML, the text's top elements, with a marker (DOCX-IMPORT-MARKER)
before those of a section (GOVERNING, each one's w:sectPr) whose pages are
turned sideways or in other columns than MAIN's, the section the template's
page is: on a heading when the section is all of what is under it, else on
each element (a list once, at its first item). As a second value what was
kept and what not, sentences."
  (let* ((tops (coerce text-xml 'simple-vector))
         (n (length tops))
         (governing (coerce governing 'simple-vector))
         ;; each element's heading level, worked out once
         (levels (map 'simple-vector
                      (lambda (xml) (and (cl-ppcre:scan "^<w:p[\\s>]" xml) (docx-import-heading-level xml)))
                      tops))
         (main-page (docx-import-page main))
         (marks (make-array n :initial-element nil))
         (sideways 0) (in-columns 0) (notes '()))
    (flet ((level (i) (and (< i n) (svref levels i)))
           (list-item-p (i) (search "<w:numPr>" (svref tops i)))
           (worded-p (i) (let ((xml (svref tops i)))
                           (or (cl-ppcre:scan "^<w:tbl[\\s>]" xml)
                               (plusp (length (string-trim '(#\Space #\Tab) (docx-xml-text xml))))
                               (search "<w:drawing" xml)))))
      (let ((i 0))
        (loop while (< i n)
              do (let* ((section (svref governing i))
                        (end (or (position-if-not (lambda (g) (equal g section)) governing :start i) n))
                        (page (docx-import-page section))
                        (landscape (and (getf page :landscape) (not (getf main-page :landscape))))
                        (columns (if (/= (getf page :columns) (getf main-page :columns)) (getf page :columns) 1)))
                   (when (and (getf main-page :landscape) (not (getf page :landscape)))
                     (push (format nil "a section of upright pages in a document of sideways ones is not kept: ~
its text is on the template's pages")
                           notes))
                   (when (or landscape (> columns 1))
                     (if landscape (incf sideways) (incf in-columns))
                     ;; the margins as they are, or turned with the page
                     (unless (and (equal (getf page :size) (getf main-page :size))
                                  (let ((m (getf page :margins)))
                                    (or (equal m (getf main-page :margins))
                                        (equal (list (fourth m) (first m) (second m) (third m))
                                               (getf main-page :margins))
                                        (equal (list (second m) (third m) (fourth m) (first m))
                                               (getf main-page :margins)))))
                       (pushnew (format nil "a later section's own paper size or margins are not kept: ~
its pages are the template's, turned as they were")
                                notes :test #'string=))
                     (let ((j i))
                       (loop while (< j end)
                             do (let ((heading (level j)))
                                  (if heading
                                      (let ((subtree-end (or (loop for k from (1+ j) below n
                                                                   when (let ((l (level k))) (and l (<= l heading)))
                                                                   return k)
                                                             n)))
                                        (if (<= subtree-end end)
                                            (setf (svref marks j) (list landscape columns :heading) j subtree-end)
                                            (progn (setf (svref marks j) (list landscape columns :element)) (incf j))))
                                      (progn
                                        (when (and (worded-p j)
                                                   (not (and (list-item-p j) (> j i) (list-item-p (1- j)))))
                                          (setf (svref marks j) (list landscape columns :element)))
                                        (incf j)))))))
                   (setf i end))))
      (when (plusp (+ sideways in-columns))
        (push (format nil "~@[~d later section~:p on pages turned sideways~]~:[~; and ~]~@[~d in columns~] kept as ~
page settings (:EXPORT: page, columns)"
                      (and (plusp sideways) sideways) (and (plusp sideways) (plusp in-columns))
                      (and (plusp in-columns) in-columns))
              notes))
      (values (loop for i below n
                    for mark = (svref marks i)
                    when mark collect (apply #'docx-import-marker mark)
                    collect (svref tops i))
              (nreverse notes)))))

(defun docx-import-page-drawers (text)
  "TEXT, the note's text read, with each page setting's marker made an
:EXPORT: drawer: after the heading that follows it (all under that heading),
else before the element that follows it. The marker is found as the text
read writes it, its @@ kept from being markup (ORG-ESCAPED-WORDS), with
*DOCX-IMPORT-PAGE-KEY* in it."
  (flet ((drawer (landscape columns)
           (format nil ":EXPORT:~%~:[~;page: landscape~%~]~@[columns: ~d~%~]:END:~%"
                   (string= landscape "landscape") (let ((c (parse-integer columns))) (and (> c 1) c)))))
    (let* ((mark (concatenate 'string (org-escaped-words "@@") "TUATARA-PAGE "
                            (cl-ppcre:quote-meta-chars *docx-import-page-key*)))
           (heading-mark (format nil "(?m)^~a (\\w+) (\\d{1,2}) heading~a\\n+(\\*+ [^\\n]*\\n)" mark
                                 (org-escaped-words "@@")))
           (text (cl-ppcre:regex-replace-all heading-mark
                                             text
                                             (lambda (match landscape columns heading)
                                               (declare (ignore match))
                                               (concatenate 'string heading (drawer landscape columns)))
                                             :simple-calls t))
           (text (cl-ppcre:regex-replace-all (format nil "(?m)^~a (\\w+) (\\d{1,2}) (?:heading|element)~a\\n+"
                                                     mark (org-escaped-words "@@"))
                                             text
                                             (lambda (match landscape columns)
                                               (declare (ignore match))
                                               (drawer landscape columns))
                                             :simple-calls t)))
      text)))

(defun docx-import-note (name text-xml fields title contents)
  "The note template of the template NAME (TEMPLATE-NOTE-TEXT): TITLE, a
keyword for each of FIELDS, then the document's text TEXT-XML as Org, the
numbers typed before its headings left to the export, CONTENTS true for a table
of contents. A text longer than a note may be is cut, and says so
\(OFFICE-WRITTEN-TEXT)."
  (let* ((*office-read-writing* t)
         (tree (xml-parse (format nil "<w:body>~{~a~}</w:body>" text-xml)))
         (body (first (xml-find-all tree "w:body")))
         (text (office-written-text (lambda (s) (when body (docx-read-body body s))))))
    (multiple-value-bind (text numbered) (template-without-typed-numbers (docx-import-page-drawers text))
      (let ((drawers (search (format nil "~%:EXPORT:~%") (format nil "~%~a" text)))
            (notes (office-written-text (lambda (s) (docx-read-footnote-lines text s)))))
        (template-note-text name (or title name) fields
                            (if (plusp (length notes)) (format nil "~a~%~a" text notes) text)
                            :contents contents :numbered numbered :drawers drawers)))))

;;; The whole

(defun docx-import-relations-of (name)
  "The part whose relations the part NAME of a Word document holds:
word/document.xml for word/_rels/document.xml.rels."
  (cl-ppcre:regex-replace "(?i)_rels/([^/]*)\\.rels$" name "\\1"))

(defun docx-import-made-part (part parts)
  "PART of PARTS, those of a template made from a Word document, each a cons of a
name and its contents, read as XML, or NIL."
  (let ((contents (cdr (assoc part parts :test #'string-equal))))
    (and contents
         (xml-standard-names (xml-parse (if (stringp contents) contents (office-xml-text contents)))
                             (office-reading-namespaces *office-reading*)))))

(defun docx-import-ids-shown (tree)
  "The ids of relations that elements of TREE, a part of a Word document, name, but
those of links clicked on, as the keys of a table."
  (let ((ids (make-hash-table :test 'equal)))
    (labels ((walk (node)
               (when (consp node)
                 (unless (cl-ppcre:scan "^(?:w:hyperlink|a:hlink[A-Za-z]*)$" (xml-name node))
                   (loop for (name . value) in (second node)
                         when (and (find #\: name) (not (uiop:string-prefix-p "xmlns:" name)))
                           do (setf (gethash value ids) t)))
                 (mapc #'walk (xml-children node)))))
      (when tree (mapc #'walk (xml-children tree))))
    ids))

(defun docx-import-note-fetched (parts)
  "Note, of PARTS, those of the template made of a Word document (a cons of a name
and its contents each), each picture shown from elsewhere (a web address) and each
field that fetches from elsewhere (INCLUDEPICTURE and the others DOCX-FIELD-REACH
names), its instruction read as the note read from a document reads it
\(DOCX-FIELD-INSTRUCTIONS), however many runs it is written in: Word acts on
them when a report written from the template opens, and whoever keeps what
they reach can see it was. Links clicked on are not noted; at most
*OFFICE-MOST-LISTED* named."
  (let ((targets (make-hash-table :test 'equal)))
    (loop for (name) in parts
          do (cond ((cl-ppcre:scan "(?i)\\.rels$" name)
                    (let ((rels (docx-import-made-part name parts))
                          (shown (docx-import-ids-shown
                                  (docx-import-made-part (docx-import-relations-of name) parts))))
                      (dolist (relation (and rels (xml-find-all rels "Relationship")))
                        ;; a link clicked on is not fetched: told by its type, and by nothing else going by its id
                        (when (and (string-equal (xml-attribute relation "TargetMode") "External")
                                   (not (and (cl-ppcre:scan "(?i)/hyperlink$" (or (xml-attribute relation "Type") ""))
                                             (not (gethash (or (xml-attribute relation "Id") "") shown)))))
                          (setf (gethash (or (xml-attribute relation "Target") "") targets) t)))))
                   ((cl-ppcre:scan "(?i)^word/.*\\.xml$" name)
                    (dolist (instruction (docx-field-instructions (docx-import-made-part name parts)))
                      (multiple-value-bind (reach what) (docx-field-reach instruction)
                        (when (eq reach :reaches)
                          (setf (gethash what targets) t)))))))
    (when (plusp (hash-table-count targets))
      (template-import-note
       (format nil "it fetches from elsewhere when a report opens, which whoever keeps it can see: ~{~a~^, ~} ~
(take them out in Word if they should not be)"
               (mapcar #'org-safe-line (office-listed (alexandria:hash-table-keys targets))))))))

(defparameter *docx-import-left-out*
  (loop for (regex . note)
          in `(("vbaProject|vbaData" . "its macros left out")
               ("^word/customizations" . "its own keys left out")
               ("^word/(?:charts|diagrams)/" . "its charts and diagrams left out")
               ("^word/(?:comments|people\\.xml|documenttasks/)" . "its comments left out")
               ("^word/recipientData" . "its mail merge data source left out")
               ("^word/(?:embeddings|activeX)/" . "its embedded objects and controls left out")
               ("^(?:word/webextensions|customUI)" . "its add-ins left out")
               ;; the company and manager, its own properties and labels, the data its fields were bound to
               ("^docProps/(?!core\\.xml$)|^customXml/"
                . "its properties, the picture of its first page and the data bound to it left out")
               (,(format nil "^~a$" (cl-ppcre:quote-meta-chars *template-design-file*))
                . ,(format nil "its part ~a left out: the template's design file has that name"
                           *template-design-file*)))
        collect (cons (cl-ppcre:create-scanner regex :case-insensitive-mode t) note))
  "The parts of a Word document that are never a template's, each (SCANNER . NOTE):
what tells one by its name, and what an import says of it.")

(defvar *docx-import-headers* '()
  "The names of the header and footer parts of the Word document being imported (DOCX-HEADER-NAMES).")

(defun docx-import-known-part-p (name)
  "True when NAME is that of a part every Word document may have."
  (or (cl-ppcre:scan #.(concatenate 'string "(?i)^word/(?:(?:document|styles|settings|numbering|fontTable|footnotes|"
                                            "endnotes|header|footer)\\d*\\.xml|theme/theme\\d*\\.xml|"
                                            "fonts/[^/]+\\.(?:odttf|ttf|otf))$")
                     name)
      (member name *docx-import-headers* :test #'string-equal)
      (member name '("[Content_Types].xml" "_rels/.rels" "docProps/core.xml") :test #'string-equal)))

(defparameter *docx-part-names*
  (cl-ppcre:create-scanner
   (concatenate 'string "^word/(?:media/image\\d*\\.[a-z]{3,4}|fonts/font\\d*\\.[a-z]{3,5}|"
                        "(?:theme/)?[a-z]+\\d*\\.xml)$"))
  "Matches the names programs give the parts of a Word document.")

(defun docx-import-part-name (part)
  "The name a template has for PART of the Word document it is made from, a word/
one in lower case, as Word reads it in any: its own where a program gave it
\(word/media/image1.png), else one like it with a number."
  (let ((name (if (string-equal "word/" part :end2 (min 5 (length part))) (string-downcase part) part)))
    (cond ((cl-ppcre:scan "(?i)^word/(?:.*/)?_rels/[^/]*\\.rels$" name)
           (office-relations-part (docx-import-part-name (docx-import-relations-of name))))
          ((or (not (uiop:string-prefix-p "word/" name))
               (cl-ppcre:scan *docx-part-names*
                              name))
           name)
          (t (cl-ppcre:register-groups-bind (directory extension) ("^word/((?:[a-z]+/)?).*?(\\.[a-z]{1,5})?$" name)
               (format nil "word/~a~a~@[~a~]" directory (template-import-own-name :part name "part_~d") extension))))))

(defun docx-import-part-left-out (name)
  "NIL when a template keeps the part NAME of the Word document being imported,
else what to say of its being left out. Kept are the parts every Word document is
made of (its text, styles, settings, lists, fonts, theme, headers and notes), the
few it needs outside word/, and pictures (OFFICE-PICTURE-PART-P)."
  (cond ((cdr (assoc-if (lambda (scanner) (cl-ppcre:scan scanner name)) *docx-import-left-out*)))
        ((or (docx-import-known-part-p name) (office-picture-part-p name)) nil)
        ;; the relations of a part kept
        ((cl-ppcre:scan "(?i)^word/(?:.*/)?_rels/[^/]*\\.rels$" name)
         (docx-import-part-left-out (docx-import-relations-of name)))
        ((cl-ppcre:scan "(?i)(?:^|/)media/" name)
         "its pictures that are no PNG, JPEG, GIF, BMP, TIFF or WebP left out")
        (t "its other parts a template has no use for left out")))

(defun docx-import-font-table-p (part)
  "True when PART of the Word document being imported is a table of fonts and
holds nothing else, so that nothing in it can show a font as a picture."
  (let ((root (and (office-entry part) (xml-root (office-reading-part part)))))
    (and root (string= (xml-name root) "w:fonts")
         (every (lambda (font)
                  (or (stringp font)
                      (and (string= (xml-name font) "w:font")
                           (every (lambda (fact) (or (stringp fact) (every #'stringp (xml-children fact))))
                                  (xml-children font)))))
                (xml-children root)))))

(defparameter *docx-known-relations*
  (concatenate 'string "officeDocument|core-properties|styles|settings|numbering|fontTable|theme|"
               "header|footer|footnotes|endnotes|image|font|hyperlink")
  "The kinds of relation a template made from a Word document keeps, as a regular expression.")

(defun docx-import-relation-kept-p (part relation fonts)
  "True when a template keeps RELATION, an element of the relations of PART of the
Word document being imported: one to a part it keeps, a picture where it is a
picture's, a font only where PART is a table of fonts (FONTS true); one to a
page or mail; and none of any other kind."
  (let* ((type (or (xml-attribute relation "Type") "")) (raw (or (xml-attribute relation "Target") "")))
    (flet ((type-p (regex) (cl-ppcre:scan (format nil "(?i)/(?:~a)$" regex) type)))
      (cond ((not (type-p *docx-known-relations*))
             nil)
            ;; a link to a file says where it is on its writer's computer
            ((equal (xml-attribute relation "TargetMode") "External")
             (cond ((template-import-link-p raw) (template-import-kept-link raw) t)
                   (t (template-import-note "its links to files on a computer made text") nil)))
            ;; a place in the document itself
            ((uiop:string-prefix-p "#" raw) t)
            ;; one program takes media/my%20logo.png as written, another as my logo.png: both are looked at
            (t (let ((entries (remove nil (list (office-entry (office-target-part part raw))
                                                (office-entry (office-target-part
                                                               part (tuatara.io:percent-decoded raw)))))))
                 (and entries
                      (loop for name in (mapcar (lambda (entry) (getf entry :name)) entries)
                            always (cond ((type-p "image") (office-picture-part-p name))
                                         ((docx-import-part-left-out name) nil)
                                         ((cl-ppcre:scan "(?i)^word/fonts/" name)
                                          (and fonts (type-p "font")))
                                         (t t))))))))))

(defun docx-import-relation-target (part relation)
  "What RELATION, an element of the relations of PART of the Word document being
imported, leads to, as a template has it: a part under the template's name for it."
  (let ((raw (or (xml-attribute relation "Target") "")))
    (if (or (equal (xml-attribute relation "TargetMode") "External") (uiop:string-prefix-p "#" raw))
        raw
        (let* ((entry (or (office-entry (office-target-part part raw))
                          (office-entry (office-target-part part (tuatara.io:percent-decoded raw)))))
               (name (getf entry :name)))
          (if (and (cl-ppcre:scan "^/?(?:[a-zA-Z]+/)*[A-Za-z]+\\d*\\.\\w+$" raw)
                   (string-equal name (docx-import-part-name name)))
              raw
              (concatenate 'string "/" (docx-import-part-name name)))))))

(defun docx-import-part-relations (part)
  "The relations of PART of the Word document being imported, two values: the XML
of those a template keeps (DOCX-IMPORT-RELATION-KEPT-P), written anew from what
was read, so that every program reads them as they were checked; and a table of
the ids of the others."
  (let ((ids (make-hash-table :test 'equal)) (rels (office-reading-part (office-relations-part part)))
        (fonts (docx-import-font-table-p part)))
    (values
     (with-output-to-string (out)
       (write-string "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>
<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">" out)
       (dolist (relation (and rels (xml-find-all rels "Relationship")))
         (if (docx-import-relation-kept-p part relation fonts)
             (format out "<Relationship~{ ~a=\"~a\"~}/>"
                     (loop for name in '("Id" "Type" "Target" "TargetMode")
                           for value = (if (string= name "Target")
                                           (docx-import-relation-target part relation)
                                           (xml-attribute relation name))
                           when (and value (or (string/= name "TargetMode") (string= value "External")))
                             collect name and collect (xml-escape value)))
             (setf (gethash (or (xml-attribute relation "Id") "") ids) t)))
       (write-string "</Relationships>" out))
     ids)))

(defparameter *docx-import-drawings-deepest* 8
  "How deep drawings may stand within the text of drawings and still be looked
through one by one for a picture left out; a deeper one goes whole.")

(defun docx-import-without-missing (xml part)
  "XML, the text of PART of a Word document imported, without what shows or names
a part the template does not keep (DOCX-IMPORT-PART-RELATIONS), so that Word
finds nothing missing: the innermost drawing of a picture, its text around it
kept; a picture's effects alone, the picture kept; a list's mark; a printer's
settings; a header; a page's background."
  (let ((ids (nth-value 1 (docx-import-part-relations part))))
    (labels ((naming-p (element)
               (cl-ppcre:do-register-groups (id)
                   ("\\s(?!w:)[\\w.-]+:(?:embed|link|id|pict|relid|dm|lo|qs|cs)\\s*=\\s*[\"']([^\"']*)[\"']" element)
                 (when (gethash (xml-text-value id) ids) (return t))))
             (without (xml name &optional instead)
               (xml-replace-elements xml name (lambda (e) (if (naming-p e) instead e))))
             ;; a picture among others in a group, or beside a text, goes alone
             (without-parts (element)
               (if (cl-ppcre:scan "<(?:wpg:|v:group|w:txbxContent)" element)
                   (without (without element "pic:pic") "v:imagedata")
                   element))
             (without-drawings (xml depth)
               (dolist (name '("w:drawing" "w:pict") xml)
                 (setf xml (xml-replace-elements
                            xml name
                            (lambda (element)
                              (cond ((not (naming-p element)) element)
                                    ((< depth *docx-import-drawings-deepest*)
                                     (multiple-value-bind (start end)
                                         (xml-element-inner element (cons 0 (length element)))
                                       (let ((inside (without-parts
                                                      (without-drawings (subseq element start end) (1+ depth)))))
                                         (unless (or (naming-p inside) (naming-p (subseq element 0 start)))
                                           (concatenate 'string (subseq element 0 start) inside
                                                        (subseq element end)))))))))))))
      (if (zerop (hash-table-count ids))
          xml
          (let ((marks (make-hash-table :test 'equal)))
            (setf xml (xml-replace-elements xml "w:hyperlink"
                                            (lambda (link)
                                              (if (naming-p (subseq link 0 (1+ (xml-tag-end link 0))))
                                                  (xml-element-inside link (cons 0 (length link)))
                                                  link))))
            (dolist (name '("a:hlinkClick" "a:hlinkHover" "a:ext" "w:printerSettings" "v:background"
                            "w:headerReference" "w:footerReference"))
              (setf xml (without xml name)))
            ;; what is filled with a picture is there still, not filled
            (setf xml (without xml "a:blipFill" "<a:noFill/>"))
            (setf xml (xml-replace-elements xml "w:numPicBullet"
                                            (lambda (element)
                                              (if (naming-p element)
                                                  (let ((mark (xml-value element "w:numPicBullet" "w:numPicBulletId")))
                                                    (setf (gethash mark marks) t)
                                                    nil)
                                                  element))))
            (when (plusp (hash-table-count marks))
              (setf xml (xml-replace-elements xml "w:lvlPicBulletId"
                                              (lambda (element)
                                                (unless (gethash (xml-value element "w:lvlPicBulletId") marks)
                                                  element)))))
            (without-drawings xml 0))))))

(defun docx-import-shown (xml part)
  "XML, the text of PART of a Word document imported, as the template keeps it:
its changes accepted (DOCX-IMPORT-CHANGED), its fields as a template has them
\(DOCX-IMPORT-FORM-FIELDS), nothing in it but what is known to name nobody
\(DOCX-IMPORT-KNOWN), and no part left out shown or named."
  (docx-import-known (docx-import-without-missing (docx-import-form-fields (docx-import-changed xml nil)) part)))

(defun docx-import-content-types (xml)
  "The [Content_Types].xml of a template made from the Word document whose own is
XML: the kind of each part the template keeps, and of the files a document has by
the ends of their names; its main part a document's, not one with macros."
  (flet ((type (element)
           (let ((type (or (xml-attribute element "ContentType") "")))
             (if (cl-ppcre:scan "(?i)^application/vnd\\.ms-word\\.(?:document|template)\\.macroEnabled\\.main\\+xml$"
                                type)
                 "application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"
                 type))))
    (let ((types (xml-root (xml-parse xml))))
      (with-output-to-string (out)
        (format out "~a<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">"
                *xml-declaration*)
        (dolist (element (remove-if #'stringp (xml-children types)))
          (let ((kind (xml-local-name element)) (type (type element)))
            (when (cl-ppcre:scan "^(?:application|image)/[\\w.+-]+$" type)
              (cond ((and (string= kind "Default")
                          (cl-ppcre:scan "(?i)^(?:xml|rels|png|jpe?g|jfif|gif|bmp|tiff?|webp|odttf|ttf|otf)$"
                                         (or (xml-attribute element "Extension") "")))
                     (format out "<Default Extension=\"~a\" ContentType=\"~a\"/>"
                             (xml-attribute element "Extension") type))
                    ((string= kind "Override")
                     (let ((part (string-left-trim "/" (or (xml-attribute element "PartName") ""))))
                       (unless (docx-import-part-left-out part)
                         (format out "<Override PartName=\"/~a\" ContentType=\"~a\"/>"
                                 (xml-escape (docx-import-part-name part)) type))))))))
        (write-string "</Types>" out)))))

(defun docx-import-check-xml (name)
  "Refuse the Word document being imported when its part NAME, named as XML, is
something else, or XML that another program would read in another way than it is
read and checked here: not in UTF-8, with a document type of its own, or
beginning as a drawing."
  (let* ((text (or (office-reading-text name) ""))
         (head (string-left-trim ; a byte order mark, and spaces
                '(#\ZERO_WIDTH_NO-BREAK_SPACE #\Space #\Tab #\Newline #\Return)
                (subseq text 0 (min 4096 (length text))))))
    (flet ((refused (what)
             (refuse "The document's part ~a ~a, as Word writes none: nothing made" name what)))
      (when (or (find (code-char 0) text)
                (uiop:string-prefix-p "utf" (office-xml-encoding (office-reading-octets-of name)))
                (not (cl-ppcre:scan "\\A(?:<|\\z)" head))
                (and (uiop:string-prefix-p "<?xml" head) (not (search "?>" head))))
        (refused "is no XML in UTF-8"))
      (cl-ppcre:do-register-groups (encoding)
          ("\\A<\\?xml\\s[^>]*?encoding\\s*=\\s*[\"']([^\"']*)" head)
        (unless (member encoding '("UTF-8" "US-ASCII") :test #'string-equal)
          (refused (format nil "says it is ~s, not UTF-8" encoding))))
      (when (search "<!DOCTYPE" text) (refused "has a document type of its own"))
      (when (cl-ppcre:scan "(?i)<(?:[\\w.-]+:)?svg[\\s>/]" head) (refused "is a drawing")))))

(defun docx-import-parts (entries document)
  "The parts of the Word half of a template made from the document being
imported, ENTRIES the names of its parts, as a list of conses of a name and
contents: DOCUMENT as its word/document.xml, its headers' and footers' fields
made places, every part kept as it is but those the import changes (footnotes'
text, settings, relations) or leaves out (DOCX-IMPORT-PART-LEFT-OUT), each left
out noted (TEMPLATE-IMPORT-NOTE)."
  (let ((parts '())
        (headers *docx-import-headers*))
    (dolist (entry entries (nreverse parts))
      (tuatara.runtime:job-check-stop)
      ;; Word reads part names in any case: they are told apart, and written, in lower case
      (let ((name (docx-import-part-name entry))
            (*template-import-part* entry)
            (left-out (docx-import-part-left-out entry)))
        (flet ((keep (contents) (push (cons name contents) parts)))
          (when (and (not left-out)
                     (or (cl-ppcre:scan "(?i)\\.(?:xml|rels)$" name) (member entry headers :test #'string=)))
            (docx-import-check-xml entry))
          (cond
            (left-out (template-import-note left-out))
            ((string= name "word/document.xml") (keep (docx-import-shown document entry)))
            ;; a report writes these facts of its own; the document's author and dates are not the template's
            ((string-equal entry "docProps/core.xml")
             (push (cons "docProps/core.xml" (docx-core "" "")) parts))
            ((member name '("word/footnotes.xml" "word/endnotes.xml") :test #'string=)
             ;; the separators kept, the notes of the text left out
             (keep (docx-import-shown (xml-replace-elements (office-reading-text entry)
                                                            (if (search "footnotes" name) "w:footnote" "w:endnote")
                                                            (lambda (note)
                                                              (and (search "w:type=" note :end2 (position #\> note))
                                                                   note)))
                                      entry)))
            ((string= name "word/_rels/settings.xml.rels")
             (template-import-note "the link to its attached template left out"))
            ((member entry headers :test #'string=)
             (keep (docx-import-shown (docx-import-fields-in (docx-import-changed (office-reading-text entry) nil))
                                      entry)))
            ;; word/_rels/document.xml.rels holds the relations of word/document.xml
            ((cl-ppcre:scan "(?i)^(?:.*/)?_rels/[^/]*\\.rels$" name)
             (keep (values (docx-import-part-relations (docx-import-relations-of entry)))))
            ((string-equal entry "[Content_Types].xml") (keep (docx-import-content-types (office-reading-text entry))))
            ;; any other part of Word's own (its settings, its styles, a glossary)
            ((cl-ppcre:scan "^word/.*\\.xml$" name)
             (let* ((xml (office-reading-text entry)) (shown (docx-import-shown xml entry)))
               (keep (if (string= xml shown) (office-reading-octets-of entry) shown))))
            (t (keep (office-reading-octets-of entry)))))))))

(defun docx-names-writer-p (tree)
  "True when an element of TREE, a part of a Word document, says who wrote or changed something."
  (labels ((walk (node)
             (and (consp node)
                  (or (xml-attribute node "w:author") (some #'walk (xml-children node))))))
    (some #'walk (xml-children tree))))

(defun docx-import-refuse-active (path parts)
  "Refuse the Word document at PATH, being imported, when one of PARTS, the
parts of the template made of it (each a cons of a name and its contents, a
string or octets), still holds a field *DOCX-REACHING-FIELDS* keeps
:AS-TEXT, an embedded object, a control, a document taken in or a mail merge, or
a field that two programs would read as two (DOCX-DIVIDED-FIELD-P), or the name
of whoever changed it (DOCX-NAMES-WRITER-P):
each part of Word's text read
again as Word reads it, whatever prefixes it binds and however its fields are
written, so that nothing that runs when a report opens is ever kept."
  (loop for (name . contents) in parts
        when (cl-ppcre:scan "(?i)^word/.*\\.xml$" name)
          do (tuatara.runtime:job-check-stop)
             (let* ((text (if (stringp contents) contents (office-xml-text contents)))
                    (tree (xml-standard-names (xml-parse text) (office-reading-namespaces *office-reading*)))
                    (field (find :as-text (docx-field-instructions tree) :key #'docx-field-imported)))
               (when (or field (some (lambda (name) (xml-find-all tree name))
                                     '("w:object" "w:control" "w:altChunk" "w:mailMerge"))
                         (xml-find-all tree "OLEObject" :local t))
                 (refuse "~a holds ~:[an embedded object, a control, a document or a mail merge~*~;a ~a field~] in ~a ~
that would still run when a report opens: nothing made"
                         (tuatara.io:native-file-name path) field (and field (docx-field-name field)) name))
               (when (docx-names-writer-p tree)
                 (refuse "~a names who changed it in ~a, as no office program writes it: nothing made"
                         (tuatara.io:native-file-name path) name))
               (when (docx-divided-field-p tree)
                 (refuse "~a holds a field in ~a that one program reads as another than the next does: nothing made"
                         (tuatara.io:native-file-name path) name)))))

(defun docx-import-check-parts (path)
  "Take out and refuse parts of the Word document at PATH being imported as
TEMPLATE-IMPORT-CHECK-PARTS does, and refuse it when its text is not where a
template's is."
  (template-import-check-parts path)
  (unless (string-equal (office-main-part) "word/document.xml")
    (refuse "~a keeps its text in ~a, not word/document.xml as a template's is: nothing made"
            (tuatara.io:native-file-name path) (office-main-part))))

(defun docx-import-section-headers (section parts)
  "The headers and footers of SECTION, the page settings of the text of the
Word document being imported, for the LaTeX half: an alist of :HEADER, :FOOTER,
:FIRST-HEADER and :FIRST-FOOTER and the XML each has in PARTS. An even page's
has no place there."
  (let ((rels (office-part-relations (office-main-part))) (headers '()))
    (cl-ppcre:do-register-groups (element type id)
        ("<w:(header|footer)Reference w:type=\"(\\w+)\" r:id=\"([^\"]+)\"" (or section ""))
      (let* ((target (office-relation-target rels id))
             (part (and target (cdr (assoc (docx-import-part-name target) parts :test #'string-equal)))))
        (when (and (stringp part) (member type '("default" "first") :test #'string=))
          (push (cons (intern (format nil "~:[~;FIRST-~]~:@(~a~)" (string= type "first") element) :keyword) part)
                headers))))
    (nreverse headers)))

(defun docx-import (path name &key (directory (concatenate 'string (docx-templates-directory) name "/"))
                                (tex (concatenate 'string (latex-templates-directory) name ".tex"))
                                note)
  "Make of the Word document at PATH the template NAME, its Word half in
DIRECTORY and its LaTeX half TEX, and its note template NOTE (NAME.org in
NOTE-TEMPLATES-DIRECTORY, unless given), as this file's header says, its
pictures in the directory NAME-media beside NOTE. Returns the note template's
path, and what to say of it as TEMPLATE-IMPORT-RESULT does. Signals
an error when it cannot be read; writes over nothing that exists."
  (let* ((*office-reading* (docx-reading-of path))
         (*template-import* (make-template-import))
         (*docx-import-page-key* (tuatara.io:random-name))
         (*docx-import-headers* '())
         (note (or note (concatenate 'string (note-templates-directory) name ".org")))
         (media (template-import-media note name)))
    (docx-reading-setup)
    (template-import-check-free (list directory tex note media))
    (docx-import-check-parts path)
    (template-import-note-changes (docx-changes-listed))
    (setf *docx-import-headers*
          (docx-header-names (mapcar (lambda (e) (getf e :name)) (office-reading-entries *office-reading*))
                             (office-reading-part (office-relations-part (office-main-part)))))
    (let* ((*template-import-part* "word/document.xml")
           (document (docx-import-changed (or (office-reading-text "word/document.xml")
                                             (refuse "~a holds no Word document" (tuatara.io:native-file-name path)))
                                         t)))
      (multiple-value-bind (front text-xml section before after governing) (docx-import-split document)
        (multiple-value-bind (front contents) (docx-import-contents front)
          (let* ((front (docx-import-fields-in front :front t))
                 (title (template-import-title "docProps/core.xml"))
                 (final (cl-ppcre:regex-replace-all "<w:type w:val=\"[^\"]*\"/>" (or section "") ""))
                 (new-document (concatenate 'string before front (docx-place-paragraph "body") final after))
                 (entries (mapcar (lambda (e) (getf e :name)) (office-reading-entries *office-reading*)))
                 ;; the text is the document's own; its fields that tell of its writer are none of it
                 (text-xml (mapcar (lambda (xml)
                                     (if (cl-ppcre:scan "<w:(?:fldSimple|instrText)[\\s>]" xml)
                                         (docx-import-form-fields xml :text t)
                                         xml))
                                   text-xml))
                 (marked-xml text-xml)
                 (parts '()))
            ;; later sections, sideways or in columns: page settings in the note
            (multiple-value-bind (marked words) (docx-import-section-marks text-xml governing section)
              (setf marked-xml marked)
              (dolist (w words) (template-import-note w)))
            (setf parts (docx-import-parts entries new-document))
            (docx-import-refuse-active path parts)
            (docx-import-note-fetched parts)
            (push (cons *template-design-file* (docx-import-design text-xml)) parts)
            ;; written once all is made: the Word half, the LaTeX half, the pictures and the note
            (let* ((latex (docx-import-latex name front (docx-import-section-headers section parts) section
                                             (template-import-fields *template-import*) contents))
                   (*office-read-media* (abbreviated-path media))
                   (*office-read-pictures* (make-import-pictures))
                   (text (docx-import-note name marked-xml (template-import-fields *template-import*)
                                           title contents)))
              (template-import-commit
               (list directory tex note media)
               (append (loop for (part . contents) in parts
                             collect (cons (concatenate 'string directory part) contents))
                       (list (cons tex latex))
                       (template-import-media-files parts)
                       (list (cons note text)))))
            (template-import-result note)))))))
