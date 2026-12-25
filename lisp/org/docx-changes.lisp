;;;; lisp/org/docx-changes.lisp --- Who changed what in a Word document with tracked changes.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; A tracked change is an element that names who made it and when. It may
;;;; stand around words, within the properties of a paragraph, a row or a
;;;; cell, or within another person's change. The parts of the document are
;;;; walked whole, each element looked at, so that a change is listed wherever
;;;; it stands, also where the document's text is not read; one of a kind not
;;;; known here is listed by its element's name.

(in-package #:tuatara.defaults)

(defparameter *docx-changes*
  '(("w:ins" :inserted) ("w:del" :deleted)
    ("w:moveTo" :inserted "Moved here") ("w:moveFrom" :deleted "Moved from here")
    ("w14:conflictIns" :inserted "Inserted, against another's change")
    ("w14:conflictDel" :deleted "Deleted, against another's change")
    ("w:cellIns" :inserted "Cell inserted") ("w:cellDel" :deleted "Cell deleted"))
  "The elements of a Word document that hold what a tracked change put in or took
out, or say it of a row, a cell or the end of a paragraph, each (NAME WHAT WORDS):
WHAT :INSERTED or :DELETED, WORDS how the note lists it when not as that.")

(defparameter *docx-other-changes*
  (let ((table (make-hash-table :test 'equal)))
    (loop for (words . names) in
          '((:formatting "w:rPrChange" "w:pPrChange" "w:sectPrChange" "w:tblPrChange" "w:tblPrExChange" "w:trPrChange"
             "w:tcPrChange")
            ("Column widths changed" "w:tblGridChange")
            ("Numbering changed" "w:numberingChange")
            ("Cells merged or split" "w:cellMerge")
            ("Beginning of words moved from here" "w:moveFromRangeStart")
            ("Beginning of words moved here" "w:moveToRangeStart")
            ("Content control or its marks changed" "w:customXmlInsRangeStart" "w:customXmlDelRangeStart"
             "w:customXmlMoveFromRangeStart" "w:customXmlMoveToRangeStart" "w14:customXmlConflictInsRangeStart"
             "w14:customXmlConflictDelRangeStart"))
          do (dolist (name names) (setf (gethash name table) words)))
    table)
  "The other elements of a Word document that tell of a tracked change, each with
how the note lists it, :FORMATTING for one to a look.")

(defun docx-change-did (element)
  "What ELEMENT of a Word document, a tracked change, did, :INSERTED or :DELETED;
NIL for any other element."
  (second (assoc (xml-name element) *docx-changes* :test #'equal)))

(defun docx-change-words (element)
  "How the note lists the tracked change ELEMENT of a Word document tells of:
:INSERTED, :DELETED, :FORMATTING or words; for an element not known that names
who changed something, words with its name; NIL for one that is no change."
  (let* ((name (xml-name element)) (change (assoc name *docx-changes* :test #'equal)))
    (cond ((null name) nil)
          (change (or (third change) (second change)))
          ((gethash name *docx-other-changes*))
          ;; a comment names who wrote it, not a change
          ((or (and (xml-attribute element "w:author") (string/= name "w:comment"))
               (uiop:string-suffix-p name "Change"))
           (format nil "Another change (~a)" name)))))

(defun docx-change-maker (element)
  "What a tracked change ELEMENT of a Word document did, who made it and when, as a list."
  (list (docx-change-did element) (xml-attribute element "w:author") (xml-attribute element "w:date")))

(defun docx-end-changes (paragraph)
  "The elements of PARAGRAPH, a w:p of a Word document, that say a tracked change
put in or took out its end: more than one where one person's was taken out by
another."
  (remove-if-not #'docx-change-did (xml-children (xml-child (xml-child paragraph "w:pPr") "w:rPr"))))

(defun docx-end-said-p (paragraph end)
  "True when the change END to the end of PARAGRAPH is one with the change that
holds every word of it: one made by the same author at the same time."
  (let ((held (remove-if (lambda (child)
                           (member (xml-name child)
                                   '(nil "w:pPr" "w:proofErr" "w:bookmarkStart" "w:bookmarkEnd")
                                   :test #'equal))
                         (xml-children paragraph))))
    (and held (every (lambda (child) (equal (docx-change-maker child) (docx-change-maker end))) held))))

;;; The list of them

(define-record (docx-revision (:copier nil))
  "A tracked change of a Word document, as the note lists it."
  (kind nil :documentation "What a tracked change of a Word document did, as DOCX-CHANGE-WORDS says it.")
  (maker nil :documentation "What a tracked change of a Word document put in or took out, its author and its date
\(DOCX-CHANGE-MAKER).")
  (words "" :documentation "The words a tracked change of a Word document is about, or what stands for them.")
  (around nil :documentation "The tracked change, a DOCX-REVISION, that one of a Word document stands within, or NIL."))

(define-record (docx-walk (:constructor make-docx-walk ()) (:copier nil))
  "What a walk over a part of a Word document has met."
  (text (make-office-output (make-string 4096))
        :documentation "The words a walk over a part of a Word document has met.")
  (found (make-array 16 :adjustable t :fill-pointer 0)
         :documentation "The tracked changes a walk over a part of a Word document has met, each a DOCX-REVISION."))

(defun docx-walk-put (walk words)
  "Add WORDS, a string, to those WALK, a DOCX-WALK, has met."
  (office-put (docx-walk-text walk) words 0 (length words)))

(defun docx-walk-note (walk element around &key (kind (docx-change-words element))
                                             (words (if (string= (xml-name element) "w:sectPrChange")
                                                        "[page settings]"
                                                        "[no words]")))
  "Add to what WALK, a DOCX-WALK, has met the tracked change ELEMENT tells of, of
KIND, within the DOCX-REVISION AROUND or NIL; WORDS stand for its own where it
has none. Returns its DOCX-REVISION."
  (let ((revision (make-docx-revision :kind kind :maker (docx-change-maker element) :words words :around around)))
    (vector-push-extend revision (docx-walk-found walk))
    revision))

(defun docx-walk-words-since (walk start revisions)
  "Give each of REVISIONS the words WALK, a DOCX-WALK, has met since START, no
more of them than a value is shown of; where they are only a tab or a line break,
its name; where there are none, what stands for them already."
  (when revisions
    (let* ((output (docx-walk-text walk))
           (words (subseq (office-output-text output) start
                          (min (office-output-fill output) (+ start *office-value-length-limit* 1)))))
      (when (string/= words "")
        (let ((words (office-changed-text words)))
          (dolist (revision revisions) (setf (docx-revision-words revision) words)))))))

(defun docx-hidden-change (change now)
  "How the note lists CHANGE, a w:rPrChange of a Word document to the properties
NOW: words hidden or shown again by it said so, else :FORMATTING."
  (flet ((hidden-p (look) (docx-read-on-p (xml-child look "w:vanish"))))
    (let ((before (hidden-p (xml-child change "w:rPr"))) (now (hidden-p now)))
      (cond ((and now (not before)) "Hidden") ((and before (not now)) "No longer hidden") (t :formatting)))))

(defun docx-walk-properties (walk properties around)
  "Add to what WALK, a DOCX-WALK, has met each tracked change in PROPERTIES, those
of a run, a paragraph, a table, a row or a cell of a Word document, but those to a
paragraph's end. Returns two values: the DOCX-REVISIONs whose words are those of
what has the properties, and the last that put it in or took it out, or AROUND."
  (let ((noted '()) (within around))
    (labels ((look (node)
               (let ((in (xml-name node)))
                 (dolist (child (xml-children node))
                   (when (consp child)
                     (let ((did (docx-change-did child)) (kind (docx-change-words child)))
                       (cond ((null kind))
                             ;; a paragraph's end, told of after its words
                             ((and did (string= (xml-name properties) "w:pPr")
                                   (eq node (xml-child properties "w:rPr"))))
                             (did (let ((revision (docx-walk-note
                                                   walk child within
                                                   :kind (cond ((string= in "w:numPr") "Numbering changed")
                                                               ((string/= in "w:trPr") kind)
                                                               ((eq did :deleted) "Row deleted")
                                                               (t "Row inserted")))))
                                    (push revision noted)
                                    (when (member in '("w:trPr" "w:tcPr") :test #'string=)
                                      (setf within revision))))
                             ((string= in "w:sectPr") (docx-walk-note walk child around))
                             (t (push (docx-walk-note walk child around
                                                      :kind (if (string= (xml-name child) "w:rPrChange")
                                                                (docx-hidden-change child node)
                                                                kind))
                                      noted))))
                     (look child))))))
      (look properties))
    (values noted within)))

(defparameter *docx-change-things*
  '(("w:tab" . #.(string #\Tab)) ("w:br" . #.(string #\Newline)) ("w:cr" . #.(string #\Newline))
    ("w:noBreakHyphen" . "-") ("w:softHyphen" . "-")
    ("w:footnoteReference" . "[footnote]") ("w:endnoteReference" . "[endnote]") ("w:commentReference" . "[comment]")
    ("w:altChunk" . "[a chunk of another document]"))
  "What stands in the list of tracked changes for an element of a Word document that is no words.")

(defun docx-walk-element (walk node around)
  "Add to what WALK, a DOCX-WALK, has met what NODE, an element of a Word document
that is no tracked change itself, holds, within the DOCX-REVISION AROUND or NIL."
  (office-check-stop)
  (let* ((name (xml-name node)) (output (docx-walk-text walk)) (start (office-output-fill output))
         (noted '()) (within around))
    (flet ((is (&rest names) (member name names :test #'string=))
           (new-p () (> (office-output-fill output) start))
           (properties-p (child)
             (member (xml-name child) '("w:pPr" "w:rPr" "w:tblPr" "w:tblPrEx" "w:trPr" "w:tcPr") :test #'equal)))
      (cond ((is "w:sym") (docx-walk-put walk (docx-symbol-words node)))
            ;; a look of its own, told by what it is of
            ((is "w:style" "w:lvl")
             (docx-walk-put walk (if (is "w:lvl")
                                     (format nil "[a list's level ~a] " (or (xml-attribute node "w:ilvl") ""))
                                     (format nil "[the style ~a] " (or (xml-attribute (xml-child node "w:name") "w:val")
                                                                       ""))))))
      (let ((thing (rest (assoc name *docx-change-things* :test #'string=))))
        (when thing (docx-walk-put walk thing)))
      (dolist (child (xml-children node))
        (when (properties-p child)
          (multiple-value-bind (of-it last) (docx-walk-properties walk child within)
            (setf noted (append of-it noted))
            (when (is "w:tr" "w:tc") (setf within last)))))
      (dolist (child (xml-children node))
        (unless (or (stringp child) (properties-p child)) (docx-walk-node walk child within)))
      (when (and (is "w:drawing" "w:pict" "w:object") (not (new-p)))
        (docx-walk-put walk (if (is "w:object") "[an embedded object]" "[picture]")))
      (docx-walk-words-since walk start noted)
      (when (is "w:p")
        (dolist (end (docx-end-changes node))
          (unless (or (docx-end-said-p node end)
                      (and around (equal (docx-change-maker end) (docx-revision-maker around))))
            (setf within (docx-walk-note walk end within
                                         :kind (if (eq (docx-change-did end) :deleted)
                                                   "End of a paragraph deleted"
                                                   "End of a paragraph inserted")
                                         :words "[an empty paragraph]"))
            (docx-walk-words-since walk start (list within))))
        (when (new-p) (docx-walk-put walk " "))))))

(defun docx-walk-alternate (walk node around)
  "Add to what WALK, a DOCX-WALK, has met what NODE, a w:p's or a run's
mc:AlternateContent, holds within AROUND: Word's newer form of it, and of the one
for other programs, which says the same again, the changes the newer has not."
  (flet ((forms (name)
           (loop for child in (xml-children node)
                 when (equal (xml-name child) name) do (docx-walk-element walk child around)))
         (key (revision) (list (docx-revision-kind revision) (docx-revision-maker revision)
                               (docx-revision-words revision))))
    (let* ((found (docx-walk-found walk)) (output (docx-walk-text walk)) (first (fill-pointer found)))
      (forms "mc:Choice")
      (let ((fill (office-output-fill output)) (between (fill-pointer found)) (said (make-hash-table :test 'equal)))
        (forms "mc:Fallback")
        (when (< first between (fill-pointer found))
          (loop for i from first below between do (setf (gethash (key (aref found i)) said) t))
          (let ((more (remove-if (lambda (revision) (gethash (key revision) said)) (subseq found between))))
            (setf (fill-pointer found) between)
            (map nil (lambda (revision) (vector-push-extend revision found)) more)))
        ;; its words once
        (when (> fill 0) (when (find "mc:Choice" (xml-children node) :key #'xml-name :test #'equal)
                           (setf (office-output-fill output) fill)))))))

(defun docx-walk-node (walk node around)
  "Add to what WALK, a DOCX-WALK, has met the words and the tracked changes in
NODE, an element of a Word document, which stands within the DOCX-REVISION AROUND
or NIL. A change within another is met too, but for one that says the same again:
the same done by the same author at the same time. Complexity: O(NODE)."
  (let ((name (xml-name node)) (kind (docx-change-words node)))
    (cond ((member name '("w:t" "w:delText" "m:t" "w:instrText" "w:delInstrText") :test #'string=)
           (docx-walk-put walk (xml-all-text node)))
          ((string= name "mc:AlternateContent") (docx-walk-alternate walk node around))
          ((null kind) (docx-walk-element walk node around))
          (t (let ((revision (if (and around (docx-change-did node)
                                      (equal (docx-change-maker node) (docx-revision-maker around))
                                      (or (keywordp kind) (equal kind (docx-revision-kind around))))
                                 around
                                 (docx-walk-note walk node around)))
                   (start (office-output-fill (docx-walk-text walk))))
               (docx-walk-element walk node revision)
               (unless (eq revision around) (docx-walk-words-since walk start (list revision))))))))

(defun docx-part-changes (part)
  "The tracked changes in the PART of the Word document being read, each a
DOCX-REVISION, in the document's order: a look that one person changed in runs
beside each other once, with the words of all; a move's beginning only where the
words moved are not listed."
  (let ((walk (make-docx-walk)) (moved (make-hash-table :test 'equal)) (changes '()))
    (dolist (child (xml-children (office-reading-part part)))
      (when (consp child) (docx-walk-node walk child nil)))
    (loop for revision across (docx-walk-found walk)
          do (setf (gethash (cons (docx-revision-kind revision) (rest (docx-revision-maker revision))) moved) t))
    (loop for revision across (docx-walk-found walk)
          for kind = (docx-revision-kind revision)
          for last = (first changes)
          do (cond ((and (stringp kind) (uiop:string-prefix-p "Beginning of words moved" kind)
                         (gethash (cons (if (uiop:string-suffix-p kind "from here") "Moved from here" "Moved here")
                                        (rest (docx-revision-maker revision)))
                                  moved)))
                   ((and last (member kind '(:formatting "Hidden" "No longer hidden") :test #'equal)
                         (equal kind (docx-revision-kind last))
                         (equal (docx-revision-maker revision) (docx-revision-maker last))
                         (eq (docx-revision-around revision) (docx-revision-around last)))
                    (when (<= (length (docx-revision-words last)) *office-value-length-limit*)
                      (setf (docx-revision-words last)
                            (format nil "~a ~a" (docx-revision-words last) (docx-revision-words revision)))))
                   (t (push revision changes))))
    (nreverse changes)))

(defparameter *docx-change-scanner*
  (cl-ppcre:create-scanner
   (format nil "[<:](?:~{~a~^|~})[\\s/>]|Change[\\s/>]|author\\s*="
           (mapcar (lambda (name) (subseq name (1+ (position #\: name))))
                   (append (mapcar #'first *docx-changes*) (alexandria:hash-table-keys *docx-other-changes*)))))
  "Matches where the text of a part of a Word document may hold a tracked change,
whatever prefix it writes its names with.")

(defun docx-text-parts ()
  "The parts of the Word document being read that are XML, the main one first, each
a list of its name and what its text holds: :CHANGES, tracked ones, :FIELDS, :WORDS,
or :UNREAD alone for one that cannot be read. What a part is called, what type it is
given and how relations lead to it say nothing of it (OFFICE-PART-XML-P); the
relations and the content types themselves are left out. Each text is looked through
once. Complexity: O(the parts)."
  (let ((kept (office-reading-parts *office-reading*)) (main (office-main-part)))
    (or (gethash :texts kept)
        (setf (gethash :texts kept)
              (loop for name in (cons main (remove main (mapcar (lambda (entry) (getf entry :name))
                                                                (office-reading-entries *office-reading*))
                                                   :test #'string-equal))
                    when (and (not (cl-ppcre:scan (concatenate 'string "(?i)/\\z|_rels/[^/]*\\.rels\\z|"
                                                               "\\A(?:\\(\\S+\\) )?\\[Content_Types\\]\\.xml\\z")
                                                  name))
                              (office-part-xml-p name))
                      collect (cons name
                                    (handler-case
                                        (let ((text (or (office-reading-text name :keep nil) "")))
                                          (office-check-stop)
                                          (loop for (what scanner) in `((:changes ,*docx-change-scanner*)
                                                                        (:fields "[<:](?:fldSimple|instrText)[\\s/>]")
                                                                        (:words "(?:>|<!\\[CDATA\\[)[^<>\\w]*\\w"))
                                                when (cl-ppcre:scan scanner text) collect what))
                                      (error (condition)
                                        ;; without its main part there is nothing to show
                                        (when (string-equal name main) (error condition))
                                        '(:unread)))))))))

(defun docx-changes-listed ()
  "The tracked changes of the Word document being read, wherever they stand in its
parts (DOCX-TEXT-PARTS), as OFFICE-CHANGES-SECTION lists them: each (KIND AUTHOR DATE WORDS WITHIN),
WITHIN saying the change of another it stands in, and its part when that is not
the main one. Complexity: O(the parts that hold a change)."
  (let ((main (office-main-part)))
    (loop for (part . holds) in (docx-text-parts)
          when (member :changes holds)
            nconc (loop for revision in (docx-part-changes part)
                        for (nil author date) = (docx-revision-maker revision)
                        for around = (docx-revision-around revision)
                        collect (list (docx-revision-kind revision) author date (docx-revision-words revision)
                                      (format nil "~@[in what was ~a~]~:[~;, ~]~@[in ~a~]"
                                              (and around
                                                   (destructuring-bind (did author date) (docx-revision-maker around)
                                                     (declare (ignore date))
                                                     (format nil "~:[inserted~;deleted~] by ~a" (eq did :deleted)
                                                             (office-change-author author))))
                                              (and around (string-not-equal part main))
                                              (and (string-not-equal part main) part)))))))
