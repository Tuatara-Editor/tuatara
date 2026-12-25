;;;; lisp/viewers/svg-metadata.lisp --- What an SVG picture says of itself: titles, comments, its RDF.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; An SVG is XML: its drawing is plain text that anyone can open and read. What
;;;; is not drawn is what a report of it is for: the titles and descriptions, the
;;;; comments, the RDF of its metadata (read as XMP is, xmp.lisp), and words that
;;;; stand where the format has no place for them.

(in-package #:tuatara.defaults)

(defparameter *svg-most-read* (* 8 1024 1024)
  "The most octets of an SVG picture read for the note: what comes after them is said not to be read.")

(defparameter *svg-program-attributes* '("sodipodi:docname" "inkscape:export-filename" "inkscape:version" "generator")
  "The attributes of an SVG in which the program that drew it says something of the file, listed in the note.")

(defparameter *svg-text-elements*
  '("text" "tspan" "tref" "textPath" "altGlyph" "style" "script" "a" "flowRoot" "flowPara" "flowSpan" "flowDiv" "p"
    "div" "span" "solidColor")
  "The elements of an SVG whose text is drawn, or is part of how it is drawn.")

(defun svg-text (octets)
  "The first *SVG-MOST-READ* octets of the SVG in OCTETS as text, the octet it
begins at, how many octets wide a character's unit is, where it ends, and the order
of its octets, :BIG or :LITTLE; NIL when
the report has no room for it."
  (let ((end (min (length octets) *svg-most-read*)))
    (when (report-room-p end)
      (multiple-value-bind (marked size) (text-mark octets 0 end)
        (let ((wide (cond ((and marked (wide-encoding-p marked)) marked)
                          (marked nil)
                          ((eql 0 (tuatara.text:octet-at octets 0)) :utf-16be)
                          ((eql 0 (tuatara.text:octet-at octets 1)) :utf-16le)))
              (start (or size 0)))
          (values (if wide
                      (utf-16-text octets :start start :end end :big-endian (eq wide :utf-16be) :whole t)
                      (tuatara.text:lenient-string octets :start start :end end :replacement (code-char #xFFFD)))
                  start (if wide 2 1) end (if (eq wide :utf-16be) :big :little)))))))

(defun svg-octets-p (octets)
  "True when OCTETS, those a file begins with, are XML whose first element is an SVG picture, in UTF-8 or UTF-16."
  (let ((text (svg-text (subseq octets 0 (min (length octets) tuatara.io:+binary-sample+)))))
    (and text (find #\< text :end (min 100 (length text)))
         (block nil
           (map-report-xml-pieces
            (lambda (kind start end)
              (when (eq kind :tag)
                (return (string= "svg" (tuatara.text:xml-unprefixed (xml-tag-parts text start end))))))
            text)
           nil))))

(defun account-for-rdf (start end width order)
  "Say that the octets from START below END of the file are RDF, WIDTH octets a
character's unit, in ORDER, :BIG or :LITTLE: XMP-SECTIONS reads them, whether or not they have the marks of a
packet of XMP."
  (if (and *file-account* (< (length (file-account-rdf *file-account*)) *metadata-most-fields*))
      (push (list start end width order) (file-account-rdf *file-account*))
      (account-for start end :not-read "the RDF of the SVG")))

(defparameter *svg-types*
  (cl-ppcre:create-scanner
   (concatenate 'string "^DOCTYPE\\s+svg(?:\\s+PUBLIC\\s+\"-//W3C//DTD SVG "
                "(?:1\\.[01]|1\\.1 Basic|1\\.[12] Tiny|20[0-9]{6}(?: Stylable)?)//EN\""
                "\\s+\"https?://www\\.w3\\.org/"
                "(?:TR/[0-9]{4}/(?:REC|PR|CR|WD)-SVG(?:10|11)?-[0-9]{8}(?:/DTD)?"
                "|Graphics/SVG/1\\.[012]/DTD|TR/SVG(?:10|11)?/DTD)"
                "/svg(?:10|11|11-basic|11-tiny|12-tiny|-20[0-9]{6}(?:-stylable)?)?\\.dtd\")?"
                "\\s*(?:\\[\\s*\\])?\\s*$"))
  "Matches the document types of SVG that say nothing else.")

(defun svg-known-type-p (words)
  "True when WORDS, a document type, are the one of SVG and say nothing else but
short names for the namespaces of *KNOWN-NAMESPACES*."
  (and (< (length words) 8000)
       (cl-ppcre:scan *svg-types*
                      (cl-ppcre:regex-replace-all "<!ENTITY\\s+ns_[a-z_]{1,11}\\s+\"([^\"]*)\"\\s*>" words
                                                  (lambda (match name)
                                                    (if (loop for (nil . known)
                                                                being the hash-keys of *known-namespaces*
                                                              thereis (string= known name))
                                                        ""
                                                        match))
                                                  :simple-calls t))))

(defun svg-findings (text)
  "What the SVG TEXT says besides its drawing: its fields, (LABEL . WORDS), the first
*METADATA-MOST-FIELDS* of them; what of it no field shows, as XML-RESIDUE gives it;
the places of its RDF, (START . END); and how many elements it has."
  (let ((fields '()) (residue (list 0)) (places '()) (elements 0) (open '()) (depth 0) (rdf nil) (ended nil) (kept 0)
        (said (make-hash-table :test 'equal)) (again 0))
    (labels ((left (start end name words) (leave-of-xml residue start end name words))
             (field (label words start end)
               (let ((new (not (shiftf (gethash (cons label words) said) t))))
                 (cond ((< kept *metadata-most-fields*)
                        (incf kept)
                        (push (cons label (text-words words)) fields))
                       ;; past those listed, what one of them says is counted, and anything else is told with its words
                       (new (left start end (format nil "~(~a~) past the fields listed" label) words))
                       (t (incf again)))))
             (within-p (&rest names) (loop for name in open thereis (member name names :test #'string=)))
             (tag (start end)
               (multiple-value-bind (name attributes rest) (xml-tag-parts text start end)
                 (let ((local (tuatara.text:xml-unprefixed name)))
                   (incf elements)
                   (unless rdf
                     (loop for (attribute . value) in attributes
                           when (member attribute *svg-program-attributes* :test #'string=)
                             do (field attribute value start end))
                     (when (plusp (length rest)) (left start end "what is no attribute in a tag" rest)))
                   (cond ((and (> end (+ start 1)) (string= "/>" text :start2 (- end 2) :end2 end)))
                         (t (when (and (member local '("RDF" "xmpmeta" "xapmeta") :test #'string=)
                                    ;; an RDF of SVG's own is none
                                    (or (find #\: name) (assoc "xmlns" attributes :test #'string=)) (null rdf))
                                     (setf rdf (cons start depth)))
                            (incf depth)
                            ;; how deep it goes is counted, and only the nearest are kept in mind
                            (when (<= depth 1000) (push local open)))))))
             (end-tag (end)
               (when (plusp depth)
                 (when (<= depth 1000) (pop open))
                 (decf depth)
                 (when (and rdf (= depth (cdr rdf)))
                   (push (cons (car rdf) end) places)
                   (setf rdf nil))
                 (when (zerop depth) (setf ended t))))
             (words (kind start end)
               (let ((words (xml-piece-text text kind start end)))
                 (unless (or rdf (and (eq kind :instruction) (known-instruction-p words))
                             (and (eq kind :declaration) (svg-known-type-p words)))
                   (let ((blank (xml-blank-p words)))
                     (cond (blank)
                           ((eq kind :comment) (field "Comment" words start end))
                           ((eq kind :instruction) (field "Instruction" words start end))
                           ((eq kind :declaration) (left start end "a document type" words))
                           ((zerop depth)
                            (left start end
                                  (if ended "what follows the end of the drawing" "what stands before the drawing")
                                  words))
                           ((equal (first open) "title") (field "Title" words start end))
                           ((equal (first open) "desc") (field "Description" words start end))
                           ((within-p "metadata") (field "Metadata" words start end))
                           ((not (apply #'within-p *svg-text-elements*))
                            (left start end (format nil "text within the element ~a, which is not drawn" (first open))
                                  words)))
                     (multiple-value-bind (from to) (odd-blanks words)
                       (when (and from (or blank (eq kind :comment)))
                         (left start end (format nil "~:d blanks of several kinds in a row, which may say something"
                                                 (- to from))
                               nil))))))))
      (map-report-xml-pieces (lambda (kind start end)
                               (case kind
                                 (:tag (tag start end))
                                 (:end-tag (end-tag end))
                                 (t (words kind start end))))
                             text)
      (when rdf (push (cons (car rdf) (length text)) places)))
    (when (plusp again)
      (push (cons "Not listed" (format nil "~:d more field~:p that say~:*~[~;s~:;~] what one above says" again))
            fields))
    (values (nreverse fields) (nreverse (cdr residue)) (nreverse places) elements)))

(defun svg-metadata (octets)
  "The section of the note for the SVG picture in OCTETS: its titles, descriptions
and comments, what the program that drew it says of the file, and how much of a
drawing it is. Its RDF is left to be read as XMP (ACCOUNT-FOR-RDF), and words that
stand where SVG has none are told as not read."
  (multiple-value-bind (text start width end order) (svg-text octets)
    (if (null text)
        (account-for 0 (length octets) :not-read "the SVG picture")
        (multiple-value-bind (fields residue places elements) (svg-findings text)
          (part-ended :whole)
          (account-for end (length octets) :not-read "the rest of the drawing, past what is read of it")
          (let ((marks (sort (append (list 0 (length text)) (mapcar #'car places) (mapcar #'cdr places)
                                     (mapcar #'first residue) (mapcar #'second residue))
                             #'<))
                (at (make-hash-table)) (reached 0))
            (loop for mark in marks for place in (funcall (text-places text start width) marks)
                  do (setf (gethash mark at) place))
            (account-for 0 start :read)
            (loop for (from to name words)
                    in (sort (append residue (loop for (from . to) in places collect (list from to :rdf)))
                             #'< :key #'first)
                  do (when (< reached from)
                       (account-for (gethash reached at) (gethash from at) :wordless "the drawing"))
                     (if (eq name :rdf)
                         (account-for-rdf (gethash from at) (gethash to at) width order)
                         (leave-words (gethash from at) (gethash to at) name words))
                     (setf reached (max reached to)))
            (account-for (gethash reached at) (gethash (length text) at) :wordless "the drawing"))
          (list (metadata-section
                 "SVG"
                 (append fields
                         (list (cons "Drawing"
                                     (format nil "~:d element~:p, whose text and attributes are not listed here: open ~
                                                  the file as text to see them"
                                             elements))))))))))
