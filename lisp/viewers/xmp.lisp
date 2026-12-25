;;;; lisp/viewers/xmp.lisp --- XMP, what programs write of a file inside it, found and read.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; XMP is XML that stands plain in nearly any kind of file: who made it,
;;;; with what, and its edits. A packet is
;;;;   <?xpacket begin?> <x:xmpmeta> <rdf:RDF> ... </x:xmpmeta> <?xpacket end?>
;;;; with some of these left out, in UTF-8, UTF-16 or UTF-32, under whatever
;;;; prefixes. The marks are looked for one by one (XMP-MARKS), so that a packet
;;;; that lost some of them is still found, read as far as it goes and said to
;;;; be damaged (PART-ENDED).

(in-package #:tuatara.defaults)

(defparameter *metadata-xmp-packets* 4
  "The most XMP packets of a file read for the note: how many more there are is
said.")

(defparameter *rdf-namespace* "http://www.w3.org/1999/02/22-rdf-syntax-ns#"
  "The name of the namespace of RDF, the XML in which XMP is written.")

(defparameter *rdf-names* (alexandria:plist-hash-table (list *rdf-namespace* "rdf") :test 'equal)
  "The prefix XMP-FIELDS looks for RDF's names with, by its namespace.")

;;; The fields of a packet

(defun xmp-fields (tree &optional (shown #'identity))
  "The fields of TREE, an XMP packet read as XML, each (NAME . VALUE): the
values of each description's attributes and elements, lists joined, a list
of structures (an edit history) one field per item, a text in one of several
languages with which it is. What RDF describes under a name of its own is read
as a description is. SHOWN is called with each name and each text that is in the
fields, as the packet has it."
  (let ((fields '()))
    (labels ((shown (text) (funcall shown text) text)
             (name (name) (funcall shown (tuatara.text:xml-unprefixed name)) name)
             (told-p (attribute)
               ;; true for an attribute that says something
               (not (or (uiop:string-prefix-p "xmlns" (car attribute))
                        (string= (car attribute) "rdf:parseType")
                        (and (string= (car attribute) "rdf:about") (string= (cdr attribute) ""))
                        (and (string= (car attribute) "xml:lang") (string= (cdr attribute) "x-default")))))
             (text (node)
               ;; an element's value: its list's items joined, a structure's fields joined, or its text
               (let ((list (find-if (lambda (c) (member (xml-name c) '("rdf:Seq" "rdf:Bag" "rdf:Alt") :test #'equal))
                                    (xml-children node))))
                 (if list
                     (format nil "~{~a~^; ~}" (mapcar #'text (xml-local-children list "li")))
                     (let* ((attributes (remove-if-not #'told-p (second node)))
                            (language (find "xml:lang" attributes :key #'car :test #'string=))
                            (elements (remove-if-not #'consp (xml-children node))))
                       (when language (setf attributes (remove language attributes)) (name (car language)))
                       (format nil "~@[(~a) ~]~a" (and language (shown (cdr language)))
                               (if (or attributes elements)
                                   (format nil "~{~a~^, ~}"
                                           (append (mapcar (lambda (a)
                                                                   (format nil "~a ~a" (name (car a)) (shown (cdr a))))
                                                           attributes)
                                                   (mapcar (lambda (e)
                                                                   (format nil "~a ~a" (name (xml-name e)) (text e)))
                                                           elements)
                                                   ;; its own words, where it has attributes and no elements
                                                   (let ((words (if elements ""
                                                         (xml-trimmed (xml-all-text node 4000)))))
                                                     (and (string/= words "") (list (shown words))))))
                                   (let ((words (xml-trimmed (shown (xml-all-text node 4000)))))
                                     (if (> (length words) 2000)
                                         (format nil "~a... (the start of a text of more than 2,000 characters)"
                                                 (subseq words 0 (- *metadata-value-most* 70)))
                                         words))))))))
             (describe-node (node)
               (dolist (a (second node))
                 (when (told-p a) (push (cons (name (car a)) (shown (cdr a))) fields)))
               (dolist (child (xml-children node))
                 (when (consp child) (push (cons (name (xml-name child)) (text child)) fields))))
             (walk (node)
               (cond ((stringp node))
                     ((equal (xml-name node) "rdf:Description") (describe-node node))
                     ((equal (xml-name node) "rdf:RDF")
                      (dolist (child (xml-children node))
                        (when (consp child)
                          (unless (equal (xml-name child) "rdf:Description") (name (xml-name child)))
                          (describe-node child))))
                     (t (mapc #'walk (xml-children node))))))
      (walk tree))
    (fields-kept (nreverse fields))))

(defparameter *known-namespaces*
  (let ((known (make-hash-table :test 'equal)))
    (loop for (prefix name)
            in '(("rdf" "http://www.w3.org/1999/02/22-rdf-syntax-ns#") ("x" "adobe:ns:meta/")
                 ("rdfs" "http://www.w3.org/2000/01/rdf-schema#")
                 ("xmp" "http://ns.adobe.com/xap/1.0/") ("xap" "http://ns.adobe.com/xap/1.0/")
                 ("xmpMM" "http://ns.adobe.com/xap/1.0/mm/") ("xapMM" "http://ns.adobe.com/xap/1.0/mm/")
                 ("xmpRights" "http://ns.adobe.com/xap/1.0/rights/") ("xapRights" "http://ns.adobe.com/xap/1.0/rights/")
                 ("xmpBJ" "http://ns.adobe.com/xap/1.0/bj/") ("xmpTPg" "http://ns.adobe.com/xap/1.0/t/pg/")
                 ("xapTPg" "http://ns.adobe.com/xap/1.0/t/pg/") ("xmpG" "http://ns.adobe.com/xap/1.0/g/")
                 ("xapG" "http://ns.adobe.com/xap/1.0/g/") ("xmpGImg" "http://ns.adobe.com/xap/1.0/g/img/")
                 ("xapGImg" "http://ns.adobe.com/xap/1.0/g/img/") ("xmpDM" "http://ns.adobe.com/xmp/1.0/DynamicMedia/")
                 ("xmpNote" "http://ns.adobe.com/xmp/note/") ("xmpidq" "http://ns.adobe.com/xmp/Identifier/qual/1.0/")
                 ("stRef" "http://ns.adobe.com/xap/1.0/sType/ResourceRef#")
                 ("stEvt" "http://ns.adobe.com/xap/1.0/sType/ResourceEvent#")
                 ("stVer" "http://ns.adobe.com/xap/1.0/sType/Version#")
                 ("stJob" "http://ns.adobe.com/xap/1.0/sType/Job#")
                 ("stFnt" "http://ns.adobe.com/xap/1.0/sType/Font#")
                 ("stDim" "http://ns.adobe.com/xap/1.0/sType/Dimensions#")
                 ("stMfs" "http://ns.adobe.com/xap/1.0/sType/ManifestItem#")
                 ("photoshop" "http://ns.adobe.com/photoshop/1.0/") ("pdf" "http://ns.adobe.com/pdf/1.3/")
                 ("pdfx" "http://ns.adobe.com/pdfx/1.3/") ("pdfaid" "http://www.aiim.org/pdfa/ns/id/")
                 ("pdfuaid" "http://www.aiim.org/pdfua/ns/id/") ("pdfxid" "http://www.npes.org/pdfx/ns/id/")
                 ("pdfaExtension" "http://www.aiim.org/pdfa/ns/extension/")
                 ("pdfaSchema" "http://www.aiim.org/pdfa/ns/schema#")
                 ("pdfaProperty" "http://www.aiim.org/pdfa/ns/property#")
                 ("illustrator" "http://ns.adobe.com/illustrator/1.0/")
                 ("tiff" "http://ns.adobe.com/tiff/1.0/") ("exif" "http://ns.adobe.com/exif/1.0/")
                 ("exifEX" "http://cipa.jp/exif/1.0/") ("aux" "http://ns.adobe.com/exif/1.0/aux/")
                 ("crs" "http://ns.adobe.com/camera-raw-settings/1.0/") ("lr" "http://ns.adobe.com/lightroom/1.0/")
                 ("dc" "http://purl.org/dc/elements/1.1/") ("dcterms" "http://purl.org/dc/terms/")
                 ("cc" "http://creativecommons.org/ns#") ("cc" "http://web.resource.org/cc/")
                 ("Iptc4xmpCore" "http://iptc.org/std/Iptc4xmpCore/1.0/xmlns/")
                 ("Iptc4xmpExt" "http://iptc.org/std/Iptc4xmpExt/2008-02-29/")
                 ("plus" "http://ns.useplus.org/ldf/xmp/1.0/")
                 ("prism" "http://prismstandard.org/namespaces/basic/2.0/")
                 ("MicrosoftPhoto" "http://ns.microsoft.com/photo/1.0/")
                 ("GIMP" "http://www.gimp.org/xmp/") ("GPano" "http://ns.google.com/photos/1.0/panorama/")
                 ("GCamera" "http://ns.google.com/photos/1.0/camera/")
                 ("Container" "http://ns.google.com/photos/1.0/container/")
                 ("Item" "http://ns.google.com/photos/1.0/container/item/")
                 ("hdrgm" "http://ns.adobe.com/hdr-gain-map/1.0/")
                 ("HDRGainMap" "http://ns.apple.com/HDRGainMap/1.0/") ("darktable" "http://darktable.sf.net/")
                 ("digiKam" "http://www.digikam.org/ns/1.0/") ("svg" "http://www.w3.org/2000/svg")
                 ("" "http://www.w3.org/2000/svg")
                 ("x" "http://ns.adobe.com/Extensibility/1.0/") ("i" "http://ns.adobe.com/AdobeIllustrator/10.0/")
                 ("graph" "http://ns.adobe.com/Graphs/1.0/") ("vars" "http://ns.adobe.com/Variables/1.0/")
                 ("imrep" "http://ns.adobe.com/ImageReplacement/1.0/") ("sfw" "http://ns.adobe.com/SaveForWeb/1.0/")
                 ("custom" "http://ns.adobe.com/GenericCustomNamespace/1.0/") ("a" "http://ns.adobe.com/XPath/1.0/")
                 ("xlink" "http://www.w3.org/1999/xlink") ("inkscape" "http://www.inkscape.org/namespaces/inkscape")
                 ("sodipodi" "http://sodipodi.sourceforge.net/DTD/sodipodi-0.dtd"))
          do (setf (gethash (cons prefix name) known) t))
    known)
  "The namespaces met in XMP as a rule, each with the prefix it goes by, as (PREFIX
. NAME): one that is not here is listed among the fields.")

(defun xmp-namespaces (text)
  "What the XMP TEXT names its elements by and with that says something, as
fields: the program that wrote it (x:xmptk), and each namespace not in
*KNOWN-NAMESPACES*, once, one past *METADATA-MOST-FIELDS* at most."
  (let ((fields '()) (seen (make-hash-table :test 'equal)))
    (map-report-xml-pieces
     (lambda (kind start end)
       (when (eq kind :tag)
         (loop for (name . value) in (nth-value 1 (xml-tag-parts text start end))
               do (when (or (string= (tuatara.text:xml-unprefixed name) "xmptk")
                            (and (uiop:string-prefix-p "xmlns" name)
                                 (not (gethash (cons (string-left-trim ":" (subseq name 5)) value)
                                               *known-namespaces*))))
                    (let ((field (cons name value)))
                      (unless (or (gethash field seen) (> (hash-table-count seen) *metadata-most-fields*))
                        (setf (gethash field seen) t)
                        (push field fields)))))))
     text)
    (nreverse fields)))

(defun xmp-known-p (name &optional value)
  "True when NAME, that of an element, or of an attribute of VALUE, is one XMP is
built of and says nothing itself (XML-RESIDUE)."
  (let ((local (tuatara.text:xml-unprefixed name)))
    (if value
        (or (string= value "")
            (uiop:string-prefix-p "xmlns" name) (string= local "xmptk") ; listed as fields
            (and (string= local "parseType") (member value '("Resource" "Literal" "Collection") :test #'string=))
            (and (string= name "xml:lang") (string= value "x-default")))
        (member local '("RDF" "Description" "Seq" "Bag" "Alt" "li" "xmpmeta" "xapmeta") :test #'string=))))

(defun xmp-text (octets start end width &optional order)
  "OCTETS from START below END as text, WIDTH octets a character's unit: UTF-8
for 1, UTF-16 for 2, UTF-32 for 4, in the order of octets they show, or in ORDER,
:BIG or :LITTLE, when that is known and START is the first octet of a character. What is no
text in it, a null or another control character XML does not allow among them,
is U+FFFD (the replacement character). A second value is the octet it begins at."
  (let* ((big (and (> width 1) (null order)
                   ;; the mark a packet begins with tells the order, and else the zeros at its edges
                   (let ((mark (tuatara.text:octets-search (if (= width 2) '(#xFE #xFF) '(0 0 #xFE #xFF)) octets
                                                           :start start :end (min end (+ start 200)))))
                     (or (and mark (or (= width 4) (evenp (- (1+ mark) start))) t)
                         (and (>= start (1- width)) (loop for k from 1 below width
                                                          always (zerop (aref octets (- start k))))
                              (< end (length octets)) (plusp (aref octets end)))))))
         ;; the marks are found at the octet that is not zero, the last of a character with its largest first
         (start (if big (- start (1- width)) start))
         (end (if big (- end (1- width)) end)) (big (or big (eq order :big)))
         (text (case width
                 (1 (tuatara.text:lenient-string octets :start start :end end :replacement (code-char #xFFFD)))
                 (2 (utf-16-text octets :start start :end end :big-endian big :whole t))
                 (t (let ((text (make-string (floor (- end start) 4))))
                      (dotimes (i (length text) text)
                        (let ((code (octets-integer octets (+ start (* 4 i)) 4 :big-endian big)))
                          (setf (char text i) (if (or (>= code char-code-limit) (<= #xD800 code #xDFFF))
                                                  (code-char #xFFFD)
                                                  (code-char code))))))))))
    (values (nsubstitute-if (code-char #xFFFD)
                            (lambda (c) (and (tuatara.text:control-code-p (char-code c)) (< (char-code c) 32)
                                             (not (member c '(#\Tab #\Newline #\Return)))))
                            text)
            start)))

(defparameter *xmp-scope-tag-longest* 65536
  "The most octets of one XML tag around a packet of XMP looked at for the namespaces it names.")

(defparameter *xmp-scope-deepest* 100000
  "The most elements around a packet of XMP, and namespaces they name, that are kept in mind.")

(defun entity-named (name entities)
  "NAME, a namespace's, with those of ENTITIES, each (NAME . VALUE), it is written with put in."
  (if entities
      (tuatara.text:xml-text-value name (lambda (entity) (cdr (assoc entity entities :test #'string=))))
      name))

(defun xml-scope (octets end &optional (width 1))
  "The names of namespaces in force where the octet END of OCTETS stands, when
these are XML from their first octet on: each (ATTRIBUTE . NAME), as the
elements begun and not ended there write them (xmlns:rdf), the innermost first,
the entities its document type declares put in; NIL for another file; :LIMIT when
they lie too deep to be kept in mind (*XMP-SCOPE-DEEPEST*), which is said. XML of
WIDTH octets a character is looked at when it is in UTF-16. O(END)."
  (when (> width 1)
    (return-from xml-scope
      (when (and (= width 2) (report-room-p (* 3 end))
                 (or (text-mark octets 0 end) (eql 0 (tuatara.text:octet-at octets 1))
                                                           (eql 0 (tuatara.text:octet-at octets 0))))
        (let ((before (tuatara.text:string-octets
                       (utf-16-text octets :end end :big-endian (eql 0 (tuatara.text:octet-at octets 0))))))
          (xml-scope (coerce before 'tuatara.text:octets) (length before))))))
  (let ((at (or (position-if-not (lambda (octet) (member octet '(9 10 13 32 #xEF #xBB #xBF))) octets
                                 :end (min end 100))
                0))
        (open '()) (depth 0) (kept 0) (entities '()) (count 0))
    (flet ((past (words from) (let ((found (tuatara.text:octets-search (tuatara.text:string-octets words) octets
                                                                       :start from :end end)))
                                (if found (+ found (length words)) end))))
      (when (eql 60 (tuatara.text:octet-at octets at))
        (loop for tag = (position 60 octets :start at :end end)
              while tag
              do (when (or (> (+ depth kept) *xmp-scope-deepest*)
                           (and (zerop (mod (incf count) 256)) (report-spent-p 256)))
                   (part-ended :limit end "lies in more elements than are gone through for its namespaces ~
                                           (*xmp-scope-deepest*)")
                   (return-from xml-scope :limit))
                 (cond ((tuatara.text:octets-at-p octets "<!--" tag) (setf at (past "-->" (+ tag 4))))
                       ((tuatara.text:octets-at-p octets "<![CDATA[" tag) (setf at (past "]]>" tag)))
                       ((tuatara.text:octets-at-p octets "<?" tag) (setf at (past "?>" tag)))
                       ((tuatara.text:octets-at-p octets "<!" tag)
                        (setf at (past ">" tag))
                        (when (< (length entities) 100)
                          (cl-ppcre:do-register-groups (name double single)
                              ("<!ENTITY\\s+([^\\s%]+)\\s+(?:\"([^\"]*)\"|'([^']*)')"
                               (octets-text octets tag (min at (+ tag 4096))))
                            (push (cons name (or double single)) entities))))
                       ((tuatara.text:octets-at-p octets "</" tag)
                        (when open (decf depth) (decf kept (length (pop open))))
                        (setf at (past ">" tag)))
                       (t (setf at (xml-octets-tag-end octets tag end))
                          (when (and (= 62 (aref octets (1- at))) (/= 47 (aref octets (- at 2))))
                            (push (xml-tag-namespaces octets tag at) open)
                            (incf depth)
                            (incf kept (length (first open)))))))
        (loop for names in open
              append (loop for (attribute . name) in names collect (cons attribute (entity-named name entities))))))))

(defun xml-octets-tag-end (octets start end)
  "Where the XML tag that begins at START in OCTETS ends, before END: past its first > that is in no quotes, or END."
  (let ((quote nil))
    (loop for i from start below end
          for octet = (aref octets i)
          do (cond (quote (when (= octet quote) (setf quote nil)))
                   ((or (= octet 34) (= octet 39)) (setf quote octet))
                   ((= octet 62) (return (1+ i))))
          finally (return end))))

(defun xml-tag-namespaces (octets start end)
  "The namespaces the XML tag in OCTETS from START below END names, each (ATTRIBUTE . NAME)."
  (when (tuatara.text:octets-search (load-time-value (tuatara.text:string-octets "xmlns")) octets :start start :end end)
    (let ((names '()))
      (cl-ppcre:do-register-groups (attribute nil double single)
          ("\\s(xmlns(:[^\\s=]+)?)\\s*=\\s*(?:\"([^\"]*)\"|'([^']*)')"
           (octets-text octets start (min end (+ start *xmp-scope-tag-longest*))))
        (push (cons attribute (or double single)) names))
      names)))

(defun xml-within-scope (tree scope)
  "TREE, XML as XML-PARSE reads it, its outermost elements given those namespaces
of SCOPE (XML-SCOPE) they do not name."
  (dolist (node (xml-children tree) tree)
    (when (consp node)
      (loop for (attribute . name) in scope
            unless (assoc attribute (second node) :test #'string=)
              do (setf (second node) (append (second node) (list (cons attribute name))))))))

(defun xmp-packet-fields (octets start end width &optional order)
  "The fields (XMP-FIELDS) of the XMP in OCTETS from START below END, WIDTH and
ORDER as XMP-TEXT takes them, and as a second value true when it was found damaged. What is
wrong with it is said (PART-ENDED), and with it the fields are what could be
got from it. What of it is in no field, whatever it is, is told (XML-RESIDUE), and
the rest accounted for as read."
  (if (> (- end start) *metadata-xmp-most*)
      (values (part-ended :limit start "is ~a, more than the ~a read (*metadata-xmp-most*)" (octets-words (- end start))
                          (octets-words *metadata-xmp-most*))
              (account-for start end :not-read "a packet of XMP"))
      (multiple-value-bind (text text-start)
          (if (report-room-p (- end start))
              (xmp-text octets start end width order)
              (return-from xmp-packet-fields (values '() (account-for start end :not-read "a packet of XMP"))))
        (let ((damaged nil) (shown (make-hash-table :test 'equal)))
          (flet ((damaged (&rest words) (setf damaged t) (apply #'part-ended :damaged start words)))
           (let ((bad (position (code-char #xFFFD) text)))
             (when bad (damaged "holds what is no text, first at its character ~:d" bad)))
           (handler-case
               (multiple-value-bind (tree count fault) (xml-parse text)
                 (declare (ignore count))
                 (unless (search *rdf-namespace* text)
                   ;; the elements around it may name it
                   (let ((scope (xml-scope octets start width)))
                     (cond ((eq scope :limit))
                           ((find *rdf-namespace* scope :key #'cdr :test #'string=)
                            (setf tree (xml-within-scope tree scope)))
                           (t (damaged "does not name the namespace of RDF, which it is written in")))))
                 (when fault (damaged "is not whole XML: ~a" fault))
                 (let ((fields (append (xmp-fields (xml-standard-names tree *rdf-names*)
                                                   (lambda (text) (setf (gethash (xml-trimmed text) shown) t)))
                                       (xmp-namespaces text))))
                   (account-for-xml text (xml-residue text (lambda (text) (gethash text shown)) #'xmp-known-p)
                                    (text-places text text-start width) "its XMP")
                   (values (or fields (list (cons "Says" "nothing: no field was found in it"))) damaged)))
             (error (e)
               (account-for start end :not-read "a packet of XMP")
               (damaged "cannot be parsed, being damaged or made so (~a)" e)
               (values '() t))))))))

;;; Where the packets are

(defparameter *xmp-tag-longest* 4096
  "The most characters of the tag that opens or closes a packet of XMP: a mark in
a longer one is none.")

(defun nearest-character (octets char width &key back)
  "A function of a place in OCTETS, WIDTH octets a character, giving that of the
nearest CHAR from it on, or with BACK, at or before it, *XMP-TAG-LONGEST*
characters away at most, or NIL. The places are asked for in the order of OCTETS:
what was gone through for one is not gone through again for the next, so that all
together cost a walk through OCTETS and no more, however many there are."
  (declare (type tuatara.text:octets octets) (type (integer 1 4) width))
  (let ((code (char-code char)) (reach (* width *xmp-tag-longest*))
        ;; by the place's remainder of WIDTH: how far was looked, and the last found there
        (looked (make-array width :initial-element 0)) (found (make-array width :initial-element nil)))
    (declare (type (unsigned-byte 8) code) (type fixnum reach))
    (lambda (at)
      (declare (type fixnum at))
      (let ((k (mod at width)))
        (symbol-macrolet ((from (svref looked k)) (last (svref found k)))
          (if back
              (loop with start of-type fixnum = (max from (- at (* width (floor (min at reach) width))))
                    for i of-type fixnum from start to at by width
                    when (= code (aref octets i)) do (setf last i)
                    finally (setf from (max from (+ at width))))
              (unless (and last (<= at last))
                (let ((end (min (length octets) (+ at reach))))
                  (declare (type fixnum end))
                  (setf last (loop for i of-type fixnum from (max from at) below end by width
                                   when (= code (aref octets i)) return i)
                        from (max from (or last (+ at (* width (ceiling (max 0 (- end at)) width)))))))))
          (and last (<= (abs (- last at)) reach) last))))))

(defun xmp-mark-reader (octets word width)
  "A function of a place in OCTETS where WORD, one an XMP packet is known by,
stands, WIDTH octets a character, giving the mark it is of: (KIND START END
WIDTH), KIND one of :BEGIN and :END, the instructions around a packet, :OPEN and
:CLOSE, the tags of its outermost element, and :RDF, the tag that opens its RDF;
START the octet of its < and END the octet past its >. NIL when WORD stands there
as something else. The places are given in order (NEAREST-CHARACTER)."
  (let ((n (length octets)) (closing (nearest-character octets #\> width))
        (opening (nearest-character octets #\< width :back t)) (named nil))
    (labels ((char-at (i) (if (< -1 i n) (code-char (aref octets i)) #\Nul))
             (name-p (c) (or (alphanumericp c) (find c "_-.")))
             (back (i) (loop repeat 200 while (name-p (char-at i)) do (decf i width) finally (return i)))
             (name-end (start)
               ;; asked again for every name of the namespace in one tag
               (unless (eql start (car named))
                 (setf named (cons start (loop for i from (+ start width) by width
                                               repeat *xmp-tag-longest*
                                               while (let ((c (char-at i))) (or (name-p c) (char= c #\:)))
                                               finally (return i)))))
               (cdr named))
             (marked (kind start at)
               (let ((end (funcall closing at))) (and end (list kind start (min n (+ end width)) width)))))
      (lambda (at)
        (cond ((string= word "?xpacket")
               (let ((next (char-at (+ at (* width 9)))))
                 (and (char= (char-at (- at width)) #\<) (member next '(#\b #\e))
                      (marked (if (char= next #\b) :begin :end) (- at width) at))))
              ((string= word *rdf-namespace*)
               ;; back to the tag that names it, which is RDF's own when it is the outermost
               (let* ((start (funcall opening at)) (name-end (and start (name-end start))))
                 (and name-end (string= "RDF" (coerce (loop for k from 3 downto 1
                                                            collect (char-at (- name-end (* k width))))
                                                      'string))
                      (marked :rdf start at))))
              (t (let* ((before (- at width))
                        (before (if (char= (char-at before) #\:) (back (- before width)) before)))
                   (case (char-at before)
                     (#\< (marked :open before at))
                     (#\/ (and (char= (char-at (- before width)) #\<) (marked :close (- before width) at)))))))))))

(defparameter *xmp-marks-most* 20000
  "The most marks of XMP packets of one kind looked at in a file, the rest being said not to be.")

(defun xmp-marks (octets &optional skip)
  "The marks of the XMP packets in OCTETS (XMP-MARK-READER), in order, in UTF-8,
UTF-16 and UTF-32, those within one of SKIP, a list of (START . END), left out.
OCTETS are searched a fixed number of times, whatever they hold; a job asked to
stop ends here."
  (let ((marks '()) (skip (sort (copy-list skip) #'< :key #'car)))
    (dolist (word (list "?xpacket" "xmpmeta" "xapmeta" *rdf-namespace*))
      (dolist (width '(1 2 4))
        (let ((needle (make-array (1+ (* width (1- (length word)))) :element-type '(unsigned-byte 8)
                                                                    :initial-element 0))
              (reader (xmp-mark-reader octets word width)) (skipped skip) (count 0))
          (loop for c across word for i from 0 by width do (setf (aref needle i) (char-code c)))
          (loop for at = (tuatara.text:octets-search needle octets)
                  then (tuatara.text:octets-search needle octets :start (1+ at))
                while at
                do (tuatara.runtime:job-check-stop)
                   (loop while (and skipped (<= (cdr (first skipped)) at)) do (pop skipped))
                   (unless (and skipped (<= (car (first skipped)) at))
                     (let ((mark (funcall reader at)))
                       (when mark
                         (when (= (incf count) *xmp-marks-most*)
                           (part-ended :limit at "was looked for no further: ~:d marks of one kind were met ~
                                                  (*xmp-marks-most*)" count)
                           (return))
                         (push mark marks))))))))
    (sort marks #'< :key #'second)))

(defun marks-of-places (marks places)
  "MARKS (XMP-MARKS) with those of a packet's instructions put around each of
PLACES, (START . END), that the file's structure says is XMP and that holds RDF
and no other mark: RDF may stand there alone."
  (let ((added '()) (left marks))
    (loop for (start . end) in (sort (copy-list places) #'< :key #'car)
          do (loop while (and left (< (second (first left)) start)) do (pop left))
             (let ((within (loop for mark in left while (< (second mark) end) collect mark)))
               (when (and within (every (lambda (mark) (eq (first mark) :rdf)) within))
                 (let ((width (fourth (first within))))
                   (push (list :begin start start width) added)
                   (push (list :end end end width) added)))))
    (if added (stable-sort (append (nreverse added) marks) #'< :key #'second) marks)))

(defparameter *xmp-faults*
  '((:no-end . "has no end")
    (:empty . "begins and holds no XMP, or has no end")
    (:not-closed . "has no closing instruction (<?xpacket end?>)")
    (:no-beginning . "has lost its beginning")
    (:end-only . "has lost its beginning, and only its end is there"))
  "What may be wrong with the marks of an XMP packet (MAP-XMP-PACKETS), in words.")

(defun map-xmp-packets (function octets marks)
  "Call FUNCTION with the start, the end and the width of each XMP packet that
MARKS (XMP-MARKS) make out in OCTETS, in order, and with what is wrong with it,
a keyword of *XMP-FAULTS*, or NIL. A packet is an outermost element from its tag to its end tag;
RDF by itself between the instructions of a packet; and what is left of one
whose marks are not all there, as far as the next mark. END is NIL for one that
has nothing of its own to read. RDF in no packet at all is no XMP."
  (let ((open nil) (begin nil) (rdf nil) (read nil))
    (labels ((give (start end width &optional wrong)
               (setf open nil rdf nil read t)
               (funcall function start end width wrong))
             (rdf-end (mark limit)
               ;; past the end tag of the RDF that MARK opens, before LIMIT
               (or (xmp-rdf-end octets (second mark) limit (fourth mark)) limit))
             (left-open (at)
               ;; what was begun before AT and has no end there
               (cond (open (give (second open) at (fourth open) :no-end))
                     ((and rdf begin)
                      (give (second rdf) (rdf-end rdf at) (fourth rdf)
                            (and (not (xmp-rdf-end octets (second rdf) at (fourth rdf))) :no-end)))
                     ((and begin read)
                      (funcall function (second begin) nil (fourth begin) :not-closed))
                     (begin (give (second begin) nil (fourth begin) :empty)))))
      (dolist (mark marks)
        (destructuring-bind (kind start end width) mark
          (ecase kind
            (:begin (left-open start) (setf begin mark read nil rdf nil))
            (:open (when open (left-open start)) (setf open mark rdf nil))
            (:rdf (unless (or open rdf) (setf rdf mark)))
            (:close (cond (open (give (second open) end width))
                          (rdf (give (second rdf) (rdf-end rdf start) (fourth rdf) :no-beginning))
                          (t (give start nil width :end-only))))
            (:end (when (and rdf (not begin)) (setf begin rdf))
             (cond ((or open rdf (and begin (not read))) (left-open start))
                   ((not (or begin read)) (give start nil width :end-only)))
             (setf begin nil read nil rdf nil)))))
      (left-open (length octets)))))

(defun xmp-rdf-end (octets start limit width)
  "The octet past the end tag of the RDF whose tag begins at START in OCTETS,
WIDTH octets a character, before LIMIT; NIL when it has none there."
  (let* ((name (loop for i from (+ start width) by width
                     for o = (if (< i (length octets)) (aref octets i) 0)
                     until (or (<= o 32) (= o 62) (> (- i start) (* 200 width))) collect o))
         (needle (coerce (loop for (o . more) on (append '(60 47) name '(62))
                               collect o when more append (make-list (1- width) :initial-element 0))
                         'tuatara.text:octets))
         (at (tuatara.text:octets-search needle octets :start start :end limit)))
    (and at (+ at (length needle) (1- width)))))

(defun jpeg-xmp-pieces (octets)
  "The pieces of XMP the JPEG in OCTETS keeps split over segments, by the packet
they are of, in the order the packets are met: each (NAME AT LENGTH PIECES
SEGMENTS), its name of 32 characters, where its first segment stands, the length
its pieces say it has, the pieces, (TO FROM END), where each goes in the packet
and where it lies in OCTETS, and the segments, (START . END). Its data alone is
not copied. How many segments are walked is bounded (TUATARA.IO:JPEG-SEGMENTS)."
  (let ((mark (format nil "http://ns.adobe.com/xmp/extension/~c" #\Nul)) (packets '())
        (by-name (make-hash-table :test 'equal)))
    (tuatara.io:jpeg-segments
     octets (lambda (marker start end)
              (let ((data (+ start 75)))
                ;; the mark, the packet's name, its whole length, where this piece goes in it
                (when (and (= marker #xE1) (tuatara.text:octets-at-p octets mark start))
                  (if (< end data)
                      (part-ended :damaged start "is split, and one of its pieces is cut short")
                      (let* ((name (latin-1-text octets (+ start 35) (+ start 67)))
                             (kept (or (gethash name by-name)
                                       (let ((new (list name start (octets-integer octets (+ start 67) 4 :big-endian t)
                                                        '() '())))
                                         (push new packets)
                                         (setf (gethash name by-name) new)))))
                        (push (list (octets-integer octets (+ start 71) 4 :big-endian t) data end) (fourth kept))
                        (push (cons start end) (fifth kept))))))
              nil))
    (nreverse packets)))

(defun pieces-places (pieces)
  "A function of a start and an end in what PIECES, each (START . END) of the part
being read, make when joined, giving where in the file that stands (FILE-STRETCHES)."
  (let ((outer *part-read*))
    (lambda (start end)
      (let ((*part-read* outer))
        (loop with at = 0
              for (from . to) in pieces
              for next = (+ at (- to from))
              when (and (< at end) (< start next))
                append (file-stretches (+ from (max 0 (- start at))) (- to (max 0 (- next end))))
              do (setf at next))))))

(defun jpeg-extended-xmp (octets)
  "The XMP the JPEG in OCTETS keeps too large for one segment, put together from
the segments it is split over: a list of (OCTETS . PLACES), one for each such
packet, PLACES giving where in the file its octets stand, as READING-PART's BASE
does, *METADATA-XMP-PACKETS* at most; the places of
all those segments, (START . END), to be passed over when packets are looked for;
and how many packets more there are. A packet is made of the octets its pieces
hold, whatever length they say it has."
  (let ((packets (jpeg-xmp-pieces octets)) (whole '()))
    (loop for (name at length pieces segments) in packets
          repeat *metadata-xmp-packets*
          for held = (loop for (nil from to) in pieces sum (- to from))
          for in-order = (sort (copy-list pieces) #'< :key #'first)
          for fits = (and (= held length) (loop with next = 0
                                                for (to from end) in in-order
                                                always (= to next) do (incf next (- end from))))
          do (cond ((> held *metadata-xmp-most*)
                    (part-ended :limit at "is split over segments, and its ~a are more than the ~a read ~
                                           (*metadata-xmp-most*)"
                                (octets-words held) (octets-words *metadata-xmp-most*)))
                   ((report-room-p held)
                    (let ((all (make-array held :element-type '(unsigned-byte 8))) (to 0))
                      (loop for (nil from end) in in-order
                            do (replace all octets :start1 to :start2 from :end2 end)
                               (incf to (- end from)))
                      (cond ((not fits)
                             (part-ended :damaged at "is split over segments, which hold ~:d of its ~:d octets, or not ~
                                                      one after the other"
                                         held length))
                            ;; its name is a checksum of it, when the program that wrote it follows the standard
                            ((not (string-equal name (octets-md5 all)))
                             (part-ended :unusual at "is split over segments, and does not agree with the checksum ~
                                                      they name it by")))
                      (loop for (start . end) in segments
                            do (account-for start (min end (+ start 75)) :read)
                               (account-for (min end (+ start 75)) end :within "a packet of XMP"))
                      (push (cons all (pieces-places (loop for (nil from end) in in-order collect (cons from end))))
                            whole)))))
    (values (nreverse whole)
            (loop for packet in packets append (fifth packet))
            (max 0 (- (length packets) *metadata-xmp-packets*)))))

(defun png-packed-xmp (octets)
  "The XMP the PNG in OCTETS keeps packed in its texts, unpacked: a list of
\(OCTETS . PLACES), PLACES giving where they are packed, as READING-PART's BASE
does, *METADATA-XMP-PACKETS* at most;
no place to be passed over, NIL; and how many more there are, which are not
unpacked. One left plain is found as in any file."
  (let ((packets '()) (met 0) (name (format nil "XML:com.adobe.xmp~c~c" #\Nul (code-char 1))))
    (map-png-chunks
     (lambda (type data end)
       (when (and (string= type "iTXt") (tuatara.text:octets-at-p octets name data)
                  (<= (incf met) *metadata-xmp-packets*))
         (let* ((language (position 0 octets :start (min end (+ data 20)) :end end))
                (start (and language (position 0 octets :start (1+ language) :end end)))
                ;; what packs best packs 1,032 octets in one
                (most (if start (min *metadata-xmp-most* (* 1032 (- end start))) 0))
                (room (report-room-p most))
                (unpacked (and room start (multiple-value-list
                                           (zlib-octets octets (1+ start) end :limit *metadata-xmp-most*))))
                (text (first unpacked)))
           (when room (give-report-room-back (- most (min most (length text)))))
           (cond (text (account-for data end :within "what follows the packed XMP")
                       (account-for (1+ start) (or (second unpacked) end) :read)
                       (let ((packed (file-stretches data end)))
                         (push (cons text (lambda (from to) (declare (ignore from to)) (values packed t))) packets)))
                 (room (part-ended :damaged data "is packed, and cannot be unpacked, or holds more than ~a ~
                                                  (*metadata-xmp-most*)"
                                   (octets-words *metadata-xmp-most*)))))))
     octets)
    (values (nreverse packets) '() (max 0 (- met *metadata-xmp-packets*)))))

;;; The sections of the note

(defun xmp-read-on (start back)
  "Read, from the file of which only the start and the end are in hand
\(*METADATA-FILE*), the packet of XMP that lies over the edge of what is in
hand: the one that begins at START, an octet of the file, or with BACK the last
that ends by START. Values are its octets, where they begin in the file, and
where in them the packet begins and ends, its width, and where in the file its
last mark ends; NIL when there is none whole there."
  (when *metadata-file*
    (destructuring-bind (fd size tail) *metadata-file*
      (declare (ignore tail))
      (let* ((from (if back (max 0 (- start *metadata-xmp-most*)) (max 0 (- start 3))))
             (to (min size (+ start (if back 200 *metadata-xmp-most*))))
             (octets (tuatara.io:read-fd-exactly fd (- to from) from))
             (marks (and octets (xmp-marks octets)))
             (found nil))
        (map-xmp-packets (lambda (at end width wrong)
                           (when (and end (null wrong) (or back (null found)))
                             (setf found (list at end width))))
                         octets marks)
        (when found
          (destructuring-bind (at end width) found
            (let ((closing (find-if (lambda (m) (and (eq (first m) :end) (>= (second m) end))) marks)))
              (values octets from at end width (+ from (if closing (third closing) end))))))))))

(defun account-for-instructions (octets marks)
  "Account for the instructions around the packets of XMP in OCTETS, found at
MARKS (XMP-MARKS): one that says more than such an instruction does is told."
  (loop for (kind start end width) in marks
        when (member kind '(:begin :end))
          do (let ((words (xmp-text octets start end width)))
               (if (or (= start end) (known-instruction-p (xml-piece-text words :instruction 0 (length words))))
                   (account-for start end :read)
                   (leave-words start end "an instruction around its XMP" words)))))

(defun xmp-sections (octets &key tail kind)
  "The sections of the note giving the XMP of the file of KIND whose contents
are OCTETS, or whose start they are, TAIL being its end: *METADATA-XMP-PACKETS*
packets at most, the text of edits and of who made the file as programs keep it.
Each packet that is damaged says so in its heading. What is wrong with any,
where it is, and how many more there are, is said after them (PART-ENDED)."
  (let ((packets '()) (more 0) (read-to 0))
    (labels ((packet (octets start end width &optional wrong order)
               (if (>= (length packets) *metadata-xmp-packets*)
                   (progn (incf more) (account-for start end :not-read "a packet of XMP"))
                   (multiple-value-bind (fields damaged) (xmp-packet-fields octets start end width order)
                     (push (cons (or damaged (and wrong (not (eq wrong :not-closed)))) fields) packets)
                     fields)))
             (over-the-edge (start back)
               ;; true when the packet at START of the file was read on in the file
               (multiple-value-bind (octets from at end width last) (xmp-read-on start back)
                 (when octets
                   (setf read-to (max read-to last))
                   (reading-part ("its XMP" :base from :read-of nil)
                     (part-ended :whole)
                     (packet octets at end width))
                   t)))
             (look (named octets base open-start open-end skip places)
               ;; the packets of OCTETS, which stand at BASE of the file, more of it before or after them or not
               (reading-part (named :base base :read-of (and open-end (part-read-of)))
                 (let ((marks (marks-of-places (xmp-marks octets skip) places)) (first t))
                   (account-for-instructions octets marks)
                   (map-xmp-packets
                    (lambda (start end width wrong)
                      (cond ((< (+ base start) read-to))
                            ((and open-end (or (null end) (= end (length octets)))
                                  (member wrong '(:no-end :empty :not-closed)))
                             (unless (or (eq wrong :not-closed) (over-the-edge (+ base start) nil))
                               (part-ended :outside start "begins and has no end")))
                            ;; only what comes first can have begun before what is in hand
                            ((and open-start first (eq wrong :end-only))
                             (unless (over-the-edge (+ base start) t)
                               (part-ended :limit start "has only its end in what is read")))
                            (t (when end
                                 (packet octets start end width wrong))
                               (when wrong
                                 (part-ended (if (eq wrong :not-closed) :unusual :damaged) start "~a"
                                             (cdr (assoc wrong *xmp-faults*))))))
                      (setf first nil))
                    octets marks))
                 (part-ended :whole))))
      (call-with-endings-said
       (lambda ()
         (reading-part ("its XMP")
           (part-ended :whole)
           ;; what an SVG's own reader found, wherever it stands
           (loop for (start end width order) in (and *file-account* (reverse (file-account-rdf *file-account*)))
                 do (packet octets start end width nil order))
           (multiple-value-bind (apart skip left) (case kind
                                                    (:svg (values '() (list (cons 0 (length octets)))))
                                                    (:jpeg (jpeg-extended-xmp octets))
                                                    (:png (png-packed-xmp octets)))
             (look "its XMP" octets 0 nil (and tail t) skip (and *file-account* (file-account-xmp *file-account*)))
             (when tail
               (if *metadata-file*
                   (look "its XMP" tail (third *metadata-file*) t nil '() '())
                   ;; where the end stands in the file is not known here
                   (let ((*file-account* nil))
                     (look "the XMP of the part read at its end" tail 0 t nil '() '()))))
             (loop for (part . places) in apart
                   do (reading-part ("its XMP" :base places :read-of nil)
                        (part-ended :whole)
                        (packet part 0 (length part) 1)))
             (incf more (or left 0)))
           (when (plusp more)
             (part-ended :limit nil "comes in ~:d more packet~:p, not read (*metadata-xmp-packets*)" more)))
         (loop with several = (rest packets)
               for (damaged . fields) in (reverse packets)
               for number from 1
               when fields
                 collect (metadata-section (format nil "XMP~@[ (packet ~d)~]~:[~; (damaged)~]" (and several number)
                                                   damaged)
                                           fields)))))))
