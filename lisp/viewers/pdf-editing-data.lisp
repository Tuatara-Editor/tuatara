;;;; lisp/viewers/pdf-editing-data.lisp --- What programs keep in a PDF to edit it again.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Illustrator puts its own file in a PDF it saves, and Photoshop, InDesign and
;;;; others data of their own, in page-piece dictionaries (/PieceInfo). M-x
;;;; show-file-metadata lists them, and what Illustrator's file says of itself.

(in-package #:tuatara.defaults)

(defparameter *pdf-editing-applications*
  '(("/Illustrator" . "Illustrator") ("/AdobePhotoshop" . "Photoshop") ("/Photoshop" . "Photoshop")
    ("/InDesign" . "InDesign"))
  "The programs a PDF's page-piece dictionaries (/PieceInfo) are known to name,
by the name they keep their data under.")

(defparameter *illustrator-data-read* (* 16 1024 1024)
  "The most octets of Illustrator's own file, kept in a PDF, read to find its
creator and layers, its parts decoded and put together: the rest is not
read.")

(defun pdf-private-streams (octets private)
  "The streams the private data PRIVATE, a dictionary of a PDF in OCTETS,
names directly, as a list of (KEY . OBJECT), OBJECT a PDF-INDIRECT."
  (loop for (key . value) in (and (pdf-dictionary-p private) private)
        for object = (and (pdf-ref-p value) (pdf-find-object octets (second value) (third value)))
        when (and object (pdf-indirect-get object :stream-start)) collect (cons key object)))

(defun pdf-stream-size (object)
  "The octets OBJECT's stream takes in its PDF, as written."
  (- (pdf-indirect-get object :stream-end) (pdf-indirect-get object :stream-start)))

(defun illustrator-file-facts (text)
  "What TEXT, the start of Illustrator's own file as a PDF keeps it, says of
itself, as a plist: :CREATOR and :TITLE from its header, :PACKED, the words
for how the rest is compressed (zlib, Zstandard) or NIL, :PACKED-AT, where
the compressed part starts, and :LAYERS, the layer names found in what is
plain, before any compressed part (each \"(NAME) Ln\", at most 50)."
  (flet ((header (name)
           (multiple-value-bind (match groups)
               (cl-ppcre:scan-to-strings (format nil "(?:^|[\\r\\n])%%~a:[ \\t]*([^\\r\\n]{1,200})" name)
                                         text :end (min (length text) 65536))
             (and match (escape-controls (string-trim " " (aref groups 0)))))))
    (let* ((zstd (search "%AI24_ZStandard_Data" text))
           (zlib (search "%AI12_CompressedData" text)))
      (list :creator (header "Creator") :title (header "Title")
            :packed (cond (zstd "Zstandard") (zlib "zlib"))
            :packed-at (cond (zstd (+ zstd 20)) (zlib (+ zlib 20)))
            :layers (illustrator-layer-names (if (or zstd zlib) (subseq text 0 (or zstd zlib)) text))))))

(defun illustrator-layer-names (text &optional (start 0))
  "The names of the layers in TEXT, Illustrator's own file, from START: each
line \"(NAME) Ln\" names one, NAME at most 200 characters; at most 50, each
once. Each \") Ln\" is found once and looked back from no more than 201
characters, and no further than the name before, so the time grows with
TEXT alone; in a job, asking it to stop ends it."
  (let ((names '()) (from start) (floor start) (n (length text)))
    (loop for close = (search ") Ln" text :start2 from)
          for k from 0
          while (and close (< (length names) 50))
          do (when (zerop (mod k 1024)) (tuatara.runtime:job-check-stop))
             (let* ((after (+ close 4))
                    (back (max floor (- close 201)))
                    (line (position-if (lambda (c) (member c '(#\Return #\Newline))) text
                                       :start back :end close :from-end t))
                    (open (and (< after n) (member (char text after) '(#\Return #\Newline))
                               (position #\( text :start (if line (1+ line) back) :end close))))
               ;; a ") Ln" within a name, not at its line's end, leaves the "(" before it to the next
               (if open
                   (progn (pushnew (escape-controls (subseq text (1+ open) close)) names :test #'string=)
                          (setf from (1+ after) floor from))
                   (setf from (1+ close)))))
    (nreverse names)))

(defun illustrator-data-octets (octets parts)
  "The octets of PARTS, the streams of Illustrator's own file in the PDF in
OCTETS, each (N . OBJECT), decoded and joined in order as Illustrator wrote
them, at most *ILLUSTRATOR-DATA-READ* of them: no part is decoded once that
many are read."
  (let ((decoded '()) (total 0))
    (loop for (nil . object) in parts
          until (>= total *illustrator-data-read*)
          do (let ((d (pdf-indirect-octets octets object :resolve (lambda (value) (pdf-resolve octets value))
                                                         :limit *illustrator-data-read*)))
               (when d
                 (push d decoded)
                 (incf total (length d)))))
    (let ((out (make-array (min *illustrator-data-read* total) :element-type '(unsigned-byte 8)))
          (at 0))
      (dolist (d (nreverse decoded) out)
        (replace out d :start1 at)
        (incf at (length d))))))

(defun illustrator-data-fields (octets private where changed)
  "The fields of the note for Illustrator's own file kept in the private data
PRIVATE of the PDF in OCTETS, found WHERE (Page 1, Document), last CHANGED
\(words, or NIL): how many parts (AIPrivateData1, 2...) and octets, who wrote
it, how it is compressed, and its layers' names when they could be read
\(plain, or packed with zlib). NIL when it holds no such parts."
  (let* ((parts (sort (loop for (key . object) in (pdf-private-streams octets private)
                            for n = (and (uiop:string-prefix-p "/AIPrivateData" key)
                                         (parse-integer key :start 14 :junk-allowed t))
                            when n collect (cons n object))
                      #'< :key #'car))
         (data (illustrator-data-octets octets parts))
         (text (tuatara.text:octets-latin-1 data))
         (facts (illustrator-file-facts text))
         (packed (getf facts :packed))
         (unpacked (and (equal packed "zlib")
                        (let ((at (position #x78 data :start (getf facts :packed-at)
                                                      :end (min (length data) (+ 4 (getf facts :packed-at))))))
                          (and at (zlib-octets data at (length data) :limit *illustrator-data-read*)))))
         (layers (remove-duplicates
                  (append (getf facts :layers)
                          (and unpacked (illustrator-layer-names (tuatara.text:octets-latin-1 unpacked))))
                  :test #'string= :from-end t))
         (version (pdf-resolve octets (pdf-get private "/CreatorVersion"))))
    (when parts
      (list (cons where
                  (format nil "Illustrator's own file, kept for editing: ~d part~:p, ~a~@[, written by ~a~]~
                               ~:[~*~;, version ~a~]~@[, titled ~a~]~@[; ~a~]~@[; last changed ~a~]"
                          (length parts) (octets-words (reduce #'+ parts :key (lambda (p) (pdf-stream-size (cdr p)))))
                          (getf facts :creator) (integerp version) version (getf facts :title)
                          (cond ((equal packed "Zstandard") "compressed with Zstandard: its layers are not read")
                                ((and (equal packed "zlib") (null unpacked))
                                 "compressed with zlib, which could not be undone: its layers are not read"))
                          changed))
            (cons (format nil "~a, Illustrator's layers" where)
                  (and layers (format nil "~{\"~a\"~^, ~}" layers)))))))

(defun pdf-editing-data-fields (octets)
  "The fields of the note for the editing data the PDF in OCTETS keeps in its
page-piece dictionaries (/PieceInfo), of the document and of each page: for
each program, its name, when it last changed the data, and how many streams
and octets its private data takes; Illustrator's own file read further
\(ILLUSTRATOR-DATA-FIELDS). Nothing of it is run."
  (let ((fields '()))
    (labels ((piece (dictionary where)
               (let ((info (pdf-resolve octets (pdf-get dictionary "/PieceInfo"))))
                 (loop for (key . value) in (and (pdf-dictionary-p info) info)
                       for data = (pdf-resolve octets value)
                       for private = (pdf-resolve octets (pdf-get data "/Private"))
                       for program = (or (cdr (assoc key *pdf-editing-applications* :test #'string=))
                                         (escape-controls (subseq key 1 (min (length key) 64))))
                       for changed = (let ((d (pdf-resolve octets (pdf-get data "/LastModified"))))
                                       (and (stringp d) (pdf-date-words d)))
                       for streams = (pdf-private-streams octets private)
                       for illustrator = (and (string= key "/Illustrator")
                                              (illustrator-data-fields octets private where changed))
                       do (if illustrator
                              (setf fields (revappend illustrator fields))
                              (push (cons where
                                          (format nil "~a's private data: ~d stream~:p, ~a, not read~
                                                       ~@[; last changed ~a~]"
                                                  program (length streams)
                                                  (octets-words (reduce #'+ streams
                                                                        :key (lambda (s) (pdf-stream-size (cdr s)))))
                                                  changed))
                                    fields))))))
      (piece (pdf-resolve octets (pdf-get (pdf-trailer octets) "/Root")) "Document")
      (let ((n 0))
        (map-pdf-pages (lambda (page media crop turn)
                         (declare (ignore media crop turn))
                         (piece page (format nil "Page ~d" (incf n))))
                       octets)))
    (nreverse fields)))
